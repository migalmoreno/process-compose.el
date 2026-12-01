;;; process-compose-config.el --- Offline config parsing  -*- lexical-binding: t; -*-

;;; Commentary:

;; Parse process-compose configuration *without* a running server, so the
;; UI can list processes before anything has been started.  This is the
;; piece that resolves the "chicken and egg" of a stateless, live-API
;; design: when no server is up we read the config directly with `yaml.el'
;; (the process-compose CLI has no offline "render config" command).
;;
;; A project's config can come from:
;;   - one or more YAML files, merged the way process-compose merges `-f'
;;     files (later files override process keys);
;;   - a Nix flake output that renders the merged config for us (the
;;     process-compose-flake `settingsFile'), resolved by a customizable
;;     command template;
;;   - autodiscovery in a directory (compose.yml, process-compose.yaml, ...).

;;; Code:

(require 'json)
(require 'seq)
(require 'yaml)
(require 'process-compose-api)
(require 'process-compose-utils)

(defcustom process-compose-config-names
  '("compose.yml" "compose.yaml" "process-compose.yml" "process-compose.yaml")
  "Config file names looked for during autodiscovery, in priority order.
Mirrors process-compose's own discovery order."
  :type '(repeat string)
  :group 'process-compose)

(defcustom process-compose-flake-settings-command
  '("nix" "build" "--print-out-paths"
    "--no-link"
    ".#process-compose.%s.outputs.settingsFile")
  "Command template used to resolve a flake project's settings file.
Each element may contain a `%s' placeholder, substituted with the
project name.  The command must print a single path to stdout: the
YAML file process-compose-flake renders for that project.  Used only
for projects whose config source is `(:flake NAME)'."
  :type '(repeat string)
  :group 'process-compose)

;;; File reading

(defun process-compose-config--read-file (file)
  "Read FILE as a parsed YAML object (alist, with vector arrays).
Return nil if the file has no content."
  (with-temp-buffer
    (insert-file-contents file)
    (when (> (point-max) (point-min))
      (yaml-parse-string (buffer-string)
                         :object-type 'alist
                         :sequence-type 'array))))

(defun process-compose-config--find-files (dir)
  "Return the first autodiscovered config file in DIR, or nil."
  (catch 'found
    (dolist (name process-compose-config-names)
      (let ((path (expand-file-name name dir)))
        (when (file-exists-p path)
          (throw 'found path))))))

;;; Flake resolution

(defun process-compose-config--flake-build-command (name)
  "Return the argv resolving flake project NAME's settings file."
  (mapcar (lambda (arg)
            (replace-regexp-in-string "%s" name arg t t))
          process-compose-flake-settings-command))

(defun process-compose-config--flake-settings-file (name)
  "Resolve flake project NAME to a settings-file path via Nix."
  (with-temp-buffer
    (let ((status (apply #'call-process (car (process-compose-config--flake-build-command name))
                         nil t nil
                         (cdr (process-compose-config--flake-build-command name)))))
      (unless (and (numberp status) (zerop status))
        (signal 'process-compose-api-error
                (list (format "flake config resolution failed for %s: %s"
                              name (string-trim (buffer-string)))))))
    (let ((path (car (last (split-string (string-trim (buffer-string)) "\n" t)))))
      (unless (and path (file-exists-p path))
        (signal 'process-compose-api-error
                (list (format "flake config for %s did not produce a file: %S"
                              name path))))
      path)))

(defun process-compose-config--flake-settings-files (names)
  "Resolve each flake group in NAMES to a settings-file path.
Return a list of paths, in the same order."
  (mapcar #'process-compose-config--flake-settings-file names))

(defcustom process-compose-flake-groups-command
  '("nix" "eval" "--json" ".#apps" "--apply" "builtins.attrNames")
  "Command that prints the flake's process-compose group names.
Must output a JSON array of strings on stdout.  Used by the
`:flake-groups-auto' source.  The default enumerates the flake's
Nix apps; if your flake exposes process-compose groups under a
different attribute (and excludes non-group apps like `default'),
point this elsewhere, e.g. a dedicated manifest output."
  :type '(repeat string)
  :group 'process-compose)

(defun process-compose-config--flake-groups-auto ()
  "Return group names from `process-compose-flake-groups-command'.
Signals `process-compose-api-error' on failure."
  (let ((cmd process-compose-flake-groups-command))
    (with-temp-buffer
      (let ((status (apply #'call-process (car cmd) nil t nil (cdr cmd))))
        (unless (and (numberp status) (zerop status))
          (signal 'process-compose-api-error
                  (list (format "flake group enumeration failed: %s"
                                (string-trim (buffer-string)))))))
      (let ((groups (json-parse-string (string-trim (buffer-string))
                                       :array-type 'list)))
        (unless (seq-every-p #'stringp groups)
          (signal 'process-compose-api-error
                  (list "flake group enumeration did not yield strings")))
        groups))))

(defun process-compose-config--groups-of-source (source)
  "Return the flake group names named by SOURCE.
Handles `:flake' (one), `:flake-groups' (explicit list), and
`:flake-groups-auto' (enumerated from the flake).  Returns nil if
SOURCE names no flake groups."
  (cond
   ((plist-get source :flake)
    (list (plist-get source :flake)))
   ((plist-get source :flake-groups)
    (plist-get source :flake-groups))
   ((plist-member source :flake-groups-auto)
    (process-compose-config--flake-groups-auto))))

(defcustom process-compose-flake-prehook-command
  '("nix" "eval" "--raw" ".#process-compose.%s.cli.preHook")
  "Command template resolving a flake group's `cli.preHook' text.
Each element may contain a `%s' placeholder, substituted with the
group name.  The command must print the hook's shell text on
stdout.  Used only when a source sets `:prehook-from-flake'."
  :type '(repeat string)
  :group 'process-compose)

(defun process-compose-config--flake-prehook (name)
  "Return flake group NAME's `cli.preHook' shell text, or nil.
Signals `process-compose-api-error' if NAME cannot be resolved
(e.g. the group does not exist); returns nil if the group simply
has no hook."
  (let* ((cmd (process-compose--template-command process-compose-flake-prehook-command name)))
    (with-temp-buffer
      (let ((status (apply #'call-process (car cmd) nil t nil (cdr cmd))))
        (unless (and (numberp status) (zerop status))
          (signal 'process-compose-api-error
                  (list (format "flake prehook resolution failed for %s: %s"
                                name (string-trim (buffer-string)))))))
      (let ((text (string-trim (buffer-string))))
        (and (not (string-empty-p text)) text)))))

(defun process-compose-config-flake-prehooks (source)
  "Return the list of pre-launch hook strings for a flake SOURCE.
Resolves the `cli.preHook' of each group named by the source, in
order."
  (delq nil (mapcar #'process-compose-config--flake-prehook
                    (process-compose-config--groups-of-source source))))

;;; Merging

(defun process-compose-config--merge (configs)
  "Merge a list of parsed CONFIGS the way process-compose merges `-f'.
Process entries are merged by name (later wins); the top level is a
shallow merge (later wins).  Returns a single alist."
  (let ((merged nil))
    (dolist (cfg configs)
      (dolist (pair cfg)
        (if (eq (car pair) 'processes)
            (let ((existing (alist-get 'processes merged))
                  (new (cdr pair)))
              ;; Later files win: drop any existing entry whose name is
              ;; (re)defined by this file, then prepend the new entries.
              (dolist (entry new)
                (setq existing (assq-delete-all (car entry) existing)))
              (setf (alist-get 'processes merged)
                    (append new existing)))
          (setf (alist-get (car pair) merged) (cdr pair)))))
    merged))

(defun process-compose-config-processes-from-object (obj)
  "Return the list of process specs from a parsed config OBJ.
Each element is a plist `(:name NAME :command CMD :disabled BOOL
:namespace NS :depends-on (...))'."
  (let ((procs (alist-get 'processes obj)))
    (mapcar
     (lambda (pair)
       (let* ((name (symbol-name (car pair)))
              (spec (cdr pair))
              (ns (alist-get 'namespace spec))
              (depends (alist-get 'depends_on spec)))
         (list :name name
               :command (or (alist-get 'command spec) "")
               :disabled (eq (alist-get 'disabled spec) t)
               :namespace (cond ((stringp ns) ns)
                                ((vectorp ns) (aref ns 0))
                                (t "default"))
               :depends-on (and (listp depends)
                                (mapcar (lambda (d) (symbol-name (car d)))
                                        depends)))))
     procs)))

;;; Public entry points

(defun process-compose-config--files-for-source (source dir)
  "Return the list of YAML file paths for SOURCE, autodiscovering in DIR.
SOURCE is a plist that may combine keys (e.g. `:flake-groups' for
the offline view alongside a `:launch-command' for launching).  The
config keys, in priority order: `:files', `:flake',
`:flake-groups', `:flake-groups-auto', `:dir'; otherwise autodiscover
in DIR."
  (cond
   ((plist-member source :files)
    (plist-get source :files))
   ((plist-member source :flake)
    (list (process-compose-config--flake-settings-file
           (plist-get source :flake))))
   ((plist-member source :flake-groups)
    (process-compose-config--flake-settings-files
     (plist-get source :flake-groups)))
   ((plist-member source :flake-groups-auto)
    (process-compose-config--flake-settings-files
     (process-compose-config--flake-groups-auto)))
   ((plist-member source :dir)
    (let ((f (process-compose-config--find-files (plist-get source :dir))))
      (and f (list f))))
   (t
    (let ((f (process-compose-config--find-files dir)))
      (and f (list f))))))

(defun process-compose-config-resolve-file (source &optional dir)
  "Resolve SOURCE to its first YAML file path, or nil.
See `process-compose-config--files-for-source' for SOURCE."
  (car (process-compose-config--files-for-source source dir)))

(defun process-compose-config-processes (source &optional dir)
  "Return the configured process list for SOURCE, autodiscovering in DIR.
Parses and merges the relevant YAML file(s).  Signals
`process-compose-api-error' on failure."
  (let ((files (process-compose-config--files-for-source source dir)))
    (unless files
      (signal 'process-compose-api-error
              (list "no process-compose config found")))
    (process-compose-config-processes-from-object
     (process-compose-config--merge
      (delq nil (mapcar #'process-compose-config--read-file files))))))

(provide 'process-compose-config)
;;; process-compose-config.el ends here
