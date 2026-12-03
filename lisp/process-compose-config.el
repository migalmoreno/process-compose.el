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
  (concat "nix build --no-link --print-out-paths --impure --expr "
          "'let f = builtins.getFlake (toString ./.); "
          "in f.packages.${builtins.currentSystem}.%s' "
          "| xargs -I{} grep -rhoE 'PC_CONFIG_FILES=[^ ]+' '{}' "
          "| head -1 | cut -d= -f2")
  "Shell template printing a flake group's settings-file path.
`%s' is replaced with the group name and the command runs in the
project directory (the flake root).  process-compose-flake marks its
`outputs.settingsFile' as internal (not a flake output), so the
default reads the path out of the group's wrapper script, whose
`PC_CONFIG_FILES=...' line names the rendered JSON config.  Override
if your flake exposes it another way."
  :type 'string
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

;;; Shell command helpers

(defun process-compose-config--progress (format-string &rest args)
  "Show a progress message (FORMAT-STRING/ARGS) and force a redisplay.
Nix evaluation can block Emacs for seconds; this gives the user
feedback instead of an apparent freeze."
  (message "process-compose: %s" (apply #'format format-string args))
  (redisplay t))

(defun process-compose-config--run-shell (template name dir)
  "Run shell TEMPLATE with `%s' replaced by NAME, in DIR.
Return trimmed stdout.  Signal `process-compose-api-error' on a
non-zero exit.  Shows a progress message because this may block on Nix."
  (let ((cmd (replace-regexp-in-string "%s" name template t t)))
    (process-compose-config--progress "resolving %s…" name)
    (with-temp-buffer
      (let* ((default-directory (file-name-as-directory dir))
             (status (call-process shell-file-name nil t nil
                                   shell-command-switch cmd)))
        (unless (and (numberp status) (zerop status))
          (signal 'process-compose-api-error
                  (list (format "flake resolution failed (%s): %s"
                                cmd (string-trim (buffer-string)))))))
      (string-trim (buffer-string)))))

;;; Flake resolution

(defvar process-compose-config--cache (make-hash-table :test 'equal)
  "Session cache of expensive flake resolutions.
Maps `(group . DIR)' to a settings-file path, and `(groups . DIR)' to
the enumerated group list.  Store paths for a given flake tree are
immutable, so caching them across start/stop avoids re-running Nix.")

(defun process-compose-config-clear-cache ()
  "Forget all cached flake resolutions."
  (interactive)
  (clrhash process-compose-config--cache)
  (when (called-interactively-p 'interactive)
    (message "process-compose: config cache cleared")))

(defun process-compose-config--flake-settings-file (name dir)
  "Resolve flake group NAME to a settings-file path, running in DIR.
Results are cached per (group . DIR) for the session."
  (let ((key (cons name (file-name-as-directory dir))))
    (or (gethash key process-compose-config--cache)
        (let ((path (process-compose-config--run-shell
                     process-compose-flake-settings-command name dir)))
          (unless (and (not (string-empty-p path)) (file-exists-p path))
            (signal 'process-compose-api-error
                    (list (format "flake config for %s did not produce a file: %S"
                                  name path))))
          (puthash key path process-compose-config--cache)
          path))))

(defun process-compose-config--flake-settings-files (names dir)
  "Resolve each flake group in NAMES to a path, running in DIR.
Return a list of paths, in the same order."
  (mapcar (lambda (n) (process-compose-config--flake-settings-file n dir))
          names))

(defun process-compose-config--flake-settings-files-tolerant (names dir)
  "Like `process-compose-config--flake-settings-files' but skip failures.
Used for auto-discovered groups, where some packages (e.g. `*-setup'
helper apps) are not process-compose groups and have no settings file."
  (delq nil
        (mapcar (lambda (n)
                  (condition-case nil
                      (process-compose-config--flake-settings-file n dir)
                    (process-compose-api-error nil)))
                names)))

(defcustom process-compose-flake-groups-command
  (concat "nix eval --json --impure --expr "
          "'builtins.attrNames (builtins.getFlake (toString ./.)).packages."
          "${builtins.currentSystem}'")
  "Shell command printing the flake's group names as a JSON array.
Run in the project directory (the flake root).  process-compose-flake
exposes each group as `packages.<system>.<group>', so the default
enumerates those.  Used by `:flake-groups-auto'."
  :type 'string
  :group 'process-compose)

(defun process-compose-config--flake-groups-auto (dir)
  "Return group names enumerated in DIR via `process-compose-flake-groups-command'.
Results are cached per DIR for the session."
  (let ((key (cons 'groups (file-name-as-directory dir))))
    (or (gethash key process-compose-config--cache)
        (let* ((default-directory (file-name-as-directory dir))
               (cmd process-compose-flake-groups-command))
          (process-compose-config--progress "listing flake groups…")
          (with-temp-buffer
            (let ((status (call-process shell-file-name nil t nil
                                        shell-command-switch cmd)))
              (unless (and (numberp status) (zerop status))
                (signal 'process-compose-api-error
                        (list (format "flake group enumeration failed: %s"
                                      (string-trim (buffer-string)))))))
            (let ((groups (json-parse-string (string-trim (buffer-string))
                                             :array-type 'list)))
              (unless (seq-every-p #'stringp groups)
                (signal 'process-compose-api-error
                        (list "flake group enumeration did not yield strings")))
              (puthash key groups process-compose-config--cache)
              groups))))))

(defun process-compose-config--groups-of-source (source dir)
  "Return the flake group names named by SOURCE, resolving in DIR.
Handles `:flake' (one), `:flake-groups' (explicit list), and
`:flake-groups-auto' (enumerated from the flake)."
  (cond
   ((plist-get source :flake)
    (list (plist-get source :flake)))
   ((plist-get source :flake-groups)
    (plist-get source :flake-groups))
   ((plist-member source :flake-groups-auto)
    (process-compose-config--flake-groups-auto dir))))

(defcustom process-compose-flake-prehook-command
  (concat "nix build --no-link --print-out-paths --impure --expr "
          "'let f = builtins.getFlake (toString ./.); "
          "in f.packages.${builtins.currentSystem}.%s' "
          "| xargs -I@ find '@' -type f -exec sed -n '/^set -o /,/PC_CONFIG_FILES=/p' {} + "
          "| grep -vE '^[[:space:]]*(set -o |# IMPORTANT|export PATH|PC_CONFIG_FILES=)|^$'")
  "Shell template printing a flake group's `cli.preHook' shell text.
`%s' is replaced with the group name and the command runs in the
project directory.  As with the settings file, the hook is not a
flake output; the default recovers it from the wrapper script (the
lines between the shell preamble and the `PC_CONFIG_FILES=' line).
Used only when a source sets `:prehook-from-flake'."
  :type 'string
  :group 'process-compose)

(defun process-compose-config--flake-prehook (name dir)
  "Return flake group NAME's preHook shell text, running in DIR.
Returns nil if the group simply has no hook."
  (let ((text (process-compose-config--run-shell
               process-compose-flake-prehook-command name dir)))
    (and (not (string-empty-p text)) text)))

(defun process-compose-config-flake-prehooks (source dir)
  "Return the pre-launch hook strings for flake SOURCE, resolving in DIR."
  (delq nil (mapcar (lambda (n) (process-compose-config--flake-prehook n dir))
                    (process-compose-config--groups-of-source source dir))))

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
in DIR.  Flake resolution runs in the source's `:dir' (or DIR)."
  (let ((rdir (or (plist-get source :dir) dir default-directory)))
    (cond
     ((plist-member source :files)
      (plist-get source :files))
     ((plist-member source :flake)
      (list (process-compose-config--flake-settings-file
             (plist-get source :flake) rdir)))
     ((plist-member source :flake-groups)
      (process-compose-config--flake-settings-files
       (plist-get source :flake-groups) rdir))
     ((plist-member source :flake-groups-auto)
      (process-compose-config--flake-settings-files-tolerant
       (process-compose-config--flake-groups-auto rdir) rdir))
     ((plist-member source :dir)
      (let ((f (process-compose-config--find-files (plist-get source :dir))))
        (and f (list f))))
     (t
      (let ((f (process-compose-config--find-files dir)))
        (and f (list f)))))))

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
