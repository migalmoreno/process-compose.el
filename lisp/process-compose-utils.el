;;; process-compose-utils.el --- Lifecycle helpers for process-compose  -*- lexical-binding: t; -*-

;;; Commentary:

;; Spawning, tearing down and supervising the `process-compose' daemon.
;; The package never parses the YAML config: the only thing that matters
;; here is *where* to run `process-compose up' and whether we own the
;; running server.

;;; Code:

(require 'process-compose-api)

(defgroup process-compose nil
  "Manage process-compose projects from Emacs."
  :group 'tools
  :prefix "process-compose-")

(defcustom process-compose-executable "process-compose"
  "Name or path of the process-compose executable."
  :type 'string
  :group 'process-compose)

(defcustom process-compose-directory nil
  "Directory from which to run `up'.
When nil, `default-directory' is used and process-compose performs
its own config autodiscovery (compose.yml, compose.yaml,
process-compose.yml, process-compose.yaml).  Set this to an explicit
project directory when using e.g. a Nix flake that generates the
config on the fly."
  :type '(choice (const :tag "Use default-directory" nil) directory)
  :group 'process-compose)

(defcustom process-compose-config-files nil
  "List of config files passed to `up' via repeated `-f' flags.
When nil, process-compose autodiscovers the config.  Useful for
flakes or multi-file setups."
  :type '(repeat file)
  :group 'process-compose)

(defcustom process-compose-extra-args nil
  "Extra command-line arguments for `process-compose up'."
  :type '(repeat string)
  :group 'process-compose)

(defvar process-compose--owned-pid nil
  "PID of the process-compose server started by this Emacs session, or nil.
Used so `down' only stops a server we started.")

(defun process-compose--template-command (template name)
  "Expand TEMPLATE substituting NAME for each `%s' placeholder."
  (mapcar (lambda (arg)
            (replace-regexp-in-string "%s" name arg t t))
          template))

(defun process-compose-launch-command (source)
  "Return the argv used to launch the project described by SOURCE.
SOURCE is the project's config-source plist.  An explicit
`:launch-command' always wins (e.g. a remote dispatcher that also
runs the offline-listed groups).  Otherwise, when the source names
config files (`:files'/`:flake'/`:flake-groups'), launch a single
`process-compose' server against the resolved settings file(s);
with no config keys, launch against `-f's or autodiscovery."
  (or (plist-get source :launch-command)
      (if (or (plist-member source :files)
              (plist-member source :flake)
              (plist-member source :flake-groups)
              (plist-member source :flake-groups-auto))
          (process-compose--config-files-launch source)
        (append (list process-compose-executable "up" "-t=false")
                (when (plist-get source :port)
                  (list "-p" (number-to-string (plist-get source :port))))
                (mapcan (lambda (f) (list "-f" f))
                        (plist-get source :files))))))

(defun process-compose--config-files-launch (source)
  "Build a `process-compose -f ... up' argv from SOURCE's config files.
Signals `process-compose-api-error' if the files cannot be resolved
(e.g. a flake group that does not exist)."
  (require 'process-compose-config)
  (let ((files (process-compose-config--files-for-source source nil)))
    (append (list process-compose-executable "up" "-t=false")
            (mapcan (lambda (f) (list "-f" f)) files)
            (when (plist-get source :port)
              (list "-p" (number-to-string (plist-get source :port))))
            process-compose-extra-args)))

(defun process-compose-up-command ()
  "Return the argument list used to launch process-compose.
Runs in the foreground (no TUI) so Emacs can supervise it."
  (append (list process-compose-executable "up"
                "-t=false")     ; never take over the terminal with the TUI
          (mapcan (lambda (f) (list "-f" f)) process-compose-config-files)
          (list "-p" (number-to-string process-compose-port))
          process-compose-extra-args))

(defun process-compose--sentinel (proc _event)
  "Sentinel for the process-compose daemon PROC."
  (unless (process-live-p proc)
    (when (equal (process-id proc) process-compose--owned-pid)
      (setq process-compose--owned-pid nil))))

(defun process-compose-start-project (project)
  "Launch the process-compose PROJECT (a plist) in the background.
PROJECT keys: `:source' (config-source plist), `:dir' (working
directory), `:name' (log buffer / template value), `:port', and
`:env' (alist of extra environment variables for the launch and
pre-launch hooks).  Pre-launch hooks are run first, synchronously.
Returns the process object, or signals an error."
  (require 'process-compose-config)
  (let* ((name (or (plist-get project :name) "process-compose"))
         (dir (file-name-as-directory (or (plist-get project :dir)
                                          default-directory)))
         (source (append (plist-get project :source)
                         (list :name name :port (plist-get project :port)
                               :dir dir)))
         (env (plist-get project :env))
         (process-environment (append
                               (mapcar (lambda (kv)
                                         (format "%s=%s" (car kv) (cdr kv)))
                                       env)
                               process-environment))
         (cmd (process-compose-launch-command source))
         (buf (get-buffer-create (format "*%s*" name))))
    (with-current-buffer buf
      (erase-buffer)
      (insert (format "$ %s\n\n" (mapconcat #'identity cmd " "))))
    (process-compose-run-prelaunch-hooks source dir)
    (let ((proc (let ((default-directory dir))
                  (make-process
                   :name name
                   :buffer buf
                   :command cmd
                   :noquery t
                   :connection-type 'pipe
                   :sentinel #'process-compose--sentinel))))
      (setq process-compose--owned-pid (process-id proc))
      proc)))

(defun process-compose-run-prelaunch-hooks (source dir)
  "Run pre-launch hooks for SOURCE in DIR, if any.
A source may carry `:prehook-commands' (list of shell strings)
and/or `:prehook-from-flake' (non-nil), in which case each flake
group's `cli.preHook' is resolved via Nix and run.  Output goes to
`*process-compose-prelaunch*'."
  (require 'process-compose-config)
  (let ((commands (append (plist-get source :prehook-commands)
                          (when (plist-get source :prehook-from-flake)
                            (process-compose-config-flake-prehooks source dir)))))
    (dolist (cmd commands)
      (let ((out (get-buffer-create "*process-compose-prelaunch*")))
        (with-current-buffer out
          (goto-char (point-max))
          (insert (format "\n$ # prehook (%s)\n%s\n" dir cmd)))
        (let ((default-directory (file-name-as-directory dir)))
          (call-process shell-file-name nil out nil shell-command-switch cmd))))))

(defun process-compose-wait-until-live (&optional timeout)
  "Block until the API is live or TIMEOUT seconds elapse.
Returns non-nil if live."
  (let ((deadline (+ (float-time) (or timeout 10))))
    (while (and (< (float-time) deadline)
                (not (process-compose-api-live-p)))
      (sleep-for 0.1))
    (process-compose-api-live-p)))

(defun process-compose--shutdown ()
  "Tear down the running process-compose project.
Uses the REST API when reachable, otherwise falls back to the CLI."
  (if (process-compose-api-live-p)
      (progn
        (ignore-errors (process-compose-api-shutdown))
        ;; Give the server a moment to release the port.
        (let ((deadline (+ (float-time) 5)))
          (while (and (< (float-time) deadline)
                      (process-compose-api-live-p))
            (sleep-for 0.1))))
    (call-process process-compose-executable nil nil nil
                  "down" "-p" (number-to-string process-compose-port)))
  (setq process-compose--owned-pid nil))

(defun process-compose-owned-p ()
  "Return non-nil if this Emacs session started the running server."
  (and process-compose--owned-pid
       (process-live-p (get-process "process-compose"))))

(provide 'process-compose-utils)
;;; process-compose-utils.el ends here
