;;; process-compose-mode.el --- List UI for process-compose  -*- lexical-binding: t; -*-

;;; Commentary:

;; A `tabulated-list-mode' buffer showing the processes of a
;; process-compose project.  It has two data sources:
;;
;;   - live: the REST API of a running server (`/processes');
;;   - offline: the project's config, parsed with `yaml.el' (see
;;     `process-compose-config'), so the list works *before* anything has
;;     been started.
;;
;; The buffer carries a buffer-local project plist; `U' launches it and
;; flips the buffer to the live source once the server becomes reachable.
;; `D' tears it down.

;;; Code:

(require 'tabulated-list)
(require 'process-compose-api)
(require 'process-compose-utils)
(require 'process-compose-config)

(defcustom process-compose-refresh-interval 10
  "Seconds between automatic refreshes of the process list.
Set to nil or 0 to disable automatic refresh."
  :type '(choice (const :tag "Disabled" nil) number)
  :group 'process-compose)

(defvar-local process-compose--project nil
  "The project plist this buffer displays.
Keys: `:name', `:source' (config-source, see
`process-compose-config'), `:dir', `:port'.")

(defvar process-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "g") #'process-compose-refresh)
    (define-key map (kbd "U") #'process-compose-up)
    (define-key map (kbd "D") #'process-compose-down)
    (define-key map (kbd "s") #'process-compose-start)
    (define-key map (kbd "S") #'process-compose-stop)
    (define-key map (kbd "r") #'process-compose-restart)
    (define-key map (kbd "l") #'process-compose-logs)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `process-compose-mode'.")

(defun process-compose-projects-safe-p (value)
  "Return non-nil if VALUE is a valid `process-compose-projects' value.
Valid means a list of plists (each element a list whose first
element is a keyword).  Suitable for `safe-local-variable'."
  (and (listp value)
       (seq-every-p (lambda (entry)
                      (and (consp entry) (keywordp (car entry))))
                    value)))

(defcustom process-compose-projects nil
  "List of process-compose projects offered by `process-compose'.
Each element is a plist with keys:

  `:name'          Project name (string).
  `:port'          API port of the project's server (integer).
  `:dir'           Directory to run/lookup the project in.
  `:source'        Config source, one of:
                     (:files (\"a.yaml\" ...))
                     (:flake \"group\")
                     (:flake-groups (\"g1\" \"g2\" ...))
                     (:dir \"path\")
                     (:launch-command (...))   ; explicit override, e.g. remote
                   Flake sources accept `:prehook-from-flake t' to run
                   each group's `cli.preHook' before launching.
  `:env'           Alist of extra environment variables (name . value).

Typically set per-project via `.dir-locals.el'; declared safe for
that purpose."
  :type '(repeat plist)
  :safe #'process-compose-projects-safe-p
  :group 'process-compose)

(put 'process-compose-port 'safe-local-variable #'integerp)

(defvar process-compose--refresh-timer nil
  "Timer used for periodic refreshes.")

(defface process-compose-running-face
  '((t :inherit success))
  "Face for running processes."
  :group 'process-compose)

(defface process-compose-failed-face
  '((t :inherit error))
  "Face for failed processes."
  :group 'process-compose)

(defface process-compose-pending-face
  '((t :inherit warning))
  "Face for pending/launching/not-started processes."
  :group 'process-compose)

(defconst process-compose--live-format
  [("Name" 30 t)
   ("Status" 12 t)
   ("Health" 10 t)
   ("Restarts" 8 t :right-align t)
   ("PID" 8 t :right-align t)
   ("CPU" 8 t :right-align t)
   ("MEM" 8 t :right-align t)
   ("Age" 10 t)]
  "Column format used when the server is live.")

(defconst process-compose--offline-format
  [("Name" 30 t)
   ("Status" 14 t)
   ("Namespace" 16 t)
   ("Command" 0 t)]
  "Column format used when showing the config offline.")

(defun process-compose--status-face (status)
  "Return the face appropriate for STATUS."
  (cond
   ((member status '("Running" "Launched")) 'process-compose-running-face)
   ((member status '("Error" "Failed")) 'process-compose-failed-face)
   ((member status '("Pending" "Launching" "Restarting" "Not started"
                     "Disabled"))
    'process-compose-pending-face)
   (t 'default)))

(defun process-compose--format-age (age)
  "Format AGE (nanoseconds integer from the API) compactly."
  (if (not (numberp age))
      "-"
    (let* ((secs (/ age 1000000000.0)))
      (cond
       ((< secs 60) (format "%ds" (truncate secs)))
       ((< secs 3600) (format "%dm%ds" (truncate (/ secs 60))
                              (truncate (mod secs 60))))
       (t (format "%dh%dm" (truncate (/ secs 3600))
                  (truncate (/ (mod secs 3600) 60))))))))

(defun process-compose--live-entry (state)
  "Build a live `tabulated-list' entry from process state alist STATE."
  (let ((name (alist-get 'name state))
        (status (alist-get 'status state))
        (health (alist-get 'is_ready state))
        (restarts (alist-get 'restarts state))
        (pid (alist-get 'pid state))
        (cpu (alist-get 'cpu state))
        (mem (alist-get 'mem state))
        (age (alist-get 'age state)))
    (list name
          (vector
           (propertize name 'face 'bold)
           (propertize (or status "-") 'face (process-compose--status-face status))
           (or health "-")
           (number-to-string (or restarts 0))
           (if (and pid (> pid 0)) (number-to-string pid) "-")
           (if (numberp cpu) (format "%.1f%%" cpu) "-")
           (if (numberp mem) (format "%.0fM" (/ mem 1048576.0)) "-")
           (process-compose--format-age age)))))

(defun process-compose--offline-entry (spec)
  "Build an offline `tabulated-list' entry from process SPEC plist."
  (let* ((name (plist-get spec :name))
         (status (if (plist-get spec :disabled) "Disabled" "Not started"))
         (ns (or (plist-get spec :namespace) "default"))
         (cmd (or (plist-get spec :command) "")))
    (list name
          (vector
           (propertize name 'face 'bold)
           (propertize status 'face (process-compose--status-face status))
           ns
           cmd))))

(defun process-compose--project-live-p ()
  "Return non-nil if this buffer's project server is reachable."
  (process-compose-api-live-p))

(defun process-compose-refresh ()
  "Refresh the process list from the live API or the config."
  (interactive)
  (unless (derived-mode-p 'process-compose-mode)
    (user-error "Not in a process-compose buffer"))
  (let ((live (process-compose--project-live-p)))
    ;; Switch column format to match the data source.
    (let ((fmt (if live process-compose--live-format
                 process-compose--offline-format)))
      (unless (equal fmt tabulated-list-format)
        (setq tabulated-list-format fmt)
        (tabulated-list-init-header)))
    (let ((failed nil))
      (setq tabulated-list-entries
            (condition-case err
                (if live
                    (mapcar #'process-compose--live-entry
                            (process-compose-api-processes))
                  (mapcar #'process-compose--offline-entry
                          (process-compose-config-processes
                           (plist-get process-compose--project :source)
                           (plist-get process-compose--project :dir))))
              (process-compose-api-error
               (setq failed t)
               (message "process-compose: %s" (error-message-string err))
               nil)))
      (tabulated-list-print t)
      ;; Clear a leftover "resolving …" progress message on success.
      (unless failed (message nil)))
    (process-compose--update-header-line)))

(defun process-compose--update-header-line ()
  "Show the source/project name in the header line."
  (setq header-line-format
        (format " %s (%s)"
                (or (plist-get process-compose--project :name) "process-compose")
                (if (process-compose--project-live-p) "live" "offline"))))

(defun process-compose--current-name ()
  "Return the process name at point."
  (or (tabulated-list-get-id)
      (user-error "No process at point")))

(defun process-compose--call (fn name)
  "Call API function FN with NAME, then refresh."
  (unless (process-compose--project-live-p)
    (user-error "Server not running; press U to start the project"))
  (condition-case err
      (progn (funcall fn name)
             (process-compose-refresh))
    (process-compose-api-error
     (message "process-compose: %s" (error-message-string err)))))

(defun process-compose-start ()
  "Start the process at point."
  (interactive)
  (process-compose--call #'process-compose-api-start-process
                         (process-compose--current-name)))

(defun process-compose-stop ()
  "Stop the process at point."
  (interactive)
  (process-compose--call #'process-compose-api-stop-process
                         (process-compose--current-name)))

(defun process-compose-restart ()
  "Restart the process at point."
  (interactive)
  (process-compose--call #'process-compose-api-restart-process
                         (process-compose--current-name)))

(defun process-compose-logs ()
  "Display the logs of the process at point."
  (interactive)
  (unless (process-compose--project-live-p)
    (user-error "Server not running; press U to start the project"))
  (let* ((name (process-compose--current-name))
         (logs (condition-case err
                   (process-compose-api-process-logs name 0 0)
                 (process-compose-api-error
                  (user-error "process-compose: %s"
                              (error-message-string err)))))
         (buf (get-buffer-create (format "*process-compose logs: %s*" name))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (or logs ""))
        (goto-char (point-min)))
      (special-mode))
    (display-buffer buf)))

(defun process-compose-up ()
  "Launch this buffer's project and flip to the live view when ready."
  (interactive)
  (unless process-compose--project
    (user-error "This buffer has no project; use M-x process-compose"))
  (if (process-compose--project-live-p)
      (message "process-compose: already running")
    (condition-case err
        (process-compose-start-project process-compose--project)
      (process-compose-api-error
       (user-error "process-compose: %s" (error-message-string err))))
    (message "process-compose: starting %s..."
             (or (plist-get process-compose--project :name) "project"))
    (if (process-compose-wait-until-live 30)
        (progn (message "process-compose: up") (process-compose-refresh))
      (message "process-compose: did not come up; see *%s*"
               (or (plist-get process-compose--project :name) "process-compose")))))

(defun process-compose-down ()
  "Tear down this buffer's project."
  (interactive)
  (if (process-compose--project-live-p)
      (progn
        (process-compose--shutdown)
        (message "process-compose: down")
        (process-compose-refresh))
    (message "process-compose: not running")))

;;;###autoload
(define-derived-mode process-compose-mode tabulated-list-mode
  "process-compose"
  "Major mode for listing process-compose processes."
  :group 'process-compose
  (setq tabulated-list-format process-compose--offline-format)
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header)
  (add-hook 'kill-buffer-hook #'process-compose--cancel-timer nil t))

(defun process-compose--cancel-timer ()
  "Cancel the refresh timer if it is running."
  (when (timerp process-compose--refresh-timer)
    (cancel-timer process-compose--refresh-timer))
  (setq process-compose--refresh-timer nil))

(defun process-compose--start-timer ()
  "Start the periodic refresh timer for the current buffer."
  (process-compose--cancel-timer)
  (when (and process-compose-refresh-interval
             (> process-compose-refresh-interval 0))
    (setq process-compose--refresh-timer
          (run-at-time process-compose-refresh-interval
                       process-compose-refresh-interval
                       #'process-compose--timer-refresh))))

(defun process-compose--timer-refresh ()
  "Refresh every process-compose buffer whose project is live."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'process-compose-mode)
                 (process-compose--project-live-p))
        (ignore-errors (process-compose-refresh))))))

;;;###autoload
(defun process-compose (&optional project)
  "Show a process-compose project buffer.
With PROJECT (a plist `:name :source :dir :port'), open that
project.  Interactively, choose among `process-compose-projects'
if defined, else use the ambient project (autodiscovery in
`default-directory' on `process-compose-port')."
  (interactive
   (list (process-compose--read-project)))
  (let* ((project (or project (process-compose--ambient-project)))
         (buf (get-buffer-create
               (format "*process-compose: %s*"
                       (or (plist-get project :name) "project")))))
    (with-current-buffer buf
      (process-compose-mode)
      (setq process-compose--project project)
      (when (plist-get project :port)
        (setq-local process-compose-port (plist-get project :port)))
      (process-compose-refresh)
      (process-compose--start-timer))
    (pop-to-buffer buf)))

(defun process-compose--ambient-project ()
  "Return a project plist for the current directory / port."
  (list :name (or (ignore-errors (process-compose-api-project-name))
                  (file-name-nondirectory
                   (directory-file-name default-directory)))
        :source nil
        :dir default-directory))

(defun process-compose--read-project ()
  "Read a project from `process-compose-projects', or return nil."
  (when process-compose-projects
    (let* ((names (mapcar (lambda (p) (plist-get p :name))
                          process-compose-projects))
           (choice (completing-read "Project: " names nil t)))
      (seq-find (lambda (p) (equal (plist-get p :name) choice))
                process-compose-projects))))

(provide 'process-compose-mode)
;;; process-compose-mode.el ends here
