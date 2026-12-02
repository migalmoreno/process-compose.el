;;; process-compose-test.el --- Tests for process-compose.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for the parsing/formatting logic.  No process-compose server
;; is required: the HTTP layer is stubbed.

;;; Code:

(require 'ert)
(require 'process-compose-api)
(require 'process-compose-utils)
(require 'process-compose-config)
(require 'process-compose-mode)

(defconst process-compose-test--fixtures
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding test fixture YAML files.")

(defun process-compose-test--fixture (name)
  "Return the absolute path of fixture NAME."
  (expand-file-name (concat "fixtures/" name) process-compose-test--fixtures))

(defconst process-compose-test--sample-response
  '((data
     . (((name . "db")
         (namespace . (default))
         (status . "Running")
         (is_ready . "Ready")
         (restarts . 0)
         (exit_code . 0)
         (pid . 1234)
         (cpu . 1.5)
         (mem . 20971520)
         (age . 65000000000)
         (is_running . t))
        ((name . "api")
         (namespace . (default))
         (status . "Error")
         (is_ready . "Not Ready")
         (restarts . 2)
         (exit_code . 1)
         (pid . 0)
         (cpu . 0.0)
         (mem . 0)
         (age . 0)
         (is_running . nil))))))

(ert-deftest process-compose-test-processes-parse ()
  "`process-compose-api-processes' returns the data list."
  (cl-letf (((symbol-function 'process-compose-api--get)
             (lambda (_path) process-compose-test--sample-response)))
    (let ((procs (process-compose-api-processes)))
      (should (= (length procs) 2))
      (should (equal (alist-get 'name (car procs)) "db")))))

(ert-deftest process-compose-test-live-p ()
  "`process-compose-api-live-p' reflects the /live response."
  (cl-letf (((symbol-function 'process-compose-api--get)
             (lambda (_path) '((status . "alive")))))
    (should (process-compose-api-live-p)))
  (cl-letf (((symbol-function 'process-compose-api--get)
             (lambda (_path) (signal 'process-compose-api-error '("down")))))
    (should-not (process-compose-api-live-p))))

(ert-deftest process-compose-test-format-age ()
  "Age formatting from raw nanoseconds."
  (should (equal (process-compose--format-age 5000000000) "5s"))
  (should (equal (process-compose--format-age 65000000000) "1m5s"))
  (should (equal (process-compose--format-age 3700000000000) "1h1m")))

(ert-deftest process-compose-test-entry ()
  "A process state is formatted into a tabulated-list entry."
  (let* ((state (car (alist-get 'data process-compose-test--sample-response)))
         (entry (process-compose--live-entry state)))
    (should (equal (car entry) "db"))
    (let ((vec (cadr entry)))
      (should (equal (aref vec 0) "db"))
      (should (equal (aref vec 1) "Running"))
      (should (equal (aref vec 3) "0"))
      (should (equal (aref vec 4) "1234"))
      (should (equal (aref vec 5) "1.5%"))
      (should (equal (aref vec 6) "20M")))))

(ert-deftest process-compose-test-status-face ()
  "Status maps to the right face."
  (should (eq (process-compose--status-face "Running")
              'process-compose-running-face))
  (should (eq (process-compose--status-face "Error")
              'process-compose-failed-face)))

;;; Offline config parsing

(ert-deftest process-compose-test-config-parse ()
  "Parsing a single YAML config yields process specs."
  (let* ((procs (process-compose-config-processes
                 (list :files (list (process-compose-test--fixture
                                     "process-compose.yaml")))))
         (by-name (mapcar (lambda (p) (cons (plist-get p :name) p)) procs)))
    (should (= (length procs) 3))
    (let ((api (cdr (assoc "api" by-name))))
      (should (equal (plist-get api :command) "sleep 1000"))
      (should (equal (plist-get api :namespace) "backend"))
      (should (eq (plist-get api :disabled) nil)))
    (let ((worker (cdr (assoc "worker" by-name))))
      (should (eq (plist-get worker :disabled) t)))
    (let ((db (cdr (assoc "db" by-name))))
      (should (equal (plist-get db :depends-on) '("worker"))))))

(ert-deftest process-compose-test-config-autodiscover ()
  "Autodiscovery finds process-compose.yaml in a directory."
  (let* ((dir (file-name-directory
               (process-compose-test--fixture "process-compose.yaml")))
         (procs (process-compose-config-processes nil dir)))
    (should (= (length procs) 3))))

(ert-deftest process-compose-test-config-merge ()
  "Later files override process entries; new processes are added."
  (let* ((procs (process-compose-config-processes
                 (list :files (list (process-compose-test--fixture "process-compose.yaml")
                                    (process-compose-test--fixture "override.yaml")))))
         (by-name (mapcar (lambda (p) (cons (plist-get p :name) p)) procs)))
    (should (= (length procs) 4))
    (should (equal (plist-get (cdr (assoc "worker" by-name)) :command)
                   "echo overridden"))
    (should (assoc "extra" by-name))))

;;; Launch command resolution

(ert-deftest process-compose-test-launch-flake-default ()
  "A single `:flake' launches over its resolved settings file."
  (cl-letf (((symbol-function 'process-compose-config--flake-settings-file)
             (lambda (name &optional _dir) (format "/nix/%s.yaml" name))))
    (should (equal (process-compose-launch-command
                    (list :flake "myapp" :port 8080))
                   '("process-compose" "up" "-t=false"
                     "-f" "/nix/myapp.yaml" "-p" "8080")))))

(ert-deftest process-compose-test-launch-explicit ()
  "An explicit `:launch-command' wins over any source."
  (should (equal (process-compose-launch-command
                  (list :launch-command '("make" "dev") :flake "myapp"))
                 '("make" "dev"))))

(ert-deftest process-compose-test-hybrid-flake-groups-launch-command ()
  "Offline config from `:flake-groups', launch from `:launch-command'.
This is the hybrid: large offline preview, but the dispatcher
owns launching (and any host/dir logic)."
  (let ((source (list :flake-groups '("a" "b")
                      :launch-command '("nix" "run" "." "--" "a" "b"))))
    ;; Launch defers to the dispatcher command.
    (should (equal (process-compose-launch-command source)
                   '("nix" "run" "." "--" "a" "b")))
    ;; Offline config still resolves the flake groups (stubbed).
    (cl-letf (((symbol-function 'process-compose-config--flake-settings-files)
               (lambda (names &optional _dir) (mapcar (lambda (n) (format "/nix/%s.yaml" n)) names))))
      (should (equal (process-compose-config--files-for-source source nil)
                     '("/nix/a.yaml" "/nix/b.yaml"))))))

(ert-deftest process-compose-test-launch-files ()
  "A `:files' source falls back to process-compose up (foreground)."
  (should (equal (process-compose-launch-command
                  (list :files '("a.yaml" "b.yaml")))
                 '("process-compose" "up" "-t=false"
                   "-f" "a.yaml" "-f" "b.yaml"))))

(ert-deftest process-compose-test-launch-flake-groups ()
  "A `:flake-groups' source launches one server over all settings files."
  (cl-letf (((symbol-function 'process-compose-config--flake-settings-files)
             (lambda (names &optional _dir) (mapcar (lambda (n) (format "/nix/%s.yaml" n)) names))))
    (should (equal (process-compose-launch-command
                    (list :flake-groups '("a" "b") :port 9205))
                   '("process-compose" "up" "-t=false"
                     "-f" "/nix/a.yaml" "-f" "/nix/b.yaml"
                     "-p" "9205")))))

(ert-deftest process-compose-test-flake-prehooks ()
  "Prehooks are resolved per group from the flake source."
  (cl-letf (((symbol-function 'process-compose-config--flake-prehook)
             (lambda (name &optional _dir) (format "setup %s" name))))
    (should (equal (process-compose-config-flake-prehooks (list :flake-groups (quote ("a" "b"))) default-directory)
                   '("setup a" "setup b")))
    (should (equal (process-compose-config-flake-prehooks
                    (list :flake "x") default-directory)
                   '("setup x")))))

(ert-deftest process-compose-test-merge-via-flake-groups ()
  "Merging resolves all groups' settings files and unions processes."
  (cl-letf (((symbol-function 'process-compose-config--flake-settings-files)
             (lambda (_names &optional _dir)
               (list (process-compose-test--fixture "process-compose.yaml")
                     (process-compose-test--fixture "override.yaml")))))
    (let ((procs (process-compose-config-processes
                  (list :flake-groups '("g1" "g2")))))
      (should (= (length procs) 4)))))

(ert-deftest process-compose-test-flake-groups-auto ()
  "`:flake-groups-auto' enumerates groups, then resolves their config."
  (let (seen)
    (cl-letf (((symbol-function 'process-compose-config--flake-groups-auto)
               (lambda (&optional _dir) '("a" "b")))
              ((symbol-function 'process-compose-config--flake-settings-files-tolerant)
               (lambda (names &optional _dir) (setq seen names)
                 (mapcar (lambda (n) (format "/nix/%s.yaml" n)) names))))
      ;; Offline files come from the enumerated groups.
      (should (equal (process-compose-config--files-for-source
                      (list :flake-groups-auto t) nil)
                     '("/nix/a.yaml" "/nix/b.yaml")))
      (should (equal seen '("a" "b")))
      ;; Prehooks also resolve from the enumerated groups.
      (cl-letf (((symbol-function 'process-compose-config--flake-prehook)
                 (lambda (n &optional _dir) (format "hook %s" n))))
        (should (equal (process-compose-config-flake-prehooks
                        (list :flake-groups-auto t) default-directory)
                       '("hook a" "hook b")))))))

(ert-deftest process-compose-test-launch-flake-groups-auto ()
  "`:flake-groups-auto' launches a single merged server."
  (cl-letf (((symbol-function 'process-compose-config--flake-groups-auto)
             (lambda (&optional _dir) '("a" "b")))
            ((symbol-function 'process-compose-config--flake-settings-files-tolerant)
             (lambda (names &optional _dir) (mapcar (lambda (n) (format "/nix/%s.yaml" n)) names))))
    (should (equal (process-compose-launch-command
                    (list :flake-groups-auto t :port 9205))
                   '("process-compose" "up" "-t=false"
                     "-f" "/nix/a.yaml" "-f" "/nix/b.yaml" "-p" "9205")))))

(ert-deftest process-compose-test-nonexistent-flake-group-errors ()
  "A nonexistent flake group makes resolution signal, not fail silently.
The error carries Nix's own stderr message."
  (cl-letf (((symbol-function 'call-process)
             (lambda (_prog _infile _dest _display &rest _args)
               (insert "error: flake output attribute 'process-compose.bogus' does not exist")
               1)))
    (should-error (process-compose-config--flake-settings-file "bogus" default-directory)
                  :type 'process-compose-api-error)
    (should-error (process-compose-config--flake-prehook "bogus" default-directory)
                  :type 'process-compose-api-error)
    ;; Launch propagates the resolution error rather than launching blindly.
    (should-error (process-compose-launch-command (list :flake-groups '("bogus")))
                  :type 'process-compose-api-error)))

;;; Offline / two-source view

(ert-deftest process-compose-test-offline-entry ()
  "An offline process spec is formatted into a tabulated-list entry."
  (let* ((spec (list :name "api" :command "sleep 1"
                     :disabled nil :namespace "backend"))
         (entry (process-compose--offline-entry spec))
         (vec (cadr entry)))
    (should (equal (car entry) "api"))
    (should (equal (aref vec 1) "Not started"))
    (should (equal (aref vec 2) "backend"))
    (should (equal (aref vec 3) "sleep 1")))
  (let* ((spec (list :name "old" :command "" :disabled t :namespace "default"))
         (vec (cadr (process-compose--offline-entry spec))))
    (should (equal (aref vec 1) "Disabled"))))

(ert-deftest process-compose-test-refresh-offline ()
  "When no server is live, refresh shows the parsed config."
  (cl-letf (((symbol-function 'process-compose-api-live-p) (lambda () nil)))
    (with-temp-buffer
      (process-compose-mode)
      (setq process-compose--project
            (list :name "proj"
                  :source (list :files (list (process-compose-test--fixture
                                              "process-compose.yaml")))))
      (process-compose-refresh)
      (should (= (length tabulated-list-entries) 3))
      (should (equal tabulated-list-format process-compose--offline-format)))))

(provide 'process-compose-test)
