;;; process-compose-api.el --- REST client for process-compose  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Thin, synchronous REST client for the process-compose HTTP API.
;; Documentation: https://f1bonacc1.github.io/process-compose/client/
;;
;; The API is served by every running `process-compose' instance on a TCP
;; port (default localhost:8080) or a unix domain socket.  This file has no
;; dependency on the UI and is meant to be unit-testable in isolation.

;;; Code:

(require 'json)
(require 'url)
(require 'url-http)

(defvar url-http-response-status)

(defcustom process-compose-host "localhost"
  "Host on which the process-compose API listens."
  :type 'string
  :group 'process-compose)

(defcustom process-compose-port 8080
  "TCP port on which the process-compose API listens."
  :type 'integer
  :group 'process-compose)

(defcustom process-compose-api-token nil
  "Bearer token for the process-compose API, or nil.
Sent in the `X-PC-Token-Key' header when non-nil."
  :type '(choice (const :tag "None" nil) string)
  :group 'process-compose)

(defcustom process-compose-read-timeout 5
  "Number of seconds to wait for an API response."
  :type 'number
  :group 'process-compose)

;;; Error type

(define-error 'process-compose-api-error "process-compose API error")

;;; Low-level request

(defun process-compose-api--base-url ()
  "Return the base URL of the API."
  (format "http://%s:%d" process-compose-host process-compose-port))

(defun process-compose-api--build-url (path)
  "Build a full URL from PATH (a string starting with `/')."
  (concat (process-compose-api--base-url) path))

(defun process-compose-api--request (method path &optional body)
  "Send a synchronous HTTP request.
METHOD is a symbol (`get', `post', `patch', `delete').  PATH is the
API path.  BODY, when non-nil, is a Lisp object serialised to JSON.
Return the decoded JSON response as parsed by `json-parse-buffer',
or signal `process-compose-api-error' on transport/HTTP failure."
  (let ((url-request-method (upcase (symbol-name method)))
        (url-request-extra-headers
         (append '(("Content-Type" . "application/json")
                   ("Accept" . "application/json"))
                 (when process-compose-api-token
                   `(("X-PC-Token-Key" . ,process-compose-api-token)))))
        (url-request-data (when body (encode-coding-string
                                      (json-encode body) 'utf-8)))
        (url-show-status nil))
    (let ((buf (condition-case err
                   (url-retrieve-synchronously
                    (process-compose-api--build-url path) t t
                    process-compose-read-timeout)
                 (error
                  (signal 'process-compose-api-error
                          (list (format "%s %s -> %s"
                                        (symbol-name method) path
                                        (error-message-string err))))))))
      (when (or (null buf) (not (buffer-live-p buf)))
        (signal 'process-compose-api-error
                (list (format "%s %s -> no response"
                              (symbol-name method) path))))
      (unwind-protect
          (condition-case err
              (with-current-buffer buf
                (url-http-parse-headers)
                (let ((status url-http-response-status))
                  (when (or (null status) (< status 200) (>= status 300))
                    (signal 'process-compose-api-error
                            (list (format "%s %s -> HTTP %s"
                                          (symbol-name method) path status)))))
                ;; Headers are not stripped in batch; skip to the body.
                (goto-char (point-min))
                (unless (re-search-forward "\r?\n\r?\n" nil t)
                  (goto-char (point-max)))
                (let ((body (string-trim (buffer-substring-no-properties
                                          (point) (point-max)))))
                  (if (string-empty-p body)
                      nil
                    (json-parse-string body
                                       :object-type 'alist
                                       :array-type 'list
                                       :null-object nil
                                       :false-object nil))))
            (process-compose-api-error (signal (car err) (cdr err)))
            (error
             (signal 'process-compose-api-error
                     (list (format "%s %s -> %s"
                                   (symbol-name method) path
                                   (error-message-string err))))))
        (kill-buffer buf)))))

(defun process-compose-api--get (path)
  "GET PATH."
  (process-compose-api--request 'get path))

(defun process-compose-api--post (path &optional body)
  "POST to PATH with optional BODY."
  (process-compose-api--request 'post path body))

(defun process-compose-api--patch (path &optional body)
  "PATCH PATH with optional BODY."
  (process-compose-api--request 'patch path body))

;;; Public API

(defun process-compose-api-live-p ()
  "Return non-nil if the process-compose server is reachable."
  (condition-case nil
      (let ((res (process-compose-api--get "/live")))
        (equal (alist-get 'status res) "alive"))
    (process-compose-api-error nil)))

(defun process-compose-api-project-name ()
  "Return the project name of the running process-compose instance."
  (alist-get 'projectName (process-compose-api--get "/project/name")))

(defun process-compose-api-processes ()
  "Return the list of process state alists.
Each element is an alist with keys such as `name', `status',
`namespace', `is_ready', `restarts', `exit_code', `pid', `cpu',
`mem', `age', `is_running'."
  (alist-get 'data (process-compose-api--get "/processes")))

(defun process-compose-api-process (name)
  "Return the state alist for the process NAME."
  (process-compose-api--get (format "/process/%s" (url-hexify-string name))))

(defun process-compose-api-start-process (name)
  "Start the process NAME."
  (process-compose-api--post (format "/process/start/%s"
                                     (url-hexify-string name))))

(defun process-compose-api-stop-process (name)
  "Stop the process NAME."
  (process-compose-api--patch (format "/process/stop/%s"
                                      (url-hexify-string name))))

(defun process-compose-api-restart-process (name)
  "Restart the process NAME."
  (process-compose-api--post (format "/process/restart/%s"
                                     (url-hexify-string name))))

(defun process-compose-api-stop-processes (names)
  "Stop the processes in NAMES (a list of strings)."
  (process-compose-api--patch "/processes/stop" (vconcat names)))

(defun process-compose-api-process-logs (name &optional end-offset limit)
  "Return the logs for NAME.
END-OFFSET defaults to 0 (end of log); LIMIT defaults to 0 (all
lines until the end).  Returns a string."
  (let ((res (process-compose-api--get
              (format "/process/logs/%s/%d/%d"
                      (url-hexify-string name)
                      (or end-offset 0)
                      (or limit 0)))))
    (alist-get 'logs res)))

(defun process-compose-api-shutdown ()
  "Stop all processes and terminate the process-compose server."
  (process-compose-api--post "/project/stop"))

(provide 'process-compose-api)
;;; process-compose-api.el ends here
