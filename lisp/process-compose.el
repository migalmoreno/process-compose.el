;;; process-compose.el --- Emacs interface to process-compose  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Your Name <you@example.com>
;; URL: https://github.com/your-handle/process-compose.el
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (yaml "0.0.0"))
;; Keywords: tools, processes

;;; Commentary:

;; A docker.el-style interface to the non-containerised process
;; orchestrator `process-compose'.  It talks to the process-compose REST
;; API and presents the project's processes in a `tabulated-list-mode'
;; buffer from which processes can be started, stopped, restarted and
;; inspected.
;;
;; Entry point: M-x process-compose

;;; Code:

(require 'process-compose-api)
(require 'process-compose-utils)
(require 'process-compose-config)
(require 'process-compose-mode)

(provide 'process-compose)
;;; process-compose.el ends here
