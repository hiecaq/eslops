;;; hiecaq-gptel-reasoning-close.el --- Close the reasoning block before tool use  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  hiecaq

;; Author: hiecaq
;; Keywords: comm, tools, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:


;;; Code:

(require 'gptel-request)


(defun hiecaq-gptel--close-reasoning-block (info)
  "Insert the closing fence for the open reasoning block in INFO."
  (when (and (eq (plist-get info :reasoning-block) 'in)
             (plist-get info :reasoning-marker))
    (funcall (plist-get info :callback) '(reasoning . t) info)
    (plist-put info :reasoning-block 'done)
    (plist-put info :reasoning-marker nil)))

(defun hiecaq-gptel--close-reasoning-before-tool-use (fsm &rest _)
  "Close an open reasoning block when tool calls in FSM are about to run."
  (when-let* ((info (gptel-fsm-info fsm)))
    (hiecaq-gptel--close-reasoning-block info)))

;;;###autoload
(define-minor-mode hiecaq-gptel-reasoning-close-mode
  "Close open reasoning blocks before tool results are displayed."
  :global t
  :lighter nil
  :group 'gptel
  (if hiecaq-gptel-reasoning-close-mode
      (advice-add 'gptel--handle-tool-use :before
                  #'hiecaq-gptel--close-reasoning-before-tool-use)
    (advice-remove 'gptel--handle-tool-use
                   #'hiecaq-gptel--close-reasoning-before-tool-use)))


(provide 'hiecaq-gptel-reasoning-close)
;;; hiecaq-gptel-reasoning-close.el ends here
