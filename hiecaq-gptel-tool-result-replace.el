;;; hiecaq-gptel-tool-result-replace.el --- Redact gptel tool results  -*- lexical-binding: t; -*-

;; Keywords: tools, convenience
;; Package-Requires: ((emacs "29.1") (gptel "0.9"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Replace literal strings in gptel tool call results with a fixed
;; placeholder.  Handy for hiding unreadable, binary or secret chunks of
;; tool output from both the chat buffer and the LLM.

;;; Code:

(require 'subr-x)
(require 'gptel)

(defcustom hiecaq-gptel-tool-result-replace-list nil
  "List of literal strings to replace in gptel tool call results.

Every occurrence of each string is replaced with
`hiecaq-gptel-tool-result-replaced-string'.  Matching is literal, not
regexp.  Entries are applied in order, so list more specific strings
first.  Empty strings are ignored.

Takes effect only while `hiecaq-gptel-tool-result-replace-mode' is on."
  :type '(repeat string)
  :group 'gptel)

(defcustom hiecaq-gptel-tool-result-replaced-string "[unreadable]"
  "Replacement used by `hiecaq-gptel-tool-result-replace-mode'."
  :type 'string
  :group 'gptel)

(defun hiecaq-gptel-tool-result-replace--string (result)
  "Return RESULT with configured literal strings replaced."
  (cl-reduce
   (lambda (string pattern)
     (if (string-empty-p pattern)
         string
       (string-replace pattern hiecaq-gptel-tool-result-replaced-string string)))
   hiecaq-gptel-tool-result-replace-list
   :initial-value result))

(defun hiecaq-gptel-tool-result-replace--filter (info)
  "Rewrite the tool result in INFO, a `gptel-post-tool-call-functions' arg.

Return a plist with the modified :result, or nil if nothing changed.
See `hiecaq-gptel-tool-result-replace-mode'."
  (when-let* ((result (plist-get info :result))
              ((stringp result))
              (new (hiecaq-gptel-tool-result-replace--string result))
              ((not (string-equal new result))))
    (list :result new)))

;;;###autoload
(define-minor-mode hiecaq-gptel-tool-result-replace-mode
  "Replace literal strings in gptel tool call results.

When enabled, each occurrence of a string in
`hiecaq-gptel-tool-result-replace-list' found in a tool call result is
replaced by `hiecaq-gptel-tool-result-replaced-string'.  The rewritten
result is what gets displayed in the chat buffer and what is sent back
to the LLM.

The rewriting is done through `gptel-post-tool-call-functions'."
  :global t
  :lighter nil
  :group 'gptel
  (if hiecaq-gptel-tool-result-replace-mode
      (add-hook 'gptel-post-tool-call-functions
                #'hiecaq-gptel-tool-result-replace--filter)
    (remove-hook 'gptel-post-tool-call-functions
                 #'hiecaq-gptel-tool-result-replace--filter)))

(provide 'hiecaq-gptel-tool-result-replace)

;;; hiecaq-gptel-tool-result-replace.el ends here
