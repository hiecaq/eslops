;;; hiecaq-gptel-reasoning-reopen.el --- Reopen the reasoning block when delta exists  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  hiecaq

;; Author: hiecaq
;; Keywords: comm, tools, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:


;;; Code:

(require 'json)
(require 'gptel-request)


(defun my-gptel--pending-reasoning-p ()
  "Return non-nil if the unparsed stream has new reasoning text.

The current buffer is assumed to be gptel's Curl process buffer and
point to be where `gptel-curl--parse-stream' is about to start, so only
`data:' lines ahead of point (the deltas that have not been parsed yet)
are inspected.

Both the `reasoning' (OpenRouter et al.) and `reasoning_content'
(DeepSeek, llama.cpp et al.) delta fields are recognized, matching what
the OpenAI stream parser understands."
  (save-excursion
    (goto-char (point))
    (catch 'found
      (while (re-search-forward "^data:" nil t)
        (unless (looking-at " *\\[DONE\\]")
          (let* ((response (ignore-errors
                             (json-parse-buffer :object-type 'plist
                                                :null-object :null
                                                :false-object :json-false)))
                 (choices (and response (plist-get response :choices)))
                 (delta (and (vectorp choices) (> (length choices) 0)
                             (plist-get (aref choices 0) :delta)))
                 (reasoning (and delta (or (plist-get delta :reasoning)
                                           (plist-get delta :reasoning_content)))))
            (when (and (stringp reasoning) (not (string-empty-p reasoning)))
              (throw 'found t)))))
      nil)))

(defun my-gptel--reopen-reasoning-block (orig backend info)
  "Reopen the reasoning block if reasoning arrives after it ended.

Advice for `gptel-curl--parse-stream'.

gptel treats the reasoning block as a one-shot affair: once response
text shows up the block is closed and INFO's `:reasoning-block' becomes
`done' (see `gptel-curl--stream-filter'), after which the parser drops
any further reasoning.  Some models interleave reasoning with text, or
reason again after a tool call, so when the pending deltas carry
reasoning text:

- clear the `done' flag, so the parser collects the chunk and the
  stream filter re-enters its reasoning branch (which restores `in');
- clear `:reasoning-marker', so `gptel--display-reasoning-stream'
  opens a fresh block instead of suppressing the opener -- it only
  emits it when the reasoning and tracking markers differ."
  (when (and (eq (plist-get info :reasoning-block) 'done)
             (my-gptel--pending-reasoning-p))
    (plist-put info :reasoning-block nil)
    (when (plist-member info :reasoning-marker)
      (plist-put info :reasoning-marker nil)))
  (funcall orig backend info))


;;;###autoload
(define-minor-mode hiecaq-gptel-reasoning-reopen-mode
  "Reopen `:reasoning-block' if there are new delta containing `reasoning_content'."
  :global t
  :lighter nil
  :group 'gptel
  (if hiecaq-gptel-reasoning-reopen-mode
      (advice-add 'gptel-curl--parse-stream :around #'my-gptel--reopen-reasoning-block)
    (advice-remove 'gptel-curl--parse-stream  #'my-gptel--reopen-reasoning-block)))


(provide 'hiecaq-gptel-reasoning-reopen)
;;; hiecaq-gptel-reasoning-reopen.el ends here
