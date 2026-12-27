;;; hiecaq-gptel-tramp.el --- Make gptel-agent file tools TRAMP-aware  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  hiecaq

;; Author: hiecaq
;; Keywords: comm, tools, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; gptel-agent's "Read", "Insert", "Write" and "Edit" tools hand their
;; path argument straight to =file-readable-p', =insert-file-contents',
;; =write-region' and friends.
;;
;; TRAMP only engages on a file name that either matches its syntax
;; ("/ssh:host:/path/to/file") or is /relative/, so that the Emacs
;; primitive first expands it against =default-directory'.  A bare
;; absolute name such as "/home/u/proj/x.el" expands to itself, so it
;; names a file on the *local* machine.
;;
;; That is exactly the form the agent produces: "Glob" and "Grep" run on
;; the remote host through =process-file' and report remote-local paths
;; (they even call =file-local-name' explicitly), so the model feeds bare
;; absolute paths back into Read/Insert/Write/Edit.  The results are
;;   - "Error: File ... is not readable", or
;;   - a silent write to the wrong (local) file.
;;
;; "Edit" in diff mode is broken an additional way for the same reason:
;; it rebinds =default-directory' to the local directory of the absolute
;; path and then runs =patch' locally.
;;
;; This file reattaches the TRAMP prefix of the chat buffer's
;; =default-directory' to such path arguments, by advising the tool
;; functions.  =gptel--handle-tool-use' and =gptel--display-tool-calls'
;; both run inside =with-current-buffer' of the chat buffer, so
;; =default-directory' is the chat buffer's directory at call time, and
;; these tools are synchronous, so there is no binding hazard.
;;
;; Relative names are deliberately left alone: they already expand
;; against the (remote) =default-directory'.  Prefixing them would turn
;; "src/x.el" into "/ssh:host:src/x.el", which TRAMP expands against the
;; remote home directory instead of the project root.
;;
;; See also the =FIXME' in =gptel-agent--write-file', which documents
;; this hole upstream.

;;; Code:

(require 'gptel-agent-tools)


;;;###autoload
(defcustom hiecaq-gptel-force-tramp t
  "Whether gptel-agent file tools resolve absolute paths on the remote host."
  :type 'boolean
  :group 'gptel-agent)


;;;###autoload
(define-minor-mode hiecaq-gptel-force-tramp-mode
  "Hook gptel-agent tools so that they run on the remote."
  :global t
  :lighter nil
  :group 'gptel-agent
  (if hiecaq-gptel-force-tramp-mode
      (progn
        (advice-add 'gptel-agent--read-file-lines
                    :around #'hiecaq-gptel-tramp--advice-path)
        (advice-add 'gptel-agent--edit-files
                    :around #'hiecaq-gptel-tramp--advice-path)
        (advice-add 'gptel-agent--insert-in-file
                    :around #'hiecaq-gptel-tramp--advice-path)
        (advice-add 'gptel-agent--write-file
                    :override #'hiecaq-gptel-tramp--advice-write-file)
        (advice-add 'gptel-agent--insert-in-file-preview-setup
                    :filter-args #'hiecaq-gptel-tramp--filter-insert-preview))
    (advice-remove 'gptel-agent--read-file-lines
                   #'hiecaq-gptel-tramp--advice-path)
    (advice-remove 'gptel-agent--edit-files
                   #'hiecaq-gptel-tramp--advice-path)
    (advice-remove 'gptel-agent--insert-in-file
                   #'hiecaq-gptel-tramp--advice-path)
    (advice-remove 'gptel-agent--write-file
                   #'hiecaq-gptel-tramp--advice-write-file)
    (advice-remove 'gptel-agent--insert-in-file-preview-setup
                   #'hiecaq-gptel-tramp--filter-insert-preview)))

(defun hiecaq-gptel-tramp--resolve (path)
  "Return PATH rewritten to name a file on the chat buffer's host."
  (if (and hiecaq-gptel-force-tramp
           (stringp path)
           (file-name-absolute-p path)
           (not (file-name-quoted-p path))
           (not (file-remote-p path))
           (file-remote-p default-directory))
      (concat (file-remote-p default-directory) path)
    path))

(defun hiecaq-gptel-tramp--advice-path (fn path &rest args)
  (apply fn (hiecaq-gptel-tramp--resolve path) args))

(defun hiecaq-gptel-tramp--advice-write-file (path filename content)
  "Write CONTENT to FILENAME in PATH, as `gptel-agent--write-file' does.

PATH and FILENAME are resolved to the chat buffer's remote host, like
the other file tools.  The reported paths are their local names, so the
result reads as if the tool ran on the remote host: the model gets back
the same prefix-free paths it passed in."
  (unless (and (stringp path) (stringp filename) (stringp content))
    (error "PATH, FILENAME or CONTENT is not a string, cancelling action"))
  (let* ((remote (file-remote-p default-directory))
         (actual-path (hiecaq-gptel-tramp--resolve path))
         (actual-filename (hiecaq-gptel-tramp--resolve filename)))
    (condition-case errdata
        (with-temp-buffer
          (insert content)
          (write-file (expand-file-name actual-filename actual-path))
          (format "Created file %s in %s" filename path))
      (error "Error: Could not write file %s:\n%S"
             path
             (if remote
                 (mapcar (lambda (datum)
                           (if (stringp datum)
                               (string-replace remote "" datum)
                             datum))
                         errdata)
               errdata)))))

(defun hiecaq-gptel-tramp--filter-insert-preview (args)
  (let ((arg-values (car args)))
    (cons (if (consp arg-values)
              (cons (hiecaq-gptel-tramp--resolve (car arg-values))
                    (cdr arg-values))
            arg-values)
          (cdr args))))

(provide 'hiecaq-gptel-tramp)
;;; hiecaq-gptel-tramp.el ends here
