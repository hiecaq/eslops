;;; hiecaq-gptel-tool-schema.el --- Recursive JSON schemas for gptel tools  -*- lexical-binding: t; -*-

;; Keywords: tools, convenience
;; Package-Requires: ((emacs "29.1") (gptel "0.9"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Make gptel-tool arg schema recursively parsed

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)

;;;###autoload
(define-minor-mode hiecaq-gptel-tool-schema-mode
  "Recursively complete JSON schemas in gptel tool arguments."
  :global t
  :lighter nil
  :group 'gptel)

(defun hiecaq-gptel-tool-schema--rebuild-arg (spec)
  (if (not (and (consp spec) (keywordp (car spec))))
      spec
    (let ((spec (copy-sequence spec)))
      (pcase (plist-get spec :type)
        ("array"
         (let ((items (plist-get spec :items)))
           (when items
             (plist-put spec :items
                        (hiecaq-gptel-tool-schema--rebuild-arg items)))))
        ("object"
         (cl-remf spec :optional)
         (let ((props (plist-get spec :properties))
               (fixed) (required))
           (when props
             (unless (plist-member spec :required)
               (plist-put spec :required
                          (vconcat
                           (cl-loop for (name property)
                                    on props by #'cddr
                                    when (not (plist-get property :optional))
                                    collect (substring (symbol-name name) 1)))))
             (plist-put spec :properties
                        (cl-loop for (name property)
                                 on props by #'cddr
                                 append (list name (hiecaq-gptel-tool-schema--rebuild-arg property))))))
         (unless (plist-member spec :additionalProperties)
           (plist-put spec :additionalProperties :json-false))
         ))
      spec)))

(defun hiecaq-gptel-tool-schema--rebuild-tool (orig-tool)
  (if (gptel-tool-args orig-tool)
      (let ((tool (copy-sequence orig-tool)))
        (setf (gptel-tool-args tool)
              (mapcar #'hiecaq-gptel-tool-schema--rebuild-arg (gptel-tool-args tool)))
        tool)
    orig-tool))

(cl-defmethod gptel--parse-tools :around (backend tools)
  "Complete nested JSON schemas in TOOLS before the backend parses them.
See `hiecaq-gptel-tool-schema-mode'."
  (if (not hiecaq-gptel-tool-schema-mode)
      (cl-call-next-method)
    (cl-call-next-method
     backend
     (mapcar #'hiecaq-gptel-tool-schema--rebuild-tool (ensure-list tools)))))

(provide 'hiecaq-gptel-tool-schema)

;;; hiecaq-gptel-tool-schema.el ends here
