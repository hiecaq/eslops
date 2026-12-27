;;; hiecaq-gptel-parse-stream.el --- Handle parallel tool calls in gptel streams -*- lexical-binding: t; -*-
;;
;; gptel's OpenAI stream parser reads only `delta.tool_calls[0]' of each
;; chunk and assumes tool calls arrive one at a time: a new call is
;; detected by the presence of `function.name', and all argument
;; fragments go into a single accumulator.  A chunk such as
;;
;;   {"tool_calls":[{"index":0,"function":{"arguments":"}"}},
;;                  {"index":1,"id":"call_...","type":"function",
;;                   "function":{"name":"Bash","arguments":""}}]}
;;
;; therefore loses the second entry, and that call's later argument
;; fragments are appended to the first call, corrupting its JSON.
;;
;; The advice below replaces the OpenAI stream parser with one that
;; reads every entry of `delta.tool_calls' and tracks each tool call by
;; its (streaming-only) `:index' field.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'cond-let)
(require 'gptel)
(require 'gptel-openai)

(defun hiecaq-gptel--stream-valid-tool-name-p (name)
  "Return non-nil if NAME is a usable tool name from a stream chunk."
  (and (stringp name)
       (not (string-empty-p name))
       ;; TEMP: This check is for litellm compatibility
       (not (equal name "null"))))

(defun hiecaq-gptel--stream-record-tool-calls (tool-calls info)
  "Record TOOL-CALLS, the `tool_calls' array of a stream delta, in INFO.

Each tool call is tracked by its streaming-only `:index' field so that
argument fragments of parallel tool calls are not mixed up.  Tool
calls are consed onto (plist-get INFO :tool-use) and their argument
fragments collected in (plist-get INFO :partial_json), an alist of
\(INDEX . FRAGMENTS)."
  (let ((recorded (plist-get info :tool-use))
        (partials (plist-get info :partial_json)))
    (seq-doseq (tool-call tool-calls)
      (let* ((func (plist-get tool-call :function))
             (index (plist-get tool-call :index))
             (id (plist-get tool-call :id))
             (name (and (consp func) (plist-get func :name)))
             (args (and (consp func) (plist-get func :arguments)))
             (existing
              (and (consp func)
                   (or (and (integerp index)
                            (cl-find index recorded
                                     :key (lambda (tc) (plist-get tc :index))
                                     :test #'eql))
                       ;; Some providers repeat `id' in every fragment
                       (and (stringp id)
                            (cl-find id recorded
                                     :key (lambda (tc) (plist-get tc :id))
                                     :test #'equal))))))
        (when (consp func)
          ;; A chunk without `:index' and without a tool name continues
          ;; the most recently started tool call.
          (when (and (not existing)
                     (not (integerp index))
                     (not (hiecaq-gptel--stream-valid-tool-name-p name)))
            (setq existing (car recorded)))
          (unless existing
            ;; Start of a new tool call.  Synthesize `:index' if the
            ;; provider does not send one (e.g. litellm, llama.cpp).
            (unless (integerp index)
              (setq index (length recorded)))
            (plist-put tool-call :index index)
            ;; Clear fragments left over from a previous request.
            (let ((cell (assq index partials)))
              (if cell
                  (setcdr cell nil)
                (push (cons index nil) partials)))
            (push tool-call recorded)
            (setq existing tool-call))
          ;; Fill in the name if it only arrives in a later fragment.
          (when (and (not (eq existing tool-call))
                     (hiecaq-gptel--stream-valid-tool-name-p name)
                     (not (hiecaq-gptel--stream-valid-tool-name-p
                           (plist-get (plist-get existing :function) :name))))
            (plist-put (plist-get existing :function) :name name))
          ;; Collect this chunk's argument fragment.
          (when (stringp args)
            (let ((cell (assq (plist-get existing :index) partials)))
              (unless cell
                (setq cell (cons (plist-get existing :index) nil))
                (push cell partials))
              (push args (cdr cell)))))))
    (plist-put info :tool-use recorded)
    (plist-put info :partial_json partials)))

(defun hiecaq-gptel--stream-finish-tool-calls (info)
  "Pack the tool calls recorded in INFO into a prompt and set up tool runs.

Add an assistant message carrying the tool calls to the messages in
\(plist-get INFO :data), replace (plist-get INFO :tool-use) with the
call specs to run, and clear the accumulated argument fragments."
  (when-let* ((tool-use (plist-get info :tool-use)))
    ;; Tool calls were collected in reverse order of arrival.  Restore
    ;; the order requested by the model.
    (setq tool-use
          (seq-sort (lambda (a b)
                      (< (or (plist-get a :index) 0)
                         (or (plist-get b :index) 0)))
                    tool-use))
    ;; Attach the accumulated argument fragments to each call.
    (let ((partials (plist-get info :partial_json)))
      (dolist (tool-call tool-use)
        (when-let* ((func (plist-get tool-call :function))
                    (chunks (cdr (assq (plist-get tool-call :index) partials))))
          (plist-put func :arguments (apply #'concat (nreverse chunks))))))
    ;; Add the assistant message carrying the tool calls to the messages
    ;; to send.  `:index' is streaming-only, so it is not sent back.
    (gptel--inject-prompt
     (plist-get info :backend) (plist-get info :data)
     `(:role "assistant" :content :null
             :tool_calls ,(vconcat
                           (mapcar
                            (lambda (tool-call)
                              (list :id (plist-get tool-call :id)
                                    :type (let ((type (plist-get tool-call :type)))
                                            (if (stringp type) type "function"))
                                    :function (plist-get tool-call :function)))
                            tool-use))
             ,@(and-let* ((chunks (nreverse (plist-get info :reasoning-chunks)))
                          (reasoning-field (pop chunks))) ;chunks is (:reasoning.* "chunk1" ...)
                 (list reasoning-field (apply #'concat chunks)))))
    ;; Call specs for running the tools.
    (plist-put info :tool-use
               (cl-loop
                for tool-call in tool-use
                for spec = (plist-get tool-call :function)
                collect (list :id (plist-get tool-call :id)
                              :name (plist-get spec :name)
                              :args (ignore-errors
                                      (gptel--json-read-string
                                       (plist-get spec :arguments))))))
    (plist-put info :partial_json nil)))

(defun hiecaq-gptel--parse-stream-openai (info)
  "Parse an OpenAI API data stream, mutating INFO.

Return the text response accumulated since the last call to this
function.  Drop-in replacement for the `gptel-openai' method of
`gptel-curl--parse-stream' that handles multiple tool call entries per
delta and interleaved parallel tool call streams."
  (let (content-strs)
    (condition-case nil
        (while (re-search-forward "^data:" nil t)
          (save-match-data
            (if (looking-at " *\\[DONE\\]")
                ;; The stream has ended
                (progn
                  (hiecaq-gptel--stream-finish-tool-calls info)
                  ;; Update token usage if present
                  (when-let* ((last-resp (save-excursion
                                           (forward-line -1)
                                           (and (re-search-backward "^data:" nil t)
                                                (goto-char (match-end 0))
                                                (ignore-errors (gptel--json-read)))))
                              (usage (plist-get last-resp :usage)))
                    (gptel--openai-update-tokens usage info))
                  (when (plist-member info :reasoning-chunks)
                    (plist-put info :reasoning-chunks nil)))
              (when-let* ((response (gptel--json-read))
                          (delta (map-nested-elt response '(:choices 0 :delta))))
                ;; Text content.  Unlike the original, this is not an
                ;; either/or with tool calls: some backends send both
                ;; in the same delta.
                (when-let* ((content (plist-get delta :content))
                            ((not (or (eq content :null)
                                      (string-empty-p content)))))
                  (push content content-strs))
                ;; Tool calls: inspect every entry of this delta's array.
                (when-let* ((tool-calls (plist-get delta :tool_calls))
                            ((not (eq tool-calls :null))))
                  (hiecaq-gptel--stream-record-tool-calls tool-calls info))
                ;; Check for reasoning blocks, currently only used by Openrouter
                (unless (eq (plist-get info :reasoning-block) 'done)
                  (if-let* ((reasoning-plist
                             (or (plist-member delta :reasoning)
                                 (plist-member delta :reasoning_content)))
                            (reasoning-chunk (cadr reasoning-plist))
                            ((not (or (eq reasoning-chunk :null)
                                      (string-empty-p reasoning-chunk)))))
                      (progn
                        (plist-put info :reasoning
                                   (concat (plist-get info :reasoning) reasoning-chunk))
                        (plist-put info :reasoning-chunks
                                   (cons reasoning-chunk
                                         (or (plist-get info :reasoning-chunks)
                                             (list (car reasoning-plist))))))
                    ;; Done with reasoning if we get non-empty content
                    (if-let* (((plist-member info :reasoning))
                              (c (plist-get delta :content))
                              ((not (or (eq c :null) (string-blank-p c)))))
                        (plist-put info :reasoning-block t))))))))
      (error (goto-char (match-beginning 0))))
    (apply #'concat (nreverse content-strs))))

;;; Advice

(defun hiecaq-gptel--parse-stream-advice (orig backend info)
  "Call `hiecaq-gptel--parse-stream-openai' for OpenAI-compatible BACKEND.
ORIG is the original `gptel-curl--parse-stream' generic function, INFO
is the request state plist."
  (if (gptel-openai-p backend)
      (hiecaq-gptel--parse-stream-openai info)
    (funcall orig backend info)))

;;;###autoload
(define-minor-mode hiecaq-gptel-parse-stream-mode
  "Fix various issues of parsing stream."
  :global t
  :lighter nil
  :group 'gptel
  (if hiecaq-gptel-parse-stream-mode
      (advice-add 'gptel-curl--parse-stream :around #'hiecaq-gptel--parse-stream-advice)
    (advice-remove 'gptel-curl--parse-stream  #'hiecaq-gptel--parse-stream-advice)))

;; (defun hiecaq-gptel--reset-partial-json-advice (fsm)
;;   "Clear tool-call argument fragments left over from previous requests."
;;   (plist-put (gptel-fsm-info fsm) :partial_json nil))

;; (advice-add 'gptel--handle-wait :before
;;             #'hiecaq-gptel--reset-partial-json-advice)

(provide 'hiecaq-gptel-parse-stream)
;;; hiecaq-gptel-parse-stream.el ends here
