;;; magent-live-test.el --- Live Emacs tests for Magent  -*- lexical-binding: t; -*-
;; Assisted-by: Codex:GPT-5.6, Magent:deepseek-v4-pro

;;; Commentary:

;; These tests run inside an already running Emacs instance via emacsclient.
;; The :magent-live tests use the real gptel provider configured in that
;; Emacs instance and may consume tokens.  The :magent-live-smoke tests keep a
;; deterministic stub transport while still exercising live timers, buffers,
;; mode state, and asynchronous callbacks.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'subr-x)

(defconst magent-live-test--root-directory
  (expand-file-name ".."
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Repository root for the live test suite.")

(load (expand-file-name "test/magent-source-files.el"
                        magent-live-test--root-directory)
      nil t)

(defvar magent-live-test--latest-results nil
  "Result records from the most recent live ERT run.")

(defvar magent-live-test--async-status-file nil
  "Status file for the most recent async live test run.")

(defvar magent-live-test--trace-file nil
  "Trace file for gptel request-stage diagnostics.")

(defvar magent-live-test--trace-installed nil
  "Non-nil when live-test trace advice has been installed.")

;; Loading this file into a long-lived Emacs process should not leave renamed
;; smoke tests in ERT's symbol-property registry.
(put 'magent-live-test-fsm-runs-emacs-eval-and-continues 'ert--test nil)

(defun magent-live-test--add-load-path (directory)
  "Add DIRECTORY to `load-path' when it exists."
  (when (and directory (file-directory-p directory))
    (setq load-path
          (cons (file-truename directory)
                (delete (file-truename directory) load-path)))))

(defun magent-live-test--first-elpa-directory (pattern)
  "Return the first ELPA directory matching PATTERN, or nil."
  (let ((elpa-dir (expand-file-name "elpa" user-emacs-directory)))
    (when (file-directory-p elpa-dir)
      (car (directory-files elpa-dir t pattern t)))))

(defun magent-live-test--prepare-load-path ()
  "Add the repo and package dependency directories to `load-path'."
  (dolist (pattern '("\\`gptel-[0-9]"
                     "\\`magit-[0-9]"
                     "\\`magit-section-"
                     "\\`acp-[0-9]"
                     "\\`shell-maker-"
                     "\\`agent-shell-[0-9]"
                     "\\`cond-let-"
                     "\\`yaml-[0-9]"
                     "\\`llama-"
                     "\\`with-editor-"))
    (magent-live-test--add-load-path
     (magent-live-test--first-elpa-directory pattern)))
  (magent-live-test--add-load-path magent-live-test--root-directory)
  (magent-live-test--add-load-path
   (expand-file-name "lisp" magent-live-test--root-directory)))

(defun magent-live-test--load-source-file (file)
  "Load FILE from the repository root, bypassing stale .elc files."
  (load (expand-file-name file magent-live-test--root-directory) nil t t))

(defconst magent-live-test--source-files
  (magent-test-source-files magent-live-test--root-directory)
  "Magent source files that live tests must load from this checkout.")

(defun magent-live-test--feature-source (feature)
  "Return the loaded source file for FEATURE, or nil."
  (cl-loop for entry in load-history
           when (member (cons 'provide feature) (cdr entry))
           return (file-truename (car entry))))

(defun magent-live-test--assert-repo-source-loaded ()
  "Fail unless every Magent feature was loaded from the repository root."
  (let ((root (file-name-as-directory
               (file-truename magent-live-test--root-directory)))
        mismatches)
    (dolist (file magent-live-test--source-files)
      (let* ((feature (intern (file-name-base file)))
             (source (magent-live-test--feature-source feature)))
        (unless (and source
                     (string-prefix-p root source))
          (push (format "%s loaded from %S" feature source) mismatches))))
    (when mismatches
      (ert-fail
       (format "Live test did not load Magent from repo %s: %s"
               root
               (string-join (nreverse mismatches) "; "))))))

(defun magent-live-test-reload-source ()
  "Reload Magent source files into the live Emacs instance."
  (interactive)
  (magent-live-test--prepare-load-path)
  (dolist (file magent-live-test--source-files)
    (magent-live-test--load-source-file file))
  (magent-live-test--assert-repo-source-loaded))

(defun magent-live-test--wait-until (predicate &optional timeout message)
  "Wait until PREDICATE returns non-nil, or fail after TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout 5.0)))
        value)
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05)
      (redisplay))
    (unless value
      (ert-fail (or message "Timed out waiting for live Magent condition")))
    value))

(defun magent-live-test--agent-shell-state-option-complete-p
    (state option-key complete-key)
  "Return non-nil when STATE finished OPTION-KEY as COMPLETE-KEY."
  (let ((getter (map-nested-elt state (list :agent-config option-key))))
    (or (not (functionp getter))
        (not (ignore-errors (funcall getter)))
        (map-elt state complete-key))))

(defun magent-live-test--agent-shell-bootstrap-complete-p (buffer)
  "Return non-nil when BUFFER's real agent-shell bootstrap is complete."
  (with-current-buffer buffer
    (and (map-elt agent-shell--state :initialized)
         (map-nested-elt agent-shell--state '(:session :id))
         (or (not (map-elt agent-shell--state :needs-authentication))
             (map-elt agent-shell--state :authenticated))
         (magent-live-test--agent-shell-state-option-complete-p
          agent-shell--state :default-model-id :set-model)
         (magent-live-test--agent-shell-state-option-complete-p
          agent-shell--state :default-session-mode-id :set-session-mode))))

(defun magent-live-test--agent-shell-runtime-session (buffer)
  "Return the Magent runtime session bound to agent-shell BUFFER."
  (with-current-buffer buffer
    (when-let* ((session-id
                 (map-nested-elt agent-shell--state '(:session :id)))
                (client (map-elt agent-shell--state :client))
                (scope (magent-acp--client-session-scope client session-id)))
      (or (magent-runtime-session-from-id session-id scope)
          (magent-acp--runtime-session-by-id session-id scope)))))

(defun magent-live-test--redact-sensitive-text (text)
  "Return TEXT with likely provider secrets redacted."
  (when (stringp text)
    (let ((redacted text))
      (dolist (pattern '("\\(Authorization:[ \t]*\\)[^\n\r]+"
                         "\\(api-key[\"':= \t]+\\)[^\"' \t\n\r,)}]+"
                         "\\(x-api-key:[ \t]*\\)[^\n\r]+"
                         "\\(Bearer[ \t]+\\)[A-Za-z0-9._~+/-]+"))
        (setq redacted
              (replace-regexp-in-string
               pattern "\\1[REDACTED]" redacted t t)))
      redacted)))

(defun magent-live-test--buffer-tail (name &optional limit)
  "Return redacted tail text from buffer NAME, or nil when absent."
  (when-let* ((buffer (get-buffer name)))
    (with-current-buffer buffer
      (magent-live-test--redact-sensitive-text
       (buffer-substring-no-properties
        (max (point-min) (- (point-max) (or limit 1200)))
        (point-max))))))

(defun magent-live-test--gptel-error-summary ()
  "Return a redacted, filtered `*gptel-log*' diagnostic summary."
  (when-let* ((tail (magent-live-test--buffer-tail "*gptel-log*" 6000)))
    (let* ((lines (split-string tail "\n" t))
           (interesting
            (cl-remove-if-not
             (lambda (line)
               (string-match-p
                (rx (or "error" "Error" "ERROR" "failed" "Failed"
                        "wrong-type" "json" "status" "HTTP"))
                line))
             lines)))
      (mapconcat #'identity
                 (last interesting (min 20 (length interesting)))
                 "\n"))))

(defun magent-live-test--repo-source-summary ()
  "Return the loaded source files for core Magent features."
  (list :magent (magent-live-test--feature-source 'magent)
        :llm-gptel (magent-live-test--feature-source 'magent-sampling-gptel)
        :agent-loop (magent-live-test--feature-source 'magent-agent-loop)
        :agent (magent-live-test--feature-source 'magent-agent)
        :runtime-api (magent-live-test--feature-source 'magent-runtime-api)
        :acp (magent-live-test--feature-source 'magent-acp)
        :agent-shell (magent-live-test--feature-source 'magent-agent-shell)))

(defun magent-live-test--sampling-diagnostic-summary ()
  "Return bounded transport metadata without prompts, outputs, or secrets."
  (list
   :log
   (when-let* ((buffer (get-buffer "*gptel-log*")))
     (with-current-buffer buffer
       (save-excursion
         (goto-char (point-max))
         (let ((end (point)) sections)
           (dotimes (_ 12)
             (when (re-search-backward "\"gptel\": \"\\([^\"]+\\)\"" nil t)
               (let ((type (match-string-no-properties 1))
                     (start (point)))
                 (push (list :type type :characters (- end start)
                             :timestamp
                             (save-excursion
                               (when (re-search-forward
                                      "\"timestamp\": \"\\([^\"]+\\)\"" end t)
                                 (match-string-no-properties 1))))
                       sections)
                 (setq end start))))
           sections))))
   :requests
   (when (boundp 'gptel--request-alist)
     (cl-loop for (handle . entry) in gptel--request-alist
              for fsm = (car entry)
              when (gptel-fsm-p fsm)
              collect
              (let* ((info (gptel-fsm-info fsm))
                     (context (plist-get info :context))
                     (pair (plist-get context :magent-native-context))
                     (state (cdr-safe pair)))
                (list :state (gptel-fsm-state fsm)
                      :process-status (and (processp handle)
                                           (process-status handle))
                      :http-status (plist-get info :http-status)
                      :stop-reason (plist-get info :stop-reason)
                      :usage (plist-get info :tokens)
                      :tool-pending (plist-get info :tool-pending)
                      :tool-count (length (plist-get info :tool-use))
                      :terminal-emitted (and (hash-table-p state)
                                             (gethash :terminal-emitted state))))))))

(defun magent-live-test--last-chat-stream-summary (&optional previous)
  "Summarize a logged chat stream without exposing generated text.
PREVIOUS selects that many responses before the last one."
  (when-let* ((buffer (get-buffer "*gptel-log*")))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-max))
        (when (re-search-backward "\"gptel\": \"response body\"" nil t (1+ (or previous 0)))
          (let ((end (save-excursion
                       (forward-line 1)
                       (if (re-search-forward "\"gptel\":" nil t)
                           (line-beginning-position) (point-max))))
                (chunks 0) (done 0) (malformed 0) (text 0) (reasoning 0)
                (tool-chunks 0) finishes errors last-chunks)
            (while (re-search-forward "^data: *\\(.*\\)$" end t)
              (let ((raw (match-string-no-properties 1)))
                (if (equal (string-trim raw) "[DONE]")
                    (cl-incf done)
                  (condition-case nil
                      (let* ((event (json-parse-string raw :object-type 'plist
                                                       :array-type 'array :null-object :null))
                             (choice (and (vectorp (plist-get event :choices))
                                          (> (length (plist-get event :choices)) 0)
                                          (aref (plist-get event :choices) 0)))
                             (delta (plist-get choice :delta))
                             (finish (plist-get choice :finish_reason)))
                        (cl-incf chunks)
                        (when (stringp (plist-get delta :content))
                          (cl-incf text (length (plist-get delta :content))))
                        (when (stringp (plist-get delta :reasoning_content))
                          (cl-incf reasoning (length (plist-get delta :reasoning_content))))
                        (when (plist-get delta :tool_calls) (cl-incf tool-chunks))
                        (when (stringp finish) (push finish finishes))
                        (when (plist-get event :error)
                          (push (magent-live-test--redact-sensitive-text
                                 (format "%S" (plist-get event :error))) errors))
                        (push (list :keys (cl-loop for (key _value) on event by #'cddr collect key)
                                    :index (plist-get choice :index) :finish finish
                                    :delta-keys (cl-loop for (key _value) on delta by #'cddr collect key))
                              last-chunks)
                        (setq last-chunks (seq-take last-chunks 3)))
                    ((json-error json-parse-error) (cl-incf malformed))))))
            (list :chunks chunks :done done :malformed malformed
                  :text-characters text :reasoning-characters reasoning
                  :tool-chunks tool-chunks :finish-reasons finishes
                  :errors errors :last-chunks (reverse last-chunks))))))))

(defun magent-live-test--sampling-connection-summary ()
  "Return selected connection facts without credentials or proxy addresses."
  (list :request-timeout magent-request-timeout
        :backend-type (type-of gptel-backend)
        :host (gptel-backend-host gptel-backend)
        :endpoint (gptel-backend-endpoint gptel-backend)
        :proxy-configured (and (stringp gptel-proxy) (not (string-empty-p gptel-proxy)))
        :environment-proxy-configured
        (cl-some (lambda (name) (and (getenv name) t))
                 '("HTTPS_PROXY" "https_proxy" "ALL_PROXY" "all_proxy"))
        :curl-timeouts
        (cl-loop for (flag value) on (append gptel-curl-extra-args
                                             (let ((args (gptel-backend-curl-args gptel-backend)))
                                               (when (listp args) args)))
                 when (member flag '("--max-time" "-m" "--connect-timeout"
                                     "--speed-time" "--speed-limit"))
                 collect (list flag (if (and (stringp value)
                                             (string-match-p "\\`[0-9.]+\\'" value))
                                        value "configured")))))

(defun magent-live-test--debug-state ()
  "Return compact live Magent state for assertion failures."
  (format (concat "processing=%S current-scope=%S"
                  " turn-active=%S turn-queue=%S session-scopes=%S"
                  " current-messages=%S current-turns=%S"
                  " timers=%S"
                  " log-tail=%S"
                  " messages-tail=%S backtrace-tail=%S gptel-summary=%S")
          (and (fboundp 'magent-runtime-processing-p)
               (magent-runtime-processing-p))
          (and (fboundp 'magent-session-current-scope)
               (magent-session-current-scope))
          (and (fboundp 'magent-runtime-queue-active-submissions)
               (magent-runtime-queue-active-submissions))
          (and (fboundp 'magent-runtime-queue-length)
               (magent-runtime-queue-length))
          (and (boundp 'magent-session--scoped-sessions)
               (hash-table-p magent-session--scoped-sessions)
               (let (scopes)
                 (maphash (lambda (scope session)
                            (push (list scope
                                        :messages
                                        (length
                                         (magent-session-context-view session 'transcript))
                                        :turns
                                        (length
                                         (magent-thread-turns
                                          (magent-session-thread-ledger
                                           session))))
                                  scopes))
                          magent-session--scoped-sessions)
                 (nreverse scopes)))
          (and (fboundp 'magent-session-get)
               (magent-session-context-view (magent-session-get) 'transcript)
               (length (magent-session-context-view
                        (magent-session-get) 'transcript)))
          (and (fboundp 'magent-session-get)
               (magent-session-thread-ledger (magent-session-get))
               (length
                (magent-thread-turns
                 (magent-session-thread-ledger (magent-session-get)))))
          (mapcar
           (lambda (timer)
             (list :idle (timer--idle-delay timer)
                   :until (ignore-errors (timer-until timer))
                   :function (let ((fn (timer--function timer)))
                               (cond
                                ((symbolp fn) fn)
                                ((byte-code-function-p fn) 'byte-code-function)
                                ((functionp fn) 'function)
                                (t (type-of fn))))))
           timer-list)
          (when (and (boundp 'magent-log-buffer-name)
                     (get-buffer magent-log-buffer-name))
            (with-current-buffer magent-log-buffer-name
              (buffer-substring-no-properties
               (max (point-min) (- (point-max) 1200))
               (point-max))))
          (magent-live-test--buffer-tail "*Messages*" 2000)
          (magent-live-test--buffer-tail "*Backtrace*" 2000)
          (magent-live-test--gptel-error-summary)))

(defun magent-live-test--async-status-path ()
  "Return a fresh status path for an async live test run."
  (expand-file-name
   (format "magent-live-test-%s-%d.el"
           (format-time-string "%Y%m%d-%H%M%S")
           (emacs-pid))
   temporary-file-directory))

(defun magent-live-test--write-async-status (file status &rest fields)
  "Write STATUS and FIELDS to FILE as a readable Lisp plist."
  (let ((payload (append (list :status status
                               :updated-at (format-time-string "%FT%T%z")
                               :pid (emacs-pid))
                         fields)))
    (with-temp-file file
      (let ((print-length nil)
            (print-level nil))
        (prin1 payload (current-buffer))
        (insert "\n")))))

(defun magent-live-test--append-trace (phase &rest fields)
  "Append PHASE and FIELDS to `magent-live-test--trace-file'."
  (when magent-live-test--trace-file
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents magent-live-test--trace-file)
          (goto-char (point-max))
          (let ((print-length 12)
                (print-level 4))
            (prin1 (append (list :phase phase
                                 :time (format-time-string "%FT%T%z")
                                 :pid (emacs-pid))
                           fields)
                   (current-buffer))
            (insert "\n"))
          (write-region (point-min) (point-max)
                        magent-live-test--trace-file nil 'silent))
      (error nil))))

(defun magent-live-test--trace-summary (info)
  "Return a compact, non-secret summary for gptel INFO."
  (let* ((data (and (listp info) (plist-get info :data)))
         (messages (and (listp data) (plist-get data :messages)))
         (tools (and (listp data) (plist-get data :tools))))
    (list :backend (and (plist-get info :backend)
                        (ignore-errors
                          (gptel-backend-name (plist-get info :backend))))
          :model (plist-get info :model)
          :stream (plist-get info :stream)
          :data-keys (and (listp data)
                          (cl-loop for (key _value) on data by #'cddr
                                   collect key))
          :messages (and (vectorp messages) (length messages))
          :tools (and (vectorp tools) (length tools))
          :json-bytes (and (listp data)
                           (ignore-errors
                             (length
                              (encode-coding-string
                               (gptel--json-encode data) 'utf-8))))
          :log-level (and (boundp 'gptel-log-level) gptel-log-level))))

(defun magent-live-test--trace-gptel-request (orig-fn &rest args)
  "Trace ORIG-FN gptel request call with ARGS."
  (let ((keys (cl-loop for (key _value) on (cdr args) by #'cddr
                       when (keywordp key)
                       collect key)))
    (magent-live-test--append-trace
     'gptel-request :event 'enter :keys keys)
    (prog1 (apply orig-fn args)
      (magent-live-test--append-trace
       'gptel-request :event 'leave :keys keys))))

(defun magent-live-test--trace-realize-query (orig-fn fsm)
  "Trace ORIG-FN `gptel--realize-query' for FSM."
  (magent-live-test--append-trace 'gptel-realize-query :event 'enter)
  (prog1 (funcall orig-fn fsm)
    (magent-live-test--append-trace
     'gptel-realize-query
     :event 'leave
     :info (magent-live-test--trace-summary (gptel-fsm-info fsm)))))

(defun magent-live-test--trace-handle-wait (orig-fn fsm)
  "Trace ORIG-FN `gptel--handle-wait' for FSM."
  (let ((use-curl (and (boundp 'gptel-use-curl) gptel-use-curl)))
    (magent-live-test--append-trace
     'gptel-handle-wait :event 'enter :use-curl use-curl)
    (prog1 (funcall orig-fn fsm)
      (magent-live-test--append-trace
       'gptel-handle-wait :event 'leave :use-curl use-curl))))

(defun magent-live-test--trace-curl-get-response (orig-fn fsm)
  "Trace ORIG-FN `gptel-curl-get-response' for FSM."
  (magent-live-test--append-trace
   'gptel-curl-get-response
   :event 'enter
   :info (magent-live-test--trace-summary (gptel-fsm-info fsm)))
  (prog1 (funcall orig-fn fsm)
    (magent-live-test--append-trace
     'gptel-curl-get-response
     :event 'leave
     :info (magent-live-test--trace-summary (gptel-fsm-info fsm)))))

(defun magent-live-test--trace-curl-get-args (orig-fn info &rest args)
  "Trace ORIG-FN `gptel-curl--get-args' for INFO and ARGS."
  (magent-live-test--append-trace
   'gptel-curl-get-args
   :event 'enter
   :info (magent-live-test--trace-summary info))
  (let ((result (apply orig-fn info args)))
    (magent-live-test--append-trace
     'gptel-curl-get-args
     :event 'leave
     :arg-count (length result)
     :url (car (last result)))
    result))

(defun magent-live-test--trace-make-process (orig-fn &rest args)
  "Trace ORIG-FN `make-process' call with ARGS."
  (let* ((name (plist-get args :name))
         (command (plist-get args :command)))
    (magent-live-test--append-trace
     'make-process
     :event 'enter
     :name name
     :argv0 (car-safe command)
     :argc (length command))
    (let ((process (apply orig-fn args)))
      (magent-live-test--append-trace
       'make-process
       :event 'leave
       :name name
       :process (and (processp process) (process-name process)))
      process)))

(defun magent-live-test-install-trace (&optional file)
  "Install gptel request tracing and write events to FILE."
  (interactive)
  (setq magent-live-test--trace-file
        (or file
            (expand-file-name "magent-live-trace.el"
                              temporary-file-directory)))
  (with-temp-file magent-live-test--trace-file)
  (unless magent-live-test--trace-installed
    (advice-add 'gptel-request
                :around #'magent-live-test--trace-gptel-request)
    (advice-add 'gptel--realize-query
                :around #'magent-live-test--trace-realize-query)
    (advice-add 'gptel--handle-wait
                :around #'magent-live-test--trace-handle-wait)
    (advice-add 'gptel-curl-get-response
                :around #'magent-live-test--trace-curl-get-response)
    (advice-add 'gptel-curl--get-args
                :around #'magent-live-test--trace-curl-get-args)
    (advice-add 'make-process
                :around #'magent-live-test--trace-make-process)
    (setq magent-live-test--trace-installed t))
  magent-live-test--trace-file)

(defun magent-live-test--short-text (value &optional width)
  "Return VALUE as one line, truncated to WIDTH columns."
  (let ((text (cond
               ((null value) nil)
               ((stringp value) value)
               (t (format "%S" value)))))
    (when text
      (truncate-string-to-width
       (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " text))
       (or width 240) nil nil "..."))))

(defsubst magent-live-test--transcript-role (entry)
  "Return transcript ENTRY's role."
  (cdr (assq 'role entry)))

(defsubst magent-live-test--transcript-content (entry)
  "Return transcript ENTRY's content."
  (cdr (assq 'content entry)))

(defun magent-live-test--latest-assistant-message (messages)
  "Return the newest assistant message from MESSAGES."
  (cl-find-if (lambda (msg) (eq (magent-live-test--transcript-role msg) 'assistant))
              (reverse messages)))

(defun magent-live-test--latest-tool-message (messages &optional name)
  "Return the newest tool message from MESSAGES, optionally matching NAME."
  (cl-find-if
   (lambda (msg)
     (and (eq (magent-live-test--transcript-role msg) 'tool)
          (or (null name)
              (equal (plist-get (magent-live-test--transcript-content msg) :name) name))))
   (reverse messages)))

(defun magent-live-test--turn-state ()
  "Return compact state for the currently running live turn."
  (let* ((session (and (fboundp 'magent-session-get)
                       (ignore-errors (magent-session-get))))
         (messages (and session (magent-session-context-view session 'transcript)))
         (last-msg (car (last messages)))
         (assistant-msg (magent-live-test--latest-assistant-message messages))
         (tool-msg (magent-live-test--latest-tool-message messages))
         (submission
          (cl-find-if
           (lambda (entry)
             (let ((runtime (magent-runtime-submission-runtime-session entry)))
               (and (magent-runtime-session-p runtime)
                    (eq session
                        (magent-runtime-session-magent-session runtime)))))
           (magent-runtime-queue-active-submissions)))
         (loop (and submission
                    (magent-runtime-submission-handle submission))))
    (list :processing (and (fboundp 'magent-runtime-processing-p)
                           (magent-runtime-processing-p))
          :turn-active (and submission t)
          :turn-pending (and (fboundp 'magent-runtime-queue-pending-p)
                             (magent-runtime-queue-pending-p))
          :loop-status (and (fboundp 'magent-agent-loop-p)
                            (magent-agent-loop-p loop)
                            (magent-agent-loop-status loop))
          :loop-error (and (fboundp 'magent-agent-loop-p)
                           (magent-agent-loop-p loop)
                           (magent-agent-loop-error loop))
          :message-count (length messages)
          :roles (vconcat (mapcar (lambda (msg)
                                     (symbol-name (magent-live-test--transcript-role msg)))
                                   messages))
          :last-role (and last-msg (magent-live-test--transcript-role last-msg))
          :last-content (magent-live-test--short-text
                         (and last-msg (magent-live-test--transcript-content last-msg)))
          :assistant (magent-live-test--short-text
                      (and assistant-msg
                           (magent-live-test--transcript-content assistant-msg)))
          :tool (and tool-msg
                     (let ((content (magent-live-test--transcript-content tool-msg)))
                       (list :name (plist-get content :name)
                             :result (magent-live-test--short-text
                                      (plist-get content :result))))))))

(defun magent-live-test--reset-async-runtime ()
  "Reset Magent globals for an async live diagnostic run."
  (magent-live-test-reload-source)
  (setq magent-log-buffer-name "*magent-live-test-log*"
        magent-audit-buffer-name "*magent-live-test-audit*"
        magent-session-directory (make-temp-file "magent-live-sessions-" t)
        magent-audit nil
        magent-enable-capabilities nil
        magent-bypass-permission nil
        magent--current-session nil
        magent-runtime-queue--active nil
        magent-runtime-queue--pending nil
        magent-runtime-api--sessions (make-hash-table :test #'equal)
        magent-session--current-scope 'global
        magent-session--scoped-sessions (make-hash-table :test #'equal)
        magent-runtime--active-project-scope nil
        magent-load-custom-agents nil)
  (magent-live-test--kill-magent-test-buffers)
  (magent-session-activate 'global))

(defun magent-live-test--allow-once (request)
  "Resolve test approval REQUEST as one invocation only."
  (magent-approval-resolve-request
   (plist-get request :request-id) 'allow-once))

(defun magent-live-test--submit-prompt (prompt &optional approval-provider)
  "Submit PROMPT through the supported runtime and return its session.
APPROVAL-PROVIDER is captured in the request for asynchronous tool calls."
  (let ((runtime-session (magent-runtime-session-current)))
    (magent-runtime-submit runtime-session prompt
                           :approval-provider approval-provider)
    runtime-session))

(defun magent-live-test--async-real-kind (selector)
  "Return async real diagnostic kind for SELECTOR, or nil."
  (pcase selector
    ('magent-live-test-real-simple-prompt 'simple)
    ('magent-live-test-real-emacs-eval-tool 'emacs-eval-tool)
    (_ nil)))

(defun magent-live-test-run-real-async (kind &optional status-file timeout)
  "Start a non-blocking real live diagnostic of KIND.
KIND is `simple' or `emacs-eval-tool'.  Write status to STATUS-FILE and
return that path."
  (let* ((file (or status-file (magent-live-test--async-status-path)))
         (timeout (or timeout
                      (pcase kind
                        ('emacs-eval-tool 240)
                        (_ 150))))
         (deadline (+ (float-time) timeout))
         runtime-session
         timer)
    (setq magent-live-test--async-status-file file)
    (condition-case err
        (progn
          (magent-live-test--reset-async-runtime)
          (magent-live-test--require-real-gptel)
          (pcase kind
            ('simple
             (setq magent-enable-tools nil
                   magent-include-reasoning 'ignore)
             (setq runtime-session
                   (magent-live-test--submit-prompt
                    "Reply with exactly MAGENT_LIVE_OK and no other text.")))
            ('emacs-eval-tool
             (setq magent-enable-tools '(emacs_eval)
                   magent-bypass-permission t
                   magent-include-reasoning 'ignore)
             (setq runtime-session
                   (magent-live-test--submit-prompt
                    (concat
                     "Use the emacs_eval tool exactly once to evaluate this "
                     "Emacs Lisp form: (+ 20 22). After the tool result, "
                     "reply exactly MAGENT_TOOL_OK=42 and no other text. "
                     "Do not answer from memory; call the tool.")
                    #'magent-live-test--allow-once)))
            (_ (error "Unknown async live diagnostic kind: %S" kind)))
          (magent-live-test--write-async-status
           file 'running
           :kind kind
           :phase 'dispatched
           :debug-on-error debug-on-error
           :repo-source (magent-live-test--repo-source-summary)
           :state (magent-live-test--turn-state))
          (cl-labels
              ((finish
                (status &rest fields)
                (when timer
                  (cancel-timer timer)
                  (setq timer nil))
                (apply #'magent-live-test--write-async-status
                       file status
                       :kind kind
                       :repo-source (magent-live-test--repo-source-summary)
                       fields))
               (poll
                ()
                (condition-case poll-err
                    (let* ((state (magent-live-test--turn-state))
                           (session (magent-session-get))
                           (messages (magent-session-context-view session 'transcript))
                           (assistant-msg
                            (magent-live-test--latest-assistant-message
                             messages))
                           (assistant
                            (and assistant-msg
                                 (magent-live-test--transcript-content assistant-msg)))
                           (tool-msg
                            (magent-live-test--latest-tool-message
                             messages "emacs_eval"))
                           (tool-content
                            (and tool-msg (magent-live-test--transcript-content tool-msg)))
                           (processing (plist-get state :processing)))
                      (cond
                       ((and (eq kind 'simple)
                             (stringp assistant)
                             (string-match-p "MAGENT_LIVE_OK" assistant))
                        (finish 'passed :state state))
                       ((and (eq kind 'emacs-eval-tool)
                             (stringp assistant)
                             (string-match-p "MAGENT_TOOL_OK=42" assistant)
                             tool-msg
                             (equal (plist-get tool-content :result) "42"))
                        (finish 'passed :state state))
                       ((and (not processing) assistant)
                        (finish 'failed
                                :error "Live turn finished without expected output"
                                :state state
                                :debug-state (magent-live-test--debug-state)))
                       ((>= (float-time) deadline)
                        (when (and runtime-session processing)
                          (ignore-errors
                            (magent-runtime-cancel runtime-session)))
                        (finish 'timeout
                                :error "Timed out waiting for live turn"
                                :state state
                                :debug-state (magent-live-test--debug-state)))
                       (t
                        (magent-live-test--write-async-status
                         file 'running
                         :kind kind
                         :phase (plist-get state :loop-status)
                         :state state))))
                  (error
                   (finish 'failed
                           :error (error-message-string poll-err)
                           :debug-state (magent-live-test--debug-state))))))
            (setq timer (run-at-time 1 1 #'poll)))
          file)
      (error
       (magent-live-test--write-async-status
        file 'failed
        :kind kind
        :repo-source (magent-live-test--repo-source-summary)
        :error (error-message-string err)
        :debug-state (magent-live-test--debug-state))
       file))))

(defun magent-live-test--wait-for-assistant (&optional timeout)
  "Wait for a completed assistant message and return its text."
  (magent-live-test--wait-until
   (lambda ()
     (let* ((session (magent-session-get))
            (messages (magent-session-context-view session 'transcript))
            (last-msg (car (last messages)))
            (content (and last-msg (magent-live-test--transcript-content last-msg))))
       (and (not (magent-runtime-processing-p))
            (eq (and last-msg (magent-live-test--transcript-role last-msg)) 'assistant)
            (stringp content)
            (not (string-empty-p (string-trim content)))
            content)))
   (or timeout 120)
   (format "Timed out waiting for a live assistant response: %s"
           (magent-live-test--debug-state))))

(defun magent-live-test--require-real-gptel ()
  "Fail with a clear message unless live gptel is configured."
  (require 'gptel)
  (unless (and (boundp 'gptel-backend) gptel-backend)
    (ert-fail "No live `gptel-backend' is configured in the running Emacs"))
  (unless (and (boundp 'gptel-model) gptel-model)
    (ert-fail "No live `gptel-model' is configured in the running Emacs")))

(defun magent-live-test--kill-magent-test-buffers ()
  "Kill live-test Magent buffers left by previous runs."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*magent-live-test" (buffer-name buffer))
      (kill-buffer buffer))))

(defmacro magent-live-test--with-isolated-runtime (&rest body)
  "Run BODY with isolated Magent session, audit, and runtime state."
  (declare (indent 0))
  `(let* ((magent-log-buffer-name "*magent-live-test-log*")
          (magent-audit-buffer-name "*magent-live-test-audit*")
          (magent-session-directory (make-temp-file "magent-live-sessions-" t))
          (magent-audit nil)
          (magent-enable-capabilities nil)
          (magent-bypass-permission nil)
          (magent--current-session nil)
          (magent-runtime-queue--active nil)
          (magent-runtime-queue--pending nil)
          (magent-runtime-queue--arbiter-active nil)
          (magent-runtime-queue--arbiter-pending nil)
          (magent-runtime-queue--arbiter-bootstrap-complete t)
          (magent-runtime-queue--arbiter-ticket-adapters
           (make-hash-table :test #'eq))
          (magent-runtime-api--sessions (make-hash-table :test #'equal))
          (magent-session--current-scope 'global)
          (magent-session--scoped-sessions (make-hash-table :test #'equal))
          (magent-runtime--active-project-scope nil)
          (magent-load-custom-agents nil))
     (unwind-protect
         (progn
           (magent-live-test--kill-magent-test-buffers)
           (magent-session-activate 'global)
           ,@body)
       (dolist (submission (magent-runtime-queue-active-submissions))
         (when-let* ((runtime-session
                      (magent-runtime-submission-runtime-session submission)))
           (ignore-errors (magent-runtime-cancel runtime-session))))
       (magent-live-test--kill-magent-test-buffers)
       (when (file-directory-p magent-session-directory)
         (delete-directory magent-session-directory t)))))

(ert-deftest magent-live-test-session-saves-coalesce-streaming-updates ()
  "Real timers coalesce streaming updates and retain terminal session data."
  :tags '(:magent-live-smoke)
  (require 'magent-session)
  ;; A previous live test can leave one coalesced save timer scheduled.  It
  ;; would still fire inside this test's measurement window, because the timer
  ;; reads the dynamically bound pending list, and the resulting early save is
  ;; indistinguishable from the measured latency.
  (when (timerp magent-session--save-timer)
    (cancel-timer magent-session--save-timer))
  (let* ((magent-session-directory (make-temp-file "magent-live-save-" t))
         (magent-session--pending-saves nil)
         (magent-session--save-timer nil)
         (magent-session--current-scope 'global)
         (magent-session-save-idle-delay 0.1)
         (first (magent-session-create :id "stream-first"))
         (second (magent-session-create :id "stream-second"))
         (sessions (list first second))
         (save (symbol-function 'magent-session-save-for-session))
         (chunks 0)
         (saves 0)
         (started (float-time))
         first-save producer entries)
    (unwind-protect
        (progn
          (dolist (session sessions)
            (let* ((thread (magent-session-thread-ledger session))
                   (turn (magent-thread-create-turn thread "Stream"))
                   (item (magent-thread-start-item
                          thread (magent-thread-turn-id turn) 'message
                          :role 'assistant :content "")))
              (push (list session thread turn item) entries)))
          (cl-letf (((symbol-function 'magent-session-save-for-session)
                     (lambda (session scope)
                       (when (memq session sessions)
                         (cl-incf saves)
                         (unless first-save
                           (setq first-save (- (float-time) started))))
                       (funcall save session scope))))
            (setq started (float-time)
                  producer
                  (run-at-time
                   0 0.02
                   (lambda ()
                     (cl-incf chunks)
                     (dolist (entry entries)
                       (pcase-let ((`(,session ,thread ,_turn ,item) entry))
                         (magent-thread-append-item-content thread item "x")
                         (magent-session-save-deferred-for-session session 'global)))
                     (when (= chunks 40)
                       (cancel-timer producer)))))
            (magent-live-test--wait-until
             (lambda () (and (= chunks 40) (null magent-session--pending-saves)))
             5 "Streaming saves did not finish")
            (should (>= first-save 0.09))
            (should (> saves 2))
            (should (< saves 40))
            (dolist (entry entries)
              (pcase-let ((`(,session ,thread ,turn ,item) entry))
                (if (eq session first)
                    (progn
                      (magent-thread-complete-item thread item)
                      (magent-thread-complete-turn thread (magent-thread-turn-id turn))
                      (magent-session-save-for-session session 'global))
                  (magent-thread-cancel-item thread item "Cancelled")
                  (magent-thread-interrupt-turn thread (magent-thread-turn-id turn))
                  (magent-session-save-deferred-for-session session 'global))))
            (magent-live-test--wait-until
             (lambda () (null magent-session--pending-saves))
             5 "Interrupted session was not saved"))
          (dolist (entry entries)
            (pcase-let* ((`(,session ,_thread ,turn ,item) entry)
                         (file (expand-file-name
                                (concat (magent-session-id session) ".json")
                                (magent-session--scope-storage-directory 'global)))
                         (loaded (plist-get (magent-session-read-file file) :session))
                         (restored (magent-thread-find-turn
                                    (magent-session-thread-ledger loaded)
                                    (magent-thread-turn-id turn)))
                         (restored-item (cl-find (magent-thread-item-id item)
                                                (magent-thread-turn-items restored)
                                                :key #'magent-thread-item-id
                                                :test #'equal)))
              (should (eq (magent-thread-turn-status restored)
                          (if (eq session first) 'completed 'interrupted)))
              (should (equal (magent-thread-item-content restored-item)
                             (make-string 40 ?x))))))
      (when (timerp producer) (cancel-timer producer))
      (dolist (session sessions)
        (magent-session--cancel-deferred-save-for-session session))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-live-test-action-mode-line-counts ()
  "Real Action lifecycles update counts and clearing preserves saved sessions."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (magent-runtime-ensure-initialized)
  (magent-live-test--with-isolated-runtime
    (let ((magent-action--registry nil)
          (magent-action-session--active-invocations (make-hash-table :test #'equal))
          (magent-action-mode-line--invocations (make-hash-table :test #'eq))
          (magent-action-mode-line-label "M")
          (magent-action-session-directory nil)
          (default-directory (file-name-as-directory magent-session-directory))
          (was-enabled magent-action-mode-line-mode)
          completions running)
      (unwind-protect
          (progn
            (magent-action-mode-line-mode 1)
            (magent-action-register
             "status-counts" :exposure '(interactive) :session-policy 'isolated
             :workflow
             (iter-lambda (_invocation)
               (magent-workflow-callback
                   "Wait for result"
                   (lambda (done)
                     (push done completions)
                     #'ignore))))
            (dotimes (_ 3)
              (setq running (magent-action-run "status-counts")))
            (setq completions (nreverse completions))
            (funcall (nth 0 completions) 'completed "Done")
            (funcall (nth 1 completions) 'failed "Expected test failure")
            (should (equal (substring-no-properties
                            (magent-action-mode-line--render))
                           " (M: 1, 1, 1) "))
            (should (string-match-p "Expected test failure"
                                    (magent-action-mode-line--tooltip)))
            (let ((files (magent-session-list-action-files "status-counts")))
              (should (= (length files) 3))
              (magent-action-mode-line-clear-results)
              (should (equal (magent-session-list-action-files "status-counts")
                             files)))
            (should (equal (substring-no-properties
                            (magent-action-mode-line--render))
                           " (M: 1, 0, 0) "))
            (magent-action-cancel running)
            (should (equal (substring-no-properties
                            (magent-action-mode-line--render))
                           " (M: 0, 0, 0) ")))
        (when (and running
                   (eq (magent-action-invocation-status running) 'active))
          (magent-action-cancel running))
        (magent-action-mode-line-mode (if was-enabled 1 -1))))))

(ert-deftest magent-live-test-doctor-mx-shows-live-progress-buffer ()
  "Run the Doctor M-x path with visible progress and a retained result."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (magent-live-test--with-isolated-runtime
    (let ((diagnosis (concat "* Diagnosis\n** Summary\nHealthy\n"
                             "** Findings\n- None\n"
                             "** Recommended Actions\n- None\n"
                             "** Limitations\n- Stub transport"))
          (magent-bypass-permission t)
          buffer)
      (unwind-protect
          (progn
            (when-let* ((stale (get-buffer "*Magent Doctor*")))
              (kill-buffer stale))
            (cl-letf (((symbol-function 'magent-sampling-gptel-sample)
                       (lambda (request)
                         (run-at-time
                          0.05 nil
                          (lambda ()
                            (funcall
                             (magent-sampling-request-callback request)
                             (magent-sampling-event-create
                              'completed :text diagnosis))))
                         nil)))
              (should (commandp 'magent-action-run-doctor))
              (magent-action-run-doctor)
              (setq buffer (get-buffer "*Magent Doctor*"))
              (should (buffer-live-p buffer))
              (with-current-buffer buffer
                (should (derived-mode-p 'org-mode))
                (should buffer-read-only)
                (goto-char (point-min))
                (should (search-forward "Status: Running" nil t))
                (should (search-forward "* Environment\n** Runtime" nil t))
                (should (search-forward "Magent version" nil t))
                (should (search-forward "** Doctor model" nil t))
                (goto-char (point-min))
                (should (search-forward "* Tasks" nil t))
                (should (search-forward
                         "Probe results are bounded and redacted" nil t))
                (should (search-forward "** DONE probe" nil t))
                (should-not (search-forward "Used in diagnosis:" nil t)))
              (magent-live-test--wait-until
               (lambda ()
                 (with-current-buffer buffer
                   (save-excursion
                     (goto-char (point-min))
                     (search-forward "Status: Completed" nil t))))
               5
               "M-x Doctor did not complete in its progress buffer")
              (with-current-buffer buffer
                (should (looking-at-p "\\* Diagnosis"))
                (goto-char (point-min))
                (should (search-forward "* Diagnosis" nil t))
                (should (search-forward "Healthy" nil t))
                (should-not (invisible-p (1- (point)))))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest magent-live-test-loop-runs-emacs-eval-and-continues ()
  "Run a live Magent turn through loop tool execution and continuation."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (require 'gptel)
  (require 'gptel-openai)
  (magent-live-test--with-isolated-runtime
    (let ((call-count 0)
          (final-response nil)
          (gptel-backend (gptel-make-openai "magent-live-stub"
                                           :key "test-key"))
          (gptel-model 'gpt-4o-mini)
          (magent-bypass-permission t)
          (magent-enable-tools '(emacs_eval)))
      (cl-letf (((symbol-function 'magent-capability-capture-context) (lambda () nil))
                ((symbol-function 'gptel-request)
                 (lambda (_prompt &rest kwargs)
                   (cl-incf call-count)
                   (let ((callback (plist-get kwargs :callback)))
                     (pcase call-count
                       (1
                        (let* ((tool-spec
                                (cl-find-if
                                 (lambda (tool)
                                   (equal (gptel-tool-name tool) "emacs_eval"))
                                 gptel-tools))
                               (args '(:sexp "(+ 20 22)"
                                             :reason "verify child eval"))
                               (raw-call (list :id "call_live_1"
                                               :name "emacs_eval"
                                               :args args))
                               (info (list :content ""
                                           :tool-use (list raw-call))))
                          (run-at-time
                           0 nil
                           (lambda ()
                             (funcall callback "Checking buffers. " info)
                             (funcall callback
                                      (cons 'tool-call
                                            (list (list tool-spec args nil raw-call)))
                                      info)))))
                       (2
                        (let ((info (list :content "Done.")))
                          (run-at-time
                           0 nil
                           (lambda ()
                             (funcall callback "Done." info)
                             (funcall callback t info)))))
                       (_
                        (run-at-time
                         0 nil
                         (lambda ()
                           (funcall callback nil
                                    (list :error "unexpected extra request")))))))
                   nil)))
        (magent-live-test--submit-prompt
         "evaluate in a disposable child"
         #'magent-live-test--allow-once)
        (magent-live-test--wait-until
         (lambda ()
           (when (not (magent-runtime-processing-p))
             (let* ((session (magent-session-get))
                    (messages (magent-session-context-view session 'transcript))
                    (assistant-msg
                     (cl-find-if
                      (lambda (msg)
                        (eq (magent-live-test--transcript-role msg) 'assistant))
                      (reverse messages))))
               (when assistant-msg
                 (setq final-response
                       (magent-live-test--transcript-content assistant-msg))))))
         20
         (format "Magent live loop tool turn did not finish: %s"
                 (magent-live-test--debug-state)))
        (should (equal final-response "Done."))
        (should (= call-count 2))
        (let* ((messages (magent-session-context-view
                          (magent-session-get) 'transcript))
               (tool-msg (cl-find-if
                          (lambda (msg) (eq (magent-live-test--transcript-role msg) 'tool))
                          messages))
               (tool-content (magent-live-test--transcript-content tool-msg)))
          (should (equal (mapcar #'magent-live-test--transcript-role messages)
                         '(user assistant tool assistant)))
          (should tool-msg)
          (should (equal (plist-get tool-content :id) "call_live_1"))
          (should (equal (plist-get tool-content :name) "emacs_eval"))
          (should (equal (plist-get tool-content :result) "42")))))))

(ert-deftest magent-live-test-edit-buffer-action-edits-only-selected-region ()
  "Run the interactive edit Action through the live tool loop."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (require 'gptel-openai)
  (magent-live-test--with-isolated-runtime
    (with-temp-buffer
      (insert "same\nsame")
      (goto-char 6)
      (let ((transient-mark-mode t)
            (gptel-backend (gptel-make-openai "magent-live-edit" :key "test-key"))
            (gptel-model 'gpt-4o-mini)
            (revision (magent-tools-buffer-revision))
            (calls 0)
            completion)
        (set-mark (point-max))
        (activate-mark)
        (magent-runtime-ensure-initialized)
        (cl-letf
            (((symbol-function 'gptel-request)
              (lambda (_prompt &rest kwargs)
                (cl-incf calls)
                (let ((callback (plist-get kwargs :callback)))
                  (if (= calls 1)
                      (let* ((tool (car gptel-tools))
                             (args (list :old_text "same" :new_text "changed"
                                         :expected_revision revision))
                             (call (list :id "call_edit_region" :name "edit_buffer"
                                         :args args))
                             (info (list :content "" :tool-use (list call))))
                        (should (equal (mapcar #'gptel-tool-name gptel-tools)
                                       '("edit_buffer")))
                        (run-at-time
                         0 nil
                         (lambda ()
                           (funcall callback
                                    (cons 'tool-call (list (list tool args nil call)))
                                    info))))
                    (run-at-time 0 nil callback t '(:content "Edited."))))
                nil)))
          (magent-action-run
           "edit-buffer" :argument "Change the selected text"
           :on-complete (lambda (status result)
                          (setq completion (list status result))))
          (magent-live-test--wait-until (lambda () completion))
          (ert-info ((magent-execution-result-content-string (cadr completion)))
            (should (eq (car completion) 'completed)))
          (should (= calls 2))
          (should (equal (buffer-string) "same\nchanged")))))))

(ert-deftest magent-live-test-continue-interrupted-turn ()
  "Run explicit continuation through the session queue and sampling adapter."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (require 'gptel-openai)
  (magent-live-test--with-isolated-runtime
    (magent-runtime-ensure-initialized)
    (let* ((runtime (magent-runtime-session-current))
           (session (magent-runtime-session-magent-session runtime))
           (thread (magent-session-thread-ledger session))
           (original (magent-thread-create-turn thread "Test recovery"))
           (gptel-backend (gptel-make-openai "magent-live-continue" :key "test-key"))
           (gptel-model 'gpt-4o-mini)
           (calls 0)
           completion)
      (magent-session-reconcile-after-restart session)
      (cl-letf (((symbol-function 'gptel-request)
                 (lambda (_prompt &rest kwargs)
                   (cl-incf calls)
                   (run-at-time 0 nil (plist-get kwargs :callback)
                                t '(:content "Continued."))
                   nil)))
        (magent-action-invoke
         "continue" runtime :on-complete
         (lambda (status result) (setq completion (list status result))))
        (magent-live-test--wait-until (lambda () completion)))
      (ert-info ((magent-execution-result-content-string (cadr completion)))
        (should (eq (car completion) 'completed)))
      (should (= calls 1))
      (let ((continued (car (last (magent-thread-turns thread)))))
        (should (eq (magent-thread-turn-status continued) 'completed))
        (should (equal (plist-get (magent-thread-turn-metadata continued) :continued-from)
                       (magent-thread-turn-id original)))))))

(ert-deftest magent-live-test-command-answer-snapshots-live-buffer ()
  "Run a terminal Answer Step with one immutable live-buffer resource."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (magent-live-test--with-isolated-runtime
    (let* ((magent-action--registry nil)
           (magent-action--active-invocations
            (make-hash-table :test #'eq))
           (runtime-session
            (magent-runtime-session-create
             :id "magent-live-command"
             :scope 'global
             :magent-session (magent-session-create)))
           submitted
           completion)
      (with-current-buffer
          (get-buffer-create "*magent-live-test-command-context*")
        (erase-buffer)
        (insert "snapshot before submission")
        (let ((context-buffer (current-buffer)))
          (magent-action-register
           "live-buffer-context"
           :description "Exercise command Answer buffer context."
           :session-policy 'current
           :workflow
           (iter-lambda (_invocation)
             (magent-workflow-answer
                 "Inspect live buffer"
                 "Inspect the attached live buffer."
               :buffers (list context-buffer))))
          (cl-letf (((symbol-function 'magent-runtime-submit)
                     (lambda (session prompt &rest args)
                       (setq submitted (list session prompt args))
                       (funcall (plist-get args :on-complete)
                                'completed
                                (magent-execution-result-completed "done"))
                       "magent-live-submission")))
            (magent-action-invoke
             "live-buffer-context" runtime-session
             :on-complete
             (lambda (status result)
               (setq completion (list status result)))))
          (insert " changed after submission")
          (let* ((metadata (plist-get (nth 2 submitted) :turn-metadata))
                 (blocks (plist-get metadata :content-blocks))
                 (resource (alist-get 'resource (aref blocks 1)))
                 (snapshot (alist-get 'text resource)))
            (should (eq (car submitted) runtime-session))
            (should (equal (cadr submitted)
                           "Inspect the attached live buffer."))
            (should (= (length blocks) 2))
            (should (equal (alist-get 'text (aref blocks 0))
                           "Inspect the attached live buffer."))
            (should (string-match-p "snapshot before submission" snapshot))
            (should-not (string-match-p "changed after submission" snapshot))
            (should (eq (car completion) 'completed))
            (should (equal
                     (magent-execution-result-content-string (cadr completion))
                     "done"))))))))

(ert-deftest magent-live-test-agent-shell-fork-clones-runtime-history ()
  "Fork a real agent-shell session through Magent's in-process ACP client."
  :tags '(:magent-live-smoke)
  (require 'magent)
  (skip-unless (require 'agent-shell nil t))
  (magent-live-test--with-isolated-runtime
    (let* ((agent-shell-prefer-viewport-interaction nil)
           (agent-shell-show-welcome-message nil)
           (magent-agent-shell-session-strategy 'new)
           (agent-shell-session-strategy 'new)
           (default-directory magent-live-test--root-directory)
           (config (magent-agent-shell-make-config))
           source-buffer
           fork-buffer)
      (unwind-protect
          (progn
            (setq source-buffer
                  (agent-shell-start :config config))
            (magent-live-test--wait-until
             (lambda ()
               (and (buffer-live-p source-buffer)
                    (with-current-buffer source-buffer
                      (and (magent-live-test--agent-shell-bootstrap-complete-p
                            source-buffer)
                           (not (map-elt agent-shell--state
                                         :active-requests))
                           (map-elt agent-shell--state
                                    :supports-session-fork)
                           (map-nested-elt agent-shell--state
                                           '(:session :id))))))
             10
             "Magent source agent-shell did not finish initialization")
            (let* ((source-runtime
                    (magent-live-test--agent-shell-runtime-session
                     source-buffer))
                   (source-session
                    (magent-runtime-session-magent-session source-runtime))
                   (source-thread
                    (magent-session-thread-ledger source-session))
                   (turn (magent-thread-create-turn
                          source-thread "fork source prompt")))
              (magent-thread-record-user-message-if-needed
               source-thread (magent-thread-turn-id turn)
               "fork source prompt")
              (magent-thread-record-message
               source-thread (magent-thread-turn-id turn)
               'assistant "fork source response")
              (magent-thread-complete-turn
               source-thread (magent-thread-turn-id turn))
              (let ((source-id
                     (magent-runtime-session-id source-runtime)))
                (with-current-buffer source-buffer
                  (cl-letf (((symbol-function 'agent-shell--display-buffer)
                             (lambda (buffer &rest _)
                               (setq fork-buffer buffer)
                               buffer)))
                    (agent-shell-fork)))
                (magent-live-test--wait-until
                 (lambda ()
                   (and (buffer-live-p fork-buffer)
                        (with-current-buffer fork-buffer
                          (let ((fork-id
                                 (map-nested-elt
                                  agent-shell--state '(:session :id))))
                            (and (magent-live-test--agent-shell-bootstrap-complete-p
                                  fork-buffer)
                                 (not (map-elt agent-shell--state
                                               :active-requests))
                                 fork-id
                                 (not (equal fork-id source-id)))))))
                 10
                 "Magent forked agent-shell did not finish initialization")
                (let* ((fork-runtime
                        (magent-live-test--agent-shell-runtime-session
                         fork-buffer))
                       (fork-session
                        (magent-runtime-session-magent-session fork-runtime))
                       (source-transcript
                        (magent-session-context-view source-session 'transcript))
                       (fork-transcript
                        (magent-session-context-view fork-session 'transcript)))
                  (should (buffer-live-p source-buffer))
                  (should fork-runtime)
                  (should (equal source-transcript fork-transcript))
                  (should (equal
                           (magent-session-metadata-value
                            fork-session 'parent-session-id)
                           source-id))
                  (let* ((fork-thread
                          (magent-session-thread-ledger fork-session))
                         (fork-turn
                          (magent-thread-create-turn
                           fork-thread "fork-only prompt")))
                    (magent-thread-record-user-message-if-needed
                     fork-thread (magent-thread-turn-id fork-turn)
                     "fork-only prompt")
                    (magent-thread-record-message
                     fork-thread (magent-thread-turn-id fork-turn)
                     'assistant "fork-only response")
                    (magent-thread-complete-turn
                     fork-thread (magent-thread-turn-id fork-turn)))
                  (should (equal
                           (magent-session-context-view
                            source-session 'transcript)
                           source-transcript))
                  (should-not (equal
                               (magent-session-context-view
                                fork-session 'transcript)
                               source-transcript))))))
        (dolist (buffer (list fork-buffer source-buffer))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq-local shell-maker-prompt-before-killing-buffer nil)
              (when-let* ((process (get-buffer-process buffer)))
                (set-process-query-on-exit-flag process nil))
              (let ((kill-buffer-query-functions nil))
                (kill-buffer buffer)))))))))


(ert-deftest magent-live-test-plan-renders-through-native-acp ()
  "A plan tool update reaches the actual agent-shell plan view."
  :tags '(:magent-live-smoke)
  (skip-unless (require 'agent-shell nil t))
  (magent-live-test--with-isolated-runtime
    (let ((agent-shell-prefer-viewport-interaction nil)
          (agent-shell-show-welcome-message nil)
          (magent-agent-shell-session-strategy 'new)
          (agent-shell-session-strategy 'new)
          buffer)
      (unwind-protect
          (progn
            (setq buffer (agent-shell-start :config (magent-agent-shell-make-config)))
            (magent-live-test--wait-until
             (lambda () (magent-live-test--agent-shell-bootstrap-complete-p buffer))
             10 "Plan test shell failed to initialize")
            (let* ((runtime-session (magent-live-test--agent-shell-runtime-session buffer))
                   (session (magent-runtime-session-magent-session runtime-session))
                   (thread (magent-session-thread-ledger session))
                   (turn (magent-thread-create-turn thread "Plan view test"))
                   (client (with-current-buffer buffer (map-elt agent-shell--state :client)))
                   (context (magent-request-context-create
                             :session session :scope (magent-runtime-session-scope runtime-session)
                             :turn-id (magent-thread-turn-id turn)
                             :observer (magent-acp--observer client (magent-runtime-session-id runtime-session))))
                   (magent-tools--request-context context))
              (magent-tools--update-plan
               [(:step "Inspect plan rendering" :status "in_progress")
                (:step "Verify plan persistence" :status "pending")])
              (magent-live-test--wait-until
               (lambda ()
                 (with-current-buffer buffer
                   (save-excursion
                     (goto-char (point-min))
                     (search-forward "Verify plan persistence" nil t))))
               5 "Native ACP plan was not rendered")
              (magent-tools--update-plan
               [(:step "Plan display verified" :status "completed")])
              (magent-live-test--wait-until
               (lambda ()
                 (with-current-buffer buffer
                   (save-excursion
                     (goto-char (point-min))
                     (search-forward "Plan display verified" nil t))))
               5 "Native ACP plan revision was not rendered")
              (should (= (cl-count 'plan (magent-thread-turn-items turn)
                                    :key #'magent-thread-item-type) 2))
              (magent-thread-complete-turn thread (magent-thread-turn-id turn))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq-local shell-maker-prompt-before-killing-buffer nil))
          (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))))

(ert-deftest magent-live-test-real-simple-prompt ()
  "Send a real non-tool request through the configured gptel provider."
  :tags '(:magent-live)
  (require 'magent)
  (magent-live-test--require-real-gptel)
  (magent-live-test--with-isolated-runtime
    (let ((magent-enable-tools nil)
          (magent-include-reasoning 'ignore)
          (prompt "Reply with exactly MAGENT_LIVE_OK and no other text."))
      (magent-live-test--submit-prompt prompt)
      (let ((response (magent-live-test--wait-for-assistant 120)))
        (should (string-match-p "MAGENT_LIVE_OK" response))))))

(ert-deftest magent-live-test-real-doctor-analysis ()
  "Run Doctor through the active session route and real gptel provider."
  :tags '(:magent-live)
  (require 'magent)
  (magent-live-test--require-real-gptel)
  (magent-live-test--with-isolated-runtime
    (let ((magent-bypass-permission t)
          completion)
      (magent-runtime-ensure-initialized)
      (magent-action-invoke
       "doctor" (magent-runtime-session-current)
       :on-complete
       (lambda (status result)
         (setq completion (list status result))))
      (magent-live-test--wait-until
       (lambda () completion) 180 "Real Doctor analysis did not complete")
      (ert-info ((format "Doctor completion: %S" completion))
        (should (eq (car completion) 'completed)))
      (let ((text (magent-execution-result-content-string
                   (cadr completion))))
        (should (string-match-p "^\\* Diagnosis$" text))
        (should (string-match-p "^\\*\\* Limitations$" text))))))

(ert-deftest magent-live-test-real-emacs-eval-tool ()
  "Send a real tool-use request through gptel and execute emacs_eval."
  :tags '(:magent-live)
  (require 'magent)
  (magent-live-test--require-real-gptel)
  (magent-live-test--with-isolated-runtime
    (let ((magent-enable-tools '(emacs_eval))
          (magent-bypass-permission t)
          (magent-include-reasoning 'ignore)
          (prompt (concat
                   "Use the emacs_eval tool exactly once to evaluate this "
                   "Emacs Lisp form: (+ 20 22). After the tool result, "
                   "reply exactly MAGENT_TOOL_OK=42 and no other text. "
                   "Do not answer from memory; call the tool.")))
      (magent-live-test--submit-prompt
       prompt #'magent-live-test--allow-once)
      (let ((response (magent-live-test--wait-for-assistant 180)))
        (should (string-match-p "MAGENT_TOOL_OK=42" response))
        (let* ((messages (magent-session-context-view
                          (magent-session-get) 'transcript))
               (tool-msg (cl-find-if
                          (lambda (msg)
                            (and (eq (magent-live-test--transcript-role msg) 'tool)
                                 (equal (plist-get (magent-live-test--transcript-content msg) :name)
                                        "emacs_eval")))
                          messages))
               (tool-content (and tool-msg (magent-live-test--transcript-content tool-msg))))
          (should tool-msg)
          (should (equal (plist-get tool-content :result) "42")))))))

(defun magent-live-test--result-description (result)
  "Return a compact description for ERT RESULT."
  (cond
   ((ert-test-failed-p result)
    (error-message-string (ert-test-failed-condition result)))
   ((ert-test-skipped-p result)
    (format "%S" (ert-test-skipped-condition result)))
   (t
    (format "%S" result))))

(defun magent-live-test--unexpected-results (records)
  "Return unexpected test result descriptions from test result RECORDS."
  (let ((records (or records magent-live-test--latest-results))
        unexpected)
    (dolist (record records)
      (let ((test (car record))
            (result (cdr record)))
        (unless (or (and result
                         (ert-test-result-expected-p test result))
                    (and result
                         (ert-test-skipped-p result)))
          (push (format "%s: %s"
                        (ert-test-name test)
                        (magent-live-test--result-description result))
                unexpected))))
    (nreverse unexpected)))

(defun magent-live-test--listener (event &rest args)
  "Report live ERT progress for EVENT, STATS, and ARGS."
  (pcase event
    ('run-started
     (message "Magent live tests: running %d tests" (car args)))
    ('test-ended
     (let ((test (nth 0 args))
           (result (nth 1 args)))
       (message "Magent live test %s: %s"
                (ert-test-name test)
                (cond
                 ((ert-test-passed-p result) "passed")
                 ((ert-test-skipped-p result) "skipped")
                 (t "failed")))))
    ('run-ended
     (pcase-let ((`(,passed ,failed ,skipped) args))
       (message "Magent live tests finished: %d passed, %d failed, %d skipped"
                passed failed skipped)))))

(defun magent-live-test--run-selected-tests (selector)
  "Run live tests selected by SELECTOR and return result records."
  (let ((tests (ert-select-tests selector t))
        records)
    (magent-live-test--listener 'run-started (length tests))
    (dolist (test tests)
      (let ((result (ert-run-test test)))
        (push (cons test result) records)
        (magent-live-test--listener 'test-ended test result)))
    (setq records (nreverse records)
          magent-live-test--latest-results records)
    (let ((passed 0)
          (failed 0)
          (skipped 0))
      (dolist (record records)
        (let ((test (car record))
              (result (cdr record)))
          (cond
           ((ert-test-skipped-p result)
            (cl-incf skipped))
           ((ert-test-result-expected-p test result)
            (cl-incf passed))
           (t
            (cl-incf failed)))))
      (magent-live-test--listener 'run-ended passed failed skipped))
    records))

(defun magent-live-test-run (&optional selector)
  "Reload Magent source and run real live tests selected by SELECTOR.
Signals an error when any live test has an unexpected result so
`emacsclient' and `make' receive a non-zero exit code."
  (interactive)
  (magent-live-test-reload-source)
  (let* ((selector (or selector '(tag :magent-live)))
         (records (magent-live-test--run-selected-tests selector))
         (unexpected (magent-live-test--unexpected-results records)))
    (if unexpected
        (error "Magent live tests failed: %s"
               (string-join unexpected "; "))
      (message "Magent live tests passed")
      'magent-live-tests-passed)))

(defun magent-live-test-run-smoke (&optional selector)
  "Reload Magent source and run deterministic live smoke tests.
Smoke tests run inside the live Emacs instance but stub gptel transport, so
they do not consume tokens."
  (interactive)
  (magent-live-test-run (or selector '(tag :magent-live-smoke))))

(defun magent-live-test-run-async (&optional selector status-file)
  "Start live tests selected by SELECTOR asynchronously.
Write progress and redacted diagnostics to STATUS-FILE and return that path.
This is intended for `emacsclient --eval' so the client can return immediately
while a live gptel run continues inside the target Emacs."
  (interactive)
  (let* ((selector (or selector '(tag :magent-live)))
         (file (or status-file (magent-live-test--async-status-path))))
    (if-let* ((kind (magent-live-test--async-real-kind selector)))
        (magent-live-test-run-real-async kind file)
      (setq magent-live-test--async-status-file file)
      (magent-live-test--write-async-status
       file 'running
       :selector selector
       :debug-on-error debug-on-error
       :started-at (format-time-string "%FT%T%z"))
      (run-at-time
       0 nil
       (lambda ()
         (condition-case err
             (let ((result (magent-live-test-run selector)))
               (magent-live-test--write-async-status
                file 'passed
                :selector selector
                :result result))
           (error
            (magent-live-test--write-async-status
             file 'failed
             :selector selector
             :error (error-message-string err)
             :debug-state (magent-live-test--debug-state))))))
      file)))

(provide 'magent-live-test)
;;; magent-live-test.el ends here
