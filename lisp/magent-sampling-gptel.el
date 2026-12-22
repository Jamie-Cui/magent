;;; magent-sampling-gptel.el --- gptel-request adapter for Magent sampling events  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Assisted-by: Codex:GPT-5.6, Magent:deepseek-v4-pro

;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Keywords: tools, ai

;;; Commentary:

;; Thin adapter from `gptel-request' callbacks to Magent's normalized
;; `magent-sampling-event' protocol.  This module is the only intended place
;; for gptel FSM/callback details; the Magent-owned agent loop consumes
;; normalized events instead of gptel internals.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'gptel)
(require 'gptel-request)
(require 'magent-config)
(require 'magent-json)
(require 'magent-sampling)
(require 'magent-protocol)

(declare-function gptel-openai-p "gptel-openai" t t)
(declare-function gptel-openai-responses-p "gptel-openai" t t)
(declare-function gptel-anthropic-p "gptel-anthropic" t t)
(declare-function gptel-bedrock-p "gptel-bedrock" t t)
(declare-function gptel-gemini-p "gptel-gemini" t t)
(declare-function gptel-ollama-p "gptel-ollama" t t)
(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel-tools)
(defvar gptel-use-tools)
(defvar gptel-confirm-tool-calls)
(defvar gptel-include-reasoning)
(defvar gptel-max-tokens)
(defvar gptel-temperature)
(defvar gptel--known-backends)
(defvar gptel-proxy)
(defvar json-pretty-print-max-secs)
(defvar magent-include-reasoning)

(defconst magent-sampling-gptel-auto-model-id "auto"
  "ACP model id that clears an explicit Magent session route.")

(defun magent-sampling-gptel--model-name (model)
  "Return gptel MODEL's provider-facing name as a string."
  (if (fboundp 'gptel--model-name)
      (gptel--model-name model)
    (format "%s" model)))

(defun magent-sampling-gptel--route-id (backend-name model)
  "Return an opaque model id for BACKEND-NAME and MODEL."
  (format "gptel/%s/%s"
          (url-hexify-string (format "%s" backend-name))
          (url-hexify-string (magent-sampling-gptel--model-name model))))

(defun magent-sampling-gptel--model-description (backend-name model)
  "Return a concise safe description for MODEL on BACKEND-NAME."
  (let* ((description (get model :description))
         (capabilities (get model :capabilities))
         (context-window (get model :context-window))
         (details
          (delq nil
                (list
                 (and capabilities
                      (format "capabilities: %s"
                              (mapconcat (lambda (value) (format "%s" value))
                                         capabilities ", ")))
                 (and context-window
                      (format "context: %sk" context-window))))))
    (string-join
     (delq nil
           (list (and (stringp description) description)
                 (and details (string-join details "; "))
                 (unless (or description details)
                   (format "gptel model from %s" backend-name))))
     " — ")))

(defun magent-sampling-gptel--descriptor (backend-name backend model)
  "Return a safe model descriptor for BACKEND-NAME, BACKEND, and MODEL."
  (magent-model-descriptor-create
   :id (magent-sampling-gptel--route-id backend-name model)
   :name (format "%s:%s" backend-name
                 (magent-sampling-gptel--model-name model))
   :description (magent-sampling-gptel--model-description backend-name model)
   :backend-name (format "%s" backend-name)
   :backend backend
   :model model
   :capabilities (copy-sequence (get model :capabilities))))

(defun magent-sampling-gptel-model-catalog ()
  "Return descriptors for every model registered with gptel.
gptel currently exposes backend lookup and model accessors publicly but uses
the private `gptel--known-backends' registry for its own cross-provider model
picker.  Keep that private dependency isolated and fail clearly if its shape
changes."
  (unless (boundp 'gptel--known-backends)
    (error "Installed gptel does not expose its backend registry"))
  (unless (and (proper-list-p gptel--known-backends)
               (cl-every #'consp gptel--known-backends))
    (error "Unsupported gptel backend registry shape"))
  (let ((seen (make-hash-table :test #'equal))
        descriptors)
    (dolist (entry gptel--known-backends)
      (let ((backend-name (car entry))
            (backend (cdr entry)))
        (when (gptel-backend-p backend)
          (dolist (model (gptel-backend-models backend))
            (let* ((descriptor
                    (magent-sampling-gptel--descriptor
                     backend-name backend model))
                   (id (magent-model-descriptor-id descriptor)))
              (unless (gethash id seen)
                (puthash id t seen)
                (push descriptor descriptors)))))))
    (nreverse descriptors)))

(defun magent-sampling-gptel-model-descriptor (model-id)
  "Return the gptel model descriptor for MODEL-ID, or nil."
  (cl-find model-id (magent-sampling-gptel-model-catalog)
           :key #'magent-model-descriptor-id :test #'equal))

(defun magent-sampling-gptel-descriptor-route (descriptor &optional source)
  "Return a model route for DESCRIPTOR attributed to SOURCE."
  (unless (magent-model-descriptor-p descriptor)
    (error "Expected Magent model descriptor, got: %S" descriptor))
  (magent-model-route-create
   :backend (magent-model-descriptor-backend descriptor)
   :model (magent-model-descriptor-model descriptor)
   :source (or source 'session)))

(defun magent-sampling-gptel-descriptor-for-route (route)
  "Return the catalog descriptor matching ROUTE, or nil."
  (when (magent-model-route-p route)
    (cl-find-if
     (lambda (descriptor)
       (and (eq (magent-model-descriptor-backend descriptor)
                (magent-model-route-backend route))
            (equal (magent-model-descriptor-model descriptor)
                   (magent-model-route-model route))))
     (magent-sampling-gptel-model-catalog))))

(defun magent-sampling-gptel-default-route ()
  "Return the current global gptel route."
  (magent-model-route-create
   :backend (default-value 'gptel-backend)
   :model (default-value 'gptel-model)
   :source 'gptel))

(defun magent-sampling-gptel-validate-route (route)
  "Return ROUTE when its backend and model remain registered and compatible."
  (unless (magent-model-route-p route)
    (error "Expected Magent model route, got: %S" route))
  (let ((backend (magent-model-route-backend route))
        (model (magent-model-route-model route)))
    (unless (gptel-backend-p backend)
      (error "Magent model route has no valid gptel backend"))
    (unless model
      (error "Magent model route has no model"))
    (unless (member model (gptel-backend-models backend))
      (error "Magent model %s is unavailable on gptel backend %s"
             model (gptel-backend-name backend)))
    (unless (magent-sampling-gptel-descriptor-for-route route)
      (error "Magent backend/model route is no longer registered with gptel: %s:%s"
             (gptel-backend-name backend) model)))
  route)

(defun magent-sampling-gptel-route-tool-capability (route)
  "Return `supported', `unsupported', or `unknown' for ROUTE tool use."
  (magent-sampling-gptel-validate-route route)
  (let* ((model (magent-model-route-model route))
         (properties (and (symbolp model) (symbol-plist model))))
    (if (and (symbolp model)
             (plist-member properties :capabilities))
        (if (cl-some (lambda (capability)
                       (member (format "%s" capability)
                               '("tool-use" "tool" "tools"
                                 "function-calling")))
                     (get model :capabilities))
            'supported
          'unsupported)
      'unknown)))

(defun magent-sampling-gptel--managed-context-p (context)
  "Return non-nil when gptel CONTEXT belongs to this adapter."
  (and (listp context)
       (or (plist-get context :magent-sampling-gptel)
           (plist-get context :magent-managed))))

(defun magent-sampling-gptel--managed-info-p (info)
  "Return non-nil when gptel INFO belongs to this adapter."
  (and (listp info)
       (or (plist-get info :magent-sampling-gptel)
           (plist-get info :magent-managed)
           (magent-sampling-gptel--managed-context-p
            (plist-get info :context)))))

(defun magent-sampling-gptel--sanitize-provider-tool-args (args)
  "Return JSON-safe provider tool ARGS with null-like plist values omitted.
This boundary receives provider/gptel tool metadata where nil means missing or
JSON null, unlike Magent's internal tool args where Lisp nil can be meaningful."
  (cond
   ((null args) nil)
   ((magent-json--plist-p args)
    (let (out)
      (while args
        (let ((key (pop args))
              (val (pop args)))
          (unless (or (null val)
                      (eq val :null))
            (setq out (append out
                              (list key (magent-json-safe-value val)))))))
      out))
   (t
    (magent-json-safe-value args))))

(defun magent-sampling-gptel--sanitize-tool-call (tool-call)
  "Sanitize one gptel TOOL-CALL plist in place and return it."
  (when (listp tool-call)
    (when (plist-member tool-call :name)
      (plist-put tool-call
                 :name
                 (magent-json-safe-name (plist-get tool-call :name))))
    (when (plist-member tool-call :args)
      (plist-put tool-call
                 :args
                 (magent-sampling-gptel--sanitize-provider-tool-args
                  (plist-get tool-call :args)))))
  tool-call)

(defun magent-sampling-gptel--sanitize-tool-use (info)
  "Sanitize gptel INFO's `:tool-use' values in place."
  (when-let* ((tool-use (and (listp info) (plist-get info :tool-use))))
    (dolist (tool-call tool-use)
      (magent-sampling-gptel--sanitize-tool-call tool-call))))

(defun magent-sampling-gptel--sanitize-assistant-tool-calls (info)
  "Sanitize assistant tool call history in gptel INFO's request data.
Some gptel parsing paths preserve Lisp symbols in tool-call names after
reading Magent's structured tool result blocks.  Emacs' native JSON
serializer rejects those symbols when gptel logs or sends continuation
requests, so Magent normalizes this boundary before curl serializes it."
  (let* ((data (and (listp info) (plist-get info :data)))
         (messages (and (listp data) (plist-get data :messages))))
    (when (vectorp messages)
      (cl-loop for msg across messages
               when (and (listp msg)
                         (equal (plist-get msg :role) "assistant")
                         (vectorp (plist-get msg :tool_calls)))
               do (cl-loop for tc across (plist-get msg :tool_calls)
                           for func = (and (listp tc)
                                           (plist-get tc :function))
                           when (listp func)
                           do (progn
                                (when (plist-member func :name)
                                  (plist-put
                                   func
                                   :name
                                   (magent-json-safe-name
                                    (plist-get func :name))))
                                (when (plist-member func :arguments)
                                  (let ((arguments
                                         (plist-get func :arguments)))
                                    (unless (stringp arguments)
                                      (plist-put
                                       func
                                       :arguments
                                       (magent-json-encode
                                        (magent-sampling-gptel--sanitize-provider-tool-args
                                         arguments))))))))))))

(defun magent-sampling-gptel--sanitize-info (info)
  "Sanitize gptel INFO structures that may be serialized as JSON."
  (magent-sampling-gptel--sanitize-tool-use info)
  (magent-sampling-gptel--sanitize-assistant-tool-calls info)
  info)

(defun magent-sampling-gptel--put-nested-param
    (data section key value)
  "Set SECTION's KEY to VALUE in provider request DATA."
  (let ((params (copy-sequence (plist-get data section))))
    (plist-put data section (plist-put params key value))))

(defun magent-sampling-gptel--apply-top-p-to-info (info)
  "Apply Magent top-p context to gptel request INFO in wire format."
  (let* ((context (plist-get info :context))
         (top-p (and (listp context)
                     (plist-member context :top-p)
                     (plist-get context :top-p)))
         (backend (plist-get info :backend))
         (data (plist-get info :data)))
    (when (and top-p (listp data))
      (cond
       ((or (magent-sampling-gptel--backend-openai-responses-p backend)
            (magent-sampling-gptel--backend-openai-chat-p backend)
            (and (fboundp 'gptel-anthropic-p)
                 (gptel-anthropic-p backend)))
        (plist-put info :data (plist-put data :top_p top-p)))
       ((and (fboundp 'gptel-ollama-p)
             (gptel-ollama-p backend))
        (plist-put info :data
                   (magent-sampling-gptel--put-nested-param
                    data :options :top_p top-p)))
       ((and (fboundp 'gptel-gemini-p)
             (gptel-gemini-p backend))
        (plist-put info :data
                   (magent-sampling-gptel--put-nested-param
                    data :generationConfig :topP top-p)))
       ((and (fboundp 'gptel-bedrock-p)
             (gptel-bedrock-p backend))
        (plist-put info :data
                   (magent-sampling-gptel--put-nested-param
                    data :inferenceConfig :topP top-p))))))
  info)

(defun magent-sampling-gptel--reset-reasoning-block-a (fsm)
  "Reset managed gptel FSM reasoning state before a request starts."
  (when-let* ((info (and (fboundp 'gptel-fsm-info)
                        (gptel-fsm-info fsm))))
    (when (and (magent-sampling-gptel--managed-info-p info)
               (plist-get info :reasoning-block))
      (plist-put info :reasoning-block nil))))

(defun magent-sampling-gptel--sanitize-before-curl-a (orig-fn info &rest args)
  "Sanitize Magent-managed INFO before gptel serializes request data."
  (when (magent-sampling-gptel--managed-info-p info)
    (magent-sampling-gptel--apply-top-p-to-info info)
    (magent-sampling-gptel--sanitize-info info))
  (apply orig-fn info args))

(defun magent-sampling-gptel--suppress-connect-headers-a
    (orig-fn info &rest args)
  "Suppress proxy CONNECT headers for Magent-managed curl requests."
  (let ((curl-args (apply orig-fn info args)))
    (if (and (magent-sampling-gptel--managed-info-p info)
             (stringp gptel-proxy)
             (not (string-empty-p gptel-proxy))
             (not (member "--suppress-connect-headers" curl-args)))
        (append curl-args '("--suppress-connect-headers"))
      curl-args)))

(defvar magent-sampling-gptel--decoded-events nil
  "Dynamically bound box collecting events decoded by gptel.")

(defvar magent-sampling-gptel--replay-request nil
  "Dynamically bound request while gptel builds provider history.")

(defun magent-sampling-gptel--capture-decoded-event-a (value)
  "Observe decoded VALUE without parsing or changing gptel's transport."
  (when (and magent-sampling-gptel--decoded-events (listp value)
             (or (stringp (plist-get value :type))
                 (vectorp (plist-get value :choices))
                 (plist-get value :error)))
    (push value (cdr magent-sampling-gptel--decoded-events)))
  value)

(defun magent-sampling-gptel--native-context (info)
  "Return the adapter request/state pair for Responses INFO, or nil."
  (when (magent-sampling-gptel--backend-openai-responses-p
         (plist-get info :backend))
    (plist-get (plist-get info :context) :magent-native-context)))

(defun magent-sampling-gptel--preserve-chat-tool-message-content
    (state info chunk-text)
  "Preserve visible Chat tool-call text in INFO using STATE and CHUNK-TEXT.
gptel streams visible content to its callback, but currently records a
tool-calling assistant message with null content.  Keep the exact streamed
text in that native message so continuation does not lose the progress text."
  (let* ((data (plist-get info :data))
         (messages (and (listp data) (plist-get data :messages)))
         (message (and (vectorp messages)
                       (> (length messages) 0)
                       (aref messages (1- (length messages))))))
    (when (and (listp message)
               (equal (plist-get message :role) "assistant")
               (vectorp (plist-get message :tool_calls))
               (let ((content (plist-get message :content)))
                 (or (null content)
                     (eq content :null)
                     (and (stringp content) (string-empty-p content)))))
      (let ((text (concat (magent-sampling-gptel--streamed-text state)
                          (or chunk-text ""))))
        (unless (string-blank-p text)
          (plist-put message :content text))))))

(defun magent-sampling-gptel--native-route-key (backend model)
  "Return a non-secret identity for BACKEND's endpoint and MODEL."
  (secure-hash 'sha256
               (prin1-to-string
                (list (type-of backend) (gptel-backend-name backend)
                      (gptel-backend-protocol backend) (gptel-backend-host backend)
                      (gptel-backend-endpoint backend)
                      (magent-sampling-gptel--model-name model)))))

(defun magent-sampling-gptel--native-metadata (request item)
  "Return durable route attribution and opaque JSON for provider ITEM."
  (list :format "openai-responses"
        :backend (gptel-backend-name (magent-sampling-request-backend request))
        :model (magent-sampling-gptel--model-name
                (magent-sampling-request-model request))
        :route (magent-sampling-gptel--native-route-key
                (magent-sampling-request-backend request)
                (magent-sampling-request-model request))
        :json (magent-json-encode item)))

(defun magent-sampling-gptel--native-item-text (item)
  "Return display text from one Responses message ITEM."
  (mapconcat (lambda (part)
               (or (plist-get part :text)
                   (plist-get part :refusal) ""))
             (plist-get item :content) ""))

(defun magent-sampling-gptel--native-event (request state event)
  "Project one already decoded Responses EVENT into REQUEST's STATE."
  (let* ((type (plist-get event :type))
         (item (plist-get event :item))
         (id (or (plist-get item :id) (plist-get event :item_id)))
         (item-type (plist-get item :type)))
    (puthash :native-stream t state)
    (pcase type
      ("response.output_item.added"
       (when (equal item-type "message")
         (magent-sampling-gptel--emit
          request (magent-sampling-event-create
                   'message-start :id id
                   :metadata (list :phase (plist-get item :phase))))))
      ((or "response.output_text.delta" "response.refusal.delta")
       (let ((text (or (plist-get event :delta) "")))
         (puthash :native-text-ids
                  (cons id (gethash :native-text-ids state)) state)
         (push text (gethash :text-chunks state))
         (magent-sampling-gptel--emit
          request (magent-sampling-event-create
                   'text-delta :id id :text text))))
      ((or "response.reasoning_summary_text.delta" "response.reasoning.delta")
       (puthash :native-reasoning-ids
                (cons id (gethash :native-reasoning-ids state)) state)
       (puthash :reasoning-emitted t state)
       (magent-sampling-gptel--emit
        request (magent-sampling-reasoning-delta-event
                 (or (plist-get event :delta) ""))))
      ((or "response.reasoning_summary_text.done" "response.reasoning.done")
       (magent-sampling-gptel--emit
        request (magent-sampling-reasoning-end-event)))
      ("response.output_item.done"
       (unless (member id (gethash :native-done-ids state))
         (puthash :native-done-ids (cons id (gethash :native-done-ids state)) state)
         (when (and (equal item-type "reasoning")
                    (not (member id (gethash :native-reasoning-ids state))))
           (let ((text (mapconcat (lambda (part) (or (plist-get part :text) ""))
                                  (or (plist-get item :summary)
                                      (plist-get item :content)) "")))
             (unless (string-empty-p text)
               (puthash :reasoning-emitted t state)
               (magent-sampling-gptel--emit
                request (magent-sampling-reasoning-delta-event text))
               (magent-sampling-gptel--emit
                request (magent-sampling-reasoning-end-event)))))
         (when (equal item-type "message")
           (let ((text (magent-sampling-gptel--native-item-text item)))
             (unless (member id (gethash :native-text-ids state))
               (magent-sampling-gptel--emit
                request (magent-sampling-event-create
                         'message-start :id id
                         :metadata (list :phase (plist-get item :phase))))
               (push text (gethash :text-chunks state))
               (magent-sampling-gptel--emit
                request (magent-sampling-event-create 'text-delta :id id :text text)))
             (puthash :native-final-text
                      (unless (equal (plist-get item :phase) "commentary") text)
                      state)
             (magent-sampling-gptel--emit
              request (magent-sampling-event-create
                       'message-end :id id
                       :metadata (list :phase (plist-get item :phase))))))
         (magent-sampling-gptel--emit
          request (magent-sampling-event-create
                   'provider-item :id id
                   :metadata (magent-sampling-gptel--native-metadata request item))))))))

(defun magent-sampling-gptel--native-completed (request state info response)
  "Preserve RESPONSE output exactly for native continuation and later replay."
  (unless (vectorp (plist-get response :output))
    (error "Responses completion has no output array"))
  (puthash :native-stream t state)
  (seq-doseq (item (plist-get response :output))
    (magent-sampling-gptel--native-event
     request state (list :type "response.output_item.done" :item item)))
  (let ((data (plist-get info :data)))
    (plist-put data :input
               (vconcat (gethash :native-input state)
                        (plist-get response :output))))
  (puthash :native-response-status (plist-get response :status) state)
  (unless (equal (plist-get response :status) "completed")
    (plist-put info :error
               (format "Provider response ended with status %s"
                       (plist-get response :status)))
    (magent-sampling-gptel--emit-completed-or-textual-tool-calls
     request state info "")))

(defun magent-sampling-gptel--native-input (state info)
  "Capture STATE's original request input before gptel mutates INFO."
  (unless (gethash :native-input-captured state)
    (puthash :native-input (copy-sequence (plist-get (plist-get info :data) :input))
             state)
    (puthash :native-input-captured t state)))

(defun magent-sampling-gptel--entry-media (entry)
  "Return ENTRY's Magent media parts, or nil.
Magent records prompt entries as `(prompt . (TEXT :media PARTS))' so the plain
text stays readable by every gptel backend while media remains explicit."
  (when (and (eq (car-safe entry) 'prompt)
             (proper-list-p (cdr entry))
             (stringp (car (cdr entry))))
    (plist-get (cddr entry) :media)))

(defun magent-sampling-gptel--parse-entry (original backend entry)
  "Return parsed messages for ENTRY, attaching Magent media parts.
gptel owns the backend-specific media encoding through `gptel--inject-media',
so Magent supplies files as temporary request context and reuses that path
instead of duplicating per-backend payload shapes."
  (let ((parsed (funcall original backend (list entry)))
        (media (magent-sampling-gptel--entry-media entry)))
    (cond
     ((null media) parsed)
     ((not (and (fboundp 'gptel--model-capable-p)
                (gptel--model-capable-p 'media)))
      (message "Magent: current model does not accept images; sending text only")
      parsed)
     (t
      ;; `gptel--inject-media' reads media through `gptel-context', which gptel
      ;; only loads for its own context features.  Load it on demand so
      ;; non-image conversations keep the smaller startup.
      (require 'gptel-context)
      (let ((gptel-context
             (mapcar (lambda (part)
                       (list (plist-get part :media) :mime (plist-get part :mime)))
                     media)))
        (gptel--inject-media backend parsed))
      parsed))))

(defun magent-sampling-gptel--parse-list-a (original backend prompt)
  "Project Magent PROMPT extensions at the single gptel BACKEND boundary."
  (if (not magent-sampling-gptel--replay-request)
      (funcall original backend prompt)
    (let ((request magent-sampling-gptel--replay-request)
          (native (make-hash-table :test #'eq))
          ids calls)
      (when (magent-sampling-gptel--backend-openai-responses-p backend)
        (dolist (entry prompt)
          (when (eq (car-safe entry) 'provider)
            (let ((metadata (cdr entry)))
              (when (and (equal (plist-get metadata :format) "openai-responses")
                         (equal (plist-get metadata :route)
                                (magent-sampling-gptel--native-route-key
                                 backend (magent-sampling-request-model request)))
                         (equal (plist-get metadata :backend) (gptel-backend-name backend))
                         (equal (plist-get metadata :model)
                                (magent-sampling-gptel--model-name
                                 (magent-sampling-request-model request))))
                (let ((item (gptel--json-read-string (plist-get metadata :json))))
                  (puthash entry item native)
                  (push (plist-get item :id) ids)
                  (when (equal (plist-get item :type) "function_call")
                    (push (plist-get item :call_id) calls))))))))
      (if (zerop (hash-table-count native))
          (if (cl-some #'magent-sampling-gptel--entry-media prompt)
              (cl-loop for entry in prompt
                       unless (eq (car-safe entry) 'provider)
                       append (magent-sampling-gptel--parse-entry
                               original backend entry))
            (funcall original backend
                     (cl-remove-if (lambda (entry) (eq (car-safe entry) 'provider)) prompt)))
        (cl-loop for entry in prompt
                 for type = (car-safe entry)
                 append
                 (cond
                  ((eq type 'provider)
                   (when-let* ((item (gethash entry native)))
                     (if (and (equal (plist-get item :type) "function_call")
                              (not (cl-find (plist-get item :call_id) prompt
                                            :key (lambda (candidate)
                                                   (when (eq (car-safe candidate) 'tool)
                                                     (plist-get (cdr candidate) :id)))
                                            :test #'equal)))
                         (list item
                               (list :type "function_call_output"
                                     :call_id (plist-get item :call_id)
                                     :output "No result was recorded for this tool call. Execution may have been interrupted; inspect the current state before retrying."))
                       (list item))))
                  ((and (eq type 'response) (consp (cdr entry))
                        (member (plist-get (cddr entry) :native-id) ids)) nil)
                  ((and (eq type 'tool) (member (plist-get (cdr entry) :id) calls))
                   (gptel--parse-tool-results backend (list (cdr entry))))
                  (t (magent-sampling-gptel--parse-entry
                      original backend entry))))))))

(defun magent-sampling-gptel--sanitize-after-parse-response-a
    (orig-fn backend response info)
  "Retain managed response items after gptel parses RESPONSE and INFO."
  (let ((context (magent-sampling-gptel--native-context info)))
    (when context (magent-sampling-gptel--native-input (cdr context) info))
    (prog1 (funcall orig-fn backend response info)
      (when context
        (magent-sampling-gptel--native-completed
         (car context) (cdr context) info response))
      (when (magent-sampling-gptel--managed-info-p info)
        (magent-sampling-gptel--sanitize-info info)))))

(defun magent-sampling-gptel--sanitize-after-parse-stream-a
    (orig-fn backend info)
  "Observe ordered events already decoded by gptel from a stream chunk."
  (let* ((context (magent-sampling-gptel--native-context info))
         (chat-context
          (when (magent-sampling-gptel--backend-openai-chat-p backend)
            (plist-get (plist-get info :context) :magent-native-context)))
         (magent-sampling-gptel--decoded-events
          (and (or context chat-context) (list nil))))
    (when context (magent-sampling-gptel--native-input (cdr context) info))
    (when chat-context (puthash :chat-stream t (cdr chat-context)))
    (let ((result (funcall orig-fn backend info)))
      (when chat-context
        ;; HTTP success and a clean curl exit do not establish model
        ;; completion.  gptel does not currently retain chat finish reasons.
        (dolist (event (reverse (cdr magent-sampling-gptel--decoded-events)))
          (when-let* ((error-data (gptel--parse-response-error event)))
            (plist-put info :magent-provider-error error-data)
            (plist-put info :error error-data))
          (cl-loop for choice across (or (plist-get event :choices) [])
                   for reason = (plist-get choice :finish_reason)
                   when (and (equal (plist-get choice :index) 0)
                             (stringp reason) (not (string-empty-p reason)))
                   do (puthash :chat-finish-reason reason (cdr chat-context))
                   and do (plist-put info :stop-reason reason)))
        (magent-sampling-gptel--preserve-chat-tool-message-content
         (cdr chat-context) info result))
      (when context
        (dolist (event (nreverse (cdr magent-sampling-gptel--decoded-events)))
          (if (member (plist-get event :type)
                      '("response.completed" "response.incomplete" "response.failed"))
              (magent-sampling-gptel--native-completed
               (car context) (cdr context) info (plist-get event :response))
            (magent-sampling-gptel--native-event (car context) (cdr context) event))))
      (when (magent-sampling-gptel--managed-info-p info)
        ;; Only the live tool calls need normalization on each chunk.
        ;; WAIT checks the history before serialization, including retries.
        (magent-sampling-gptel--sanitize-tool-use info))
      result)))

(defun magent-sampling-gptel--curl-provider-error (buffer info)
  "Return a structured provider error from curl response BUFFER.
INFO is gptel request metadata containing the curl write-out UUID.  Try each
HTTP header boundary before the write-out marker so proxy and redirect header
blocks do not hide an otherwise valid JSON error response."
  (when-let* (((buffer-live-p buffer))
              (uuid (plist-get info :uuid)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-max))
        (when (search-backward uuid nil t)
          (let ((response-end (max (point-min) (1- (point)))))
            (goto-char (point-min))
            (catch 'provider-error
              (while (re-search-forward "\r?\n\r?\n" response-end t)
                (let* ((body (string-trim
                              (buffer-substring-no-properties
                               (point) response-end)))
                       (response
                        (and (not (string-empty-p body))
                             (condition-case nil
                                 (gptel--json-read-string body)
                               ((json-error json-parse-error) nil))))
                       (provider-error
                        (and response
                             (gptel--parse-response-error response))))
                  (when provider-error
                    (throw 'provider-error provider-error)))))))))))

(defun magent-sampling-gptel--capture-curl-provider-error (buffer info)
  "Capture a structured provider error from curl BUFFER into gptel INFO."
  (when-let* ((provider-error
               (magent-sampling-gptel--curl-provider-error buffer info)))
    (if (plist-member info :magent-provider-error)
        (plist-put info :magent-provider-error provider-error)
      (nconc info (list :magent-provider-error provider-error))))
  info)

(defun magent-sampling-gptel--capture-curl-error-before-cleanup-a
    (process _status)
  "Capture PROCESS failure before gptel advances its state machine.
gptel's nonzero-exit cleanup transitions before setting the error.  A
partially parsed tool call must not reach TOOL during that transition."
  (when-let* ((requests
               (and (boundp 'gptel--request-alist)
                    (symbol-value 'gptel--request-alist)))
              (entry (alist-get process requests))
              (fsm (car entry))
              (info (gptel-fsm-info fsm))
              ((magent-sampling-gptel--managed-info-p info)))
    (let ((exit-code (process-exit-status process)))
      (plist-put info :magent-curl-exit-code exit-code)
      (unless (zerop exit-code)
        (plist-put info :error
                   (or (plist-get info :error)
                       (format "Curl failed with exit code %d" exit-code)))))
    (unless (member (plist-get info :http-status) '("100" "200"))
      (magent-sampling-gptel--capture-curl-provider-error
       (process-buffer process) info))))

(defun magent-sampling-gptel--install-boundary-advice ()
  "Install adapter-local gptel boundary sanitization advice."
  ;; `gptel--json-read' is a macro.  Observe its decoder only while the
  ;; managed Responses parser binds the collection box, including bytecode.
  (dolist (decoder '(json-parse-buffer json-read))
    (unless (advice-member-p #'magent-sampling-gptel--capture-decoded-event-a decoder)
      (advice-add decoder :filter-return
                  #'magent-sampling-gptel--capture-decoded-event-a)))
  (unless (advice-member-p #'magent-sampling-gptel--parse-list-a 'gptel--parse-list)
    (advice-add 'gptel--parse-list :around #'magent-sampling-gptel--parse-list-a))
  (unless (advice-member-p #'magent-sampling-gptel--reset-reasoning-block-a
                           'gptel--handle-wait)
    (advice-add 'gptel--handle-wait
                :before #'magent-sampling-gptel--reset-reasoning-block-a))
  (unless (advice-member-p #'magent-sampling-gptel--sanitize-before-curl-a
                           'gptel-curl--get-args)
    (advice-add 'gptel-curl--get-args
                :around #'magent-sampling-gptel--sanitize-before-curl-a))
  (unless (advice-member-p #'magent-sampling-gptel--suppress-connect-headers-a
                           'gptel-curl--get-config-args)
    (advice-add 'gptel-curl--get-config-args
                :around
                #'magent-sampling-gptel--suppress-connect-headers-a))
  (unless (advice-member-p #'magent-sampling-gptel--sanitize-after-parse-response-a
                           'gptel--parse-response)
    (advice-add 'gptel--parse-response
                :around
                #'magent-sampling-gptel--sanitize-after-parse-response-a))
  (when (fboundp 'gptel-curl--parse-stream)
    (unless (advice-member-p #'magent-sampling-gptel--sanitize-after-parse-stream-a
                             'gptel-curl--parse-stream)
      (advice-add 'gptel-curl--parse-stream
                  :around
                  #'magent-sampling-gptel--sanitize-after-parse-stream-a)))
  (when (fboundp 'gptel-curl--stream-cleanup)
    (unless
        (advice-member-p
         #'magent-sampling-gptel--capture-curl-error-before-cleanup-a
         'gptel-curl--stream-cleanup)
      (advice-add
       'gptel-curl--stream-cleanup
       :before #'magent-sampling-gptel--capture-curl-error-before-cleanup-a))))

(defun magent-sampling-gptel--make-state ()
  "Create adapter-local streaming state."
  (let ((state (make-hash-table :test #'eq)))
    (puthash :text-chunks nil state)
    (puthash :reasoning-chunks nil state)
    (puthash :reasoning-emitted nil state)
    (puthash :reasoning-ended nil state)
    (puthash :terminal-emitted nil state)
    state))

(defun magent-sampling-gptel--emit (request event)
  "Emit EVENT through REQUEST's callback."
  (when-let* ((callback (magent-sampling-request-callback request)))
    (funcall callback event)))

(defun magent-sampling-gptel--emit-terminal (request state event)
  "Emit terminal EVENT for REQUEST once, tracking it in STATE."
  (unless (gethash :terminal-emitted state)
    (puthash :terminal-emitted t state)
    (magent-sampling-gptel--emit request event)))

(defun magent-sampling-gptel--streamed-text (state)
  "Return accumulated streamed text from STATE."
  (apply #'concat (nreverse (copy-sequence
                             (gethash :text-chunks state)))))

(defun magent-sampling-gptel--flush-reasoning (request state info)
  "Emit cached non-streaming reasoning chunks for REQUEST.
Streaming reasoning is emitted as it arrives.  Non-streaming reasoning is
held until the adapter can distinguish actual reasoning from providers
that put the final answer only in a reasoning field."
  (unless (gethash :reasoning-emitted state)
    (let ((metadata (magent-sampling-gptel--metadata info)))
      (dolist (text (nreverse (copy-sequence
                               (gethash :reasoning-chunks state))))
        (magent-sampling-gptel--emit
         request
         (magent-sampling-reasoning-delta-event text metadata)))
      (puthash :reasoning-emitted t state)
      (when (gethash :reasoning-ended state)
        (magent-sampling-gptel--emit
         request
         (magent-sampling-reasoning-end-event metadata))))))

(defun magent-sampling-gptel--pending-tool-use-p (info)
  "Return non-nil when INFO contains unfinished gptel tool calls."
  (let ((tool-use (and (listp info) (plist-get info :tool-use))))
    (cond
     ((null tool-use) nil)
     ((listp tool-use)
      (cl-some (lambda (tool-call)
                 (not (plist-get tool-call :result)))
               tool-use))
     (t t))))

(defun magent-sampling-gptel--final-text (state info)
  "Return final response text from STATE and gptel INFO."
  (let ((content (and (listp info) (plist-get info :content)))
        (streamed (magent-sampling-gptel--streamed-text state)))
    (cond
     ((and (stringp content) (not (string-empty-p content))) content)
     ((not (string-empty-p streamed)) streamed)
     (t ""))))

(defun magent-sampling-gptel--partial-chat-transfer-p (state info)
  "Return non-nil for a curl partial-transfer error in chat STATE and INFO."
  (and (gethash :chat-stream state)
       (equal (plist-get info :http-status) "200")
       (eq (plist-get info :magent-curl-exit-code) 18)
       (not (plist-get info :magent-provider-error))))

(defun magent-sampling-gptel--incomplete-stream-message (state info)
  "Return an error if STATE and INFO lack a model completion boundary."
  (cond
   ((magent-sampling-gptel--partial-chat-transfer-p state info)
    "Provider stream was interrupted (curl exit 18); recorded output is retained.")
   ((and (gethash :chat-stream state)
         (not (member (gethash :chat-finish-reason state)
                      '("stop" "tool_calls" "function_call"))))
    (if-let* ((reason (gethash :chat-finish-reason state)))
        (format "Provider stream stopped with finish_reason=%s; recorded output is retained."
                reason)
      "Provider stream ended before a finish reason was received; recorded output is retained. Retry the turn to continue."))
   ((and (gethash :chat-stream state)
         (cl-some (lambda (call) (plist-member call :function))
                  (plist-get info :tool-use)))
    ;; gptel finalizes chat tool arguments only on the DONE marker.  A
    ;; finish reason alone cannot make raw partial call records executable.
    "Provider tool-call stream ended before tool arguments were finalized; recorded output is retained.")
   ((and (gethash :native-stream state)
         (not (equal (gethash :native-response-status state) "completed")))
    (format "Provider response ended with status %s; recorded output is retained."
            (or (gethash :native-response-status state) "incomplete")))))

(defconst magent-sampling-gptel--dsml-tool-calls-open
  "<｜｜DSML｜｜tool_calls>"
  "Opening marker for textual DSML tool-call envelopes.")

(defconst magent-sampling-gptel--dsml-tool-calls-close
  "</｜｜DSML｜｜tool_calls>"
  "Closing marker for textual DSML tool-call envelopes.")

(defconst magent-sampling-gptel--textual-tool-call-max-length 200000
  "Maximum text length considered for textual DSML tool-call parsing.")

(defun magent-sampling-gptel--parse-dsml-tag-attr
    (text pos tag attr)
  "Return (VALUE . BODY-START) for TAG ATTR in TEXT at POS, or nil."
  (let* ((prefix (format "<｜｜DSML｜｜%s " tag))
         (attr-prefix (format "%s=\"" attr))
         (tag-start (string-search prefix text pos)))
    (when (and tag-start (= tag-start pos))
      (let* ((attr-start (string-search attr-prefix text
                                         (+ tag-start (length prefix))))
             (value-start (and attr-start
                               (+ attr-start (length attr-prefix))))
             (value-end (and value-start
                             (string-search "\"" text value-start)))
             (tag-end (and value-end
                           (string-search ">" text value-end))))
        (when (and value-start value-end tag-end)
          (cons (substring text value-start value-end)
                (1+ tag-end)))))))

(defun magent-sampling-gptel--parse-dsml-tool-call-params (body)
  "Return a plist of textual DSML parameter values from BODY."
  (let ((pos 0)
        (close "</｜｜DSML｜｜parameter>")
        args)
    (while (< pos (length body))
      (let ((start (string-search "<｜｜DSML｜｜parameter " body pos)))
        (if (null start)
            (setq pos (length body))
          (let* ((parsed (magent-sampling-gptel--parse-dsml-tag-attr
                          body start "parameter" "name"))
                 (name (car-safe parsed))
                 (content-start (cdr-safe parsed))
                 (content-end (and content-start
                                   (string-search close body content-start))))
            (if (not (and name content-start content-end))
                (setq pos (length body))
              (setq args
                    (plist-put
                     args
                     (intern (concat ":" name))
                     (string-trim
                      (substring body content-start content-end)))
                    pos (+ content-end (length close))))))))
    args))

(defun magent-sampling-gptel--parse-dsml-tool-calls (text &optional metadata)
  "Return normalized tool-call events parsed from textual DSML TEXT.
Tool-call blocks may appear as a pure envelope or embedded in surrounding
assistant prose."
  (when (and (stringp text)
             (<= (length text)
                 magent-sampling-gptel--textual-tool-call-max-length))
    (let ((pos 0)
          (invoke-close "</｜｜DSML｜｜invoke>")
          events
          (index 0)
          (metadata (if (plist-member metadata :provider)
                        metadata
                      (append (list :provider 'gptel) metadata))))
      (while (< pos (length text))
        (let ((block-start
               (string-search
                magent-sampling-gptel--dsml-tool-calls-open text pos)))
          (if (null block-start)
              (setq pos (length text))
            (let* ((block-body-start
                    (+ block-start
                       (length magent-sampling-gptel--dsml-tool-calls-open)))
                   (block-end
                    (string-search
                     magent-sampling-gptel--dsml-tool-calls-close
                     text
                     block-body-start)))
              (if (null block-end)
                  (setq pos (length text))
                (let* ((block-body (substring text block-body-start block-end))
                       (block-pos 0))
                  (while (< block-pos (length block-body))
                    (let ((start (string-search
                                  "<｜｜DSML｜｜invoke "
                                  block-body
                                  block-pos)))
                      (if (null start)
                          (setq block-pos (length block-body))
                        (let* ((parsed
                                (magent-sampling-gptel--parse-dsml-tag-attr
                                 block-body start "invoke" "name"))
                               (name (car-safe parsed))
                               (body-start (cdr-safe parsed))
                               (body-end
                                (and body-start
                                     (string-search
                                      invoke-close
                                      block-body
                                      body-start))))
                          (if (not (and name body-start body-end))
                              (setq block-pos (length block-body))
                            (cl-incf index)
                            (let* ((raw-text
                                    (substring
                                     block-body
                                     start
                                     (+ body-end (length invoke-close))))
                                   (body
                                    (substring block-body
                                               body-start
                                               body-end))
                                   (args
                                    (magent-sampling-gptel--parse-dsml-tool-call-params
                                     body))
                                   (id (format
                                        "textual-dsml-%d-%s"
                                        index
                                        (substring
                                         (secure-hash 'sha1 raw-text)
                                         0 10)))
                                   (raw-call (list :id id
                                                   :name name
                                                   :args args
                                                   :source 'textual-dsml)))
                              (push (magent-sampling-tool-call-event
                                     id name args raw-call metadata)
                                    events)
                              (setq block-pos
                                    (+ body-end
                                       (length invoke-close)))))))))
                  (setq pos
                        (+ block-end
                           (length
                            magent-sampling-gptel--dsml-tool-calls-close)))))))))
      (nreverse events))))

(defun magent-sampling-gptel--emit-tool-call-batch
    (request state events metadata &optional continuation)
  "Emit normalized tool-call EVENTS followed by a batch-end event."
  (puthash :terminal-emitted t state)
  (dolist (event events)
    (magent-sampling-gptel--emit request event))
  (magent-sampling-gptel--emit
   request
   (magent-sampling-tool-call-batch-end-event metadata continuation)))

(defun magent-sampling-gptel--record-textual-tool-result (record result)
  "Store model-visible RESULT in textual tool RECORD."
  (plist-put record :output
             (if (magent-tool-result-p result)
                 (magent-tool-result-output-string result)
               (gptel--to-string result)))
  (plist-put record :done t))

(defun magent-sampling-gptel--textual-tool-result-message (records)
  "Return an OpenAI chat user message containing textual tool RECORDS."
  (list
   :role "user"
   :content
   (concat
    "The previous model response encoded tool requests as assistant text "
    "instead of using the provider's tool-call protocol.  Magent recovered "
    "and executed those requests.  Continue from these results, and use the "
    "native tool-call protocol for any further tools.\n\n"
    (magent-json-encode
     (list
      :recovered_textual_tool_results
      (vconcat
       (mapcar
        (lambda (record)
          (list :id (plist-get record :id)
                :name (plist-get record :name)
                :arguments
                (magent-json-safe-value (plist-get record :arguments))
                :output (plist-get record :output)))
        records)))))))

(defun magent-sampling-gptel--openai-chat-continuation-supported-p (fsm info)
  "Return non-nil when FSM and INFO support native OpenAI chat continuation."
  (let* ((backend (and (listp info) (plist-get info :backend)))
         (data (and (listp info) (plist-get info :data)))
         (messages (and (listp data) (plist-get data :messages))))
    (and fsm
         backend
         (fboundp 'gptel-openai-p)
         (gptel-openai-p backend)
         (vectorp messages))))

(defun magent-sampling-gptel--continue-with-user-message (fsm state message)
  "Append OpenAI chat MESSAGE to FSM's context and continue it."
  (let ((info (gptel-fsm-info fsm)))
    (gptel--inject-prompt
     (plist-get info :backend)
     (plist-get info :data)
     message)
    (plist-put info :magent-after-tool-output t)
    (magent-sampling-gptel--reset-sample-state state info)
    (gptel--fsm-transition fsm 'WAIT)))

(defun magent-sampling-gptel--continue-textual-tool-use
    (fsm state records)
  "Append textual tool RECORDS to FSM's native context and continue it."
  (unless (cl-every (lambda (record) (plist-get record :done)) records)
    (error "Cannot continue gptel request before all textual tools finish"))
  (magent-sampling-gptel--continue-with-user-message
   fsm state (magent-sampling-gptel--textual-tool-result-message records)))

(defun magent-sampling-gptel--prepare-textual-continuation
    (fsm state info events)
  "Attach result callbacks to textual EVENTS and return their continuation."
  (when (magent-sampling-gptel--openai-chat-continuation-supported-p fsm info)
    (let ((records
           (mapcar
            (lambda (event)
              (list :id (magent-sampling-event-id event)
                    :name (magent-sampling-event-name event)
                    :arguments (magent-sampling-event-arguments event)
                    :output nil
                    :done nil))
            events))
          resumed)
      (cl-mapc
       (lambda (event record)
         (magent-sampling-event-set-result-callback
          event
          (apply-partially
           #'magent-sampling-gptel--record-textual-tool-result record)))
       events records)
      (lambda ()
        (unless resumed
          (unless (cl-every (lambda (record) (plist-get record :done))
                            records)
            (error
             "Cannot continue gptel request before all textual tools finish"))
          (setq resumed t)
          (magent-sampling-gptel--continue-textual-tool-use
           fsm state records))))))

(defun magent-sampling-gptel--emit-completed-or-textual-tool-calls
    (request state info text &optional fsm)
  "Emit completion TEXT, or convert textual DSML tool calls into tool events.
Return a symbol describing completion, including whether the native provider
context remains paused for Magent recovery."
  (when (gethash :native-stream state)
    (setq text (or (gethash :native-final-text state) "")))
  (let* ((metadata (append (magent-sampling-gptel--metadata info)
                           (when (gethash :native-stream state)
                             (list :native-messages t
                                   :response-status (gethash :native-response-status state)))))
         (events (magent-sampling-gptel--parse-dsml-tool-calls text metadata)))
    (cond
     ((magent-sampling-gptel--incomplete-stream-message state info)
      (magent-sampling-gptel--emit-terminal
       request state
       (magent-sampling-error-event
        (magent-sampling-gptel--incomplete-stream-message state info)
        (append metadata '(:reason incomplete-response))))
      'failed)
     (events
      (let ((continuation
               (magent-sampling-gptel--prepare-textual-continuation
                fsm state info events)))
          (magent-sampling-gptel--flush-reasoning request state info)
          (magent-sampling-gptel--emit-tool-call-batch
           request state events
           (append metadata '(:source textual-dsml))
           continuation)
          (if continuation 'tool-call-paused 'tool-call)))
     (t
      (unless (string-empty-p (or text ""))
        (magent-sampling-gptel--flush-reasoning request state info))
      (magent-sampling-gptel--emit-terminal
       request
       state
       (magent-sampling-completed-event
        text
        (and (listp info) (plist-get info :tokens))
        (and (listp info) (plist-get info :stop-reason))
        metadata))
      'completed))))

(defun magent-sampling-gptel--metadata (info)
  "Return adapter metadata extracted from gptel INFO."
  (let ((metadata (list :provider 'gptel)))
    (dolist (key '(:status :http-status :error :tokens :stop-reason))
      (when-let* ((value (plist-get info key)))
        (setq metadata (append metadata (list key value)))))
    (when-let* ((exit-code (plist-get info :magent-curl-exit-code)))
      (setq metadata (append metadata (list :curl-exit-code exit-code))))
    (when-let* ((provider-error (plist-get info :magent-provider-error)))
      (setq metadata
            (append metadata
                    (list :provider-error
                          (magent-json-safe-value provider-error)))))
    metadata))

(defun magent-sampling-gptel--provider-error-message (provider-error)
  "Return a concise message for structured PROVIDER-ERROR."
  (cond
   ((stringp provider-error) provider-error)
   ((listp provider-error)
    (let ((message (or (plist-get provider-error :message)
                       (plist-get provider-error :detail))))
      (if (stringp message)
          message
        (format "%S" provider-error))))
   (provider-error (format "%S" provider-error))))

(defun magent-sampling-gptel--error-message (info)
  "Return the most useful provider error message from gptel INFO."
  (let ((captured-error (plist-get info :magent-provider-error))
        (provider-error (plist-get info :error))
        (status (plist-get info :status)))
    (cond
     (captured-error
      (magent-sampling-gptel--provider-error-message captured-error))
     (provider-error
      (magent-sampling-gptel--provider-error-message provider-error))
     (status (format "%s" status))
     (t "gptel request failed"))))

(defun magent-sampling-gptel--tool-name (tool-spec raw-call)
  "Return the tool name from TOOL-SPEC or RAW-CALL."
  (or (and (fboundp 'gptel-tool-p)
           tool-spec
           (gptel-tool-p tool-spec)
           (fboundp 'gptel-tool-name)
           (gptel-tool-name tool-spec))
      (plist-get raw-call :name)))

(defun magent-sampling-gptel--tool-id (raw-call)
  "Return a stable id from RAW-CALL, when present."
  (or (plist-get raw-call :id)
      (plist-get raw-call :call-id)
      (plist-get raw-call :tool-call-id)))

(defun magent-sampling-gptel--normalize-tool-call (call &optional metadata)
  "Convert one gptel CALL into a normalized tool-call event.
METADATA is merged into the event metadata."
  (let* ((tool-spec (nth 0 call))
         (args (nth 1 call))
         (raw-call (or (nth 3 call)
                       (list :name (magent-sampling-gptel--tool-name tool-spec nil)
                             :args args)))
         (name (magent-sampling-gptel--tool-name tool-spec raw-call)))
    (magent-sampling-tool-call-event
     (magent-sampling-gptel--tool-id raw-call)
     name
     args
     raw-call
     (if (plist-member metadata :provider)
         metadata
       (append (list :provider 'gptel) metadata))
     (nth 2 call))))

(defun magent-sampling-gptel--record-tool-result
    (info tool-spec tool-call result)
  "Record RESULT for TOOL-CALL in gptel INFO without resuming the request."
  (let ((result (if (magent-tool-result-p result)
                    (magent-tool-result-output-string result)
                  (gptel--to-string result))))
    (push (list tool-spec (plist-get tool-call :args) result)
          (plist-get info :tool-result))
    (plist-put tool-call :result result)))

(defun magent-sampling-gptel--reset-sample-state (state &optional info retry-p)
  "Reset adapter STATE and optional gptel INFO before continuation.
RETRY-P preserves the current input checkpoint and retry count."
  (unless retry-p
    (remhash :retry-count state)
    (remhash :sample-input state))
  (dolist (key '(:native-stream :native-input :native-input-captured
                 :native-text-ids :native-reasoning-ids :native-done-ids :native-final-text
                 :native-response-status :chat-stream :chat-finish-reason))
    (remhash key state))
  (puthash :text-chunks nil state)
  (puthash :reasoning-chunks nil state)
  (puthash :reasoning-emitted nil state)
  (puthash :reasoning-ended nil state)
  (puthash :terminal-emitted nil state)
  (when (listp info)
    (dolist (key '(:content :stop-reason :partial_json :reasoning-chunks
                   :reasoning-block :tool-pending :magent-provider-error
                   :magent-curl-exit-code))
      (plist-put info key nil))))

(defun magent-sampling-gptel--write-curl-payload (payload send process data)
  "Split only PAYLOAD into pipe-sized writes, passing other DATA to SEND.
On macOS a full pipe can stall Emacs for tens of milliseconds on each
retry.  Let PROCESS drain between writes without running unrelated timers."
  (if (not (eq payload data))
      (funcall send process data)
    ;; gptel can return either bytes or text.  Split at character
    ;; boundaries and allow up to four UTF-8 bytes per character.
    (let ((size (if (multibyte-string-p data) 4096 16384))
          (total (length data)))
      (cl-loop for start from 0 below total by size
               for end = (min total (+ start size))
               do (funcall send process (substring data start end))
               when (< end total)
               do (accept-process-output process 0.00001 nil 0)))))

(defun magent-sampling-gptel--send-curl-request (fsm)
  "Bound synchronous writes of the encoded curl request for FSM on macOS.
gptel still owns the process, coding system, EOF and response handling."
  (let* ((info (gptel-fsm-info fsm))
         writer
         (capture
          (lambda (build request &rest args)
            (let ((data (apply build request args)))
              (when (and (eq request info) (not writer)
                         (stringp data) (> (string-bytes data) (* 64 1024)))
                (setq writer (apply-partially
                              #'magent-sampling-gptel--write-curl-payload data))
                (advice-add 'process-send-string :around writer))
              data))))
    (unwind-protect
        (progn
          (advice-add 'gptel-curl--get-config :around capture)
          (gptel--handle-wait fsm))
      (when writer (advice-remove 'process-send-string writer))
      (advice-remove 'gptel-curl--get-config capture))))

(defun magent-sampling-gptel--handle-wait (state fsm)
  "Capture retry input in STATE before gptel sends FSM's request."
  (let ((info (gptel-fsm-info fsm)))
    (magent-sampling-gptel--sanitize-assistant-tool-calls info)
    (when (and state (plist-get info :stream)
               (magent-sampling-gptel--backend-openai-chat-p (plist-get info :backend))
               (not (gethash :sample-input state)))
      (puthash :sample-input (copy-tree (plist-get info :data) t) state)))
  ;; gptel may pretty-print the entire request in its log on every tool
  ;; continuation.  That freshly inserted JSON has no positions to preserve.
  ;; Keep the formatted log, but skip the expensive character-level diff.
  (let ((json-pretty-print-max-secs 0))
    (if (and (eq system-type 'darwin) gptel-use-curl
             (fboundp 'gptel-curl--get-config))
        (magent-sampling-gptel--send-curl-request fsm)
      (gptel--handle-wait fsm))))

(defun magent-sampling-gptel--cancel-retry (state)
  "Cancel a pending retry owned by adapter STATE."
  (when-let* ((timer (gethash :retry-timer state)))
    (cancel-timer timer)
    (remhash :retry-timer state)))

(defun magent-sampling-gptel--report-incomplete-stream
    (request state buffer info fsm)
  "Report truncation, offering a single-use retry of FSM's original input.
The caller decides whether to invoke the continuation.  No retry executes
tools, changes the prompt, or reuses partial model output."
  (let* ((eligible (and fsm (gethash :sample-input state)
                        (gethash :chat-stream state)
                        (null (gethash :chat-finish-reason state))
                        (or (not (plist-get info :error))
                            (magent-sampling-gptel--partial-chat-transfer-p state info))
                        (not (plist-get info :magent-provider-error))
                        (string-empty-p (magent-sampling-gptel--streamed-text state))))
         (attempt (1+ (or (gethash :retry-count state) 0)))
         (delay (min 5 (expt 2 (min 3 (1- attempt)))))
         resumed
         (event
          (magent-sampling-event-create
           'error
           :message (magent-sampling-gptel--incomplete-stream-message state info)
           :metadata (append (magent-sampling-gptel--metadata info)
                             '(:reason incomplete-response)
                             (when eligible (list :retry-attempt attempt :retry-delay delay))))))
    (when eligible
      (magent-sampling-event-set-continuation
       event
       (lambda ()
         (unless resumed
           (setq resumed t)
           (with-current-buffer buffer
             (add-hook 'kill-buffer-hook
                       (apply-partially #'magent-sampling-gptel--cancel-retry state) nil t))
           ;; Wait until the old transport callback/FSM cleanup has unwound.
           ;; Keep terminal-emitted set so late callbacks cannot dispatch tools.
           (puthash
            :retry-timer
            (run-at-time
             delay nil
             (lambda ()
               (remhash :retry-timer state)
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (condition-case err
                       (progn
                         (plist-put info :data (copy-tree (gethash :sample-input state) t))
                         (magent-sampling-gptel--reset-sample-state state info t)
                         (puthash :retry-count attempt state)
                         (gptel--fsm-transition fsm 'WAIT))
                     (error
                      (puthash :terminal-emitted nil state)
                      (magent-sampling-gptel--emit-terminal
                       request state
                       (magent-sampling-error-event
                        (format "Provider retry failed: %s" (error-message-string err))
                        '(:reason retry-failed)))
                      (when (buffer-live-p buffer) (kill-buffer buffer))))))))
            state)))))
    (magent-sampling-gptel--emit-terminal request state event)
    (unless resumed
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun magent-sampling-gptel--continue-tool-use (fsm state)
  "Inject completed tool results into FSM and continue its provider request."
  (let* ((info (gptel-fsm-info fsm))
         (tool-use (plist-get info :tool-use)))
    (unless tool-use
      (error "No gptel tool calls are available to continue"))
    (unless (cl-every (lambda (tool-call)
                        (plist-member tool-call :result))
                      tool-use)
      (error "Cannot continue gptel request before all tools finish"))
    (gptel--inject-prompt
     (plist-get info :backend)
     (plist-get info :data)
     (gptel--parse-tool-results (plist-get info :backend) tool-use))
    (plist-put info :tool-pending nil)
    (plist-put info :magent-tool-continuation nil)
    (plist-put info :magent-after-tool-output t)
    (magent-sampling-gptel--reset-sample-state state info)
    (gptel--fsm-transition fsm 'WAIT)))

(defun magent-sampling-gptel--handle-tool-use (state fsm)
  "Report pending gptel tool calls and pause FSM for Magent execution."
  (when-let* ((info (gptel-fsm-info fsm))
              (callback (plist-get info :callback))
              (tools (plist-get info :tools))
              (tool-use (cl-remove-if (lambda (tc) (plist-get tc :result))
                                      (plist-get info :tool-use))))
    (magent-sampling-gptel--sanitize-info info)
    (let (pending-calls
          resumed)
      (dolist (tool-call tool-use)
        (let* ((name (plist-get tool-call :name))
               (tool-spec (cl-find-if
                           (lambda (ts)
                             (equal (gptel-tool-name ts) name))
                           tools))
               (args (plist-get tool-call :args))
               (result-callback
                (apply-partially #'magent-sampling-gptel--record-tool-result
                                 info tool-spec tool-call)))
          (push (list tool-spec args result-callback tool-call)
                pending-calls)))
      (plist-put info :tool-pending t)
      (plist-put
       info :magent-tool-continuation
       (lambda ()
         (unless resumed
           (setq resumed t)
           (magent-sampling-gptel--continue-tool-use fsm state))))
      (funcall callback (cons 'tool-call (nreverse pending-calls)) info))))

(defun magent-sampling-gptel--handle-done (request state buffer fsm)
  "Emit a completion if gptel reaches DONE without a final callback.
Some providers can return reasoning-only non-streaming responses.  gptel
emits the reasoning callback, then reaches DONE without invoking the
normal response callback because there is no content field.  Magent still
needs a terminal event to cancel request timeout handling and release UI
input."
  (when (and request state)
    (let ((info (gptel-fsm-info fsm)))
      (unless (or (gethash :terminal-emitted state)
                  (magent-sampling-gptel--pending-tool-use-p info)
                  (and (listp info) (plist-get info :error)))
        (let ((content (and (listp info) (plist-get info :content))))
          (when (or (and (stringp content)
                         (not (string-empty-p content)))
                    (not (string-empty-p
                          (magent-sampling-gptel--streamed-text state))))
            (magent-sampling-gptel--flush-reasoning request state info)))
        (unless
            (memq
             (magent-sampling-gptel--emit-completed-or-textual-tool-calls
              request
              state
              info
              (magent-sampling-gptel--final-text state info)
              fsm)
             '(tool-call-paused completed-paused))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(defun magent-sampling-gptel--make-sampling-fsm (&optional request state buffer)
  "Create a gptel FSM for one model sampling request.
gptel owns transport and its native request data.  Magent pauses the FSM at
tool calls, executes them itself, and explicitly resumes the same context."
  (gptel-make-fsm
   :table `((INIT . ((t . WAIT)))
            (WAIT . ((t . TYPE)))
            (TYPE . ((,#'gptel--error-p . ERRS)
                     (,#'gptel--tool-use-p . TOOL)
                     (t . DONE)))
            (TOOL . ((t . DONE))))
   :handlers `((WAIT ,(apply-partially #'magent-sampling-gptel--handle-wait state))
               (TOOL ,(apply-partially
                       #'magent-sampling-gptel--handle-tool-use state))
               (DONE ,(apply-partially #'magent-sampling-gptel--handle-done
                                        request state buffer)
                     ,#'gptel--handle-post)
               (ERRS ,#'gptel--handle-post)
               (ABRT ,#'gptel--handle-post))))

(defun magent-sampling-gptel--callback
    (request state buffer response info &optional fsm)
  "Map gptel RESPONSE and INFO to normalized events for REQUEST."
  (cond
   ((gethash :terminal-emitted state) nil)
   ((and (null response)
         (magent-sampling-gptel--partial-chat-transfer-p state info))
    (magent-sampling-gptel--report-incomplete-stream request state buffer info fsm))
   ((and (eq response t) (or (plist-get info :error) (plist-get info :magent-provider-error)))
    (magent-sampling-gptel--emit-terminal
     request state
     (magent-sampling-error-event (magent-sampling-gptel--error-message info)
                                 (magent-sampling-gptel--metadata info)))
    (when (buffer-live-p buffer) (kill-buffer buffer)))
   ((and (eq response t)
         (magent-sampling-gptel--incomplete-stream-message state info))
    ;; Reject truncated tool arguments before the transport enters TOOL.
    (magent-sampling-gptel--report-incomplete-stream request state buffer info fsm))
   ((and (gethash :native-stream state)
         (or (stringp response)
             (and (consp response) (eq (car response) 'reasoning))))
    ;; Ordered native events have already delivered these aggregate callbacks.
    nil)
   ((stringp response)
    (if (and (not (plist-get info :stream))
             (not (magent-sampling-gptel--pending-tool-use-p info)))
        (unless
            (memq
             (magent-sampling-gptel--emit-completed-or-textual-tool-calls
              request state info response fsm)
             '(tool-call-paused completed-paused))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))
      (push response (gethash :text-chunks state))
      (magent-sampling-gptel--emit
       request
       (magent-sampling-text-delta-event
        response
        (magent-sampling-gptel--metadata info)))))
   ((and (consp response) (eq (car response) 'reasoning))
    (if (eq (cdr response) t)
        (progn
          (puthash :reasoning-ended t state)
          (when (gethash :reasoning-emitted state)
            (magent-sampling-gptel--emit
             request
             (magent-sampling-reasoning-end-event
              (magent-sampling-gptel--metadata info)))))
      (let ((text (or (cdr response) "")))
        (push text (gethash :reasoning-chunks state))
        (when (plist-get info :stream)
          (puthash :reasoning-emitted t state)
          (magent-sampling-gptel--emit
           request
           (magent-sampling-reasoning-delta-event
            text
            (magent-sampling-gptel--metadata info)))))))
   ((and (consp response) (eq (car response) 'tool-call))
    (magent-sampling-gptel--flush-reasoning request state info)
    (let ((calls (cdr response))
          (metadata (magent-sampling-gptel--metadata info)))
      (dolist (call calls)
        (magent-sampling-gptel--emit
         request
         (magent-sampling-gptel--normalize-tool-call call metadata)))
      (magent-sampling-gptel--emit
       request
       (magent-sampling-tool-call-batch-end-event
        metadata
        (plist-get info :magent-tool-continuation)))))
   ((eq response t)
    (if (magent-sampling-gptel--pending-tool-use-p info)
        nil
      (unless
          (memq
           (magent-sampling-gptel--emit-completed-or-textual-tool-calls
            request state info (magent-sampling-gptel--final-text state info) fsm)
           '(tool-call-paused completed-paused))
        (when (buffer-live-p buffer)
          (kill-buffer buffer)))))
   ((eq response 'abort)
    (magent-sampling-gptel--emit-terminal
     request
     state
     (magent-sampling-error-event
      "Request aborted"
      (append (magent-sampling-gptel--metadata info) '(:status abort))))
    (when (buffer-live-p buffer)
      (kill-buffer buffer)))
   ((null response)
    (magent-sampling-gptel--emit-terminal
     request
     state
     (magent-sampling-error-event
      (magent-sampling-gptel--error-message info)
      (magent-sampling-gptel--metadata info)))
    (when (buffer-live-p buffer)
      (kill-buffer buffer)))))

(defun magent-sampling-gptel--backend-openai-responses-p (backend)
  "Return non-nil when BACKEND uses OpenAI Responses wire format."
  (and backend
       (fboundp 'gptel-openai-responses-p)
       (gptel-openai-responses-p backend)))

(defun magent-sampling-gptel--backend-openai-chat-p (backend)
  "Return non-nil when BACKEND uses OpenAI-compatible chat wire format."
  (and backend
       (not (magent-sampling-gptel--backend-openai-responses-p backend))
       (fboundp 'gptel-openai-p)
       (gptel-openai-p backend)))

(defun magent-sampling-gptel--model-reasoning-capability (model)
  "Return `supported', `unsupported', or `unknown' for MODEL reasoning."
  (if (and (symbolp model)
           (plist-member (symbol-plist model) :capabilities))
      (if (cl-some (lambda (capability)
                     (member (format "%s" capability)
                             '("reasoning" "thinking")))
                   (get model :capabilities))
          'supported
        'unsupported)
    'unknown))

(defun magent-sampling-gptel--thinking-request-params
    (backend model thinking)
  "Return provider request params for BACKEND MODEL and THINKING.
An explicit mode is a behavioral guarantee.  Unsupported mappings fail
instead of silently falling back to provider defaults."
  (when-let* ((mode (magent-thinking-effective thinking)))
    (cond
     ((eq (type-of backend) 'gptel-deepseek)
      `(:thinking (:type ,(symbol-name mode))))
     ((and (eq mode 'disabled)
           (eq (magent-sampling-gptel--model-reasoning-capability model)
               'unsupported))
      nil)
     (t
      (error "Magent thinking mode %s is unsupported by gptel backend %s"
             mode (gptel-backend-name backend))))))

(defun magent-sampling-gptel--unsupported-effort
    (effort reason &optional fallback)
  "Handle unsupported EFFORT for REASON, optionally returning FALLBACK."
  (pcase magent-effort-unsupported-policy
    ('error
     (error "Magent effort %s is unsupported: %s" effort reason))
    ('warn-and-downgrade
     (magent-log
      "WARN effort=%s unsupported (%s)%s"
      effort reason
      (if fallback
          (format ", using %s" fallback)
        ", ignoring"))
     fallback)
    (_ nil)))

(defun magent-sampling-gptel--chat-effort (effort)
  "Return OpenAI-compatible chat EFFORT, applying xhigh policy."
  (if (eq effort 'xhigh)
      (magent-sampling-gptel--unsupported-effort
       effort
       "OpenAI-compatible chat requests do not advertise xhigh"
       'high)
    effort))

(defun magent-sampling-gptel--effort-request-params (backend effort)
  "Return provider request params for BACKEND and EFFORT, or nil."
  (let ((normalized (magent-effort-effective effort)))
    (when normalized
      (cond
       ((magent-sampling-gptel--backend-openai-responses-p backend)
        `(:reasoning (:effort ,(symbol-name normalized))))
       ((magent-sampling-gptel--backend-openai-chat-p backend)
        (when-let* ((chat-effort
                    (magent-sampling-gptel--chat-effort normalized)))
          `(:reasoning_effort ,(symbol-name chat-effort))))
       (t
        (magent-sampling-gptel--unsupported-effort
         normalized
         "backend does not advertise a Magent effort mapping")
        nil)))))

(defun magent-sampling-gptel--top-p-request-params (backend top-p)
  "Return provider request params for BACKEND and TOP-P, or nil."
  (when top-p
    (cond
     ((or (magent-sampling-gptel--backend-openai-responses-p backend)
          (magent-sampling-gptel--backend-openai-chat-p backend)
          (and (fboundp 'gptel-anthropic-p)
               (gptel-anthropic-p backend)))
      `(:top_p ,top-p))
     ((and (fboundp 'gptel-ollama-p)
           (gptel-ollama-p backend))
      `(:options (:top_p ,top-p)))
     ((or (and (fboundp 'gptel-gemini-p)
               (gptel-gemini-p backend))
          (and (fboundp 'gptel-bedrock-p)
               (gptel-bedrock-p backend)))
      ;; These providers nest top-p beside values that gptel constructs
      ;; later.  The managed curl boundary merges it into the final data.
      nil)
     (t
      (magent-log
       "WARN top-p=%s ignored: backend has no safe Magent mapping"
       top-p)
      nil))))

(defun magent-sampling-gptel--merge-request-params (base extra)
  "Return BASE request params with EXTRA taking precedence."
  (let ((merged (copy-sequence base)))
    (cl-loop for (key value) on extra by #'cddr
             for existing = (plist-get merged key)
             do (setq merged
                      (plist-put
                       merged key
                       (if (and (consp existing)
                                (consp value)
                                (magent-json--plist-p existing)
                                (magent-json--plist-p value))
                           (magent-sampling-gptel--merge-request-params
                            existing value)
                         value))))
    merged))

(defun magent-sampling-gptel-sample (request)
  "Start one gptel sampling request for REQUEST.
Return the request buffer as the abort handle.  REQUEST must be a
`magent-sampling-request'."
  (unless (magent-sampling-request-p request)
    (error "Expected magent-sampling-request, got: %S" request))
  (magent-sampling-gptel--install-boundary-advice)
  (let ((buffer (generate-new-buffer " *magent-sampling-gptel-request*"))
        (state (magent-sampling-gptel--make-state))
        (metadata (magent-sampling-request-metadata request)))
    (with-current-buffer buffer
      (when (magent-sampling-request-backend request)
        (setq-local gptel-backend (magent-sampling-request-backend request)))
      (when (magent-sampling-request-model request)
        (setq-local gptel-model (magent-sampling-request-model request)))
      (when (and (plist-member metadata :temperature)
                 (boundp 'gptel-temperature))
        (setq-local gptel-temperature (plist-get metadata :temperature)))
      (when-let* ((max-tokens
                   (magent-max-tokens-normalize-option
                    (plist-get metadata :max-tokens))))
        (setq-local gptel-max-tokens max-tokens))
      (let* ((thinking
              (magent-thinking-effective (plist-get metadata :thinking)))
             (sampling-params
              (magent-sampling-gptel--top-p-request-params
               gptel-backend (plist-get metadata :top-p))))
        (when-let* ((thinking-params
                    (magent-sampling-gptel--thinking-request-params
                     gptel-backend gptel-model thinking)))
          (setq sampling-params
                (magent-sampling-gptel--merge-request-params
                 sampling-params thinking-params)))
        (unless (eq thinking 'disabled)
          (when-let* ((effort-params
                      (magent-sampling-gptel--effort-request-params
                       gptel-backend
                       (plist-get metadata :effort))))
            (setq sampling-params
                  (magent-sampling-gptel--merge-request-params
                   sampling-params effort-params))))
        (when sampling-params
          (setq-local gptel--request-params
                      (magent-sampling-gptel--merge-request-params
                       gptel--request-params
                       sampling-params))))
      (setq-local gptel-tools (magent-sampling-request-tools request))
      (setq-local gptel-use-tools
                  (and gptel-tools
                       (not (plist-get metadata :disable-provider-tools))))
      (setq-local gptel-confirm-tool-calls t)
      (when (boundp 'magent-include-reasoning)
        (setq-local gptel-include-reasoning
                    (if (plist-member metadata :include-reasoning)
                        (plist-get metadata :include-reasoning)
                      magent-include-reasoning)))
      (when (and (magent-sampling-gptel--backend-openai-responses-p gptel-backend)
                 (not (eq (magent-thinking-effective (plist-get metadata :thinking))
                          'disabled)))
        (setq-local gptel--request-params
                    (magent-sampling-gptel--merge-request-params
                     gptel--request-params
                     (list :include
                           (vconcat (delete-dups
                                     (append (plist-get gptel--request-params :include)
                                             '("reasoning.encrypted_content"))))))))
      (let ((fsm (magent-sampling-gptel--make-sampling-fsm request state buffer))
            (magent-sampling-gptel--replay-request request))
        (gptel-request
            (magent-sampling-request-prompt request)
          :buffer buffer
          :context (append
                    (list :magent-sampling-gptel t
                          :magent-native-context (cons request state))
                    (when (plist-member metadata :top-p)
                      (list :top-p (plist-get metadata :top-p))))
          :system (magent-sampling-request-system request)
          :stream (magent-sampling-request-stream request)
          :fsm fsm
          :callback (lambda (response info)
                      (magent-sampling-gptel--callback
                       request state buffer response info fsm)))))
    buffer))

(provide 'magent-sampling-gptel)
;;; magent-sampling-gptel.el ends here
