;;; magent-agent.el --- Agent processing for Magent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Assisted-by: Codex:GPT-5.6, Magent:deepseek-v4-pro

;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Keywords: tools, ai

;;; Commentary:

;; Agent processing for Magent.  Consumes one canonical request context, builds
;; prompt lists from session history, applies per-agent gptel overrides, and
;; starts the Magent-owned loop.

;;; Code:

(require 'cl-lib)
(require 'gptel)
(require 'magent-agent-loop)
(require 'magent-lifecycle-events)
(require 'magent-sampling)
(require 'magent-sampling-gptel)
(require 'magent-project-instructions)
(require 'magent-protocol)
(require 'magent-runtime)
(require 'magent-tools)
(require 'magent-session)
(require 'magent-ledger)
(require 'magent-agent-registry)
(require 'magent-permission)
(require 'magent-prompt)

(declare-function magent-capability-resolution-skill-names
                  "magent-capability" t t)
(declare-function magent-capability-resolution-to-plist "magent-capability")
(declare-function magent-capability-resolve "magent-capability")
(declare-function magent-skills-get-instruction-prompts "magent-skills")
(declare-function magent-skills-missing-tools "magent-skills")
(declare-function magent-skills-dedupe-names "magent-skills")

;;; Agent execution

(defun magent-agent--request-live-p (request-live-p)
  "Return non-nil when REQUEST-LIVE-P allows callbacks to run."
  (or (null request-live-p)
      (funcall request-live-p)))

(defun magent-agent--completion-callback-text (loop event text-delta-seen)
  "Return assistant text that still needs a callback for EVENT.
LOOP has already accumulated EVENT by the time this helper is called.
When no text delta was seen, the current sample result should be rendered.
After text deltas, render only the completed event's text that
was not already emitted as text deltas."
  (let ((result (magent-agent-loop-result loop))
        (event-text (magent-sampling-event-text event))
        (streamed (magent-agent-loop-sample-text loop)))
    (cond
     ((not text-delta-seen)
      result)
     ((or (null event-text)
          (string-empty-p event-text))
      nil)
     ((or (string= streamed event-text)
          (string-prefix-p event-text streamed)
          (string-suffix-p event-text streamed))
      nil)
     ((string-prefix-p streamed event-text)
      (substring event-text (length streamed)))
     (t
      event-text))))

(defun magent-agent--request-project-root (request-context request-state)
  "Return the project root associated with REQUEST-CONTEXT or REQUEST-STATE."
  (or (and request-state
           (magent-request-context-project-root request-state))
      (and request-context
           (plist-get request-context :project-root))
      (and request-state
           (let ((scope (magent-request-context-scope request-state)))
             (and (stringp scope) scope)))
      (and request-context (plist-get request-context :working-directory))
      (magent-project-root nil t)))

(defun magent-agent--capabilities-enabled-p (request-context)
  "Return whether capability resolution is enabled for REQUEST-CONTEXT."
  (if (and (proper-list-p request-context)
           (plist-member request-context :capabilities-enabled))
      (eq (plist-get request-context :capabilities-enabled) t)
    magent-enable-capabilities))

(defun magent-agent--validate-explicit-skill-tools
    (skill-names available-tools scope)
  "Signal when explicit SKILL-NAMES require tools outside AVAILABLE-TOOLS."
  (when (and skill-names (require 'magent-skills nil t))
    (dolist (skill-name skill-names)
      (when-let* ((missing
                   (magent-skills-missing-tools
                    skill-name available-tools scope)))
        (error "Skill '%s' requires unavailable tool(s): %s"
               skill-name
               (mapconcat #'symbol-name missing ", "))))))

(cl-defun magent-agent-resolve-model-route
    (agent &key explicit-route parent-route phase)
  "Resolve and validate the model route for AGENT.
EXPLICIT-ROUTE is a request or session selection and has highest priority.
An explicit model on AGENT takes precedence over PARENT-ROUTE, which lets a
child agent override its inherited parent route.  Otherwise the current gptel
defaults are used.  PHASE is retained as a policy seam for future request
builders without adding a phase router today."
  (unless (magent-agent-info-p agent)
    (error "Expected Magent agent info, got: %S" agent))
  (let* ((agent-route (unless explicit-route
                        (magent-agent-info-model-route agent)))
         (selected (or explicit-route
                       agent-route
                       parent-route
                       (magent-sampling-gptel-default-route)))
         (source (cond
                  (explicit-route
                   (or (magent-model-route-source explicit-route) 'request))
                  (agent-route 'agent)
                  (parent-route 'parent)
                  (t 'gptel)))
         (route
          (magent-model-route-relabel
           selected source (magent-agent-info-name agent) phase)))
    (magent-sampling-gptel-validate-route route)))

(defun magent-agent--fail-request-turn
    (session turn-id request-scope detail)
  "Fail SESSION's TURN-ID with DETAIL.
REQUEST-SCOPE is used when scheduling persistence.  This helper is
idempotent so higher-level runtime error handling may safely repeat it."
  (when-let* ((thread (magent-session-thread-ledger session))
              (turn (and turn-id
                         (magent-thread-find-turn thread turn-id))))
    (unless (magent-thread-terminal-turn-p turn)
      (dolist (item (magent-thread-turn-items turn))
        (when (eq (magent-thread-item-status item) 'in-progress)
          (magent-thread-fail-item thread item detail)))
      (magent-thread-fail-turn thread turn-id detail)
      (condition-case err
          (magent-session-save-deferred-for-session
           session request-scope)
        (error
         (magent-log "ERROR startup failure session save failed: %s"
                     (error-message-string err)))))))

(defun magent-agent--context-system-message (project-root)
  "Return prompt context for PROJECT-ROOT."
  (when (and (stringp project-root)
             (not (string-empty-p project-root)))
    (magent-prompt-render "internal/project-context.org"
                          `((project-root . ,project-root)))))

(defun magent-agent--context-provider-messages
    (user-prompt request-context project-root)
  "Return trusted provider context for USER-PROMPT.
REQUEST-CONTEXT and PROJECT-ROOT are passed unchanged to every function in
`magent-context-provider-functions'.  Provider failures and invalid values are
logged without aborting the current turn."
  (let (messages)
    (dolist (provider magent-context-provider-functions (nreverse messages))
      (condition-case err
          (let ((message
                 (funcall provider user-prompt request-context project-root)))
            (cond
             ((null message))
             ((not (stringp message))
              (magent-log
               "WARN context provider %S returned a non-string value"
               provider))
             ((not (string-empty-p message))
              (push message messages))))
        (error
         (magent-log "WARN context provider %S failed: %s"
                     provider (error-message-string err)))))))

(defun magent-agent--compose-system-message
    (global-system-message agent-role-message
                           project-root context-provider-messages skill-prompts
                           &optional project-instructions)
  "Return system prompt from GLOBAL-SYSTEM-MESSAGE and prompt context.
AGENT-ROLE-MESSAGE supplements the universal contract instead of replacing it.
PROJECT-ROOT contributes workspace context, CONTEXT-PROVIDER-MESSAGES are
trusted request-local extension blocks, and SKILL-PROMPTS are active skills.
PROJECT-INSTRUCTIONS contains scoped repository instructions discovered by
Magent.
The runtime trust policy is appended last so every built-in or custom agent
receives the same instruction-provenance and permission invariants."
  (let ((context-message
         (magent-agent--context-system-message project-root))
        (skills-message
         (when skill-prompts
           (magent-prompt-render
            "internal/active-skills.org"
            `((skills . ,(mapconcat #'identity skill-prompts "\n\n"))))))
        (runtime-policy
         (magent-prompt-read "internal/runtime-policy.org")))
    (mapconcat
     #'identity
     (delq nil
           (append (list global-system-message
                         agent-role-message
                         context-message
                         project-instructions)
                   context-provider-messages
                   (list skills-message runtime-policy)))
     "\n\n")))

(cl-defun magent-agent--execute-turn
    (&key user-prompt callback capability-resolution request-state)
  "Execute USER-PROMPT through the Magent-owned agent loop.
CALLBACK is called with one final `magent-execution-result'.
CAPABILITY-RESOLUTION is an optional precomputed capability resolver
result for this turn.
REQUEST-STATE is the canonical `magent-request-context' carrying request
inputs and mutable execution state.  The capability resolver may auto-activate
instruction skills in addition to the explicit skills captured there.

The tool calling loop is managed by `magent-agent-loop'.  This function:
  1. Builds the prompt list from session history
  2. Retrieves per-agent overrides (backend, model, temperature, tools)
  3. Creates a normalized LLM request and starts loop execution
  4. Records the final response in the session via the callback"
  (let* ((session (magent-request-context-session request-state))
         (request-scope (or (magent-request-context-scope request-state)
                            (magent-session-current-scope)))
         (dispatch-context
          (magent-request-context-origin-context request-state))
         (agent (or (magent-request-context-agent request-state)
                    (and (magent-session-agent session)
                         (magent-agent-registry-get
                          (magent-agent-info-name
                           (magent-session-agent session))
                          request-scope))
                    (magent-agent-registry-get-default request-scope)))
         (effective-permission
          (or (magent-request-context-permission-profile request-state)
              (magent-agent-info-permission agent)))
         (inherited-context (magent-request-context-event-context request-state))
         (owns-context (null inherited-context))
         (context (or inherited-context
                      (magent-lifecycle-events-begin-turn
                       (format "Agent %s" (magent-agent-info-name agent)))))
         (process-turn-id (magent-request-context-turn-id request-state)))
    (condition-case err
        (progn
          (setf (magent-request-context-agent request-state) agent
                (magent-request-context-event-context request-state) context)
          ;; Freeze scalar audit attribution after the request-local agent is
          ;; selected.  Later UI/session mutations must not relabel this turn.
          (magent-request-context-audit-snapshot request-state)
          (let* ((thread (magent-session-thread-ledger session))
                 (state-turn-id process-turn-id)
                 (state-turn
                  (and state-turn-id
                       (magent-thread-find-turn thread state-turn-id))))
            (unless state-turn
              (setq state-turn
                    (magent-thread-create-turn
                     thread user-prompt nil (list :source 'agent-run-turn))
                    state-turn-id (magent-thread-turn-id state-turn)))
            (magent-thread-record-user-message-if-needed
             thread state-turn-id user-prompt nil
             (list :source 'agent-run-turn))
            (let* ((active-turn (magent-thread-active-turn
                                 (magent-session-thread-ledger session)))
                   (turn-id
                    (or (and state-turn state-turn-id)
                        (and active-turn
                             (magent-thread-turn-id active-turn)))))
              (setq process-turn-id turn-id)
              (when turn-id
                (setf (magent-request-context-turn-id request-state) turn-id))))
          (let* ((current-turn-id
                  (magent-request-context-turn-id request-state))
                 (prompt-list (magent-session-context-view
                               session 'provider current-turn-id))
                 (agent-role-msg (magent-agent-info-prompt agent))
                 (request-project-root
                  (magent-agent--request-project-root
                   dispatch-context request-state))
                 (tools
                  (magent-tools-get-gptel-tools-for-permission
                   effective-permission
                   (magent-request-context-tool-names request-state)))
                 (available-tool-names
                  (mapcar (lambda (tool) (intern (gptel-tool-name tool))) tools))
                 (explicit-skill-names
                  (magent-skills-dedupe-names
                   (magent-request-context-skill-names request-state)))
                 (_skill-tool-validation
                  (magent-agent--validate-explicit-skill-tools
                   explicit-skill-names available-tool-names request-scope))
                 (capability-resolution
                  (or capability-resolution
                      (when (and
                             (magent-agent--capabilities-enabled-p
                              dispatch-context)
                             (require 'magent-capability nil t))
                        (magent-capability-resolve
                         user-prompt dispatch-context explicit-skill-names
                         available-tool-names request-scope))))
                 (resolved-skill-names
                  (magent-skills-dedupe-names
                   (append
                    explicit-skill-names
                    (and capability-resolution
                         (magent-capability-resolution-skill-names
                          capability-resolution)))))
                 (skill-prompts (when (and (require 'magent-skills nil t)
                                           resolved-skill-names)
                                  (magent-skills-get-instruction-prompts
                                   resolved-skill-names request-scope)))
                 (context-provider-messages
                  (let ((messages (magent-agent--context-provider-messages
                                   user-prompt dispatch-context request-project-root))
                        (cwd (plist-get dispatch-context :working-directory)))
                    (when (and cwd (not (equal (directory-file-name cwd)
                                               (directory-file-name request-project-root))))
                      (push (format "Current working directory for tools is %S." cwd)
                            messages))
                    messages))
                 (project-instructions
                  (magent-project-instructions-system-message
                   request-project-root dispatch-context))
                 (system-msg
                  (magent-agent--compose-system-message
                   magent-system-prompt agent-role-msg
                   request-project-root context-provider-messages skill-prompts
                   project-instructions)))
            (when capability-resolution
              (magent-lifecycle-events-emit
               'capability-resolution
               :context context
               :resolution
               (magent-capability-resolution-to-plist capability-resolution)))
            (let ((parent-route
                   (magent-request-context-parent-model-route request-state)))
              (let* ((route
                       (magent-agent-resolve-model-route
                        agent
                        :explicit-route
                        (magent-request-context-model-route request-state)
                        :parent-route parent-route))
                      (independent-route
                       (and parent-route
                            (or (not (eq (magent-model-route-backend route)
                                         (magent-model-route-backend parent-route)))
                                (not (equal (magent-model-route-model route)
                                            (magent-model-route-model parent-route))))))
                      (inherited-temperature
                       (unless independent-route
                         (magent-request-context-temperature request-state)))
                      (inherited-top-p
                       (unless independent-route
                         (magent-request-context-top-p request-state)))
                      (max-tokens
                       (unless independent-route
                         (magent-max-tokens-normalize-option
                          (magent-request-context-max-tokens request-state))))
                      (inherited-effort
                       (unless independent-route
                         (magent-request-context-effort request-state)))
                      (inherited-thinking
                       (unless independent-route
                         (magent-request-context-thinking request-state)))
                      (backend (magent-model-route-backend route))
                      (model (magent-model-route-model route))
                      (temperature (or inherited-temperature
                                       (magent-agent-info-temperature agent)
                                       (and (boundp 'gptel-temperature)
                                            (default-value 'gptel-temperature))))
                      (top-p (or inherited-top-p
                                 (magent-agent-info-top-p agent)))
                      (effort-option (or inherited-effort
                                         (magent-agent-info-effort agent)
                                         (and independent-route 'auto)
                                         (magent-effort-option-or-auto
                                          magent-default-effort)))
                      (thinking-option
                       (or inherited-thinking
                           (magent-agent-info-thinking agent)
                           (and independent-route 'auto)
                           (magent-thinking-option-or-auto
                            magent-default-thinking)))
                      (thinking (magent-thinking-effective thinking-option))
                      (effort (unless (eq thinking 'disabled)
                                (magent-effort-effective effort-option))))
                 (setf (magent-request-context-project-root request-state)
                       (or (magent-request-context-project-root request-state)
                           request-project-root)
                       (magent-request-context-model-route request-state)
                       route
                       (magent-request-context-model request-state)
                       model
                       (magent-request-context-backend request-state)
                       backend
                       (magent-request-context-temperature request-state)
                       temperature
                       (magent-request-context-top-p request-state)
                       top-p
                       (magent-request-context-max-tokens request-state)
                       max-tokens
                       (magent-request-context-effort request-state)
                       effort-option
                       (magent-request-context-thinking request-state)
                       thinking-option
                       (magent-request-context-skill-names request-state)
                       (copy-sequence resolved-skill-names)
                       (magent-request-context-capability-context request-state)
                       (or (magent-request-context-capability-context
                            request-state)
                           (and capability-resolution
                                (magent-capability-resolution-to-plist
                                 capability-resolution))
                           dispatch-context)
                       (magent-request-context-permission-profile request-state)
                       effective-permission)
                 (magent-log "INFO agent=%s backend=%s model=%s route-source=%s effort=%s thinking=%s tools=[%s]"
                             (magent-agent-info-name agent)
                             (gptel-backend-name backend)
                             model
                             (magent-model-route-source route)
                             (if (eq thinking 'disabled)
                                 'suppressed
                               (or effort 'auto))
                             (or thinking 'auto)
                             (mapconcat #'gptel-tool-name tools ", "))
                 (when resolved-skill-names
                   (magent-log "INFO active skills=[%s]"
                               (mapconcat #'identity resolved-skill-names ", ")))
                 (let* ((gptel-backend backend)
                        (gptel-model model)
                        (gptel-temperature temperature)
                        (request-tools
                         (magent-agent-loop-tools-for-provider tools request-scope))
                        (_tool-capability-preflight
                         (when (and request-tools
                                    (eq (magent-sampling-gptel-route-tool-capability route)
                                        'unsupported))
                           (error
                            "Magent model %s on backend %s does not support tools"
                            model (gptel-backend-name backend))))
                        (gptel-tools request-tools)
                        (live-p (magent-request-context-live-p request-state))
                        (text-delta-seen nil)
                        (assistant-item nil)
                        (native-messages nil)
                        (reasoning-item nil)
                        (sampling-count 0)
                        pending-steer loop)
                   (cl-labels
                       ((current-turn-id
                          ()
                          (or (magent-request-context-turn-id request-state)
                              (and loop
                                   (magent-agent-loop-turn-id loop))
                              (and (magent-thread-active-turn
                                    (magent-session-thread-ledger session))
                                   (magent-thread-turn-id
                                    (magent-thread-active-turn
                                     (magent-session-thread-ledger session))))))
                        (ensure-assistant-item
                          ()
                          (or assistant-item
                              (when-let* ((thread (magent-session-thread-ledger
                                                   session))
                                          (turn-id (current-turn-id)))
                                (setq assistant-item
                                      (magent-thread-ensure-message-item
                                       thread turn-id 'assistant nil
                                       (list :source 'streaming)))
                                assistant-item)))
                        (ensure-reasoning-item
                          ()
                          (or reasoning-item
                              (when-let* ((thread (magent-session-thread-ledger
                                                   session))
                                          (turn-id (current-turn-id)))
                                (setq reasoning-item
                                      (magent-thread-start-item
                                       thread turn-id 'reasoning
                                       :metadata
                                       (list :source 'streaming
                                             :include-reasoning
                                             magent-include-reasoning)))
                                reasoning-item)))
                        (record-text-delta
                          (text)
                          (when-let* ((chunk (and (stringp text) text))
                                      (thread (magent-session-thread-ledger session))
                                      (item (ensure-assistant-item)))
                            (magent-thread-append-item-content thread item chunk)
                            (magent-session-save-deferred-for-session
                             session request-scope)))
                        (record-reasoning-delta
                          (text)
                          (when magent-include-reasoning
                            (when-let* ((chunk (and (stringp text) text))
                                        (thread (magent-session-thread-ledger session))
                                        (item (ensure-reasoning-item)))
                              (magent-thread-append-item-content thread item chunk)
                              (magent-session-save-deferred-for-session
                               session request-scope))))
                        (finish-reasoning-item
                          ()
                          (when-let* ((thread (magent-session-thread-ledger session))
                                      (item reasoning-item))
                            (unless (magent-thread-terminal-item-p item)
                              (magent-thread-complete-item
                               thread item
                               :content (magent-thread-item-content item)
                               :metadata (magent-thread-item-metadata item))
                              (magent-session-save-deferred-for-session
                               session request-scope))
                            (setq reasoning-item nil)))
                        (close-assistant
                          (phase &optional status)
                          (when assistant-item
                            (let ((thread (magent-session-thread-ledger session)))
                              (setf (magent-thread-item-phase assistant-item)
                                    (or (magent-thread-item-phase assistant-item)
                                        phase))
                              (unless (magent-thread-terminal-item-p assistant-item)
                                (if (eq status 'failed)
                                    (magent-thread-fail-item
                                     thread assistant-item "Incomplete assistant message")
                                  (magent-thread-complete-item thread assistant-item)))
                              (magent-session-save-deferred-for-session
                               session request-scope))
                            (setq assistant-item nil)))
                        (record-assistant-terminal
                          (status response metadata)
                          (let ((thread (magent-session-thread-ledger session))
                                (turn-id (current-turn-id)))
                            (unless (and thread turn-id)
                              (error "Turn %s is missing from its session ledger" turn-id))
                            (if (eq status 'completed)
                                (progn
                                  (unless (or assistant-item native-messages)
                                    (record-text-delta response))
                                  (close-assistant 'final_answer)
                                  (magent-thread-complete-turn
                                   thread turn-id (magent-agent-loop-usage loop)))
                              (close-assistant nil 'failed)
                              (let ((item (magent-thread-start-item
                                           thread turn-id 'message
                                           :role 'assistant :content response
                                           :metadata
                                           (append
                                            '(:source runtime-error)
                                            (cl-loop for key in '(:reason :provider :http-status :stop-reason)
                                                     when (plist-member metadata key)
                                                     append (list key (plist-get metadata key)))))))
                                (magent-thread-fail-item thread item response))
                              (magent-thread-fail-turn thread turn-id response))
                            (condition-case err
                                (magent-session-save-for-session session request-scope)
                              (error
                               (magent-log "ERROR immediate session save failed: %s"
                                           (error-message-string err))))))
                        (emit-request-start
                          ()
                          (magent-lifecycle-events-emit
                           'llm-request-start
                           :context context
                           :backend (and backend (gptel-backend-name backend))
                           :model (format "%s" model)
                           :prompt-count
                           (length
                            (magent-sampling-request-prompt
                             (magent-agent-loop-request loop)))
                           :tool-count
                           (length
                            (magent-sampling-request-tools
                             (magent-agent-loop-request loop)))
                           :system-prompt-length (length (or system-msg ""))))
                        (close-reasoning
                          ()
                          (finish-reasoning-item))
                        (prepare-sample
                          ()
                          (setq text-delta-seen nil native-messages nil)
                          (magent-agent-loop-begin-sample loop))
                        (sample
                          ()
                          (prepare-sample)
                          (cl-incf sampling-count)
                          (emit-request-start)
                          (magent-agent-loop-start loop))
                        (request-for-current-session
                          ()
                          (let ((request
                                 (magent-agent-loop-request-for-current-session
                                  loop)))
                            (magent-sampling-request-create
                             :prompt (magent-sampling-request-prompt request)
                             :system (magent-sampling-request-system request)
                             :tools request-tools
                             :model (magent-sampling-request-model request)
                             :backend (magent-sampling-request-backend request)
                             :stream t
                             :callback (magent-sampling-request-callback request)
                             :metadata (magent-sampling-request-metadata request))))
                        (rollback-current-sample-text
                          ()
                          (magent-agent-loop-discard-sample-text loop)
                          (when assistant-item
                            (setf (magent-thread-item-content assistant-item) "")
                            (magent-session-save-deferred-for-session
                             session request-scope)))
                        (sampling-limit-p
                          ()
                          (and (numberp magent-max-sampling-requests)
                               (> magent-max-sampling-requests 0)
                               (>= sampling-count magent-max-sampling-requests)))
                        (steer
                          (&optional text blocks success failure)
                          ;; A call without input probes this exact, live turn.
                          (when (and (not pending-steer)
                                     (not (sampling-limit-p))
                                     (magent-agent--request-live-p live-p)
                                     (not (magent-agent-loop--aborted-p loop))
                                     (memq (magent-agent-loop-status loop)
                                           '(running streaming reasoning tool-pending)))
                            (when text
                              (setq pending-steer (list text blocks success failure)))
                            t))
                        (reject-steer
                          ()
                          (when pending-steer
                            (let ((failure (nth 3 pending-steer)))
                              (setq pending-steer nil)
                              (with-demoted-errors "Magent Steer callback: %S"
                                (funcall failure "Turn stopped before Steer was applied")))))
                        (apply-steer
                          ()
                          ;; A paused provider continuation still has the old
                          ;; prompt.  Rebuild from completed ledger items instead.
                          (when (magent-agent-loop-tool-continuation loop)
                            (magent-agent-loop-set-tool-continuation loop nil)
                            (magent-agent-loop--abort-request-handle
                             (magent-agent-loop-request-handle loop)))
                          (pcase-let ((`(,text ,blocks ,success ,_) pending-steer))
                            (magent-thread-record-message
                             (magent-session-thread-ledger session) (current-turn-id)
                             'user text nil (list :source 'steer :content-blocks blocks))
                            (setq pending-steer nil)
                            (with-demoted-errors "Magent Steer callback: %S"
                              (funcall success (current-turn-id)))
                            (magent-session-save-deferred-for-session session request-scope)
                            (magent-request-context-notify request-state 'user-message :text text)))
                        (continue-turn
                          (outcome)
                          (if (sampling-limit-p)
                              (let ((failure-message
                                     (format
                                      "Maximum sampling requests reached for this turn (%d)"
                                      magent-max-sampling-requests)))
                                (magent-agent-loop-set-tool-continuation loop nil)
                                (finish-turn
                                 'failed failure-message
                                 (list :reason 'sampling-limit
                                       :sampling-count sampling-count
                                       :continuation-reason
                                       (plist-get outcome :reason))))
                            ;; A stream retry still belongs to the same sample.
                            (when (and pending-steer (not (plist-get outcome :retry)))
                              (apply-steer))
                            (let ((continuation
                                   (magent-agent-loop-tool-continuation loop)))
                              (magent-log
                               "INFO continuing model response: reason=%s count=%d"
                               (plist-get outcome :reason)
                               (1+ sampling-count))
                              (if (functionp continuation)
                                  (progn
                                    (magent-agent-loop-set-tool-continuation loop nil)
                                    (when-let* ((retry (plist-get outcome :retry)))
                                      (let* ((message (format "Stream interrupted; retrying %d/%d in %ss."
                                                              (plist-get retry :retry-attempt)
                                                              magent-stream-retry-limit
                                                              (plist-get retry :retry-delay)))
                                             (thread (magent-session-thread-ledger session))
                                             (item (magent-thread-start-item
                                                    thread (current-turn-id) 'notice
                                                    :content message :metadata retry)))
                                        (close-reasoning)
                                        (magent-thread-complete-item thread item)
                                        (magent-session-save-deferred-for-session session request-scope)
                                        (magent-request-context-notify
                                         request-state 'sampling-retry :text message)))
                                    (prepare-sample)
                                    (cl-incf sampling-count)
                                    (emit-request-start)
                                    (condition-case err
                                        (funcall continuation)
                                      (error
                                       (finish-turn
                                        'failed
                                        (format "Provider continuation failed: %s"
                                                (error-message-string err))))))
                                (setf (magent-agent-loop-request loop)
                                      (request-for-current-session))
                                (sample)))))
                        (emit-request-end
                          (status)
                          (magent-lifecycle-events-emit
                           'llm-request-end
                           :context context
                           :status status
                           :backend (and backend (gptel-backend-name backend))
                           :model (format "%s" model)))
                        (finish-turn
                          (status response &optional metadata)
                          (reject-steer)
                          (close-reasoning)
                          (emit-request-end status)
                          (when owns-context
                            (magent-lifecycle-events-end-turn context status))
                          (record-assistant-terminal status response metadata)
                          (when callback
                            (funcall callback
                                     (if (eq status 'completed)
                                         (magent-execution-result-completed
                                          response metadata)
                                       (magent-execution-result-failed
                                        response metadata)))))
                        (handle-completed-event
                          (event)
                          (let ((observer-text
                                 (unless native-messages
                                   (magent-agent--completion-callback-text
                                    loop event text-delta-seen))))
                            (when (and (stringp observer-text)
                                       (not (string-empty-p observer-text)))
                              (magent-request-context-notify
                               request-state 'assistant-delta :text observer-text)
                              (record-text-delta observer-text)))
                          (let ((result (or (magent-agent-loop-result loop) "")))
                            (if (string-blank-p result)
                                (let ((message "No final assistant response was received; completed tool operations are retained."))
                                  (setf (magent-agent-loop-status loop) 'failed
                                        (magent-agent-loop-error loop) message)
                                  (magent-request-context-notify
                                   request-state 'turn-error :message message
                                   :metadata '(:reason empty-completion))
                                  (finish-turn 'failed message
                                               '(:reason empty-completion)))
                              ;; A retry may have spent the last request.
                              ;; Keep its valid answer and reject only Steer.
                              (if (and pending-steer (not (sampling-limit-p)))
                                  (progn
                                    (close-reasoning)
                                    (close-assistant 'commentary)
                                    (emit-request-end 'completed)
                                    (continue-turn '(:reason steer)))
                                (magent-request-context-notify
                                 request-state 'assistant-complete :text result)
                                (finish-turn 'completed result)))))
                        (handle-event
                          (event)
                          (when (magent-agent--request-live-p live-p)
                            (let ((event-type (magent-sampling-event-type event)))
                              (pcase event-type
                                ('message-start
                                 (setq native-messages t)
                                 (close-reasoning)
                                 (close-assistant nil)
                                 (magent-request-context-notify request-state 'assistant-message-start)
                                 (let ((item (ensure-assistant-item)))
                                   (setf (magent-thread-item-phase item)
                                         (when-let* ((phase (plist-get
                                                            (magent-sampling-event-metadata event)
                                                            :phase)))
                                           (intern phase))
                                         (magent-thread-item-metadata item)
                                         (list :source 'streaming
                                               :native-id (magent-sampling-event-id event)))))
                                ('message-end
                                 (close-assistant
                                  (when-let* ((phase (plist-get
                                                     (magent-sampling-event-metadata event)
                                                     :phase)))
                                    (intern phase))))
                                ('provider-item
                                 (let* ((thread (magent-session-thread-ledger session))
                                        (item (magent-thread-start-item
                                               thread (current-turn-id) 'provider
                                               :metadata (magent-sampling-event-metadata event))))
                                   (magent-thread-complete-item thread item)
                                   (magent-session-save-deferred-for-session session request-scope)))
                                ('text-delta
                                 (close-reasoning)
                                 (magent-lifecycle-events-emit
                                  'text-delta
                                  :context context
                                  :text (magent-sampling-event-text event))
                                 (unless (string-empty-p
                                          (or (magent-sampling-event-text event) ""))
                                   (setq text-delta-seen t))
                                 (magent-request-context-notify
                                  request-state 'assistant-delta
                                  :text (magent-sampling-event-text event))
                                 (record-text-delta
                                  (magent-sampling-event-text event)))
                                ('reasoning-delta
                                 (magent-request-context-notify
                                  request-state 'reasoning-delta
                                  :text (magent-sampling-event-text event))
                                 (record-reasoning-delta
                                  (magent-sampling-event-text event)))
                                ('reasoning-end
                                 (magent-request-context-notify
                                  request-state 'reasoning-complete)
                                 (close-reasoning))
                                ('tool-call
                                 (close-reasoning)
                                 (magent-request-context-notify
                                  request-state 'tool-call-detected
                                  :tool-id (magent-sampling-event-id event)
                                  :name (magent-sampling-event-name event)
                                  :arguments (magent-sampling-event-arguments event)))
                                ('tool-call-batch-end
                                 (close-reasoning)
                                 (when (eq (plist-get (magent-sampling-event-metadata event)
                                                      :source)
                                           'textual-dsml)
                                   (rollback-current-sample-text))
                                 (close-assistant 'commentary)
                                 (emit-request-end 'tool-calls)
                                 (magent-agent-loop-dispatch-tool-calls
                                  loop
                                  (magent-agent-loop-create-orchestrator
                                   loop
                                   effective-permission
                                   request-state)
                                  (lambda (outcome)
                                    (if (and (eq (magent-agent-loop-status loop)
                                                 'failed)
                                             (stringp (plist-get outcome :result)))
                                        (finish-turn 'failed
                                                     (plist-get outcome :result))
                                      (continue-turn outcome)))))
                                ('completed
                                 (handle-completed-event event))
                                ('error
                                 (let* ((metadata (magent-sampling-event-metadata event))
                                        (attempt (plist-get metadata :retry-attempt)))
                                   (if (and (functionp (magent-sampling-event-continuation event))
                                            (integerp attempt)
                                            (<= attempt magent-stream-retry-limit))
                                       (continue-turn (list :reason 'stream-interrupted :retry metadata))
                                     (magent-request-context-notify
                                      request-state 'turn-error
                                      :message (magent-sampling-event-message event)
                                      :metadata metadata)
                                     (magent-agent-loop-set-tool-continuation loop nil)
                                     (finish-turn 'failed
                                                  (magent-sampling-event-message event)
                                                  metadata)))))))))
                     (setq loop
                           (magent-agent-loop-create
                            :session session
                            :request
                            (magent-sampling-request-create
                             :prompt prompt-list
                             :system system-msg
                             :tools request-tools
                             :model model
                             :backend backend
                             :stream t
                             :metadata (append
                                        (list :temperature temperature
                                              :top-p top-p)
                                        (when max-tokens
                                          (list :max-tokens max-tokens))
                                        (when effort
                                          (list :effort effort))
                                        (when thinking
                                          (list :thinking thinking)))
                             :callback #'handle-event)
                            :request-context request-state
                            :event-context context
                            :owns-event-context-p owns-context
                            :turn-id (magent-request-context-turn-id request-state)
                            :metadata (list :steer #'steer)
                            :sampler #'magent-sampling-gptel-sample))
                     (magent-agent-loop-abort-controller-register
                      (magent-agent-loop-abort-controller loop) #'reject-steer)
                     (sample)
                     loop))))))
      (error
       (let ((message (error-message-string err)))
         (magent-agent--fail-request-turn
          session process-turn-id request-scope message)
         (when owns-context
           (magent-lifecycle-events-end-turn context 'failed message)))
       (signal (car err) (cdr err))))))

(cl-defun magent-agent-run-turn
    (request-context &key capability-resolution on-complete)
  "Run the turn captured by REQUEST-CONTEXT.
This is the UI-neutral execution entry point.  REQUEST-CONTEXT is the single
request envelope; ON-COMPLETE receives one final `magent-execution-result'."
  (unless (magent-request-context-p request-context)
    (error "Expected a Magent request context, got: %S" request-context))
  (unless (magent-session-p
           (magent-request-context-session request-context))
    (error "Request context has no Magent session"))
  (when-let* ((agent (magent-request-context-agent request-context)))
    (when (eq (magent-agent-info-executor agent) 'codex)
      (error "Codex agents must be started as child jobs")))
  (unless (stringp (magent-request-context-prompt request-context))
    (error "Request context has no prompt"))
  (magent-agent--execute-turn
   :user-prompt (magent-request-context-prompt request-context)
   :callback on-complete
   :capability-resolution capability-resolution
   :request-state request-context))

(provide 'magent-agent)
;;; magent-agent.el ends here
