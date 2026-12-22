;;; magent-acp.el --- In-process ACP adapter for Magent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Assisted-by: Codex:GPT-5.6, Magent:deepseek-v4-pro

;;; Commentary:

;; ACP is a first-class Magent backend boundary.  The first transport is an
;; in-process `acp.el' client used by agent-shell; handlers are kept separate
;; from agent-shell-specific UI code.

;;; Code:

(declare-function magent-action-load-project-scope "magent-action-project")

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'acp)
(require 'magent-approval)
(require 'magent-agent-job)
(require 'magent-lifecycle-events)
(require 'magent-tools)
(require 'magent-agent-registry)
(require 'magent-config)
(require 'magent-json)
(require 'magent-sampling-gptel)
(require 'magent-protocol)
(require 'magent-runtime-api)
(require 'magent-session)
(require 'magent-ledger)
(require 'magent-action)
(require 'magent-skills)

(defconst magent-acp-protocol-version 1
  "ACP protocol version supported by Magent.")

(defconst magent-acp--local-control-plane-key :magent-local-control-plane
  "Private ACP client key marking Magent's in-process local transport.")

(defun magent-acp--start-client-locally (orig &rest args)
  "Run ORIG with ARGS locally for Magent's in-process ACP client.
`acp.el' starts a placeholder process even when custom in-process senders own
all protocol traffic.  Keep that implementation detail off the TRAMP host."
  (let ((client (plist-get args :client)))
    (if (and client
             (map-elt client magent-acp--local-control-plane-key))
        (let ((default-directory
               (file-name-as-directory
                (expand-file-name temporary-file-directory))))
          (when (file-remote-p default-directory)
            (error "Magent ACP requires a local temporary directory"))
          (apply orig args))
      (apply orig args))))

(unless (advice-member-p #'magent-acp--start-client-locally
                         'acp--start-client)
  (advice-add 'acp--start-client :around #'magent-acp--start-client-locally))

(defun magent-acp--content-block (text)
  "Return ACP text content block for TEXT."
  `((type . "text")
    (text . ,(if (stringp text) text (format "%s" (or text ""))))))

(defun magent-acp--metadata-string (value)
  "Return VALUE as a string suitable for ACP metadata fields."
  (cond
   ((stringp value) value)
   ((null value) "")
   ((listp value)
    (string-join (mapcar (lambda (item) (format "%s" item)) value)
                 ", "))
   (t (format "%s" value))))

(defun magent-acp--tool-content (text)
  "Return ACP tool result content object for TEXT."
  `((content . ,(magent-acp--content-block text))))

(defun magent-acp--iso-time (time)
  "Return TIME formatted as an ISO-8601 UTC string."
  (format-time-string "%FT%TZ" time t))

(defun magent-acp--mode-entry (agent)
  "Return ACP mode entry for AGENT."
  `((id . ,(magent-agent-info-name agent))
    (name . ,(magent-agent-info-name agent))
    (description . ,(magent-acp--metadata-string
                     (magent-agent-info-description agent)))))

(defun magent-acp--modes (&optional runtime-session)
  "Return ACP modes object for RUNTIME-SESSION."
  `((currentModeId . ,(or (and runtime-session
                                (magent-runtime-session-agent-name
                                 runtime-session))
                           magent-default-agent))
    (availableModes . ,(vconcat
                        (mapcar #'magent-acp--mode-entry
                                (magent-agent-registry-primary-agents
                                 (and runtime-session
                                      (magent-runtime-session-scope
                                       runtime-session))))))))

(defun magent-acp--model-descriptor-entry (descriptor)
  "Return an ACP legacy model entry for DESCRIPTOR."
  `((modelId . ,(magent-model-descriptor-id descriptor))
    (name . ,(magent-model-descriptor-name descriptor))
    (description . ,(magent-model-descriptor-description descriptor))))

(defun magent-acp--effective-model-route (&optional runtime-session)
  "Return the current effective route for RUNTIME-SESSION or gptel defaults."
  (if runtime-session
      (magent-runtime-session-effective-model-route runtime-session)
    (magent-sampling-gptel-validate-route
     (magent-sampling-gptel-default-route))))

(defun magent-acp--effective-model-descriptor (&optional runtime-session)
  "Return the catalog descriptor effective for RUNTIME-SESSION."
  (when (and (magent-sampling-gptel-model-catalog)
             (if runtime-session
                 (magent-runtime-session-model-routing-configured-p
                  runtime-session)
               (or (default-value 'gptel-backend)
                   (default-value 'gptel-model))))
    (let* ((route (magent-acp--effective-model-route runtime-session))
           (descriptor (magent-sampling-gptel-descriptor-for-route route)))
      (unless descriptor
        (error "Magent route %s:%s is absent from the gptel model registry"
               (gptel-backend-name (magent-model-route-backend route))
               (magent-model-route-model route)))
      descriptor)))

(defun magent-acp--models (&optional runtime-session)
  "Return ACP models for all gptel providers and RUNTIME-SESSION."
  (let ((current (magent-acp--effective-model-descriptor runtime-session)))
    `((currentModelId . ,(if current
                             (magent-model-descriptor-id current)
                           "unconfigured"))
      (availableModels
       . ,(vconcat
           (mapcar #'magent-acp--model-descriptor-entry
                   (magent-sampling-gptel-model-catalog)))))))

(defun magent-acp--model-option-entry (descriptor)
  "Return an ACP config option value for model DESCRIPTOR."
  `((value . ,(magent-model-descriptor-id descriptor))
    (name . ,(magent-model-descriptor-name descriptor))
    (description . ,(magent-model-descriptor-description descriptor))))

(defun magent-acp--model-config-option (runtime-session)
  "Return the ACP model config option for RUNTIME-SESSION."
  (let* ((effective (magent-acp--effective-model-descriptor runtime-session))
         (explicit
          (magent-runtime-session-model-route-option runtime-session))
         (current-value
          (if explicit
              (let ((descriptor
                     (magent-sampling-gptel-descriptor-for-route explicit)))
                (unless descriptor
                  (error "Explicit Magent model route is absent from gptel"))
                (magent-model-descriptor-id descriptor))
            magent-sampling-gptel-auto-model-id)))
    `((id . "model")
      (name . "Model")
      (description . "Provider and model for future Magent turns in this session.")
      (category . "model")
      (type . "select")
      (currentValue . ,current-value)
      (options
       . ,(vconcat
           (cons
            `((value . ,magent-sampling-gptel-auto-model-id)
              (name . ,(format "Auto → %s"
                               (if effective
                                   (magent-model-descriptor-name effective)
                                 "Unconfigured")))
              (description . "Use the selected agent model, then gptel defaults."))
            (mapcar #'magent-acp--model-option-entry
                    (magent-sampling-gptel-model-catalog))))))))

(defun magent-acp--effort-option-entry (effort)
  "Return ACP config option value entry for EFFORT."
  (let* ((option (magent-effort-option-or-auto effort))
         (value (symbol-name option))
         (name (pcase option
                 ('auto "Auto")
                 ('minimal "Minimal")
                 ('low "Low")
                 ('medium "Medium")
                 ('high "High")
                 ('xhigh "Extra high"))))
    `((value . ,value)
      (name . ,name)
      (description . ,(if (eq option 'auto)
                          "Use the provider or model default reasoning effort."
                        (format "Use %s reasoning effort." name))))))

(defun magent-acp--thinking-option-entry (thinking)
  "Return ACP config option value entry for THINKING."
  (let* ((option (magent-thinking-option-or-auto thinking))
         (value (symbol-name option))
         (name (pcase option
                 ('auto "Auto")
                 ('enabled "Enabled")
                 ('disabled "Disabled"))))
    `((value . ,value)
      (name . ,name)
      (description
       . ,(pcase option
            ('auto "Use the provider or model default thinking mode.")
            ('enabled "Require provider thinking when supported.")
            ('disabled "Disable provider thinking when supported."))))))

(defun magent-acp--config-options (runtime-session)
  "Return ACP config options for RUNTIME-SESSION."
  (vector
   `((id . "effort")
     (name . "Thought level")
     (description . "Reasoning effort for future Magent turns in this session.")
     (category . "thought_level")
     (type . "select")
     (currentValue
      . ,(magent-effort-option-string
          (magent-runtime-session-effort-option runtime-session)))
     (options . ,(vconcat (mapcar #'magent-acp--effort-option-entry
                                  magent-effort-option-values))))
   `((id . "thinking")
     (name . "Thinking mode")
     (description . "Thinking mode for future Magent turns in this session.")
     (category . "thought_level")
     (type . "select")
     (currentValue
      . ,(magent-thinking-option-string
          (magent-runtime-session-thinking-option runtime-session)))
     (options . ,(vconcat (mapcar #'magent-acp--thinking-option-entry
                                  magent-thinking-option-values))))
   `((id . "capabilities")
     (name . "Automatic capabilities")
     (description . "Resolve contextual instruction skills for future turns in this session.")
     (category . "other")
     (type . "select")
     (currentValue
      . ,(if (magent-runtime-session-capabilities-enabled-p runtime-session)
             "enabled"
           "disabled"))
     (options . [((value . "enabled")
                  (name . "Enabled")
                  (description . "Auto-activate matching instruction skills."))
                 ((value . "disabled")
                  (name . "Disabled")
                  (description . "Use only explicitly selected instruction skills."))]))
   (magent-acp--model-config-option runtime-session)))

(defun magent-acp--command-entry (command)
  "Return ACP available command entry for COMMAND."
  `((name . ,(magent-action-spec-name command))
    (description . ,(magent-acp--metadata-string
                     (magent-action-spec-description command)))))

(defun magent-acp--skill-command-name-p (name)
  "Return non-nil when NAME can be projected as an ACP skill command."
  (and (stringp name)
       (string-match-p "\\`[[:alnum:]_-]+\\'" name)))

(defun magent-acp--skill-command-entry (descriptor)
  "Return ACP available command entry for skill DESCRIPTOR, or nil."
  (let ((name (magent-skill-descriptor-name descriptor)))
    (if (magent-acp--skill-command-name-p name)
        `((name . ,(concat "$" name))
          (description . ,(magent-acp--metadata-string
                           (magent-skill-descriptor-description descriptor))))
      (magent-log "WARN skipped ACP skill command with invalid name: %S" name)
      nil)))

(defun magent-acp--available-commands (&optional runtime-session-or-scope)
  "Return ACP slash commands and skills for RUNTIME-SESSION-OR-SCOPE.
Instruction skills are projected as `$NAME' entries.  The ACP frontend adds
the leading slash, so agent-shell displays them as `/$NAME'."
  (let ((scope
         (if (magent-runtime-session-p runtime-session-or-scope)
             (magent-runtime-session-scope runtime-session-or-scope)
           runtime-session-or-scope)))
    (require 'magent-action-project)
    (magent-action-load-project-scope scope)
    (vconcat
     (append
      (mapcar #'magent-acp--command-entry (magent-action-list scope))
      (delq nil
            (mapcar
             #'magent-acp--skill-command-entry
             (magent-skills-list-descriptors scope 'instruction)))))))

(defun magent-acp--session-response (runtime-session)
  "Return common ACP session response for RUNTIME-SESSION."
  `((sessionId . ,(magent-runtime-session-id runtime-session))
    (modes . ,(magent-acp--modes runtime-session))
    (models . ,(magent-acp--models runtime-session))
    (configOptions . ,(magent-acp--config-options runtime-session))))

(defun magent-acp--session-capabilities ()
  "Return Magent's advertised ACP session capabilities."
  '((list . t)
    (load . t)
    (resume . t)
    (fork)
    (subagents)
    (title)))

(defun magent-acp--initialize-response ()
  "Return ACP initialize response.

Session capabilities are advertised in both supported spellings: the
schema-defined nested location inside `agentCapabilities', and a top-level
copy that older frontends such as agent-shell already read."
  (let ((session-capabilities (magent-acp--session-capabilities)))
    `((protocolVersion . ,magent-acp-protocol-version)
      (agentCapabilities . ((loadSession . t)
                            (promptCapabilities
                             . ((embeddedContext . t)
                                (image . t)
                                (audio . :false)))
                            (sessionCapabilities . ,session-capabilities)))
      (sessionCapabilities . ,session-capabilities)
      (modes . ,(magent-acp--modes))
      (models . ,(magent-acp--models))
      (authMethods . []))))

(defun magent-acp--alist-plist-get (value key)
  "Return KEY from VALUE supporting keyword and symbol alists."
  (or (map-elt value key)
      (and (keywordp key)
           (map-elt value (intern (substring (symbol-name key) 1))))
      (and (symbolp key)
           (map-elt value (intern (concat ":" (symbol-name key)))))))

(defun magent-acp--raw-input-key (key)
  "Return KEY as an ACP object key symbol."
  (cond
   ((keywordp key) (intern (substring (symbol-name key) 1)))
   ((symbolp key) key)
   ((stringp key) (intern key))
   (t (intern (format "%s" key)))))

(defun magent-acp--raw-input-value (value)
  "Return VALUE converted for an ACP `rawInput' object."
  (cond
   ((null value) :null)
   ((or (stringp value) (numberp value)
        (eq value t)
        (eq value :json-false)
        (eq value :null))
    value)
   ((symbolp value)
    (magent-json-safe-name value))
   ((magent-json--plist-p value)
    (magent-acp--raw-input-object value))
   ((magent-json--alist-p value)
    (magent-acp--raw-input-object value))
   ((hash-table-p value)
    (magent-acp--raw-input-object value))
   ((vectorp value)
    (vconcat (mapcar #'magent-acp--raw-input-value (append value nil))))
   ((consp value)
    (vconcat (mapcar #'magent-acp--raw-input-value value)))
   (t
    (format "%S" value))))

(defun magent-acp--raw-input-object (value)
  "Return VALUE as an agent-shell-compatible ACP `rawInput' object.

Magent stores tool arguments internally as keyword plists, while
agent-shell treats ACP `rawInput' as a JSON object represented by
an alist.  Normalize at the ACP boundary so agent-shell can read,
format, and transcript tool parameters without tripping over plist
keywords."
  (cond
   ((null value) [])
   ((and (vectorp value) (= (length value) 0)) [])
   ((magent-json--plist-p value)
    (let (out)
      (while value
        (let ((key (pop value))
              (val (pop value)))
          (when val
            (push (cons (magent-acp--raw-input-key key)
                        (magent-acp--raw-input-value val))
                  out))))
      (nreverse out)))
   ((magent-json--alist-p value)
    (delq nil
          (mapcar (lambda (entry)
                    (when (cdr entry)
                      (cons (magent-acp--raw-input-key (car entry))
                            (magent-acp--raw-input-value (cdr entry)))))
                  value)))
   ((hash-table-p value)
    (let (out)
      (maphash (lambda (key val)
                 (when val
                   (push (cons (magent-acp--raw-input-key key)
                               (magent-acp--raw-input-value val))
                         out)))
               value)
      (sort out (lambda (a b)
                  (string< (symbol-name (car a))
                           (symbol-name (car b)))))))
   (t
    `((value . ,(magent-acp--raw-input-value value))))))

(defun magent-acp--prompt-blocks (prompt)
  "Return PROMPT content blocks as a list."
  (cond
   ((vectorp prompt) (append prompt nil))
   ((listp prompt) prompt)
   ((stringp prompt) (list (magent-acp--content-block prompt)))
   (t nil)))

(defun magent-acp--resource-label (block type)
  "Return display label for ACP resource BLOCK of TYPE."
  (let ((resource (magent-acp--alist-plist-get block 'resource)))
    (or (magent-acp--alist-plist-get block 'uri)
        (magent-acp--alist-plist-get block 'name)
        (and resource
             (or (magent-acp--alist-plist-get resource 'uri)
                 (magent-acp--alist-plist-get resource 'name)))
        type)))

(defun magent-acp--normalize-resource-block (block type)
  "Return normalized ACP resource BLOCK of TYPE."
  (let* ((resource (magent-acp--alist-plist-get block 'resource))
         (uri (or (magent-acp--alist-plist-get block 'uri)
                  (and resource
                       (magent-acp--alist-plist-get resource 'uri))))
         (name (or (magent-acp--alist-plist-get block 'name)
                   (and resource
                        (magent-acp--alist-plist-get resource 'name))))
         (mime-type (or (magent-acp--alist-plist-get block 'mimeType)
                        (and resource
                             (magent-acp--alist-plist-get resource 'mimeType))))
         (text (or (magent-acp--alist-plist-get block 'text)
                   (and resource
                        (magent-acp--alist-plist-get resource 'text))))
         (blob (and resource
                    (magent-acp--alist-plist-get resource 'blob))))
    (when blob
      (error "Unsupported binary ACP resource: %s" (or uri name type)))
    (if (equal type "resource")
        `((type . "resource")
          (resource . ((uri . ,uri)
                       ,@(when name `((name . ,name)))
                       ,@(when mime-type `((mimeType . ,mime-type)))
                       ,@(when text `((text . ,text))))))
      `((type . "resource_link")
        (uri . ,uri)
        ,@(when name `((name . ,name)))
        ,@(when mime-type `((mimeType . ,mime-type)))
        ,@(when-let* ((size (magent-acp--alist-plist-get block 'size)))
            `((size . ,size)))))))

(defun magent-acp--normalized-image-block (block)
  "Return validated inline image BLOCK with decoded payload size checked.
The returned block keeps the base64 payload; `magent-acp--materialize-images'
later replaces it with a durable media reference."
  (let ((mime (magent-acp--alist-plist-get block 'mimeType))
        (data (magent-acp--alist-plist-get block 'data))
        (uri (magent-acp--alist-plist-get block 'uri)))
    ;; ACP also allows an image reference by URI.  Magent never fetches remote
    ;; resources for a prompt, so only inline payloads are accepted.
    (when (and (null data) (stringp uri))
      (error "Magent does not fetch image URIs; send inline image data"))
    (unless (magent-session-media-mime-supported-p mime)
      (error "Unsupported ACP inline image type: %s" mime))
    (unless (and (stringp data) (> (length data) 0))
      (error "ACP inline image is empty"))
    (let ((decoded (condition-case nil
                       (base64-decode-string data)
                     (error (error "Invalid ACP inline image data")))))
      (when (> (string-bytes decoded) magent-inline-image-max-bytes)
        (error "ACP inline image exceeds the %d MiB limit"
               (/ magent-inline-image-max-bytes 1024 1024)))
      (unless (eq (image-type-from-data decoded)
                  (magent-session-media--image-type mime))
        (error "ACP inline image data does not match %s" mime)))
    `((type . "image")
      (mimeType . ,mime)
      (data . ,data))))

(defun magent-acp--normalize-prompt-block (block)
  "Return normalized ACP prompt BLOCK."
  (let ((type (magent-acp--alist-plist-get block 'type)))
    (cond
     ((or (null type) (equal type "text"))
      (magent-acp--content-block
       (or (magent-acp--alist-plist-get block 'text) "")))
     ((equal type "image")
      (magent-acp--normalized-image-block block))
     ((member type '("resource" "resource_link" "file"))
      (magent-acp--normalize-resource-block
       block (if (equal type "resource") "resource" "resource_link")))
     (t
      (error "Unsupported ACP prompt content block: %s" type)))))

(defun magent-acp--resource-path (block)
  "Return local file path named by normalized resource BLOCK, or nil."
  (let* ((type (magent-acp--alist-plist-get block 'type))
         (resource (magent-acp--alist-plist-get block 'resource))
         (uri (if (equal type "resource")
                  (and resource
                       (magent-acp--alist-plist-get resource 'uri))
                (magent-acp--alist-plist-get block 'uri))))
    (when (and (stringp uri) (string-prefix-p "file://" uri))
      (url-unhex-string (substring uri 7)))))

(defun magent-acp--prompt-input (prompt)
  "Return normalized structured input parsed from ACP PROMPT."
  (let* ((blocks (mapcar #'magent-acp--normalize-prompt-block
                         (magent-acp--prompt-blocks prompt)))
         (text (string-trim
                (mapconcat
                 (lambda (block)
                   (if (equal (magent-acp--alist-plist-get block 'type) "text")
                       (or (magent-acp--alist-plist-get block 'text) "")
                     ""))
                 blocks "")))
         (image-blocks
          (cl-remove-if-not
           (lambda (block)
             (equal (magent-acp--alist-plist-get block 'type) "image"))
           blocks))
         (resource-blocks
          (cl-remove-if
           (lambda (block)
             (member (magent-acp--alist-plist-get block 'type)
                     '("text" "image")))
           blocks))
         (paths (delete-dups
                 (delq nil (mapcar #'magent-acp--resource-path
                                   resource-blocks))))
         (labels
          (mapcar (lambda (block)
                    (magent-acp--resource-label
                     block (magent-acp--alist-plist-get block 'type)))
                  resource-blocks))
         (image-labels
          (mapcar (lambda (block)
                    (or (magent-acp--alist-plist-get block 'mimeType)
                        "image"))
                  image-blocks))
         (display-text
          (string-trim
           (string-join
            (delq nil
                  (list (and (not (string-empty-p text)) text)
                        (and labels
                             (format "[Attached: %s]"
                                     (string-join labels ", ")))
                        (and image-labels
                             (format "[Attached image: %s]"
                                     (string-join image-labels ", ")))))
            "\n"))))
    (list :text text
          :display-text display-text
          :content-blocks (vconcat blocks)
          :resource-blocks resource-blocks
          :image-blocks image-blocks
          :context (list :file-path (car paths)
                         :resource-paths paths))))

(defun magent-acp--prompt-input-with-text (input text &optional resources-before)
  "Return INPUT with text replaced by TEXT and RESOURCES-BEFORE prepended.
RESOURCES-BEFORE appear before the frontend resources already stored in INPUT."
  (let* ((resources (append resources-before
                            (plist-get input :resource-blocks)))
         (images (plist-get input :image-blocks))
         (blocks (vconcat (cons (magent-acp--content-block text) resources)
                          images))
         (labels
          (mapcar (lambda (block)
                    (magent-acp--resource-label
                     block (magent-acp--alist-plist-get block 'type)))
                  resources))
         (image-labels
          (mapcar (lambda (block)
                    (or (magent-acp--alist-plist-get block 'mimeType)
                        "image"))
                  images))
         (display-text
          (string-trim
           (string-join
            (delq nil
                  (list text
                        (and labels
                             (format "[Attached: %s]"
                                     (string-join labels ", ")))
                        (and image-labels
                             (format "[Attached image: %s]"
                                     (string-join image-labels ", ")))))
            "\n")))
         (result (copy-sequence input)))
    (setq result (plist-put result :text text)
          result (plist-put result :display-text display-text)
          result (plist-put result :content-blocks blocks))
    result))

(defun magent-acp--materialize-images (input runtime-session)
  "Replace inline image payloads in INPUT with durable media references.
The returned INPUT is JSON-safe and small enough to append to the session log;
the bytes live in the session-private media directory."
  (let ((images (plist-get input :image-blocks)))
    (if (null images)
        input
      (let* ((scope (magent-runtime-session-scope runtime-session))
             (session-id (magent-runtime-session-id runtime-session))
             (stored
              (mapcar (lambda (block)
                        (let ((mime (magent-acp--alist-plist-get block 'mimeType))
                              (data (magent-acp--alist-plist-get block 'data)))
                          (magent-session-media-store
                           scope session-id mime
                           (base64-decode-string data))))
                      images))
             (pending (copy-sequence stored))
             (blocks
              (vconcat
               (mapcar (lambda (block)
                         (if (equal (magent-acp--alist-plist-get block 'type)
                                    "image")
                             (pop pending)
                           block))
                       (append (plist-get input :content-blocks) nil))))
             (result (copy-sequence input)))
        (setq result (plist-put result :content-blocks blocks))
        (setq result (plist-put result :image-blocks (vconcat stored)))
        result))))

(defun magent-acp--slash-command (prompt &optional runtime-session-or-scope)
  "Return slash command parsed from PROMPT for RUNTIME-SESSION-OR-SCOPE."
  (let ((scope
         (if (magent-runtime-session-p runtime-session-or-scope)
             (magent-runtime-session-scope runtime-session-or-scope)
           runtime-session-or-scope)))
    (require 'magent-action-project)
    (magent-action-load-project-scope scope)
    (when-let* ((parsed (magent-action-parse prompt scope)))
      (list :kind 'command
            :spec (car parsed)
            :name (magent-action-spec-name (car parsed))
            :argument (cdr parsed)))))

(defun magent-acp--skill-command (prompt &optional runtime-session-or-scope)
  "Return explicit skill invocation parsed from PROMPT for session scope.
The accepted wire form is `/$NAME' followed by an optional instruction.
Unknown or unavailable instruction skills fail here instead of reaching the
model as ambiguous prompt text."
  (let* ((scope
          (if (magent-runtime-session-p runtime-session-or-scope)
              (magent-runtime-session-scope runtime-session-or-scope)
            runtime-session-or-scope))
         (trimmed (string-trim (or prompt ""))))
    (when (string-match
           "\\`/\\$\\([[:alnum:]_-]+\\)\\(?:[[:space:]]+\\(.*\\)\\)?\\'"
           trimmed)
      (let* ((name (match-string 1 trimmed))
             (descriptor (magent-skills-resolve-descriptor name scope)))
        (unless (and descriptor
                     (eq (magent-skill-descriptor-type descriptor)
                         'instruction))
          (user-error
           "Magent: unknown or unavailable instruction skill '$%s' in this session"
           name))
        (list :kind 'skill
              :name name
              :argument (string-trim (or (match-string 2 trimmed) ""))
              :descriptor descriptor)))))

(defun magent-acp--skill-selection (runtime-session skill-name)
  "Return pending skills plus explicit SKILL-NAME for RUNTIME-SESSION."
  (magent-skills-dedupe-names
   (append (magent-runtime-session-pending-skills runtime-session)
           (list skill-name))))

(defun magent-acp--command-submission-adapter (input)
  "Return a command submission adapter preserving structured ACP INPUT."
  (lambda (prompt resource-blocks)
    (let ((adapted
           (magent-acp--prompt-input-with-text
            input prompt resource-blocks)))
      (list :prompt (plist-get adapted :display-text)
            :content-blocks (plist-get adapted :content-blocks)))))

(defun magent-acp--notify-agent-message (client session-id text)
  "Send one agent message TEXT through CLIENT for SESSION-ID."
  (magent-acp--session-update
   client session-id
   `((sessionUpdate . "agent_message_chunk")
     (content . ,(magent-acp--content-block text)))))

(defun magent-acp--complete-prompt-request
    (on-success on-failure status result)
  "Complete an ACP prompt from runtime STATUS and RESULT.
Return protocol-defined terminal conditions through ON-SUCCESS.  Report other
runtime failures through ON-FAILURE instead of inventing a non-standard ACP
stop reason."
  (if-let* ((stop-reason (magent-acp--stop-reason status result)))
      (funcall on-success `((stopReason . ,stop-reason)))
    (magent-acp--call-failure
     on-failure
     (acp-make-error
      :code -32603
      :message (magent-execution-result-content-string result)
      :data (and (magent-execution-result-p result)
                 (magent-json-safe-value
                  (magent-execution-result-metadata result)))))))

(defun magent-acp--notify (client method params)
  "Deliver incoming ACP notification METHOD PARAMS to CLIENT subscribers.

Each handler runs inside the CLIENT's context buffer (via
`magent-acp--callback-buffer'), so that async callbacks from
process sentinels or timers don't strand the handler in a wrong
buffer where agent-shell's buffer-local state is inaccessible."
  (let ((notification `((method . ,method)
                        (params . ,params)))
        (buffer (magent-acp--callback-buffer client nil)))
    (dolist (handler (map-elt client :notification-handlers))
      (if buffer
          (with-current-buffer buffer
            (funcall handler notification))
        (funcall handler notification)))))

(defun magent-acp--request (client id method params)
  "Deliver incoming ACP request METHOD PARAMS with ID to CLIENT subscribers.

Each handler runs inside the CLIENT's context buffer (via
`magent-acp--callback-buffer')."
  (let ((request `((id . ,id)
                   (method . ,method)
                   (params . ,params)))
        (buffer (magent-acp--callback-buffer client nil)))
    (dolist (handler (map-elt client :request-handlers))
      (if buffer
          (with-current-buffer buffer
            (funcall handler request))
        (funcall handler request)))))

(defun magent-acp--session-update (client session-id update)
  "Send ACP session/update UPDATE for SESSION-ID through CLIENT."
  (magent-acp--notify
   client "session/update"
   `((sessionId . ,session-id)
     (update . ,update))))

(defun magent-acp--notify-available-commands (client runtime-session)
  "Notify CLIENT of available slash commands for RUNTIME-SESSION."
  (magent-acp--session-update
   client
   (magent-runtime-session-id runtime-session)
   `((sessionUpdate . "available_commands_update")
     (availableCommands
      . ,(magent-acp--available-commands runtime-session)))))

(defun magent-acp--notify-session-info (client runtime-session)
  "Notify CLIENT of RUNTIME-SESSION's current display information."
  (when-let* ((title (magent-runtime-session-title runtime-session)))
    (magent-acp--session-update
     client
     (magent-runtime-session-id runtime-session)
     `((sessionUpdate . "session_info_update")
       (title . ,title)))))

(defun magent-acp--refresh-available-commands ()
  "Publish the current command registry to every bound live ACP session."
  (when (boundp 'magent-acp--client-session-scopes)
    (maphash
     (lambda (client bindings)
       (maphash
        (lambda (session-id _binding)
          (when-let* ((scope (magent-acp--client-session-scope client session-id))
                      (runtime-session
                       (magent-runtime-session-from-id session-id scope)))
            (condition-case err
                (magent-acp--notify-available-commands client runtime-session)
              (error
               (magent-log "WARN failed to refresh ACP commands: %s"
                           (error-message-string err))))))
        bindings))
     magent-acp--client-session-scopes)))

(defvar magent-acp--child-clients (make-hash-table :test #'eq :weakness 'key)
  "Negotiated clients and the child turns announced on each connection.")

(defun magent-acp--child-summary (job)
  "Return the job ID and a bounded outcome for JOB, without its transcript."
  (let ((outcome (or (magent-agent-job-error job) (magent-agent-job-result job))))
    (concat "Job " (magent-agent-job-id job)
            (when (and (stringp outcome) (not (string-blank-p outcome)))
              (concat "\n" (truncate-string-to-width outcome 512 nil nil "…"))))))

(defun magent-acp--publish-child (client job &optional replay)
  "Publish JOB to an opted-in CLIENT as a summary-only ACP subagent.
Keep cancellation authority local to the exact announced turn."
  (when-let* ((children (gethash client magent-acp--child-clients)))
    (let* ((parent (magent-agent-job-parent-session-id job))
           (id (concat "magent-child/" parent "/" (magent-agent-job-id job)))
           (status (magent-agent-job-status job))
           (active (memq status '(running queued waiting)))
           (token (magent-tools-agent-job-cancel-token job))
           (previous (gethash id children))
           (title (string-join
                   (delq nil (list (magent-agent-job-agent-name job)
                                   (or (magent-agent-job-task-name job)
                                       (magent-agent-job-id job)))) " / ")))
      ;; Deferred start and wait notifications can follow a terminal event.
      (unless (and (not replay) (eq job (car previous)) (eq status (nth 1 previous))
                   (eq token (nth 2 previous)))
        (puthash id (list job status token) children)
        (magent-acp--session-update
         client parent
         `((sessionUpdate . "subagent_update") (sessionId . ,id)
           (title . ,title)
           (state . ((state . ,(if active "running" "idle"))
                     ,@(when (eq status 'cancelled) '((stopReason . "cancelled")))))
           (capabilities . ,(if token '((cancel)) (make-hash-table :test #'equal)))
           (_meta . ((jobStatus . ,(symbol-name status))
                     (jobSummary . ,(magent-acp--child-summary job))))))))))

(defun magent-acp--child-event (event)
  "Send a child EVENT only to clients bound to its exact live parent."
  (when (eq (plist-get event :type) 'agent-job-event)
    (when-let* ((job (plist-get event :job))
                (parent (magent-agent-job-parent-session-id job))
                (scope (plist-get event :scope))
                (runtime (magent-runtime-session-from-id parent scope))
                (session (magent-runtime-session-magent-session runtime))
                ((eq job (magent-session-agent-job session (magent-agent-job-id job)))))
      (maphash
       (lambda (client _children)
         (when (equal scope (magent-acp--client-session-scope client parent))
           (magent-acp--publish-child client job)))
       magent-acp--child-clients))))

(defun magent-acp--cancel-child (client id)
  "Cancel ID only while CLIENT still owns this exact child and turn."
  (when-let* ((children (gethash client magent-acp--child-clients))
              (entry (gethash id children))
              (job (car entry))
              (token (nth 2 entry))
              (parent (magent-agent-job-parent-session-id job))
              (scope (magent-acp--client-session-scope client parent))
              (runtime (magent-runtime-session-from-id parent scope))
              (session (magent-runtime-session-magent-session runtime))
              ((eq job (magent-session-agent-job session (magent-agent-job-id job)))))
    (magent-tools-cancel-agent-job job token)))

(defun magent-acp--negotiate-children (client params)
  "Enable child updates only when CLIENT advertises subagent support."
  ;; Empty ACP objects can be decoded as nil, distinct from an absent key.
  (let ((support (map-elt (map-elt params 'clientCapabilities) 'subagents :absent)))
    (if (or (eq support t) (listp support) (hash-table-p support))
        (progn
          (puthash client (make-hash-table :test #'equal) magent-acp--child-clients)
          (magent-lifecycle-events-add-sink #'magent-acp--child-event))
      (remhash client magent-acp--child-clients))))

(defun magent-acp--session-success (client runtime-session on-success cwd &optional replay)
  "Bind RUNTIME-SESSION to CWD before notifying CLIENT via ON-SUCCESS."
  (magent-acp--bind-client-session client runtime-session cwd)
  (when (gethash client magent-acp--child-clients)
    (dolist (job (reverse (magent-session-agent-jobs
                           (magent-runtime-session-magent-session runtime-session))))
      (when (and (equal (magent-agent-job-parent-session-id job)
                        (magent-runtime-session-id runtime-session))
                 (or replay (memq (magent-agent-job-status job) '(running queued waiting))))
        (magent-acp--publish-child client job t))))
  (funcall on-success (magent-acp--session-response runtime-session))
  (magent-acp--notify-available-commands client runtime-session)
  (magent-acp--notify-session-info client runtime-session))

(defun magent-acp--tool-kind (kind)
  "Return ACP tool kind string for Magent KIND."
  (pcase kind
    ((or 'read 'grep 'glob) "read")
    ((or 'write 'edit) "edit")
    ((or 'bash 'emacs_eval) "execute")
    (_ "other")))

(defun magent-acp--tool-display-title (event)
  "Return a factual ACP title for tool-call EVENT.

Magent's internal summary may prefix the tool's actual arguments with a
model-authored `reason'.  Keep that richer summary for approvals and audit,
but omit the reason prefix from the ordinary tool-call UI."
  (let* ((summary (plist-get event :summary))
         (raw-input (plist-get event :raw-input))
         (reason (magent-acp--alist-plist-get raw-input 'reason))
         (reason-prefix (and (stringp reason)
                             (not (string-empty-p reason))
                             (format "[%s] " reason))))
    (cond
     ((and (stringp summary)
           reason-prefix
           (string-prefix-p reason-prefix summary))
      (substring summary (length reason-prefix)))
     ((and (stringp summary) (not (string-empty-p summary)))
      summary)
     ((plist-get event :name))
     (t "tool"))))

(defun magent-acp--observer (client session-id)
  "Return runtime observer that converts Magent events to ACP updates."
  (let ((stream-kind nil)
        (stream-start-p t))
    (cl-labels
        ((reset-stream ()
           (setq stream-kind nil
                 stream-start-p t))
         (stream-text (kind text)
           (unless (eq stream-kind kind)
             (setq stream-kind kind
                   stream-start-p t))
           (let ((text (if (stringp text) text (format "%s" (or text "")))))
             (if stream-start-p
                 (let ((trimmed (string-trim-left text)))
                   (unless (string-empty-p trimmed)
                     (setq stream-start-p nil)
                     trimmed))
               text))))
      (lambda (event)
        (pcase (plist-get event :type)
          ('user-message (reset-stream))
          ('assistant-message-start
           (when (and (eq stream-kind 'assistant) (not stream-start-p))
             (magent-acp--session-update
              client session-id
              `((sessionUpdate . "agent_message_chunk")
                (content . ,(magent-acp--content-block "\n\n")))))
           (reset-stream))
          ('assistant-delta
           (when-let* ((text (stream-text 'assistant (plist-get event :text))))
             (magent-acp--session-update
              client session-id
              `((sessionUpdate . "agent_message_chunk")
                (content . ,(magent-acp--content-block text))))))
          ('reasoning-delta
           (when (eq magent-include-reasoning t)
             (when-let* ((text (stream-text 'reasoning
                                           (plist-get event :text))))
               (magent-acp--session-update
                client session-id
                `((sessionUpdate . "agent_thought_chunk")
                  (content . ,(magent-acp--content-block text)))))))
          ('sampling-retry
           (reset-stream)
           (magent-acp--notify-agent-message
            client session-id (format "\n\n[Magent: %s]\n\n" (plist-get event :text))))
          ('action-progress
           (reset-stream)
           (magent-acp--notify-agent-message
            client session-id (or (plist-get event :text) "")))
          ('plan-update
           (reset-stream)
           (magent-acp--session-update
            client session-id
            `((sessionUpdate . "plan")
              (entries . ,(plist-get event :entries)))))
          ('tool-call-start
           (reset-stream)
           (magent-acp--session-update
            client session-id
            `((sessionUpdate . "tool_call")
              (toolCallId . ,(plist-get event :tool-id))
              (title . ,(magent-acp--tool-display-title event))
              (kind . ,(magent-acp--tool-kind (plist-get event :kind)))
              (status . "in_progress")
              (rawInput . ,(magent-acp--raw-input-object
                             (plist-get event :raw-input))))))
          ('tool-call-complete
           (reset-stream)
           (let ((status (if (eq (plist-get event :status) 'failed)
                             "failed"
                           "completed")))
             (condition-case err
                 (magent-acp--session-update
                  client session-id
                  `((sessionUpdate . "tool_call_update")
                    (toolCallId . ,(or (plist-get event :tool-id) "unknown"))
                    (status . ,status)
                    (content . ,(vector
                                 (magent-acp--tool-content
                                  (or (plist-get event :output-preview) ""))))))
               (error
                ;; If the full notification path crashes (e.g. due to
                ;; agent-shell's alist merge tripping over plist data
                ;; stored from the prior tool_call), send a minimal
                ;; fallback so the tool-call status always transitions
                ;; from in_progress/… to a terminal icon (✓/✗).
                (magent-log "ERROR acp tool-call-complete failed, sending fallback: %s"
                            (error-message-string err))
                (condition-case nil
                    (magent-acp--session-update
                     client session-id
                     `((sessionUpdate . "tool_call_update")
                       (toolCallId . ,(or (plist-get event :tool-id) "unknown"))
                       (title . "tool")
                       (status . ,status)
                       (content . [])))
                  (error nil))))))
          ('turn-error
           ;; The pending session/prompt request reports this through its
           ;; JSON-RPC error response.  Do not misrepresent transport/runtime
           ;; failures as assistant-authored message content.
           (reset-stream))
          ('turn-complete
           (reset-stream)
           (when-let* ((scope (magent-acp--client-session-scope
                               client session-id))
                       (runtime-session
                        (magent-runtime-session-from-id session-id scope)))
             (magent-acp--notify-session-info client runtime-session))))))))

(defun magent-acp--permission-options (&optional approval-policy)
  "Return ACP permission options for APPROVAL-POLICY."
  (vconcat
   (append
    '(((optionId . "allow_once")
       (kind . "allow_once")
       (name . "Allow")))
    (unless (eq approval-policy 'once-only)
      '(((optionId . "allow_always")
         (kind . "allow_always")
         (name . "Always allow"))))
    '(((optionId . "reject_once")
       (kind . "reject_once")
       (name . "Reject"))))))

(defun magent-acp--approval-provider (client session-id)
  "Return Magent approval provider backed by ACP CLIENT."
  (lambda (request)
    (let* ((request-id (plist-get request :request-id))
           (tool-name (or (plist-get request :tool-name) "tool"))
           (summary (or (plist-get request :summary) tool-name))
           (args (or (plist-get request :args) []))
           (forwarded (plist-get request :acp-tool-call)))
      (magent-acp--request
       client request-id "session/request_permission"
       `((sessionId . ,session-id)
         (toolCall . ,(if forwarded
                          (cons (cons 'toolCallId request-id)
                                (assq-delete-all 'toolCallId
                                                 (copy-sequence forwarded)))
                        `((toolCallId . ,request-id)
                          (title . ,summary)
                          (kind . ,(magent-acp--tool-kind
                                    (plist-get request :perm-key)))
                          (status . "pending")
                          (rawInput . ,(magent-acp--raw-input-object args)))))
         (options . ,(or (plist-get request :acp-permission-options)
                         (magent-acp--permission-options
                          (plist-get request :approval-policy)))))))))

(defun magent-acp--permission-decision (response)
  "Return Magent approval decision from ACP permission RESPONSE."
  (let ((outcome (map-nested-elt response '(:result outcome outcome)))
        (option-id (map-nested-elt response '(:result outcome optionId))))
    (cond
     ((equal outcome "cancelled") 'deny-once)
     ((equal option-id "allow_once") 'allow-once)
     ((equal option-id "allow_always") 'allow-session)
     ((equal option-id "reject_once") 'deny-once)
     (t 'deny-once))))

(cl-defun magent-acp--response-sender (&key client response)
  "Handle ACP RESPONSE sent by the client to Magent."
  (ignore client)
  (let ((request-id (map-elt response :request-id)))
    (when request-id
      (magent-approval-resolve-request
       request-id
       (if-let* ((request (magent-approval-pending-request request-id))
                 (options (plist-get request :acp-permission-options)))
           (let ((outcome (map-nested-elt response '(:result outcome outcome)))
                 (choice (map-nested-elt response '(:result outcome optionId))))
             (if (and (equal outcome "selected") (stringp choice)
                      (seq-some (lambda (option)
                                  (equal choice (map-elt option 'optionId)))
                                options))
                 choice
               'deny-once))
         (magent-acp--permission-decision response))))))

(defun magent-acp--callback-buffer (client buffer)
  "Return callback buffer for CLIENT, preferring explicit BUFFER."
  (or (and (buffer-live-p buffer) buffer)
      (let ((context-buffer (map-elt client :context-buffer)))
        (and (buffer-live-p context-buffer) context-buffer))))

(cl-defstruct magent-acp--binding scope cwd submission-id)

(defvar magent-acp--client-session-scopes
  (make-hash-table :test #'eq :weakness 'key)
  "Frozen session bindings per client, keyed by session id.")

(defun magent-acp--bind-client-session (client runtime-session &optional cwd)
  "Bind CLIENT's RUNTIME-SESSION id to its storage scope and tool CWD."
  (let* ((session-id (magent-runtime-session-id runtime-session))
         (scope (magent-runtime-session-scope runtime-session)))
    (unless scope
      (error "Cannot bind ACP session %s without an explicit scope" session-id))
    (let ((bindings
           (or (gethash client magent-acp--client-session-scopes)
               (let ((table (make-hash-table :test #'equal)))
                 (puthash client table magent-acp--client-session-scopes)
                 table))))
      (puthash session-id
               (make-magent-acp--binding
                :scope scope :cwd (and cwd (file-name-as-directory (expand-file-name cwd))))
               bindings))
    scope))

(defun magent-acp--client-binding (client session-id)
  "Return CLIENT's binding for SESSION-ID, including pre-reload scopes."
  (when-let* ((bindings (gethash client magent-acp--client-session-scopes))
              (binding (gethash session-id bindings)))
    (if (magent-acp--binding-p binding) binding
      (make-magent-acp--binding :scope binding))))

(defun magent-acp--client-session-scope (client session-id)
  "Return CLIENT's frozen scope for SESSION-ID, or nil when unbound."
  (when-let* ((binding (magent-acp--client-binding client session-id)))
    (magent-acp--binding-scope binding)))

(defun magent-acp--request-session-scope (client session-id)
  "Return CLIENT's bound scope for SESSION-ID."
  (or (magent-acp--client-session-scope client session-id)
      (error "ACP session %s is not bound to this client" session-id)))

(defun magent-acp--wrap-callback (client buffer callback)
  "Return CALLBACK wrapped to run in CLIENT/BUFFER context."
  (when callback
    (let ((maximum-arity (cdr (func-arity callback))))
      (lambda (&rest args)
        (with-temp-buffer
          (with-current-buffer
              (or (magent-acp--callback-buffer client buffer)
                  (current-buffer))
            ;; acp.el currently supplies a two-argument failure callback,
            ;; while older callers use the documented one-argument shape.
            ;; Keep the transport wrapper compatible with both contracts.
            (apply callback
                   (if (and (numberp maximum-arity)
                            (> (length args) maximum-arity))
                       (cl-subseq args 0 maximum-arity)
                     args))))))))

(defun magent-acp--call-failure (on-failure error)
  "Call ON-FAILURE with ERROR."
  (when on-failure
    (let ((raw-message `((jsonrpc . "2.0") (error . ,error)))
          (arity (func-arity on-failure)))
      (if (or (eq (cdr arity) 'many)
              (and (numberp (cdr arity))
                   (>= (cdr arity) 2)))
          (funcall on-failure error raw-message)
        (funcall on-failure error)))))

(defun magent-acp--scope-equal-p (left right)
  "Return non-nil when session scopes LEFT and RIGHT are equal."
  (cond
   ((and (eq left 'global) (eq right 'global)) t)
   ((and (stringp left) (stringp right))
    (equal (magent-session-canonical-scope left)
           (magent-session-canonical-scope right)))
   (t nil)))

(defun magent-acp--scope-for-cwd (cwd)
  "Return the Magent session scope for ACP CWD."
  (unless (and (stringp cwd) (not (string-empty-p cwd)))
    (error "ACP session cwd is required"))
  (magent-session-scope-from-directory cwd))

(defun magent-acp--file-scope (file)
  "Return saved session scope represented by FILE metadata."
  (let ((metadata (magent-session--read-file-metadata-cached file)))
    (if (eq (plist-get metadata :scope) 'global)
        'global
      (plist-get metadata :project-root))))

(defun magent-acp--session-file-by-id (session-id &optional expected-scope)
  "Return saved session file for SESSION-ID in EXPECTED-SCOPE, or nil."
  (magent-session-validate-id session-id)
  (let ((matches
         (cl-remove-if-not
          (lambda (file)
            (and (equal (file-name-sans-extension
                         (file-name-nondirectory file))
                        session-id)
                 (or (null expected-scope)
                     (magent-acp--scope-equal-p
                      (magent-acp--file-scope file) expected-scope))))
          (magent-session-list-files))))
    ;; Without an exact scope, ambiguity is safer than silently loading another
    ;; project's conversation.  Duplicate files within one scope are likewise
    ;; treated as corrupt/ambiguous state.
    (and (= (length matches) 1) (car matches))))

(defun magent-acp--runtime-session-by-id (session-id expected-scope)
  "Return runtime SESSION-ID in EXPECTED-SCOPE, loading it if needed."
  (magent-session-validate-id session-id)
  (unless expected-scope
    (error "An explicit ACP session scope is required"))
  (or (when-let* ((runtime-session
                   (magent-runtime-session-from-id
                    session-id expected-scope)))
        runtime-session)
      (when-let* ((file (magent-acp--session-file-by-id
                         session-id expected-scope)))
        (magent-runtime-load-session-file file))))

(defun magent-acp--load-candidate (session-id scope)
  "Return a read-only load candidate for SESSION-ID in exact SCOPE.
The result contains either `:runtime-session' or `:session'.  Validating it
does not prepare definitions or install a session into the runtime registry."
  (magent-session-validate-id session-id)
  (if-let* ((runtime-session
             (magent-runtime-session-from-id session-id scope)))
      (list :runtime-session runtime-session)
    (when-let* ((file (magent-acp--session-file-by-id session-id scope))
                (loaded (magent-session-read-file file))
                (loaded-scope (plist-get loaded :scope))
                ((magent-acp--scope-equal-p loaded-scope scope))
                (session (plist-get loaded :session)))
      (list :session session))))

(defun magent-acp--session-list-response (cwd)
  "Return ACP session/list response filtered to CWD's exact scope."
  (let ((scope (magent-acp--scope-for-cwd cwd)))
    `((sessions . ,(vconcat
                    (mapcar
                     (lambda (entry)
                       (let ((updated-at (seconds-to-time
                                          (plist-get entry :updated-at))))
                         `((sessionId . ,(plist-get entry :id))
                           (cwd . ,(or (plist-get entry :project-root) cwd))
                           (title . ,(or (plist-get entry :title)
                                         (plist-get entry :id)))
                           (createdAt . ,(magent-acp--iso-time updated-at))
                           (updatedAt . ,(magent-acp--iso-time updated-at)))))
                     (cl-remove-if-not
                      (lambda (entry)
                        (magent-acp--scope-equal-p
                         (plist-get entry :scope) scope))
                      (magent-runtime-list-sessions-for-scope scope))))))))

(defun magent-acp--replay-item-images (client session-id item)
  "Replay ITEM's stored inline images for SESSION-ID.
Each image becomes its own `user_message_chunk' so a frontend can rebuild the
attachment it originally sent.  Images whose stored file is gone are skipped:
the accompanying text already records that an attachment existed."
  (let ((scope (magent-acp--client-session-scope client session-id))
        (blocks (magent-session--metadata-value
                 (magent-thread-item-metadata item) :content-blocks)))
    (when (and scope blocks)
      (dolist (block (append blocks nil))
        (when (magent-session--content-block-image-p block)
          (when-let* ((file (magent-session-media-file
                             scope session-id block)))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file)
              (magent-acp--session-update
               client session-id
               `((sessionUpdate . "user_message_chunk")
                 (content . ((type . "image")
                             (mimeType
                              . ,(magent-session--content-block-image-mime
                                  block))
                             (data . ,(base64-encode-string
                                       (buffer-string) t)))))))))))))

(defun magent-acp--emit-item-replay (client session-id item)
  "Replay ledger ITEM to CLIENT for SESSION-ID."
  (pcase (magent-thread-item-type item)
    ('notice
     (magent-acp--notify-agent-message
      client session-id (format "\n\n[Magent: %s]\n\n" (magent-thread-item-content item))))
    ('plan
     (magent-acp--session-update
      client session-id
      `((sessionUpdate . "plan")
        (entries . ,(magent-thread-item-output item)))))
    ('message
     (pcase (magent-thread-item-role item)
       ('user
        (magent-acp--session-update
         client session-id
         `((sessionUpdate . "user_message_chunk")
           (content . ,(magent-acp--content-block
                        (magent-thread-item-content item)))))
        (magent-acp--replay-item-images client session-id item))
       ('assistant
        (magent-acp--session-update
         client session-id
         `((sessionUpdate . "agent_message_chunk")
           (content . ,(magent-acp--content-block
                        (magent-thread-item-content item))))))))
    ('reasoning
     (when (eq magent-include-reasoning t)
       (magent-acp--session-update
        client session-id
        `((sessionUpdate . "agent_thought_chunk")
          (content . ,(magent-acp--content-block
                       (magent-thread-item-content item)))))))
    ('tool
     (let ((tool-id (or (magent-thread-item-call-id item)
                        (magent-thread-item-id item))))
       (magent-acp--session-update
        client session-id
        `((sessionUpdate . "tool_call")
          (toolCallId . ,tool-id)
          (title . ,(or (magent-thread-item-name item) "tool"))
          (kind . "other")
          (status . ,(if (eq (magent-thread-item-status item) 'completed)
                         "completed" "failed"))
          (rawInput . ,(magent-acp--raw-input-object
                         (magent-thread-item-input item)))))
       (magent-acp--session-update
        client session-id
        `((sessionUpdate . "tool_call_update")
          (toolCallId . ,tool-id)
          (title . ,(or (magent-thread-item-name item) "tool"))
          (status . ,(if (eq (magent-thread-item-status item) 'completed)
                         "completed" "failed"))
          (content . ,(vector
                       (magent-acp--tool-content
                        (format "%s" (or (magent-thread-item-output item)
                                         (magent-thread-item-error item)
                                         "")))))))))))

(defun magent-acp--replay-session (client runtime-session)
  "Replay RUNTIME-SESSION ledger to CLIENT."
  (let* ((session-id (magent-runtime-session-id runtime-session))
         (thread (magent-session-thread-ledger
                  (magent-runtime-session-magent-session runtime-session)))
         previous-assistant)
    (dolist (turn (magent-thread-turns thread))
      (dolist (item (magent-thread-turn-items turn))
        (let ((assistant (and (eq (magent-thread-item-type item) 'message)
                              (eq (magent-thread-item-role item) 'assistant))))
          (when (and assistant previous-assistant)
            (magent-acp--notify-agent-message client session-id "\n\n"))
          (unless (eq (magent-thread-item-type item) 'provider)
            (setq previous-assistant assistant)))
        (magent-acp--emit-item-replay client session-id item)))))

(defun magent-acp--handle-set-mode (params &optional expected-scope)
  "Handle ACP session/set_mode PARAMS."
  (let* ((session-id (map-elt params 'sessionId))
         (mode-id (map-elt params 'modeId))
         (runtime-session
          (magent-acp--runtime-session-by-id session-id expected-scope)))
    (unless runtime-session
      (error "Unknown session: %s" session-id))
    (magent-runtime-session-set-agent runtime-session mode-id)
    (magent-acp--session-response runtime-session)))

(defun magent-acp--handle-set-model (params &optional expected-scope)
  "Handle ACP session/set_model PARAMS."
  (let* ((session-id (map-elt params 'sessionId))
         (model-id (map-elt params 'modelId))
         (runtime-session
          (magent-acp--runtime-session-by-id session-id expected-scope)))
    (unless runtime-session
      (error "Unknown session: %s" session-id))
    (if (equal model-id magent-sampling-gptel-auto-model-id)
        (magent-runtime-session-clear-model-route runtime-session)
      (let ((descriptor (magent-sampling-gptel-model-descriptor model-id)))
        (unless descriptor
          (error "Unknown Magent model: %s" model-id))
        (magent-runtime-session-set-model-route
         runtime-session
         (magent-sampling-gptel-descriptor-route descriptor 'session))))
    (magent-acp--session-response runtime-session)))

(defun magent-acp--handle-set-config-option (params &optional expected-scope)
  "Handle ACP session/set_config_option PARAMS."
  (let* ((session-id (map-elt params 'sessionId))
         (config-id (map-elt params 'configId))
         (value (map-elt params 'value))
         (runtime-session
          (magent-acp--runtime-session-by-id session-id expected-scope)))
    (unless runtime-session
      (error "Unknown session: %s" session-id))
    (pcase config-id
      ("effort"
       (magent-runtime-session-set-effort runtime-session value))
      ("thinking"
       (magent-runtime-session-set-thinking runtime-session value))
      ("capabilities"
       (unless (member value '("enabled" "disabled"))
         (error "Invalid capabilities option: %s" value))
       (magent-runtime-session-set-capabilities-enabled
        runtime-session (equal value "enabled")))
      ("model"
       (if (equal value magent-sampling-gptel-auto-model-id)
           (magent-runtime-session-clear-model-route runtime-session)
         (let ((descriptor (magent-sampling-gptel-model-descriptor value)))
           (unless descriptor
             (error "Unknown Magent model: %s" value))
           (magent-runtime-session-set-model-route
            runtime-session
            (magent-sampling-gptel-descriptor-route descriptor 'session)))))
      (_
       (error "Unknown Magent config option: %s" config-id)))
    (magent-acp--session-response runtime-session)))

(defun magent-acp--loads-beside-busy-peer-p (scope candidate session-id)
  "Return non-nil when CANDIDATE must load beside a busy same-scope peer.
CANDIDATE must already be registered, must not be the session installed at
SCOPE, and that installed session must still own active or queued work.  This
is the fork-then-load sequence used by frontends that branch a conversation
without disturbing the source."
  (let ((runtime-session (plist-get candidate :runtime-session))
        (installed (magent-session-get-if-present scope)))
    (and runtime-session
         (equal session-id (magent-runtime-session-id runtime-session))
         installed
         (not (eq installed
                  (magent-runtime-session-magent-session runtime-session)))
         (magent-runtime-queue-session-busy-p installed))))

(defconst magent-acp-session-title-max-length 200
  "Maximum accepted length of an explicit ACP session title.")

(defun magent-acp--normalized-session-title (value)
  "Return VALUE as a persisted single-line session title.
Reject non-strings, control characters, blank text, and oversized titles so a
frontend cannot store a title that its own picker cannot display."
  (unless (stringp value)
    (error "A session title must be a string"))
  (when (string-match-p "[[:cntrl:]]" value)
    (error "A session title must be a single line without control characters"))
  (let ((title (string-trim value)))
    (cond
     ((string-empty-p title)
      (error "A session title must not be blank"))
     ((> (length title) magent-acp-session-title-max-length)
      (error "A session title must be at most %d characters"
             magent-acp-session-title-max-length))
     (t title))))

(defun magent-acp--handle-set-title (runtime-session value)
  "Persist VALUE as RUNTIME-SESSION's explicit title and return the stored text.
The title lives in the Magent session metadata so every later load, list, and
projection agrees."
  (unless (magent-runtime-session-p runtime-session)
    (error "Expected a Magent runtime session, got: %S" runtime-session))
  (let ((session (magent-runtime-session-magent-session runtime-session))
        (title (magent-acp--normalized-session-title value)))
    (magent-session-set-metadata-value session 'title title)
    (magent-session-save-for-session
     session (magent-runtime-session-scope runtime-session) t)
    title))

(defun magent-acp--stop-reason (status result)
  "Return ACP stopReason for Magent STATUS and RESULT."
  (pcase status
    ('completed "end_turn")
    ('cancelled "cancelled")
    (_
     (let ((failure-kind
            (and (magent-execution-result-p result)
                 (let ((metadata
                        (magent-execution-result-metadata result)))
                   (or (plist-get metadata :status)
                       (plist-get metadata :reason))))))
       (pcase failure-kind
         ('sampling-limit "max_turn_requests")
         ('max-tokens "max_tokens")
         ('refusal "refusal")
         (_ nil))))))

(defun magent-acp--handle-request
    (client request on-success on-failure &optional request-buffer)
  "Handle ACP REQUEST from CLIENT with ON-SUCCESS and ON-FAILURE callbacks.
Prefer a live REQUEST-BUFFER to the client's context buffer."
  (condition-case err
      (let* ((method (map-elt request :method))
             (params (or (map-elt request :params) nil)))
        (pcase method
          ("initialize"
           (magent-acp--negotiate-children client params)
           (funcall on-success (magent-acp--initialize-response)))
          ("session/new"
           (let* ((cwd (or (map-elt params 'cwd) default-directory))
                  (scope (magent-session-scope-from-directory cwd))
                  (_ (magent-runtime-prepare-context scope))
                  (runtime-session (magent-runtime-session-new scope)))
             (magent-acp--session-success client runtime-session on-success cwd)))
          ("session/list"
           (let ((cwd (or (map-elt params 'cwd) default-directory)))
             (funcall on-success (magent-acp--session-list-response cwd))))
          ((or "session/load" "session/resume")
           (let* ((session-id (map-elt params 'sessionId))
                  (cwd (or (map-elt params 'cwd) default-directory))
                  (scope (magent-acp--scope-for-cwd cwd))
                  (candidate (magent-acp--load-candidate session-id scope)))
             (unless candidate
               (error "Unknown session in requested cwd: %s" session-id))
             (let ((candidate-session
                    (or (plist-get candidate :session)
                        (when-let* ((runtime-session
                                    (plist-get candidate :runtime-session)))
                          (magent-runtime-session-magent-session
                           runtime-session)))))
               (if (magent-acp--loads-beside-busy-peer-p
                    scope candidate session-id)
                   ;; A frontend that forks by starting a fresh client and
                   ;; then loading the fork must not wait for the source turn,
                   ;; and must not steal the scope's installed session from it.
                   ;; Binding the already-registered fork is sufficient: prompts
                   ;; address the session by id, and the first submission
                   ;; installs it exactly as any concurrent session is installed.
                   (progn
                     (magent-runtime-prepare-context scope)
                     (let ((runtime-session
                            (plist-get candidate :runtime-session)))
                       (when (equal method "session/load")
                         (magent-acp--replay-session client runtime-session))
                       (magent-acp--session-success
                        client runtime-session on-success cwd (equal method "session/load"))))
                 ;; Preflight exact-session replacement before preparing scope.
                 (magent-runtime-session-ensure-registerable
                  scope candidate-session)
                 (magent-runtime-prepare-context scope)
                 (let ((runtime-session
                        (or (plist-get candidate :runtime-session)
                            (magent-runtime-session-register
                             scope (plist-get candidate :session)))))
                   (when (equal method "session/load")
                     (magent-acp--replay-session client runtime-session))
                   (magent-acp--session-success
                    client runtime-session on-success cwd (equal method "session/load")))))))
          ("session/fork"
           (let* ((source-id (map-elt params 'sessionId))
                  (_ (magent-session-validate-id source-id))
                  (cwd (map-elt params 'cwd))
                  (scope (magent-acp--scope-for-cwd cwd))
                  (source-runtime-session
                   (magent-runtime-session-from-id source-id scope)))
             (unless source-runtime-session
               (error "Unknown live session in requested cwd: %s" source-id))
             (magent-acp--session-success
              client
              (magent-runtime-session-fork source-runtime-session)
              on-success cwd)))
          ("session/set_mode"
           (let ((session-id (map-elt params 'sessionId)))
             (funcall
              on-success
              (magent-acp--handle-set-mode
               params (magent-acp--request-session-scope client session-id)))))
          ("session/set_model"
           (let ((session-id (map-elt params 'sessionId)))
             (funcall
              on-success
              (magent-acp--handle-set-model
               params (magent-acp--request-session-scope client session-id)))))
          ("session/set_config_option"
           (let ((session-id (map-elt params 'sessionId)))
             (funcall
              on-success
              (magent-acp--handle-set-config-option
               params (magent-acp--request-session-scope client session-id)))))
          ("session/set_title"
           (let* ((session-id (map-elt params 'sessionId))
                  (scope (magent-acp--request-session-scope client session-id))
                  (runtime-session
                   (magent-acp--runtime-session-by-id session-id scope)))
             (unless runtime-session
               (error "Unknown session: %s" session-id))
             (let ((title (magent-acp--handle-set-title
                           runtime-session (map-elt params 'title))))
               (magent-acp--notify-session-info client runtime-session)
               (funcall on-success `((title . ,title))))))
          ("session/prompt"
           (let* ((session-id (map-elt params 'sessionId))
                  (binding (or (magent-acp--client-binding client session-id)
                               (error "ACP session %s is not bound to this client" session-id)))
                  (runtime-session
                   (magent-acp--runtime-session-by-id
                    session-id (magent-acp--binding-scope binding)))
                  (input (magent-acp--materialize-images
                          (magent-acp--prompt-input (map-elt params 'prompt))
                          runtime-session))
                  (instruction-text (plist-get input :text))
                  (command
                   (and runtime-session
                        (magent-acp--slash-command
                         instruction-text runtime-session)))
                  (skill-command
                   (and runtime-session
                        (not command)
                        (magent-acp--skill-command
                         instruction-text runtime-session)))
                  (resources (plist-get input :resource-blocks))
                  (origin (magent-acp--callback-buffer client request-buffer))
                  (context
                   (append (plist-get input :context)
                           (when-let* ((cwd (magent-acp--binding-cwd binding)))
                             (list :working-directory cwd))
                           ;; Actions may suspend before submitting a Step.
                           ;; Keep the buffer itself on the invocation.
                           (when (and origin (not command))
                             (list :buffer-name (buffer-name origin)))
                           (list :capabilities-enabled
                                 (and runtime-session
                                      (magent-runtime-session-capabilities-enabled-p
                                       runtime-session))))))
             (unless runtime-session
               (error "Unknown session: %s" session-id))
             (cond
              (command
               (magent-action-invoke
                (plist-get command :spec) runtime-session
                :origin-buffer origin
                :raw-input instruction-text
                :argument (plist-get command :argument)
                :request-context context
                :resource-blocks resources
                :observer (magent-acp--observer client session-id)
                :approval-provider
                (magent-acp--approval-provider client session-id)
                :submission-adapter
                (magent-acp--command-submission-adapter input)
                :on-complete
                (lambda (status result)
                  (magent-acp--complete-prompt-request
                   on-success on-failure status result))))
              (t
               (let ((skill-name (plist-get skill-command :name)))
                 (setf (magent-acp--binding-submission-id binding)
                       (magent-runtime-submit
                        runtime-session (plist-get input :display-text)
                        :context context
                        :skills (when skill-name
                                  (magent-acp--skill-selection runtime-session skill-name))
                        :turn-metadata
                        (append (list :content-blocks (plist-get input :content-blocks))
                                (when skill-name
                                  (list :explicit-skill skill-name
                                        :skill-invocation 'acp-command)))
                        :observer (magent-acp--observer client session-id)
                        :approval-provider
                        (magent-acp--approval-provider client session-id)
                        :on-complete
                        (lambda (status result)
                          (magent-acp--complete-prompt-request
                           on-success on-failure status result)))))))))
          (_
           (error "Unsupported ACP method: %s" method))))
    (error
     (when on-failure
       (magent-acp--call-failure
        on-failure
        (acp-make-error
         :code -32602
         :message (error-message-string err)))))))

(cl-defun magent-acp--request-sender
    (&key client request buffer on-success on-failure sync)
  "Send ACP REQUEST to Magent in-process.
Responses are dispatched on the next event loop via `run-at-time', so
this in-process transport behaves like a real subprocess-backed ACP
agent whose replies arrive asynchronously.  Callers such as agent-shell
subscribe to session events immediately after issuing a request and rely
on the response landing after those subscriptions register; a synchronous
callback would race that registration (e.g. leaving the \"Loading...\"
active message running forever)."
  (ignore sync)
  (run-at-time 0 nil
               (lambda ()
                 (magent-acp--handle-request
                  client request
                  (magent-acp--wrap-callback client buffer on-success)
                  (magent-acp--wrap-callback client buffer on-failure)
                  buffer))))

(cl-defun magent-acp--notification-sender (&key client notification sync)
  "Handle ACP NOTIFICATION from agent-shell."
  (ignore sync)
  (let ((method (map-elt notification :method))
        (params (map-elt notification :params)))
    (pcase method
      ("session/cancel"
       (when-let* ((session-id (map-elt params 'sessionId)))
         ;; Child ids cannot be valid durable session ids.  Stale and
         ;; unannounced children must never fall through to parent cancellation.
         (if (string-prefix-p "magent-child/" session-id)
             (magent-acp--cancel-child client session-id)
           (let* ((scope (magent-acp--request-session-scope client session-id))
                  (runtime-session
                   (magent-acp--runtime-session-by-id session-id scope)))
             (when runtime-session
               (magent-log "INFO ACP session cancel: session=%s reason=%s"
                           session-id
                           (or (map-elt params 'reason) ""))
               (or (magent-action-cancel-session runtime-session)
                   (magent-runtime-cancel runtime-session)))))))
      (_
       (magent-log "WARN unsupported ACP notification: %s" method)))))

(defun magent-acp--ensure-command-refresh-hook ()
  "Register command refresh after the ACP frontend is first activated."
  (add-hook 'magent-action-registry-changed-hook
            #'magent-acp--refresh-available-commands))

(defun magent-acp--steer-ready-p (client id)
  "Return the Steer handler for CLIENT's active submission in session ID."
  (when-let* ((binding (magent-acp--client-binding client id))
              (submission (magent-acp--binding-submission-id binding))
              (runtime (magent-runtime-session-from-id id (magent-acp--binding-scope binding))))
    (magent-runtime-steer-handler runtime submission)))

(defun magent-acp-steer (client id prompt success failure)
  "Steer CLIENT's turn in session ID with PROMPT, then call SUCCESS or FAILURE."
  (condition-case err
      (let* ((handler (or (magent-acp--steer-ready-p client id)
                          (error "No steerable Magent turn")))
             (runtime (magent-runtime-session-from-id
                       id (magent-acp--request-session-scope client id)))
             (input (magent-acp--materialize-images
                     (magent-acp--prompt-input prompt) runtime))
             (text (plist-get input :display-text)))
        (when (string-empty-p text) (error "Empty Steer prompt"))
        (unless (funcall handler text (plist-get input :content-blocks) success failure)
          (error "Magent turn is no longer accepting input")))
    (error (funcall failure (error-message-string err)))))

(defun magent-acp--workspace-blocker (client id)
  "Return why CLIENT cannot move ID without loading or changing a session."
  (if-let* ((scope (magent-acp--client-session-scope client id))
            (runtime (magent-runtime-session-from-id id scope))
            (session (magent-runtime-session-magent-session runtime)))
      (magent-runtime-workspace-blocker session)
    "Magent session is unavailable"))

(defun magent-acp-change-workspace (client id directory success failure)
  "Continue CLIENT's idle ID in DIRECTORY, reporting SUCCESS or FAILURE.
Only an explicit move may cross project scopes.  Normal session/load,
session/resume and session/fork still require an exact scope match."
  (let ((result
         (condition-case err
             (let* ((origin (magent-acp--request-session-scope client id))
                    (source (magent-runtime-session-from-id id origin))
                    (session (and source (magent-runtime-session-magent-session source)))
                    (buffer (map-elt client :context-buffer)))
               (unless (and session (buffer-live-p buffer))
                 (user-error "Magent session is unavailable"))
               (unless (equal (file-remote-p
                               (or (magent-acp--binding-cwd (magent-acp--client-binding client id))
                                   (buffer-local-value 'default-directory buffer)))
                              (file-remote-p directory))
                 (user-error "Cannot move Magent between hosts"))
               (unless (file-directory-p directory) (user-error "Not a workspace directory"))
               (let ((scope (magent-acp--scope-for-cwd directory)))
                 (when-let* ((reason (magent-runtime-workspace-blocker session)))
                   (user-error "%s" reason))
                 (if (magent-acp--scope-equal-p scope origin)
                     (let ((old (magent-session-approval-overrides session)))
                       (when old
                         (magent-session-clear-approval-overrides session)
                         (condition-case save-error
                             (magent-session-save-for-session session scope t)
                           (error
                            (setf (magent-session-approval-overrides session) old)
                            (signal (car save-error) (cdr save-error)))))
                       (magent-runtime-session-clear-pending-skills source)
                       source)
                   (magent-runtime-session-fork source scope))))
           (error (funcall failure (error-message-string err)) nil))))
    (when result
      (magent-acp--bind-client-session client result directory)
      (funcall success)
      (magent-acp--notify-available-commands client result)
      (magent-acp--notify-session-info client result))))

;;;###autoload
(defun magent-acp-make-client (&optional context-buffer)
  "Return an in-process ACP client for Magent.
CONTEXT-BUFFER is passed to `acp-make-client'."
  (magent-acp--ensure-command-refresh-hook)
  (let ((client
         (acp-make-client
          :context-buffer context-buffer
          :command "cat"
          :request-sender #'magent-acp--request-sender
          :notification-sender #'magent-acp--notification-sender
          :response-sender #'magent-acp--response-sender)))
    (push (cons magent-acp--local-control-plane-key t) client)
    (push (cons :steer #'magent-acp-steer) client)
    (push (cons :steer-ready-p #'magent-acp--steer-ready-p) client)
    (push (cons :workspace-blocker #'magent-acp--workspace-blocker) client)
    (push (cons :change-workspace #'magent-acp-change-workspace) client)
    client))

(provide 'magent-acp)
;;; magent-acp.el ends here
