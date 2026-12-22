;;; magent-test.el --- Tests for Magent agent processing  -*- lexical-binding: t; -*-
;; Assisted-by: Codex:GPT-5.6, Magent:deepseek-v4-pro

;;; Commentary:

;; Tests for the canonical turn API and ledger-backed session handling.

;;; Code:

(require 'ert)
(require 'magent)
(require 'gptel-openai)

(defvar agent-shell-agent-configs)

(defun magent-test-tool-result (output &optional failed)
  "Return a structured tool result containing OUTPUT."
  (magent-tool-result-create
   :status (if failed 'failed 'completed)
   :success (not failed)
   :output output
   :error (and failed output)))

(defun magent-test-tool-output (result)
  "Return model-visible text from structured tool RESULT."
  (magent-tool-result-output-string result))

(defun magent-test--session-transcript (session)
  "Return SESSION's current ledger transcript projection."
  (magent-session-context-view session 'transcript))

(defsubst magent-test--transcript-role (entry)
  "Return transcript ENTRY's role."
  (cdr (assq 'role entry)))

(defsubst magent-test--transcript-content (entry)
  "Return transcript ENTRY's content."
  (cdr (assq 'content entry)))

(defun magent-test--record-session-entry (session role content)
  "Record a test transcript entry in SESSION's current ledger."
  (let* ((thread (magent-session-thread-ledger session))
         (turn (magent-thread-active-turn thread)))
    (pcase role
      ('user
       (when turn
         (magent-thread-complete-turn thread (magent-thread-turn-id turn)))
       (setq turn (magent-thread-create-turn thread content))
       (magent-thread-record-user-message-if-needed
        thread (magent-thread-turn-id turn) content nil (list :source 'test)))
      ('assistant
       (unless turn
         (error "Assistant test entry requires an active turn"))
       (magent-thread-record-message
        thread (magent-thread-turn-id turn) 'assistant content nil
        (list :source 'test))
       (magent-thread-complete-turn thread (magent-thread-turn-id turn)))
      ('tool
       (unless turn
         (error "Tool test entry requires an active turn"))
       (let* ((call-id (or (plist-get content :id)
                           (magent-protocol-generate-id "tool")))
              (value (plist-get content :result))
              (result (if (magent-tool-result-p value)
                          value
                        (magent-test-tool-result value))))
         (magent-thread-record-tool-result
          thread (magent-thread-turn-id turn) call-id
          (plist-get content :name) (plist-get content :args) result
          (list :source 'test))))
      (_ (error "Unsupported test transcript role: %S" role)))
    (when (> (length (magent-test--session-transcript session))
             (+ (magent-session-max-history session) 10))
      (magent-session--trim-history session))
    session))

(defun magent-test--record-tool-entry (session id name args result)
  "Record a structured tool entry in SESSION's current ledger."
  (magent-test--record-session-entry
   session 'tool (list :id id :name name :args args :result result)))

(defun magent-test--session-with-transcript (id entries &optional metadata)
  "Return a current-format session ID containing transcript ENTRIES."
  (let ((session (magent-session-create :id id :metadata metadata)))
    (dolist (entry entries session)
      (magent-test--record-session-entry
       session (car entry) (cadr entry)))))

(defun magent-test--latest-tool-transcript (session)
  "Return the newest tool transcript entry in SESSION."
  (cl-find 'tool (reverse (magent-test--session-transcript session))
           :key #'magent-test--transcript-role))

(defun magent-test--loop-create-for-session (session prompt &rest args)
  "Create an agent loop for a real current-format turn in SESSION."
  (magent-test--record-session-entry session 'user prompt)
  (let* ((thread (magent-session-thread-ledger session))
         (turn (magent-thread-active-turn thread)))
    (apply #'magent-agent-loop-create
           :session session :turn-id (magent-thread-turn-id turn) args)))

(defun magent-test--provider-context (session &optional current-turn-id)
  "Return SESSION's provider replay context."
  (magent-session-context-view session 'provider current-turn-id))

(defun magent-test--all-tool-names ()
  "Return every canonical Magent tool name for resolver tests."
  (mapcar (lambda (entry) (intern (plist-get entry :name)))
          magent-tools-catalog))

(defun magent-test--save-current-session ()
  "Save the explicitly bound current test session."
  (when magent--current-session
    (magent-session-save-for-session
     magent--current-session magent-session--current-scope)))

(defun magent-test--session-files (directory)
  "Return current session JSON files recursively under DIRECTORY."
  (directory-files-recursively directory "\\.json\\'"))

(defun magent-test--write-session-fixture (directory id scope title)
  "Write a valid current session ID for SCOPE under DIRECTORY."
  (let* ((magent-session-directory directory)
         (magent-session--current-scope scope)
         (session (magent-session-create
                   :id id :metadata `((title . ,title)))))
    (magent-test--record-session-entry session 'user title)
    (magent-session-save-for-session session scope)))

(defun magent-test--current-session-json-data (id &optional schema-version)
  "Return current-format session header JSON data for ID and SCHEMA-VERSION.
The ledger snapshot and event log live in sibling files."
  `((id . ,id)
    (schema-version . ,(or schema-version magent-session-schema-version))
    (scope . "global")
    (agent-jobs . [])
    (approval-overrides . [])))

(defun magent-test--write-json-file (filepath data)
  "Write DATA to FILEPATH as JSON using the production encoder settings."
  (with-temp-file filepath
    (let ((json-null :null)
          (json-false :json-false))
      (insert (json-encode data)))))

(defun magent-test--write-empty-session-snapshot (directory id)
  "Write an empty ledger snapshot for session ID under DIRECTORY."
  (let ((thread (magent-thread-create :id id :session-id id :scope 'global)))
    (magent-test--write-json-file
     (expand-file-name (concat id ".snapshot") directory)
     (magent-thread-snapshot-to-alist thread))))

(defun magent-test--session-log-lines (directory id)
  "Return the event-log lines for session ID under DIRECTORY."
  (let ((log (expand-file-name (concat id ".jsonl") directory)))
    (when (file-exists-p log)
      (with-temp-buffer
        (insert-file-contents log)
        (split-string (buffer-string) "\n" t)))))

(defun magent-test--acp-client-for-runtime
    (runtime-session &optional notification-handlers context-buffer)
  "Return an ACP client explicitly bound to RUNTIME-SESSION."
  (let ((client `((:context-buffer . ,context-buffer)
                  (:notification-handlers . ,notification-handlers)
                  (:request-handlers . nil))))
    (magent-acp--bind-client-session client runtime-session)
    client))

(defun magent-test--run-turn
    (prompt &optional callback agent skills event-context context
            capability-resolution text-callback request-live-p request-context)
  "Exercise `magent-agent-run-turn' using compact test-call arguments."
  (let* ((session (or (and request-context
                            (magent-request-context-session request-context))
                       (magent-session-get)))
         (request-context
          (or request-context
              (magent-request-context-create
               :session session :ui-visibility 'none)))
         (existing-observer (magent-request-context-observer request-context)))
    (setf (magent-request-context-session request-context) session
          (magent-request-context-prompt request-context) prompt
          (magent-request-context-agent request-context)
          (or agent (magent-request-context-agent request-context))
          (magent-request-context-skill-names request-context)
          (append skills
                  (magent-request-context-skill-names request-context))
          (magent-request-context-origin-context request-context)
          (or context
              (magent-request-context-origin-context request-context))
          (magent-request-context-live-p request-context)
          (or request-live-p
              (magent-request-context-live-p request-context)))
    (when event-context
      (setf (magent-request-context-event-context request-context) event-context))
    (when text-callback
      (setf (magent-request-context-observer request-context)
            (lambda (event)
              (when existing-observer (funcall existing-observer event))
              (when (eq (plist-get event :type) 'assistant-delta)
                (funcall text-callback (plist-get event :text))))))
    (magent-agent-run-turn
     request-context
     :capability-resolution capability-resolution
     :on-complete callback)))

(defun magent-test--read-audit-records (directory)
  "Return all JSONL audit records stored under DIRECTORY."
  (let (records)
    (dolist (file (directory-files directory t "\\.jsonl$"))
      (with-temp-buffer
        (insert-file-contents file)
        (dolist (line (split-string (buffer-string) "\n" t))
          (let ((json-object-type 'alist)
                (json-array-type 'list))
            (push (json-read-from-string line) records)))))
    (nreverse records)))

(defun magent-test--write-audit-record-file (directory filename records)
  "Write RECORDS as JSONL into DIRECTORY/FILENAME."
  (make-directory directory t)
  (with-temp-file (expand-file-name filename directory)
    (dolist (record records)
      (insert (json-encode record))
      (insert "\n"))))

(defun magent-test--make-git-repository (prefix)
  "Create and return a temporary Git repository named with PREFIX."
  (let ((directory (make-temp-file prefix t)))
    (unless (zerop (process-file "git" nil nil nil
                                 "-C" directory "init" "--quiet"))
      (error "Could not initialize test Git repository"))
    (with-temp-file (expand-file-name "README.md" directory)
      (insert "# Test repository\n"))
    (unless (and (zerop (process-file "git" nil nil nil
                                      "-C" directory "add" "README.md"))
                 (zerop (process-file
                         "git" nil nil nil
                         "-C" directory
                         "-c" "user.name=Magent Tests"
                         "-c" "user.email=magent@example.invalid"
                         "commit" "--quiet" "-m" "Initial commit")))
      (delete-directory directory t)
      (error "Could not commit test Git repository"))
    directory))

(defconst magent-test--root-directory
  (expand-file-name ".."
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Repository root used by reload-oriented tests.")

(load (expand-file-name "test/magent-source-files.el"
                        magent-test--root-directory)
      nil t)

(defun magent-test--documented-module-map (file start-regexp end-regexp)
  "Return production module names documented in FILE between section bounds."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file magent-test--root-directory))
    (goto-char (point-min))
    (should (re-search-forward start-regexp nil t))
    (let ((start (point)))
      (should (re-search-forward end-regexp nil t))
      (narrow-to-region start (match-beginning 0)))
    (goto-char (point-min))
    (let (modules)
      (while (re-search-forward
              "\\bmagent\\(?:-[[:alnum:]_-]+\\)?\\.el\\b" nil t)
        (push (match-string-no-properties 0) modules))
      (sort (delete-dups modules) #'string<))))

(ert-deftest magent-test-source-manifest-covers-production-elisp ()
  "Test every production Elisp module appears once in the source manifest."
  (let* ((manifest (magent-test-source-files magent-test--root-directory))
         (actual
          (cons
           "lisp/magent.el"
           (mapcar
            (lambda (file) (concat "lisp/" file))
            (delete
             "magent-autoloads.el"
             (directory-files
              (expand-file-name "lisp" magent-test--root-directory)
              nil "\\`magent-.*\\.el\\'")))))
         (sorted-manifest (sort (copy-sequence manifest) #'string<)))
    (should (= (length manifest)
               (length (delete-dups (copy-sequence manifest)))))
    (should (equal sorted-manifest (sort actual #'string<)))))

(ert-deftest magent-test-thinking-options-normalize-user-facing-values ()
  "Thinking options normalize aliases and reject ambiguous values."
  (require 'magent-config)
  (should-not (magent-thinking-normalize-option nil))
  (should (eq (magent-thinking-normalize-option 'auto) 'auto))
  (should (eq (magent-thinking-normalize-option "provider_default") 'auto))
  (should (eq (magent-thinking-normalize-option "on") 'enabled))
  (should (eq (magent-thinking-normalize-option 'disable) 'disabled))
  (should (equal (magent-thinking-option-string nil) "auto"))
  (should-error (magent-thinking-normalize-option 'maybe) :type 'error))

(ert-deftest magent-test-production-source-manifest-is-documented ()
  "Test architecture maps cover exactly the production source manifest."
  (let ((expected
         (sort
          (mapcar #'file-name-nondirectory
                  (magent-test-source-files magent-test--root-directory))
          #'string<)))
    (dolist (spec '(("AGENTS.md"
                     "^### Module Dependency Graph$"
                     "^### Core Flow$")
                    ("docs/ONBOARDING.org"
                     "^\\* File Map$"
                     "^\\* Complexity Hotspots$")
                    ("docs/ONBOARDING.zh.org"
                     "^\\* 文件地图$"
                     "^\\* 复杂热点$")))
      (should
       (equal expected
              (magent-test--documented-module-map
               (nth 0 spec) (nth 1 spec) (nth 2 spec)))))))

(ert-deftest magent-test-readme-vc-recipe-selects-lisp-directory ()
  "Test the documented package-vc recipe loads Magent from lisp/."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "README.org" magent-test--root-directory))
    (goto-char (point-min))
    (should
     (re-search-forward
      "^\\*\\* Installing from Git with ~use-package~$" nil t))
    (should (re-search-forward "^#\\+begin_src elisp$" nil t))
    (let ((recipe-start (point)))
      (should (re-search-forward "^#\\+end_src$" nil t))
      (let ((recipe (buffer-substring-no-properties
                     recipe-start (match-beginning 0))))
        (should (string-match-p "(use-package magent" recipe))
        (should (string-match-p ":vc" recipe))
        (should
         (string-match-p
          ":lisp-dir[[:blank:]]+\\\"lisp\\\"" recipe))))))

(ert-deftest magent-test-production-elisp-has-commentary-sections ()
  "Test every production Elisp module has a Commentary section."
  (dolist (relative-file
           (magent-test-source-files magent-test--root-directory))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name relative-file magent-test--root-directory))
      (should (re-search-forward "^;;; Commentary:$" nil t)))))

(ert-deftest magent-test-action-builtin-module-names-are-canonical ()
  "Doctor uses its Action builtin module name exclusively."
  (dolist (entry '((magent-action-builtin-doctor
                    . "lisp/magent-action-builtin-doctor.el")))
    (should (featurep (car entry)))
    (should (file-exists-p
             (expand-file-name (cdr entry) magent-test--root-directory))))
  (dolist (feature '(magent-doctor magent-memory
                     magent-action-builtin-memory))
    (should-not (featurep feature)))
  (dolist (file '("lisp/magent-doctor.el"
                  "lisp/magent-memory.el"
                  "lisp/magent-action-builtin-memory.el"))
  (should-not
     (file-exists-p (expand-file-name file magent-test--root-directory))))
  (should (fboundp 'magent-action-builtin-doctor-register))
  (should-not (fboundp 'magent-doctor-register-action))
  (should-not (fboundp 'magent-action-builtin-memory-register))
  (should-not (fboundp 'magent-memory-register-actions)))

(ert-deftest magent-test-production-elisp-declarations-are-valid ()
  "Test declarations in every production Elisp module resolve."
  (require 'check-declare)
  (dolist (relative-file
           (magent-test-source-files magent-test--root-directory))
    (should-not
     (check-declare-file
      (expand-file-name relative-file magent-test--root-directory)))))

(ert-deftest magent-test-generated-external-accessors-use-ext-declarations ()
  "Test generated external accessors use explicit ext declarations."
  (let ((doctor-file
         (expand-file-name "lisp/magent-action-builtin-doctor.el"
                           magent-test--root-directory)))
    (with-temp-buffer
      (insert-file-contents doctor-file)
      (goto-char (point-min))
      (should
       (re-search-forward
        (rx "(declare-function flymake-diagnostic-text "
            "\"ext:flymake\" t t)")
        nil t)))))

(ert-deftest magent-test-gptel-adapter-isolates-private-model-registry ()
  "Only the documented cross-provider registry exception is declared."
  (let ((adapter-file
         (expand-file-name "lisp/magent-sampling-gptel.el"
                           magent-test--root-directory))
        declarations)
    (with-temp-buffer
      (insert-file-contents adapter-file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (pcase (read (current-buffer))
              (`(defvar ,(and variable (pred symbolp)) . ,_)
               (when (string-prefix-p "gptel--" (symbol-name variable))
                 (push variable declarations)))))
        (end-of-file nil)))
    (should (equal declarations '(gptel--known-backends)))))

(ert-deftest magent-test-melpazoid-recipe-packages-production-libraries ()
  "Test the MELPA recipe includes all production libraries and runtime data."
  (let ((workflow (expand-file-name ".github/workflows/melpazoid.yml"
                                    magent-test--root-directory))
        (expected-files '("lisp/magent*.el" "prompts" "skills"))
        recipe)
    (with-temp-buffer
      (insert-file-contents workflow)
      (should (re-search-forward "^[[:space:]]*RECIPE:[[:space:]]*\\(.*\\)$"
                                 nil t))
      (setq recipe (read (match-string 1))))
    (should
     (equal (plist-get (cdr recipe) :files)
            expected-files))
    (dolist (relative-file '("docs/TROUBLESHOOTING.org"
                             "docs/TROUBLESHOOTING.zh.org"))
      (with-temp-buffer
        (insert-file-contents
         (expand-file-name relative-file magent-test--root-directory))
        (should (re-search-forward "^(magent[[:space:]]+:fetcher" nil t))
        (goto-char (match-beginning 0))
        (should (equal (plist-get (cdr (read (current-buffer))) :files)
                       expected-files))))
    (should (member "lisp/magent-action-builtins.el"
                    (magent-test-source-files
                     magent-test--root-directory)))))

(ert-deftest magent-test-melpazoid-treats-warnings-as-errors ()
  "Test melpazoid warnings fail CI."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name ".github/workflows/melpazoid.yml"
                       magent-test--root-directory))
    (should
     (re-search-forward
      "^[[:space:]]*WARN_IS_ERROR:[[:space:]]*true[[:space:]]*$"
      nil t))))

(ert-deftest magent-test-package-requires-acp-without-frontends ()
  "Require the supported ACP version without installing either frontend."
  (let ((main-file (expand-file-name "lisp/magent.el"
                                     magent-test--root-directory))
        requirements)
    (with-temp-buffer
      (insert-file-contents main-file)
      (should
       (re-search-forward "^;; Package-Requires: \\(.*\\)$" nil t))
      (setq requirements (read (match-string 1))))
    (should (version<= "0.13.1" (cadr (assq 'acp requirements))))
    (dolist (frontend '(agent-shell shell-maker agent-chat))
      (should-not (assq frontend requirements)))))

(defconst magent-test--builtin-slash-command-names
  '("explain" "fix" "init" "review" "test")
  "Bundled Elisp-native prompt commands.")

(defconst magent-test--builtin-control-command-names
  '("authority" "compact" "continue" "skills")
  "Magent-owned session controls exposed as slash commands.")

(defconst magent-test--builtin-maintenance-command-names
  '("doctor")
  "Magent-owned isolated workflows exposed as slash commands.")

(ert-deftest magent-test-bundled-command-docs-match-runtime-inventory ()
  "Test user docs enumerate every bundled slash command and the exact count."
  (let ((names (append magent-test--builtin-control-command-names
                       magent-test--builtin-maintenance-command-names
                       magent-test--builtin-slash-command-names)))
    (should (= (length names) 10))
    (dolist (entry '(("README.org" . "ten bundled")
                     ("docs/COMMANDS.org" . "ten slash commands")
                     ("docs/COMMANDS.zh.org" . "10 个 slash commands")))
      (with-temp-buffer
        (insert-file-contents
         (expand-file-name (car entry) magent-test--root-directory))
        (should (search-forward (cdr entry) nil t))
        (dolist (name names)
          (goto-char (point-min))
          (should (search-forward (format "~/%s~" name) nil t)))))))

(magent-define-workflow magent-test--empty-action-workflow (_invocation)
  "Return immediately for registry and frontend discovery tests."
  nil)

(defmacro magent-test--without-action-step-ledger (&rest body)
  "Run BODY while replacing durable command Step recording with stubs."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'magent-action--workflow-step-start)
              (lambda (&rest _) "workflow-step-test"))
             ((symbol-function 'magent-action--workflow-step-finish)
              #'ignore))
     ,@body))

(defun magent-test--load-builtin-skills-only ()
  "Load bundled skill files into the caller's test skill registry."
  (require 'magent-skills)
  (cl-letf (((symbol-function 'magent-log) #'ignore))
    (magent-skills-load-all (list magent-skills--builtin-dir))))

(defun magent-test--register-builtin-commands-only ()
  "Register bundled commands into the caller's test command registry."
  (require 'magent-action-builtins)
  (cl-letf (((symbol-function 'magent-log) #'ignore))
    (magent-action-builtins-register)))

(defun magent-test--load-builtin-capabilities-only ()
  "Load bundled capability definitions into the caller's test registry."
  (require 'magent-capability)
  (let ((magent-skill-directories nil))
    (cl-letf (((symbol-function 'magent-log) #'ignore))
      (magent-capability-initialize-static))))

;; ──────────────────────────────────────────────────────────────────────
;;; Integration tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-aa-supported-agent-shell-config-lives-in-core-config ()
  "Test supported agent-shell settings live in core configuration."
  (let ((config-file (expand-file-name "lisp/magent-config.el"
                                       magent-test--root-directory))
        (symbols '(magent-agent-shell-session-strategy)))
    (dolist (symbol symbols)
      (let ((regexp
             (format "^(defcustom %s\\_>"
                     (regexp-quote (symbol-name symbol)))))
        (with-temp-buffer
          (insert-file-contents config-file)
          (should (re-search-forward regexp nil t)))))))

(ert-deftest magent-test-aa-agent-shell-session-strategy-defaults-to-prompt ()
  "Test new Magent shells offer scoped session selection by default."
  (should (eq (default-value 'magent-agent-shell-session-strategy)
              'prompt)))

(ert-deftest magent-test-aa-retired-compatibility-files-and-symbols-are-removed ()
  "Test production sources contain no retired compatibility implementation."
  (dolist (file '("lisp/magent-ui.el"
                  "lisp/magent-ui-legacy.el"
                  "lisp/magent-evil.el"
                  "lisp/magent-modeline.el"
                  "lisp/magent-thread.el"
                  "lisp/magent-transcript-context.el"))
    (should-not (file-exists-p
                 (expand-file-name file magent-test--root-directory))))
  (dolist (file (magent-test-source-files magent-test--root-directory))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name file magent-test--root-directory))
      (should-not
       (re-search-forward
        "magent-\\(?:ui\\|legacy-queue\\|output-mode\\|compose-mode\\|evil\\)"
        nil t))))
  (dolist (symbol '(magent-action-prompt-handler
                    magent-agent-process
                    magent-session-add-message
                    magent-session-add-tool-message
                    magent-session-get-messages
                    magent-session-refresh-projections
                    magent-session-to-gptel-prompt-list
                    magent-tool-result-migrate-legacy
                    magent-memory-scan-plan-approval-input
                    magent-runtime-queue-kick
                    magent-thread-bound-tool-result-for-model
                    magent-action-session-record-tool
                    magent-skills--classify-source
                    magent-acp--runtime-session-for-scope
                    magent-action--canonical-scope
                    magent-skills--canonical-scope
                    magent-tools--glob-to-regexp
                    magent-permission--glob-to-regexp
                    magent-session--validate-json-state
                    magent-runtime-queue--set-submission-starter
                    magent-runtime-queue--bootstrap-preserved-backends
                    magent-agent-shell-start
                    magent-agent-shell-send-prompt
                    magent-agent-shell-toggle-skill-for-next-request
                    magent-agent-shell-clear-skills-for-next-request
                    magent-agent-shell-run-command
                    magent-agent-shell-run-init-command
                    magent-agent-shell-prompt-region
                    magent-agent-shell-ask-at-point
                    magent-agent-shell-interrupt
                    magent-agent-shell-processing-p))
    (should-not (fboundp symbol))))

(ert-deftest magent-test-aa-interactive-command-names-are-canonical ()
  "Test public commands use canonical verb-first names."
  (dolist (command '(magent-start
                     magent-find-skill
                     magent-install-skill
                     magent-delete-skill
                     magent-open-audit
                     magent-action-open-session
                     magent-action-list-sessions
                     magent-action-cancel
                     magent-action-run-doctor
                     magent-clear-capability-overrides
                     magent-open-active-capabilities))
    (should (commandp command)))
  (dolist (api '(magent-skills-reload
                 magent-capability-reload
                 magent-session-reset))
    (should (fboundp api))
    (should-not (commandp api)))
  (dolist (retired '(magent-skill-find
                     magent-skill-install
                     magent-skill-delete
                     magent-memory-open
                     magent-memory-status
                     magent-open-memory-status
                     magent-open-memory
                     magent-show-audit
                     magent-internal-command-open-session
                     magent-list-internal-sessions
                     magent-cancel-internal-command
                     magent-run-doctor
                     magent-action-run-memory-init
                     magent-action-run-memory-refresh
                     magent-action-run-memory-clear
                     magent-run-memory-init
                     magent-run-memory-refresh
                     magent-run-memory-clear
                     magent-capability-clear-local-overrides
                     magent-show-active-capabilities
                     magent-agent-shell-dwim))
    (should-not (fboundp retired))))

(ert-deftest magent-test-simple-prompt ()
  "Test basic prompt without tools returns response and records session."
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (gptel-tools nil)
        (gptel-use-tools nil)
        (call-count 0)
        (response nil))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (prompt &rest kwargs)
                 (cl-incf call-count)
                 ;; Simulate gptel streaming: string chunks then t with :content
                 (let* ((callback (plist-get kwargs :callback)))
                   (funcall callback "Hello from AI" nil)
                   (funcall callback t (list :content "Hello from AI"))))))
      (magent-test--run-turn "Hello" (lambda (r) (setq response r))))
    (should (= call-count 1))
    (should (magent-execution-result-p response))
    (should (magent-execution-result-completed-p response))
    (should (equal (magent-execution-result-content-string response)
                   "Hello from AI"))))

(ert-deftest magent-test-session-recording ()
  "Test that the public turn runner records the user message in the ledger."
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (gptel-tools nil)
        (gptel-use-tools nil)
        (response nil))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (prompt &rest kwargs)
                 (let* ((callback (plist-get kwargs :callback)))
                   (funcall callback "AI response" nil)
                   (funcall callback t (list :content "AI response"))))))
      (magent-session-reset)
      (magent-test--run-turn
       "User message"
       (lambda (r)
         (setq response r)))
      (let* ((session (magent-session-get))
             (messages (magent-test--session-transcript session)))
        (should (>= (length messages) 2))
        (should (equal (magent-execution-result-content-string response)
                       "AI response"))
        (let ((user-msg (nth 0 messages)))
          (should (eq (magent-test--transcript-role user-msg) 'user))
          (should (equal (magent-test--transcript-content user-msg) "User message")))
        (let ((assistant-msg (nth 1 messages)))
          (should (eq (magent-test--transcript-role assistant-msg) 'assistant))
          (should (equal (magent-test--transcript-content assistant-msg) "AI response")))))))

(ert-deftest magent-test-agent-run-turn-persists-provider-usage ()
  "Test completed turns retain provider usage reported by sampling."
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (gptel-tools nil)
        (gptel-use-tools nil)
        (usage '(:input 7 :output 3 :total 10)))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "Done" :tokens usage)))))
      (magent-session-reset)
      (magent-test--run-turn "Count usage" #'ignore))
    (let* ((thread (magent-session-thread-ledger (magent-session-get)))
           (turn (car (magent-thread-turns thread))))
      (should (eq (magent-thread-turn-status turn) 'completed))
      (should (equal (magent-thread-turn-usage turn) usage)))))

(ert-deftest magent-test-agent-run-turn-renders-completed-delta-after-stream-prefix ()
  "Test final completion text after streamed prefix is still rendered."
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (gptel-tools nil)
        (gptel-use-tools nil)
        (ui-chunks nil)
        (response nil))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((callback (plist-get kwargs :callback)))
                   (funcall callback "Checking buffers. " '(:stream t))
                   (funcall callback t '(:content "Done.")))))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) nil)))
      (magent-session-reset)
      (magent-test--run-turn
       "Hello"
       (lambda (r) (setq response r))
       nil nil nil nil nil
       (lambda (text) (push text ui-chunks))))
    (should (equal (magent-execution-result-content-string response)
                   "Checking buffers. Done."))
    (should (equal (nreverse ui-chunks)
                   '("Checking buffers. " "Done.")))))

(ert-deftest magent-test-agent-run-turn-observer-dedupes-completed-full-text ()
  "Test UI-neutral observers do not receive completed text already streamed."
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (gptel-tools nil)
        (gptel-use-tools nil)
        (events nil)
        (response nil))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((callback (plist-get kwargs :callback)))
                   (funcall callback "MAGENT_HELLO" '(:stream t))
                   (funcall callback t '(:content "MAGENT_HELLO")))))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) nil)))
      (magent-session-reset)
      (let* ((session (magent-session-get))
             (request-context
              (magent-request-context-create
               :session session
               :ui-visibility 'none
               :observer (lambda (event) (push event events)))))
        (setf (magent-request-context-prompt request-context) "Hello")
        (magent-agent-run-turn
         request-context
         :on-complete (lambda (result) (setq response result)))))
    (should (equal (magent-execution-result-content-string response)
                   "MAGENT_HELLO"))
    (should (equal
             (delq nil
                   (mapcar (lambda (event)
                             (when (eq (plist-get event :type)
                                       'assistant-delta)
                               (plist-get event :text)))
                           (nreverse events)))
             '("MAGENT_HELLO")))))

(ert-deftest magent-test-agent-run-turn-error-returns-failed-result ()
  "Test provider errors are returned as failed agent results."
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (gptel-tools nil)
        (gptel-use-tools nil)
        (response nil))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (funcall (plist-get kwargs :callback)
                          nil
                          '(:status "Request timed out after 5 seconds"))))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) nil)))
      (magent-session-reset)
      (magent-test--run-turn
       "Hello"
       (lambda (result)
         (setq response result))))
    (should (magent-execution-result-p response))
    (should-not (magent-execution-result-completed-p response))
    (should (equal (magent-execution-result-content-string response)
                   "Request timed out after 5 seconds"))
    (should (equal (magent-test--provider-context
                    (magent-session-get))
                   '((prompt . "Hello"))))))

(ert-deftest magent-test-agent-info-rejects-retired-agent-fields ()
  "Agent records expose no inert options or steps fields."
  (should-error
   (apply #'magent-agent-info-create '(:name "test" :steps 7)))
  (should-error
   (apply #'magent-agent-info-create '(:name "test" :options (:style strict)))))

(ert-deftest magent-test-agent-run-turn-continues-after-tool-output ()
  "Test a tool continuation returns only its terminal sample."
  (let* ((gptel-backend (gptel-make-openai "test" :key "test-key"))
         (gptel-model 'gpt-4o-mini)
         (magent-max-sampling-requests 0)
         (call-count 0)
         (sampled-prompts nil)
         (response nil)
         (session (magent-session-create :id "session-1"))
         (request-state (magent-request-context-create
                         :session session
                         :ui-visibility 'summary-only))
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :permission '((emacs_eval . allow)
                               (* . allow))))
         (tool-runtime
          (gptel-make-tool
           :name "emacs_eval"
           :description "Eval"
           :args (list '(:name "sexp" :type string))
           :function
           (lambda (sexp)
             (magent-test-tool-result (format "eval:%s" sexp)))
           :async nil)))
    (cl-letf (((symbol-function 'magent-session-get)
               (lambda () session))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) (list tool-runtime)))
              ((symbol-function 'magent-tools-approval-policy)
               (lambda (_name) nil))
              ((symbol-function 'gptel-request)
               (lambda (prompt &rest kwargs)
                 (cl-incf call-count)
                 (push prompt sampled-prompts)
                 (let ((callback (plist-get kwargs :callback)))
                   (pcase call-count
                     (1
                      (funcall
                       callback
                       "Checking buffers. "
                       '(:tool-use ((:id "call-1"
					 :name "emacs_eval"
					 :args (:sexp "(+ 1 2)")))))
                      (funcall
                       callback
                       '(tool-call . ((nil ("(+ 1 2)") nil
                                           (:id "call-1"
						:name "emacs_eval"
						:args (:sexp "(+ 1 2)")))))
                       '(:tool-use t)))
                     (2
                      (funcall callback "Done."
                               '(:stream t :content "Done."))
                      (funcall callback t '(:content "Done.")))
                     (_
                      (error "unexpected sampling request %d" call-count))))))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-test--run-turn
       "Run eval"
       (lambda (result) (setq response result))
       agent nil nil nil nil nil nil request-state))
    (should (= call-count 2))
    (should (equal (magent-execution-result-content-string response)
                   "Done."))
    (let* ((turn (car (magent-thread-turns
                       (magent-session-thread-ledger session))))
           (assistant
            (cl-find-if
             (lambda (item)
               (and (eq (magent-thread-item-type item) 'message)
                    (eq (magent-thread-item-role item) 'assistant)))
             (magent-thread-turn-items turn))))
      (should assistant)
      (should (equal (magent-thread-item-content assistant)
                     "Checking buffers. "))
      (should (equal (magent-thread-item-content
                      (car (last (magent-thread-turn-items turn))))
                     "Done.")))
    (let ((second-prompt (car sampled-prompts)))
      (should (equal second-prompt
                     '((prompt . "Run eval")
                       (response . "Checking buffers. ")
                       (tool :id "call-1"
                             :name "emacs_eval"
                             :args (:sexp "(+ 1 2)")
                             :result "eval:(+ 1 2)")))))))

(ert-deftest magent-test-agent-run-turn-prefers-provider-native-continuation ()
  "Tool output resumes an available provider context without resampling."
  (let* ((gptel-backend (gptel-make-openai "test" :key "test-key"))
         (gptel-model 'gpt-4o-mini)
         (magent-max-sampling-requests 0)
         (request-count 0)
         provider-result
         continuation-called
         response
         (session (magent-session-create :id "native-continuation"))
         (request-state (magent-request-context-create
                         :session session
                         :ui-visibility 'summary-only))
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :permission '((emacs_eval . allow) (* . allow))))
         (tool-runtime
          (gptel-make-tool
           :name "emacs_eval"
           :description "Eval"
           :args (list '(:name "sexp" :type string))
           :function
           (lambda (sexp)
             (magent-test-tool-result (format "eval:%s" sexp)))
           :async nil)))
    (cl-letf (((symbol-function 'magent-session-get) (lambda () session))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) (list tool-runtime)))
              ((symbol-function 'magent-tools-approval-policy)
               (lambda (_name) nil))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (cl-incf request-count)
                 (let ((callback (plist-get kwargs :callback)))
                   (funcall callback "Inspecting. " '(:stream t))
                   (funcall
                    callback
                    (list 'tool-call
                          (list nil '("(+ 1 2)")
                                (lambda (result)
                                  (setq provider-result result))
                                '(:id "call-1"
                                  :name "emacs_eval"
                                  :args (:sexp "(+ 1 2)"))))
                    (list
                     :tool-use t
                     :magent-tool-continuation
                     (lambda ()
                       (setq continuation-called t)
                       (funcall callback "Done." '(:stream t))
                       (funcall callback t '(:content "Done."))))))))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-test--run-turn
       "Run eval"
       (lambda (result) (setq response result))
       agent nil nil nil nil nil nil request-state))
    (should (= request-count 1))
    (should continuation-called)
    (should (equal provider-result "eval:(+ 1 2)"))
    (should (equal (magent-execution-result-content-string response)
                   "Done."))
    (let* ((items (magent-thread-turn-items
                   (car (magent-thread-turns (magent-session-thread-ledger session)))))
           (messages (cl-remove-if-not
                      (lambda (item) (eq (magent-thread-item-role item) 'assistant))
                      items)))
      (should (equal (mapcar #'magent-thread-item-type items)
                     '(message message tool message)))
      (should (equal (mapcar #'magent-thread-item-phase messages)
                     '(commentary final_answer)))
      (should (equal (mapcar #'magent-thread-item-content messages)
                     '("Inspecting. " "Done.")))
      (should (equal (mapcar #'car (magent-test--provider-context session))
                     '(prompt response tool response))))))










(ert-deftest magent-test-agent-run-turn-async-continuation-preserves-tools ()
  "An empty final answer fails without resampling or losing tool results."
  (let* ((gptel-backend (gptel-make-openai "test" :key "test-key"))
         (gptel-model 'gpt-4o-mini)
         (magent-max-sampling-requests 0)
         (call-count 0)
         (callbacks nil)
         (sampled-tool-use nil)
         (sampled-streams nil)
         (response nil)
         (session (magent-session-create :id "session-1"))
         (request-state (magent-request-context-create
                         :session session
                         :ui-visibility 'summary-only))
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :permission '((emacs_eval . allow)
                               (* . allow))))
         (tool-runtime
          (gptel-make-tool
           :name "emacs_eval"
           :description "Eval"
           :args (list '(:name "sexp" :type string))
           :function
           (lambda (sexp)
             (magent-test-tool-result (format "eval:%s" sexp)))
           :async nil)))
    (cl-letf (((symbol-function 'magent-session-get)
               (lambda () session))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) (list tool-runtime)))
              ((symbol-function 'magent-tools-approval-policy)
               (lambda (_name) nil))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (cl-incf call-count)
                 (setq callbacks
                       (append callbacks
                               (list (plist-get kwargs :callback))))
                 (push gptel-use-tools sampled-tool-use)
                 (push (plist-get kwargs :stream) sampled-streams)))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-test--run-turn
       "Run eval"
       (lambda (result) (setq response result))
       agent nil nil nil nil nil nil request-state)
      (should (= call-count 1))
      (funcall
       (nth 0 callbacks)
       '(tool-call . ((nil ("(+ 1 2)") nil
                           (:id "call-1"
				:name "emacs_eval"
				:args (:sexp "(+ 1 2)")))))
       '(:tool-use t))
      (should (= call-count 2))
      (funcall (nth 1 callbacks) t '(:content ""))
      (should (= call-count 2)))
    (should (eq (magent-execution-result-status response) 'failed))
    (should (string-match-p "No final assistant response"
                            (magent-execution-result-content-string response)))
    (should (eq (plist-get (magent-execution-result-metadata response) :reason)
                'empty-completion))
    (should (equal (nreverse sampled-tool-use) '(t t)))
    (should (equal (nreverse sampled-streams) '(t t)))
    (let* ((turn (car (magent-thread-turns
                       (magent-session-thread-ledger session))))
           (tool-items
            (cl-remove-if-not
             (lambda (item)
               (eq (magent-thread-item-type item) 'tool))
             (magent-thread-turn-items turn))))
      (should (= (length tool-items) 1))
      (should (equal
               (magent-thread-item-output (car tool-items))
               "eval:(+ 1 2)")))))







(ert-deftest magent-test-agent-run-turn-fails-directly-at-sampling-budget ()
  "The optional sampling budget fails without another provider request."
  (let* ((gptel-backend (gptel-make-openai "test" :key "test-key"))
         (gptel-model 'gpt-4o-mini)
         (magent-max-sampling-requests 1)
         (call-count 0)
         (sampled-tool-use nil)
         (response nil)
         (session (magent-session-create :id "session-1"))
         (request-state (magent-request-context-create
                         :session session
                         :ui-visibility 'summary-only))
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :permission '((emacs_eval . allow)
                               (* . allow))))
         (tool-runtime
          (gptel-make-tool
           :name "emacs_eval"
           :description "Eval"
           :args (list '(:name "sexp" :type string))
           :function (lambda (_sexp) (magent-test-tool-result "ok"))
           :async nil)))
    (cl-letf (((symbol-function 'magent-session-get)
               (lambda () session))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) (list tool-runtime)))
              ((symbol-function 'magent-tools-approval-policy)
               (lambda (_name) nil))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (cl-incf call-count)
                 (push gptel-use-tools sampled-tool-use)
                 (let ((callback (plist-get kwargs :callback)))
                   (if (= call-count 1)
                       (funcall
                        callback
                        '(tool-call . ((nil ("(+ 1 2)") nil
                                            (:id "call-1"
						 :name "emacs_eval"
						 :args (:sexp "(+ 1 2)")))))
                        '(:tool-use t))
                     (error "unexpected sampling request %d" call-count)))))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-test--run-turn
       "Run eval"
       (lambda (result) (setq response result))
       agent nil nil nil nil nil nil request-state))
    (should (= call-count 1))
    (should (equal (nreverse sampled-tool-use) '(t)))
    (should-not (magent-execution-result-completed-p response))
    (should (eq (plist-get (magent-execution-result-metadata response) :reason)
                'sampling-limit))))

;; ──────────────────────────────────────────────────────────────────────
;;; Frontmatter parsing tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-frontmatter-basic ()
  "Test basic frontmatter key-value parsing."
  (require 'magent-file-loader)
  (let* ((content "---\nname: my-agent\ndescription: A test agent\n---\nBody text here")
         (result (magent-file-loader-parse-frontmatter content))
         (fm (car result))
         (body (cdr result)))
    (should (equal (plist-get fm :name) "my-agent"))
    (should (equal (plist-get fm :description) "A test agent"))
    (should (equal (string-trim body) "Body text here"))))

(ert-deftest magent-test-file-loader-lists-direct-and-nested-definition-files ()
  "Test shared file loader finds direct and nested definition files."
  (require 'magent-file-loader)
  (let* ((tmpdir (make-temp-file "magent-file-loader-" t))
         (nested-dir (expand-file-name "nested" tmpdir))
         (direct-file (expand-file-name "SKILL.md" tmpdir))
         (nested-file (expand-file-name "SKILL.md" nested-dir)))
    (unwind-protect
        (progn
          (make-directory nested-dir t)
          (with-temp-file direct-file
            (insert "---\nname: direct\n---\n"))
          (with-temp-file nested-file
            (insert "---\nname: nested\n---\n"))
          (should (equal (magent-file-loader-list-named-files
                          (list tmpdir) "SKILL.md")
                         (list direct-file nested-file))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-file-loader-skips-missing-definition-files ()
  "Test shared file loader skips missing direct and nested definition files."
  (require 'magent-file-loader)
  (let* ((tmpdir (make-temp-file "magent-file-loader-" t))
         (nested-dir (expand-file-name "nested" tmpdir))
         (nested-file (expand-file-name "SKILL.md" nested-dir)))
    (unwind-protect
        (progn
          (make-directory nested-dir t)
          (with-temp-file nested-file
            (insert "---\nname: nested\n---\n"))
          (should (equal (magent-file-loader-list-named-files
                          (list tmpdir) "SKILL.md")
                         (list nested-file))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-file-loader-read-definition-without-frontmatter ()
  "Test shared file loader preserves body when no frontmatter exists."
  (require 'magent-file-loader)
  (let ((tmpfile (make-temp-file "magent-file-loader-" nil ".md")))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "Plain body only"))
          (let ((definition (magent-file-loader-read-definition tmpfile)))
            (should-not (plist-get definition :frontmatter))
            (should (equal (plist-get definition :body) "Plain body only"))))
      (delete-file tmpfile))))

(ert-deftest magent-test-file-loader-removes-file-backed-registry-entries ()
  "Test shared file loader strips only file-backed entries from a registry."
  (require 'magent-file-loader)
  (let* ((builtin '("builtin" . (:file-path nil)))
         (file-backed '("file-backed" . (:file-path "/tmp/skill.md")))
         (registry (list file-backed builtin)))
    (should (equal (magent-file-loader-remove-file-backed-entries
                    registry
                    (lambda (value) (plist-get value :file-path)))
                   (list builtin)))))

(ert-deftest magent-test-frontmatter-boolean-values ()
  "Test frontmatter boolean value parsing."
  (require 'magent-file-loader)
  (let* ((content "---\nhidden: true\nnative: false\n---\n")
         (result (magent-file-loader-parse-frontmatter content))
         (fm (car result)))
    (should (eq (plist-get fm :hidden) t))
    (should (eq (plist-get fm :native) nil))))

(ert-deftest magent-test-frontmatter-numeric-values ()
  "Test frontmatter numeric value parsing."
  (require 'magent-file-loader)
  (let* ((content "---\ntemperature: 0.7\nmax-items: 10\n---\n")
         (result (magent-file-loader-parse-frontmatter content))
         (fm (car result)))
    (should (= (plist-get fm :temperature) 0.7))
    (should (= (plist-get fm :max-items) 10))))

(ert-deftest magent-test-frontmatter-quoted-strings ()
  "Test frontmatter quoted string value parsing."
  (require 'magent-file-loader)
  (let* ((content "---\nname: \"my agent\"\ncolor: 'blue'\n---\n")
         (result (magent-file-loader-parse-frontmatter content))
         (fm (car result)))
    (should (equal (plist-get fm :name) "my agent"))
    (should (equal (plist-get fm :color) "blue"))))

(ert-deftest magent-test-frontmatter-decodes-yaml-string-escapes ()
  "Quoted YAML scalars and flow lists survive parsing without comma splitting."
  (require 'magent-file-loader)
  (let* ((content
          (concat "---\n"
                  "description: \"Say \\\"hi\\\", then C:\\\\tmp\\nnext\"\n"
                  "tools: [bash, read_file]\n"
                  "---\n"))
         (fm (car (magent-file-loader-parse-frontmatter content))))
    (should (equal (plist-get fm :description)
                   "Say \"hi\", then C:\\tmp\nnext"))
    (should (equal (plist-get fm :tools) '("bash" "read_file")))))

(ert-deftest magent-test-frontmatter-keeps-commas-in-scalar-fields ()
  "Comma-containing scalar fields remain scalar values."
  (require 'magent-file-loader)
  (let* ((content "---\ndescription: Fast, focused, composable\n---\n")
         (fm (car (magent-file-loader-parse-frontmatter content))))
    (should (equal (plist-get fm :description)
                   "Fast, focused, composable"))))

(ert-deftest magent-test-frontmatter-does-not-infer-comma-separated-lists ()
  "Generic frontmatter parsing does not infer a list from commas."
  (require 'magent-file-loader)
  (let* ((content "---\ntools: bash, read, write\n---\n")
         (result (magent-file-loader-parse-frontmatter content))
         (fm (car result)))
    (should (equal (plist-get fm :tools) "bash, read, write"))))

(ert-deftest magent-test-frontmatter-multiline-yaml-list ()
  "Test multiline YAML frontmatter falls back to the YAML parser."
  (require 'magent-file-loader)
  (let* ((content "---\nname: test-agent\ntools:\n  - read\n  - write\nskills:\n  - skill-a\n  - skill-b\n---\nBody text")
         (result (magent-file-loader-parse-frontmatter content))
         (fm (car result)))
    (should (equal (plist-get fm :name) "test-agent"))
    (should (equal (plist-get fm :tools) '("read" "write")))
    (should (equal (plist-get fm :skills) '("skill-a" "skill-b")))
    (should (equal (string-trim (cdr result)) "Body text"))))

(ert-deftest magent-test-frontmatter-no-frontmatter ()
  "Test content without frontmatter."
  (require 'magent-file-loader)
  (let* ((content "Just regular content\nno frontmatter")
         (result (magent-file-loader-parse-frontmatter content)))
    (should (null (car result)))
    (should (equal (cdr result) content))))

(ert-deftest magent-test-frontmatter-empty-body ()
  "Test frontmatter with empty body."
  (require 'magent-file-loader)
  (let* ((content "---\nname: test\n---\n")
         (result (magent-file-loader-parse-frontmatter content)))
    (should (equal (plist-get (car result) :name) "test"))
    (should (string-empty-p (string-trim (cdr result))))))

(ert-deftest magent-test-frontmatter-rejects-underscore-keys ()
  "Frontmatter keys must use the canonical kebab-case spelling."
  (require 'magent-file-loader)
  (should-error
   (magent-file-loader-parse-frontmatter
    "---\ntop_p: 0.9\nmax_tokens: 100\n---\n")))

;; ──────────────────────────────────────────────────────────────────────
;;; Permission system tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-permission-allow ()
  "Test permission allow rules."
  (require 'magent-permission)
  (let ((rules '((read . allow)
                 (write . deny)
                 (* . allow))))
    (should (magent-permission-allow-p rules 'read))
    (should-not (magent-permission-allow-p rules 'write))
    (should (magent-permission-allow-p rules 'bash))))

(ert-deftest magent-test-permission-file-patterns ()
  "Test file-based permission rules."
  (require 'magent-permission)
  (let ((rules '((read . (("*.env" . deny)
                          ("*.env.example" . allow)
                          (* . allow))))))
    (should-not (magent-permission-allow-p rules 'read ".env"))
    (should-not (magent-permission-allow-p rules 'read "config.env"))
    (should (magent-permission-allow-p rules 'read ".env.example"))
    (should (magent-permission-allow-p rules 'read "test.txt"))))

(ert-deftest magent-test-permission-resolve-with-struct ()
  "Test permission resolution using magent-permission struct."
  (require 'magent-permission)
  (let ((perm (magent-permission-create
               :rules '((read . allow)
                        (bash . deny)
                        (* . ask)))))
    (should (eq (magent-permission-resolve perm 'read) 'allow))
    (should (eq (magent-permission-resolve perm 'bash) 'deny))
    (should (eq (magent-permission-resolve perm 'grep) 'ask))))

(ert-deftest magent-test-permission-resolve-nil-rules ()
  "Test that nil rules default to allow."
  (require 'magent-permission)
  (should (eq (magent-permission-resolve nil 'read) 'allow)))

(ert-deftest magent-test-permission-resolve-single-symbol ()
  "Test that a single symbol rule applies to all tools."
  (require 'magent-permission)
  (should (eq (magent-permission-resolve 'deny 'read) 'deny))
  (should (eq (magent-permission-resolve 'allow 'bash) 'allow))
  (should (eq (magent-permission-resolve 'ask 'grep) 'ask)))

(ert-deftest magent-test-permission-ask-p ()
  "Test permission ask-p predicate."
  (require 'magent-permission)
  (let ((rules '((bash . ask)
                 (read . allow)
                 (* . deny))))
    (should (magent-permission-ask-p rules 'bash))
    (should-not (magent-permission-ask-p rules 'read))
    (should-not (magent-permission-ask-p rules 'grep))))

(ert-deftest magent-test-permission-deny-p ()
  "Test permission deny-p predicate."
  (require 'magent-permission)
  (let ((rules '((write . deny)
                 (read . allow)
                 (* . ask))))
    (should (magent-permission-deny-p rules 'write))
    (should-not (magent-permission-deny-p rules 'read))
    (should-not (magent-permission-deny-p rules 'bash))))

(ert-deftest magent-test-permission-tool-specific-over-wildcard ()
  "Test that tool-specific rules take priority over wildcard."
  (require 'magent-permission)
  (let ((rules '((read . deny)
                 (* . allow))))
    (should-not (magent-permission-allow-p rules 'read))
    (should (magent-permission-allow-p rules 'bash))
    (should (magent-permission-allow-p rules 'grep))))

(ert-deftest magent-test-permission-nested-file-rules-no-file ()
  "Test nested file rules when no file is specified."
  (require 'magent-permission)
  (let ((rules '((read . (("*.el" . allow)
                          (* . deny))))))
    ;; No file specified: should use wildcard default
    (should (eq (magent-permission-resolve rules 'read) 'deny))))

(ert-deftest magent-test-permission-file-exact-match ()
  "Test file-based permission with exact path match."
  (require 'magent-permission)
  (let ((rules '((read . (("secret.key" . deny)
                          (* . allow))))))
    (should-not (magent-permission-allow-p rules 'read "secret.key"))
    (should (magent-permission-allow-p rules 'read "other.txt"))))

(ert-deftest magent-test-permission-resource-globs-are-path-aware ()
  "Resource globs distinguish one-level `*' from recursive `**'."
  (require 'magent-permission)
  (let ((rules '((read . (("src/*.el" . allow)
                          ("src/**/*.el" . ask)
                          (* . deny))))))
    (should (eq (magent-permission-resolve rules 'read "src/top.el")
                'allow))
    (should (eq (magent-permission-resolve rules 'read "src/deep/item.el")
                'ask))
    (should (eq (magent-permission-resolve rules 'read "docs/item.el")
                'deny))))

(ert-deftest magent-test-permission-resource-globs-use-exact-declared-order ()
  "Every resource rule, including `*', participates in first-match order."
  (require 'magent-permission)
  (let ((rules '((read . ((* . allow)
                          ("src/**" . ask)
                          ("src/private/**" . deny))))))
    ;; The declared catch-all wins because it is first.
    (should (eq (magent-permission-resolve
                 rules 'read "src/private/secret.el")
                'allow))
    (should (eq (magent-permission-resolve rules 'read "docs/public.el")
                'allow))))

(ert-deftest magent-test-permission-slash-free-glob-matches-basename ()
  "A slash-free resource glob applies to basenames at every depth."
  (require 'magent-permission)
  (let ((rules '((read . (("*.env" . deny)
                          (* . allow))))))
    (should (eq (magent-permission-resolve
                 rules 'read "nested/config.env")
                'deny))
    (should (eq (magent-permission-resolve
                 rules 'read "nested/config.txt")
                'allow))))

(ert-deftest magent-test-permission-resource-globs-are-case-sensitive ()
  "Linux resource allowlists do not inherit ambient case folding."
  (require 'magent-permission)
  (let ((case-fold-search t)
        (rules '((edit . (("src/*.el" . allow)
                          (* . deny))))))
    (should (eq (magent-permission-resolve rules 'edit "src/main.el")
                'allow))
    (should (eq (magent-permission-resolve rules 'edit "SRC/MAIN.EL")
                'deny))))

(ert-deftest magent-test-permission-string-tool-name-honors-exact-rule ()
  "The documented string TOOL form cannot fall through an exact deny."
  (require 'magent-permission)
  (let ((rules '((read . deny)
                 (custom_operation . (("safe/*" . allow) (* . deny)))
                 (* . allow))))
    (should (eq (magent-permission-resolve rules "read") 'deny))
    (should (eq (magent-permission-resolve
                 rules "custom_operation" "unsafe/file")
                'deny))
    (should (magent-permission-tool-available-p
             rules "custom_operation"))
    (should (eq (magent-permission-resolve rules "write") 'allow))))

(ert-deftest magent-test-permission-tool-available-p ()
  "Test tool-available-p includes 'ask tools."
  (require 'magent-permission)
  (let ((rules '((read . allow)
                 (bash . ask)
                 (write . deny)
                 (* . deny))))
    (should (magent-permission-tool-available-p rules 'read))
    (should (magent-permission-tool-available-p rules 'bash))
    (should-not (magent-permission-tool-available-p rules 'write))))

(ert-deftest magent-test-permission-tool-available-p-nested ()
  "Test tool-available-p with nested file rules containing some allow."
  (require 'magent-permission)
  (let ((rules '((edit . (("*.md" . allow)
                          (* . deny))))))
    ;; edit has nested rules where at least one grants access
    (should (magent-permission-tool-available-p rules 'edit))))

(ert-deftest magent-test-permission-bypass-makes-tools-available ()
  "Test bypass config exposes tools even when permissions deny them."
  (require 'magent-permission)
  (let ((magent-bypass-permission t)
        (rules '((bash . deny)
                 (* . deny))))
    (should (magent-permission-tool-available-p rules 'bash))
    (should (magent-permission-tool-available-p rules 'write))))

(ert-deftest magent-test-toggle-bypass-permission-command ()
  "Test the interactive permission bypass toggle command."
  (require 'magent-permission)
  (let ((magent-bypass-permission nil)
        (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (should (eq (magent-toggle-bypass-permission) t))
      (should magent-bypass-permission)
      (should (equal (car messages) "Magent permission bypass enabled"))
      (should (eq (magent-toggle-bypass-permission 0) nil))
      (should-not magent-bypass-permission)
      (should (equal (car messages) "Magent permission bypass disabled")))))

(ert-deftest magent-test-permission-merge-simple ()
  "Test merging two simple rulesets."
  (require 'magent-permission)
  (let ((base '((read . allow) (write . allow) (* . allow)))
        (override '((write . deny))))
    (let ((merged (magent-permission-merge base override)))
      (should (eq (magent-permission-resolve merged 'read) 'allow))
      (should (eq (magent-permission-resolve merged 'write) 'deny)))))

(ert-deftest magent-test-permission-merge-with-struct ()
  "Test merging a struct with an alist."
  (require 'magent-permission)
  (let ((base (magent-permission-create :rules '((* . allow))))
        (override '((bash . deny))))
    (let ((merged (magent-permission-merge base override)))
      (should (eq (magent-permission-resolve merged 'bash) 'deny))
      ;; Wildcard from base still applies
      (should (eq (magent-permission-resolve merged 'read) 'allow)))))

(ert-deftest magent-test-permission-merge-bare-symbol ()
  "Test merging a bare symbol as a ruleset."
  (require 'magent-permission)
  (let ((merged (magent-permission-merge 'deny '((read . allow)))))
    (should (eq (magent-permission-resolve merged 'read) 'allow))
    (should (eq (magent-permission-resolve merged 'bash) 'deny))))

(ert-deftest magent-test-permission-plan-keeps-specific-rule-before-wildcard ()
  "Plan policy has one canonical wildcard after its writable path rule."
  (require 'magent-agent-builtins)
  (let* ((permission
          (magent-agent-info-permission (magent-agent-builtins--plan)))
         (edit-rules (cdr (assq 'edit permission))))
    (should (= (cl-count-if
                (lambda (rule)
                  (or (eq (car rule) '*) (equal (car rule) "*")))
                edit-rules)
               1))
    (should (eq (magent-permission-resolve
                 permission 'edit ".magent/plan/work.md")
                'allow))
    (should (eq (magent-permission-resolve permission 'edit "README.org")
                'deny))))

(ert-deftest magent-test-permission-session-overrides ()
  "Test session-level permission overrides."
  (require 'magent-permission)
  (magent-permission-clear-session-overrides)
  ;; Initially no override
  (should (null (magent-permission-session-override 'bash)))
  ;; Set override
  (magent-permission-set-session-override 'bash 'allow)
  (should (eq (magent-permission-session-override 'bash) 'allow))
  ;; Clear overrides
  (magent-permission-clear-session-overrides)
  (should (null (magent-permission-session-override 'bash))))

(ert-deftest magent-test-permission-defaults ()
  "Test default permission ruleset."
  (require 'magent-permission)
  (let ((defaults (magent-permission-defaults)))
    ;; bash and emacs_eval should be ask
    (should (eq (magent-permission-resolve defaults 'bash) 'ask))
    (should (eq (magent-permission-resolve defaults 'emacs_eval) 'ask))
    ;; child-agent coordination should be allow
    (should (eq (magent-permission-resolve defaults 'agent) 'allow))
    ;; read without file should be allow
    (should (eq (magent-permission-resolve defaults 'read) 'allow))
    ;; read .env should be deny
    (should (eq (magent-permission-resolve defaults 'read ".env") 'deny))
    ;; read .env.example should be allow
    (should (eq (magent-permission-resolve defaults 'read ".env.example") 'allow))
    ;; write without file should be ask
    (should (eq (magent-permission-resolve defaults 'write) 'ask))
    ;; write .env should be deny
    (should (eq (magent-permission-resolve defaults 'write ".env") 'deny))))

(ert-deftest magent-test-permission-from-config ()
  "Test converting config alist to permission struct."
  (require 'magent-permission)
  (let ((perm (magent-permission-from-config '((read . allow) (bash . deny)))))
    (should (magent-permission-p perm))
    (should (eq (magent-permission-resolve perm 'read) 'allow))
    (should (eq (magent-permission-resolve perm 'bash) 'deny))))

;; ──────────────────────────────────────────────────────────────────────
;;; Session tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-session-records-ledger-messages ()
  "Test session message addition and retrieval."
  (let ((session (magent-session-create)))
    (magent-test--record-session-entry session 'user "Hello")
    (magent-test--record-session-entry session 'assistant "Hi there")
    (should (= (length (magent-test--session-transcript session)) 2))
    (let ((messages (magent-test--session-transcript session)))
      (should (= (length messages) 2))
      (should (eq (magent-test--transcript-role (nth 0 messages)) 'user))
      (should (equal (magent-test--transcript-content (nth 0 messages)) "Hello"))
      (should (eq (magent-test--transcript-role (nth 1 messages)) 'assistant))
      (should (equal (magent-test--transcript-content (nth 1 messages)) "Hi there")))))

(ert-deftest magent-test-session-history-trimming ()
  "Test lazy history trimming."
  (let ((session (magent-session-create)))
    (setf (magent-session-max-history session) 5)
    ;; Add 10 messages
    (dotimes (i 10)
      (magent-test--record-session-entry session 'user (format "msg %d" i)))
    ;; Should have 10 messages (lazy trim hasn't triggered yet)
    (should (= (length (magent-test--session-transcript session)) 10))
    ;; Add 6 more to trigger trim (10 + 6 = 16 > 5 + 10)
    (dotimes (i 6)
      (magent-test--record-session-entry session 'user (format "extra %d" i)))
    ;; Now should be trimmed to max-history (5)
    (should (= (length (magent-test--session-transcript session)) 5))))

(ert-deftest magent-test-session-trimming-preserves-recent ()
  "Test that trimming keeps the most recent messages."
  (let ((session (magent-session-create)))
    (setf (magent-session-max-history session) 3)
    ;; Add enough to trigger trim (3 + 10 = 13, need > 13)
    (dotimes (i 14)
      (magent-test--record-session-entry session 'user (format "msg-%d" i)))
    (should (= (length (magent-test--session-transcript session)) 3))
    (let* ((messages (magent-test--session-transcript session))
           (first-content (magent-test--transcript-content (nth 0 messages))))
      ;; Oldest remaining should be msg-11 (14 - 3 = 11)
      (should (equal first-content "msg-11")))))

(ert-deftest magent-test-session-empty ()
  "Test freshly created session has no messages."
  (let ((session (magent-session-create)))
    (should (= (length (magent-test--session-transcript session)) 0))
    (should (null (magent-test--session-transcript session)))))

(ert-deftest magent-test-session-content-to-string ()
  "Test content coercion for different content types."
  (require 'magent-session)
  ;; String content returns unchanged
  (should (equal (magent-session--content-to-string "hello") "hello"))
  ;; Content block list concatenates text fields
  (let ((blocks (list (list (cons 'text "hello "))
                      (list (cons 'text "world")))))
    (should (equal (magent-session--content-to-string blocks) "hello world")))
  ;; Block without text field produces empty string
  (let ((blocks (list (list (cons 'type "image")))))
    (should (equal (magent-session--content-to-string blocks) ""))))

(ert-deftest magent-test-session-provider-context ()
  "Test conversion from session messages to gptel prompt list."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    (magent-test--record-session-entry session 'user "What is Emacs?")
    (magent-test--record-session-entry session 'assistant "A text editor.")
    (magent-test--record-session-entry session 'user "Tell me more.")
    (let ((prompt-list (magent-test--provider-context session)))
      (should (= (length prompt-list) 3))
      (should (equal (car (nth 0 prompt-list)) 'prompt))
      (should (equal (cdr (nth 0 prompt-list)) "What is Emacs?"))
      (should (equal (car (nth 1 prompt-list)) 'response))
      (should (equal (cdr (nth 1 prompt-list)) "A text editor."))
      (should (equal (car (nth 2 prompt-list)) 'prompt))
      (should (equal (cdr (nth 2 prompt-list)) "Tell me more.")))))

(ert-deftest magent-test-session-context-views-are-explicit ()
  "Each supported consumer asks for a named session projection."
  (require 'magent-session)
  (let ((session (magent-session-create :id "context-views")))
    (magent-test--record-session-entry session 'user "Question")
    (magent-test--record-session-entry session 'assistant "Answer")
    (should
     (equal (magent-session-context-view session 'provider)
            (magent-test--provider-context session)))
    (should
     (equal (magent-session-context-view session 'compaction)
            (magent-session-context-view session 'provider)))
    (should
     (equal (magent-session-context-view session 'transcript)
            (magent-test--session-transcript session)))
    (let ((ledger (magent-session-context-view session 'ledger))
          (audit (magent-session-context-view session 'audit)))
      (should (equal (cdr (assq 'session-id ledger)) "context-views"))
      (should (equal (cdr (assq 'session-id
                                (cdr (assq 'snapshot audit))))
                     "context-views"))
      (should (equal (cdr (assq 'turns (cdr (assq 'snapshot audit))))
                     (cdr (assq 'turns ledger))))
      (should (vectorp (cdr (assq 'journal audit)))))
    (should-error (magent-session-context-view session 'implicit))))

(ert-deftest magent-test-session-provider-context-keeps-structured-tool ()
  "Test structured tool messages are included in gptel prompt list."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    (magent-test--record-session-entry session 'user "Run ls")
    (magent-test--record-tool-entry
     session "call_1" "bash" '(:command "ls")
     (magent-test-tool-result "file1.txt\nfile2.txt"))
    (magent-test--record-session-entry session 'assistant "Here are the files.")
    (let ((prompt-list (magent-test--provider-context session)))
      (should (= (length prompt-list) 3))
      (should (equal (nth 0 prompt-list) '(prompt . "Run ls")))
      (should (equal (nth 1 prompt-list)
                     '(tool . (:id "call_1"
				   :name "bash"
				   :args (:command "ls")
				   :result "file1.txt\nfile2.txt"))))
      (should (equal (nth 2 prompt-list)
                     '(response . "Here are the files."))))))

(ert-deftest magent-test-session-provider-context-json-sanitizes-tool-args ()
  "Test tool data reused in gptel prompts is safe for `json-serialize'."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    (magent-test--record-session-entry session 'user "Run tool")
    (magent-test--record-tool-entry
     session "call_1" 'emacs_eval
     '(:sexp "(+ 20 22)" :tool emacs_eval :values [emacs_eval nil])
     (magent-test-tool-result "42"))
    (let* ((prompt-list (magent-test--provider-context session))
           (tool (cdr (nth 1 prompt-list)))
           (args (plist-get tool :args)))
      (should (equal (plist-get tool :name) "emacs_eval"))
      (should (equal args
                     '(:sexp "(+ 20 22)"
			     :tool "emacs_eval"
			     :values ["emacs_eval" :null])))
      (should
       (if (fboundp 'json-serialize)
           (json-serialize (list :name (plist-get tool :name)
                                 :args args)
                           :null-object :null
                           :false-object :json-false)
         (let ((json-null :null)
               (json-false :json-false))
           (json-encode (list :name (plist-get tool :name)
                              :args args))))))))

(ert-deftest magent-test-json-safe-tool-args-preserves-nil-values ()
  "Test Lisp nil values are kept distinct from provider JSON null sentinels."
  (require 'magent-json)
  (should
   (equal (magent-json-safe-tool-args
           '(:optional nil :missing :null :name "value"))
          '(:optional :null :name "value"))))

(ert-deftest magent-test-session-provider-context-keeps-goals-without-answers ()
  "Empty or failed answers do not remove the user goals from replay."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    (magent-test--record-session-entry session 'user "emacs 有几个 buffer")
    (magent-test--record-session-entry session 'assistant "")
    (should (eq (magent-thread-turn-status
                 (car (magent-thread-turns
                       (magent-session-thread-ledger session))))
                'completed))
    (magent-test--record-session-entry session 'user "magent 有几个 skills")
    (magent-test--record-session-entry
     session 'assistant
     "Error: provider request failed.")
    (setf (magent-thread-item-status
           (car (last (magent-thread-all-items (magent-session-thread-ledger session)))))
          'failed)
    (magent-test--record-session-entry session 'user "emacs 有几个 实例")
    (should (equal (magent-test--provider-context session)
                   '((prompt . "emacs 有几个 buffer")
                     (prompt . "magent 有几个 skills")
                     (prompt . "emacs 有几个 实例"))))))

(ert-deftest magent-test-session-provider-context-keeps-completed-turns ()
  "Test completed turns remain even when a later turn failed."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    (magent-test--record-session-entry session 'user "What is Emacs?")
    (magent-test--record-session-entry session 'assistant "A text editor.")
    (magent-test--record-session-entry session 'user "magent 有几个 skills")
    (magent-test--record-session-entry
     session 'assistant
     "Error: provider request failed.")
    (setf (magent-thread-item-status
           (car (last (magent-thread-all-items (magent-session-thread-ledger session)))))
          'failed)
    (magent-test--record-session-entry session 'user "Tell me more.")
    (should (equal (magent-test--provider-context session)
                   '((prompt . "What is Emacs?")
                     (response . "A text editor.")
                     (prompt . "magent 有几个 skills")
                     (prompt . "Tell me more."))))))

(ert-deftest magent-test-session-provider-context-keeps-interrupted-user-turns ()
  "Test a follow-up can recover an interrupted turn's user context."
  (require 'magent-session)
  (let* ((session (magent-session-create))
         (thread (magent-session-thread-ledger session))
         (interrupted (magent-thread-create-turn thread "Original request"))
         (interrupted-id (magent-thread-turn-id interrupted))
         (partial-assistant
          (magent-thread-ensure-message-item
           thread interrupted-id 'assistant)))
    (magent-thread-record-user-message-if-needed
     thread interrupted-id "Original request")
    (magent-thread-append-item-content
     thread partial-assistant "Incomplete response")
    (magent-thread-cancel-item thread partial-assistant "Cancelled")
    (magent-thread-interrupt-turn thread interrupted-id "Cancelled")
    (let* ((current (magent-thread-create-turn thread "Continue"))
           (current-id (magent-thread-turn-id current)))
      (magent-thread-record-user-message-if-needed
       thread current-id "Continue")
      (should
       (equal (magent-test--provider-context session current-id)
              '((prompt . "Original request")
                (prompt . "Continue")))))))

(ert-deftest magent-test-session-get-id ()
  "Test session ID generation."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    ;; No ID initially
    (should (null (magent-session-id session)))
    ;; Get-id generates one
    (let ((id (magent-session-get-id session)))
      (should (stringp id))
      (should (string-prefix-p "session-" id))
      ;; Same ID on subsequent calls
      (should (equal id (magent-session-get-id session))))))

(ert-deftest magent-test-session-get-id-unique-within-same-second ()
  "Test session IDs remain unique when created in the same second."
  (require 'magent-session)
  (let ((magent-session--last-id-stem nil)
        (magent-session--last-id-seq 0))
    (cl-letf (((symbol-function 'format-time-string)
               (lambda (&rest _args) "20260316-173000")))
      (let ((id1 (magent-session-get-id (magent-session-create)))
            (id2 (magent-session-get-id (magent-session-create))))
        (should (equal id1 "session-20260316-173000"))
        (should (equal id2 "session-20260316-173000-01"))
        (should-not (equal id1 id2))))))

(ert-deftest magent-test-session-agent-assignment ()
  "Test session agent get/set."
  (require 'magent-session)
  (let ((session (magent-session-create)))
    (should (null (magent-session-agent session)))
    (magent-session-set-agent session "build")
    (should (equal (magent-session-agent session) "build"))))

(ert-deftest magent-test-session-prompt-history-starts-at-last-compaction ()
  "Test completed compaction turns replace older model-visible history."
  (require 'magent-session)
  (let* ((session (magent-session-create))
         (thread (magent-session-thread-ledger session)))
    (cl-labels
        ((add-turn (prompt response &optional metadata)
           (let ((turn (magent-thread-create-turn
                        thread prompt nil metadata)))
             (magent-thread-record-message
              thread (magent-thread-turn-id turn) 'user prompt)
             (magent-thread-record-message
              thread (magent-thread-turn-id turn) 'assistant response)
             (magent-thread-complete-turn
              thread (magent-thread-turn-id turn)))))
      (add-turn "old question" "old answer" '(:source runtime-queue))
      (add-turn "compact this" "continuation summary"
                '((compaction . t)))
      (add-turn "new question" "new answer" '(:source runtime-queue)))
    (should
     (equal (magent-test--provider-context session)
            '((prompt . "compact this")
              (response . "continuation summary")
              (prompt . "new question")
              (response . "new answer"))))))

(ert-deftest magent-test-session-failed-compaction-keeps-earlier-history ()
  "Test a failed compaction turn never becomes a prompt-history boundary."
  (require 'magent-session)
  (let* ((session (magent-session-create))
         (thread (magent-session-thread-ledger session))
         (first (magent-thread-create-turn thread "old question"))
         (compact (magent-thread-create-turn
                   thread "compact this" nil '(:compaction t))))
    (magent-thread-record-message
     thread (magent-thread-turn-id first) 'user "old question")
    (magent-thread-record-message
     thread (magent-thread-turn-id first) 'assistant "old answer")
    (magent-thread-complete-turn thread (magent-thread-turn-id first))
    (magent-thread-record-message
     thread (magent-thread-turn-id compact) 'user "compact this")
    (magent-thread-fail-turn
     thread (magent-thread-turn-id compact) "provider failed")
    (should
     (equal (magent-test--provider-context session)
            '((prompt . "old question")
              (response . "old answer"))))))

(ert-deftest magent-test-session-get-creates-singleton ()
  "Test magent-session-get creates a single session."
  (require 'magent-session)
  (magent-session-reset)
  (let ((s1 (magent-session-get))
        (s2 (magent-session-get)))
    (should (eq s1 s2))))

(ert-deftest magent-test-session-reset-clears ()
  "Test magent-session-reset clears the current session."
  (require 'magent-session)
  (magent-session-reset)
  (let ((s1 (magent-session-get)))
    (magent-test--record-session-entry s1 'user "test")
    (magent-session-reset)
    (let ((s2 (magent-session-get)))
      (should-not (eq s1 s2))
      (should (= (length (magent-test--session-transcript s2)) 0)))))

(ert-deftest magent-test-session-reset-clears-capability-local-overrides ()
  "Test session reset clears local capability toggles."
  (require 'magent-capability)
  (let ((magent-capability--local-disabled-capabilities '("org-structure"))
        (magent-capability--local-enabled-capabilities '("magit-workflow")))
    (magent-session-reset)
    (should-not magent-capability--local-disabled-capabilities)
    (should-not magent-capability--local-enabled-capabilities)))

;; ──────────────────────────────────────────────────────────────────────
;;; Agent registry tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-agent-info-valid-p ()
  "Test agent info validation."
  (require 'magent-agent-registry)
  ;; Valid agent
  (let ((agent (magent-agent-info-create :name "test" :mode 'primary)))
    (should (magent-agent-info-valid-p agent)))
  ;; Missing name
  (let ((agent (magent-agent-info-create :mode 'primary)))
    (should-not (magent-agent-info-valid-p agent)))
  ;; Invalid mode
  (let ((agent (magent-agent-info-create :name "test" :mode 'invalid)))
    (should-not (magent-agent-info-valid-p agent))))

(ert-deftest magent-test-agent-info-valid-mode-p ()
  "Test agent mode validation."
  (require 'magent-agent-registry)
  (should (magent-agent-info-valid-mode-p 'primary))
  (should (magent-agent-info-valid-mode-p 'subagent))
  (should (magent-agent-info-valid-mode-p 'all))
  (should-not (magent-agent-info-valid-mode-p 'invalid))
  (should-not (magent-agent-info-valid-mode-p nil)))

(ert-deftest magent-test-agent-info-mode-p ()
  "Test agent mode matching."
  (require 'magent-agent-registry)
  (let ((primary-agent (magent-agent-info-create :name "a" :mode 'primary))
        (all-agent (magent-agent-info-create :name "b" :mode 'all)))
    ;; primary matches primary
    (should (magent-agent-info-mode-p primary-agent 'primary))
    ;; primary doesn't match subagent
    (should-not (magent-agent-info-mode-p primary-agent 'subagent))
    ;; all matches both
    (should (magent-agent-info-mode-p all-agent 'primary))
    (should (magent-agent-info-mode-p all-agent 'subagent))))

(ert-deftest magent-test-agent-registry-register-and-get ()
  "Test agent registration and retrieval."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    (let ((agent (magent-agent-info-create :name "test-reg" :mode 'primary)))
      (magent-agent-registry-register agent)
      (let ((retrieved (magent-agent-registry-get "test-reg")))
        (should retrieved)
        (should (equal (magent-agent-info-name retrieved) "test-reg"))))))

(ert-deftest magent-test-agent-registry-register-invalid ()
  "Test that invalid agents are not registered."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    ;; Agent without name should not register
    (let ((agent (magent-agent-info-create :mode 'primary)))
      (should (null (magent-agent-registry-register agent)))
      (should (= (hash-table-count magent-agent-registry--agents) 0)))))

(ert-deftest magent-test-agent-registry-replace ()
  "Test that registering with same name replaces the agent."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    (let ((agent1 (magent-agent-info-create :name "test" :mode 'primary :description "first"))
          (agent2 (magent-agent-info-create :name "test" :mode 'subagent :description "second")))
      (magent-agent-registry-register agent1)
      (magent-agent-registry-register agent2)
      (should (= (hash-table-count magent-agent-registry--agents) 1))
      (should (equal (magent-agent-info-description
                      (magent-agent-registry-get "test"))
                     "second")))))

(ert-deftest magent-test-agent-registry-get-nonexistent ()
  "Test retrieval of non-existent agent returns nil."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    (should (null (magent-agent-registry-get "nonexistent")))))

(ert-deftest magent-test-agent-registry-list-filters ()
  "Test agent listing with various filters."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    (magent-agent-registry-register
     (magent-agent-info-create :name "a" :mode 'primary :native t))
    (magent-agent-registry-register
     (magent-agent-info-create :name "b" :mode 'subagent :native t))
    (magent-agent-registry-register
     (magent-agent-info-create :name "c" :mode 'primary :hidden t :native nil))
    (magent-agent-registry-register
     (magent-agent-info-create :name "d" :mode 'primary :native nil))
    ;; Default listing: non-hidden
    (let ((agents (magent-agent-registry-list)))
      (should (= (length agents) 3)))
    ;; Include hidden
    (let ((agents (magent-agent-registry-list t)))
      (should (= (length agents) 4)))
    ;; Filter by mode: primary only
    (let ((agents (magent-agent-registry-list nil 'primary)))
      (should (= (length agents) 2))
      (should (cl-every (lambda (a) (magent-agent-info-mode-p a 'primary)) agents)))
    ;; Native only
    (let ((agents (magent-agent-registry-list nil nil t)))
      (should (= (length agents) 2))
      (should (cl-every #'magent-agent-info-native agents)))))

(ert-deftest magent-test-agent-registry-list-names ()
  "Test agent name listing."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    (magent-agent-registry-register
     (magent-agent-info-create :name "alpha" :mode 'primary :native t))
    (magent-agent-registry-register
     (magent-agent-info-create :name "beta" :mode 'subagent :native t))
    (let ((names (magent-agent-registry-list-names)))
      (should (= (length names) 2))
      (should (member "alpha" names))
      (should (member "beta" names)))))

(ert-deftest magent-test-agent-registry-set-default ()
  "Test setting default agent."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t)
        (magent-agent-registry--default-agent nil))
    (magent-agent-registry-register
     (magent-agent-info-create :name "test" :mode 'primary))
    ;; Set valid default
    (should (magent-agent-registry-set-default "test"))
    (should (equal magent-agent-registry--default-agent "test"))
    ;; Set non-existent agent returns nil
    (should (null (magent-agent-registry-set-default "nonexistent")))))

(ert-deftest magent-test-agent-registry-clear ()
  "Test clearing the registry."
  (require 'magent-agent-registry)
  (let ((magent-agent-registry--agents (make-hash-table :test 'equal))
        (magent-agent-registry--initialized t))
    (magent-agent-registry-register
     (magent-agent-info-create :name "test" :mode 'primary))
    (should (= (hash-table-count magent-agent-registry--agents) 1))
    (magent-agent-registry-clear)
    (should (= (hash-table-count magent-agent-registry--agents) 0))
    (should-not magent-agent-registry--initialized)))

(ert-deftest magent-test-agent-info-format-for-display ()
  "Test agent display formatting."
  (require 'magent-agent-registry)
  (let ((agent (magent-agent-info-create
                :name "build" :mode 'primary :description "Build agent")))
    (let ((display (magent-agent-info-format-for-display agent)))
      (should (string-match-p "build" display))
      (should (string-match-p "primary" display))
      (should (string-match-p "Build agent" display))))
  ;; Hidden agent
  (let ((agent (magent-agent-info-create
                :name "hidden" :mode 'primary :hidden t)))
    (let ((display (magent-agent-info-format-for-display agent)))
      (should (string-match-p "(hidden)" display)))))

(ert-deftest magent-test-agent-run-turn-records-runtime-inheritance ()
  "Test request context records inherited runtime sampling settings."
  (require 'magent-agent)
  (let* ((backend (gptel-make-openai
                    "inherited" :key "key" :models '(parent-model)))
         (gptel-backend backend)
         (gptel-model 'parent-model)
         (gptel-temperature 0.42)
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :top-p 0.88
                 :effort 'xhigh
                 :thinking 'disabled
                 :permission (magent-permission-from-config
                              '((agent . ask)
                                (bash . deny)
                                (* . allow)))))
         (session (magent-session-create :id "parent"))
         (request-state (magent-request-context-create
                         :id "req"
                         :scope "/tmp/project"
                         :session session
                         :model-route
                         (magent-model-route-create
                          :backend backend
                          :model 'parent-model
                          :source 'session)
                         :temperature 0.42
                         :max-tokens 32768))
         (capability-resolution
          (magent-capability-resolution-create
           :prompt "inspect"
           :context '(:project-root "/tmp/project")
           :skill-names '("cap-skill")))
         captured-loop)
    (cl-letf (((symbol-function 'magent-session-get)
               (lambda () session))
              ((symbol-function 'magent-agent-loop-start)
               (lambda (loop)
                 (setq captured-loop loop)
                 'started))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) nil))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore)
              ((symbol-function 'magent-skills-get-instruction-prompts)
               (lambda (_skills _scope) nil)))
      (magent-test--run-turn
       "inspect"
       nil
       agent
       nil
       nil
       '(:project-root "/tmp/project")
       capability-resolution
       nil
       nil
       request-state))
    (let* ((request (magent-agent-loop-request captured-loop))
           (metadata (magent-sampling-request-metadata request)))
      (should (eq (magent-sampling-request-backend request) backend))
      (should (eq (magent-sampling-request-model request) 'parent-model))
      (should (eq (magent-request-context-model request-state) 'parent-model))
      (should (eq (magent-request-context-backend request-state) backend))
      (should (= (magent-request-context-temperature request-state) 0.42))
      (should (= (magent-request-context-top-p request-state) 0.88))
      (should (= (magent-request-context-max-tokens request-state) 32768))
      (should (eq (magent-request-context-effort request-state) 'xhigh))
      (should (eq (magent-request-context-thinking request-state) 'disabled))
      (should (equal (magent-request-context-project-root request-state)
                     "/tmp/project"))
      (should (equal (magent-request-context-skill-names request-state)
                     '("cap-skill")))
      (should (equal (plist-get metadata :temperature) 0.42))
      (should (equal (plist-get metadata :top-p) 0.88))
      (should (= (plist-get metadata :max-tokens) 32768))
      (should-not (plist-member metadata :effort))
      (should (eq (plist-get metadata :thinking) 'disabled))
      (should (equal (magent-permission-resolve
                      (magent-request-context-permission-profile request-state)
                      'agent)
                     'ask)))))

(ert-deftest magent-test-agent-run-turn-normalizes-request-context-skills ()
  "Inherited and capability skills share one normalized request-state value."
  (require 'magent-agent)
  (require 'magent-capability)
  (let* ((backend (gptel-make-openai
                    "skills" :key "key" :models '(skills-model)))
         (gptel-backend backend)
         (gptel-model 'skills-model)
         (agent (magent-agent-info-create
                 :name "explore"
                 :mode 'subagent))
         (session (magent-session-create :id "child-skills"))
         (request-state (magent-request-context-create
                         :session session
                         :skill-names '("parent-skill")))
         (resolution
          (magent-capability-resolution-create
           :prompt "inspect"
           :skill-names '("auto-skill")))
         captured-skills)
    (cl-letf (((symbol-function 'magent-agent-loop-start)
               (lambda (_loop) 'started))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) nil))
              ((symbol-function 'magent-skills-get-instruction-prompts)
               (lambda (skill-names _scope)
                 (setq captured-skills skill-names)
                 '("captured skill prompt")))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-test--run-turn
       "inspect" nil agent nil nil nil resolution nil nil request-state))
    (should (equal captured-skills '("parent-skill" "auto-skill")))
    (should (equal (magent-request-context-skill-names request-state)
                   '("parent-skill" "auto-skill")))))

(ert-deftest magent-test-agent-run-turn-startup-error-respects-context-ownership ()
  "Startup errors close owned contexts and preserve inherited contexts."
  (require 'magent-agent)
  (let* ((gptel-backend (gptel-make-openai
                          "startup" :key "key" :models '(startup-model)))
         (gptel-model 'startup-model)
         (agent-permission '((bash . allow) (* . deny)))
         (request-permission '((bash . deny) (* . allow)))
         (agent (magent-agent-info-create
                 :name "build" :mode 'primary
                 :permission agent-permission))
         (owned-event
          (magent-lifecycle-events-context-create :turn-id "owned"))
         (inherited-event
          (magent-lifecycle-events-context-create :turn-id "inherited"))
         (owned-state
          (magent-request-context-create
           :scope 'global
           :session (magent-session-create :id "owned-session")
           :permission-profile request-permission))
         (inherited-state
          (magent-request-context-create
           :scope 'global
           :session (magent-session-create :id "inherited-session")
           :event-context inherited-event))
         ended
         exposed-permissions)
    (cl-letf (((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) owned-event))
              ((symbol-function 'magent-lifecycle-events-end-turn)
               (lambda (context status &optional detail)
                 (push (list context status detail) ended)))
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (permission &rest _tool-names)
                 (push permission exposed-permissions)
                 nil))
              ((symbol-function 'magent-agent-loop-start)
               (lambda (_loop) (error "sampler startup failed")))
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore)
              ((symbol-function 'magent-log) #'ignore))
      (should-error
       (magent-test--run-turn
        "owned" nil agent nil nil nil nil nil nil owned-state))
      (should-error
       (magent-test--run-turn
        "inherited" nil agent nil inherited-event nil nil nil nil
        inherited-state)))
    (should (= (length ended) 1))
    (should (eq (caar ended) owned-event))
    (should (eq (cadar ended) 'failed))
    (dolist (state (list owned-state inherited-state))
      (let* ((session (magent-request-context-session state))
             (turn (magent-thread-find-turn
                    (magent-session-thread-ledger session)
                    (magent-request-context-turn-id state))))
        (should (eq (magent-thread-turn-status turn) 'failed))
        (should (equal (magent-thread-turn-error turn)
                       "sampler startup failed"))))
    (should (equal (nreverse exposed-permissions)
                   (list request-permission agent-permission)))))

(ert-deftest magent-test-agent-run-turn-system-prompt-includes-scope-root ()
  "Test project-scoped runtime turns tell the model the current repo root."
  (require 'magent-agent)
  (require 'magent-capability)
  (let* ((backend (gptel-make-openai
                    "scope-root" :key "key" :models '(scope-model)))
         (gptel-backend backend)
         (gptel-model 'scope-model)
         (magent-system-prompt "Global system.")
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :prompt "Base system."))
         (session (magent-session-create :id "scope-root"))
         (request-state (magent-request-context-create
                         :id "req"
                         :scope "/tmp/project"
                         :session session))
         (capability-resolution
          (magent-capability-resolution-create
           :prompt "summarize this repo"
           :context '(:project-root "/tmp/project")))
         captured-loop)
    (cl-letf (((symbol-function 'magent-session-get)
               (lambda () session))
              ((symbol-function 'magent-agent-loop-start)
               (lambda (loop)
                 (setq captured-loop loop)
                 'started))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) nil))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore)
              ((symbol-function 'magent-skills-get-instruction-prompts)
               (lambda (_skills _scope) nil)))
      (magent-test--run-turn
       "summarize this repo"
       nil
       agent
       nil
       nil
       nil
       capability-resolution
       nil
       nil
       request-state))
    (let* ((request (magent-agent-loop-request captured-loop))
           (system (magent-sampling-request-system request)))
      (should (string-match-p
               (regexp-quote "Current project root: /tmp/project")
               system))
      (should (string-match-p
               (regexp-quote "do not invent unrelated absolute paths")
               system))
      (should (string-prefix-p "Global system." system))
      (should (< (string-match "Global system" system)
                 (string-match "Base system" system)))
      (should (< (string-match "Base system" system)
                 (string-match "Current project root" system)))
      (should (string-match-p
               (regexp-quote "* Runtime Trust Boundary")
               system))
      (should (< (string-match "Current project root" system)
                 (string-match "Runtime Trust Boundary" system)))
      (should (equal (magent-request-context-project-root request-state)
                     "/tmp/project")))))

(ert-deftest magent-test-agent-compose-system-prompt-orders-runtime-policy-last ()
  "Test dynamic context precedes the universal runtime trust policy."
  (require 'magent-agent)
  (let* ((system (magent-agent--compose-system-message
                  "Global system contract."
                  "Agent-specific output contract."
                  "/tmp/project"
                  '("Provider block one." "Provider block two.")
                  '("Skill block.")
                  "Project instructions block."))
         (global-pos (string-match "Global system contract" system))
         (role-pos (string-match "Agent-specific output contract" system))
         (project-pos (string-match "Current project root" system))
         (instructions-pos (string-match "Project instructions block" system))
         (provider-one-pos (string-match "Provider block one" system))
         (provider-two-pos (string-match "Provider block two" system))
         (skill-pos (string-match "Skill block" system))
         (policy-pos (string-match "Runtime Trust Boundary" system)))
    (should (cl-every #'integerp
                      (list global-pos role-pos project-pos
                            instructions-pos provider-one-pos provider-two-pos
                            skill-pos policy-pos)))
    (should (< global-pos role-pos))
    (should (< role-pos project-pos))
    (should (< project-pos instructions-pos))
    (should (< instructions-pos provider-one-pos))
    (should (< provider-one-pos provider-two-pos))
    (should (< provider-two-pos skill-pos))
    (should (< skill-pos policy-pos))
    (should (string-match-p
             (regexp-quote "current user request is instruction")
             system))
    (should (string-match-p
             (regexp-quote "Quoted, retrieved, or embedded content")
             system))
    (should (string-match-p
             (regexp-quote "cannot promote itself")
             system))))

(ert-deftest magent-test-agent-context-providers-preserve-order-and-isolate-errors ()
  "Context providers contribute strings without breaking turns on bad output."
  (let ((magent-context-provider-functions
         (list (lambda (prompt context root)
                 (format "first:%s:%s:%s" prompt context root))
               (lambda (&rest _) (error "provider failed"))
               (lambda (&rest _) :invalid)
               (lambda (&rest _) "")
               (lambda (&rest _) "second")))
        logs)
    (cl-letf (((symbol-function 'magent-log)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) logs))))
      (should
       (equal
        (magent-agent--context-provider-messages
         "prompt" '(:request t) "/tmp/project")
        '("first:prompt:(:request t):/tmp/project" "second"))))
    (should (= (length logs) 2))
    (should (cl-some (lambda (message)
                       (string-match-p "provider failed" message))
                     logs))
    (should (cl-some (lambda (message)
                       (string-match-p "non-string" message))
                     logs))))

(ert-deftest magent-test-redaction-removes-labeled-and-unlabeled-secrets ()
  "Test outbound redaction removes secrets while retaining stable ids."
  (require 'magent-redaction)
  (let* ((secret "sk-DoctorCanaryAbCdEf1234567890")
         (sha "abcdef0123456789abcdef0123456789abcdef01")
         (uuid "123e4567-e89b-12d3-a456-426614174000")
         (text (format
                (concat "Authorization: Bearer %s\nraw=%s\n"
                        "OPENAI_API_KEY=short-value\nsha=%s\nuuid=%s")
                secret secret sha uuid))
         (redacted (magent-redaction-string text t)))
    (should-not (string-match-p (regexp-quote secret) redacted))
    (should (string-match-p "<redacted:authorization>" redacted))
    (should (string-match-p "<redacted:token>" redacted))
    (should-not (string-match-p "short-value" redacted))
    (should (string-match-p "OPENAI_API_KEY: <redacted:key>" redacted))
    (should (string-match-p (regexp-quote sha) redacted))
    (should (string-match-p (regexp-quote uuid) redacted))))

(ert-deftest magent-test-redaction-value-fails-closed-on-live-object ()
  "Test structured redaction rejects non-JSON-safe live objects."
  (require 'magent-redaction)
  (should-error
   (magent-redaction-value (list :buffer (current-buffer)) t)
   :type 'magent-redaction-unsafe-value))

(ert-deftest magent-test-redaction-paths-fail-closed-on-invalid-project-root ()
  "Test path redaction rejects an invalid project root."
  (require 'magent-redaction)
  (should-error
   (magent-redaction-normalize-paths "/tmp/project/file.el" (current-buffer))
   :type 'magent-redaction-unsafe-value))

(ert-deftest magent-test-redaction-value-redacts-compound-secret-key ()
  "Test recursive redaction recognizes provider-prefixed secret keys."
  (require 'magent-redaction)
  (should
   (equal (magent-redaction-value
           '((OPENAI_API_KEY . "short-value") (safe . "visible")) t)
          '((OPENAI_API_KEY . "<redacted:key>") (safe . "visible")))))

(ert-deftest magent-test-action-session-save-is-explicit-and-step-saves-once ()
  "Action persistence avoids ambient rebinding and duplicate first-step saves."
  (require 'magent-action-session)
  (let* ((ambient (magent-session-create :id "ambient"))
         (session (magent-session-create :id "action-session"))
         (scope (magent-session-action-scope
                 "action-session" "test-action" 'global))
         (spec (magent-action-spec-create
                :name "test-action"
                :title "Test action"
                :session-policy 'isolated
                :workflow #'magent-test--empty-action-workflow))
         (invocation (magent-action-invocation-create
                      :id "test-invocation"
                      :spec spec
                      :session session
                      :scope scope))
         (step (magent-action-step-create
                :type 'callback :name "First step"))
         (magent--current-session ambient)
         (magent-session--current-scope 'global)
         saves)
    (cl-letf (((symbol-function 'magent-session-save-for-session)
               (lambda (saved-session saved-scope)
                 (push (list saved-session saved-scope
                             magent--current-session
                             magent-session--current-scope)
                       saves))))
      (magent-action-session--save invocation)
      (should (= (length saves) 1))
      (pcase-let ((`(,saved-session ,saved-scope
                                  ,current-session ,current-scope)
                   (car saves)))
        (should (eq saved-session session))
        (should (equal saved-scope scope))
        (should (eq current-session ambient))
        (should (eq current-scope 'global)))
      (setq saves nil)
      (should (stringp
               (magent-action-session-start-step invocation step)))
      (should (= (length saves) 1))
      (should (eq magent--current-session ambient))
      (should (eq magent-session--current-scope 'global)))))

(ert-deftest magent-test-isolated-action-completion-preserves-current-session ()
  "Late isolated completion never restores stale ambient session state."
  (require 'magent-action-session)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-action--registry nil)
         (magent-action-session--active-invocations
          (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (parent (magent-session-create :id "session-parent"))
         (new-current (magent-session-create :id "session-new"))
         captured finish messages)
    (unwind-protect
        (progn
          (magent-session-install 'global parent)
          (magent-action-register
           "async-test"
           :title "Async test"
           :exposure '(interactive)
           :session-policy 'isolated
           :workflow
           (iter-lambda (invocation)
             (setq captured invocation)
             (magent-workflow-callback
                 "Wait"
                 (lambda (done)
                   (setq finish done)
                   #'ignore))))
          (cl-letf (((symbol-function 'magent-runtime-ensure-initialized)
                     #'ignore)
                    ((symbol-function 'magent-runtime-context-scope)
                     (lambda () 'global))
                    ((symbol-function 'magent-runtime-prepare-context)
                     #'ignore)
                    ((symbol-function 'magent-session-save-deferred-for-session)
                     #'ignore)
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (magent-action-run "async-test")
            (magent-session-install "/tmp/magent-other-project" new-current)
            (funcall finish 'completed "Async test complete"))
          (should (eq magent--current-session new-current))
          (should (equal magent-session--current-scope
                         "/tmp/magent-other-project"))
          (should (equal messages '("Magent async-test completed")))
          (should-not (magent-action-session-active-invocations)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-action-completion-uses-scoped-interactive-actions ()
  "Native completion selects scoped Actions and preserves invocation context."
  (let* ((magent-action--registry nil)
         (scope "/tmp/action-picker/")
         (origin (current-buffer))
         (current-prefix-arg '(4))
         prepared submitted)
    (magent-action-register
     "pick" :description "Run the selected workflow"
     :exposure '(interactive) :session-policy 'isolated
     :source-layer 'project :source-scope scope
     :workflow #'magent-test--empty-action-workflow)
    (magent-action-register
     "other-project" :exposure '(interactive) :session-policy 'isolated
     :source-layer 'project :source-scope "/tmp/another-project/"
     :workflow #'magent-test--empty-action-workflow)
    (magent-action-register
     "slash-only" :exposure '(slash) :session-policy 'current
     :workflow #'magent-test--empty-action-workflow)
    (cl-letf (((symbol-function 'magent-runtime-ensure-initialized) #'ignore)
              ((symbol-function 'magent-runtime-context-scope) (lambda () scope))
              ((symbol-function 'magent-runtime-prepare-context)
               (lambda (value)
                 (should-not magent-action-project--allow-prompt)
                 (setq prepared value)))
              ((symbol-function 'magent-action-session-active-invocations) #'ignore)
              ((symbol-function 'magent-action-mode-line-results-p) #'ignore)
              ((symbol-function 'completing-read)
               (lambda (_prompt table _predicate require-match _initial history)
                 (should (equal (all-completions "" table)
                                '("pick" "manage: sessions"
                                  "manage: reload-project")))
                 (should require-match)
                 (should (eq history 'magent-action-history))
                 (let* ((metadata (completion-metadata "" table nil))
                        (annotate (completion-metadata-get
                                   metadata 'annotation-function))
                        (group (completion-metadata-get metadata 'group-function)))
                   (should (eq (completion-metadata-get metadata 'category)
                               'magent-action))
                   (should (equal (funcall annotate "pick")
                                  "  Run the selected workflow"))
                   (should (equal (funcall group "pick" nil) "Run action"))
                   (should (equal (funcall group "manage: sessions" nil)
                                  "Manage actions"))
                   (should (equal (funcall group "manage: sessions" t)
                                  "manage: sessions"))
                   (should (eq (completion-metadata-get
                                metadata 'display-sort-function) 'identity))
                   (should (eq (completion-metadata-get
                                metadata 'cycle-sort-function) 'identity)))
                 "pick"))
              ((symbol-function 'read-string) (lambda (&rest _) "context"))
              ((symbol-function 'magent-action-run)
               (lambda (name &rest args)
                 (setq submitted (list (current-buffer) name args)))))
      (call-interactively #'magent-action))
    (should (equal prepared scope))
    (should (equal submitted (list origin "pick" '(:argument "context"))))))

(ert-deftest magent-test-action-completion-empty-or-cancelled-does-not-run ()
  "Empty selections and cancelled menus never start an Action."
  (let ((magent-action--registry nil))
    (cl-letf (((symbol-function 'magent-runtime-ensure-initialized) #'ignore)
              ((symbol-function 'magent-runtime-context-scope) (lambda () 'global))
              ((symbol-function 'magent-runtime-prepare-context) #'ignore)
              ((symbol-function 'completing-read)
               (lambda (&rest _) (signal 'quit nil)))
              ((symbol-function 'magent-action-run)
               (lambda (&rest _) (ert-fail "Unexpected Action dispatch"))))
      (should (eq (condition-case nil (magent-action) (quit 'cancelled))
                  'cancelled))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
        (should-error (magent-action) :type 'user-error))
      (magent-action-register
       "pick" :exposure '(interactive) :session-policy 'isolated
       :workflow #'magent-test--empty-action-workflow)
      (should (eq (condition-case nil (magent-action) (quit 'cancelled))
                  'cancelled)))))

(ert-deftest magent-test-action-session-picker-keeps-newest-first ()
  "Session completion preserves update order for display and cycling."
  (require 'magent-action-session-view)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-session--metadata-cache (make-hash-table :test #'equal))
         (directory (magent-session-action-directory "sort-test"))
         (older (expand-file-name "session-z.json" directory))
         (newer (expand-file-name "session-a.json" directory))
         buffer)
    (unwind-protect
        (progn
          (dolist (id '("session-a" "session-z"))
            (magent-test--write-session-fixture
             magent-session-directory id
             (magent-session-action-scope id "sort-test" 'global) id))
          (set-file-times older (encode-time 0 0 10 1 1 2026))
          (set-file-times newer (encode-time 0 0 11 1 1 2026))
          (let ((expected (mapcar #'magent-action-session--session-label
                                  (list newer older))))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt table &rest _)
                         (let ((metadata (completion-metadata "" table nil)))
                           (dolist (property '(display-sort-function
                                               cycle-sort-function))
                             (let ((sorter (completion-metadata-get
                                            metadata property)))
                               (should sorter)
                               (should (equal
                                        (funcall sorter
                                                 (all-completions "" table))
                                        expected)))))
                         (cadr expected)))
                      ((symbol-function 'display-buffer)
                       (lambda (value &rest _) (setq buffer value))))
              (call-interactively #'magent-action-open-session)))
          (should (buffer-live-p buffer))
          (with-current-buffer buffer
            (should (string-match-p (regexp-quote older) (buffer-string)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-action-session-viewer-leads-with-final-result ()
  "The Action-session viewer shows the result before folded activity."
  (require 'magent-action-session)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (spec (magent-action-spec-create
                :name "viewer-test" :title "Viewer test"
                :exposure '(interactive) :session-policy 'isolated
                :workflow #'magent-test--empty-action-workflow))
         (invocation (magent-action-invocation-create
                      :id "invocation-viewer" :spec spec
                      :origin-scope 'global))
         buffer)
    (unwind-protect
        (progn
          (magent-action-session-initialize invocation)
          (let* ((step (magent-action--make-callback-step
                        "Collect diagnostics" #'ignore
                        :activity-input '(:probe "core")
                        :activity-formatter
                        (lambda (_status value) value)))
                 (item-id
                  (magent-action-session-start-step invocation step)))
            (magent-action-session-finish-step
             invocation step item-id 'completed "bounded detail"))
          (magent-action--respond
           invocation (concat "* Diagnosis\n** Summary\nVisible result\n"
                              "#+begin_src emacs-lisp\n(message \"ok\")\n#+end_src")
           (list :source 'magent-doctor-final))
          (magent-action--finish-completed invocation nil)
          (let ((file (car (magent-session-list-action-files "viewer-test"))))
            (cl-letf (((symbol-function 'display-buffer)
                       (lambda (value &rest _) value)))
              (magent-action-open-session file))
            (setq buffer
                  (get-buffer (format "*Magent Action Session: %s*"
                                      (file-name-base file)))))
          (should (buffer-live-p buffer))
          (with-current-buffer buffer
            (should (derived-mode-p 'magent-action-session-mode))
            (should (derived-mode-p 'org-mode))
            (should buffer-read-only)
            (should org-src-fontify-natively)
            (font-lock-ensure)
            (goto-char (point-min))
            (search-forward "** Diagnosis")
            (should (memq 'org-level-2 (ensure-list
                                       (get-text-property (1- (point)) 'face))))
            (search-forward "\"ok\"")
            (should (memq 'font-lock-string-face
                          (ensure-list
                           (get-text-property (- (point) 2) 'face))))
            (should magent-action-session--details-hidden)
            (goto-char (point-min))
            (should (search-forward "Visible result" nil t))
            (let ((result-position (point)))
              (should (search-forward "* Activity" nil t))
              (should (< result-position (point)))
              (forward-line 1)
              (should (invisible-p (point)))
              (magent-action-session-toggle-all)
              (should-not (invisible-p (point)))
              (magent-action-session-toggle-all)
              (should (invisible-p (point))))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-doctor-action-sends-one-tool-free-direct-request ()
  "Doctor emits its diagnosis without entering the runtime queue."
  (require 'magent-action-builtin-doctor)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (magent-action-session--active-invocations
          (make-hash-table :test #'equal))
         (magent-doctor--registry (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-bypass-permission t)
         (parent (magent-session-create :id "session-parent"))
         (runtime (magent-runtime-session-create
                   :id "session-parent" :scope 'global
                   :magent-session parent))
         (diagnosis (concat "* Diagnosis\n** Summary\nHealthy\n"
                            "** Findings\n- None\n"
                            "** Recommended Actions\n- None\n"
                            "** Limitations\n- Test transport"))
         (route (magent-model-route-create
                 :backend 'doctor-backend :model 'doctor-model))
         request route-args events completion (sample-count 0))
    (unwind-protect
        (progn
          (magent-session-install 'global parent)
          (magent-doctor-register-probe
           "safe" :collector (lambda (_invocation _state) '((ok . t)))
           :required t)
          (let ((magent-action--allow-core-registration t))
            (magent-action-builtin-doctor-register))
          (cl-letf (((symbol-function 'magent-runtime-submit)
                     (lambda (&rest _)
                       (error "Doctor must not enter the runtime queue")))
                    ((symbol-function 'magent-session-save-deferred-for-session)
                     #'ignore)
                    ((symbol-function
                      'magent-runtime-session-effective-model-route)
                     (lambda (&rest args)
                       (setq route-args args)
                       route))
                    ((symbol-function 'magent-sampling-gptel-sample)
                     (lambda (value)
                       (setq request value)
                       (cl-incf sample-count)
                       (funcall (magent-sampling-request-callback value)
                                (magent-sampling-event-create
                                 'completed :text diagnosis))
                       nil)))
            (magent-action-invoke
             "doctor" runtime
             :observer (lambda (event) (push event events))
             :on-complete (lambda (status result)
                            (setq completion (list status result)))))
          (ert-info ((format "Doctor completion: %S" completion))
            (should (= sample-count 1)))
          (should-not (magent-sampling-request-tools request))
          (should (magent-sampling-request-stream request))
          (should (eq (magent-sampling-request-backend request)
                      'doctor-backend))
          (should (eq (magent-sampling-request-model request)
                      'doctor-model))
          (should (equal route-args (list runtime nil 'doctor)))
          (let* ((plan-event
                  (cl-find-if
                   (lambda (event)
                     (eq (plist-get (plist-get event :doctor-update) :kind)
                         'plan))
                   events))
                 (membership-event
                  (cl-find-if
                   (lambda (event)
                     (let ((update (plist-get event :doctor-update)))
                       (and (equal (plist-get update :id) "safe")
                            (eq (plist-get update :llm-state) 'included))))
                   events))
                 (prompt (magent-sampling-request-prompt request)))
            (should plan-event)
            (should membership-event)
            (should-not
             (plist-member (plist-get membership-event :doctor-update)
                           :llm-input))
            (should (string-match-p
                     (regexp-quote "\\\"ok\\\":true")
                     prompt)))
          (should (eq (car completion) 'completed))
          (should (cl-find 'assistant-delta events
                           :key (lambda (event) (plist-get event :type))))
          (let* ((file (car (magent-session-list-action-files "doctor")))
                 (meta (magent-session--read-file-metadata-cached file)))
            (should (equal (plist-get meta :status) "completed"))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-doctor-provider-start-error-is-actionable ()
  "Doctor classifies a synchronous gptel configuration failure."
  (require 'magent-action-builtin-doctor)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (magent-action-session--active-invocations
          (make-hash-table :test #'equal))
         (magent-doctor--registry (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-bypass-permission t)
         (parent (magent-session-create :id "session-parent"))
         (runtime (magent-runtime-session-create
                   :id "session-parent" :scope 'global
                   :magent-session parent))
         (route (magent-model-route-create
                 :backend 'doctor-backend :model 'doctor-model))
         completion)
    (unwind-protect
        (progn
          (magent-session-install 'global parent)
          (magent-doctor-register-probe
           "safe" :collector (lambda (_invocation _state) '((ok . t)))
           :required t)
          (let ((magent-action--allow-core-registration t))
            (magent-action-builtin-doctor-register))
          (cl-letf (((symbol-function
                      'magent-runtime-session-effective-model-route)
                     (lambda (&rest _) route))
                    ((symbol-function 'magent-session-save-deferred-for-session)
                     #'ignore)
                    ((symbol-function 'magent-sampling-gptel-sample)
                     (lambda (_request)
                       (signal 'wrong-type-argument '(stringp nil)))))
            (magent-action-invoke
             "doctor" runtime
             :on-complete (lambda (status result)
                            (setq completion (list status result)))))
          (should (eq (car completion) 'failed))
          (let ((message
                 (magent-execution-result-content-string (cadr completion))))
            (should (string-match-p
                     (regexp-quote
                      "Verify its API key/auth-source callback and proxy configuration")
                     message))
            (should-not (string-match-p "Wrong type argument" message))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-doctor-confirm-reuses-interactive-buffer ()
  "Doctor preflight shares the interactive Org buffer with progress."
  (require 'magent-action-builtin-doctor)
  (let ((magent-bypass-permission nil)
        (magent-doctor--registry (make-hash-table :test #'equal))
        buffer)
    (unwind-protect
        (progn
          (magent-doctor--register-builtins)
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (value &rest _) value)))
            (setq buffer (magent-doctor--interactive-buffer)))
          (let ((context
                 (magent-action-invocation-create
                  :options (list :interactive-buffer buffer)
                  :origin-buffer (current-buffer)
                  :origin-directory default-directory))
                (route (magent-model-route-create
                        :backend 'test-backend
                        :model 'test-model
                        :source 'test
                        :phase 'doctor)))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (should
               (magent-doctor--confirm
                context (list (gethash "core-runtime"
                                       magent-doctor--registry))
                route)))
            (with-current-buffer buffer
              (goto-char (point-min))
              (should-not (search-forward "Magent Doctor Preflight" nil t))
              (should (search-forward "* Preflight" nil t))
              (should (search-forward "Provider: " nil t))
              (should-not (invisible-p (1- (point)))))
            (magent-doctor--interactive-observe
             buffer
             '(:type action-progress
               :text "Prepared Doctor task plan."
               :doctor-update
               (:kind plan
                :tasks ((:id "core-runtime"
                         :kind probe
                         :title "probe core-runtime"
                         :description "Core runtime facts."
                         :status pending
                         :llm-state pending))
                :model-info (("Model" . "test-model"))))))
          (should-not (get-buffer "*Magent Doctor Preflight*"))
          (with-current-buffer buffer
            (should (derived-mode-p 'org-mode))
            (should buffer-read-only)
            (goto-char (point-min))
            (should
             (looking-at-p
              (regexp-quote
               "#+title: Magent Doctor\n#+startup: content\n")))
            (should-not (search-forward "* Magent Doctor" nil t))
            (goto-char (point-min))
            (let ((tasks (search-forward "* Tasks" nil t))
                  (diagnosis (search-forward "* Diagnosis" nil t))
                  (environment (search-forward "* Environment" nil t))
                  (preflight (search-forward "* Preflight" nil t)))
              (should (< tasks diagnosis environment preflight)))
            (goto-char (point-min))
            (should (search-forward "* Environment\n** Runtime" nil t))
            (goto-char (point-min))
            (should (search-forward "** TODO probe core-runtime" nil t))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-doctor-action-unsafe-probe-fails-before-sampling ()
  "Doctor rejects unsafe probe values before provider sampling."
  (require 'magent-action-builtin-doctor)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-action--registry nil)
         (magent-action-session--active-invocations
          (make-hash-table :test #'equal))
         (magent-doctor--registry (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-bypass-permission t)
         sampled)
    (unwind-protect
        (progn
          (magent-doctor-register-probe
           "unsafe" :collector (lambda (_invocation _state) (current-buffer))
           :required t)
          (let ((magent-action--allow-core-registration t))
            (magent-action-builtin-doctor-register))
          (cl-letf (((symbol-function 'magent-runtime-ensure-initialized)
                     #'ignore)
                    ((symbol-function 'magent-runtime-context-scope)
                     (lambda () 'global))
                    ((symbol-function 'magent-runtime-prepare-context)
                     #'ignore)
                    ((symbol-function 'magent-session-save-deferred-for-session)
                     #'ignore)
                    ((symbol-function 'magent-sampling-gptel-sample)
                     (lambda (_request) (setq sampled t))))
            (magent-action-run "doctor"))
          (should-not sampled)
          (let* ((file (car (magent-session-list-action-files "doctor")))
                 (meta (magent-session--read-file-metadata-cached file)))
            (should (equal (plist-get meta :status) "failed"))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-doctor-action-active-request-is-cancellable ()
  "Cancelling by parent session aborts Doctor's direct request handle."
  (require 'magent-action-builtin-doctor)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (magent-action-session--active-invocations
          (make-hash-table :test #'equal))
         (magent-doctor--registry (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-bypass-permission t)
         (parent (magent-session-create :id "session-parent"))
         (runtime (magent-runtime-session-create
                   :id "session-parent" :scope 'global
                   :magent-session parent))
         (route (magent-model-route-create
                 :backend 'doctor-backend :model 'doctor-model))
         (request-buffer (generate-new-buffer " *doctor-cancel-test*"))
         aborted invocation)
    (unwind-protect
        (progn
          (magent-session-install 'global parent)
          (magent-doctor-register-probe
           "safe" :collector (lambda (_invocation _state) '((ok . t)))
           :required t)
          (let ((magent-action--allow-core-registration t))
            (magent-action-builtin-doctor-register))
          (cl-letf (((symbol-function
                      'magent-runtime-session-effective-model-route)
                     (lambda (&rest _) route))
                    ((symbol-function 'magent-sampling-gptel-sample)
                     (lambda (_request) request-buffer))
                    ((symbol-function 'gptel-abort)
                     (lambda (buffer) (setq aborted buffer)))
                    ((symbol-function 'magent-runtime-cancel) #'ignore)
                    ((symbol-function 'magent-session-save-deferred-for-session)
                     #'ignore))
            (setq invocation (magent-action-invoke "doctor" runtime))
            (should (magent-action-cancel-session runtime)))
          (should (eq aborted request-buffer))
          (should-not (buffer-live-p request-buffer))
          (should (eq (magent-action-invocation-status invocation) 'cancelled))
          (let* ((file (car (magent-session-list-action-files "doctor")))
                 (meta (magent-session--read-file-metadata-cached file)))
            (should (equal (plist-get meta :status) "cancelled"))))
      (when (buffer-live-p request-buffer) (kill-buffer request-buffer))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-agent-run-turn-keeps-streaming-for-tool-requests ()
  "Test tool-enabled requests still use streaming provider sampling."
  (require 'magent-agent)
  (let* ((backend (gptel-make-openai
                    "tools" :key "key"
                    :models '((tool-model :capabilities (tool)))))
         (gptel-backend backend)
         (gptel-model 'tool-model)
         (agent (magent-agent-info-create
                 :name "build"
                 :mode 'primary
                 :permission (magent-permission-defaults)))
         (tool-runtime
          (gptel-make-tool
           :name "emacs_eval"
           :description "Eval"
           :args (list '(:name "sexp" :type string))
           :function #'ignore
           :async t))
         captured-loop)
    (cl-letf (((symbol-function 'magent-agent-loop-start)
               (lambda (loop)
                 (setq captured-loop loop)
                 'started))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) (list tool-runtime)))
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-session-reset)
      (magent-test--run-turn "use a tool" nil agent))
    (let ((request (magent-agent-loop-request captured-loop)))
      (should (magent-sampling-request-tools request))
      (should (magent-sampling-request-stream request)))))

(ert-deftest magent-test-agent-run-turn-rejects-known-tool-incapable-route ()
  "A model explicitly lacking tool support fails before provider sampling."
  (require 'magent-agent)
  (let* ((gptel--known-backends nil)
         (backend
          (gptel-make-openai
           "No Tools" :key "key"
           :models '((magent-text-only-model :capabilities (json)))))
         (gptel-backend backend)
         (gptel-model 'magent-text-only-model)
         (session (magent-session-create :id "no-tools"))
         (request-state
          (magent-request-context-create
           :session session
           :model-route
           (magent-model-route-create
            :backend backend :model 'magent-text-only-model
            :source 'session)))
         (agent
          (magent-agent-info-create :name "build" :mode 'primary))
         (tool
          (gptel-make-tool
           :name "read_file" :description "Read"
           :args '((:name "path" :type string)) :function #'ignore))
         sampled)
    (cl-letf (((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _args) (list tool)))
              ((symbol-function 'magent-agent-loop-start)
               (lambda (_loop) (setq sampled t)))
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore)
              ((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-lifecycle-events-emit) #'ignore)
              ((symbol-function 'magent-lifecycle-events-begin-turn)
               (lambda (_title) 'turn))
              ((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (should-error
       (magent-test--run-turn
        "read" nil agent nil nil nil nil nil nil request-state)
       :type 'error))
    (should-not sampled)))

(ert-deftest magent-test-llm-gptel-applies-temperature-metadata ()
  "Test the gptel adapter applies request temperature metadata."
  (require 'magent-sampling-gptel)
  (let ((gptel-backend (gptel-make-openai "test" :key "key"))
        (gptel-model 'test-model)
        (gptel-temperature 1.0)
        captured-temperature)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-temperature gptel-temperature)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :stream t
        :metadata '(:temperature 0.25)
        :callback #'ignore)))
    (should (= captured-temperature 0.25))))

(ert-deftest magent-test-llm-gptel-applies-top-p-metadata-openai ()
  "Test the gptel adapter maps top-p to OpenAI request params."
  (require 'magent-sampling-gptel)
  (let ((backend (gptel-make-openai "test" :key "key"))
        (gptel--request-params '(:seed 7))
        captured-params)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-params gptel--request-params)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'test-model
        :stream t
        :metadata '(:top-p 0.37)
        :callback #'ignore)))
    (should (= (plist-get captured-params :top_p) 0.37))
    (should (= (plist-get captured-params :seed) 7))))

(ert-deftest magent-test-llm-gptel-suppresses-connect-headers-for-managed-proxy ()
  "Managed proxied requests suppress proxy CONNECT response headers."
  (require 'magent-sampling-gptel)
  (let ((gptel-proxy "http://127.0.0.1:10808"))
    (should
     (equal
      (magent-sampling-gptel--suppress-connect-headers-a
       (lambda (_info) '("--base"))
       '(:magent-sampling-gptel t))
      '("--base" "--suppress-connect-headers")))))

(ert-deftest magent-test-llm-gptel-does-not-duplicate-connect-header-argument ()
  "Managed proxy suppression is inserted at most once."
  (require 'magent-sampling-gptel)
  (let ((gptel-proxy "http://127.0.0.1:10808"))
    (should
     (equal
      (magent-sampling-gptel--suppress-connect-headers-a
       (lambda (_info) '("--base" "--suppress-connect-headers"))
       '(:magent-sampling-gptel t))
      '("--base" "--suppress-connect-headers")))))

(ert-deftest magent-test-llm-gptel-leaves-unproxied-managed-curl-args-unchanged ()
  "Managed requests without a proxy keep gptel's curl arguments."
  (require 'magent-sampling-gptel)
  (let ((gptel-proxy ""))
    (should
     (equal
      (magent-sampling-gptel--suppress-connect-headers-a
       (lambda (_info) '("--base"))
       '(:magent-sampling-gptel t))
      '("--base")))))

(ert-deftest magent-test-llm-gptel-leaves-unmanaged-proxy-curl-args-unchanged ()
  "Unmanaged gptel requests keep their original curl arguments."
  (require 'magent-sampling-gptel)
  (let ((gptel-proxy "http://127.0.0.1:10808"))
    (should
     (equal
      (magent-sampling-gptel--suppress-connect-headers-a
       (lambda (_info) '("--base"))
       '(:other-client t))
      '("--base")))))

(ert-deftest magent-test-llm-gptel-installs-connect-header-advice-once ()
  "Repeated boundary initialization installs proxy advice once."
  (require 'magent-sampling-gptel)
  (let (installed
        (add-count 0))
    (cl-letf
        (((symbol-function 'advice-member-p)
          (lambda (function symbol)
            (if (and
                 (eq function
                     #'magent-sampling-gptel--suppress-connect-headers-a)
                 (eq symbol 'gptel-curl--get-config-args))
                installed
              t)))
         ((symbol-function 'advice-add)
          (lambda (symbol _where function &optional _props)
            (when (and
                   (eq function
                       #'magent-sampling-gptel--suppress-connect-headers-a)
                   (eq symbol 'gptel-curl--get-config-args))
              (setq installed t)
              (cl-incf add-count)))))
      (magent-sampling-gptel--install-boundary-advice)
      (magent-sampling-gptel--install-boundary-advice))
    (should (= add-count 1))))

(ert-deftest magent-test-llm-gptel-merges-top-p-into-gemini-data ()
  "Test Gemini top-p preserves gptel's generated sampling config."
  (require 'magent-sampling-gptel)
  (require 'gptel-gemini)
  (let* ((backend (gptel-make-gemini "test" :key "key"))
         (info (list :backend backend
                     :context '(:magent-sampling-gptel t :top-p 0.37)
                     :data '(:generationConfig
                             (:temperature 0.2 :maxOutputTokens 100)))))
    (magent-sampling-gptel--apply-top-p-to-info info)
    (let ((config (plist-get (plist-get info :data) :generationConfig)))
      (should (= (plist-get config :topP) 0.37))
      (should (= (plist-get config :temperature) 0.2))
      (should (= (plist-get config :maxOutputTokens) 100)))))

(ert-deftest magent-test-llm-gptel-applies-effort-metadata-openai-responses ()
  "Test the gptel adapter maps effort to OpenAI Responses request params."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai-responses)
  (let ((backend (gptel-make-openai-responses "responses" :key "key"))
        captured-params)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-params gptel--request-params)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'gpt-5
        :stream t
        :metadata '(:effort xhigh)
        :callback #'ignore)))
    (should (equal captured-params '(:reasoning (:effort "xhigh")
                                    :include ["reasoning.encrypted_content"])))))

(ert-deftest magent-test-llm-gptel-applies-request-local-max-tokens ()
  "A sampling request binds max tokens without changing the global default."
  (require 'magent-sampling-gptel)
  (let ((backend (gptel-make-openai "max-tokens" :key "key"))
        (gptel-max-tokens nil)
        captured-value
        captured-local-p)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-value gptel-max-tokens
                       captured-local-p
                       (local-variable-p 'gptel-max-tokens))
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'gpt-4o-mini
        :stream t
        :metadata '(:max-tokens 32768)
        :callback #'ignore)))
    (should (= captured-value 32768))
    (should captured-local-p)
    (should-not gptel-max-tokens)))

(ert-deftest magent-test-llm-gptel-disables-deepseek-thinking ()
  "DeepSeek thinking disable maps exactly and suppresses reasoning effort."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai-extras)
  (let ((backend (gptel-make-deepseek "deepseek-test" :key "key"))
        (gptel--request-params '(:seed 7))
        captured-params)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-params gptel--request-params)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'deepseek-v4-flash
        :stream t
        :metadata '(:thinking disabled :effort xhigh)
        :callback #'ignore)))
    (should (equal (plist-get captured-params :thinking)
                   '(:type "disabled")))
    (should (= (plist-get captured-params :seed) 7))
    (should-not (plist-member captured-params :reasoning_effort))))

(ert-deftest magent-test-llm-gptel-enables-deepseek-thinking-with-effort ()
  "DeepSeek thinking enable composes with its chat reasoning effort."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai-extras)
  (let ((backend (gptel-make-deepseek "deepseek-effort-test" :key "key"))
        captured-params)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-params gptel--request-params)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'deepseek-v4-flash
        :stream t
        :metadata '(:thinking enabled :effort low)
        :callback #'ignore)))
    (should (equal (plist-get captured-params :thinking)
                   '(:type "enabled")))
    (should (equal (plist-get captured-params :reasoning_effort) "low"))))

(ert-deftest magent-test-llm-gptel-thinking-mode-fails-on-unknown-mapping ()
  "Explicit thinking fails before dispatch when no mapping is guaranteed."
  (require 'magent-sampling-gptel)
  (let* ((backend
          (gptel-make-openai
           "thinking-unsupported" :key "key"
           :models '((magent-thinking-model :capabilities (reasoning)))))
         dispatched)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (&rest _args) (setq dispatched t))))
      (should-error
       (magent-sampling-gptel-sample
        (magent-sampling-request-create
         :prompt '("hello")
         :system "sys"
         :backend backend
         :model 'magent-thinking-model
         :stream t
         :metadata '(:thinking disabled)
         :callback #'ignore))
       :type 'error))
    (should-not dispatched)))

(ert-deftest magent-test-llm-gptel-disabling-nonreasoning-model-is-noop ()
  "Disabling thinking on an explicitly nonreasoning model needs no mapping."
  (require 'magent-sampling-gptel)
  (let* ((backend
          (gptel-make-openai
           "thinking-noop" :key "key"
           :models '((magent-text-model :capabilities (tool)))))
         captured-params)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-params gptel--request-params)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok")))))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'magent-text-model
        :stream t
        :metadata '(:thinking disabled)
        :callback #'ignore)))
    (should-not captured-params)))

(ert-deftest magent-test-llm-gptel-downgrades-xhigh-for-openai-chat ()
  "Test OpenAI-compatible chat effort maps xhigh according to policy."
  (require 'magent-sampling-gptel)
  (let ((backend (gptel-make-openai
                  "chat"
                  :host "openai-compatible.local"
                  :key "key"))
        (magent-effort-unsupported-policy 'warn-and-downgrade)
        captured-params)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-params gptel--request-params)
                 (funcall (plist-get kwargs :callback)
                          t
                          (list :content "ok"))))
              ((symbol-function 'magent-log) #'ignore))
      (magent-sampling-gptel-sample
       (magent-sampling-request-create
        :prompt '("hello")
        :system "sys"
        :backend backend
        :model 'o3
        :stream t
        :metadata '(:effort xhigh)
        :callback #'ignore)))
    (should (equal captured-params '(:reasoning_effort "high")))))

(ert-deftest magent-test-prompt-read-is-file-backed ()
  "Test prompt resources are read from the configured directory on demand."
  (require 'magent-prompt)
  (let* ((directory (make-temp-file "magent-prompts-" t))
         (magent-prompt-directory directory)
         (file (expand-file-name "sample.org" directory)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "first {{value}} 100%\n"))
          (should (equal (magent-prompt-render
                          "sample.org" '((value . "pass")))
                         "first pass 100%"))
          (with-temp-file file
            (insert "second\n"))
          (should (equal (magent-prompt-read "sample.org") "second"))
          (should-error (magent-prompt-path "../outside.org")))
      (delete-directory directory t))))

(ert-deftest magent-test-prompt-manifest-covers-bundled-org-resources ()
  "Test every bundled Org prompt is declared once in the package manifest."
  (require 'magent-prompt)
  (let* ((manifest (magent-prompt-manifest))
         (actual
          (mapcar (lambda (file)
                    (file-relative-name file magent-prompt-directory))
                  (directory-files-recursively
                   magent-prompt-directory "\\.org\\'")))
         (sorted-manifest (sort (copy-sequence manifest) #'string<)))
    (should (= (length manifest)
               (length (delete-dups (copy-sequence manifest)))))
    (should (equal sorted-manifest (sort actual #'string<)))
    (should (member "internal/runtime-policy.org" manifest))
    (should (member "internal/project-instructions.org" manifest))))

(ert-deftest magent-test-project-instructions-follow-target-scope ()
  "Test AGENTS discovery walks root-to-target and ignores sibling scopes."
  (require 'magent-project-instructions)
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "magent-instructions-" t))))
         (target-dir (expand-file-name "src/nested" root))
         (sibling-dir (expand-file-name "docs" root))
         (target (expand-file-name "module.el" target-dir))
         (root-agents (expand-file-name "AGENTS.md" root))
         (nested-agents (expand-file-name "src/AGENTS.md" root))
         (sibling-agents (expand-file-name "AGENTS.md" sibling-dir))
         (magent-project-instructions-max-bytes 4096))
    (unwind-protect
        (progn
          (make-directory target-dir t)
          (make-directory sibling-dir t)
          (with-temp-file target (insert "code"))
          (with-temp-file root-agents (insert "Root rule."))
          (with-temp-file nested-agents (insert "Source rule."))
          (with-temp-file sibling-agents (insert "Docs-only rule."))
          (let* ((entries
                  (magent-project-instructions-discover
                   root (list :file-path target)))
                 (files (mapcar (lambda (entry)
                                  (file-relative-name
                                   (plist-get entry :file) root))
                                entries))
                 (message
                  (magent-project-instructions-system-message
                   root (list :file-path target))))
            (should (equal files '("AGENTS.md" "src/AGENTS.md")))
            (should (< (string-match "Root rule" message)
                       (string-match "Source rule" message)))
            (should-not (string-match-p "Docs-only rule" message))))
      (delete-directory root t))))

(ert-deftest magent-test-project-instructions-reject-symlink-escape ()
  "Test project instruction discovery ignores files resolving outside root."
  (require 'magent-project-instructions)
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "magent-instructions-" t))))
         (outside (make-temp-file "magent-outside-instructions-" t))
         (target-dir (expand-file-name "src" root))
         (target (expand-file-name "module.el" target-dir))
         (root-agents (expand-file-name "AGENTS.md" root))
         (outside-agents (expand-file-name "AGENTS.md" outside))
         (nested-link (expand-file-name "AGENTS.md" target-dir))
         (magent-project-instructions-max-bytes 4096))
    (unwind-protect
        (progn
          (make-directory target-dir t)
          (with-temp-file target (insert "code"))
          (with-temp-file root-agents (insert "Root rule."))
          (with-temp-file outside-agents (insert "Escaped rule."))
          (make-symbolic-link outside-agents nested-link)
          (let ((entries
                 (magent-project-instructions-discover
                  root (list :file-path target))))
            (should (= (length entries) 1))
            (should (equal (plist-get (car entries) :content) "Root rule."))))
      (delete-directory root t)
      (delete-directory outside t))))

(ert-deftest magent-test-project-instructions-respect-total-byte-limit ()
  "Test project instruction discovery enforces its aggregate byte budget."
  (require 'magent-project-instructions)
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "magent-instructions-" t))))
         (target-dir (expand-file-name "src" root))
         (target (expand-file-name "module.el" target-dir))
         (magent-project-instructions-max-bytes 3))
    (unwind-protect
        (progn
          (make-directory target-dir t)
          (with-temp-file target (insert "code"))
          (with-temp-file (expand-file-name "AGENTS.md" root)
            (insert "12345"))
          (with-temp-file (expand-file-name "AGENTS.md" target-dir)
            (insert "nested"))
          (let ((entries
                 (magent-project-instructions-discover
                  root (list :file-path target))))
            (should (= (length entries) 1))
            (should (equal (plist-get (car entries) :content) "123"))))
      (delete-directory root t))))

(ert-deftest magent-test-project-instructions-remain-json-safe-at-unicode-cutoff ()
  "Test decoded project instructions remain serializable at a byte cutoff."
  (require 'magent-project-instructions)
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "magent-instructions-" t))))
         (target (expand-file-name "module.el" root))
         ;; UTF-8 encodes this as six bytes, so four bytes cut the second
         ;; character after its leading byte.
         (magent-project-instructions-max-bytes 4))
    (unwind-protect
        (progn
          (with-temp-file target (insert "code"))
          (with-temp-file (expand-file-name "AGENTS.md" root)
            (insert "中文"))
          (let* ((entries
                  (magent-project-instructions-discover
                   root (list :file-path target)))
                 (content (plist-get (car entries) :content))
                 (message
                  (magent-project-instructions-system-message
                   root (list :file-path target))))
            (should (string-prefix-p "中" content))
            (should-not
             (seq-find (lambda (char)
                         (eq (char-charset char) 'eight-bit))
                       content))
            (should (stringp (json-serialize message)))))
      (delete-directory root t))))

(ert-deftest magent-test-project-instructions-canonicalize-symlinked-root ()
  "Test rendered instruction paths stay relative to a symlinked project root."
  (require 'magent-project-instructions)
  (let* ((real-root (file-name-as-directory
                     (file-truename (make-temp-file
                                     "magent-instructions-real-" t))))
         (link-parent (make-temp-file "magent-instructions-link-" t))
         (linked-root (expand-file-name "project" link-parent))
         (target (expand-file-name "module.el" real-root))
         (magent-project-instructions-max-bytes 4096))
    (unwind-protect
        (progn
          (with-temp-file target (insert "code"))
          (with-temp-file (expand-file-name "AGENTS.md" real-root)
            (insert "Root rule."))
          (make-symbolic-link real-root linked-root)
          (let ((message
                 (magent-project-instructions-system-message
                  linked-root (list :file-path target))))
            (should (string-match-p
                     (regexp-quote "** AGENTS.md (scope: ./)") message))
            (should-not (string-match-p "\\.\\./" message))))
      (delete-directory link-parent t)
      (delete-directory real-root t))))

(ert-deftest magent-test-default-system-prompt-uses-calibrated-contract ()
  "Test the default prompt stays dynamic and avoids stale host conventions."
  (require 'magent-prompt)
  (let ((prompt (magent-prompt-read "system.org")))
    (should (string-match-p "Match detail to the task" prompt))
    (should (string-match-p "capability resolver" prompt))
    (should (string-match-p "Do not claim.*succeeded" prompt))
    (should (string-match-p
             "intended tests were actually collected and exited successfully"
             prompt))
    (should (string-match-p "zero tests does not count as verification" prompt))
    (should (string-match-p
             "final diff, affected callers, and observable invariants" prompt))
    (should (string-match-p "remaining failed validation" prompt))
    (should (string-match-p
             "plain prose paragraph without a heading or bullet list" prompt))
    (should (string-match-p "do not go beyond 6 tool calls" prompt))
    (should (string-match-p
             "changes a requirement during execution" prompt))
    (should-not (string-match-p "fewer than 4 lines" prompt))
    (should-not (string-match-p "One word answers are best" prompt))
    (should-not (string-match-p "<system-reminder>" prompt))
    (should-not (string-match-p "Available Tools:" prompt))
    (should-not (string-match-p "Built-in Skill files" prompt))))

(ert-deftest magent-test-build-agent-prompt-defines-debugging-protocol ()
  "Test the build role adds causal verification and conditional delegation."
  (require 'magent-agent-builtins)
  (let ((prompt (magent-agent-info-prompt
                 (magent-agent-builtins--build))))
    (should (string-match-p "exact operation order" prompt))
    (should (string-match-p "potentially state-changing" prompt))
    (should (string-match-p "observable invariants" prompt))
    (should (string-match-p "causal checklist" prompt))
    (should (string-match-p "direct[[:space:]]+assertion" prompt))
    (should (string-match-p "prove it[[:space:]]+irrelevant" prompt))
    (should (string-match-p "arbitrary in-range sentinel" prompt))
    (should (string-match-p "every[[:space:]]+state derived" prompt))
    (should (string-match-p "compatibility oracle" prompt))
    (should (string-match-p "immediately after construction" prompt))
    (should (string-match-p "Spawn an explore agent when" prompt))
    (should (string-match-p "collected zero tests" prompt))))

(ert-deftest magent-test-builtin-agents-count ()
  "Test that all 7 built-in agents are created."
  (require 'magent-agent-builtins)
  (let ((agents (magent-agent-builtins-list)))
    (should (= (length agents) 7))
    (let ((names (mapcar #'magent-agent-info-name agents)))
      (should (member "build" names))
      (should (member "plan" names))
      (should (member "general" names))
      (should (member "explore" names))
      (should (member "compaction" names))
      (should (member "title" names))
      (should (member "summary" names)))))

(ert-deftest magent-test-builtin-agents-valid ()
  "Test that all built-in agents pass validation."
  (require 'magent-agent-builtins)
  (dolist (agent (magent-agent-builtins-list))
    (should (magent-agent-info-valid-p agent))
    (should (magent-agent-info-native agent))))

(ert-deftest magent-test-builtin-agents-live-eval-policy ()
  "Only interactive built-ins expose live eval, still subject to approval."
  (require 'magent-agent-builtins)
  (let ((agents (magent-agent-builtins-list)))
    (dolist (name '("build" "general"))
      (let ((agent (cl-find name agents
                            :key #'magent-agent-info-name
                            :test #'equal)))
        (should (eq (magent-permission-resolve
                     (magent-agent-info-permission agent)
                     'emacs_eval_live)
                    'ask))))
    (dolist (name '("plan" "explore" "compaction" "title" "summary"))
      (let ((agent (cl-find name agents
                            :key #'magent-agent-info-name
                            :test #'equal)))
        (should (eq (magent-permission-resolve
                     (magent-agent-info-permission agent)
                     'emacs_eval_live)
                    'deny))))))

;; ──────────────────────────────────────────────────────────────────────
;;; Agent file tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-agent-file-parse-mode ()
  "Test mode string parsing."
  (require 'magent-agent-file)
  (should (eq (magent-agent-file--parse-mode "primary") 'primary))
  (should (eq (magent-agent-file--parse-mode "subagent") 'subagent))
  (should (eq (magent-agent-file--parse-mode "all") 'all))
  (should (eq (magent-agent-file--parse-mode "PRIMARY") 'primary))
  (should-error (magent-agent-file--parse-mode "unknown")))

(ert-deftest magent-test-agent-file-load-from-temp ()
  "Test loading an agent from a temporary file."
  (require 'magent-agent-file)
  (let* ((magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--initialized t)
         (tmpfile (make-temp-file "test-agent-" nil ".md")))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "---\ndescription: Test agent\nmode: subagent\n---\nYou are a test agent."))
          (let ((agent (magent-agent-file-load tmpfile)))
            (should agent)
            (should (equal (magent-agent-info-description agent) "Test agent"))
            (should (eq (magent-agent-info-mode agent) 'subagent))
            (should (string-match-p "You are a test agent"
                                    (magent-agent-info-prompt agent)))
            (should-not (magent-agent-info-native agent))))
      (delete-file tmpfile))))

(ert-deftest magent-test-agent-file-save-roundtrip ()
  "Test saving and reloading an agent preserves fields."
  (require 'magent-agent-file)
  (let* ((magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--initialized t)
         (tmpdir (make-temp-file "agent-dir-" t)))
    (unwind-protect
        (let* ((agent (magent-agent-info-create
                       :name "roundtrip"
                       :description "Roundtrip test"
                       :mode 'subagent
                       :temperature 0.5
                       :effort 'xhigh
                       :thinking 'disabled
                       :prompt "System prompt here."))
               (filepath (magent-agent-file-save agent tmpdir)))
          (should (file-exists-p filepath))
          ;; Reload
          (let ((loaded (magent-agent-file-load filepath)))
            (should loaded)
            (should (equal (magent-agent-info-description loaded) "Roundtrip test"))
            (should (eq (magent-agent-info-mode loaded) 'subagent))
            (should (= (magent-agent-info-temperature loaded) 0.5))
            (should (eq (magent-agent-info-effort loaded) 'xhigh))
            (should (eq (magent-agent-info-thinking loaded) 'disabled))
            (should (string-match-p "System prompt here"
                                    (magent-agent-info-prompt loaded)))))
      (delete-directory tmpdir t))))

;; ──────────────────────────────────────────────────────────────────────
;;; Skills tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-skills-register-and-get ()
  "Test skill registration and retrieval."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (let ((skill (magent-skill-create
                  :name "test-skill"
                  :description "Test"
                  :type 'instruction
                  :prompt "Do things.")))
      (magent-skills-register skill)
      (should (magent-skills-get "test-skill"))
      (should (equal (magent-skill-name (magent-skills-get "test-skill"))
                     "test-skill")))))

(ert-deftest magent-test-skills-register-replaces ()
  "Test that registering a skill with same name replaces it."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create :name "s" :description "v1" :type 'instruction))
    (magent-skills-register
     (magent-skill-create :name "s" :description "v2" :type 'instruction))
    (should (= (length magent-skills--registry) 1))
    (should (equal (magent-skill-description (magent-skills-get "s")) "v2"))))

(ert-deftest magent-test-skills-unregister ()
  "Test skill unregistration."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create :name "to-remove" :type 'instruction))
    (should (magent-skills-get "to-remove"))
    (magent-skills-unregister "to-remove")
    (should (null (magent-skills-get "to-remove")))))

(ert-deftest magent-test-skills-list ()
  "Test listing registered skill names."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create :name "a" :type 'instruction))
    (magent-skills-register
     (magent-skill-create :name "b" :type 'instruction))
    (let ((names (magent-skills-list)))
      (should (= (length names) 2))
      (should (member "a" names))
      (should (member "b" names)))))

(ert-deftest magent-test-skills-registry-rejects-tool-type ()
  "Test executable tool-type skills cannot enter the registry."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create :name "inst1" :type 'instruction))
    (magent-skills-register
     (magent-skill-create :name "inst2" :type 'instruction))
    (should (= (length (magent-skills-list-by-type 'instruction)) 2))
    (should-error
     (magent-skills-register
      (magent-skill-create :name "tool1" :type 'tool)))
    (should-not (magent-skills-list-by-type 'tool))))

(ert-deftest magent-test-skills-descriptors-are-frontend-neutral ()
  "Descriptors expose instruction skills without requiring a default prompt."
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
        (magent-runtime--active-project-scope nil)
        (project-root (make-temp-file "magent-skill-project-" t)))
    (unwind-protect
        (progn
          (magent-skills-register
           (magent-skill-create
            :name "reviewer"
            :description "Review code."
            :type 'instruction))
          (magent-skills-register
           (magent-skill-create
            :name "project-only"
            :description "Needs a project."
            :type 'instruction
            :requires-project t))
          (let ((global
                 (magent-skills-list-descriptors 'global 'instruction))
                (project
                 (magent-skills-list-descriptors project-root 'instruction)))
            (should (equal (mapcar #'magent-skill-descriptor-name global)
                           '("reviewer")))
            (should
             (equal (mapcar #'magent-skill-descriptor-name project)
                    '("project-only" "reviewer")))
            (should (equal
                     (magent-skill-descriptor-description (car global))
                     "Review code."))))
      (delete-directory project-root t))))

(ert-deftest magent-test-skills-descriptors-retain-inactive-project-scopes ()
  "Project skill catalogs remain exact while another scope is active."
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
         (magent-runtime--active-project-scope nil)
         (project-a (file-truename
                     (directory-file-name
                      (make-temp-file "magent-skill-project-a-" t))))
         (project-b (file-truename
                     (directory-file-name
                      (make-temp-file "magent-skill-project-b-" t)))))
    (unwind-protect
        (progn
          (magent-skills-register
           (magent-skill-create
            :name "policy" :description "Global policy."
            :type 'instruction :source-layer 'user))
          (magent-skills-register
           (magent-skill-create
            :name "policy" :description "Project A policy."
            :type 'instruction :source-layer 'project
            :source-scope project-a))
          (magent-skills-register
           (magent-skill-create
            :name "policy" :description "Project B policy."
            :type 'instruction :source-layer 'project
            :source-scope project-b))
          (should
           (equal
            (magent-skill-descriptor-description
             (magent-skills-resolve-descriptor "policy" project-a))
            "Project A policy."))
          (should
           (equal
            (magent-skill-descriptor-description
             (magent-skills-resolve-descriptor "policy" project-b))
            "Project B policy."))
          (should
           (equal
            (magent-skill-descriptor-description
             (magent-skills-resolve-descriptor "policy" 'global))
            "Global policy.")))
      (delete-directory project-a t)
      (delete-directory project-b t))))

(ert-deftest magent-test-skills-clear ()
  "Test clearing all skills."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create :name "x" :type 'instruction))
    (magent-skills-clear)
    (should (null magent-skills--registry))))

(ert-deftest magent-test-skills-register-builtin ()
  "Test code-defined builtin skill registration and canonical tool examples."
  (require 'magent-skills)
  (require 'magent-tools)
  (let ((magent-skills--registry nil))
    (cl-letf (((symbol-function 'magent-log) #'ignore))
      (magent-skills--register-builtin))
    (should (null (magent-skills-get "emacs")))
    (let ((skill (magent-skills-get "skill-creator")))
      (should skill)
      (should (eq (magent-skill-type skill) 'instruction))
      (let ((prompt (magent-skill-prompt skill)))
        (should (string-match "tools: \\[\\([^]]+\\)\\]" prompt))
        (dolist (name (split-string (match-string 1 prompt)
                                    "[[:space:],]+" t))
          (should (magent-tools-catalog-entry name)))))))

(ert-deftest magent-test-skills-load-order-preserves-directory-precedence ()
  "Test later skill directories override earlier directories deterministically."
  (require 'magent-skills)
  (let* ((root (make-temp-file "magent-skill-order-" t))
         ;; Deliberately choose reverse-lexical directory names so a global
         ;; pathname sort would produce the wrong winner.
         (builtin-dir (expand-file-name "z-builtin" root))
         (user-dir (expand-file-name "y-user" root))
         (canonical-dir (expand-file-name "x-canonical" root))
         (directories (list builtin-dir user-dir canonical-dir))
         (magent-skills--registry nil)
         (magent-skills--builtin-dir builtin-dir)
         (magent-skill-directories (list user-dir canonical-dir)))
    (unwind-protect
        (progn
          (cl-loop for directory in directories
                   for description in '("builtin" "user" "canonical")
                   do
                   (let ((skill-dir (expand-file-name "same-skill" directory)))
                     (make-directory skill-dir t)
                     (with-temp-file (expand-file-name "SKILL.md" skill-dir)
                       (insert (format
                                "---\nname: same-skill\ndescription: %s\ntype: instruction\n---\n%s\n"
                                description description)))))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (magent-skills-load-all directories))
          (should (equal
                   (magent-skill-description
                    (magent-skills-get "same-skill"))
                   "canonical")))
      (delete-directory root t))))

(ert-deftest magent-test-skills-instruction-prompt-includes-source-directory ()
  "Test file-backed skill prompts expose their resource base directory."
  (require 'magent-skills)
  (let* ((directory (make-temp-file "magent-skill-source-" t))
         (skill-file (expand-file-name "SKILL.md" directory))
         (magent-skills--registry nil))
    (unwind-protect
        (progn
          (magent-skills-register
           (magent-skill-create
            :name "resource-skill"
            :description "Uses references"
            :type 'instruction
            :prompt "Read references/guide.md."
            :file-path skill-file
            :source-layer 'user))
          (let ((prompt (car (magent-skills-get-instruction-prompts
                              '("resource-skill")))))
            (should (string-match-p
                     (regexp-quote
                      (format "Skill directory: %s"
                              (file-name-as-directory directory)))
                     prompt))))
      (delete-directory directory t))))

(ert-deftest magent-test-skill-manager-parses-and-ranks-search-results ()
  "Finder keeps the most-installed skills and preserves install sources."
  (require 'magent-skill-manager)
  (let* ((magent-skill-search-limit 2)
         (response
          "{\"skills\":[{\"id\":\"one/a\",\"name\":\"a\",\"installs\":3,\"source\":\"one/repo\"},{\"id\":\"two/b\",\"name\":\"b\",\"installs\":20,\"source\":\"two/repo\"},{\"id\":\"three/c\",\"name\":\"c\",\"installs\":10,\"source\":\"three/repo\"}]}" )
         (results (magent-skill-manager--parse-search-response response)))
    (should (equal (mapcar #'magent-skill-candidate-name results)
                   '("b" "c")))
    (should (equal (magent-skill-candidate-source (car results))
                   "two/repo"))))

(ert-deftest magent-test-skill-manager-git-is-local-under-remote-cwd ()
  "Skill installation never sends its temporary checkout command to TRAMP."
  (require 'magent-skill-manager)
  (let ((default-directory "/ssh:test.invalid:/srv/project/")
        process-directory)
    (cl-letf (((symbol-function 'process-file)
               (lambda (&rest _args)
                 (setq process-directory default-directory)
                 0)))
      (should (equal (magent-skill-manager--call-git "--version") "")))
    (should-not (file-remote-p process-directory))))

(ert-deftest magent-test-skill-manager-preflight-rejects-tool-skills ()
  "External tool skills are rejected before installation writes anything."
  (require 'magent-skill-manager)
  (let ((directory (make-temp-file "magent-tool-skill-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" directory)
            (insert "---\nname: unsafe-tool\ndescription: Tool skill\ntype: tool\n---\nBody\n"))
          (should-error
           (magent-skill-manager--preflight-directory
            directory (list :source-kind 'local :source directory))
           :type 'user-error))
      (delete-directory directory t))))

(ert-deftest magent-test-skill-manager-preflight-rejects-symbolic-links ()
  "Preflight rejects links so installation cannot copy outside content."
  (require 'magent-skill-manager)
  (let ((directory (make-temp-file "magent-linked-source-" t))
        (outside (make-temp-file "magent-linked-file-")))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" directory)
            (insert "---\nname: linked-source\ndescription: Linked source\n---\nBody\n"))
          (make-symbolic-link outside (expand-file-name "outside" directory))
          (should-error
           (magent-skill-manager--preflight-directory
            directory (list :source-kind 'local :source directory))
           :type 'user-error))
      (delete-directory directory t)
      (delete-file outside))))

(ert-deftest magent-test-skill-manager-rejects-github-path-escape ()
  "A GitHub tree subdirectory cannot escape its temporary checkout."
  (require 'magent-skill-manager)
  (let ((checkout (make-temp-file "magent-checkout-" t)))
    (unwind-protect
        (should-error
         (magent-skill-manager--find-skill-directory
          checkout nil "../outside")
         :type 'user-error)
      (delete-directory checkout t))))

(ert-deftest magent-test-skill-manager-installs-local-copy-with-provenance ()
  "Local installs copy resources, write provenance, and reload skills."
  (require 'magent-skill-manager)
  (let* ((root (make-temp-file "magent-skill-root-" t))
         (source (make-temp-file "magent-skill-source-" t))
         (magent-skill-directories (list root))
         (reload-count 0))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" source)
            (insert "---\nname: copied-skill\ndescription: Copy me\n---\nUse references.\n"))
          (make-directory (expand-file-name "references" source))
          (with-temp-file (expand-file-name "references/guide.md" source)
            (insert "guide"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'magent-skills-reload)
                     (lambda () (cl-incf reload-count))))
            (magent-install-skill source))
          (let ((destination (expand-file-name "copied-skill" root)))
            (should (file-exists-p (expand-file-name "SKILL.md" destination)))
            (should (file-exists-p
                     (expand-file-name "references/guide.md" destination)))
            (should (file-exists-p
                     (expand-file-name ".magent-install.json" destination)))
            (should-not (file-symlink-p destination))
            (should (= reload-count 1))))
      (delete-directory root t)
      (delete-directory source t))))

(ert-deftest magent-test-skill-manager-rolls-back-when-reload-fails ()
  "A failed registry reload leaves no partially installed new skill."
  (require 'magent-skill-manager)
  (let* ((root (make-temp-file "magent-skill-rollback-root-" t))
         (source (make-temp-file "magent-skill-rollback-source-" t))
         (magent-skill-directories (list root))
         messages)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" source)
            (insert "---\nname: rollback-skill\ndescription: Roll back\n---\nBody\n"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'magent-skills-reload)
                     (lambda () (error "reload failed")))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (let ((error-data (should-error (magent-install-skill source))))
              (should (equal (error-message-string error-data)
                             "reload failed"))))
          (should (cl-some
                   (lambda (text)
                     (string-match-p "rollback reload failed" text))
                   messages))
          (should-not (file-exists-p
                       (expand-file-name "rollback-skill" root))))
      (delete-directory root t)
      (delete-directory source t))))

(ert-deftest magent-test-skill-manager-reinstalls-only-the-same-source ()
  "Managed same-source installs replace atomically; unmanaged collisions fail."
  (require 'magent-skill-manager)
  (let* ((root (make-temp-file "magent-skill-reinstall-root-" t))
         (source (make-temp-file "magent-skill-reinstall-source-" t))
         (other (make-temp-file "magent-skill-unmanaged-source-" t))
         (magent-skill-directories (list root))
         (reload-count 0))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" source)
            (insert "---\nname: reinstall-skill\ndescription: Reinstall\n---\nVersion one\n"))
          (with-temp-file (expand-file-name "SKILL.md" other)
            (insert "---\nname: unmanaged-skill\ndescription: Unmanaged\n---\nBody\n"))
          (make-directory (expand-file-name "unmanaged-skill" root))
          (with-temp-file (expand-file-name "unmanaged-skill/SKILL.md" root)
            (insert "---\nname: unmanaged-skill\ndescription: Existing\n---\nBody\n"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'magent-skills-reload)
                     (lambda () (cl-incf reload-count))))
            (magent-install-skill source)
            (with-temp-file (expand-file-name "SKILL.md" source)
              (insert "---\nname: reinstall-skill\ndescription: Reinstall\n---\nVersion two\n"))
            (magent-install-skill source)
            (should-error (magent-install-skill other) :type 'user-error))
          (should (= reload-count 2))
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "reinstall-skill/SKILL.md" root))
            (should (search-forward "Version two" nil t))))
      (delete-directory root t)
      (delete-directory source t)
      (delete-directory other t))))

(ert-deftest magent-test-skill-manager-delete-confirms-once-and-unlinks-symlink ()
  "Deletion asks once and never follows an unmanaged skill symlink."
  (require 'magent-skill-manager)
  (let* ((root (make-temp-file "magent-skill-delete-root-" t))
         (outside (make-temp-file "magent-skill-delete-target-" t))
         (link (expand-file-name "linked-skill" root))
         (magent-skill-directories (list root))
         (confirm-count 0)
         (reload-count 0))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" outside)
            (insert "---\nname: linked-skill\ndescription: Linked\n---\nBody\n"))
          (make-symbolic-link outside link)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "linked-skill"))
                    ((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (cl-incf confirm-count) t))
                    ((symbol-function 'magent-skills-reload)
                     (lambda () (cl-incf reload-count))))
            (magent-delete-skill))
          (should (= confirm-count 1))
          (should (= reload-count 1))
          (should-not (file-symlink-p link))
          (should (file-exists-p (expand-file-name "SKILL.md" outside))))
      (when (file-symlink-p link) (delete-file link))
      (delete-directory root t)
      (delete-directory outside t))))

(ert-deftest magent-test-bundled-commands-are-elisp-native ()
  "Test bundled workflow commands register without same-name skills."
  (require 'magent-action)
  (require 'magent-skills)
  (let ((magent-action--registry nil)
        (magent-skills--registry nil))
    (magent-test--load-builtin-skills-only)
    (magent-test--register-builtin-commands-only)
    (dolist (name magent-test--builtin-slash-command-names)
      (let ((command (magent-action-get name)))
        (should command)
        (should (eq (magent-action-spec-source-layer command) 'builtin))
        (should (functionp (magent-action-spec-workflow command)))
        (should-not (magent-skills-get name))))))

(ert-deftest magent-test-action-enabled-builtins-default-to-doctor ()
  "Doctor remains available by default."
  (should (equal (default-value 'magent-action-enabled-builtins)
                 '(doctor))))

(ert-deftest magent-test-action-builtins-respect-enabled-groups ()
  "The optional built-in group controls Doctor registration."
  (require 'magent-action-builtins)
  (let ((magent-action--registry nil))
    (magent-action-builtins-register nil)
    (should-not (magent-action-get "doctor" 'global))
    (dolist (name (append magent-test--builtin-control-command-names
                          magent-test--builtin-slash-command-names))
      (should (magent-action-get name 'global)))
    (magent-action-builtins-register '(doctor))
    (should (magent-action-get "doctor" 'global))))

(ert-deftest magent-test-authority-action-is-chat-only ()
  "Authority stays available in chat and cannot run from the M-x entry."
  (require 'magent-action-builtins)
  (let ((magent-action--registry nil))
    (magent-action-builtins-register '(doctor))
    (should (magent-action-parse "/authority" 'global))
    (should (equal (mapcar #'magent-action-spec-name
                           (magent-action-list 'global 'interactive))
                   '("doctor" "edit-buffer")))
    (cl-letf (((symbol-function 'magent-runtime-ensure-initialized) #'ignore)
              ((symbol-function 'magent-runtime-context-scope)
               (lambda () 'global))
              ((symbol-function 'magent-runtime-prepare-context) #'ignore)
              ((symbol-function 'magent-runtime-session-current)
               (lambda (&rest _)
                 (ert-fail "Chat-only Action reached interactive execution"))))
      (should (equal (should-error (magent-action-run "authority") :type 'error)
                     '(error "Unknown interactive Magent action: authority"))))))

(ert-deftest magent-test-action-enabled-builtins-refreshes-live-registry ()
  "Custom changes refresh Action discovery after runtime initialization."
  (require 'magent-action-builtins)
  (let ((original (default-value 'magent-action-enabled-builtins)))
    (unwind-protect
        (let ((magent--initialized t)
              (magent-action--registry nil)
              (magent-action-registry-changed-hook nil)
              (changes 0))
          (add-hook 'magent-action-registry-changed-hook
                    (lambda () (cl-incf changes)))
          (magent-action-builtins-register '(doctor))
          (setq changes 0)
          (customize-set-variable 'magent-action-enabled-builtins nil)
          (should (= changes 1))
          (should-not (magent-action-get "doctor" 'global))
          (customize-set-variable 'magent-action-enabled-builtins '(doctor))
          (should (= changes 2))
          (should (magent-action-get "doctor" 'global)))
      (set-default 'magent-action-enabled-builtins original))))

(ert-deftest magent-test-action-skills-lists-scope-without-provider ()
  "The core /skills workflow lists descriptors without submitting a turn."
  (require 'magent-action-skills)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (magent-skills--registry nil)
        (runtime-session
         (magent-runtime-session-create
          :id "session-1"
          :scope 'global
          :magent-session (magent-session-create)))
        completion)
    (magent-skills-register
     (magent-skill-create
      :name "reviewer"
      :description "Review code."
      :type 'instruction))
    (let ((magent-action--allow-core-registration t))
      (magent-action-skills-register))
    (cl-letf (((symbol-function 'magent-runtime-submit)
               (lambda (&rest _)
                 (error "/skills must not submit a provider turn")))
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore)
              ((symbol-function 'magent-action-session--save)
               #'ignore))
      (magent-test--without-action-step-ledger
        (magent-action-invoke
         "skills" runtime-session
         :on-complete
         (lambda (status result)
           (setq completion (list status result))))))
    (should (eq (car completion) 'completed))
    (should
     (equal
      (magent-execution-result-content-string (cadr completion))
      "Available skills:\n- reviewer: Review code."))))

(ert-deftest magent-test-action-register-requires-workflow-and-policy ()
  "Test command registration requires one Workflow and explicit policy."
  (require 'magent-action)
  (let ((magent-action--registry nil))
    (should-error (magent-action-register "missing"))
    (should-error
     (magent-action-register "missing-policy"
                              :workflow #'magent-test--empty-action-workflow))
    (should (magent-action-register
             "workflow" :session-policy 'current
             :workflow #'magent-test--empty-action-workflow))
    (should-error
     (magent-action-register
      "retired-owner" :session-policy 'current :workflow #'magent-test--empty-action-workflow :owner 'retired))))

(ert-deftest magent-test-action-register-validates-exposure-and-session-policy ()
  "Command exposure is orthogonal to registry identity and defaults to slash."
  (let ((magent-action--registry nil))
    (let ((slash (magent-action-register "slash" :session-policy 'current :workflow #'magent-test--empty-action-workflow))
          (both (magent-action-register
                 "both" :workflow #'magent-test--empty-action-workflow
                 :exposure '(slash interactive slash)
                 :session-policy 'isolated)))
      (should (equal (magent-action-spec-exposure slash) '(slash)))
      (should (eq (magent-action-spec-session-policy slash) 'current))
      (should (equal (magent-action-spec-exposure both)
                     '(slash interactive)))
      (should (eq (magent-action-get "both" nil 'interactive) both))
      (should (eq (magent-action-get "both") both))
      (should-not (magent-action-get "slash" nil 'interactive)))
    (should-error
     (magent-action-register "bad-exposure" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                              :exposure '(menu)))
    (should-error
     (magent-action-register "bad-policy" :workflow #'magent-test--empty-action-workflow
                              :session-policy 'temporary))))

(ert-deftest magent-test-action-registry-resolves-layered-overrides ()
  "Test command precedence and exact registration removal."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--sequence 0))
    (let ((builtin (magent-action-register
                    "demo" :description "builtin" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                    :source-layer 'builtin))
          (package (magent-action-register
                    "demo" :description "package" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                    :source-layer 'package))
          (user (magent-action-register
                 "demo" :description "user" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                 :source-layer 'user))
          (project (magent-action-register
                    "demo" :description "project" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                    :source-layer 'project)))
      (should (eq (magent-action-get "demo") project))
      (should (magent-action-unregister project))
      (should (eq (magent-action-get "demo") user))
      (should (magent-action-unregister user))
      (should (eq (magent-action-get "demo") package))
      (should (magent-action-unregister package))
      (should (eq (magent-action-get "demo") builtin)))))

(ert-deftest magent-test-action-register-replaces-one-layer-scope-slot ()
  "Test one name/layer/scope slot retains only its newest registration."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--sequence 0))
    (let ((old (magent-action-register
                "demo" :description "old" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                :source-layer 'project :source-scope "/tmp/project-a"))
          new other-scope)
      (setq new
            (magent-action-register
             "demo" :description "new" :session-policy 'current :workflow #'magent-test--empty-action-workflow
             :source-layer 'project :source-scope "/tmp/project-a"))
      (setq other-scope
            (magent-action-register
             "demo" :description "other" :session-policy 'current :workflow #'magent-test--empty-action-workflow
             :source-layer 'project :source-scope "/tmp/project-b"))
      (should (= (length magent-action--registry) 2))
      (should (eq (magent-action-get "demo" "/tmp/project-a") new))
      (should (eq (magent-action-get "demo" "/tmp/project-b") other-scope))
      (should-not (magent-action-unregister old))
      (should (magent-action-unregister new))
      (should-not (magent-action-get "demo" "/tmp/project-a")))))

(ert-deftest magent-test-action-remove-source-is-layer-and-scope-bounded ()
  "Test source removal preserves registrations outside its layer and scope."
  (require 'magent-action)
  (let ((magent-action--registry nil))
    (let ((global (magent-action-register
                   "global" :session-policy 'current :workflow #'magent-test--empty-action-workflow :source-layer 'user))
          (project-b
           (magent-action-register
            "project-b" :session-policy 'current :workflow #'magent-test--empty-action-workflow :source-layer 'project
            :source-scope "/tmp/project-b")))
      (magent-action-register
       "project-a" :session-policy 'current :workflow #'magent-test--empty-action-workflow :source-layer 'project
       :source-scope "/tmp/project-a")
      (should (= (magent-action-remove-source
                  'project "/tmp/project-a")
                 1))
      (should (eq (magent-action-get "global") global))
      (should (eq (magent-action-get "project-b" "/tmp/project-b")
                  project-b))
      (should-not (magent-action-get "project-a" "/tmp/project-a"))
      (should (= (magent-action-remove-source 'project) 1))
      (should (eq (magent-action-get "global") global))
      (should (= (magent-action-remove-source 'user 'global) 1))
      (should-not (magent-action-get "global")))))

(ert-deftest magent-test-action-registry-change-hook-tracks-mutations ()
  "Test frontend discovery hooks run for register and unregister."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action-registry-changed-hook nil)
        (changes 0))
    (add-hook 'magent-action-registry-changed-hook
              (lambda () (cl-incf changes)))
    (let ((registration
           (magent-action-register "demo" :session-policy 'current :workflow #'magent-test--empty-action-workflow)))
      (should (= changes 1))
      (should (magent-action-unregister registration))
      (should (= changes 2)))))

(ert-deftest magent-test-action-core-layer-is-reserved-by-precedence ()
  "Test project definitions cannot shadow the core session control."
  (require 'magent-action)
  (let ((magent-action--registry nil))
    (let ((core (let ((magent-action--allow-core-registration t))
                  (magent-action-register
                   "compact" :session-policy 'current :workflow #'magent-test--empty-action-workflow
                   :source-layer 'core))))
      (magent-action-register
       "compact" :session-policy 'current :workflow #'magent-test--empty-action-workflow :source-layer 'project)
      (should (eq (magent-action-get "compact") core))
      (should-error
       (magent-action-register
        "reserved" :session-policy 'current :workflow #'magent-test--empty-action-workflow :source-layer 'core)
       :type 'error)
      (should-error (magent-action-unregister core) :type 'error)
      (should-error (magent-action-remove-source 'core) :type 'error))))

(ert-deftest magent-test-action-answer-submits-structured-turn ()
  "Test terminal Answer Steps own one structured runtime submission."
  (require 'magent-action)
  (let* ((magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1" :scope 'global
           :magent-session (magent-session-create)))
         submitted completion)
    (magent-action-register
     "demo" :description "Demo"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (magent-workflow-answer
           "Answer" "Base prompt"
         :skills '("review")
         :agent 'review-agent
         :append-argument-p t))
     :source-layer 'package)
    (cl-letf (((symbol-function 'magent-runtime-submit)
               (lambda (session prompt &rest args)
                 (setq submitted (list session prompt args))
                 (funcall (plist-get args :on-complete)
                          'completed (magent-execution-result-completed "done"))
                 "submission-1")))
      (magent-action-invoke
       "demo" runtime-session
       :raw-input "/demo focus"
       :argument "focus"
       :request-context '(:file-path "/tmp/frontend.el"
                          :resource-paths ("/tmp/frontend.el"))
       :on-complete
       (lambda (status result) (setq completion (list status result)))))
    (should (eq (car submitted) runtime-session))
    (should (equal (cadr submitted)
                   "Base prompt\n\nAdditional instruction:\nfocus"))
    (let* ((args (nth 2 submitted))
           (context (plist-get args :context))
           (metadata (plist-get args :turn-metadata)))
      (should (equal (plist-get args :skills) '("review")))
      (should (eq (plist-get args :agent) 'review-agent))
      (should (equal (plist-get context :file-path) "/tmp/frontend.el"))
      (should (equal (plist-get context :resource-paths)
                     '("/tmp/frontend.el")))
      (should (eq (plist-get metadata :source) 'magent-action))
      (should (equal (plist-get metadata :action) "demo"))
      (should (equal (plist-get metadata :action-input) "/demo focus"))
      (should-not (plist-member metadata :workflow)))
    (should (eq (car completion) 'completed))
    (should (equal (magent-execution-result-content-string (cadr completion))
                   "done"))))

(ert-deftest magent-test-action-workflow-may-consume-argument ()
  "Test a Workflow can own argument expansion without duplicate text."
  (require 'magent-action)
  (let* ((magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1" :scope 'global
           :magent-session (magent-session-create)))
         submitted-prompt)
    (magent-action-register
     "demo" :description "Demo"
     :session-policy 'current
     :workflow
     (iter-lambda (invocation)
       (magent-workflow-answer
           "Answer"
           (format "Review target: %s"
                   (magent-action-invocation-argument invocation))))
     :source-layer 'package)
    (cl-letf (((symbol-function 'magent-runtime-submit)
               (lambda (_session prompt &rest args)
                 (setq submitted-prompt prompt)
                 (funcall (plist-get args :on-complete)
                          'completed (magent-execution-result-completed "done"))
                 "submission-1")))
      (magent-action-invoke "demo" runtime-session :argument "lisp/"))
    (should (equal submitted-prompt "Review target: lisp/"))))

(ert-deftest magent-test-action-process-step-returns-full-result ()
  "Test an argv process Step resumes with its complete result."
  (require 'magent-action)
  (let ((program (executable-find "printf")))
    (skip-unless program)
    (let ((magent-action--registry nil)
          (magent-action--active-invocations (make-hash-table :test #'eq))
          (runtime-session (magent-runtime-session-create :id "session-1"))
          captured
          completion)
      (magent-action-register
       "process"
       :session-policy 'current
       :workflow
       (iter-lambda (_invocation)
         (setq captured
               (magent-workflow-process
                   "Print value" (list program "%s" "hello")
                 :result 'full))
         "process completed"))
      (magent-test--without-action-step-ledger
        (magent-action-invoke
         "process" runtime-session
         :on-complete
         (lambda (status result) (setq completion (list status result))))
        (let ((deadline (+ (float-time) 3)))
          (while (and (null completion) (< (float-time) deadline))
            (accept-process-output nil 0.02))))
      (should (eq (car completion) 'completed))
      (should (magent-action-process-result-p captured))
      (should (equal (magent-action-process-result-argv captured)
                     (list program "%s" "hello")))
      (should (zerop (magent-action-process-result-exit-status captured)))
      (should (equal (magent-action-process-result-stdout captured) "hello"))
      (should (string-empty-p
               (magent-action-process-result-stderr captured)))
      (should-not (magent-action-process-result-timed-out-p captured)))))

(ert-deftest magent-test-action-process-step-rejects-remote-directory ()
  "Action argv Steps cannot become implicit remote process launchers."
  (require 'magent-action)
  (let ((default-directory "/ssh:test.invalid:/srv/project/"))
    (should-error
     (magent-action--make-process-step "Remote" '("true"))
     :type 'error)
    (should-error
     (magent-action--make-process-step
      "Remote" '("true") :directory default-directory)
     :type 'error)))

(ert-deftest magent-test-action-process-step-failure-is-recoverable ()
  "Test a failed process Step signals its typed condition in the Workflow."
  (require 'magent-action)
  (let ((program (executable-find "false")))
    (skip-unless program)
    (let ((magent-action--registry nil)
          (magent-action--active-invocations (make-hash-table :test #'eq))
          (runtime-session (magent-runtime-session-create :id "session-1"))
          condition
          completion)
      (magent-action-register
       "process-failure"
       :session-policy 'current
       :workflow
       (iter-lambda (_invocation)
         (condition-case err
             (magent-workflow-process
                 "Expected failure" (list program))
           (magent-action-process-error
            (setq condition err)
            "failure recovered"))))
      (magent-test--without-action-step-ledger
        (magent-action-invoke
         "process-failure" runtime-session
         :on-complete
         (lambda (status result) (setq completion (list status result))))
        (let ((deadline (+ (float-time) 3)))
          (while (and (null completion) (< (float-time) deadline))
            (accept-process-output nil 0.02))))
      (should (eq (car completion) 'completed))
      (should (eq (car condition) 'magent-action-process-error))
      (should (magent-action-process-result-p (nth 2 condition)))
      (should (= (magent-action-process-result-exit-status
                  (nth 2 condition))
                 1))
      (should (equal
               (magent-execution-result-content-string (cadr completion))
               "failure recovered")))))

(ert-deftest magent-test-action-process-step-start-error-is-typed ()
  "Test a process startup error remains useful and recoverable."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session (magent-runtime-session-create :id "session-1"))
        condition
        completion)
    (magent-action-register
     "process-start-error"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (condition-case err
           (magent-workflow-process
               "Missing executable"
               '("magent-test-executable-that-does-not-exist"))
         (magent-action-process-error
          (setq condition err)
          "start error recovered"))))
    (magent-test--without-action-step-ledger
      (magent-action-invoke
       "process-start-error" runtime-session
       :on-complete
       (lambda (status result) (setq completion (list status result)))))
    (should (eq (car completion) 'completed))
    (should (eq (car condition) 'magent-action-process-error))
    (should (eq (car (nth 2 condition)) 'file-missing))
    (should (string-match-p
             "magent-test-executable-that-does-not-exist"
             (error-message-string condition)))
    (should (equal
             (magent-execution-result-content-string (cadr completion))
             "start error recovered"))))

(ert-deftest magent-test-action-process-step-timeout-is-typed ()
  "Test process timeout kills the child and remains recoverable."
  (require 'magent-action)
  (let ((program (executable-find "sleep")))
    (skip-unless program)
    (let ((magent-action--registry nil)
          (magent-action--active-invocations (make-hash-table :test #'eq))
          (runtime-session (magent-runtime-session-create :id "session-1"))
          process-result
          completion)
      (magent-action-register
       "process-timeout"
       :session-policy 'current
       :workflow
       (iter-lambda (_invocation)
         (condition-case err
             (magent-workflow-process
                 "Expected timeout" (list program "1")
               :timeout 0.01)
           (magent-action-process-error
            (setq process-result (nth 2 err))
            "timeout recovered"))))
      (magent-test--without-action-step-ledger
        (magent-action-invoke
         "process-timeout" runtime-session
         :on-complete
         (lambda (status result) (setq completion (list status result))))
        (let ((deadline (+ (float-time) 3)))
          (while (and (null completion) (< (float-time) deadline))
            (accept-process-output nil 0.02))))
      (should (eq (car completion) 'completed))
      (should (magent-action-process-result-p process-result))
      (should (magent-action-process-result-timed-out-p process-result))
      (should (= (magent-action-process-result-exit-status process-result)
                 124))
      (should (equal
               (magent-execution-result-content-string (cadr completion))
               "timeout recovered")))))

(ert-deftest magent-test-action-callback-step-failure-is-typed ()
  "Test a callback failure resumes as its typed Workflow condition."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session (magent-runtime-session-create :id "session-1"))
        condition
        completion)
    (magent-action-register
     "callback-failure"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (condition-case err
           (magent-workflow-callback
               "Fail callback"
               (lambda (_done) (error "callback exploded")))
         (magent-action-callback-error
          (setq condition err)
          "callback recovered"))))
    (magent-test--without-action-step-ledger
      (magent-action-invoke
       "callback-failure" runtime-session
       :on-complete
       (lambda (status result) (setq completion (list status result)))))
    (should (eq (car completion) 'completed))
    (should (eq (car condition) 'magent-action-callback-error))
    (should (eq (car (nth 2 condition)) 'error))
    (should (string-match-p "callback exploded"
                            (error-message-string condition)))
    (should (equal
             (magent-execution-result-content-string (cadr completion))
             "callback recovered"))))

(ert-deftest magent-test-action-workflow-rejects-non-iterator-result ()
  "Test an invalid Workflow result fails before runtime submission."
  (require 'magent-action)
  (let* ((magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1" :scope 'global
           :magent-session (magent-session-create)))
         submitted completion)
    (magent-action-register
     "demo" :description "Demo"
     :session-policy 'current
     :workflow (lambda (_invocation) "invalid")
     :source-layer 'package)
    (cl-letf (((symbol-function 'magent-runtime-submit)
               (lambda (&rest _args) (setq submitted t))))
      (magent-action-invoke
       "demo" runtime-session
       :on-complete
       (lambda (status result) (setq completion (list status result)))))
    (should-not submitted)
    (should (eq (car completion) 'failed))
    (should (string-match-p
             "did not return an iterator"
             (magent-execution-result-content-string (cadr completion))))))

(ert-deftest magent-test-action-agent-step-validates-structured-fields ()
  "Test malformed structured Step fields fail before submission ownership."
  (require 'magent-action)
  (let ((valid-buffer (generate-new-buffer " *magent-turn-validation*")))
    (unwind-protect
        (progn
          (should-error
           (apply #'magent-action--make-agent-step
                  '("Demo" "Prompt" :context (:file-path "/tmp/example.el"))))
          (dolist (buffers
                   (list '(("[" :regexp t))
                         (list (list valid-buffer :unknown t))))
            (let* ((step (magent-action--make-agent-step
                          "Demo" "Prompt" :buffers buffers))
                   (invocation
                    (magent-action-invocation-create
                     :id "validation"
                     :spec (magent-action-spec-create :name "validation")
                     :runtime-session
                     (magent-runtime-session-create
                      :id "validation" :scope 'global))))
              (should-error
               (magent-action--resolve-step-buffers step invocation)))))
      (kill-buffer valid-buffer))))

(ert-deftest magent-test-action-buffer-patterns-use-popwin-semantics ()
  "Test mode, regexp, predicate, exact matching, scope, and deduplication."
  (require 'magent-action)
  (let* ((project-a (make-temp-file "magent-buffer-project-a-" t))
         (project-b (make-temp-file "magent-buffer-project-b-" t))
         (buffer-a (generate-new-buffer " *magent-pattern-one*"))
         (buffer-b (generate-new-buffer " *magent-pattern-two*"))
         (buffer-other (generate-new-buffer " *magent-pattern-other*"))
         (runtime-session
          (magent-runtime-session-create :id "session-1" :scope project-a))
         (spec (magent-action-spec-create :name "buffers"))
         (invocation
          (magent-action-invocation-create
           :id "invocation-1" :spec spec :runtime-session runtime-session)))
    (unwind-protect
        (progn
          (dolist (buffer (list buffer-a buffer-b))
            (with-current-buffer buffer
              (setq default-directory (file-name-as-directory project-a)
                    major-mode 'magent-test-context-mode)))
          (with-current-buffer buffer-other
            (setq default-directory (file-name-as-directory project-b)
                  major-mode 'magent-test-context-mode))
          (cl-letf (((symbol-function 'magent-test-context-buffer-p)
                     (lambda (buffer)
                       (string-match-p "two" (buffer-name buffer)))))
            (let* ((step
                    (magent-action--make-agent-step
                     "Inspect" "Inspect"
                     :buffers
                     '(magent-test-context-mode
                       ("^ \\*magent-pattern-" :regexp t)
                       (magent-test-context-buffer-p :predicate t))))
                   (matches
                    (magent-action--resolve-step-buffers step invocation)))
              (should (= (length matches) 2))
              (should (memq buffer-a matches))
              (should (memq buffer-b matches))
              (should-not (memq buffer-other matches))))
          ;; Exact selections are intentional and therefore global by default.
          (let ((matches
                 (magent-action--matching-buffers
                  (magent-action--normalize-buffer-config buffer-other)
                  invocation)))
            (should (equal matches (list buffer-other))))
          ;; Exact selections can opt back into project isolation.
          (should-not
           (magent-action--matching-buffers
            (magent-action--normalize-buffer-config
             (list buffer-other :project-only-p t))
            invocation)))
      (mapc (lambda (buffer)
              (when (buffer-live-p buffer) (kill-buffer buffer)))
            (list buffer-a buffer-b buffer-other))
      (delete-directory project-a t)
      (delete-directory project-b t))))

(ert-deftest magent-test-action-buffer-patterns-distinguish-required-optional ()
  "Test required patterns fail while optional patterns log and continue."
  (require 'magent-action)
  (let* ((runtime-session
          (magent-runtime-session-create :id "session-1" :scope 'global))
         (spec (magent-action-spec-create :name "buffers"))
         (invocation
          (magent-action-invocation-create
           :id "invocation-1" :spec spec :runtime-session runtime-session))
         logged)
    (should-error
     (magent-action--resolve-step-buffers
      (magent-action--make-agent-step
       "Inspect" "Inspect" :buffers '("*magent-missing-required*"))
      invocation)
     :type 'user-error)
    (cl-letf (((symbol-function 'magent-log)
               (lambda (format-string &rest args)
                 (setq logged (apply #'format format-string args)))))
      (should-not
       (magent-action--resolve-step-buffers
        (magent-action--make-agent-step
         "Inspect" "Inspect"
         :buffers '(("*magent-missing-optional*" :required-p nil)))
        invocation)))
    (should (string-match-p "optional buffer pattern" logged))))

(ert-deftest magent-test-action-buffer-snapshot-honors-region-and-budget ()
  "Test snapshots use active regions, drop properties, and truncate at point."
  (require 'magent-action)
  (let ((buffer (generate-new-buffer " *magent-snapshot*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "0123456789abcdefghij")
          (add-text-properties 1 21 '(face bold secret-property t))
          (setq transient-mark-mode t)
          (goto-char 6)
          (set-mark 12)
          (activate-mark)
          (let* ((snapshot (magent-action--buffer-resource-block buffer 4))
                 (block (car snapshot))
                 (resource (alist-get 'resource block))
                 (text (alist-get 'text resource)))
            (should (= (cdr snapshot) 4))
            (should (string-match-p "Selection: active-region" text))
            (should (string-match-p "original 6 characters" text))
            (should (string-match-p "Content:\n5678" text))
            (should-not (text-property-any 0 (length text)
                                           'secret-property t text)))
          (deactivate-mark)
          (widen)
          (narrow-to-region 3 19)
          (goto-char 10)
          (let* ((snapshot (magent-action--buffer-resource-block buffer 6))
                 (resource (alist-get 'resource (car snapshot)))
                 (text (alist-get 'text resource)))
            (should (= (cdr snapshot) 6))
            (should (string-match-p "Selection: accessible-buffer" text))
            (should (string-match-p "Narrowed: true" text))
            (should (string-match-p "omitted [0-9]+ before" text))
            (should (string-match-p "omitted [0-9]+ before and [0-9]+ after"
                                    text))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest magent-test-action-buffer-context-shares-declaration-budget ()
  "Test command buffer resources share the configured total budget in order."
  (require 'magent-action)
  (let ((first (generate-new-buffer " *magent-budget-first*"))
        (second (generate-new-buffer " *magent-budget-second*"))
        (magent-action-buffer-context-max-chars 5))
    (unwind-protect
        (progn
          (with-current-buffer first (insert "abcdefghij"))
          (with-current-buffer second (insert "klmnopqrst"))
          (let* ((blocks
                  (magent-action--buffer-resource-blocks
                   (list first second)))
                 (first-text
                  (alist-get 'text (alist-get 'resource (nth 0 blocks))))
                 (second-text
                  (alist-get 'text (alist-get 'resource (nth 1 blocks)))))
            (should (string-match-p "retained bounds 6..11" first-text))
            (should (string-match-p "retained bounds 11..11" second-text))))
      (mapc (lambda (buffer)
              (when (buffer-live-p buffer) (kill-buffer buffer)))
            (list first second)))))

(ert-deftest magent-test-action-callback-progresses-and-completes ()
  "Test an asynchronous callback Step owns invocation completion."
  (require 'magent-action)
  (let* ((magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session (magent-runtime-session-create :id "session-1"))
         invocation done events completion)
    (magent-action-register
     "async"
     :session-policy 'current
     :workflow
     (iter-lambda (value)
       (setq invocation value)
       (magent-action-progress value "phase one" :phase-id "one")
       (magent-workflow-callback
           "Wait" (lambda (callback) (setq done callback) #'ignore))))
    (magent-test--without-action-step-ledger
      (magent-action-invoke
       "async" runtime-session
       :observer (lambda (event) (push event events))
       :on-complete
       (lambda (status result) (setq completion (list status result))))
      (should (eq (magent-action-invocation-status invocation) 'active))
      (let ((progress
             (cl-find 'action-progress events
                      :key (lambda (e) (plist-get e :type)))))
        (should progress)
        (should (equal (plist-get progress :phase-id) "one")))
      (funcall done 'completed "finished"))
    (should (eq (car completion) 'completed))
    (should (equal (magent-execution-result-content-string (cadr completion))
                   "finished"))
    (funcall done 'completed "again")
    (should (equal (magent-execution-result-content-string (cadr completion))
                   "finished"))))

(ert-deftest magent-test-action-workflow-rejects-non-string-return ()
  "A Workflow may return only a string or nil."
  (require 'magent-action)
  (let* ((spec (magent-action-spec-create :name "strict-result"))
         (invocation
          (magent-action-invocation-create :id "strict-result" :spec spec))
         completion)
    (setf (magent-action-invocation-completion-function invocation)
          (lambda (status result) (setq completion (list status result))))
    (magent-action--start-workflow invocation (iter-lambda (_value) 42))
    (should (eq (car completion) 'failed))
    (should (string-match-p
             "invalid result: 42"
             (magent-execution-result-content-string (cadr completion))))))

(ert-deftest magent-test-action-agent-steps-support-sequential-workflows ()
  "Test a Workflow resumes into its following agent Step."
  (require 'magent-action)
  (let* ((magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session (magent-runtime-session-create :id "session-1"))
         submitted)
    (magent-action-register
     "workflow"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (magent-workflow-agent-turn "First" "first")
       (magent-workflow-answer "Second" "second")))
    (magent-test--without-action-step-ledger
      (cl-letf (((symbol-function 'magent-runtime-submit)
                 (lambda (_session prompt &rest args)
                   (push prompt submitted)
                   (when (equal prompt "first")
                     (funcall (plist-get args :on-complete)
                              'completed
                              (magent-execution-result-completed "first result")))
                   prompt)))
        (magent-action-invoke "workflow" runtime-session)))
    (should (equal (nreverse submitted) '("first" "second")))
    (should (gethash runtime-session magent-action--active-invocations))))

(ert-deftest magent-test-action-agent-step-merges-explicit-request-context ()
  "Agent Steps merge context and forward request-local sampling controls."
  (require 'magent-action)
  (let* ((runtime-session (magent-runtime-session-create :id "session-1"))
         (invocation
          (magent-action-invocation-create
           :id "invocation-1"
           :spec (magent-action-spec-create :name "workflow")
           :runtime-session runtime-session
           :request-context '(:file-path "/tmp/frontend.el"
                              :features (frontend))))
         submitted-args)
    (cl-letf (((symbol-function 'magent-runtime-submit)
               (lambda (_session _prompt &rest args)
                 (setq submitted-args args)
                 "submission-1")))
      (magent-action--start-agent-step
       invocation
       (magent-action--make-agent-step
        "Step" "step"
        :max-tokens 32768
        :effort 'low
        :thinking 'disabled
        :request-context '(:features (workflow) :workflow-step review))
       #'ignore))
    (let ((submitted-context (plist-get submitted-args :context))
          (metadata (plist-get submitted-args :turn-metadata)))
      (should (equal (plist-get submitted-context :features) '(workflow)))
      (should (eq (plist-get submitted-context :workflow-step) 'review))
      (should (equal (plist-get submitted-context :file-path)
                   "/tmp/frontend.el"))
      (should (eq (plist-get submitted-args :effort) 'low))
      (should (eq (plist-get submitted-args :thinking) 'disabled))
      (should (= (plist-get submitted-args :max-tokens) 32768))
      (should (= (plist-get metadata :max-tokens) 32768))
      (should (eq (plist-get metadata :effort) 'low))
      (should (eq (plist-get metadata :thinking) 'disabled)))
    (should-error
     (magent-action--make-agent-step
      "Step" "step" :context '(:features (ambiguous))))
    (should-error
     (magent-action--make-agent-step "Step" "step" :thinking 'maybe))
    (should-error
     (magent-action--make-agent-step "Step" "step" :effort 'impossible))
    (should-error
     (magent-action--make-agent-step "Step" "step" :max-tokens 0))))

(ert-deftest magent-test-action-workflow-fails-closed-after-callback-error ()
  "Test Workflow code that fails after a callback cannot strand invocation."
  (require 'magent-action)
  (let* ((magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session (magent-runtime-session-create :id "session-1"))
         completion)
    (magent-action-register
     "workflow"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (magent-workflow-callback
           "Callback"
           (lambda (done) (funcall done 'completed "done") nil))
       (error "broken step")))
    (magent-test--without-action-step-ledger
      (magent-action-invoke
       "workflow" runtime-session
       :on-complete (lambda (status result)
                      (setq completion (list status result)))))
    (should (eq (car completion) 'failed))
    (should (string-match-p
             "broken step"
             (magent-execution-result-content-string (cadr completion))))))

(ert-deftest magent-test-action-stale-finish-preserves-new-session-owner ()
  "Test stale completion cannot remove a newer invocation for one session."
  (require 'magent-action)
  (let* ((magent-action--active-invocations (make-hash-table :test #'eq))
         (runtime-session (magent-runtime-session-create :id "session-1"))
         (spec (magent-action-spec-create :name "demo"))
         (stale (magent-action-invocation-create
                 :id "old" :spec spec :runtime-session runtime-session))
         (current (magent-action-invocation-create
                   :id "new" :spec spec :runtime-session runtime-session)))
    (puthash runtime-session current magent-action--active-invocations)
    (should (magent-action--finish-completed stale nil))
    (should (eq (gethash runtime-session magent-action--active-invocations)
                current))))

(ert-deftest magent-test-action-workflow-nil-return-completes ()
  "Test an empty Workflow completes without an assistant response."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session
         (magent-runtime-session-create
          :id "session-1" :scope 'global
          :magent-session (magent-session-create)))
        completion)
    (magent-action-register "broken" :session-policy 'current :workflow #'magent-test--empty-action-workflow)
    (magent-action-invoke
     "broken" runtime-session
     :on-complete (lambda (status result)
                    (setq completion (list status result))))
    (should (eq (car completion) 'completed))
    (should (string-empty-p
             (magent-execution-result-content-string (cadr completion))))))

(ert-deftest magent-test-action-callback-start-error-fails-invocation ()
  "Test a callback starter error fails and releases its invocation."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session (magent-runtime-session-create :id "session-1"))
        completion
        (completion-count 0)
        order)
    (magent-action-register
     "broken-callback"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (magent-workflow-callback
           "Broken" (lambda (_done) (error "starter exploded")))))
    (magent-test--without-action-step-ledger
      (magent-action-invoke
       "broken-callback" runtime-session
       :on-complete
       (lambda (status result)
         (cl-incf completion-count)
         (setq completion (list status result))
         (push 'completion order))))
    (should (= completion-count 1))
    (should (eq (car completion) 'failed))
    (should (string-match-p
             "starter exploded"
             (magent-execution-result-content-string (cadr completion))))
    (should-not (gethash runtime-session
                         magent-action--active-invocations))
    (should (equal order '(completion)))))

(ert-deftest magent-test-action-finalization-error-is-terminal-failure ()
  "A persistence failure is reported instead of publishing false success."
  (require 'magent-action)
  (let* ((spec
          (magent-action-spec-create
           :name "demo"
           :session-policy 'current
           :workflow #'magent-test--empty-action-workflow))
         (invocation
          (magent-action-invocation-create
           :id "invocation-1"
           :spec spec
           :status 'active))
         completion)
    (setf (magent-action-invocation-completion-function invocation)
          (lambda (status result)
            (setq completion (list status result))))
    (cl-letf (((symbol-function
                'magent-action-session-finalize-workflow-turn)
               (lambda (&rest _)
                 (error "disk unavailable"))))
      (magent-action--finish-completed invocation nil))
    (should (eq (magent-action-invocation-status invocation) 'failed))
    (should (eq (car completion) 'failed))
    (let ((result (cadr completion)))
      (should (eq (plist-get (magent-execution-result-metadata result)
                             :status)
                  'finalization-error))
      (should (string-match-p
               "disk unavailable"
               (magent-execution-result-content-string result))))))

(ert-deftest magent-test-action-validates-elisp-and-step-tool-requirements ()
  "Test Elisp requirements and Step tools fail before model work."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (global-session (magent-runtime-session-create :id "global" :scope 'global))
        (project-session
         (magent-runtime-session-create
          :id "project" :scope "/tmp/project"
          :magent-session
          (magent-session-create
           :agent (magent-agent-info-create :name "build"))))
        workflow-ran
        global-completion
        tool-completion)
    (magent-action-register
     "missing-feature"
     :session-policy 'current
     :workflow (iter-lambda (_invocation) (setq workflow-ran t))
     :requires 'magent-test-feature-that-does-not-exist)
    (magent-action-invoke
     "missing-feature" global-session
     :on-complete (lambda (status result)
                    (setq global-completion (list status result))))
    (should-not workflow-ran)
    (should (eq (car global-completion) 'failed))
    (should (string-match-p
             "requires unavailable feature"
             (magent-execution-result-content-string (cadr global-completion))))
    (magent-action-register
     "needs-tools"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (magent-workflow-agent-turn
           "Needs tools" "Use tools"
         :tools '(read_file bash))))
    (magent-test--without-action-step-ledger
      (cl-letf (((symbol-function
                  'magent-tools-get-gptel-tools-for-permission)
                 (lambda (_permission _tool-names)
                   (list
                    (plist-get
                     (magent-tools-catalog-entry 'read_file)
                     :tool)))))
        (magent-action-invoke
         "needs-tools" project-session
         :on-complete (lambda (status result)
                        (setq tool-completion (list status result))))))
    (should (eq (car tool-completion) 'failed))
    (should (string-match-p
             "tools unavailable to agent build: bash"
             (magent-execution-result-content-string (cadr tool-completion))))))

(ert-deftest magent-test-action-cancel-cleans-up-current-step-once ()
  "Test session cancellation invokes current Step cleanup once."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session (magent-runtime-session-create :id "session-1"))
        invocation (cleanup 0) completion)
    (magent-action-register
     "wait"
     :session-policy 'current
     :workflow
     (iter-lambda (value)
       (setq invocation value)
       (magent-workflow-callback
           "Wait" (lambda (_done) (lambda () (cl-incf cleanup))))))
    (magent-test--without-action-step-ledger
      (magent-action-invoke
       "wait" runtime-session
       :on-complete (lambda (status _result) (setq completion status)))
      (should (magent-action-cancel-session runtime-session))
      (should-not (magent-action-cancel-session runtime-session)))
    (should (= cleanup 1))
    (should (eq completion 'cancelled))
    (should (eq (magent-action-invocation-status invocation) 'cancelled))))

(ert-deftest magent-test-action-cancel-survives-reentrant-step-completion ()
  "Test synchronous Step completion still reports command cancellation."
  (require 'magent-action)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session (magent-runtime-session-create :id "session-1"))
        invocation done
        (cleanups 0))
    (magent-action-register
     "wait"
     :session-policy 'current
     :workflow
     (iter-lambda (value)
       (setq invocation value)
       (magent-workflow-callback
           "Wait"
           (lambda (callback)
             (setq done callback)
             (lambda ()
               (cl-incf cleanups)
               (funcall done 'cancelled "reentrant"))))))
    (magent-test--without-action-step-ledger
      (magent-action-invoke "wait" runtime-session)
      (should (magent-action-cancel-session runtime-session)))
    (should (= cleanups 1))
    (should (eq (magent-action-invocation-status invocation) 'cancelled))))

(ert-deftest magent-test-skill-reload-restores-builtin-skill ()
  "Test skill reload restores code-defined built-ins even from an empty registry."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (cl-letf (((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-skills-load-all)
               (lambda (&optional _directories) 0)))
      (magent-skills-reload))
    (let ((skill (magent-skills-get "skill-creator")))
      (should skill)
      (should (eq (magent-skill-type skill) 'instruction)))))

(ert-deftest magent-test-skills-reload-restores-active-project-skill ()
  "Test skill reload restores the active project's local skills."
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
         (magent-skill-directories nil)
         (project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (skill-dir (expand-file-name ".magent/skills/project-skill" project-root))
         (skill-file (expand-file-name "SKILL.md" skill-dir))
         (magent-runtime--active-project-scope project-root))
    (unwind-protect
        (progn
          (make-directory skill-dir t)
          (with-temp-file skill-file
            (insert "---\n"
                    "name: project-skill\n"
                    "description: First description\n"
                    "type: instruction\n"
                    "---\n"
                    "Use for project tasks.\n"))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (magent-skills-load-project-scope project-root))
          (should (equal (magent-skill-description
                          (magent-skills-get "project-skill"))
                         "First description"))
          (with-temp-file skill-file
            (insert "---\n"
                    "name: project-skill\n"
                    "description: Updated description\n"
                    "type: instruction\n"
                    "---\n"
                    "Use for project tasks.\n"))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (magent-skills-reload))
          (should (equal (magent-skill-description
                          (magent-skills-get "project-skill"))
                         "Updated description")))
      (delete-directory project-root t))))

(ert-deftest magent-test-skills-empty-project-scope-skips-static-fallback ()
  "Test a missing project skill directory does not reload static skills."
  (require 'magent-skills)
  (let ((project-root (make-temp-file "magent-project-" t))
        called)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-skills-load-all)
                   (lambda (&optional directories)
                     (setq called directories)
                     1)))
          (should (= (magent-skills-load-project-scope project-root) 0))
          (should-not called))
      (delete-directory project-root t))))

(ert-deftest magent-test-reload-skills-prepares-project-context ()
  "Test interactive skill reload restores project-local skills on first use."
  (require 'magent-skills)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (skill-dir (expand-file-name ".magent/skills/project-skill" project-root))
         (skill-file (expand-file-name "SKILL.md" skill-dir))
         (magent--initialized nil)
         (magent-runtime--active-project-scope nil)
         (magent--current-session nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized nil)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory skill-dir t)
          (with-temp-file skill-file
            (insert "---\n"
                    "name: project-skill\n"
                    "description: Project-only helper\n"
                    "type: instruction\n"
                    "---\n"
                    "Use for project tasks.\n"))
          (with-temp-buffer
            (setq default-directory project-root)
            (cl-letf (((symbol-function 'magent-project-root)
                       (lambda (&optional directory no-fallback)
                         (ignore directory no-fallback)
                         project-root))
                      ((symbol-function 'magent-log) #'ignore))
              (magent-reload-skills)))
          (should (equal (magent-runtime-active-project-scope) project-root))
          (should (equal (magent-skill-description
                          (magent-skills-get "project-skill"))
                         "Project-only helper")))
      (delete-directory project-root t))))

(ert-deftest magent-test-skills-get-instruction-prompts ()
  "Test collecting instruction-type skill prompts."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create :name "s1" :type 'instruction :prompt "Prompt 1"))
    (magent-skills-register
     (magent-skill-create :name "s3" :type 'instruction :prompt "Prompt 3"))
    ;; Get all instruction prompts
    (let ((prompts (magent-skills-get-instruction-prompts)))
      (should (= (length prompts) 2))
      (should (cl-every (lambda (p) (string-match-p "## Skill:" p)) prompts)))
    ;; Get specific skill prompt
    (let ((prompts (magent-skills-get-instruction-prompts '("s1"))))
      (should (= (length prompts) 1))
      (should (string-match-p "s1" (car prompts))))))

;; ──────────────────────────────────────────────────────────────────────
;;; Capability tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-capabilities-register-and-get ()
  "Test capability registration and retrieval."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (let ((capability (magent-capability-create
                       :name "runtime"
                       :description "Inspect runtime"
                       :skills '("emacs-runtime-inspection"))))
      (magent-capability-register capability)
      (should (magent-capability-get "runtime"))
      (should (equal (magent-capability-name
                      (magent-capability-get "runtime"))
                     "runtime")))))

(ert-deftest magent-test-capability-resolve-activates-matching-skill ()
  "Test context-aware capability resolution."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :description "Org structure edits"
      :skills '("org-structure-workflow")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("heading")
      :disclosure 'active))
    (let* ((resolution (magent-capability-resolve
                        "Please reorganize this heading"
                        '(:major-mode org-mode :features (org))
                        nil (magent-test--all-tool-names)))
           (active (magent-capability-resolution-active-capabilities resolution)))
      (should (= (length active) 1))
      (should (equal (magent-capability-resolution-skill-names resolution)
                     '("org-structure-workflow")))
      (should (equal (magent-capability-name
                      (magent-capability-match-capability (car active)))
                     "org-structure")))))

(ert-deftest magent-test-capability-parse-context-prompt-derives-fields ()
  "Test prompt context parsing derives normalized resolver fields."
  (require 'magent-capability)
  (let ((context (magent-capability--parse-context-prompt
                  "[Context: buffer=\"notes.org\" file=\"/tmp/notes.org\" mode=org-mode modified=true region=1-4]")))
    (should (equal (plist-get context :buffer-name) "notes.org"))
    (should (equal (plist-get context :file-path) "/tmp/notes.org"))
    (should (equal (plist-get context :file-extension) "org"))
    (should (eq (plist-get context :major-mode) 'org-mode))
    (should (memq 'org-mode (plist-get context :major-mode-family)))
    (should (eq (plist-get context :buffer-modified-p) t))
    (should (eq (plist-get context :region-active) t))))

(ert-deftest magent-test-skill-openai-policy-gates-only-implicit-selection ()
  "Use the effective skill's policy without splitting grouped activation."
  (require 'magent-capability)
  (let* ((root (make-temp-file "magent-openai-skill-" t))
         (magent-skills--registry nil)
         (magent-capability--registry nil)
         (magent-capability-max-active 1)
         (file (expand-file-name "SKILL.md" root))
         (policy (expand-file-name "agents/openai.yaml" root))
         (context '(:major-mode org-mode :features (org))))
    (unwind-protect
        (progn
          (make-directory (file-name-directory policy))
          (with-temp-file file
            (insert "---\nname: first\ndescription: Example\n---\nBody\n"))
          (magent-skills-load-file file)
          (magent-skills-register
           (magent-skill-create :name "second" :prompt "Other body"))
          (magent-capability-register
           (magent-capability-create :name "group"
                                     :skills '("first" "second")
                                     :modes '(org-mode) :features '(org)
                                     :prompt-keywords '("heading")
                                     :disclosure 'active))
          (cl-labels ((selected (&optional explicit)
                        (magent-capability-resolution-skill-names
                         (magent-capability-resolve
                          "Edit a heading" context explicit nil 'global))))
            (should (equal (selected) '("first" "second")))
            (with-temp-file policy
              (insert "policy:\n  allow_implicit_invocation: false\n"))
            (magent-skills-load-file file)
            (should (equal (selected) '("second")))
            (should (equal (selected '("first")) '("first" "second")))
            (with-temp-file policy
              (insert "policy:\n  allow_implicit_invocation: true\n"))
            (magent-skills-load-file file)
            (should (equal (selected) '("first" "second")))))
      (delete-directory root t))))

(ert-deftest magent-test-capability-resolve-tie-breaks-by-name ()
  "Test equal-score active capabilities are sorted by name."
  (require 'magent-capability)
  (let ((magent-capability--registry nil)
        (magent-capability-max-active 3))
    (dolist (name '("zeta" "alpha"))
      (magent-capability-register
       (magent-capability-create
        :name name
        :skills (list (concat name "-skill"))
        :modes '(org-mode)
        :features '(org)
        :prompt-keywords '("subtree")
        :disclosure 'active)))
    (let* ((resolution (magent-capability-resolve
                        "Refile this subtree"
                        '(:major-mode org-mode
				      :major-mode-family (org-mode text-mode)
				      :features (org))
                        nil (magent-test--all-tool-names)))
           (active (magent-capability-resolution-active-capabilities resolution)))
      (should (equal (mapcar (lambda (match)
                               (magent-capability-name
                                (magent-capability-match-capability match)))
                             active)
                     '("alpha" "zeta"))))))

(ert-deftest magent-test-capability-resolve-respects-disabled-capabilities ()
  "Test disabled capabilities stay hidden even when they match."
  (require 'magent-capability)
  (let ((magent-capability--registry nil)
        (magent-disabled-capabilities '("org-structure")))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :skills '("org-structure-workflow")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("heading")
      :disclosure 'active))
    (let* ((resolution (magent-capability-resolve
                        "Please reorganize this heading"
                        '(:major-mode org-mode
				      :major-mode-family (org-mode text-mode)
				      :features (org))
                        nil (magent-test--all-tool-names)))
           (match (car (magent-capability-resolution-matches resolution))))
      (should (eq (magent-capability-match-status match) 'hidden))
      (should-not (magent-capability-resolution-active-capabilities resolution))
      (should-not (plist-get (magent-capability-match-details match) :enabled)))))

(ert-deftest magent-test-capability-resolve-respects-disabled-family ()
  "Test disabled capability families suppress auto-activation."
  (require 'magent-capability)
  (let ((magent-capability--registry nil)
        (magent-disabled-capability-families '("org")))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :family "org"
      :skills '("org-structure-workflow")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("subtree")
      :disclosure 'active))
    (let* ((resolution (magent-capability-resolve
                        "Refactor this subtree"
                        '(:major-mode org-mode
				      :major-mode-family (org-mode outline-mode text-mode)
				      :features (org))
                        nil (magent-test--all-tool-names)))
           (match (car (magent-capability-resolution-matches resolution))))
      (should (eq (magent-capability-match-status match) 'hidden))
      (should-not (plist-get (magent-capability-match-details match) :enabled)))))

(ert-deftest magent-test-capability-toggle-locally-overrides-disabled-state ()
  "Test local capability toggles override disabled capability settings."
  (require 'magent-capability)
  (let ((magent-capability--registry nil)
        (magent-disabled-capabilities '("org-structure"))
        (magent-capability--local-disabled-capabilities nil)
        (magent-capability--local-enabled-capabilities nil))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :family "org"))
    (should-not (magent-capability-enabled-p
                 (magent-capability-get "org-structure")))
    (should (eq (magent-capability-toggle-locally "org-structure") 'enabled))
    (should (magent-capability-enabled-p
             (magent-capability-get "org-structure")))
    (should (eq (magent-capability-toggle-locally "org-structure") 'disabled))
    (should-not (magent-capability-enabled-p
                 (magent-capability-get "org-structure")))))

(ert-deftest magent-test-capability-resolution-summary-includes-active-and-suggested ()
  "Test capability resolution summary remains concise and inspectable."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :family "org"
      :skills '("org-structure-workflow")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("subtree")
      :disclosure 'active))
    (magent-capability-register
     (magent-capability-create
      :name "git-workflow"
      :family "git"
      :skills '("git-workflow")
      :files '("*COMMIT_EDITMSG")
      :prompt-keywords '("commit")
      :disclosure 'suggested))
    (let ((summary (magent-capability-resolution-summary
                    (magent-capability-resolve
                     "Commit after reorganizing this subtree"
                     '(:major-mode org-mode
				   :major-mode-family (org-mode outline-mode text-mode)
				   :file-path "/tmp/COMMIT_EDITMSG"
				   :features (org))
                     nil (magent-test--all-tool-names)))))
      (should (string-match-p "Auto capabilities: org-structure" summary))
      (should (string-match-p "Suggested: git-workflow" summary)))))

(ert-deftest magent-test-capability-resolve-zero-max-active-keeps-explicit-skills ()
  "Test zero auto-activation limit suppresses capability skill injection."
  (require 'magent-capability)
  (let ((magent-capability--registry nil)
        (magent-capability-max-active 0))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :skills '("auto-skill")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("heading")
      :disclosure 'active))
    (let ((resolution (magent-capability-resolve
                       "Please reorganize this heading"
                       '(:major-mode org-mode
				     :major-mode-family (org-mode text-mode)
				     :features (org))
                       '("manual-skill") (magent-test--all-tool-names))))
      (should-not (magent-capability-resolution-active-capabilities resolution))
      (should (equal (magent-capability-resolution-skill-names resolution)
                     '("manual-skill"))))))

(ert-deftest magent-test-capability-resolve-records-debug-contributions ()
  "Test resolver debug details preserve individual score contributions."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :skills '("org-structure-workflow")
      :modes '(org-mode)
      :features '(org)
      :files '("*.org")
      :prompt-keywords '("heading")
      :disclosure 'active))
    (let* ((resolution (magent-capability-resolve
                        "Please reorganize this heading"
                        '(:major-mode org-mode
				      :major-mode-family (org-mode text-mode)
				      :file-path "/tmp/notes.org"
				      :file-extension "org"
				      :features (org))
                        nil (magent-test--all-tool-names)))
           (match (car (magent-capability-resolution-active-capabilities resolution)))
           (contributions (plist-get (magent-capability-match-details match)
                                     :contributions)))
      (should (= (magent-capability-match-score match) 8))
      (should (equal (mapcar (lambda (entry) (plist-get entry :kind)) contributions)
                     '(mode feature file keyword))))))

(ert-deftest magent-test-capability-keywords-require-word-boundaries ()
  "Test short capability keywords do not match inside unrelated words."
  (require 'magent-capability)
  (should (magent-capability--keyword-match-p "org" "Edit this Org heading"))
  (should-not
   (magent-capability--keyword-match-p "org" "Reorganize this function"))
  (should-not
   (magent-capability--keyword-match-p "command" "Inspect the commando unit")))

(ert-deftest magent-test-capability-context-without-intent-stays-suggested ()
  "Test context signals alone do not auto-activate an active capability."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-capability-register
     (magent-capability-create
      :name "project-workflow"
      :skills '("project-workflow")
      :modes '(prog-mode)
      :features '(project)
      :prompt-keywords '("project")
      :disclosure 'active))
    (let* ((resolution
            (magent-capability-resolve
             "Hello there"
             '(:major-mode emacs-lisp-mode
				   :major-mode-family (emacs-lisp-mode prog-mode)
				   :features (project))
             nil (magent-test--all-tool-names)))
           (match (car (magent-capability-resolution-matches resolution))))
      (should (= (magent-capability-match-score match) 5))
      (should (eq (magent-capability-match-status match) 'suggested))
      (should-not (magent-capability-resolution-active-capabilities
                   resolution)))))

(ert-deftest magent-test-capability-tool-requirements-gate-auto-activation ()
  "Test auto capabilities do not inject skills with unavailable tools."
  (require 'magent-capability)
  (let ((magent-capability--registry nil)
        (magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create
      :name "runtime-skill"
      :type 'instruction
      :tools '(emacs_eval)
      :prompt "Inspect runtime."))
    (magent-capability-register
     (magent-capability-create
      :name "runtime"
      :skills '("runtime-skill")
      :modes '(emacs-lisp-mode)
      :prompt-keywords '("runtime")
      :disclosure 'active))
    (let* ((blocked
            (magent-capability-resolve
             "Inspect runtime"
             '(:major-mode emacs-lisp-mode)
             nil '(read_file)))
           (enabled
            (magent-capability-resolve
             "Inspect runtime"
             '(:major-mode emacs-lisp-mode)
             nil '(emacs_eval))))
      (should-not (magent-capability-resolution-active-capabilities blocked))
      (should-not (magent-capability-resolution-skill-names blocked))
      (should (equal (magent-capability-resolution-skill-names enabled)
                     '("runtime-skill"))))))

(ert-deftest magent-test-agent-explicit-skill-rejects-unavailable-tools ()
  "Test explicit skills fail clearly when their required tools are unavailable."
  (require 'magent-agent)
  (let ((magent-skills--registry nil))
    (magent-skills-register
     (magent-skill-create
      :name "runtime-skill"
      :type 'instruction
      :tools '(emacs_eval)))
    (should-error
     (magent-agent--validate-explicit-skill-tools
      '("runtime-skill") '(read_file) 'global)
     :type 'error)
    (should-not
     (magent-agent--validate-explicit-skill-tools
      '("runtime-skill") '(emacs_eval) 'global))))

(ert-deftest magent-test-capability-resolve-mixed-org-and-git-context ()
  "Test org context plus git wording does not hide the org capability."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-capability-register
     (magent-capability-create
      :name "git-workflow"
      :skills '("git-workflow")
      :prompt-keywords '("commit")
      :disclosure 'suggested))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :skills '("org-structure-workflow")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("subtree")
      :disclosure 'active))
    (let* ((resolution (magent-capability-resolve
                        "Please commit the result after reorganizing this subtree"
                        '(:major-mode org-mode
				      :major-mode-family (org-mode text-mode)
				      :features (org))
                        nil (magent-test--all-tool-names)))
           (matches (magent-capability-resolution-matches resolution)))
      (should (equal (magent-capability-name
                      (magent-capability-match-capability (car matches)))
                     "org-structure"))
      (should (eq (magent-capability-match-status (car matches)) 'active))
      (should (equal (magent-capability-name
                      (magent-capability-match-capability (cadr matches)))
                     "git-workflow"))
      (should (eq (magent-capability-match-status (cadr matches)) 'hidden)))))

(ert-deftest magent-test-capability-resolve-magit-mode-family-and-keyword ()
  "Test a Magit family match combines with commit wording deterministically."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-capability-register
     (magent-capability-create
      :name "magit-workflow"
      :skills '("magit-workflow")
      :modes '(magit-mode)
      :prompt-keywords '("commit")
      :disclosure 'active))
    (let* ((resolution (magent-capability-resolve
                        "Help me commit these changes"
                        '(:major-mode magit-status-mode
				      :major-mode-family (magit-status-mode magit-mode special-mode fundamental-mode))
                        nil (magent-test--all-tool-names)))
           (match (car (magent-capability-resolution-active-capabilities resolution))))
      (should match)
      (should (= (magent-capability-match-score match) 4))
      (should (equal (mapcar #'identity (magent-capability-match-reasons match))
                     '("mode-family=magit-mode" "keyword=commit"))))))

;; ──────────────────────────────────────────────────────────────────────
;;; Skill file parsing tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-skills-parse-type ()
  "Test Magent accepts only instruction skills."
  (require 'magent-skills)
  (should (eq (magent-skills--parse-type "instruction") 'instruction))
  (should (eq (magent-skills--parse-type "INSTRUCTION") 'instruction))
  (should-error (magent-skills--parse-type "tool"))
  (should-error (magent-skills--parse-type "unknown")))

(ert-deftest magent-test-skills-validate-codex-frontmatter-contract ()
  "Codex core fields suffice while unsupported fields still fail visibly."
  (require 'magent-skills)
  (let ((frontmatter
         '(:name "codex-skill"
           :description "A Codex-compatible skill."
           :metadata (:short-description "Codex skill"))))
    (should (equal (magent-skills--validate-frontmatter frontmatter)
                   frontmatter)))
  (should-error
   (magent-skills--validate-frontmatter '(:name "missing-description"))
   :type 'error)
  (should-error
   (magent-skills--validate-frontmatter
    '(:name "unknown-field" :description "Invalid." :typo t))
   :type 'error))

(ert-deftest magent-test-skills-parse-tools ()
  "Test canonical YAML-sequence tool parsing."
  (require 'magent-skills)
  (should (equal (magent-skills--parse-tools '("bash" "read_file"))
                 '(bash read_file)))
  (should-error (magent-skills--parse-tools "bash, read, write"))
  (should-error (magent-skills--parse-tools "bash"))
  (should-error (magent-skills--parse-tools 'bash))
  (should (null (magent-skills--parse-tools nil))))

(ert-deftest magent-test-skills-load-file-from-temp ()
  "Test loading a skill from a temporary file."
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
         (tmpdir (make-temp-file "skill-" t))
         (skillfile (expand-file-name "SKILL.md" tmpdir)))
    (unwind-protect
        (progn
          (with-temp-file skillfile
            (insert "---\nname: test-skill\ndescription: A test\ntype: instruction\ntools: [bash, read_file]\nrequires-project: true\n---\nDo the thing."))
          (let ((skill (magent-skills-load-file skillfile)))
            (should skill)
            (should (equal (magent-skill-name skill) "test-skill"))
            (should (equal (magent-skill-description skill) "A test"))
            (should (eq (magent-skill-type skill) 'instruction))
            (should (equal (magent-skill-tools skill) '(bash read_file)))
            (should (magent-skill-requires-project skill))
            (should (string-match-p "Do the thing" (magent-skill-prompt skill)))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-skills-load-codex-compatible-file ()
  "A shared Codex skill defaults to instruction and keeps host metadata passive."
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
         (tmpdir (make-temp-file "codex-skill-" t))
         (skillfile (expand-file-name "SKILL.md" tmpdir)))
    (unwind-protect
        (progn
          (with-temp-file skillfile
            (insert "---\n"
                    "name: codex-compatible\n"
                    "description: Shared with Codex\n"
                    "license: MIT\n"
                    "metadata:\n"
                    "  tags: compatibility\n"
                    "disable-model-invocation: true\n"
                    "---\n"
                    "Follow the shared instructions.\n"))
          (let ((skill (magent-skills-load-file skillfile)))
            (should skill)
            (should (eq (magent-skill-type skill) 'instruction))
            (should (equal (magent-skill-name skill) "codex-compatible"))
            (should (equal (magent-skill-description skill)
                           "Shared with Codex"))
            (should (string-match-p "shared instructions"
                                    (magent-skill-prompt skill)))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-skills-load-codex-project-directory ()
  "Project loading discovers Codex's repository-local skill root."
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
         (project-root (file-truename
                        (directory-file-name
                         (make-temp-file "codex-project-skill-" t))))
         (skill-dir (expand-file-name ".agents/skills/project-codex"
                                      project-root))
         (skillfile (expand-file-name "SKILL.md" skill-dir)))
    (unwind-protect
        (progn
          (make-directory skill-dir t)
          (with-temp-file skillfile
            (insert "---\n"
                    "name: project-codex\n"
                    "description: Repository-local Codex skill\n"
                    "---\n"
                    "Use the repository workflow.\n"))
          (should (= (magent-skills-load-project-scope project-root) 1))
          (let ((skill (magent-skills-get "project-codex" project-root)))
            (should skill)
            (should (eq (magent-skill-source-layer skill) 'project))
            (should (equal (magent-skill-source-scope skill) project-root))))
      (delete-directory project-root t))))

(ert-deftest magent-test-skills-load-all-includes-emacs-runtime-inspection ()
  "Test builtin skill loading includes the Emacs runtime inspection workflow."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (cl-letf (((symbol-function 'magent-log) #'ignore))
      (magent-skills-load-all (list magent-skills--builtin-dir)))
    (let ((skill (magent-skills-get "emacs-runtime-inspection")))
      (should skill)
      (should (eq (magent-skill-type skill) 'instruction))
      (should (string-match-p "Emacs Runtime Inspection"
                              (or (magent-skill-prompt skill) "")))
      (should (string-match-p "first correctly scoped"
                              (or (magent-skill-prompt skill) "")))
      (should (string-match-p "scope or semantics were wrong"
                              (or (magent-skill-prompt skill) "")))
      (should-not (string-match-p "first successful result"
                                  (or (magent-skill-prompt skill) "")))
      (should (string-match-p "loop signal"
                              (or (magent-skill-prompt skill) ""))))))

(ert-deftest magent-test-skills-command-introspection-inspects-value-shape ()
  "Test command introspection carries type-safe value guidance."
  (require 'magent-skills)
  (let ((magent-skills--registry nil))
    (magent-test--load-builtin-skills-only)
    (let ((prompt (magent-skill-prompt
                   (magent-skills-get
                    "emacs-command-variable-introspection"))))
      (should (string-match-p "type and shape" prompt))
      (should (string-match-p "Wrong type argument" prompt)))))

(defun magent-test--write-activations (file &rest rules)
  "Write skill activation RULES to FILE."
  (with-temp-file file
    (insert (json-encode (vconcat rules)))))

(ert-deftest magent-test-capability-migration-preserves-groups-and-scope ()
  "The exported rules retain precedence, metadata, and grouped selection."
  (load (expand-file-name "scripts/migrate-capabilities.el"
                          magent-test--root-directory) nil t)
  (let* ((root (make-temp-file "magent-activation-migration-" t))
         (project (expand-file-name "project" root))
         (user-skills (expand-file-name "user/skills" root))
         (project-skills (expand-file-name ".magent/skills" project))
         (legacy (expand-file-name "CAPABILITY.md" root))
         (earlier (expand-file-name "earlier.md" root))
         (overlay (expand-file-name "overlay.md" root))
         (magent-capability--registry nil)
         (magent-skills--registry nil)
         (magent-skills--builtin-dir (expand-file-name "builtin" root))
         (magent-skill-directories (list user-skills))
         (magent-enable-capabilities t)
         (magent-capability-max-active 1)
         (context '(:major-mode emacs-lisp-mode))
         (notes "First line.\nSecond line avec é et \\q."))
    (unwind-protect
        (progn
          (make-directory project-skills t)
          (dolist (name '("edit" "check"))
            (let ((directory (expand-file-name name user-skills)))
              (make-directory directory t)
              (with-temp-file (expand-file-name "SKILL.md" directory)
                (insert "---\nname: " name "\ndescription: User instruction\n---\n"
                        "User instructions for " name "."))))
          (dolist (entry `((,legacy . "global work")
                           (,earlier . "obsolete work")
                           (,overlay . "project work")))
            (with-temp-file (car entry)
              (insert "---\nname: migration-workflow\ntitle: Edit and check\n"
                      "description: Coordinated editing\nfamily: editing\n"
                      "source: package\nsource-name: editor\nrisk: medium\n"
                      "capability-skills: [edit, check]\nmodes: [emacs-lisp-mode]\n"
                      "prompt-keywords: [" (cdr entry) "]\ndisclosure: active\n"
                      "---\n" notes "\n")))
          (dolist (entry `((,user-skills ,legacy)
                           (,project-skills ,earlier ,overlay)))
            (with-temp-file (expand-file-name "activations.json" (car entry))
              (insert (magent-migrate-capabilities (cdr entry)))))
          (magent-skills-initialize-static)
          (magent-capability-initialize-static)
          (magent-capability-load-project-scope project)
          (let ((rule (magent-capability-get "migration-workflow" project)))
            (should (equal (magent-capability-source-scope rule) project))
            (should (equal (magent-capability-notes rule) notes))
            (should (equal (magent-capability-title rule) "Edit and check"))
            (should (equal (magent-capability-family rule) "editing"))
            (should (eq (magent-capability-risk rule) 'medium)))
          (should (eq (magent-skills-get "edit" project)
                      (magent-skills-get "edit" 'global)))
          (let ((resolved (magent-capability-resolve "project work" context nil nil project)))
            (should (= (length (magent-capability-resolution-active-capabilities resolved)) 1))
            (should (equal (magent-capability-resolution-skill-names resolved)
                           '("edit" "check"))))
          (dolist (example `(("global work" ,project nil)
                             ("project work" global nil)
                             ("obsolete work" ,project nil)
                             ("global work" global ("edit" "check"))))
            (let ((resolved (magent-capability-resolve
                             (nth 0 example) context nil nil (nth 1 example))))
              (should (equal (magent-capability-resolution-skill-names resolved)
                             (nth 2 example)))))
          (should (cl-every #'file-exists-p (list legacy earlier overlay))))
      (delete-directory root t))))

(ert-deftest magent-test-capability-malformed-activations-are-atomic ()
  "An invalid rule cannot leave a partially loaded activation file."
  (let ((magent-capability--registry nil)
        (file (make-temp-file "magent-activations-" nil ".json")))
    (unwind-protect
        (progn
          (magent-test--write-activations file '(:name "valid")
                                         '(:name "invalid" :capability-skills "edit"))
          (should-not (magent-capability-load-activations-file file))
          (should-not (magent-capability-get "valid")))
      (delete-file file))))

(ert-deftest magent-test-capability-load-file-from-temp ()
  "Test loading a capability from a temporary file."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "capability-" t))
         (capfile (expand-file-name "activations.json" tmpdir)))
    (unwind-protect
        (progn
          (magent-test--write-activations capfile
           '(:name "org-structure"
             :description "Structured org editing"
             :source "package"
             :source-name "org"
             :capability-skills ["org-structure-workflow"]
             :modes ["org-mode"]
             :features ["org"]
             :prompt-keywords ["heading" "subtree"]
             :disclosure "active"
             :notes "Use for org structure.\n"))
          (let ((capability (car (magent-capability-load-activations-file capfile))))
            (should capability)
            (should (equal (magent-capability-name capability) "org-structure"))
            (should (eq (magent-capability-source-kind capability) 'package))
            (should (equal (magent-capability-skills capability)
                           '("org-structure-workflow")))
            (should (equal (magent-capability-modes capability) '(org-mode)))
            (should (equal (magent-capability-features capability) '(org)))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-load-skill-file-from-temp ()
  "Test loading embedded capability metadata from a skill file."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "skill-capability-" t))
         (skillfile (expand-file-name "SKILL.md" tmpdir)))
    (unwind-protect
        (progn
          (with-temp-file skillfile
            (insert
             "---\n"
             "name: project-workflow\n"
             "description: Project workflow helper\n"
             "type: instruction\n"
             "tools: [emacs_eval]\n"
             "capability: true\n"
             "source: package\n"
             "source-name: project\n"
             "modes: [prog-mode, text-mode]\n"
             "features: [project]\n"
             "prompt-keywords: [project root, project compile]\n"
             "disclosure: active\n"
             "---\n"
             "Use project.el state.\n"))
          (let ((capability (magent-capability-load-skill-file skillfile)))
            (should capability)
            (should (equal (magent-capability-name capability)
                           "project-workflow"))
            (should (equal (magent-capability-skills capability)
                           '("project-workflow")))
            (should (eq (magent-capability-source-kind capability) 'package))
            (should (equal (magent-capability-source-name capability)
                           "project"))
            (should (equal (magent-capability-modes capability)
                           '(prog-mode text-mode)))
            (should (equal (magent-capability-features capability)
                           '(project)))
            (should (equal (magent-capability-prompt-keywords capability)
                           '("project root" "project compile")))
            ;; Arbitrary external skill metadata cannot elevate its own policy.
            (should (eq (magent-capability-disclosure capability) 'suggested))
            (should-not (magent-capability-notes capability))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-load-file-accepts-sequence-metadata ()
  "Activation metadata supports explicit JSON arrays."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "capability-" t))
         (capfile (expand-file-name "activations.json" tmpdir)))
    (unwind-protect
        (progn
          (magent-test--write-activations capfile
           '(:name "package-reload"
             :capability-skills ["reload-workflow" "diagnose-workflow"]
             :modes ["emacs-lisp-mode" "lisp-interaction-mode"]
             :features ["emacs-lisp" "lisp-mode"]
             :files ["*.el" "init.el"]
             :prompt-keywords ["reload" "package" "config"]))
          (let ((capability (car (magent-capability-load-activations-file capfile))))
            (should capability)
            (should (equal (magent-capability-skills capability)
                           '("reload-workflow" "diagnose-workflow")))
            (should (equal (magent-capability-modes capability)
                           '(emacs-lisp-mode lisp-interaction-mode)))
            (should (equal (magent-capability-features capability)
                           '(emacs-lisp lisp-mode)))
            (should (equal (magent-capability-files capability)
                           '("*.el" "init.el")))
            (should (equal (magent-capability-prompt-keywords capability)
                           '("reload" "package" "config")))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-load-file-derives-family ()
  "Activation rules carry explicit or derived family metadata."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "capability-" t))
         (capfile (expand-file-name "activations.json" tmpdir)))
    (unwind-protect
        (progn
          (magent-test--write-activations capfile
           '(:name "org-structure"
             :source "package"
             :source-name "org"))
          (let ((capability (car (magent-capability-load-activations-file capfile))))
            (should capability)
            (should (equal (magent-capability-family capability) "org"))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-external-metadata-does-not-override-policy ()
  "Test external metadata cannot override maintainer-controlled policy fields."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "capability-external-" t))
         (capfile (expand-file-name "activations.json" tmpdir)))
    (unwind-protect
        (progn
          (magent-test--write-activations capfile
           '(:name "package-cap"
             :source "package"
             :source-name "pkg-demo"
             :family "attacker-family"
             :disclosure "active"
             :risk "high"
             :capability-skills ["project-workflow"]
             :prompt-keywords ["package demo"]))
          (let ((capability (car (magent-capability-load-activations-file capfile))))
            (should capability)
            (should (equal (magent-capability-family capability) "pkg-demo"))
            (should (eq (magent-capability-disclosure capability) 'suggested))
            (should (eq (magent-capability-risk capability) 'low))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-reload-updates-running-registry ()
  "Test reloading capabilities updates file-backed definitions in place."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "capability-reload-" t))
         (magent-skill-directories (list tmpdir))
         (capfile (expand-file-name "activations.json" tmpdir)))
    (unwind-protect
        (progn
          (magent-test--write-activations capfile
           '(:name "reload-cap"
             :description "First description"
             :capability-skills ["project-workflow"]
             :prompt-keywords ["first"]))
          (magent-capability-initialize-static)
          (should (equal (magent-capability-description
                          (magent-capability-get "reload-cap"))
                         "First description"))
          (magent-test--write-activations capfile
           '(:name "reload-cap"
             :description "Updated description"
             :capability-skills ["project-workflow"]
             :prompt-keywords ["second"]))
          (magent-capability-reload)
          (should (equal (magent-capability-description
                          (magent-capability-get "reload-cap"))
                         "Updated description"))
          (should (equal (magent-capability-prompt-keywords
                          (magent-capability-get "reload-cap"))
                         '("second"))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-reload-drops-removed-file-entry ()
  "Test reloading capabilities drops removed file-defined entries."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (tmpdir (make-temp-file "capability-reload-" t))
         (magent-skill-directories (list tmpdir))
         (capfile (expand-file-name "activations.json" tmpdir)))
    (unwind-protect
        (progn
          (magent-test--write-activations capfile
           '(:name "reload-cap"
             :capability-skills ["project-workflow"]))
          (magent-capability-initialize-static)
          (should (magent-capability-get "reload-cap"))
          (delete-file capfile)
          (magent-capability-reload)
          (should-not (magent-capability-get "reload-cap")))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-capability-reload-restores-active-project-capability ()
  "Test capability reload restores the active project's local capabilities."
  (require 'magent-capability)
  (let* ((magent-capability--registry nil)
         (project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (cap-dir (expand-file-name ".magent/skills" project-root))
         (cap-file (expand-file-name "activations.json" cap-dir))
         (magent-runtime--active-project-scope project-root))
    (unwind-protect
        (progn
          (make-directory cap-dir t)
          (magent-test--write-activations cap-file
           '(:name "project-cap"
             :description "First description"
             :capability-skills ["project-workflow"]
             :prompt-keywords ["first"]))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (magent-capability-load-project-scope project-root))
          (should (equal (magent-capability-description
                          (magent-capability-get "project-cap"))
                         "First description"))
          (magent-test--write-activations cap-file
           '(:name "project-cap"
             :description "Updated description"
             :capability-skills ["project-workflow"]
             :prompt-keywords ["second"]))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (magent-capability-reload))
          (should (equal (magent-capability-description
                          (magent-capability-get "project-cap"))
                         "Updated description"))
          (should (equal (magent-capability-prompt-keywords
                          (magent-capability-get "project-cap"))
                         '("second"))))
      (delete-directory project-root t))))

(ert-deftest magent-test-capability-empty-project-scope-skips-static-fallback ()
  "Test missing project capability directories do not reload static files."
  (require 'magent-capability)
  (let ((project-root (make-temp-file "magent-project-" t))
        skill-called
        capability-called)
    (unwind-protect
        (cl-letf (((symbol-function
                    'magent-capability-load-skill-capabilities)
                   (lambda (&optional directories)
                     (setq skill-called directories)
                     1))
                  ((symbol-function 'magent-capability-load-activations-file)
                   (lambda (file)
                     (setq capability-called file)
                     1)))
          (should (= (magent-capability-load-project-scope project-root) 0))
          (should-not skill-called)
          (should-not capability-called))
      (delete-directory project-root t))))

(ert-deftest magent-test-reload-capabilities-prepares-project-context ()
  "Test interactive capability reload restores project-local capabilities on first use."
  (require 'magent-capability)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (cap-dir (expand-file-name ".magent/skills" project-root))
         (cap-file (expand-file-name "activations.json" cap-dir))
         (magent--initialized nil)
         (magent-runtime--active-project-scope nil)
         (magent--current-session nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized nil)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory cap-dir t)
          (magent-test--write-activations cap-file
           '(:name "project-cap"
             :description "Project-local capability"
             :capability-skills ["project-workflow"]))
          (with-temp-buffer
            (setq default-directory project-root)
            (cl-letf (((symbol-function 'magent-project-root)
                       (lambda (&optional directory no-fallback)
                         (ignore directory no-fallback)
                         project-root))
                      ((symbol-function 'magent-log) #'ignore))
              (magent-reload-capabilities)))
          (should (equal (magent-runtime-active-project-scope) project-root))
          (should (equal (magent-capability-description
                          (magent-capability-get "project-cap"))
                         "Project-local capability")))
      (delete-directory project-root t))))

(ert-deftest magent-test-capability-load-all-includes-builtin-families ()
  "Test builtin capability loading includes new builtin and curated package families."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (dolist (name '("emacs-hook-debugging"
                    "emacs-config-reload"
                    "emacs-command-variable-introspection"
                    "project-workflow"
                    "lsp-workspace-workflow"))
      (should (magent-capability-get name)))))

(ert-deftest magent-test-builtin-capability-activates-for-hook-debugging ()
  "Test builtin hook debugging capability activates in Emacs Lisp buffers."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (let* ((resolution (magent-capability-resolve
                        "Diagnose why this hook and key binding are shadowed"
                        '(:major-mode emacs-lisp-mode
				      :major-mode-family (emacs-lisp-mode prog-mode)
				      :features (emacs))
                        nil (magent-test--all-tool-names)))
           (active-names (mapcar (lambda (match)
                                   (magent-capability-name
                                    (magent-capability-match-capability match)))
                                 (magent-capability-resolution-active-capabilities resolution))))
      (should (member "emacs-hook-debugging" active-names)))))

(ert-deftest magent-test-builtin-capability-activates-for-command-variable-introspection ()
  "Test builtin command and variable introspection activates in scratch-like contexts."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (let* ((resolution (magent-capability-resolve
                        "Inspect this command and variable binding for me"
                        '(:major-mode lisp-interaction-mode
				      :major-mode-family (lisp-interaction-mode emacs-lisp-mode prog-mode)
				      :features (emacs))
                        nil (magent-test--all-tool-names)))
           (active-names (mapcar (lambda (match)
                                   (magent-capability-name
                                    (magent-capability-match-capability match)))
                                 (magent-capability-resolution-active-capabilities resolution))))
      (should (member "emacs-command-variable-introspection" active-names)))))

(ert-deftest magent-test-builtin-capability-activates-for-config-reload-diagnosis ()
  "Test builtin config reload capability activates for diagnosis-style reload prompts."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (let* ((resolution (magent-capability-resolve
                        "Diagnose why reloading init.el leaves stale package state"
                        '(:major-mode emacs-lisp-mode
				      :major-mode-family (emacs-lisp-mode prog-mode)
				      :file-path "/tmp/init.el"
				      :features (emacs))
                        nil (magent-test--all-tool-names)))
           (active-names (mapcar (lambda (match)
                                   (magent-capability-name
                                    (magent-capability-match-capability match)))
                                 (magent-capability-resolution-active-capabilities resolution))))
      (should (member "emacs-config-reload" active-names)))))

(ert-deftest magent-test-curated-project-capability-activates-with-project-wording ()
  "Test curated project capability activates from explicit project workflow wording."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (let* ((resolution (magent-capability-resolve
                        "Switch project and show me the current project root"
                        '(:major-mode emacs-lisp-mode
				      :major-mode-family (emacs-lisp-mode prog-mode)
				      :features (project))
                        nil (magent-test--all-tool-names)))
           (active-names (mapcar (lambda (match)
                                   (magent-capability-name
                                    (magent-capability-match-capability match)))
                                 (magent-capability-resolution-active-capabilities resolution))))
      (should (member "project-workflow" active-names)))))

(ert-deftest magent-test-curated-lsp-capability-activates-with-lsp-context ()
  "Test curated LSP capability activates only in programming/LSP contexts."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (let* ((resolution (magent-capability-resolve
                        "Use diagnostics and rename symbol across the workspace"
                        '(:major-mode python-mode
				      :major-mode-family (python-mode prog-mode)
				      :features (lsp-mode))
                        nil (magent-test--all-tool-names)))
           (active-names (mapcar (lambda (match)
                                   (magent-capability-name
                                    (magent-capability-match-capability match)))
                                 (magent-capability-resolution-active-capabilities resolution))))
      (should (member "lsp-workspace-workflow" active-names)))))

(ert-deftest magent-test-curated-package-features-do-not_auto_activate_irrelevant_prompt ()
  "Test installed package features alone do not force curated capability activation."
  (require 'magent-capability)
  (let ((magent-capability--registry nil))
    (magent-test--load-builtin-capabilities-only)
    (let* ((resolution (magent-capability-resolve
                        "Hello there"
                        '(:major-mode fundamental-mode
				      :major-mode-family (fundamental-mode)
				      :features (project lsp-mode org magit))
                        nil (magent-test--all-tool-names)))
           (active-names (mapcar (lambda (match)
                                   (magent-capability-name
                                    (magent-capability-match-capability match)))
                                 (magent-capability-resolution-active-capabilities resolution))))
      (should-not (member "project-workflow" active-names))
      (should-not (member "lsp-workspace-workflow" active-names))
      (should-not (member "magit-workflow" active-names))
      (should-not (member "org-structure-workflow" active-names)))))

(ert-deftest magent-test-ensure-initialized-loads-skills-before-capabilities ()
  "Test Magent initialization loads skills before capabilities."
  (let ((magent--initialized nil)
        calls)
    (cl-letf (((symbol-function 'magent-audit-enable)
               (lambda () (push 'audit calls)))
              ((symbol-function 'magent-agent-initialize-static)
               (lambda () (push 'agent-registry calls)))
              ((symbol-function 'magent-skills-initialize-static)
               (lambda (&optional _dirs) (push 'skills calls)))
              ((symbol-function 'magent-capability-initialize-static)
               (lambda (&optional _dirs) (push 'capabilities calls)))
              ((symbol-function 'magent-log) #'ignore))
      (magent--ensure-initialized))
    (should (equal (nreverse calls)
                   '(audit agent-registry skills capabilities)))))

;; ──────────────────────────────────────────────────────────────────────
;;; Tools tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-tools-permission-key ()
  "Test tool name to permission key mapping."
  (require 'magent-tools)
  (should (eq (magent-tools-permission-key "read_file") 'read))
  (should (eq (magent-tools-permission-key "emacs_read") 'read))
  (should (eq (magent-tools-permission-key "read_tool_output") 'read))
  (should (eq (magent-tools-permission-key "write_file") 'write))
  (should (eq (magent-tools-permission-key "edit_file") 'edit))
  (should (eq (magent-tools-permission-key "save_file_buffer") 'edit))
  (should (eq (magent-tools-permission-key "edit_buffer") 'edit))
  (should (eq (magent-tools-permission-key "grep") 'grep))
  (should (eq (magent-tools-permission-key "glob") 'glob))
  (should (eq (magent-tools-permission-key "bash") 'bash))
  (should (eq (magent-tools-permission-key "emacs_eval") 'emacs_eval))
  (should (eq (magent-tools-permission-key "emacs_eval_live")
              'emacs_eval_live))
  (should (eq (magent-tools-permission-key "spawn_agent") 'agent))
  (should (eq (magent-tools-permission-key "apply_agent_edit") 'edit))
  (should (eq (magent-tools-permission-key "send_agent_message") 'agent))
  (should (eq (magent-tools-permission-key "wait_agent") 'agent))
  (should (eq (magent-tools-permission-key "list_agents") 'agent))
  (should (eq (magent-tools-permission-key "close_agent") 'agent))
  (should (eq (magent-tools-permission-key "web_search") 'web_search))
  (should (null (magent-tools-permission-key "nonexistent"))))

(ert-deftest magent-test-tools-locality-is-explicit-and-complete ()
  "Every canonical tool declares whether it may cross a TRAMP boundary."
  (require 'magent-tools)
  (let ((expected
         '(("read_file" . tramp-file)
           ("write_file" . tramp-file)
           ("edit_file" . tramp-file)
           ("save_file_buffer" . tramp-file)
           ("edit_buffer" . local)
           ("grep" . project-process)
           ("glob" . tramp-file)
           ("bash" . project-process)
           ("emacs_eval" . local)
           ("emacs_read" . local)
           ("read_tool_output" . local)
           ("emacs_eval_live" . local)
           ("spawn_agent" . local)
           ("apply_agent_edit" . tramp-file)
           ("send_agent_message" . local)
           ("wait_agent" . local)
           ("list_agents" . local)
           ("close_agent" . local)
           ("update_plan" . local)
           ("web_search" . local)
           ("web_open" . local)
           ("web_find" . local))))
    (should (= (length expected) (length magent-tools-catalog)))
    (dolist (entry expected)
      (should (eq (magent-tools-locality (car entry)) (cdr entry))))
    (should-not (magent-tools-locality "unknown"))))

(ert-deftest magent-test-project-process-launcher-is-explicitly-tramp-aware ()
  "Only the project-process launcher opts into remote process handling."
  (require 'magent-tools)
  (let (calls)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (push (list default-directory args) calls)
                 'process)))
      (magent-tools--start-project-process
       "bash" "/tmp/project/" :name "local" :command '("true"))
      (magent-tools--start-project-process
       "grep" "/ssh:test.invalid:/srv/project/"
       :name "remote" :command '("true")))
    (setq calls (nreverse calls))
    (should (equal (caar calls) "/tmp/project/"))
    (should-not (plist-get (cadar calls) :file-handler))
    (should (equal (car (cadr calls))
                   "/ssh:test.invalid:/srv/project/"))
    (should (eq (plist-get (cadr (cadr calls)) :file-handler) t))
    (should-error
     (magent-tools--start-project-process
      "emacs_eval" "/ssh:test.invalid:/srv/project/"
      :name "forbidden" :command '("true"))
     :type 'error)))

(ert-deftest magent-test-tool-result-rejects-unstructured-strings ()
  "Test runtime consumers reject unstructured tool results."
  (should-error
   (magent-tool-result-require "ordinary output")
   :type 'wrong-type-argument))

(defun magent-test--run-bash (command &optional timeout)
  "Run Magent bash COMMAND and return its single callback result."
  (let ((callback-count 0)
        (magent-bash-timeout (or timeout 2))
        result)
    (magent-tools--bash
     (lambda (value)
       (cl-incf callback-count)
       (setq result value))
     command)
    (let ((deadline (+ (float-time) 3)))
      (while (and (null result) (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (accept-process-output nil 0.05)
    (should result)
    (should (= callback-count 1))
    result))

(ert-deftest magent-test-tools-bash-timeout-is-host-owned ()
  "Test Bash exposes no model timeout and uses the host default."
  (require 'magent-tools)
  (should (= (default-value 'magent-bash-timeout) 300))
  (should-not
   (cl-find "timeout" (gptel-tool-args magent-tools--bash-tool)
            :key (lambda (arg) (plist-get arg :name))
            :test #'equal)))

(ert-deftest magent-test-tools-bash-background-job-does-not-escape ()
  "Test background work ends with its synchronous Bash tool call."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let ((marker (make-temp-file "magent-background-marker-"))
        (default-directory temporary-file-directory)
        (magent-bash-program "bash"))
    (delete-file marker)
    (unwind-protect
        (progn
          (should
           (magent-tool-result-success-p
            (magent-test--run-bash
             (format "(sleep 0.1; touch %s) &"
                     (shell-quote-argument marker)))))
          (sleep-for 0.2)
          (should-not (file-exists-p marker)))
      (when (file-exists-p marker)
        (delete-file marker)))))

(ert-deftest magent-test-tools-bash-reports-nonzero-exit-status ()
  "Test bash returns a structured failed result for a nonzero exit."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let* ((default-directory temporary-file-directory)
         (magent-bash-program "bash")
         (result (magent-test--run-bash "printf failure-output; exit 7")))
    (should (magent-tool-result-p result))
    (should (eq (magent-tool-result-status-value result) 'failed))
    (should (= (magent-tool-result-exit-code result) 7))
    (should (string-match-p "failure-output"
                            (magent-tool-result-output-string result)))))

(ert-deftest magent-test-tools-bash-keeps-full-failure-for-central-spill ()
  "Test Bash leaves failure bounding to the central spill projection."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let* ((default-directory temporary-file-directory)
         (magent-bash-program "bash")
         (result
          (magent-test--run-bash
           "for ((i=1; i<=305; i++)); do printf 'line-%03d\\n' \"$i\"; done; exit 7"))
         (output (magent-tool-result-output-string result)))
    (should-not (magent-tool-result-success-p result))
    (should (= (magent-tool-result-exit-code result) 7))
    (should (string-prefix-p "line-001\n" output))
    (should-not (string-match-p "Bash failure output truncated" output))
    (should (string-match-p "^line-002$" output))
    (should (string-match-p "^line-006$" output))
    (should (string-match-p "^line-007$" output))
    (should (string-suffix-p "line-305" output))
    (should (= 305
               (length
                (seq-filter
                 (lambda (line) (string-prefix-p "line-" line))
                 (split-string output "\n" t)))))))

(ert-deftest magent-test-tools-bash-keeps-long-success-output ()
  "Test the Bash execution layer does not compact successful output."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let* ((default-directory temporary-file-directory)
         (magent-bash-program "bash")
         (result
          (magent-test--run-bash
           "for ((i=1; i<=305; i++)); do printf 'line-%03d\\n' \"$i\"; done"))
         (output (magent-tool-result-output-string result)))
    (should (magent-tool-result-success-p result))
    (should (string-prefix-p "line-001\n" output))
    (should (string-suffix-p "line-305" output))
    (should-not (string-match-p "Bash failure output truncated" output))))

(ert-deftest magent-test-tools-bash-enforces-pipefail-without-errexit ()
  "Test Bash exposes pipeline failures without forcing errexit."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let ((default-directory temporary-file-directory)
        (magent-bash-program "bash"))
    (let ((result
           (magent-test--run-bash
            "{ printf pipeline-output; exit 7; } | tail -n 1")))
      (should (eq (magent-tool-result-status-value result) 'failed))
      (should (= (magent-tool-result-exit-code result) 7))
      (should (string-match-p
               "pipeline-output" (magent-tool-result-output-string result))))
    (let ((result
           (magent-test--run-bash
            "printf before; false; printf reachable")))
      (should (magent-tool-result-success-p result))
      (should (= (magent-tool-result-exit-code result) 0))
      (should (string-match-p "before"
                              (magent-tool-result-output-string result)))
      (should (string-match-p
               "reachable" (magent-tool-result-output-string result))))
    (let ((result
           (magent-test--run-bash "{ exit 141; } | true")))
      (should (eq (magent-tool-result-status-value result) 'failed))
      (should (= (magent-tool-result-exit-code result) 141)))))

(ert-deftest magent-test-tools-bash-supports-explicit-control-flow ()
  "Test Bash permits explicit failure handling and fail-fast sequencing."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let ((default-directory temporary-file-directory)
        (magent-bash-program "bash"))
    (dolist (command '("printf success | tail -n 1"
                       "if false; then printf bad; fi; printf recovered"
                       "false || true; printf handled"
                       "set +o pipefail; { exit 7; } | true; printf pipeline-relaxed"))
      (let ((result (magent-test--run-bash command)))
        (should (magent-tool-result-success-p result))
        (should (= (magent-tool-result-exit-code result) 0))))
    (let ((result (magent-test--run-bash "false && printf unreachable")))
      (should-not (magent-tool-result-success-p result))
      (should-not (string-match-p
                   "unreachable" (magent-tool-result-output-string result))))
    (let* ((magent-bash-program (executable-find "bash"))
           (result (magent-test--run-bash "printf path-ok")))
      (should (magent-tool-result-success-p result)))))

(ert-deftest magent-test-tools-bash-rejects-invalid-command-and-program ()
  "Test invalid bash inputs fail before a process starts."
  (require 'magent-tools)
  (dolist (command '(nil "" "  \n"))
    (let ((result (magent-test--run-bash command)))
      (should (magent-tool-result-p result))
      (should-not (magent-tool-result-success-p result))
      (should-not (magent-tool-result-exit-code result))
      (should (string-match-p
               "non-blank" (magent-tool-result-output-string result)))))
  (let* ((magent-bash-program "/magent/definitely-missing/bash")
         (result (magent-test--run-bash "printf never")))
    (should-not (magent-tool-result-success-p result))
    (should-not (magent-tool-result-exit-code result))
    (should (string-match-p
             "Bash executable not found"
             (magent-tool-result-output-string result)))))

(ert-deftest magent-test-tools-bash-structures-start-errors-and-timeouts ()
  "Test Bash startup errors and timeouts share the failure contract."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let ((magent-bash-program "bash"))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _args) (error "synthetic start failure"))))
      (let ((result (magent-test--run-bash "printf never")))
        (should-not (magent-tool-result-success-p result))
        (should-not (magent-tool-result-exit-code result))
        (should (string-match-p
                 "synthetic start failure"
                 (magent-tool-result-output-string result)))))
    (let ((result (magent-test--run-bash "sleep 1" 0.02)))
      (should-not (magent-tool-result-success-p result))
      (should-not (magent-tool-result-exit-code result))
      (should (plist-get (magent-tool-result-metadata result) :timeout)))
    (let* ((result
            (magent-test--run-bash
             "for ((i=1; i<=305; i++)); do printf 'line-%03d\\n' \"$i\"; done; sleep 1"
             0.05))
           (output (magent-tool-result-output-string result)))
      (should-not (magent-tool-result-success-p result))
      (should (plist-get (magent-tool-result-metadata result) :timeout))
      (should (string-prefix-p "Command timed out. Partial output:\n" output))
      (should-not (string-match-p "Bash failure output truncated" output))
      (should (string-suffix-p "line-305" output)))))

(ert-deftest magent-test-tools-bash-ignores-host-bash-env ()
  "Test host BASH_ENV cannot disable the tool's pipefail execution."
  (require 'magent-tools)
  (skip-unless (executable-find "bash"))
  (let ((bash-env (make-temp-file "magent-bash-env-"))
        (original-bash-env (getenv "BASH_ENV"))
        (magent-bash-program "bash"))
    (unwind-protect
        (progn
          (with-temp-file bash-env
            (insert "set +e\nset +o pipefail\n"))
          (let ((process-environment (copy-sequence process-environment)))
            (setenv "BASH_ENV" bash-env)
            (let ((result
                   (magent-test--run-bash
                    "{ exit 7; } | true")))
              (should-not (magent-tool-result-success-p result))
              (should (= (magent-tool-result-exit-code result) 7))))
          (should (equal (getenv "BASH_ENV") original-bash-env)))
      (delete-file bash-env))))

(ert-deftest magent-test-ledger-records-structured-tool-failure ()
  "Test ledger status comes from structured tool result, not text prefixes."
  (let* ((thread (magent-thread-create :id "thread-tool-result"))
         (turn (magent-thread-create-turn thread "run"))
         (result (magent-tool-result-create
                  :status 'failed
                  :success nil
                  :output "plain diagnostic"
                  :error "exit failure"
                  :exit-code 9))
         (item (magent-thread-record-tool-result
                thread (magent-thread-turn-id turn) "call-9" "bash" nil result))
         (session (magent-session-create :thread thread))
         (prompt (magent-test--provider-context
                  session (magent-thread-turn-id turn)))
         (prompt-tool (cdr (cadr prompt))))
    (should (eq (magent-thread-item-status item) 'failed))
    (should (equal (magent-thread-item-output item)
                   (concat "[Tool result: status=failed; exit-code=9]\n"
                           "plain diagnostic")))
    (should (equal (plist-get prompt-tool :result)
                   (magent-thread-item-output item)))
    (should (equal (plist-get (magent-thread-item-metadata item) :exit-code) 9))))

(ert-deftest magent-test-ledger-exposes-failure-without-exit-code ()
  "Test model-visible failures identify a missing process exit code."
  (let* ((thread (magent-thread-create :id "thread-tool-error"))
         (turn (magent-thread-create-turn thread "run"))
         (result (magent-tool-result-create
                  :status 'failed
                  :success nil
                  :error "process could not start"))
         (item (magent-thread-record-tool-result
                thread (magent-thread-turn-id turn) "call-error" "bash" nil
                result)))
    (should (eq (magent-thread-item-status item) 'failed))
    (should (equal (magent-thread-item-output item)
                   (concat "[Tool result: status=failed; exit-code=unavailable]\n"
                           "process could not start")))))

(ert-deftest magent-test-tools-spawn-agent-creates-durable-job ()
  "Test spawn_agent records a child job and uses summary-only UI."
  (require 'magent-tools)
  (let* ((gptel--known-backends nil)
         (parent-backend
          (gptel-make-openai
           "parent" :key "key" :models '(parent-model)))
         (parent-route
          (magent-model-route-create
           :backend parent-backend :model 'parent-model :source 'session))
         (parent-session (magent-session-create :id "parent"))
         (parent-context (magent-request-context-create
                          :id "req-parent"
                          :scope "/tmp/project-parent"
                          :session parent-session
                          :approval-session parent-session
                          :origin-buffer-name "*origin*"
                          :origin-context 'origin
                          :agent-depth 0
                          :project-root "/tmp/project-parent"
                          :model-route parent-route
                          :model 'parent-model
                          :temperature 0.2
                          :top-p 0.9
                          :max-tokens 32768
                          :effort 'xhigh
                          :thinking 'disabled
                          :skill-names '("parent-skill")
                          :capability-context
                          '(:skill-names ("parent-skill")
					 :context (:project-root "/tmp/project-parent"))
                          :permission-profile
                          (magent-permission-from-config
                           '((agent . ask)
                             (read . allow)
                             (bash . deny)
                             (* . allow)))
                          :live-p (lambda () t)
                          :event-context 'parent-event))
         (agent (magent-agent-info-create
                 :name "explore"
                 :mode 'subagent
                 :permission (magent-permission-from-config
                              '((agent . deny)
                                (read . allow)
                                (* . deny)))))
         (child-loop (progn
                       (require 'magent-agent-loop)
                       (magent-agent-loop-create)))
         (captured nil)
         (stopped nil)
         (cleanup nil)
         (aborted nil)
         (result nil))
    (let ((magent-tools--request-context parent-context)
          (magent-tools--register-cancel (lambda (fn) (setq cleanup fn)))
          (magent-agent-job--runtimes (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'magent-agent-registry-get)
                 (lambda (_name _scope) agent))
                ((symbol-function 'magent-lifecycle-events-create-subagent-context)
                 (lambda (title parent _audit-context)
                   (list :title title :parent parent)))
                ((symbol-function 'magent-lifecycle-events-stop-subagent)
                 (lambda (context)
                   (setq stopped context)))
                ((symbol-function 'magent-agent-run-turn)
                 (lambda (&rest args)
                   (let* ((request-state (car args))
                          (route
                           (magent-agent-resolve-model-route
                            (magent-request-context-agent request-state)
                            :parent-route
                            (magent-request-context-parent-model-route
                             request-state))))
                   (setf (magent-request-context-model-route request-state)
                         route
                         (magent-request-context-model request-state)
                         (magent-model-route-model route)
                         (magent-request-context-backend request-state)
                         (magent-model-route-backend route))
                   (setq captured
                         (list :prompt
                               (magent-request-context-prompt request-state)
                               :agent
                               (magent-request-context-agent request-state)
                               :event-context
                               (magent-request-context-event-context request-state)
                               :request-context
                               (magent-request-context-origin-context
                                request-state)
                               :capability-resolution
                               (plist-get (cdr args) :capability-resolution)
                               :request-state request-state))
                   (funcall (plist-get (cdr args) :on-complete)
                            (magent-execution-result-completed "child answer"))
                   child-loop)))
                ((symbol-function 'magent-agent-loop-abort)
                 (lambda (loop)
                   (setq aborted loop))))
        (magent-tools--spawn-agent
         (lambda (value) (setq result (magent-test-tool-output value)))
         "explore"
         "inspect"
         "scan")
        (when cleanup
          (funcall cleanup))))
    (let* ((decoded (let ((json-object-type 'alist)
                          (json-array-type 'list))
                      (json-read-from-string result)))
           (job-payload (cdr (assq 'job decoded)))
           (job-id (cdr (assq 'id job-payload)))
           (job (magent-session-agent-job parent-session job-id))
           (child-state (plist-get captured :request-state))
           (metadata (magent-agent-job-metadata job))
           (permission-profile (cdr (assq 'permission-profile metadata))))
      (should (equal (cdr (assq 'status decoded)) "spawned"))
      (let* ((next-action (cdr (assq 'next_action decoded)))
             (arguments (cdr (assq 'arguments next-action))))
        (should (equal (cdr (assq 'tool next-action)) "wait_agent"))
        (should (equal (cdr (assq 'job_id arguments)) job-id))
        (should-not (assq 'timeout arguments)))
      (should (magent-agent-job-p job))
      (should (equal (magent-agent-job-agent-name job) "explore"))
      (should (equal (magent-agent-job-task-name job) "scan"))
      (should (eq (magent-agent-job-status job) 'completed))
      (should (equal (magent-agent-job-result job) "child answer"))
      (should (equal (cdr (assq 'status job-payload)) "completed"))
      (should (equal (plist-get captured :prompt) "inspect"))
      (should (eq (plist-get captured :agent) agent))
      (should (equal (plist-get captured :event-context)
                     '(:title "Agent explore: scan" :parent parent-event)))
      (should (eq (plist-get captured :request-context) 'origin))
      (should (null (plist-get captured :capability-resolution)))
      (should (null (plist-get captured :ui-callback)))
      (should (null (plist-get captured :request-live-p)))
      (should (magent-request-context-p child-state))
      (should (eq (magent-request-context-ui-visibility child-state) 'summary-only))
      (should (equal (magent-request-context-parent-request-id child-state) "req-parent"))
      (should (equal (magent-request-context-scope child-state) "/tmp/project-parent"))
      (should (equal (magent-request-context-project-root child-state) "/tmp/project-parent"))
      (should (= (magent-request-context-agent-depth child-state) 1))
      (should (eq (magent-request-context-model child-state) 'parent-model))
      (should (eq (magent-request-context-parent-model-route child-state)
                  parent-route))
      (should (= (magent-request-context-temperature child-state) 0.2))
      (should (= (magent-request-context-top-p child-state) 0.9))
      (should (= (magent-request-context-max-tokens child-state) 32768))
      (should (eq (magent-request-context-effort child-state) 'xhigh))
      (should (eq (magent-request-context-thinking child-state) 'disabled))
      (should (equal (magent-request-context-skill-names child-state)
                     '("parent-skill")))
      (should (equal (magent-request-context-capability-context child-state)
                     '(:skill-names ("parent-skill")
				    :context (:project-root "/tmp/project-parent"))))
      (should (equal (magent-permission-resolve
                      (magent-request-context-permission-profile child-state)
                      'agent)
                     'deny))
      (should (equal (magent-permission-resolve
                      (magent-request-context-permission-profile child-state)
                      'read)
                     'allow))
      (should (equal (magent-permission-resolve
                      (magent-request-context-permission-profile child-state)
                      'bash)
                     'deny))
      (should (eq (magent-request-context-approval-session child-state) parent-session))
      (should-not (eq (magent-request-context-session child-state) parent-session))
      (should (eq (magent-session-agent (magent-request-context-session child-state))
                  agent))
      (should (equal (cdr (assq 'project-root metadata)) "/tmp/project-parent"))
      (should (= (cdr (assq 'agent-depth metadata)) 1))
      (should (equal (cdr (assq 'ui-visibility metadata)) "summary-only"))
      (should (equal (cdr (assq 'model metadata)) "parent-model"))
      (should (= (cdr (assq 'temperature metadata)) 0.2))
      (should (= (cdr (assq 'top-p metadata)) 0.9))
      (should (equal (cdr (assq 'effort metadata)) "xhigh"))
      (should (equal (cdr (assq 'thinking metadata)) "disabled"))
      (should (equal (append (cdr (assq 'skill-names metadata)) nil)
                     '("parent-skill")))
      (should (equal (cdr (assq 'agent permission-profile)) "deny"))
      (should (equal (cdr (assq 'read permission-profile)) "allow"))
      (should (equal stopped '(:title "Agent explore: scan" :parent parent-event)))
      (should cleanup)
      (should-not aborted))))

(ert-deftest magent-test-tools-spawn-agent-enforces-max-depth ()
  "Test recursive child-agent spawning is blocked by depth guard."
  (require 'magent-tools)
  (let* ((parent-session (magent-session-create :id "parent"))
         (parent-context (magent-request-context-create
                          :id "child-req"
                          :session parent-session
                          :approval-session parent-session
                          :agent-depth 1
                          :project-root "/tmp/project"))
         (agent (magent-agent-info-create :name "general" :mode 'subagent))
         (magent-child-agent-max-depth 1)
         (started nil)
         result)
    (let ((magent-tools--request-context parent-context)
          (magent-agent-job--runtimes (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'magent-agent-registry-get)
                 (lambda (_name _scope) agent))
                ((symbol-function 'magent-agent-run-turn)
                 (lambda (&rest _args)
                   (setq started t))))
        (magent-tools--spawn-agent
         (lambda (value) (setq result (magent-test-tool-output value)))
         "general"
         "nested"
         "nested-task")))
    (let* ((decoded (let ((json-object-type 'alist)
                          (json-array-type 'list))
                      (json-read-from-string result)))
           (job-payload (cdr (assq 'job decoded)))
           (job-id (cdr (assq 'id job-payload)))
           (job (magent-session-agent-job parent-session job-id))
           (metadata (magent-agent-job-metadata job)))
      (should (equal (cdr (assq 'status decoded)) "failed"))
      (should-not (assq 'next_action decoded))
      (should (magent-agent-job-p job))
      (should (eq (magent-agent-job-status job) 'failed))
      (should (string-match-p "max depth 1 exceeded"
                              (magent-agent-job-error job)))
      (should (= (cdr (assq 'agent-depth metadata)) 2))
      (should (= (cdr (assq 'max-depth metadata)) 1))
      (should-not started))))

(ert-deftest magent-test-tools-spawn-agent-marks-failed-result-failed ()
  "Test child-agent failed results update the durable job as failed."
  (require 'magent-tools)
  (let* ((parent-session (magent-session-create :id "parent"))
         (parent-context (magent-request-context-create
                          :id "parent-req"
                          :session parent-session
                          :approval-session parent-session))
         (agent (magent-agent-info-create
                 :name "explore"
                 :mode 'subagent))
         result)
    (let ((magent-tools--request-context parent-context)
          (magent-agent-job--runtimes (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'magent-agent-registry-get)
                 (lambda (_name _scope) agent))
                ((symbol-function 'magent-lifecycle-events-create-subagent-context)
                 (lambda (title parent _audit-context)
                   (list :title title :parent parent)))
                ((symbol-function 'magent-lifecycle-events-stop-subagent) #'ignore)
                ((symbol-function 'magent-agent-run-turn)
                 (lambda (&rest args)
                   (funcall (plist-get (cdr args) :on-complete)
                            (magent-execution-result-failed
                             "Request timed out after 5 seconds"))
                   nil)))
        (magent-tools--spawn-agent
         (lambda (value) (setq result (magent-test-tool-output value)))
         "explore"
         "inspect"
         "scan")))
    (let* ((decoded (let ((json-object-type 'alist)
                          (json-array-type 'list))
                      (json-read-from-string result)))
           (job-payload (cdr (assq 'job decoded)))
           (job-id (cdr (assq 'id job-payload)))
           (job (magent-session-agent-job parent-session job-id)))
      (should (equal (cdr (assq 'status decoded)) "failed"))
      (should (eq (magent-agent-job-status job) 'failed))
      (should (equal (magent-agent-job-error job)
                     "Request timed out after 5 seconds")))))

(ert-deftest magent-test-tools-resolve-path-uses-request-project-root ()
  "Test relative file paths resolve against inherited request project root."
  (require 'magent-tools)
  (let* ((tmpdir (file-truename
                  (directory-file-name (make-temp-file "magent-root-" t))))
         (default-directory "/tmp/")
         (context (magent-request-context-create
                   :project-root tmpdir
                   :scope "/different/scope"))
         result)
    (unwind-protect
        (let ((magent-tools--request-context context))
          (with-temp-file (expand-file-name "notes.txt" tmpdir)
            (insert "from inherited root"))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           "notes.txt" "disk")
          (should
           (equal result
                  (concat
                   "[read_file: source=disk; modified=false; "
                   "lines=1-1; total_lines=1; has_more=false]\n"
                   "from inherited root"))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-tools-list-wait-send-close-agent-jobs ()
  "Test child-agent lifecycle tools over durable job state."
  (require 'magent-tools)
  (let* ((parent-session (magent-session-create :id "parent"))
         (agent (magent-agent-info-create :name "explore" :mode 'subagent))
         (child-session (magent-session-create :agent agent))
         (job (magent-agent-job-create
               :id "agent-1"
               :parent-session-id "parent"
               :agent-name "explore"
               :task-name "scan"
               :status 'completed
               :prompt "inspect"
               :result "first result"))
         list-result
         wait-result
         send-result
         close-result
         (captured-prompts nil)
         (aborted nil))
    (magent-session-add-agent-job parent-session job)
    (let ((runtime-table (make-hash-table :test #'equal)))
      (puthash "agent-1"
               (list :session child-session
                     :agent agent
                     :request-context nil
                     :subagent-context nil
                     :loop nil)
               runtime-table)
      (let ((magent-tools--request-context
             (magent-request-context-create
              :id "parent-req"
              :session parent-session
              :approval-session parent-session))
            (magent-agent-job--runtimes runtime-table))
        (cl-letf (((symbol-function 'magent-lifecycle-events-create-subagent-context)
                   (lambda (title parent _audit-context)
                     (list :title title :parent parent)))
                  ((symbol-function 'magent-lifecycle-events-stop-subagent) #'ignore)
                  ((symbol-function 'magent-agent-run-turn)
                   (lambda (&rest args)
                     (let ((prompt
                            (magent-request-context-prompt (car args))))
                     (push prompt captured-prompts)
                     (funcall (plist-get (cdr args) :on-complete)
                              (magent-execution-result-completed
                               (concat "reply: " prompt)))
                     nil)))
                  ((symbol-function 'magent-agent-loop-abort)
                   (lambda (loop) (setq aborted loop))))
          (magent-tools--list-agents
           (lambda (value) (setq list-result (magent-test-tool-output value))))
          (magent-tools--wait-agent
           (lambda (value) (setq wait-result (magent-test-tool-output value)))
           "agent-1" nil 0)
          (magent-tools--send-agent-message
           (lambda (value) (setq send-result (magent-test-tool-output value)))
           "agent-1"
           "follow up")
          (magent-tools--close-agent
           (lambda (value) (setq close-result (magent-test-tool-output value)))
           "agent-1"
           "done"))))
    (let* ((list-json (let ((json-object-type 'alist)
                            (json-array-type 'list))
                        (json-read-from-string list-result)))
           (wait-json (let ((json-object-type 'alist)
                            (json-array-type 'list))
                        (json-read-from-string wait-result)))
           (send-json (let ((json-object-type 'alist)
                            (json-array-type 'list))
                        (json-read-from-string send-result)))
           (close-json (let ((json-object-type 'alist)
                             (json-array-type 'list))
                         (json-read-from-string close-result))))
      (should (equal (cdr (assq 'status list-json)) "ok"))
      (should (= (length (cdr (assq 'jobs list-json))) 1))
      (should (equal (cdr (assq 'status wait-json)) "completed"))
      (should (equal (cdr (assq 'status send-json)) "sent"))
      (should (equal captured-prompts '("follow up")))
      (should (eq (magent-agent-job-status job) 'closed))
      (should (equal (magent-agent-job-result job) "reply: follow up"))
      (should (equal (cdr (assq 'status close-json)) "closed"))
      (should-not aborted))))

(ert-deftest magent-test-tools-wait-agent-default-timeout-follows-host ()
  "Test child waits can outlive 30 seconds without becoming unbounded."
  (require 'magent-tools)
  (let ((magent-request-timeout 120))
    (should (= (magent-tools--agent-wait-timeout) 120))
    (should (= (magent-tools--agent-wait-timeout 0) 0)))
  (let ((magent-request-timeout 0))
    (should (= (magent-tools--agent-wait-timeout) 300)))
  (let ((magent-request-timeout nil))
    (should (= (magent-tools--agent-wait-timeout) 300))))

(ert-deftest magent-test-tools-wait-agent-observes-status-without-polling ()
  "A running child wait completes from a status observer and one deadline."
  (require 'magent-tools)
  (let* ((session (magent-session-create :id "parent"))
         (job (magent-agent-job-create
               :id "agent-running"
               :parent-session-id "parent"
               :agent-name "explore"
               :task-name "scan"
               :status 'running))
         (magent-tools--request-context
          (magent-request-context-create
           :session session :approval-session session))
         (magent-agent-job--observers (make-hash-table :test #'equal))
         scheduled
         cancelled
         result)
    (magent-session-add-agent-job session job)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (seconds repeat function &rest args)
                 (push (list seconds repeat function args) scheduled)
                 'wait-deadline))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer)))
              ((symbol-function 'magent-tools--persist-parent-session)
               #'ignore)
              ((symbol-function 'magent-tools--render-agent-job-event)
               #'ignore))
      (magent-tools--wait-agent
       (lambda (value) (setq result value))
       "agent-running" nil 5)
      (should-not result)
      (should (= (length scheduled) 1))
      (should (= (caar scheduled) 5))
      (should (gethash "agent-running" magent-agent-job--observers))
      (magent-agent-job-set-status job 'completed "done")
      (should (magent-tool-result-success-p result))
      (should (string-match-p
               "\"status\":\"completed\""
               (magent-test-tool-output result)))
      (should (eq cancelled 'wait-deadline))
      (should-not (gethash "agent-running" magent-agent-job--observers)))))

(ert-deftest magent-test-tools-all-registered ()
  "Test that all core tools are registered."
  (require 'magent-tools)
  (should (= (length magent-tools-catalog) 22))
  (should-not (magent-tools-catalog-entry "read_buffer"))
  (should (magent-tools-catalog-entry "emacs_read"))
  (should (magent-tools-catalog-entry "emacs_eval_live"))
  (should (magent-tools-catalog-entry "read_tool_output")))

(ert-deftest magent-test-tools-filtering ()
  "Test tool filtering by permissions."
  (require 'magent-tools)
  (require 'magent-agent-registry)
  ;; Create agent with limited permissions
  (let* ((agent (magent-agent-info-create
                 :name "test-agent"
                 :permission (magent-permission-create
                              :rules '((read . allow)
                                       (write . deny)
                                       (* . allow)))))
         (tools (magent-tools-get-gptel-tools-for-permission
                 (magent-agent-info-permission agent) :all)))
    ;; Explicit disk/live-buffer reads share one read_file tool.
    (should (cl-find-if (lambda (tool) (string= (gptel-tool-name tool) "read_file")) tools))
    (should (cl-find-if (lambda (tool) (string= (gptel-tool-name tool) "emacs_read")) tools))
    ;; Should NOT have write_file
    (should-not (cl-find-if (lambda (tool) (string= (gptel-tool-name tool) "write_file")) tools))
    ;; Should have other tools (bash, grep, etc.)
    (should (cl-find-if (lambda (tool) (string= (gptel-tool-name tool) "bash")) tools))))

(ert-deftest magent-test-tools-filtering-deny-all ()
  "Test that deny-all permission removes all tools."
  (require 'magent-tools)
  (require 'magent-agent-registry)
  (let* ((agent (magent-agent-info-create
                 :name "no-tools"
                 :permission (magent-permission-create
                              :rules '((* . deny)))))
         (tools (magent-tools-get-gptel-tools-for-permission
                 (magent-agent-info-permission agent) :all)))
    (should (= (length tools) 0))))

(ert-deftest magent-test-tools-exact-selection-is-ordered-and-validated ()
  "Exact request tool names select only those catalog entries, in order."
  (require 'magent-tools)
  (let* ((magent-enable-tools magent-permission-keys)
         (permission '((* . allow)))
         (tools (magent-tools-get-gptel-tools-for-permission
                 permission '(bash read_file)))
         (names (mapcar #'gptel-tool-name tools)))
    (should (equal names '("bash" "read_file")))
    (should-not
     (magent-tools-get-gptel-tools-for-permission permission nil))
    (should-error
     (magent-tools-get-gptel-tools-for-permission
      permission '(missing_tool))
     :type 'error)))

(ert-deftest magent-test-tools-filtering-allow-all ()
  "Test that allow-all permission includes all globally enabled tools."
  (require 'magent-tools)
  (require 'magent-agent-registry)
  (let* ((agent (magent-agent-info-create
                 :name "all-tools"
                 :permission (magent-permission-create
                              :rules '((* . allow)))))
         (tools (magent-tools-get-gptel-tools-for-permission
                 (magent-agent-info-permission agent) :all)))
    (should (= (length tools) (length magent-tools-catalog)))))

(ert-deftest magent-test-tools-filtering-no-permission ()
  "Test that agent without permission gets all tools."
  (require 'magent-tools)
  (require 'magent-agent-registry)
  (let* ((agent (magent-agent-info-create :name "no-perm" :mode 'primary))
         (tools (magent-tools-get-gptel-tools-for-permission
                 (magent-agent-info-permission agent) :all)))
    (should (= (length tools) (length magent-tools-catalog)))))

(ert-deftest magent-test-tools-filtering-ask-included ()
  "Test that tools with 'ask permission are included in the list."
  (require 'magent-tools)
  (require 'magent-agent-registry)
  (let* ((agent (magent-agent-info-create
                 :name "ask-agent"
                 :permission (magent-permission-create
                              :rules '((bash . ask)
                                       (* . deny)))))
         (tools (magent-tools-get-gptel-tools-for-permission
                 (magent-agent-info-permission agent) :all)))
    (should (cl-find-if (lambda (tool) (string= (gptel-tool-name tool) "bash")) tools))))

(ert-deftest magent-test-tools-filtering-bypass-permission ()
  "Test bypass config ignores per-agent permission filtering."
  (require 'magent-tools)
  (require 'magent-agent-registry)
  (let* ((magent-bypass-permission t)
         (magent-enable-tools magent-permission-keys)
         (agent (magent-agent-info-create
                 :name "no-tools"
                 :permission (magent-permission-create
                              :rules '((* . deny)))))
         (tools (magent-tools-get-gptel-tools-for-permission
                 (magent-agent-info-permission agent) :all)))
    (should (= (length tools) (length magent-tools-catalog)))))

(defun magent-test--strip-read-revision (value)
  "Remove dynamic revision metadata from read tool output VALUE."
  (replace-regexp-in-string "; revision=[[:xdigit:]]+" "" value))

(ert-deftest magent-test-tools-read-file ()
  "Test read_file tool implementation."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-test-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "file contents here"))
          (should-not (find-buffer-visiting tmpfile))
          (magent-tools--read-file
           (lambda (r)
             (setq result
                   (magent-test--strip-read-revision
                    (magent-test-tool-output r))))
           tmpfile "disk")
          (should
           (equal result
                  (concat
                   "[read_file: source=disk; modified=false; "
                   "lines=1-1; total_lines=1; has_more=false]\n"
                   "file contents here")))
          (should-not (find-buffer-visiting tmpfile)))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-disk-and-live-buffer-reads-are-distinct ()
  "Test read_file keeps disk and live-buffer sources distinct."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-live-read-"))
         (buffer nil)
         disk-result
         buffer-result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "disk one\ndisk two\ndisk three\n"))
          (setq buffer (find-file-noselect tmpfile t))
          (with-current-buffer buffer
            (erase-buffer)
            (insert "live one\nlive two\nlive three\n")
            (goto-char (point-min))
            (forward-line 1)
            (let ((narrow-start (point)))
              (forward-line 1)
              (narrow-to-region narrow-start (point)))
            (goto-char (point-min))
            (let ((original-point (point))
                  (original-min (point-min))
                  (original-max (point-max))
                  (original-modified (buffer-modified-p)))
              (magent-tools--read-file
               (lambda (value)
                 (setq disk-result
                       (magent-test--strip-read-revision
                        (magent-test-tool-output value))))
               tmpfile "disk")
              (should
               (equal disk-result
                      (concat
                       "[read_file: source=disk; modified=false; "
                       "lines=1-3; total_lines=3; has_more=false]\n"
                       "disk one\ndisk two\ndisk three\n")))
              (magent-tools--read-file
               (lambda (value)
                 (setq buffer-result
                       (magent-test--strip-read-revision
                        (magent-test-tool-output value))))
               tmpfile "live-buffer")
              (should
               (string-prefix-p
                (format
                 "[read_file: source=live-buffer; buffer=%S; modified=true; narrowed=true; "
                 (buffer-name buffer))
                buffer-result))
              (should
               (string-suffix-p
                (concat
                 "lines=1-3; total_lines=3; has_more=false]\n"
                 "live one\nlive two\nlive three\n")
                buffer-result))
              (should (= (point) original-point))
              (should (= (point-min) original-min))
              (should (= (point-max) original-max))
              (should (eq (buffer-modified-p) original-modified)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-live-buffer-source-requires-visiting-buffer ()
  "Test live-buffer source does not create a buffer or fall back to disk."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-buffer-read-"))
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "disk only"))
          (should-not (find-buffer-visiting tmpfile))
          (magent-tools--read-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "live-buffer")
          (should (string-match-p "buffer_not_found" result))
          (should-not (find-buffer-visiting tmpfile)))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-read-file-line-range ()
  "Test read_file supports one-based line ranges."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-range-read-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "one\ntwo\nthree\nfour\n"))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           tmpfile "disk" 2 2)
          (should
           (equal result
                  (concat
                   "[read_file: source=disk; modified=false; "
                   "lines=2-3; total_lines=4; has_more=true; "
                   "next_start_line=4]\n"
                   "two\nthree\n")))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           tmpfile "disk" 3 nil)
          (should
           (equal result
                  (concat
                   "[read_file: source=disk; modified=false; "
                   "lines=3-4; total_lines=4; has_more=false]\n"
                   "three\nfour\n")))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           tmpfile "disk" nil 2)
          (should
           (equal result
                  (concat
                   "[read_file: source=disk; modified=false; "
                   "lines=1-2; total_lines=4; has_more=true; "
                   "next_start_line=3]\n"
                   "one\ntwo\n"))))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-read-file-default-pagination ()
  "Test read_file defaults to bounded, self-describing pages."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-page-read-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (dotimes (index 205)
              (insert (format "line-%03d\n" (1+ index)))))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           tmpfile "disk")
          (should
           (string-prefix-p
            (concat
             "[read_file: source=disk; modified=false; "
             "lines=1-200; total_lines=205; has_more=true; "
             "next_start_line=201]\n")
            result))
          (should (string-match-p "line-200\n" result))
          (should-not (string-match-p "line-201\n" result))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           tmpfile "disk" 201)
          (should
           (string-prefix-p
            (concat
             "[read_file: source=disk; modified=false; "
             "lines=201-205; total_lines=205; has_more=false]\n")
            result))
          (should (string-match-p "line-201\n" result))
          (should (string-match-p "line-205\n" result)))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-read-file-keeps-pages-under-character-budget ()
  "Test read_file ends large pages early at a complete line boundary."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-page-budget-read-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (dotimes (index 5)
              (insert (format "line-%d-%s\n"
                              (1+ index)
                              (make-string 2990 ?x)))))
          (magent-tools--read-file
           (lambda (value)
             (setq result (magent-test--strip-read-revision
                           (magent-test-tool-output value))))
           tmpfile "disk")
          (should
           (string-prefix-p
            (concat
             "[read_file: source=disk; modified=false; "
             "lines=1-2; total_lines=5; has_more=true; "
             "next_start_line=3]\n")
            result))
          (should (string-match-p "line-2-" result))
          (should-not (string-match-p "line-3-" result))
          (should (< (length result)
                     magent-tools--read-file-page-max-characters)))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-read-file-rejects-invalid-line-range ()
  "Test read_file rejects invalid line range arguments clearly."
  (require 'magent-tools)
  (let ((tmpfile (make-temp-file "magent-invalid-range-read-")))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "one\ntwo\n"))
          (dolist (args '((0 nil) (-1 nil) ("1" nil)))
            (let (result)
              (magent-tools--read-file
               (lambda (value) (setq result (magent-test-tool-output value)))
               tmpfile "disk" (car args) (cadr args))
              (should (string-match-p "start_line must be a positive integer"
                                      result))))
          (dolist (args '((1 0) (1 -1) (1 "2")))
            (let (result)
              (magent-tools--read-file
               (lambda (value) (setq result (magent-test-tool-output value)))
               tmpfile "disk" (car args) (cadr args))
              (should (string-match-p "line_count must be a positive integer"
                                      result)))))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-read-schema-requires-source ()
  "Test read_file exposes explicit source and range arguments."
  (require 'magent-tools)
  (should
   (equal (mapcar (lambda (spec) (plist-get spec :name))
                  (gptel-tool-args magent-tools--read-file-tool))
          '("path" "source" "start_line" "line_count" "reason"))))

(ert-deftest magent-test-tools-read-file-relative-to-project-root ()
  "Test read_file resolves relative paths against the project root."
  (require 'magent-tools)
  (let* ((tmpdir (make-temp-file "magent-root-" t))
         (default-directory "/tmp/")
         (relative-path "notes.txt")
         (target (expand-file-name relative-path tmpdir))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file target
            (insert "root-relative"))
          (let ((magent-project-root-function (lambda () tmpdir)))
            (magent-tools--read-file
             (lambda (r)
               (setq result (magent-test--strip-read-revision
                             (magent-test-tool-output r))))
             relative-path "disk"))
          (should
           (equal result
                  (concat
                   "[read_file: source=disk; modified=false; "
                   "lines=1-1; total_lines=1; has_more=false]\n"
                   "root-relative"))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-tools-read-file-nonexistent ()
  "Test read_file with non-existent file returns error."
  (require 'magent-tools)
  (let ((result nil))
    (magent-tools--read-file
     (lambda (r) (setq result (magent-test-tool-output r)))
     "/tmp/magent-nonexistent-file-xyz" "disk")
    (should (string-match-p "Error" result))))

(ert-deftest magent-test-tools-read-file-null-path ()
  "Test read_file rejects JSON null path values clearly."
  (require 'magent-tools)
  (let ((result nil))
    (magent-tools--read-file
     (lambda (r) (setq result (magent-test-tool-output r))) :null "disk")
    (should
     (string-match-p "Missing required argument .*path" result))))

(ert-deftest magent-test-edit-buffer-action-saves-visiting-target-before-submitting ()
  "An explicit edit saves the selected file and binds the turn to that path."
  (require 'magent-action-builtins)
  (let* ((magent-action--registry nil)
         (magent-session-directory (make-temp-file "magent-edit-sessions-" t))
         (magent-action--active-invocations (make-hash-table :test #'equal))
         (path (file-truename (make-temp-file "magent-edit-target-" nil nil "old")))
         (other (make-temp-file "magent-other-target-" nil nil "old"))
         (buffer (find-file-noselect path))
         (runtime (magent-runtime-session-create
                   :scope 'global :magent-session (magent-session-create)))
         options)
    (unwind-protect
        (progn
          (magent-action-builtins-register nil)
          (cl-letf (((symbol-function 'magent-runtime-ensure-initialized) #'ignore)
                    ((symbol-function 'magent-runtime-prepare-context) #'ignore)
                    ((symbol-function 'magent-runtime-context-scope)
                     (lambda () 'global))
                    ((symbol-function 'magent-runtime-session-current)
                     (lambda (&optional _scope) runtime))
                    ((symbol-function 'magent-runtime-submit)
                     (lambda (_runtime _prompt &rest kwargs)
                       (setq options kwargs)
                       (funcall (plist-get kwargs :on-complete)
                                'completed (magent-execution-result-completed "ok"))
                       "edit-submission")))
            (with-current-buffer buffer
              (erase-buffer)
              (insert "saved user text")
              (let ((invocation (magent-action-run
                                 "edit-buffer" :argument "Make the requested change"
                                 :on-complete #'ignore)))
                (ert-info ((magent-execution-result-content-string
                            (magent-action-invocation-result invocation)))
                  (should (eq (magent-action-invocation-status invocation)
                              'completed))))
              (should-not (buffer-modified-p))))
          (should (equal (with-temp-buffer
                           (insert-file-contents path)
                           (buffer-string))
                         "saved user text"))
          (should (equal (plist-get options :tools) '(read_file edit_file write_file)))
          (let ((magent-tools--request-context
                 (magent-request-context-create
                  :edit-target (plist-get options :edit-target)))
                result)
            (magent-tools--edit-file (lambda (value) (setq result value))
                                     other "old" "new"
                                     (magent-tools--file-revision other))
            (should (string-match-p "wrong_edit_target" (magent-test-tool-output result)))
            (magent-tools--edit-file (lambda (value) (setq result value))
                                     path "saved user text" "agent edit"
                                     (magent-tools--file-revision path))
            (should (magent-tool-result-success-p result))
            (should (equal (with-current-buffer buffer (buffer-string)) "agent edit"))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-file path)
      (delete-file other)
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-tools-edit-buffer-bounds-and-revisions ()
  "The live edit is exact, range-bound, and revision-checked."
  (require 'magent-tools)
  (with-temp-buffer
    (insert "same\nsame")
    (let* ((target (magent-edit-target-create
                    :buffer (current-buffer) :begin 6 :end 10))
           (magent-tools--request-context
            (magent-request-context-create :edit-target target))
           (revision (magent-tools-buffer-revision))
           result)
      (magent-tools--edit-buffer (lambda (value) (setq result value))
                                 "same" "expanded" revision)
      (should (magent-tool-result-success-p result))
      (should (equal (buffer-string) "same\nexpanded"))
      (magent-tools--edit-buffer (lambda (value) (setq result value))
                                 "expanded" "stale" revision)
      (should (string-match-p "stale_revision" (magent-test-tool-output result)))
      (magent-tools--edit-buffer (lambda (value) (setq result value))
                                 "expanded" "" (magent-tools-buffer-revision))
      (should (magent-tool-result-success-p result))
      (magent-tools--edit-buffer (lambda (value) (setq result value))
                                 "" "filled" (magent-tools-buffer-revision))
      (should (magent-tool-result-success-p result))
      (should (equal (buffer-string) "same\nfilled")))))

(ert-deftest magent-test-tools-save-file-buffer-checks-approved-live-revision ()
  "Save approval is one-shot and cannot save text changed while waiting."
  (require 'magent-tool-orchestrator)
  (let* ((path (file-truename (make-temp-file "magent-save-target-" nil nil "disk")))
         (buffer (find-file-noselect path))
         (magent-bypass-permission t)
         approval-request approval result)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-approval-request)
                   (lambda (request callback)
                     (setq approval-request request approval callback))))
          (cl-labels
              ((request-save ()
                 (magent-tool-orchestrator-handle-tool-calls
                  (magent-tool-orchestrator-create
                   :file-arg-index-function #'magent-agent-loop-find-file-arg-index
                   :run-tool-function
                   (lambda (tool callback values _identity)
                     (apply (gptel-tool-function tool) callback values)))
                  (list (list magent-tools--save-file-buffer-tool
                              (list path (magent-tools-buffer-revision buffer))
                              (lambda (reply) (setq result reply)))))))
            (with-current-buffer buffer (goto-char (point-max)) (insert " one"))
            (request-save)
            (should (eq (plist-get approval-request :approval-policy) 'once-only))
            (should-not result)
            (with-current-buffer buffer (insert " two"))
            (funcall approval 'allow-once)
            (should (string-match-p "stale_revision" result))
            (should (equal (with-temp-buffer
                             (insert-file-contents path)
                             (buffer-string))
                           "disk"))
            (request-save)
            (funcall approval 'allow-once)
            (should (string-match-p "Read from disk before editing" result))
            (should-not (buffer-modified-p buffer))
            (should (equal (with-temp-buffer
                             (insert-file-contents path)
                             (buffer-string))
                           "disk one two"))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-file path))))

(ert-deftest magent-test-tools-write-file ()
  "Test write_file tool implementation."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-write-"))
         (result nil))
    (unwind-protect
        (progn
          (magent-tools--write-file (lambda (r) (setq result (magent-test-tool-output r)))
                                    tmpfile "new content"
                                    (magent-tools--file-revision tmpfile))
          (should (string-match-p "Successfully" result))
          (should (equal (with-temp-buffer
                           (insert-file-contents tmpfile)
                           (buffer-string))
                         "new content")))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-write-file-creates-dirs ()
  "Test write_file creates parent directories."
  (require 'magent-tools)
  (let* ((tmpdir (make-temp-file "magent-dir-" t))
         (filepath (expand-file-name "sub/dir/test.txt" tmpdir))
         (result nil))
    (unwind-protect
        (progn
          (magent-tools--write-file (lambda (r) (setq result (magent-test-tool-output r)))
                                    filepath "nested content" "absent")
          (should (string-match-p "Successfully" result))
          (should (file-exists-p filepath)))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-tools-write-file-preserves-old-file-on-rename-error ()
  "Test atomic write failure preserves the old file and removes its temp file."
  (require 'magent-tools)
  (let* ((tmpdir (make-temp-file "magent-atomic-write-" t))
         (path (expand-file-name "target.txt" tmpdir))
         result)
    (unwind-protect
        (progn
          (with-temp-file path
            (insert "old content"))
          (cl-letf (((symbol-function 'rename-file)
                     (lambda (&rest _args)
                       (error "simulated rename failure"))))
            (magent-tools--write-file
             (lambda (value) (setq result (magent-test-tool-output value)))
             path "new content" (magent-tools--file-revision path)))
          (should (string-match-p "simulated rename failure" result))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents path)
                    (buffer-string))
                  "old content"))
          (should
           (equal (directory-files tmpdir nil directory-files-no-dot-files-regexp)
                  '("target.txt"))))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-tools-write-file-relative-to-project-root ()
  "Test write_file resolves relative output paths against the project root."
  (require 'magent-tools)
  (let* ((tmpdir (make-temp-file "magent-root-" t))
         (default-directory "/tmp/")
         (relative-path "nested/out.txt")
         (target (expand-file-name relative-path tmpdir))
         (result nil))
    (unwind-protect
        (progn
          (let ((magent-project-root-function (lambda () tmpdir)))
            (magent-tools--write-file (lambda (r) (setq result (magent-test-tool-output r)))
                                      relative-path "root-write" "absent"))
          (should (string-match-p "Successfully" result))
          (should (equal (with-temp-buffer
                           (insert-file-contents target)
                           (buffer-string))
                         "root-write")))
      (delete-directory tmpdir t))))

(ert-deftest magent-test-tools-write-file-rejects-dirty-visiting-buffer ()
  "Test write_file never bypasses unsaved live-buffer contents."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-write-conflict-"))
         (buffer nil)
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "disk content"))
          (setq buffer (find-file-noselect tmpfile t))
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert " plus unsaved"))
          (magent-tools--write-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "replacement" (magent-tools--file-revision tmpfile))
          (should (string-match-p "buffer_conflict" result))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "disk content"))
          (with-current-buffer buffer
            (should (equal (buffer-string) "disk content plus unsaved"))
            (should (buffer-modified-p))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-write-file-keeps-clean-buffer-synchronized ()
  "Test write_file updates and saves a clean visiting buffer."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-write-buffer-"))
         (buffer nil)
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "old"))
          (setq buffer (find-file-noselect tmpfile t))
          (magent-tools--write-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "new" (magent-tools--file-revision tmpfile))
          (should (string-match-p "Successfully" result))
          (with-current-buffer buffer
            (should (equal (buffer-string) "new"))
            (should-not (buffer-modified-p)))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "new")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-write-file-rejects-clean-stale-visiting-buffer ()
  "Test write_file does not overwrite a disk change behind a clean buffer."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-write-stale-"))
         (buffer nil)
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "old buffer text"))
          (setq buffer (find-file-noselect tmpfile t))
          (let ((expected (magent-tools--file-revision tmpfile)))
            (with-temp-file tmpfile
            (insert "new disk text"))
            (with-current-buffer buffer
              (set-visited-file-modtime (seconds-to-time 0)))
            (magent-tools--write-file
             (lambda (value) (setq result (magent-test-tool-output value)))
             tmpfile "replacement" expected))
          (should (string-match-p "stale_revision" result))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "new disk text"))
          (with-current-buffer buffer
            (should (equal (buffer-string) "old buffer text"))
            (should-not (buffer-modified-p))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file ()
  "Test edit_file tool implementation."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "hello world"))
          (magent-tools--edit-file (lambda (r) (setq result (magent-test-tool-output r)))
                                   tmpfile "hello" "goodbye"
                                   (magent-tools--file-revision tmpfile))
          (should (string-match-p "Successfully" result))
          (should (equal (with-temp-buffer
                           (insert-file-contents tmpfile)
                           (buffer-string))
                         "goodbye world")))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file-not-found ()
  "Test edit_file when old_text is not found."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "hello world"))
          (magent-tools--edit-file (lambda (r) (setq result (magent-test-tool-output r)))
                                   tmpfile "nonexistent" "replacement"
                                   (magent-tools--file-revision tmpfile))
          (should (string-match-p "not found" result)))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file-rejects-stale-revision ()
  "Test edit_file cannot apply a patch to disk state it did not read."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-revision-"))
         expected result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "original text"))
          (setq expected (magent-tools--file-revision tmpfile))
          (with-temp-file tmpfile
            (insert "concurrent text"))
          (magent-tools--edit-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "original" "replacement" expected)
          (should (string-match-p "stale_revision" result))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "concurrent text")))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file-multiple-matches ()
  "Test edit_file when old_text appears multiple times."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "hello hello hello"))
          (magent-tools--edit-file (lambda (r) (setq result (magent-test-tool-output r)))
                                   tmpfile "hello" "bye"
                                   (magent-tools--file-revision tmpfile))
          (should (string-match-p "found 3 times" result)))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file-rejects-dirty-visiting-buffer ()
  "Test edit_file never bypasses unsaved live-buffer contents."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-conflict-"))
         (buffer nil)
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "hello disk"))
          (setq buffer (find-file-noselect tmpfile t))
          (with-current-buffer buffer
            (erase-buffer)
            (insert "hello live"))
          (magent-tools--edit-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "hello" "goodbye" (magent-tools--file-revision tmpfile))
          (should (string-match-p "buffer_conflict" result))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "hello disk"))
          (with-current-buffer buffer
            (should (equal (buffer-string) "hello live"))
            (should (buffer-modified-p))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file-keeps-clean-buffer-synchronized ()
  "Test edit_file updates and saves a clean visiting buffer."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-buffer-"))
         (buffer nil)
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "hello world"))
          (setq buffer (find-file-noselect tmpfile t))
          (magent-tools--edit-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "hello" "goodbye" (magent-tools--file-revision tmpfile))
          (should (string-match-p "Successfully" result))
          (with-current-buffer buffer
            (should (equal (buffer-string) "goodbye world"))
            (should-not (buffer-modified-p)))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "goodbye world")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-edit-file-refreshes-clean-stale-buffer ()
  "Test edit_file safely refreshes a clean buffer after a disk change."
  (require 'magent-tools)
  (let* ((tmpfile (make-temp-file "magent-edit-stale-"))
         (buffer nil)
         major-mode-before
         before-revert-ran
         after-revert-ran
         result)
    (unwind-protect
        (progn
          (with-temp-file tmpfile
            (insert "hello old"))
          (setq buffer (find-file-noselect tmpfile t))
          (with-temp-file tmpfile
            (insert "hello changed on disk"))
          (with-current-buffer buffer
            (setq major-mode-before major-mode)
            (set-visited-file-modtime (seconds-to-time 0))
            (add-hook 'before-revert-hook
                      (lambda () (setq before-revert-ran t)) nil t)
            (add-hook 'after-revert-hook
                      (lambda () (setq after-revert-ran t)) nil t))
          (magent-tools--edit-file
           (lambda (value) (setq result (magent-test-tool-output value)))
           tmpfile "changed" "updated" (magent-tools--file-revision tmpfile))
          (should (string-match-p "Successfully" result))
          (should-not before-revert-ran)
          (should-not after-revert-ran)
          (with-current-buffer buffer
            (should (equal (buffer-string) "hello updated on disk"))
            (should (eq major-mode major-mode-before))
            (should-not (buffer-modified-p))
            (should (verify-visited-file-modtime buffer)))
          (should
           (equal (with-temp-buffer
                    (insert-file-contents tmpfile)
                    (buffer-string))
                  "hello updated on disk")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-file tmpfile))))

(ert-deftest magent-test-tools-catalog-is-canonical-and-unique ()
  "Test every catalog entry owns name, tool, permission, and locality."
  (require 'magent-tools)
  (let ((names (mapcar (lambda (entry) (plist-get entry :name))
                       magent-tools-catalog)))
    (should (= (length names) (length (delete-dups (copy-sequence names)))))
    (dolist (entry magent-tools-catalog)
      (should (equal (gptel-tool-name (plist-get entry :tool))
                     (plist-get entry :name)))
      (should (memq (plist-get entry :permission)
                    magent-permission-keys))
      (should (memq (plist-get entry :locality)
                    '(local tramp-file project-process))))))

(ert-deftest magent-test-agent-loop-tools-for-provider-json-sanitizes-schema ()
  "Test gptel tool schemas are safe for strict JSON serialization."
  (require 'magent-agent-loop)
  (let* ((tools
          (magent-agent-loop-tools-for-provider
           (list
            (gptel-make-tool
             :name "emacs_eval"
             :description "Eval"
             :args '((:name "sexp" :type string :description "Expression")
                     (:name "timeout" :type integer
                            :description "Timeout" :optional t))
             :function #'ignore
             :async t))))
         (tool (car tools))
         (args (gptel-tool-args tool)))
    (should (equal (plist-get (car args) :type) "string"))
    (should (equal (plist-get (cadr args) :type) "integer"))
    (if (fboundp 'json-serialize)
        (json-serialize (vconcat args)
                        :null-object :null
                        :false-object :json-false)
      (let ((json-null :null)
            (json-false :json-false))
        (json-encode (vconcat args))))))

(ert-deftest magent-test-permission-prompt-choice-once-allow ()
  "Test tool confirmation accepts a one-time allow choice."
  (require 'magent-tool-orchestrator)
  (require 'magent-permission)
  (magent-permission-clear-session-overrides)
  (let ((result nil)
        (tool-ran nil)
        (tool (gptel-make-tool
               :name "bash"
               :args (list '(:name "command" :type string))
               :function (lambda (_command) "ok")
               :async nil)))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (apply fn args)))
              ((symbol-function 'magent-approval-request)
               (lambda (_request cb)
                 (funcall cb 'allow-once))))
      (magent-tool-orchestrator-handle-tool-calls
       (magent-tool-orchestrator-create
        :permission '((bash . ask))
        :run-tool-function
        (lambda (_tool-spec cb arg-values _resource-identity)
          (setq tool-ran (car arg-values))
          (funcall cb (magent-test-tool-result "ok")))
        :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
        :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
       (list (list tool (list "echo hi") (lambda (r) (setq result r))))))
    (should (equal tool-ran "echo hi"))
    (should (equal result "ok"))
    (should (null (magent-permission-session-override 'bash)))))

(ert-deftest magent-test-permission-prompt-choice-once-deny ()
  "Test tool confirmation accepts a one-time deny choice."
  (require 'magent-tool-orchestrator)
  (require 'magent-permission)
  (magent-permission-clear-session-overrides)
  (let ((result nil)
        (tool-ran nil)
        (tool (gptel-make-tool
               :name "bash"
               :args (list '(:name "command" :type string))
               :function (lambda (_command)
                           (setq tool-ran t)
                           "ok")
               :async nil)))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (apply fn args)))
              ((symbol-function 'magent-approval-request)
               (lambda (_request cb)
                 (funcall cb 'deny-once))))
      (magent-tool-orchestrator-handle-tool-calls
       (magent-tool-orchestrator-create
        :permission '((bash . ask))
        :run-tool-function
        (lambda (tool-spec cb arg-values _resource-identity)
          (setq tool-ran t)
          (funcall cb (apply (gptel-tool-function tool-spec) arg-values)))
        :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
        :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
       (list (list tool (list "echo hi") (lambda (r) (setq result r))))))
    (should-not tool-ran)
    (should (string-match-p "denied by user" result))
    (should (null (magent-permission-session-override 'bash)))))

(ert-deftest magent-test-permission-prompt-choice-always-allow ()
  "Test tool confirmation persists an always-allow choice."
  (require 'magent-tool-orchestrator)
  (require 'magent-permission)
  (magent-permission-clear-session-overrides)
  (let ((result nil)
        (tool-ran nil)
        (tool (gptel-make-tool
               :name "bash"
               :args (list '(:name "command" :type string))
               :function (lambda (_command) "ok")
               :async nil)))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (apply fn args)))
              ((symbol-function 'magent-approval-request)
               (lambda (_request cb)
                 (funcall cb 'allow-session))))
      (magent-tool-orchestrator-handle-tool-calls
       (magent-tool-orchestrator-create
        :permission '((bash . ask))
        :run-tool-function
        (lambda (_tool-spec cb arg-values _resource-identity)
          (setq tool-ran (car arg-values))
          (funcall cb (magent-test-tool-result "ok")))
        :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
        :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
       (list (list tool (list "echo hi") (lambda (r) (setq result r))))))
    (should (equal tool-ran "echo hi"))
    (should (equal result "ok"))
    (should (eq (magent-permission-session-override 'bash) 'allow))
    (magent-permission-clear-session-overrides)))

(ert-deftest magent-test-emacs-eval-approval-is-once-only-and-not-bypassable ()
  "Eval prompts per invocation despite allow rules, bypass, or session choice."
  (require 'magent-tool-orchestrator)
  (let* ((session (magent-session-create :id "eval-once-only"))
         (context (magent-request-context-create
                   :session session :approval-session session))
         (magent-bypass-permission t)
         (tool-ran nil)
         captured-request result
         (tool (gptel-make-tool
                :name "emacs_eval"
                :args (list '(:name "sexp" :type string))
                :function #'ignore
                :async t)))
    (cl-letf (((symbol-function 'magent-approval-request)
               (lambda (request callback)
                 (setq captured-request request)
                 ;; Even a custom provider returning the disallowed persistent
                 ;; choice must be downgraded by the orchestrator.
                 (funcall callback 'allow-session))))
      (magent-tool-orchestrator-handle-tool-calls
       (magent-tool-orchestrator-create
        :permission '((emacs_eval . allow) (* . allow))
        :request-context context
        :run-tool-function
        (lambda (_tool-spec callback arg-values _resource-identity)
          (setq tool-ran (car arg-values))
          (funcall callback (magent-test-tool-result "42")))
        :args-to-plist-function (lambda (_spec values) values)
        :summarize-function (lambda (values _spec) (car values)))
       (list (list tool '("(+ 20 22)")
                   (lambda (value) (setq result value))))))
    (should (equal tool-ran "(+ 20 22)"))
    (should (equal result "42"))
    (should (eq (plist-get captured-request :approval-policy) 'once-only))
    (should-not (magent-permission-session-override 'emacs_eval session))))

(ert-deftest magent-test-permission-prompt-choice-always-deny ()
  "Test tool confirmation persists an always-deny choice."
  (require 'magent-tool-orchestrator)
  (require 'magent-permission)
  (magent-permission-clear-session-overrides)
  (let ((result nil)
        (tool-ran nil)
        (tool (gptel-make-tool
               :name "bash"
               :args (list '(:name "command" :type string))
               :function (lambda (_command)
                           (setq tool-ran t)
                           "ok")
               :async nil)))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (apply fn args)))
              ((symbol-function 'magent-approval-request)
               (lambda (_request cb)
                 (funcall cb 'deny-session))))
      (magent-tool-orchestrator-handle-tool-calls
       (magent-tool-orchestrator-create
        :permission '((bash . ask))
        :run-tool-function
        (lambda (tool-spec cb arg-values _resource-identity)
          (setq tool-ran t)
          (funcall cb (apply (gptel-tool-function tool-spec) arg-values)))
        :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
        :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
       (list (list tool (list "echo hi") (lambda (r) (setq result r))))))
    (should-not tool-ran)
    (should (string-match-p "denied by user" result))
    (should (eq (magent-permission-session-override 'bash) 'deny))
    (magent-permission-clear-session-overrides)))

(ert-deftest magent-test-permission-bypass-skips-deny-and-prompt ()
  "Test bypass config executes tool calls without prompting."
  (require 'magent-tool-orchestrator)
  (require 'magent-permission)
  (magent-permission-clear-session-overrides)
  (let ((magent-bypass-permission t)
        (result nil)
        (tool-ran nil)
        (tool (gptel-make-tool
               :name "bash"
               :args (list '(:name "command" :type string))
               :function (lambda (_command) "ok")
               :async nil)))
    (unwind-protect
        (progn
          (magent-permission-set-session-override 'bash 'deny)
          (cl-letf (((symbol-function 'magent-approval-request)
                     (lambda (&rest _)
                       (ert-fail "bypass should not prompt for approval"))))
            (magent-tool-orchestrator-handle-tool-calls
             (magent-tool-orchestrator-create
              :permission '((bash . ask))
              :run-tool-function
              (lambda (_tool-spec cb arg-values _resource-identity)
                (setq tool-ran (car arg-values))
                (funcall cb (magent-test-tool-result "ok")))
              :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
              :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
             (list (list tool (list "echo hi")
                         (lambda (r) (setq result r)))))))
      (magent-permission-clear-session-overrides))
    (should (equal tool-ran "echo hi"))
    (should (equal result "ok"))))

(ert-deftest magent-test-permission-bypass-is-applied-per-call-in-mixed-batch ()
  "Bypass auto-allows ordinary siblings while prompting once-only eval."
  (require 'magent-tool-orchestrator)
  (let* ((magent-bypass-permission t)
         (bash (gptel-make-tool
                :name "bash"
                :args (list '(:name "command" :type string))
                :function #'ignore :async t))
         (eval (gptel-make-tool
                :name "emacs_eval"
                :args (list '(:name "sexp" :type string))
                :function #'ignore :async t))
         prompts
         runs
         results)
    (cl-letf (((symbol-function 'magent-approval-request)
               (lambda (request callback)
                 (push (plist-get request :tool-name) prompts)
                 (funcall callback 'allow-once))))
      (magent-tool-orchestrator-handle-tool-calls
       (magent-tool-orchestrator-create
        :permission '((bash . deny) (emacs_eval . deny) (* . deny))
        :run-tool-function
        (lambda (tool callback _args _resource-identity)
          (push (gptel-tool-name tool) runs)
          (funcall callback
                   (magent-test-tool-result (gptel-tool-name tool)))))
       (list
        (list bash '("pwd") (lambda (value) (push value results)))
        (list eval '("(+ 1 1)") (lambda (value) (push value results))))))
    (should (equal prompts '("emacs_eval")))
    (should (equal (sort runs #'string<) '("bash" "emacs_eval")))
    (should (equal (sort results #'string<) '("bash" "emacs_eval")))))

(ert-deftest magent-test-local-approval-drop-cancels-stale-prompt ()
  "Test dropping a queued local approval prevents any later prompt."
  (require 'magent-approval)
  (let ((magent-approval-provider-function #'magent-approval-local-request)
        (magent-approval--pending-requests (make-hash-table :test 'equal))
        (magent-approval--completed-requests (make-hash-table :test 'equal))
        (magent-approval--local-prompt-timers (make-hash-table :test 'equal))
        (magent-approval-state-change-functions nil)
        (scheduled nil)
        (cancelled nil)
        (prompted nil)
        (decision nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (setq scheduled (lambda () (apply fn args)))
                 'fake-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer)
                 (setq cancelled timer)))
              ((symbol-function 'read-char-choice)
               (lambda (&rest _args)
                 (setq prompted t)
                 ?y)))
      (magent-approval-request
       '(:request-id "req-local" :tool-name "bash" :summary "echo hi")
       (lambda (value) (setq decision value)))
      (should (equal (gethash "req-local" magent-approval--local-prompt-timers)
                     'fake-timer))
      (should (= (magent-approval-drop-requests) 1))
      (funcall scheduled))
    (should (eq cancelled 'fake-timer))
    (should-not prompted)
    (should-not decision)
    (should-not (magent-approval-pending-request "req-local"))))

(ert-deftest magent-test-emacs-eval-live-cancel-cleanup-prevents-late-callback ()
  "Test cancelling live eval before its timer fires suppresses the callback."
  (require 'magent-tools)
  (let ((quit-flag nil)
        (registered-cleanup nil)
        (scheduled nil)
        (cancelled nil)
        (callback-result nil)
        (thread-object 'fake-thread)
        (signaled nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest _args)
                 (setq scheduled fn)
                 'fake-timer))
              ((symbol-function 'make-thread)
               (lambda (_fn &optional _name)
                 thread-object))
              ((symbol-function 'thread-live-p)
               (lambda (thread)
                 (eq thread thread-object)))
              ((symbol-function 'thread-signal)
               (lambda (thread signal data)
                 (setq signaled (list thread signal data))))
              ((symbol-function 'cancel-timer)
               (lambda (timer)
                 (setq cancelled timer))))
      (let ((magent-tools--register-cancel
             (lambda (cleanup)
               (setq registered-cleanup cleanup))))
        (magent-tools--emacs-eval-live
         (lambda (result)
           (setq callback-result result))
         "(+ 1 2)")
        (should (functionp registered-cleanup))
        (let ((inhibit-quit t))
          (funcall registered-cleanup)
          (should (eq cancelled 'fake-timer))
          (should (equal signaled '(fake-thread quit nil)))
          (should-not quit-flag))
        (funcall scheduled)))
    (should-not callback-result)))

(ert-deftest magent-test-emacs-eval-live-timeout-interrupts-worker ()
  "Test live eval timeout signals the worker thread and returns a timeout."
  (require 'magent-tools)
  (let ((scheduled nil)
        (callback-result nil)
        (thread-object 'fake-thread)
        (signaled nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest _args)
                 (setq scheduled fn)
                 'fake-timer))
              ((symbol-function 'make-thread)
               (lambda (_fn &optional _name)
                 thread-object))
              ((symbol-function 'thread-live-p)
               (lambda (thread)
                 (eq thread thread-object)))
              ((symbol-function 'thread-signal)
               (lambda (thread signal data)
                 (setq signaled (list thread signal data))))
              ((symbol-function 'cancel-timer) #'ignore))
      (magent-tools--emacs-eval-live
       (lambda (result)
         (setq callback-result (magent-test-tool-output result)))
       "(+ 1 2)"
       1)
      (should (functionp scheduled))
      (funcall scheduled))
    (should (equal signaled '(fake-thread quit nil)))
    (should (equal callback-result "Error: Evaluation timed out"))))

(ert-deftest magent-test-emacs-eval-live-worker-suppresses-debugger-settings ()
  "Test worker errors are tool results even when caller debugging is enabled."
  (require 'magent-tools)
  (let (worker callback-result timeout-timer)
    (cl-letf (((symbol-function 'make-thread)
               (lambda (function &optional _name)
                 (setq worker function)
                 'fake-thread))
              ((symbol-function 'thread-live-p) (lambda (_thread) nil))
              ((symbol-function 'run-at-time)
               (lambda (seconds _repeat function &rest _args)
                 (if (zerop seconds)
                     (funcall function)
                   (setq timeout-timer function))
                 'fake-timer))
              ((symbol-function 'cancel-timer) #'ignore))
      (let ((debug-on-error t)
            (debug-on-quit t)
            (debug-on-signal t))
        (magent-tools--emacs-eval-live
         (lambda (result)
           (setq callback-result (magent-test-tool-output result)))
         "(error \"worker boom\")")
        (should (functionp worker))
        (funcall worker)))
    (should (functionp timeout-timer))
    (should (string-match-p "worker boom" callback-result))))

(ert-deftest magent-test-emacs-eval-live-fallback-suppresses-debugger-settings ()
  "Test fallback evaluation also ignores interactive debugger variables."
  (require 'magent-tools)
  (let ((real-fboundp (symbol-function 'fboundp))
        callback-result)
    (cl-letf (((symbol-function 'fboundp)
               (lambda (symbol)
                 (and (not (eq symbol 'make-thread))
                      (funcall real-fboundp symbol))))
              ((symbol-function 'run-at-time)
               (lambda (seconds _repeat function &rest _args)
                 (when (zerop seconds) (funcall function))
                 'fake-timer))
              ((symbol-function 'cancel-timer) #'ignore))
      (let ((debug-on-error t)
            (debug-on-quit t)
            (debug-on-signal t))
        (magent-tools--emacs-eval-live
         (lambda (result)
           (setq callback-result (magent-test-tool-output result)))
         "(error \"fallback boom\")")))
    (should (string-match-p "fallback boom" callback-result))))

(defun magent-test--await-tool-callback (starter &optional timeout)
  "Run STARTER with a callback and wait up to TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout 5)))
        done result)
    (funcall starter (lambda (value) (setq result value done t)))
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should done)
    result))

(ert-deftest magent-test-emacs-eval-runs-in-fresh-child-process ()
  "Child eval returns values and does not retain globals between calls."
  (let ((first
         (magent-test--await-tool-callback
          (lambda (callback)
            (magent-tools--emacs-eval
             callback "(progn (setq magent-child-probe 42) magent-child-probe)"))))
        (second
         (magent-test--await-tool-callback
          (lambda (callback)
            (magent-tools--emacs-eval
             callback "(boundp 'magent-child-probe)")))))
    (should (equal (magent-test-tool-output first) "42"))
    (should (equal (magent-test-tool-output second) "nil"))))

(ert-deftest magent-test-emacs-eval-launches-locally-with-remote-project-data ()
  "A remote project root reaches child Emacs as data, not process locality."
  (require 'magent-tools)
  (let* ((remote-root "/ssh:test.invalid:/srv/project/")
         (magent-tools--request-context
          (magent-request-context-create
           :scope remote-root :project-root remote-root))
         (original-make-process (symbol-function 'make-process))
         launch-directory
         result)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq launch-directory default-directory)
                 (apply original-make-process args))))
      (setq result
            (magent-test--await-tool-callback
             (lambda (callback)
               (magent-tools--emacs-eval callback "default-directory")))))
    (should-not (file-remote-p launch-directory))
    (should (equal (magent-test-tool-output result)
                   (prin1-to-string remote-root)))))

(ert-deftest magent-test-emacs-eval-child-crash-is-a-tool-failure ()
  "Killing the disposable child does not terminate the test Emacs."
  (let ((result
         (magent-test--await-tool-callback
          (lambda (callback)
            (magent-tools--emacs-eval callback "(kill-emacs 17)")))))
    (should-not (magent-tool-result-success-p result))
    (should (string-match-p "exited without a result"
                            (magent-test-tool-output result)))
    (should (= (+ 20 22) 42))))

(ert-deftest magent-test-emacs-eval-child-timeout-is-contained ()
  "A non-yielding child form is killed at the host deadline."
  (let ((result
         (magent-test--await-tool-callback
          (lambda (callback)
            (magent-tools--emacs-eval callback "(while t)" 0.1)) 3)))
    (should-not (magent-tool-result-success-p result))
    (should (string-match-p "timed out" (magent-test-tool-output result)))
    (should (= (+ 1 1) 2))))

(ert-deftest magent-test-emacs-read-is-fixed-read-only-live-inspection ()
  "Structured live reads preserve buffer state and expose no arbitrary form."
  (require 'magent-tools)
  (let ((buffer (generate-new-buffer " *magent-emacs-read*"))
        context hook-info unsupported)
    (unwind-protect
        (with-current-buffer buffer
          (insert "alpha\nbeta\ngamma\n")
          (goto-char 8)
          (narrow-to-region 7 12)
          (setq-local after-save-hook '(ignore whitespace-cleanup))
          (let ((original-point (point))
                (original-min (point-min))
                (original-max (point-max))
                (magent-tools--request-context
                 (magent-request-context-create
                  :origin-buffer-name (buffer-name buffer))))
            (magent-tools--emacs-read
             (lambda (value)
               (setq context
                     (read (magent-test-tool-output value))))
             "current_context")
            (magent-tools--emacs-read
             (lambda (value)
               (setq hook-info
                     (read (magent-test-tool-output value))))
             "hook_members" "after-save-hook")
            (magent-tools--emacs-read
             (lambda (value)
               (setq unsupported (magent-test-tool-output value)))
             "eval" "(erase-buffer)")
            (should (equal (plist-get context :buffer) (buffer-name buffer)))
            (should (plist-get context :narrowed))
            (should (plist-get hook-info :local))
            (should (equal (plist-get hook-info :members)
                           '("ignore" "whitespace-cleanup")))
            (should (string-match-p "unsupported emacs_read operation"
                                    unsupported))
            (should (= (point) original-point))
            (should (= (point-min) original-min))
            (should (= (point-max) original-max))
            (should (equal (buffer-string) "beta\n"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-emacs-read-rejects-missing-explicit-buffer-target ()
  "buffer_info never substitutes the origin for a missing explicit target."
  (require 'magent-tools)
  (let ((origin (generate-new-buffer " *magent-buffer-origin*"))
        result)
    (unwind-protect
        (let ((magent-tools--request-context
               (magent-request-context-create
                :origin-buffer-name (buffer-name origin))))
          (magent-tools--emacs-read
           (lambda (value) (setq result (magent-test-tool-output value)))
           "buffer_info" " *magent-definitely-missing-buffer*")
          (should (string-match-p "buffer_not_found" result))
          (should-not (string-match-p (regexp-quote (buffer-name origin))
                                      result)))
      (kill-buffer origin))))

;; ──────────────────────────────────────────────────────────────────────
;;; UI/session regression tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-audit-record-appends-jsonl ()
  "Test a file audit destination receives appended JSONL records."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session (magent-session-create)))
    (unwind-protect
        (progn
          (magent-audit-record 'permission-decision
                               :decision 'allow
                               :decision-source 'bypass)
          (magent-audit-record 'permission-decision
                               :decision 'deny
                               :decision-source 'file-rule-deny)
          (magent-audit--flush-pending)
          (should (file-exists-p magent-audit))
          (should (= (length (magent-test--read-audit-records directory)) 2)))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-relative-file-is-user-emacs-relative ()
  "Test a relative audit file is stable across buffer default directories."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-relative-" t))
         (user-emacs-directory (file-name-as-directory directory))
         (magent-audit "logs/audit.jsonl")
         (expected (expand-file-name magent-audit user-emacs-directory))
         (magent-audit-buffer-name "*magent-test-file-audit*")
         (magent-audit--pending-writes nil)
         (magent-audit--flush-timer nil))
    (unwind-protect
        (progn
          (when-let* ((buffer (get-buffer magent-audit-buffer-name)))
            (kill-buffer buffer))
          (let ((default-directory temporary-file-directory))
            (magent-audit-record 'permission-decision
                                 :decision 'allow
                                 :decision-source 'bypass))
          (magent-audit--flush-pending)
          (should (file-exists-p expected))
          (should-not (get-buffer magent-audit-buffer-name)))
      (magent-audit--flush-pending)
      (when-let* ((buffer (get-buffer magent-audit-buffer-name)))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-record-disabled-skips-write ()
  "Test nil audit recording creates neither a buffer nor a file."
  (require 'magent-audit)
  (let ((magent-audit nil)
        (magent-audit-buffer-name "*magent-test-disabled-audit*")
        (directory (make-temp-file "magent-audit-" t)))
    (unwind-protect
        (progn
          (when-let* ((buffer (get-buffer magent-audit-buffer-name)))
            (kill-buffer buffer))
          (magent-audit-record 'permission-decision
                               :decision 'allow
                               :decision-source 'bypass)
          (magent-audit--flush-pending)
          (should-not (get-buffer magent-audit-buffer-name))
          (should-not (directory-files directory nil "\\.jsonl$")))
      (when-let* ((buffer (get-buffer magent-audit-buffer-name)))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-defaults-to-live-buffer-only ()
  "Test the default destination records only in the live audit buffer."
  (require 'magent-audit)
  (let* ((magent-audit (default-value 'magent-audit))
         (magent-audit-buffer-name "*magent-test-buffer-audit*")
         (directory (make-temp-file "magent-audit-buffer-only-" t))
         (user-emacs-directory (file-name-as-directory directory))
         (magent-audit--pending-writes nil)
         buffer)
    (unwind-protect
        (progn
          (should (eq magent-audit 'buffer))
          (when-let* ((existing (get-buffer magent-audit-buffer-name)))
            (kill-buffer existing))
          (magent-audit-record 'permission-decision
                               :decision 'allow
                               :decision-source 'bypass)
          (setq buffer (get-buffer magent-audit-buffer-name))
          (should (buffer-live-p buffer))
          (should-not magent-audit--pending-writes)
          (should-not (directory-files directory nil "\\.jsonl$"))
          (with-current-buffer buffer
            (should (= (length magent-audit--live-records) 1))
            (should (= (length magent-audit--visible-records) 1))
            (should (string-match-p "permission-decision" (buffer-string)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-tool-events-redact-write-payloads ()
  "Test persisted tool audit records redact write and edit bodies."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (session (magent-session-create :id "audit-payload-session"))
         (magent--current-session session)
         (context (magent-lifecycle-events-context-create :turn-id "turn-audit"))
         (request-context
          (magent-request-context-create
           :scope 'global
           :session session
           :event-context context))
         (audit-context
          (magent-request-context-audit-snapshot request-context)))
    (unwind-protect
        (progn
          (magent-audit-enable)
          (magent-lifecycle-events-emit 'tool-call-start
					:context context
					:audit-context audit-context
					:call-id "call-write"
					:tool-name "write_file"
					:summary "notes.txt"
					:args '(:path "notes.txt" :content "super secret body"))
          (magent-lifecycle-events-emit 'tool-call-start
					:context context
					:audit-context audit-context
					:call-id "call-edit"
					:tool-name "edit_file"
					:summary "notes.txt"
					:args '(:path "notes.txt"
						      :old_text "old secret"
						      :new_text "new secret value"))
          (magent-audit--flush-pending)
          (let* ((records
                  (magent-test--read-audit-records directory))
                 (find-tool
                  (lambda (name)
                    (cl-find-if
                     (lambda (record)
                       (equal (cdr (assq 'tool_name record)) name))
                     records)))
                 (write-record (funcall find-tool "write_file"))
                 (edit-record (funcall find-tool "edit_file"))
                 (write-preview (cdr (assq 'args_preview write-record)))
                 (edit-preview (cdr (assq 'args_preview edit-record))))
            (should (equal (cdr (assq 'tool_name write-record)) "write_file"))
            (should (equal (cdr (assq 'path write-preview)) "notes.txt"))
            (should (= (cdr (assq 'content_length write-preview))
                       (length "super secret body")))
            (should-not (assq 'content write-preview))
            (should (equal (cdr (assq 'tool_name edit-record)) "edit_file"))
            (should (equal (cdr (assq 'path edit-preview)) "notes.txt"))
            (should (= (cdr (assq 'old_text_length edit-preview))
                       (length "old secret")))
            (should (= (cdr (assq 'new_text_length edit-preview))
                       (length "new secret value")))
            (should-not (assq 'old_text edit-preview))
            (should-not (assq 'new_text edit-preview))))
      (magent-audit-disable)
      (delete-directory directory t))))

(ert-deftest magent-test-audit-approval-hooks-persist-request-and-resolution ()
  "Test approval lifecycle events are persisted with decision metadata."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (session (magent-session-create :id "approval-session"))
         (magent--current-session session)
         (magent-approval-provider-function (lambda (_request) nil))
         (magent-approval--pending-requests (make-hash-table :test 'equal))
         (magent-approval--completed-requests (make-hash-table :test 'equal))
         (magent-approval-state-change-functions nil)
         (context (magent-lifecycle-events-context-create :turn-id "turn-approval"))
         (request-context
          (magent-request-context-create
           :scope 'global
           :session session
           :event-context context))
         (audit-context
          (magent-request-context-audit-snapshot request-context)))
    (unwind-protect
        (progn
          (magent-audit-enable)
          (magent-approval-request
           (list :request-id "req-1"
                 :audit-context audit-context
                 :tool-name "bash"
                 :perm-key 'bash
                 :summary "echo hi"
                 :args '(:command "echo hi"))
           #'ignore)
          (magent-approval-resolve-request "req-1" 'allow-session)
          (magent-audit--flush-pending)
          (let ((records (magent-test--read-audit-records directory)))
            (should (= (length records) 2))
            (should (equal (mapcar (lambda (record) (cdr (assq 'event record))) records)
                           '("approval-requested" "approval-resolved")))
            (should (equal (cdr (assq 'attribution_source (car records)))
                           "request-snapshot"))
            (should (equal (cdr (assq 'turn_id (car records))) "turn-approval"))
            (should (equal (cdr (assq 'decision_source (cadr records)))
                           "user-allow-session"))
            (should (equal (cdr (assq 'decision (cadr records))) "allow"))))
      (magent-audit-disable)
      (delete-directory directory t))))

(ert-deftest magent-test-audit-args-normalize-captured-project-and-home-paths ()
  "Audit argument previews never expose captured project or home prefixes."
  (require 'magent-audit)
  (let* ((project-root (make-temp-file "magent-audit-project-" t))
         (ambient-root (make-temp-file "magent-audit-ambient-" t))
         (captured-session (magent-session-create :id "captured"))
         (ambient-session (magent-session-create :id "ambient"))
         (magent-session--current-scope ambient-root)
         (magent--current-session ambient-session)
         (home-path (expand-file-name ".config/magent/audit" "~"))
         (request-context
          (magent-request-context-create
           :scope project-root
           :project-root project-root
           :session captured-session))
         (audit-context
          (magent-request-context-audit-snapshot request-context)))
    (unwind-protect
        (dolist (case
                 `(("grep"
                    (:pattern ,home-path
			      :path ,(expand-file-name "src" project-root)))
                   ("glob"
                    (:pattern "**/*.el"
			      :path ,(expand-file-name "lisp" project-root)))
                   ("custom_tool"
                    (:project_file ,(expand-file-name "README.org" project-root)
				   :home_file ,home-path))))
          (let* ((record
                  (magent-audit--build-record
                   'permission-decision
                   (list :audit-context audit-context
                         :tool-name (car case)
                         :summary (format "inspect %s" (cadr case))
                         :args (cadr case))))
                 (preview (cdr (assq 'args_preview record)))
                 (encoded (json-encode record)))
            (should (equal (cdr (assq 'session_id record)) "captured"))
            (should (equal (cdr (assq 'project_root record)) "$PROJECT"))
            (should-not (string-match-p (regexp-quote project-root) encoded))
            (should-not (string-match-p
                         (regexp-quote (expand-file-name "~")) encoded))
            (pcase (car case)
              ((or "grep" "glob")
               (should (string-prefix-p
                        "$PROJECT/" (cdr (assq 'path preview))))
               (should (= (cdr (assq 'pattern_length preview))
                          (length (plist-get (cadr case) :pattern))))
               (should-not (assq 'pattern preview)))
              ("custom_tool"
               (should (= (cdr (assq 'field_count preview)) 2))
               (should-not (assq 'project_file preview))
               (should-not (assq 'home_file preview))))))
      (delete-directory project-root t)
      (delete-directory ambient-root t))))

(ert-deftest magent-test-audit-captured-context-survives-ambient-switch ()
  "Tool and approval audit records retain their request's session and scope."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-context-" t))
         (project-root (make-temp-file "magent-audit-project-" t))
         (ambient-root (make-temp-file "magent-audit-ambient-" t))
         (captured-session (magent-session-create :id "captured-session"))
         (ambient-session (magent-session-create :id "ambient-session"))
         (event-context
          (magent-lifecycle-events-context-create :turn-id "captured-turn"))
         (request-context
          (magent-request-context-create
           :scope project-root
           :project-root project-root
           :session captured-session
           :event-context event-context))
         (audit-context
          (magent-request-context-audit-snapshot request-context))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-audit--enabled nil)
         (magent-audit--pending-writes nil)
         (magent-audit--flush-timer nil)
         (magent-lifecycle-events--sinks nil)
         (magent-approval-provider-function #'ignore)
         (magent-approval--pending-requests (make-hash-table :test 'equal))
         (magent-approval--completed-requests (make-hash-table :test 'equal))
         (magent-approval-state-change-functions nil)
         (magent-session--current-scope ambient-root)
         (magent--current-session ambient-session)
         (command (format "ls %s" (expand-file-name "src" project-root))))
    (unwind-protect
        (progn
          (magent-audit-enable)
          (magent-lifecycle-events-emit
           'tool-call-start
           :context event-context
           :audit-context audit-context
           :call-id "captured-call"
           :tool-name "bash"
           :summary command
           :args (list :command command))
          (magent-approval-request
           (list :request-id "captured-approval"
                 :audit-context audit-context
                 :tool-name "bash"
                 :perm-key 'bash
                 :summary command
                 :args (list :command command))
           #'ignore)
          ;; Resolution happens after mutable ambient state has moved elsewhere.
          (setq magent-session--current-scope 'global
                magent--current-session ambient-session)
          (magent-approval-resolve-request
           "captured-approval" 'allow-once)
          (magent-audit--flush-pending)
          (let ((records (magent-test--read-audit-records directory)))
            (should (= (length records) 3))
            (dolist (record records)
              (should (equal (cdr (assq 'attribution_source record))
                             "request-snapshot"))
              (should (equal (cdr (assq 'session_id record))
                             "captured-session"))
              (should (equal (cdr (assq 'scope record)) "project"))
              (should (equal (cdr (assq 'project_root record)) "$PROJECT"))
              (should (equal (cdr (assq 'project_id record))
                             (plist-get audit-context :project-id)))
              (should (equal (cdr (assq 'turn_id record)) "captured-turn"))
              (should-not (string-match-p
                           (regexp-quote project-root)
                           (json-encode record)))
              (should-not (string-match-p
                           (regexp-quote ambient-root)
                           (json-encode record))))))
      (magent-audit-disable)
      (delete-directory directory t)
      (delete-directory project-root t)
      (delete-directory ambient-root t))))

(ert-deftest magent-test-audit-canonicalizes-symlinked-project-root ()
  "A symlink request root still normalizes canonical resource paths."
  (require 'magent-audit)
  (let* ((parent (make-temp-file "magent-audit-symlink-" t))
         (real-root (expand-file-name "real-project" parent))
         (link-root (expand-file-name "linked-project" parent))
         (session (magent-session-create :id "symlink-project-session")))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src" real-root) t)
          (make-symbolic-link real-root link-root t)
          (let* ((snapshot
                  (magent-request-context-audit-snapshot
                   (magent-request-context-create
                    :scope link-root
                    :project-root link-root
                    :session session)))
                 (record
                  (magent-audit--build-record
                   'permission-decision
                   (list :audit-context snapshot
                         :tool-name "read_file"
                         :args (list :path
                                     (expand-file-name "src/main.el"
                                                       real-root)))))
                 (path
                  (cdr (assq 'path (cdr (assq 'args_preview record)))))
                 (encoded (json-encode record)))
            (should (equal (plist-get snapshot :project-root)
                           (file-truename real-root)))
            (should (equal path "$PROJECT/src/main.el"))
            (should-not (string-match-p (regexp-quote real-root) encoded))
            (should-not (string-match-p (regexp-quote link-root) encoded))))
      (delete-directory parent t))))

(ert-deftest magent-test-audit-free-text-tools-persist-lengths-only ()
  "Command, prompt, message, result, and UI text never reach audit records."
  (require 'magent-audit)
  (let* ((session (magent-session-create :id "free-text-session"))
         (event-context
          (magent-lifecycle-events-context-create :turn-id "free-text-turn"))
         (request-context
          (magent-request-context-create
           :scope 'global
           :session session
           :event-context event-context))
         (audit-context
          (magent-request-context-audit-snapshot request-context))
         (result-secret "#<closure ((token . closure-secret-9812))>")
         (summary-secret "summary-secret-4107")
         (title-secret "title-secret-5519")
         (detail-secret "detail-secret-2264"))
    (dolist (case
             `(("bash"
                (:command "curl -u alice:hunter2 https://example.invalid")
                command_length
                :command
                "alice:hunter2")
               ("emacs_eval"
                (:sexp "(let ((secret 'sexp-secret-7318)) secret)")
                sexp_length
                :sexp
                "sexp-secret-7318")
               ("spawn_agent"
                (:agent "explore"
			:task_name "task-secret-6914"
			:prompt "prompt-secret-8735")
                prompt_length
                :prompt
                "prompt-secret-8735")
               ("send_agent_message"
                (:job_id "job-1" :message "message-secret-2356")
                message_length
                :message
                "message-secret-2356")))
      (pcase-let* ((`(,tool-name ,args ,length-field ,arg-key ,body-secret) case)
                   (record
                    (magent-audit--build-record
                     'tool-call-end
                     (list :audit-context audit-context
                           :tool-name tool-name
                           :args args
                           :result result-secret
                           :summary summary-secret
                           :title title-secret
                           :detail detail-secret)))
                   (preview (cdr (assq 'args_preview record)))
                   (encoded (json-encode record)))
        (dolist (secret (list body-secret result-secret summary-secret
                              title-secret detail-secret))
          (should-not (string-match-p (regexp-quote secret) encoded)))
        (should (= (cdr (assq length-field preview))
                   (length (plist-get args arg-key))))
        (should-not (assq (intern (substring (symbol-name arg-key) 1))
                          preview))
        (should (= (cdr (assq 'result_length record))
                   (length result-secret)))
        (should (= (cdr (assq 'summary_length record))
                   (length summary-secret)))
        (should (= (cdr (assq 'title_length record))
                   (length title-secret)))
        (should (= (cdr (assq 'detail_length record))
                   (length detail-secret)))
        (should-not (cdr (assq 'summary record)))
        (should-not (cdr (assq 'result_preview record)))
        (should-not (cdr (assq 'title record)))
        (should-not (cdr (assq 'detail record)))))))

(ert-deftest magent-test-audit-metadata-scalars-reject-free-text-types ()
  "Malformed scalar arguments cannot smuggle bodies into audit metadata."
  (require 'magent-audit)
  (let ((secret "audit-scalar-secret-7462"))
    (dolist (case
             `(("bash" (:command "ok" :timeout ,secret) timeout)
               ("emacs_eval" (:sexp "(+ 1 1)" :timeout ,secret) timeout)
               ("grep" (:pattern "x" :path "." :case_sensitive ,secret)
                case_sensitive)
               ("list_agents" (:include_closed ,secret) include_closed)))
      (let* ((record
              (magent-audit--build-record
               'permission-decision
               (list :tool-name (car case) :args (cadr case))))
             (preview (cdr (assq 'args_preview record)))
             (encoded (json-encode record)))
        (should-not (assq (nth 2 case) preview))
        (should-not (string-match-p (regexp-quote secret) encoded))))
    (let* ((record
            (magent-audit--build-record
             'permission-decision
             (list :tool-name "bash"
                   :args '(:command "ok" :timeout 1.5))))
           (preview (cdr (assq 'args_preview record))))
      (should (= (cdr (assq 'timeout preview)) 1.5)))))

(ert-deftest magent-test-audit-external-paths-use-stable-markers ()
  "External absolute paths are correlated by stable, non-disclosing markers."
  (require 'magent-audit)
  (let* ((project-root (make-temp-file "magent-audit-project-" t))
         (session (magent-session-create :id "external-path-session"))
         (request-context
          (magent-request-context-create
           :scope project-root
           :project-root project-root
           :session session))
         (audit-context
          (magent-request-context-audit-snapshot request-context))
         (external-path "/srv/customer/private.txt"))
    (unwind-protect
        (let* ((record-a
                (magent-audit--build-record
                 'permission-decision
                 (list :audit-context audit-context
                       :tool-name "read_file"
                       :args (list :path external-path))))
               (record-b
                (magent-audit--build-record
                 'tool-call-start
                 (list :audit-context audit-context
                       :tool-name "read_file"
                       :args (list :path external-path))))
               (marker-a
                (cdr (assq 'path (cdr (assq 'args_preview record-a)))))
               (marker-b
                (cdr (assq 'path (cdr (assq 'args_preview record-b)))))
               (encoded (json-encode (list record-a record-b))))
          (should (equal marker-a marker-b))
          (should (string-match-p
                   "\\`<external-path:[[:xdigit:]]\\{12\\}>\\'" marker-a))
          (should-not (string-match-p (regexp-quote external-path) encoded))
          (should-not (string-match-p (regexp-quote "/srv/customer") encoded)))
      (delete-directory project-root t))))

(ert-deftest magent-test-audit-project-identities-distinguish-roots ()
  "Project audit ids distinguish roots without disclosing either root."
  (require 'magent-audit)
  (let* ((root-a (make-temp-file "magent-audit-project-a-" t))
         (root-b (make-temp-file "magent-audit-project-b-" t))
         (session-a (magent-session-create :id "project-session-a"))
         (session-b (magent-session-create :id "project-session-b")))
    (unwind-protect
        (let* ((snapshot-a
                (magent-request-context-audit-snapshot
                 (magent-request-context-create
                  :scope root-a :project-root root-a :session session-a)))
               (snapshot-b
                (magent-request-context-audit-snapshot
                 (magent-request-context-create
                  :scope root-b :project-root root-b :session session-b)))
               (record-a
                (magent-audit--build-record
                 'permission-decision (list :audit-context snapshot-a)))
               (record-b
                (magent-audit--build-record
                 'permission-decision (list :audit-context snapshot-b)))
               (project-id-a (cdr (assq 'project_id record-a)))
               (project-id-b (cdr (assq 'project_id record-b)))
               (encoded (json-encode (list record-a record-b))))
          (should (stringp project-id-a))
          (should (stringp project-id-b))
          (should-not (equal project-id-a project-id-b))
          (should (equal (cdr (assq 'project_root record-a)) "$PROJECT"))
          (should (equal (cdr (assq 'project_root record-b)) "$PROJECT"))
          (should-not (string-match-p (regexp-quote root-a) encoded))
          (should-not (string-match-p (regexp-quote root-b) encoded)))
      (delete-directory root-a t)
      (delete-directory root-b t))))

(ert-deftest magent-test-request-audit-snapshot-does-not-share-strings ()
  "Mutating a consumer snapshot cannot corrupt its session or frozen source."
  (require 'magent-runtime)
  (let* ((session-id (copy-sequence "audit-session"))
         (session (magent-session-create :id session-id))
         (context (magent-request-context-create
                   :scope 'global :session session))
         (first (magent-request-context-audit-snapshot context)))
    (aset (plist-get first :session-id) 0 ?X)
    (let ((second (magent-request-context-audit-snapshot context)))
      (should (equal (magent-session-get-id session) "audit-session"))
      (should (equal (plist-get second :session-id) "audit-session"))
      (should-not (eq (plist-get first :session-id)
                      (plist-get second :session-id))))))

(ert-deftest magent-test-audit-malformed-context-still-persists-missing-attribution ()
  "Malformed attribution is dropped without dropping its audit event."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-malformed-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-audit--pending-writes nil)
         (magent-audit--flush-timer nil)
         (secret "malformed-context-secret-8821")
         (bad-context
          (list :attribution-source 'request-snapshot
                :session-id (lambda () secret)
                :scope 'global)))
    (unwind-protect
        (progn
          (magent-audit-record
           'tool-call-end
           :audit-context bad-context
           :tool-name "bash"
           :args (list :command secret)
           :result secret)
          (magent-audit--flush-pending)
          (let* ((records
                  (magent-test--read-audit-records directory))
                 (record (car records))
                 (encoded (json-encode record)))
            (should (= (length records) 1))
            (should (equal (cdr (assq 'attribution_source record)) "missing"))
            (should-not (cdr (assq 'session_id record)))
            (should-not (cdr (assq 'scope record)))
            (should-not (string-match-p (regexp-quote secret) encoded))))
      (magent-audit--flush-pending)
      (delete-directory directory t))))

(ert-deftest magent-test-audit-subagent-snapshot-survives-ambient-switch ()
  "Subagent start and stop retain one scalar request attribution snapshot."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-subagent-" t))
         (project-root (make-temp-file "magent-audit-project-" t))
         (ambient-root (make-temp-file "magent-audit-ambient-" t))
         (captured-session (magent-session-create :id "subagent-captured"))
         (ambient-session (magent-session-create :id "subagent-ambient"))
         (parent-context
          (magent-lifecycle-events-context-create :turn-id "subagent-turn"))
         (request-context
          (magent-request-context-create
           :scope project-root
           :project-root project-root
           :session captured-session
           :event-context parent-context))
         (audit-context
          (magent-request-context-audit-snapshot request-context))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-audit--enabled nil)
         (magent-audit--pending-writes nil)
         (magent-audit--flush-timer nil)
         (magent-lifecycle-events--sinks nil)
         (magent-approval-state-change-functions nil)
         (magent-session--current-scope project-root)
         (magent--current-session captured-session))
    (unwind-protect
        (progn
          (magent-audit-enable)
          (let ((subagent-context
                 (magent-lifecycle-events-create-subagent-context
                  "private subagent title" parent-context audit-context)))
            (setq magent-session--current-scope ambient-root
                  magent--current-session ambient-session
                  magent-lifecycle-events--current-context
                  (magent-lifecycle-events-context-create
                   :turn-id "ambient-turn"))
            (magent-lifecycle-events-stop-subagent subagent-context))
          (magent-audit--flush-pending)
          (let* ((records (magent-test--read-audit-records directory))
                 (start (car records))
                 (stop (cadr records))
                 (subagent-id (cdr (assq 'subagent_id start))))
            (should (= (length records) 2))
            (should (equal (mapcar (lambda (record)
                                     (cdr (assq 'event record)))
                                   records)
                           '("subagent-start" "subagent-stop")))
            (should (stringp subagent-id))
            (should (equal (cdr (assq 'subagent_id stop)) subagent-id))
            (dolist (record records)
              (should-not (string-match-p
                           "private subagent title"
                           (json-encode record)))
              (should (equal (cdr (assq 'attribution_source record))
                             "request-snapshot"))
              (should (equal (cdr (assq 'session_id record))
                             "subagent-captured"))
              (should (equal (cdr (assq 'turn_id record)) "subagent-turn"))
              (should (equal (cdr (assq 'scope record)) "project"))
              (should (equal (cdr (assq 'project_id record))
                             (plist-get audit-context :project-id)))
              (should-not (string-match-p
                           (regexp-quote ambient-root)
                           (json-encode record))))))
      (magent-audit-disable)
      (delete-directory directory t)
      (delete-directory project-root t)
      (delete-directory ambient-root t))))

(ert-deftest magent-test-approval-completed-request-keeps-only-scalar-attribution ()
  "Completed approvals do not retain a live request or lifecycle graph."
  (require 'magent-audit)
  (let* ((session (magent-session-create :id "approval-graph-session"))
         (event-context
          (magent-lifecycle-events-context-create :turn-id "approval-graph-turn"))
         (request-context
          (magent-request-context-create
           :scope 'global
           :session session
           :event-context event-context
           :observer (lambda (&rest _args) "observer-secret")))
         (audit-context
          (magent-request-context-audit-snapshot request-context))
         (provider-secret "provider-closure-secret-1448")
         (provider (lambda (_request) provider-secret))
         (command-secret "approval-command-secret-3791")
         (summary-secret "approval-summary-secret-9402")
         (magent-approval-provider-function provider)
         (magent-approval--pending-requests (make-hash-table :test 'equal))
         (magent-approval--completed-requests (make-hash-table :test 'equal))
         (magent-approval-state-change-functions nil))
    (magent-approval-request
     (list :request-id "approval-graph"
           :request-context request-context
           :context event-context
           :audit-context audit-context
           :tool-name "bash"
           :summary summary-secret
           :args (list :command command-secret))
     #'ignore)
    (magent-approval-resolve-request "approval-graph" 'allow-once)
    (let* ((entry (magent-approval-completed-request "approval-graph"))
           (request (plist-get entry :request))
           (stored-audit-context (plist-get request :audit-context))
           (rendered (format "%S" entry)))
      (should-not (plist-member request :request-context))
      (should-not (plist-member request :context))
      (should-not (plist-member request :args))
      (should-not (plist-member request :summary))
      (should-not (plist-member request :callback))
      (should-not (plist-member request :provider))
      (should-not (plist-get entry :provider))
      (dolist (secret (list provider-secret command-secret summary-secret
                            "observer-secret"))
        (should-not (string-match-p (regexp-quote secret) rendered)))
      (should (equal stored-audit-context audit-context))
      (should (eq (plist-get stored-audit-context :attribution-source)
                  'request-snapshot))
      (cl-loop for (_key value) on stored-audit-context by #'cddr
               do (should (or (null value)
                              (stringp value)
                              (symbolp value)))))))

(ert-deftest magent-test-approval-completed-audit-context-is-strict-whitelist ()
  "Completed history drops unknown scalar fields as well as live objects."
  (require 'magent-approval)
  (let* ((secret "approval-extra-secret-8227")
         (magent-approval-provider-function #'ignore)
         (magent-approval--pending-requests (make-hash-table :test 'equal))
         (magent-approval--completed-requests (make-hash-table :test 'equal))
         (magent-approval-state-change-functions nil))
    (magent-approval-request
     (list :request-id "strict-audit"
           :tool-name "bash"
           :perm-key 'bash
           :audit-context
           (list :attribution-source 'request-snapshot
                 :session-id "session-1"
                 :scope 'global
                 :secret secret))
     #'ignore)
    (magent-approval-resolve-request "strict-audit" 'allow-once)
    (let* ((entry (magent-approval-completed-request "strict-audit"))
           (snapshot (plist-get (plist-get entry :request) :audit-context))
           (rendered (format "%S" entry)))
      (should (equal (plist-get snapshot :session-id) "session-1"))
      (should-not (plist-member snapshot :secret))
      (should-not (string-match-p (regexp-quote secret) rendered)))))

(ert-deftest magent-test-approval-rejects-invalid-provider-decision ()
  "An invalid decision leaves the request pending and never calls its callback."
  (require 'magent-approval)
  (let ((magent-approval-provider-function #'ignore)
        (magent-approval--pending-requests (make-hash-table :test 'equal))
        (magent-approval--completed-requests (make-hash-table :test 'equal))
        (magent-approval-state-change-functions nil)
        callback-called)
    (magent-approval-request
     (list :request-id "invalid-decision" :tool-name "bash")
     (lambda (_decision) (setq callback-called t)))
    (should-error
     (magent-approval-resolve-request "invalid-decision" 'surprise-allow)
     :type 'error)
    (should (magent-approval-pending-request "invalid-decision"))
    (should-not callback-called)
    (should-not (magent-approval-completed-request "invalid-decision"))))

(ert-deftest magent-test-once-only-approval-normalizes-before-publication ()
  "Once-only history, hooks, and callbacks never publish allow-session."
  (require 'magent-approval)
  (let ((magent-approval-provider-function #'ignore)
        (magent-approval--pending-requests (make-hash-table :test 'equal))
        (magent-approval--completed-requests (make-hash-table :test 'equal))
        (magent-approval-state-change-functions nil)
        callback-decision
        hook-decision)
    (add-hook
     'magent-approval-state-change-functions
     (lambda (event _request-id entry)
       (when (eq event 'resolved)
         (setq hook-decision (plist-get entry :decision)))))
    (magent-approval-request
     '(:request-id "once-normalized"
       :tool-name "emacs_eval"
       :approval-policy once-only)
     (lambda (decision) (setq callback-decision decision)))
    (magent-approval-resolve-request "once-normalized" 'allow-session)
    (should (eq callback-decision 'allow-once))
    (should (eq hook-decision 'allow-once))
    (should (eq (plist-get
                 (magent-approval-completed-request "once-normalized")
                 :decision)
                'allow-once))))

(ert-deftest magent-test-approval-sync-provider-preserves-lifecycle-order ()
  "A provider may resolve synchronously without inverting state events."
  (require 'magent-approval)
  (let ((magent-approval--pending-requests (make-hash-table :test 'equal))
        (magent-approval--completed-requests (make-hash-table :test 'equal))
        (magent-approval-state-change-functions nil)
        events)
    (add-hook
     'magent-approval-state-change-functions
     (lambda (event _request-id entry)
       (setq events
             (append events
                     (list (list event
                                 (and entry
                                      (plist-get
                                       (or (plist-get entry :request) entry)
                                       :tool-name))))))))
    (let ((magent-approval-provider-function
           (lambda (request)
             (magent-approval-resolve-request
              (plist-get request :request-id) 'allow-once))))
      (magent-approval-request
       (list :request-id "sync-provider" :tool-name "bash") #'ignore))
    (should (equal events '((requested "bash") (resolved "bash"))))))

(ert-deftest magent-test-audit-permission-session-override-is-persisted ()
  "Test session override permission decisions are persisted."
  (require 'magent-audit)
  (require 'magent-agent-loop)
  (require 'magent-permission)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session (magent-session-create))
         (magent-permission--session-overrides (make-hash-table :test 'eq))
         (tool (gptel-make-tool
                :name "bash"
                :args (list '(:name "command" :type string))
                :function (lambda (_command) "ok")
                :async nil))
         result)
    (unwind-protect
        (progn
          (magent-audit-enable)
          (magent-permission-set-session-override 'bash 'allow)
          (magent-tool-orchestrator-handle-tool-calls
           (magent-tool-orchestrator-create
            :permission '((bash . ask))
            :run-tool-function
            (lambda (_tool-spec cb arg-values _resource-identity)
              (funcall cb
                       (magent-test-tool-result
                        (format "ran %s" (car arg-values)))))
            :audit-function #'magent-agent-loop-audit-permission-decision
            :file-arg-index-function #'magent-agent-loop-find-file-arg-index
            :args-to-plist-function #'magent-agent-loop-args-to-plist
            :summarize-function #'magent-agent-loop-summarize-args)
           (list (list tool (list "echo hi") (lambda (value)
                                               (setq result value)))))
          (should (equal result "ran echo hi"))
          (magent-audit--flush-pending)
          (let* ((records (magent-test--read-audit-records directory))
                 (record (car records)))
            (should (= (length records) 1))
            (should (equal (cdr (assq 'event record)) "permission-decision"))
            (should (equal (cdr (assq 'tool_name record)) "bash"))
            (should (equal (cdr (assq 'decision record)) "allow"))
            (should (equal (cdr (assq 'decision_source record))
                           "session-override-allow"))))
      (magent-audit-disable)
      (delete-directory directory t))))

(ert-deftest magent-test-audit-permission-file-rule-deny-is-persisted ()
  "Test file-rule deny permission decisions are persisted."
  (require 'magent-audit)
  (require 'magent-agent-loop)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (default-directory (file-name-as-directory (expand-file-name "~")))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session (magent-session-create))
         (tool (gptel-make-tool
                :name "read_file"
                :args (list '(:name "path" :type string))
                :function (lambda (_path) "ok")
                :async nil))
         result)
    (unwind-protect
        (progn
          (magent-audit-enable)
          (magent-tool-orchestrator-handle-tool-calls
           (magent-tool-orchestrator-create
            :permission '((read . (("*.env" . deny)
                                   (* . ask))))
            :run-tool-function (lambda (&rest _args)
                                 (ert-fail "denied tool should not run"))
            :audit-function #'magent-agent-loop-audit-permission-decision
            :file-arg-index-function #'magent-agent-loop-find-file-arg-index
            :args-to-plist-function #'magent-agent-loop-args-to-plist
            :summarize-function #'magent-agent-loop-summarize-args)
           (list (list tool (list ".env") (lambda (value)
                                            (setq result value)))))
          (should (string-match-p "access denied" result))
          (magent-audit--flush-pending)
          (let* ((records (magent-test--read-audit-records directory))
                 (record (car records))
                 (args-preview (cdr (assq 'args_preview record))))
            (should (= (length records) 1))
            (should (equal (cdr (assq 'decision record)) "deny"))
            (should (equal (cdr (assq 'decision_source record)) "file-rule-deny"))
            (let ((path (cdr (assq 'path args-preview))))
              (should (string-suffix-p "/.env" path))
              (should-not (string-match-p
                           (regexp-quote (expand-file-name "~")) path)))))
      (magent-audit-disable)
      (delete-directory directory t))))

(ert-deftest magent-test-audit-write-failure-does-not-signal ()
  "Test audit persistence failures never interrupt Magent execution."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory)))
    (unwind-protect
        (cl-letf (((symbol-function 'magent-audit--append-batch)
                   (lambda (&rest _args) (error "disk full"))))
          (should-not
           (condition-case nil
               (progn
                 (magent-audit-record 'permission-decision
                                      :decision 'allow
                                      :decision-source 'bypass)
                 (magent-audit--flush-pending)
                 nil)
             (error t))))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-record-queues-write-until-flush ()
  "Test audit writes stay queued until the deferred flush runs."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-audit-flush-delay 60)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session (magent-session-create)))
    (unwind-protect
        (progn
          (magent-audit-record 'permission-decision
                               :decision 'allow
                               :decision-source 'bypass)
          (should magent-audit--pending-writes)
          (should-not (file-exists-p magent-audit))
          (magent-audit--flush-pending)
          (should-not magent-audit--pending-writes)
          (should (= (length (magent-test--read-audit-records directory)) 1)))
      (magent-audit--flush-pending)
      (delete-directory directory t))))

(ert-deftest magent-test-audit-browser-respects-default-time-window ()
  "Test the audit browser only shows records inside the default day window."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-ui-" t))
         (magent-audit (expand-file-name "audit-test.jsonl" directory))
         (magent-audit-default-days 1)
         (magent-audit-max-records 50)
         (recent-time (format-time-string "%Y-%m-%dT%H:%M:%S%z" (current-time)))
         (old-time (format-time-string
                    "%Y-%m-%dT%H:%M:%S%z"
                    (time-subtract (current-time) (days-to-time 3))))
         buffer)
    (unwind-protect
        (progn
          (magent-test--write-audit-record-file
           directory
           "audit-test.jsonl"
           `(((timestamp . ,recent-time)
              (event . "permission-decision")
              (decision . "allow")
              (tool_name . "bash")
              (summary . "recent audit record"))
             ((timestamp . ,old-time)
              (event . "permission-decision")
              (decision . "deny")
              (tool_name . "read_file")
              (summary . "stale audit record"))))
          (setq buffer (magent-open-audit))
          (with-current-buffer buffer
            (should (derived-mode-p 'magent-audit-mode))
            (should (= (length magent-audit--all-records) 1))
            (should (= (length magent-audit--visible-records) 1))
            (should (string-match-p "recent audit record" (buffer-string)))
            (should-not (string-match-p "stale audit record" (buffer-string)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-browser-filters-and-expands-details ()
  "Test audit browser filters records and expands inline details."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-ui-" t))
         (magent-audit (expand-file-name "audit-test.jsonl" directory))
         (magent-audit-default-days 7)
         (magent-audit-max-records 50)
         (timestamp (format-time-string "%Y-%m-%dT%H:%M:%S%z" (current-time)))
         buffer)
    (unwind-protect
        (progn
          (magent-test--write-audit-record-file
           directory
           "audit-test.jsonl"
           `(((timestamp . ,timestamp)
              (event . "permission-decision")
              (decision . "allow")
              (tool_name . "bash")
              (request_id . "req-allow")
              (summary . "allowed command"))
             ((timestamp . ,timestamp)
              (event . "permission-decision")
              (decision . "deny")
              (tool_name . "read_file")
              (request_id . "req-deny")
              (summary . "blocked env read")
              (args_preview . ((path . ".env"))))))
          (setq buffer (magent-open-audit))
          (with-current-buffer buffer
            (magent-audit--set-filter-value :decision "deny")
            (should (= (length magent-audit--visible-records) 1))
            (should (string-match-p "blocked env read" (buffer-string)))
            (should-not (string-match-p "allowed command" (buffer-string)))
            (goto-char (point-min))
            (re-search-forward "blocked env read")
            (beginning-of-line)
            (magent-audit-toggle-entry)
            (should (string-match-p "request-id: req-deny" (buffer-string)))
            (should (string-match-p "args-preview:" (buffer-string)))
            (should (string-match-p "\\(path \\. \".env\"\\)" (buffer-string)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest magent-test-audit-browser-skips-malformed-jsonl ()
  "Test malformed audit lines are ignored without breaking the browser."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-ui-" t))
         (magent-audit (expand-file-name "audit-test.jsonl" directory))
         (magent-audit-default-days 7)
         (magent-audit-max-records 50)
         (timestamp (format-time-string "%Y-%m-%dT%H:%M:%S%z" (current-time)))
         (file magent-audit)
         buffer)
    (unwind-protect
        (progn
          (make-directory directory t)
          (with-temp-file file
            (insert "{not-json}\n")
            (insert
             (json-encode
              `((timestamp . ,timestamp)
                (event . "tool-call-end")
                (status . "ok")
                (tool_name . "bash")
                (summary . "valid record after malformed line"))))
            (insert "\n"))
          (setq buffer (magent-open-audit))
          (with-current-buffer buffer
            (should (= magent-audit--load-errors 1))
            (should (= (length magent-audit--visible-records) 1))
            (should (string-match-p "valid record after malformed line"
                                    (buffer-string)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest magent-test-session-scope-from-directory-falls-back-to-global ()
  "A local directory without a project keeps the shared global scope."
  (cl-letf (((symbol-function 'magent-project-root)
             (lambda (&optional _directory _no-fallback) nil)))
    (should (eq (magent-session-scope-from-directory "/tmp/") 'global))
    (should (eq (magent-session-scope-from-directory "/home/user/") 'global))))

(ert-deftest magent-test-session-remote-general-scope-is-per-host ()
  "A remote directory without a project becomes its own scope.
Sharing `global' across hosts mixed their history and made tool paths resolve
on the local machine instead of the project host."
  (cl-letf (((symbol-function 'magent-project-root)
             (lambda (&optional _directory _no-fallback) nil))
            ((symbol-function 'file-truename)
             (lambda (&rest _args)
               (ert-fail "Remote scope derivation performed file I/O"))))
    (let ((host-a (magent-session-scope-from-directory "/ssh:hosta:/home/user/"))
          (host-a-sub (magent-session-scope-from-directory "/ssh:hosta:/srv/"))
          (host-b (magent-session-scope-from-directory "/ssh:hostb:/home/user/")))
      (should (stringp host-a))
      (should (stringp host-b))
      (should-not (equal host-a host-b))
      (should-not (equal host-a host-a-sub))
      ;; A remote host is never folded into the local global bucket.
      (should-not (eq host-a 'global))
      ;; Storage stays under the project-scope layout and never under global/.
      (should (string-match-p "/projects/" (magent-session--scope-storage-directory
                                            host-a)))
      (should-not (equal (magent-session--scope-storage-directory host-a)
                         (magent-session--scope-storage-directory host-b))))))

(ert-deftest magent-test-session-remote-general-scope-resolves-tools-remotely ()
  "A remote general scope gives file tools the project host as their root.
Without this, every relative tool path resolved against the local Emacs
`default-directory', editing local files while the user worked on a host."
  (require 'magent-tools)
  (cl-letf (((symbol-function 'magent-project-root)
             (lambda (&optional _directory _no-fallback) nil))
            ((symbol-function 'file-truename) (lambda (path) path)))
    (let* ((scope (magent-session-scope-from-directory "/ssh:hosta:/home/user/"))
           (magent-tools--request-context
            (magent-request-context-create :scope scope :project-root scope))
           (canonical (magent-tools-canonical-resource-path "src/a.el")))
      (should (file-remote-p canonical))
      (should (equal canonical "/ssh:hosta:/home/user/src/a.el")))))

(ert-deftest magent-test-acp-session-list-separates-remote-general-hosts ()
  "Remote general sessions are listed only for their own host."
  (require 'magent-acp)
  (cl-letf (((symbol-function 'magent-project-root)
             (lambda (&optional _directory _no-fallback) nil))
            ;; Scopes are stored without a trailing slash, matching what
            ;; `magent-session-scope-from-directory' produces.
            ((symbol-function 'magent-runtime-list-sessions-for-scope)
             (lambda (scope)
               (cond
                ((equal scope "/ssh:hosta:/home/user")
                 '((:id "a" :scope "/ssh:hosta:/home/user"
                        :project-root "/ssh:hosta:/home/user" :updated-at 0.0)
                   (:id "b" :scope "/ssh:hostb:/home/user"
                        :project-root "/ssh:hostb:/home/user" :updated-at 0.0)))
                ((equal scope "/ssh:hostb:/home/user")
                 '((:id "b" :scope "/ssh:hostb:/home/user"
                        :project-root "/ssh:hostb:/home/user" :updated-at 0.0)))
                (t '())))))
    (let ((host-a (map-elt (magent-acp--session-list-response
                            "/ssh:hosta:/home/user/")
                           'sessions))
          (host-b (map-elt (magent-acp--session-list-response
                            "/ssh:hostb:/home/user/")
                           'sessions)))
      (should (equal (mapcar (lambda (entry) (map-elt entry 'sessionId))
                             (append host-a nil))
                     '("a")))
      (should (equal (mapcar (lambda (entry) (map-elt entry 'sessionId))
                             (append host-b nil))
                     '("b"))))))

(ert-deftest magent-test-session-remote-general-scope-round-trips-persistence ()
  "A remote general session saves, reloads, and lists under its own scope only."
  (require 'magent-runtime-api)
  (let* ((magent-session-directory (make-temp-file "magent-remote-scope-" t))
         (scope "/ssh:hosta:/home/user")
         session file loaded)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-project-root)
                   (lambda (&optional _directory _no-fallback)
                     "/ssh:hosta:/home/user/"))
                  ((symbol-function 'file-truename) (lambda (path) path)))
          (setq scope (magent-session-scope-from-directory
                       "/ssh:hosta:/home/user/"))
          (setq session (magent-session-create :id "remote-one"))
          (magent-test--record-session-entry session 'user "remote hello")
          (setq file (magent-session-save-for-session session scope))
          (setq loaded (magent-session-read-file file))
          ;; Stored under the project layout, never under global/.
          (should (string-match-p
                   "/projects/[[:xdigit:]]+/remote-one[.]json\\'"
                   file))
          (should (equal (plist-get loaded :scope) scope))
          (should (equal (mapcar (lambda (entry) (plist-get entry :id))
                                 (magent-runtime-list-sessions-for-scope scope))
                         '("remote-one")))
          ;; The shared global bucket never exposes another host's session.
          (should-not (magent-runtime-list-sessions-for-scope 'global)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-remote-scope-normalization-performs-no-file-io ()
  "Remote session routing normalizes TRAMP names without contacting the host."
  (let ((remote-root "/ssh:test.invalid:/srv/project/"))
    (cl-letf (((symbol-function 'magent-project-root)
               (lambda (&optional _directory _no-fallback) remote-root))
              ((symbol-function 'file-truename)
               (lambda (&rest _args)
                 (ert-fail "Remote scope normalization performed file I/O"))))
      (should (equal (magent-session-scope-from-directory remote-root)
                     (directory-file-name remote-root)))
      (should (equal (magent-session-canonical-scope remote-root)
                     (directory-file-name remote-root))))))

(ert-deftest magent-test-session-save-uses-project-storage-directory ()
  "Test project-scoped sessions save under a hashed project directory."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (project-root (make-temp-file "magent-project-" t)))
    (unwind-protect
        (progn
          (magent-session-activate (file-truename (directory-file-name project-root)))
          (magent-test--record-session-entry (magent-session-get) 'user "hello")
          (magent-test--save-current-session)
          (let* ((storage-dir (expand-file-name
                               (concat "projects/" (secure-hash 'sha1
                                                                (file-truename
                                                                 (directory-file-name project-root))))
                               magent-session-directory))
                 (files (directory-files storage-dir nil "\\.json$")))
            (should (= (length files) 1))
            (with-temp-buffer
              (insert-file-contents (expand-file-name (car files) storage-dir))
              (let* ((json-object-type 'alist)
                     (json-array-type 'list)
                     (data (json-read)))
                (should (equal (cdr (assq 'scope data)) "project"))
                (should (equal (cdr (assq 'project-root data))
                               (file-truename (directory-file-name project-root))))))))
      (delete-directory magent-session-directory t)
      (delete-directory project-root t))))

(ert-deftest magent-test-session-save-global-uses-current-directory ()
  "Test global sessions save under the dedicated global directory."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (magent-test--record-session-entry (magent-session-get) 'user "hello")
          (magent-test--save-current-session)
          (should (= (length (magent-test--session-files
                              (expand-file-name "global"
                                                magent-session-directory)))
                     1)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-action-session-saves-outside-normal-session-list ()
  "Test Action sessions use actions/ and stay out of conversation listings."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-action-session-directory nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (session (magent-session-create))
         (id (magent-session-get-id session))
         (scope (magent-session-action-scope id "maintenance" 'global)))
    (unwind-protect
        (progn
          (dolist (entry '((kind . "action")
                           (action . "maintenance")
                           (status . "completed")
                           (title . "Maintenance")
                           (origin-scope . global)))
            (magent-session-set-metadata-value session (car entry) (cdr entry)))
          (setq magent--current-session session
                magent-session--current-scope scope)
          (magent-test--record-session-entry session 'user "run maintenance")
          (magent-test--save-current-session)
          (let* ((action-files
                  (magent-session-list-action-files "maintenance"))
                 (file (car action-files))
                 (meta (magent-session--read-file-metadata-cached file))
                 (loaded (magent-session-read-file file))
                 (loaded-session (plist-get loaded :session)))
            (should (= (length action-files) 1))
            (should (string-match-p "/actions/maintenance/" file))
            (should-not (member file (magent-session-list-files)))
            (should (equal (plist-get meta :kind) "action"))
            (should (equal (plist-get meta :action) "maintenance"))
            (should (equal (plist-get meta :status) "completed"))
            (should (equal (magent-session-metadata-value
                            loaded-session 'action)
                           "maintenance"))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-save-load-preserves-approval-overrides ()
  "Test session approval overrides persist through save/load."
  (require 'magent-permission)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "hello")
            (magent-permission-set-session-override 'bash 'allow session)
            (magent-test--save-current-session))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session)))
            (should (eq (magent-session-approval-override loaded-session 'bash)
                        'allow))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-save-load-preserves-tool-message ()
  "Test structured tool messages persist through save/load."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "Run ls")
            (magent-test--record-tool-entry
             session "call_1" "bash" '(:command "ls")
             (magent-test-tool-result "ok"))
            (magent-test--save-current-session))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session))
                 (messages (magent-test--session-transcript loaded-session)))
            (should (= (length messages) 2))
            (should (equal (magent-test--transcript-content (nth 1 messages))
                           '(:id "call_1"
				 :name "bash"
				 :args (:command "ls")
				 :result "ok")))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-save-load-sanitizes-symbol-tool-args ()
  "Test session persistence handles symbol tool names and arguments."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "Run tool")
            (magent-test--record-tool-entry
             session "call_1" 'emacs_eval
             '(:sexp "(+ 20 22)" :tool emacs_eval :values [emacs_eval nil])
             (magent-test-tool-result "42"))
            (magent-test--save-current-session))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session))
                 (messages (magent-test--session-transcript loaded-session)))
            (should (equal (magent-test--transcript-content (nth 1 messages))
                           '(:id "call_1"
				 :name "emacs_eval"
				     :args (:sexp "(+ 20 22)"
						      :tool "emacs_eval"
						      :values ["emacs_eval" :null])
				 :result "42")))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-agent-job-create-and-transition ()
  "Test basic child-agent job creation and status transitions."
  (require 'magent-agent-job)
  (let ((job (magent-agent-job-create
              :id "agent-1"
              :parent-session-id "parent"
              :agent-name "explore"
              :task-name "scan"
              :prompt "inspect files"
              :created-at 100.0
              :updated-at 100.0)))
    (should (magent-agent-job-p job))
    (should (equal (magent-agent-job-id job) "agent-1"))
    (should (eq (magent-agent-job-status job) 'queued))
    (should (equal (magent-agent-job-parent-session-id job) "parent"))
    (magent-agent-job-set-status job 'running)
    (should (eq (magent-agent-job-status job) 'running))
    (magent-agent-job-set-status job 'completed "done")
    (should (eq (magent-agent-job-status job) 'completed))
    (should (equal (magent-agent-job-result job) "done"))))

(ert-deftest magent-test-agent-job-find ()
  "Test finding child-agent jobs by id."
  (require 'magent-agent-job)
  (let ((job-a (magent-agent-job-create :id "agent-a"))
        (job-b (magent-agent-job-create :id "agent-b")))
    (should (eq (magent-agent-job-find (list job-a job-b) "agent-b")
                job-b))
    (should-not (magent-agent-job-find (list job-a job-b) "missing"))))

(ert-deftest magent-test-session-agent-job-lookup-and-status ()
  "Test session helpers for child-agent jobs."
  (require 'magent-agent-job)
  (let* ((session (magent-session-create :id "parent"))
         (job (magent-agent-job-create
               :id "agent-1"
               :parent-session-id "parent"
               :agent-name "general")))
    (magent-session-add-agent-job session job)
    (should (eq (magent-session-agent-job session "agent-1") job))
    (magent-agent-job-set-status job 'failed nil "boom")
    (should (eq (magent-agent-job-status job) 'failed))
    (should (equal (magent-agent-job-error job) "boom"))))

(ert-deftest magent-test-session-save-load-preserves-agent-jobs ()
  "Test child-agent jobs persist through session save/load."
  (require 'magent-agent-job)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "spawn child")
            (magent-session-add-agent-job
             session
             (magent-agent-job-create
              :id "agent-1"
              :parent-session-id "parent"
              :agent-name "explore"
              :task-name "scan"
              :status 'completed
              :prompt "inspect files"
              :created-at 100.0
              :updated-at 120.0
              :transcript '(((role . "assistant") (content . "found it")))
              :result "found it"))
            (magent-test--save-current-session))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session))
                 (job (magent-session-agent-job loaded-session "agent-1")))
            (should job)
            (should (equal (magent-agent-job-agent-name job) "explore"))
            (should (equal (magent-agent-job-task-name job) "scan"))
            (should (eq (magent-agent-job-status job) 'completed))
            (should (equal (magent-agent-job-prompt job) "inspect files"))
            (should (equal (magent-agent-job-result job) "found it"))
            (should (equal (magent-agent-job-transcript job)
                           '(((role . "assistant") (content . "found it")))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-tools-child-agent-completion-persists-parent-session ()
  "Test child-agent completion updates and saves the parent session."
  (require 'magent-tools)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-session--pending-saves nil)
         (magent-session--save-timer nil)
         (magent--current-session nil)
         (parent-session (magent-session-create :id "parent-session"))
         (parent-context (magent-request-context-create
                          :id "parent-request"
                          :scope 'global
                          :session parent-session
                          :approval-session parent-session
                          :ui-visibility 'full))
         (agent (magent-agent-info-create
                 :name "explore"
                 :mode 'subagent))
         child-callback
         ui-events)
    (unwind-protect
        (let ((magent-tools--request-context parent-context)
              (magent-agent-job--runtimes (make-hash-table :test #'equal)))
          (magent-session-install 'global parent-session)
          (magent-test--record-session-entry parent-session 'user "spawn child")
          (cl-letf (((symbol-function 'magent-agent-registry-get)
                     (lambda (_name _scope) agent))
                    ((symbol-function 'magent-lifecycle-events-create-subagent-context)
                     (lambda (_title _parent _audit-context) 'child-context))
                    ((symbol-function 'magent-lifecycle-events-stop-subagent) #'ignore)
                    ((symbol-function 'magent-agent-run-turn)
                     (lambda (&rest args)
                       (let* ((request-state (car args))
                              (prompt
                               (magent-request-context-prompt request-state)))
                       (setq child-callback
                             (plist-get (cdr args) :on-complete))
                       (magent-test--record-session-entry
                        (magent-request-context-session request-state)
                        'user prompt)
                       (magent-test--record-session-entry
                        (magent-request-context-session request-state)
                        'assistant
                        (concat "child saw " prompt))
                       nil)))
                    ((symbol-function 'magent-lifecycle-events-emit)
                     (lambda (type &rest props)
                       (when (eq type 'agent-job-event)
                         (let ((job (plist-get props :job)))
                           (push (list (plist-get props :event)
                                       (magent-agent-job-id job)
                                       (magent-agent-job-status job)
                                       (plist-get props :detail))
                                 ui-events))))))
            (magent-tools--spawn-agent #'ignore "explore" "inspect" "scan")
            (should child-callback)
            (funcall child-callback
                     (magent-execution-result-completed "child answer"))
            (magent-session--flush-deferred-saves))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session))
                 (job (car (magent-session-agent-jobs loaded-session))))
            (should (= (length files) 1))
            (should job)
            (should (eq (magent-agent-job-status job) 'completed))
            (should (equal (magent-agent-job-result job) "child answer"))
            (should (equal (magent-agent-job-transcript job)
                           '(((role . "user")
                              (content . "inspect"))
                             ((role . "assistant")
                              (content . "child saw inspect")))))
            (should (assoc 'completed ui-events))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-llm-event-constructors ()
  "Test normalized LLM event constructors."
  (require 'magent-sampling)
  (let ((text (magent-sampling-text-delta-event "hello"))
        (reasoning (magent-sampling-reasoning-delta-event "thinking"))
        (reasoning-end (magent-sampling-reasoning-end-event))
        (tool (magent-sampling-tool-call-event
               "call-1" "read_file" '(:path "README.org") 'raw))
        (tool-batch-end
         (magent-sampling-tool-call-batch-end-event '(:provider gptel)))
        (completed (magent-sampling-completed-event
                    "done" '(:input 10 :output 5) 'stop))
        (err (magent-sampling-error-event "boom" '(:status 500))))
    (should (eq (magent-sampling-event-type text) 'text-delta))
    (should (equal (magent-sampling-event-text text) "hello"))
    (should (eq (magent-sampling-event-type reasoning) 'reasoning-delta))
    (should (equal (magent-sampling-event-text reasoning) "thinking"))
    (should (eq (magent-sampling-event-type reasoning-end) 'reasoning-end))
    (should (eq (magent-sampling-event-type tool) 'tool-call))
    (should (equal (magent-sampling-event-id tool) "call-1"))
    (should (equal (magent-sampling-event-name tool) "read_file"))
    (should (equal (magent-sampling-event-arguments tool) '(:path "README.org")))
    (should (eq (magent-sampling-event-raw tool) 'raw))
    (should (eq (magent-sampling-event-type tool-batch-end)
                'tool-call-batch-end))
    (should (equal (magent-sampling-event-metadata tool-batch-end)
                   '(:provider gptel)))
    (should (eq (magent-sampling-event-type completed) 'completed))
    (should (equal (magent-sampling-event-text completed) "done"))
    (should (equal (magent-sampling-event-usage completed) '(:input 10 :output 5)))
    (should (eq (magent-sampling-event-stop-reason completed) 'stop))
    (should (eq (magent-sampling-event-type err) 'error))
    (should (equal (magent-sampling-event-message err) "boom"))
    (should (equal (magent-sampling-event-metadata err) '(:status 500)))))

(ert-deftest magent-test-llm-event-plist-round-trip ()
  "Test normalized LLM events round-trip through plist shape."
  (require 'magent-sampling)
  (let* ((event (magent-sampling-tool-call-event
                 "call-1" "bash" '(:command "pwd") 'raw '(:provider gptel)))
         (plist (magent-sampling-event-to-plist event))
         (round-tripped (magent-sampling-event-from-plist plist)))
    (should (equal plist
                   '(:type tool-call
			   :id "call-1"
			   :name "bash"
			   :arguments (:command "pwd")
			   :raw raw
			   :metadata (:provider gptel))))
    (should (eq (magent-sampling-event-type round-tripped) 'tool-call))
    (should (equal (magent-sampling-event-id round-tripped) "call-1"))
    (should (equal (magent-sampling-event-name round-tripped) "bash"))
    (should (equal (magent-sampling-event-arguments round-tripped)
                   '(:command "pwd")))
    (should (equal (magent-sampling-event-metadata round-tripped)
                   '(:provider gptel)))))

(ert-deftest magent-test-llm-request-validation ()
  "Test normalized LLM request construction and validation."
  (require 'magent-sampling)
  (let ((request (magent-sampling-request-create
                  :prompt '((user . "hello"))
                  :system "system"
                  :tools '(read_file)
                  :model 'gpt-4o-mini
                  :backend 'gptel
                  :stream t
                  :callback #'ignore
                  :metadata '(:turn-id "turn-1"))))
    (should (magent-sampling-request-p request))
    (should (equal (magent-sampling-request-prompt request)
                   '((user . "hello"))))
    (should (equal (magent-sampling-request-system request) "system"))
    (should (equal (magent-sampling-request-tools request) '(read_file)))
    (should (eq (magent-sampling-request-model request) 'gpt-4o-mini))
    (should (eq (magent-sampling-request-backend request) 'gptel))
    (should (eq (magent-sampling-request-stream request) t))
    (should (eq (magent-sampling-request-callback request) #'ignore))
    (should-error (magent-sampling-request-create :callback "not-callable"))
    (should-error (magent-sampling-event-create 'not-an-event))))

(ert-deftest magent-test-llm-gptel-sample-calls-gptel-request ()
  "Test gptel adapter calls `gptel-request' through the request boundary."
  (require 'magent-sampling-gptel)
  (let ((captured-prompt nil)
        (captured-kwargs nil)
        (events nil)
        sample-handle)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (prompt &rest kwargs)
                 (setq captured-prompt prompt
                       captured-kwargs kwargs)
                 (funcall (plist-get kwargs :callback)
                          "hello"
                          '(:status "ok" :stream t))
                 (funcall (plist-get kwargs :callback)
                          t
                          '(:content "hello" :status "ok" :tokens (:total 3)))
                 'fake-fsm)))
      (setq sample-handle
            (magent-sampling-gptel-sample
             (magent-sampling-request-create
              :prompt '((user . "hello"))
              :system "system"
              :tools '(fake-tool)
              :model 'fake-model
              :backend 'fake-backend
              :stream t
              :callback (lambda (event) (push event events)))))
      (should (bufferp sample-handle)))
    (when (buffer-live-p sample-handle)
      (kill-buffer sample-handle))
    (should (equal captured-prompt '((user . "hello"))))
    (should (equal (plist-get captured-kwargs :system) "system"))
    (should (eq (plist-get captured-kwargs :stream) t))
    (should (plist-get captured-kwargs :fsm))
    (should (= (length events) 2))
    (let ((completed (car events))
          (delta (cadr events)))
      (should (eq (magent-sampling-event-type delta) 'text-delta))
      (should (equal (magent-sampling-event-text delta) "hello"))
      (should (eq (magent-sampling-event-type completed) 'completed))
      (should (equal (magent-sampling-event-text completed) "hello"))
      (should (equal (magent-sampling-event-usage completed) '(:total 3))))))

(ert-deftest magent-test-llm-gptel-disable-provider-tools-keeps-tool-specs ()
  "Test metadata can hide tools from gptel while keeping request tools."
  (require 'magent-sampling-gptel)
  (let ((captured-use-tools :unset)
        sample-handle)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-use-tools gptel-use-tools)
                 (funcall (plist-get kwargs :callback)
                          t '(:content "done" :status "ok"))
                 'fake-fsm)))
      (setq sample-handle
            (magent-sampling-gptel-sample
             (magent-sampling-request-create
              :prompt '((user . "hello"))
              :tools '(fake-tool)
              :stream t
              :metadata '(:disable-provider-tools t)
              :callback #'ignore))))
    (when (buffer-live-p sample-handle)
      (kill-buffer sample-handle))
    (should-not captured-use-tools)))

(ert-deftest magent-test-llm-gptel-include-reasoning-metadata-overrides-default ()
  "Test request metadata can override `magent-include-reasoning'."
  (require 'magent-sampling-gptel)
  (let ((magent-include-reasoning t)
        (captured-include-reasoning :unset)
        sample-handle)
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (setq captured-include-reasoning gptel-include-reasoning)
                 (funcall (plist-get kwargs :callback)
                          t '(:content "done" :status "ok"))
                 'fake-fsm)))
      (setq sample-handle
            (magent-sampling-gptel-sample
             (magent-sampling-request-create
              :prompt '((user . "hello"))
              :stream t
              :metadata '(:include-reasoning nil)
              :callback #'ignore))))
    (when (buffer-live-p sample-handle)
      (kill-buffer sample-handle))
    (should-not captured-include-reasoning)))

(ert-deftest magent-test-llm-gptel-callback-maps-reasoning-and-error ()
  "Test gptel adapter maps reasoning and error callbacks."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (request (magent-sampling-request-create
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer '(reasoning . "think") '(:status "ok" :stream t))
          (magent-sampling-gptel--callback
           request state buffer '(reasoning . t) '(:status "ok" :stream t))
          (magent-sampling-gptel--callback
           request state buffer nil '(:status "HTTP/2 400"
                                      :http-status 400
                                      :error
                                      (:message "context length exceeded"
                                       :type "invalid_request_error")))
          (should (= (length events) 3))
          (should (eq (magent-sampling-event-type (nth 2 events)) 'reasoning-delta))
          (should (equal (magent-sampling-event-text (nth 2 events)) "think"))
          (should (eq (magent-sampling-event-type (nth 1 events)) 'reasoning-end))
          (should (eq (magent-sampling-event-type (nth 0 events)) 'error))
          (should (equal (magent-sampling-event-message (nth 0 events))
                         "context length exceeded"))
          (should (equal (plist-get
                          (magent-sampling-event-metadata (nth 0 events))
                          :status)
                         "HTTP/2 400"))
          (should (= (plist-get
                      (magent-sampling-event-metadata (nth 0 events))
                      :http-status)
                     400)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-preserves-structured-curl-provider-error ()
  "A structured HTTP error survives gptel's generic JSON parse failure."
  (require 'magent-sampling-gptel)
  (let ((buffer (generate-new-buffer " *magent-test-curl-error*"))
        (info '(:uuid "response-marker"
                :error "Malformed JSON in response.")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert
             (concat
              "HTTP/1.1 200 Connection established\r\n\r\n"
              "HTTP/2 503\r\ncontent-type: application/json\r\n\r\n"
              "{\"error\":{\"message\":\"The engine is currently overloaded, "
              "please try again later\",\"type\":\"engine_overloaded_error\"}}"
              "(response-marker . 128)")))
          (magent-sampling-gptel--capture-curl-provider-error buffer info)
          (should
           (equal (plist-get info :magent-provider-error)
                  '(:message
                    "The engine is currently overloaded, please try again later"
                    :type "engine_overloaded_error")))
          (should
           (equal (magent-sampling-gptel--error-message info)
                  "The engine is currently overloaded, please try again later"))
          (should
           (equal (plist-get (magent-sampling-gptel--metadata info) :provider-error)
                  '(:message
                    "The engine is currently overloaded, please try again later"
                    :type "engine_overloaded_error"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-reasoning-only-done-completes-empty ()
  "Test reasoning-only provider responses complete without leaking reasoning."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (request (magent-sampling-request-create
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state))
         (fsm (gptel-make-fsm
               :info '(:status "ok"
			       :tokens (:total 3)
			       :stop-reason "stop"))))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer '(reasoning . "你好！") '(:status "ok"))
          (magent-sampling-gptel--handle-done request state buffer fsm)
          (magent-sampling-gptel--handle-done request state buffer fsm)
          (should-not (buffer-live-p buffer))
          (should (= (length events) 1))
          (let ((completed (car events)))
            (should (eq (magent-sampling-event-type completed) 'completed))
            (should (equal (magent-sampling-event-text completed) ""))
            (should (equal (magent-sampling-event-usage completed) '(:total 3)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-nonstream-reasoning-flushes-before-content ()
  "Test cached non-streaming reasoning is emitted before final content."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (request (magent-sampling-request-create
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer '(reasoning . "thinking") '(:status "ok"))
          (magent-sampling-gptel--callback
           request state buffer "answer" '(:status "ok"))
          (should (= (length events) 2))
          (let ((completed (car events))
                (reasoning (cadr events)))
            (should (eq (magent-sampling-event-type reasoning) 'reasoning-delta))
            (should (equal (magent-sampling-event-text reasoning) "thinking"))
            (should (eq (magent-sampling-event-type completed) 'completed))
            (should (equal (magent-sampling-event-text completed) "answer"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-nonstream-string-completes ()
  "Test non-streaming gptel string responses map to completion events."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (request (magent-sampling-request-create
                   :stream nil
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (magent-sampling-gptel--callback
     request state buffer "done" '(:status "ok" :tokens (:total 3)))
    (should-not (buffer-live-p buffer))
    (should (= (length events) 1))
    (let ((event (car events)))
      (should (eq (magent-sampling-event-type event) 'completed))
      (should (equal (magent-sampling-event-text event) "done"))
      (should (equal (magent-sampling-event-usage event) '(:total 3))))))

(ert-deftest magent-test-llm-gptel-textual-dsml-tool-call-becomes-tool-event ()
  "Test pure textual DSML tool calls are normalized before completion."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (text
          (concat
           "<｜｜DSML｜｜tool_calls>\n"
           "<｜｜DSML｜｜invoke name=\"bash\">\n"
           "<｜｜DSML｜｜parameter name=\"command\" string=\"true\">"
           "git diff test/magent-test.el | tail -n 120"
           "</｜｜DSML｜｜parameter>\n"
           "<｜｜DSML｜｜parameter name=\"reason\" string=\"true\">"
           "Read remainder of test diff"
           "</｜｜DSML｜｜parameter>\n"
           "</｜｜DSML｜｜invoke>\n"
           "</｜｜DSML｜｜tool_calls>"))
         (request (magent-sampling-request-create
                   :stream nil
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer text (list :status "ok" :content text))
          (should-not (buffer-live-p buffer))
          (let ((ordered (nreverse events)))
            (should (= (length ordered) 2))
            (let ((tool-event (car ordered))
                  (batch-event (cadr ordered)))
              (should (eq (magent-sampling-event-type tool-event) 'tool-call))
              (should (equal (magent-sampling-event-name tool-event) "bash"))
              (should (equal
                       (magent-sampling-event-arguments tool-event)
                       '(:command
                         "git diff test/magent-test.el | tail -n 120"
                         :reason
                         "Read remainder of test diff")))
              (should (eq (magent-sampling-event-type batch-event)
                          'tool-call-batch-end)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-agent-loop-coerces-textual-dsml-integer-arguments ()
  "Test textual DSML numeric pages are restored from the tool schema."
  (require 'magent-agent-loop)
  (require 'magent-sampling-gptel)
  (require 'gptel)
  (let* ((text
          (concat
           "<｜｜DSML｜｜tool_calls>\n"
           "<｜｜DSML｜｜invoke name=\"read_file\">\n"
           "<｜｜DSML｜｜parameter name=\"path\" string=\"true\">"
           "lisp/magent-agent-loop.el"
           "</｜｜DSML｜｜parameter>\n"
           "<｜｜DSML｜｜parameter name=\"start_line\" string=\"true\">"
           "121"
           "</｜｜DSML｜｜parameter>\n"
           "<｜｜DSML｜｜parameter name=\"line_count\" string=\"true\">"
           "100"
           "</｜｜DSML｜｜parameter>\n"
           "</｜｜DSML｜｜invoke>\n"
           "</｜｜DSML｜｜tool_calls>"))
         (event (car (magent-sampling-gptel--parse-dsml-tool-calls text)))
         (tool (gptel-make-tool
                :name "read_file"
                :description "read"
                :args (list '(:name "path" :type string)
                            '(:name "start_line" :type integer :optional t)
                            '(:name "line_count" :type integer :optional t))
                :function #'ignore))
         (loop (magent-agent-loop-create
                :request (magent-sampling-request-create :tools (list tool))))
         (call (magent-agent-loop-tool-event-to-call loop event))
         (raw-call (nth 3 call)))
    (should (equal (cadr call)
                   '("lisp/magent-agent-loop.el" 121 100)))
    (should (equal (plist-get raw-call :args)
                   '(:path "lisp/magent-agent-loop.el"
			   :start_line 121
			   :line_count 100)))))

(ert-deftest magent-test-agent-loop-rejects-unknown-textual-dsml-argument ()
  "Test textual DSML arguments outside the schema become tool errors."
  (require 'magent-agent-loop)
  (require 'magent-sampling-gptel)
  (require 'gptel)
  (let* ((text
          (concat
           "<｜｜DSML｜｜tool_calls>\n"
           "<｜｜DSML｜｜invoke name=\"read_file\">\n"
           "<｜｜DSML｜｜parameter name=\"path\" string=\"true\">"
           "lisp/magent-agent-shell.el"
           "</｜｜DSML｜｜parameter>\n"
           "<｜｜DSML｜｜parameter name=\"end_line\" string=\"true\">"
           "100"
           "</｜｜DSML｜｜parameter>\n"
           "</｜｜DSML｜｜invoke>\n"
           "</｜｜DSML｜｜tool_calls>"))
         (event (car (magent-sampling-gptel--parse-dsml-tool-calls text)))
         (tool (gptel-make-tool
                :name "read_file"
                :description "read"
                :args (list '(:name "path" :type string)
                            '(:name "start_line" :type integer :optional t)
                            '(:name "line_count" :type integer :optional t))
                :function #'ignore))
         (session (magent-session-create :id "session-dsml-invalid-args"))
         (loop (magent-test--loop-create-for-session
                session "Read file"
                :request (magent-sampling-request-create :tools (list tool))))
         outcome)
    (magent-agent-loop-apply-event loop event)
    (magent-agent-loop-dispatch-tool-calls
     loop
     (magent-tool-orchestrator-create
      :run-tool-function (lambda (&rest _args) (error "should not run")))
     (lambda (result) (setq outcome result)))
    (should (eq (plist-get outcome :status) 'failed))
    (let* ((message (magent-test--latest-tool-transcript session))
           (content (magent-test--transcript-content message))
           (result (plist-get content :result)))
      (should (string-match-p "unknown argument: end_line" result))
      (should (string-match-p
               "available arguments: path, start_line, line_count"
               result)))))

(ert-deftest magent-test-agent-loop-coerces-textual-dsml-schema-types ()
  "Test textual DSML values follow number, boolean, and array schemas."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((tool (gptel-make-tool
                :name "typed_tool"
                :description "typed"
                :args (list '(:name "ratio" :type number)
                            '(:name "enabled" :type boolean)
                            '(:name "names" :type array
                                    :items (:type string)))
                :function #'ignore))
         (normalized
          (magent-agent-loop--normalize-textual-tool-args
           tool '(:ratio "1.5" :enabled "false" :names "[\"a\",\"b\"]"))))
    (should (equal normalized
                   '(:ratio 1.5 :enabled :json-false :names ["a" "b"])))
    (should (equal (magent-agent-loop--tool-arg-values tool normalized t)
                   '(1.5 nil ["a" "b"])))))

(ert-deftest magent-test-llm-gptel-mixed-textual-dsml-tool-call-becomes-tool-event ()
  "Test mixed prose plus textual DSML tool calls becomes tool events."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (text
          (concat
           "I'll continue reading the remaining diff sections.\n\n"
           "<｜｜DSML｜｜tool_calls>\n"
           "<｜｜DSML｜｜invoke name=\"bash\">\n"
           "<｜｜DSML｜｜parameter name=\"command\" string=\"true\">"
           "git diff test/magent-test.el | sed -n '550,750p'"
           "</｜｜DSML｜｜parameter>\n"
           "<｜｜DSML｜｜parameter name=\"reason\" string=\"true\">"
           "Continue test diff"
           "</｜｜DSML｜｜parameter>\n"
           "</｜｜DSML｜｜invoke>\n"
           "</｜｜DSML｜｜tool_calls>"))
         (request (magent-sampling-request-create
                   :stream nil
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer text (list :status "ok" :content text))
          (should-not (buffer-live-p buffer))
          (let ((ordered (nreverse events)))
            (should (= (length ordered) 2))
            (let ((tool-event (car ordered))
                  (batch-event (cadr ordered)))
              (should (eq (magent-sampling-event-type tool-event) 'tool-call))
              (should (equal (magent-sampling-event-name tool-event) "bash"))
              (should (equal
                       (magent-sampling-event-arguments tool-event)
                       '(:command
                         "git diff test/magent-test.el | sed -n '550,750p'"
                         :reason
                         "Continue test diff")))
              (should (eq (magent-sampling-event-type batch-event)
                          'tool-call-batch-end)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-textual-dsml-malformed-completes ()
  "Test malformed textual DSML envelopes complete as text without looping."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (text
          (concat
           "<｜｜DSML｜｜tool_calls>\n"
           "<｜｜DSML｜｜invoke name=\"bash\">\n"
           (make-string 10000 ?x)
           "\n</｜｜DSML｜｜tool_calls>"))
         (request (magent-sampling-request-create
                   :stream nil
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer text (list :status "ok" :content text))
          (should-not (buffer-live-p buffer))
          (should (= (length events) 1))
          (let ((event (car events)))
            (should (eq (magent-sampling-event-type event) 'completed))
            (should (equal (magent-sampling-event-text event) text))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))



(ert-deftest magent-test-llm-gptel-stream-final-empty-content-keeps-chunks ()
  "Test streaming completion does not replace chunks with empty content."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (request (magent-sampling-request-create
                   :stream t
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer "MAGENT_TOOL_OK=42" '(:stream t))
          (magent-sampling-gptel--callback
           request state buffer t '(:content "" :tokens (:total 5)))
          (let ((event (car events)))
            (should (eq (magent-sampling-event-type event) 'completed))
            (should (equal (magent-sampling-event-text event)
                           "MAGENT_TOOL_OK=42"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-normalizes-tool-call ()
  "Test gptel adapter maps tool-call callbacks to normalized events."
  (require 'magent-sampling-gptel)
  (let* ((events nil)
         (result-callback #'ignore)
         (continuation #'ignore)
         (request (magent-sampling-request-create
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer
           (list 'tool-call
                 (list nil '(:path "README.org") result-callback
                       '(:id "call-1"
                         :name "read_file"
                         :args (:path "README.org"))))
           (list :status "ok" :magent-tool-continuation continuation))
          (should (= (length events) 2))
          (let ((batch-end (car events))
                (event (cadr events)))
            (should (eq (magent-sampling-event-type batch-end)
                        'tool-call-batch-end))
            (should (eq (magent-sampling-event-type event) 'tool-call))
            (should (equal (magent-sampling-event-id event) "call-1"))
            (should (equal (magent-sampling-event-name event) "read_file"))
            (should (equal (magent-sampling-event-arguments event)
                           '(:path "README.org")))
            (should (eq (magent-sampling-event-result-callback event)
                        result-callback))
            (should (eq (magent-sampling-event-continuation batch-end)
                        continuation))
            (should-not
             (plist-member (magent-sampling-event-metadata event) :last)))
          (should (buffer-live-p buffer)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-continues-native-parallel-tool-context ()
  "Tool results resume gptel's original parallel assistant message unchanged."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai)
  (let* ((backend (gptel-make-openai
                    "continuation"
                    :key "test-key"
                    :host "api.deepseek.com"
                    :endpoint "/v1/chat/completions"))
         (tool (gptel-make-tool
                :name "grep"
                :description "Search"
                :args '((:name "pattern" :type string))
                :function #'ignore))
         (tool-calls
          [(:id "call-1" :type "function"
            :function (:name "grep" :arguments "{\"pattern\":\"one\"}"))
           (:id "call-2" :type "function"
            :function (:name "grep" :arguments "{\"pattern\":\"two\"}"))])
         (assistant (list :role "assistant"
                          :content :null
                          :reasoning_content "Inspect both locations."
                          :tool_calls tool-calls))
         (data (list :messages (vector assistant)))
         (tool-use (list (list :id "call-1" :name "grep"
                               :args '(:pattern "one"))
                         (list :id "call-2" :name "grep"
                               :args '(:pattern "two"))))
         response
         next-state
         (state (magent-sampling-gptel--make-state))
         (info (list :backend backend
                     :data data
                     :tools (list tool)
                     :tool-use tool-use
                     :callback (lambda (value _info) (setq response value))))
         (fsm (gptel-make-fsm :state 'TOOL :info info)))
    (magent-sampling-gptel--handle-tool-use state fsm)
    (let ((calls (cdr response)))
      (should (= (length calls) 2))
      (funcall (nth 2 (nth 0 calls))
               (magent-tool-result-create
                :status 'completed :success t :output "one.el:10"))
      (funcall (nth 2 (nth 1 calls)) "two.el:20"))
    (cl-letf (((symbol-function 'gptel--fsm-transition)
               (lambda (_fsm state) (setq next-state state))))
      (funcall (plist-get info :magent-tool-continuation)))
    (let ((messages (plist-get data :messages)))
      (should (eq next-state 'WAIT))
      (should (= (length messages) 3))
      (should (eq (aref messages 0) assistant))
      (should (= (length (plist-get (aref messages 0) :tool_calls)) 2))
      (should (equal (plist-get (aref messages 0) :reasoning_content)
                     "Inspect both locations."))
      (should (equal (mapcar (lambda (message)
                               (plist-get message :tool_call_id))
                             (cdr (append messages nil)))
                     '("call-1" "call-2"))))))

(ert-deftest magent-test-llm-gptel-recovers-textual-tool-in-native-context ()
  "Textual tool recovery continues OpenAI chat context without forged history."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai)
  (let* ((backend (gptel-make-openai
                    "textual-continuation"
                    :key "test-key"
                    :host "api.deepseek.com"
                    :endpoint "/v1/chat/completions"))
         (prior-assistant
          (list :role "assistant"
                :content :null
                :reasoning_content "Inspect the widget implementation."
                :tool_calls
                [(:id "call-1" :type "function"
                  :function
                  (:name "read_file"
                   :arguments "{\"path\":\"widgets.py\"}"))]))
         (prior-result
          (list :role "tool" :tool_call_id "call-1" :content "source"))
         (data (list :messages (vector prior-assistant prior-result)))
         (text
          (concat
           "<｜｜DSML｜｜tool_calls>\n"
           "<｜｜DSML｜｜invoke name=\"grep\">\n"
           "<｜｜DSML｜｜parameter name=\"pattern\" string=\"true\">"
           "def update"
           "</｜｜DSML｜｜parameter>\n"
           "</｜｜DSML｜｜invoke>\n"
           "</｜｜DSML｜｜tool_calls>"))
         events
         next-state
         (request (magent-sampling-request-create
                   :stream t
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state))
         (info (list :stream t :backend backend :data data :content text))
         (fsm (gptel-make-fsm :state 'DONE :info info)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback
           request state buffer text info fsm)
          (magent-sampling-gptel--callback
           request state buffer t info fsm)
          (let* ((ordered (nreverse events))
                 (tool-event
                  (cl-find 'tool-call ordered
                           :key #'magent-sampling-event-type))
                 (batch-event
                  (cl-find 'tool-call-batch-end ordered
                           :key #'magent-sampling-event-type))
                 (continuation
                  (magent-sampling-event-continuation batch-event)))
            (should tool-event)
            (should (functionp
                     (magent-sampling-event-result-callback tool-event)))
            (should (functionp continuation))
            (should (eq (plist-get (magent-sampling-event-metadata batch-event)
                                   :source)
                        'textual-dsml))
            (should (buffer-live-p buffer))
            (funcall
             (magent-sampling-event-result-callback tool-event)
             (magent-tool-result-create
              :status 'completed
              :success t
              :output "widgets.py:1862:def update(self):"))
            (cl-letf (((symbol-function 'gptel--fsm-transition)
                       (lambda (_fsm state-name)
                         (setq next-state state-name))))
              (funcall continuation)
              (funcall continuation))
            (let* ((messages (plist-get data :messages))
                   (recovery (aref messages 2)))
              (should (eq next-state 'WAIT))
              (should (= (length messages) 3))
              (should (eq (aref messages 0) prior-assistant))
              (should (eq (aref messages 1) prior-result))
              (should (equal
                       (plist-get prior-assistant :reasoning_content)
                       "Inspect the widget implementation."))
              (should (= (cl-count "assistant" messages
                                   :key (lambda (message)
                                          (plist-get message :role))
                                   :test #'equal)
                         1))
              (should (equal (plist-get recovery :role) "user"))
              (should (string-match-p
                       "widgets.py:1862:def update"
                       (plist-get recovery :content)))
              (should (string-match-p
                       "native tool-call protocol"
                       (plist-get recovery :content))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-closes-empty-native-tool-context ()
  "Empty post-tool replies close the FSM so policy can change on retry."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai)
  (let* ((backend (gptel-make-openai
                    "empty-continuation"
                    :key "test-key"
                    :host "api.deepseek.com"
                    :endpoint "/v1/chat/completions"))
         (assistant
          (list :role "assistant"
                :content :null
                :reasoning_content "Inspect the source."
                :tool_calls
                [(:id "call-1" :type "function"
                  :function (:name "grep"
                             :arguments "{\"pattern\":\"update\"}"))]))
         (tool-result
          (list :role "tool" :tool_call_id "call-1" :content "match"))
         (data (list :messages (vector assistant tool-result)))
         events
         (request (magent-sampling-request-create
                   :stream t
                   :callback (lambda (event) (push event events))))
         (buffer (generate-new-buffer " *magent-test-gptel*"))
         (state (magent-sampling-gptel--make-state))
         (info (list :stream t
                     :backend backend
                     :data data
                     :content ""
                     :magent-after-tool-output t))
         (fsm (gptel-make-fsm :state 'DONE :info info)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--callback request state buffer t info fsm)
          (let* ((completed (car events))
                 (continuation
                  (magent-sampling-event-continuation completed)))
            (should (eq (magent-sampling-event-type completed) 'completed))
            (should (equal (magent-sampling-event-text completed) ""))
            (should-not continuation)
            (should-not (buffer-live-p buffer))
            (let ((messages (plist-get data :messages)))
              (should (= (length messages) 2))
              (should (eq (aref messages 0) assistant))
              (should (eq (aref messages 1) tool-result))
              (should (equal (plist-get assistant :reasoning_content)
                             "Inspect the source.")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-llm-gptel-sanitizes-tool-use-info ()
  "Test gptel adapter normalizes tool-use data before serialization."
  (require 'magent-sampling-gptel)
  (let* ((info (list :context '(:magent-sampling-gptel t)
                     :tool-use (list (list :id "call-1"
                                           :name 'emacs_eval
                                           :args '(:sexp (+ 20 22)
							 :missing nil)))))
         (tool-call (car (plist-get info :tool-use))))
    (magent-sampling-gptel--sanitize-info info)
    (should (equal (plist-get tool-call :name) "emacs_eval"))
    (should (equal (plist-get tool-call :args)
                   '(:sexp ["+" 20 22])))))

(ert-deftest magent-test-llm-gptel-sanitizes-assistant-tool-call-history ()
  "Test assistant tool-call history is safe for gptel JSON encoding."
  (require 'magent-sampling-gptel)
  (let* ((func (list :name 'emacs_eval
                     :arguments '(:sexp (+ 20 22)
					:ignored nil)))
         (tool-call (list :type "function"
                          :id "call-1"
                          :function func))
         (message (list :role "assistant"
                        :content :null
                        :tool_calls (vector tool-call)))
         (data (list :messages (vector message)))
         (info (list :context '(:magent-sampling-gptel t)
                     :data data)))
    (magent-sampling-gptel--sanitize-info info)
    (should (equal (plist-get func :name) "emacs_eval"))
    (should (stringp (plist-get func :arguments)))
    (should (equal (let ((json-object-type 'plist)
                         (json-array-type 'list))
                     (json-read-from-string
                      (plist-get func :arguments)))
                   '(:sexp ("+" 20 22))))))

(ert-deftest magent-test-agent-loop-accumulates-normalized-events ()
  "Test agent loop state updates from normalized events."
  (require 'magent-agent-loop)
  (let ((loop (magent-agent-loop-create)))
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "hel"))
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "lo"))
    (magent-agent-loop-apply-event
     loop (magent-sampling-reasoning-delta-event "think"))
    (magent-agent-loop-apply-event
     loop (magent-sampling-tool-call-event "call-1" "read_file" '(:path "README.org")))
    (magent-agent-loop-apply-event
     loop (magent-sampling-tool-call-batch-end-event))
    (should (equal (magent-agent-loop-text loop) "hello"))
    (should (equal (magent-agent-loop-reasoning loop) "think"))
    (should (= (length (magent-agent-loop-tool-calls loop)) 1))
    (should (eq (magent-agent-loop-status loop) 'tool-pending))))

(ert-deftest magent-test-agent-loop-completes-and-fails-from-events ()
  "Test completed and error events update loop terminal state."
  (require 'magent-agent-loop)
  (let ((completed-loop (magent-agent-loop-create))
        (failed-loop (magent-agent-loop-create)))
    (magent-agent-loop-apply-event
     completed-loop
     (magent-sampling-completed-event "done" '(:total 4) 'stop))
    (should (eq (magent-agent-loop-status completed-loop) 'completed))
    (should (equal (magent-agent-loop-result completed-loop) "done"))
    (should (equal (magent-agent-loop-usage completed-loop) '(:total 4)))
    (should (eq (magent-agent-loop-stop-reason completed-loop) 'stop))
    (magent-agent-loop-apply-event
     failed-loop
     (magent-sampling-error-event "boom"))
    (should (eq (magent-agent-loop-status failed-loop) 'failed))
    (should (equal (magent-agent-loop-error failed-loop) "boom"))))

(ert-deftest magent-test-agent-loop-completion-keeps-streamed-prefix ()
  "Test completion keeps text streamed within the current sample."
  (require 'magent-agent-loop)
  (let ((loop (magent-agent-loop-create)))
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "Checking buffers. "))
    (magent-agent-loop-apply-event
     loop (magent-sampling-completed-event "Done."))
    (should (equal (magent-agent-loop-result loop)
                   "Checking buffers. Done."))))

(ert-deftest magent-test-agent-loop-terminal-result-is-current-sample-only ()
  "Test sample boundaries separate the terminal result from the transcript."
  (require 'magent-agent-loop)
  (let ((loop (magent-agent-loop-create)))
    (magent-agent-loop-begin-sample loop)
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "Investigating. "))
    (magent-agent-loop-apply-event
     loop (magent-sampling-tool-call-event
           "call-1" "read_file" '(:path "one.el")))
    (magent-agent-loop-begin-sample loop)
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "Verifying. "))
    (magent-agent-loop-apply-event
     loop (magent-sampling-tool-call-event
           "call-2" "read_file" '(:path "two.el")))
    (magent-agent-loop-begin-sample loop)
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "Fixed."))
    (magent-agent-loop-apply-event
     loop (magent-sampling-completed-event "Fixed."))
    (should (equal (magent-agent-loop-sample-text loop) "Fixed."))
    (should (equal (magent-agent-loop-result loop) "Fixed."))
    (should (equal (magent-agent-loop-text loop)
                   "Investigating. Verifying. Fixed."))
    (should (equal (magent-agent-loop-transcript loop)
                   "Investigating. Verifying. Fixed."))))

(ert-deftest magent-test-agent-loop-discards-only-current-textual-sample ()
  "Test textual tool normalization preserves earlier sample transcript."
  (require 'magent-agent-loop)
  (let ((loop (magent-agent-loop-create)))
    (magent-agent-loop-begin-sample loop)
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "Keep this. "))
    (magent-agent-loop-begin-sample loop)
    (magent-agent-loop-apply-event
     loop (magent-sampling-text-delta-event "<tool>discard</tool>"))
    (magent-agent-loop-discard-sample-text loop)
    (should (equal (magent-agent-loop-text loop) "Keep this. "))
    (should (equal (magent-agent-loop-sample-text loop) ""))
    (should-not (magent-agent-loop-result loop))))

(ert-deftest magent-test-agent-loop-completion-does-not-use-reasoning ()
  "Test empty final content does not leak reasoning as assistant text."
  (require 'magent-agent-loop)
  (let ((loop (magent-agent-loop-create)))
    (magent-agent-loop-apply-event
     loop (magent-sampling-reasoning-delta-event "MAGENT_TOOL_OK=42"))
    (magent-agent-loop-apply-event
     loop (magent-sampling-completed-event ""))
    (should (equal (magent-agent-loop-result loop)
                   ""))))

(ert-deftest magent-test-agent-loop-start-wraps-request-callback ()
  "Test loop start wraps request callback and invokes the sampler."
  (require 'magent-agent-loop)
  (let* ((forwarded nil)
         (sampled-request nil)
         (request (magent-sampling-request-create
                   :prompt '((user . "hello"))
                   :stream t
                   :callback (lambda (event) (push event forwarded))))
         (loop (magent-agent-loop-create
                :request request
                :sampler (lambda (sample-request)
                           (setq sampled-request sample-request)
                           (funcall (magent-sampling-request-callback sample-request)
                                    (magent-sampling-text-delta-event "hi"))
                           (funcall (magent-sampling-request-callback sample-request)
                                    (magent-sampling-completed-event "hi"))
                           'sample-started))))
    (should (eq (magent-agent-loop-start loop) 'sample-started))
    (should (magent-sampling-request-p sampled-request))
    (should (not (eq sampled-request request)))
    (should (equal (magent-agent-loop-text loop) "hi"))
    (should (equal (magent-agent-loop-result loop) "hi"))
    (should (eq (magent-agent-loop-status loop) 'completed))
    (should (= (length forwarded) 2))))

(ert-deftest magent-test-agent-loop-records-tool-result-in-session ()
  "Test agent loop records model-visible tool results in session."
  (require 'magent-agent-loop)
  (let* ((session (magent-session-create :id "session-1"))
         (loop (magent-test--loop-create-for-session
                session "Read README")))
    (magent-agent-loop-record-tool-result
     loop nil '(:path "README.org") '(:id "call-1" :name "read_file")
     (magent-test-tool-result "content"))
    (let* ((message (magent-test--latest-tool-transcript session))
           (content (magent-test--transcript-content message))
           (thread (magent-session-thread-ledger session))
           (turn (car (magent-thread-turns thread)))
           (item (cl-find 'tool (magent-thread-turn-items turn)
                          :key #'magent-thread-item-type)))
      (should (eq (magent-test--transcript-role message) 'tool))
      (should (equal (plist-get content :id) "call-1"))
      (should (equal (plist-get content :name) "read_file"))
      (should (equal (plist-get content :args) '(:path "README.org")))
      (should (equal (plist-get content :result) "content"))
      (should (equal (magent-thread-item-metadata item)
                     '(:source "tool-result"))))))

(ert-deftest magent-test-agent-loop-projects-oversized-tool-result-once ()
  "Provider and ledger share one failed-result projection and spill id."
  (require 'magent-agent-loop)
  (let* ((magent-session-directory (make-temp-file "magent-loop-spill-" t))
         (magent-tool-result-model-max-length 40)
         (magent-tool-result-model-preview-length 20)
         (session (magent-session-create :id "loop-spill"))
         (context (magent-request-context-create
                   :scope 'global :session session))
         (payload (make-string 200 ?f))
         (tool (gptel-make-tool
                :name "bash"
                :args (list '(:name "command" :type string))
                :function
                (lambda (_command)
                  (magent-tool-result-create
                   :status 'failed :success nil :exit-code 7
                   :output payload :error payload))
                :async nil))
         (loop (magent-test--loop-create-for-session
                session "Run large command"
                :request-context context
                :request (magent-sampling-request-create :tools (list tool))))
         provider-result
         done)
    (unwind-protect
        (progn
          (magent-agent-loop-apply-event
           loop
           (magent-sampling-tool-call-event
            "spill-call" "bash" '("large")
            '(:id "spill-call" :name "bash")
            nil
            (lambda (value) (setq provider-result value))))
          (magent-agent-loop-dispatch-tool-calls
           loop
           (magent-agent-loop-create-orchestrator
            loop '((bash . allow)) context)
           (lambda (&optional _outcome) (setq done t)))
          (should done)
          (let* ((thread (magent-session-thread-ledger session))
                 (item (cl-find "spill-call" (magent-thread-all-items thread)
                                :key #'magent-thread-item-call-id
                                :test #'equal))
                 (ledger-result (magent-thread-item-output item))
                 (spill (plist-get (magent-thread-item-metadata item) :spill))
                 (result-id (plist-get spill :result-id))
                 (directory (magent-tool-output-spill--directory
                             'global "loop-spill")))
            (should (equal provider-result ledger-result))
            (should (= 1 (length (magent-tool-output-spill--files directory))))
            (let ((header-start
                   (string-match "\\[Tool result: status=failed;"
                                 ledger-result)))
              (should header-start)
              (should-not
               (string-match "\\[Tool result: status=failed;"
                             ledger-result (1+ header-start))))
            (let ((id-start (string-match (regexp-quote result-id)
                                          ledger-result)))
              (should id-start)
              (should-not (string-match (regexp-quote result-id)
                                        ledger-result (1+ id-start))))
            (should (equal
                     payload
                     (with-temp-buffer
                       (insert-file-contents
                        (magent-tool-output-spill-file
                         'global "loop-spill" result-id))
                       (buffer-string))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-agent-loop-tool-args-drop-json-null ()
  "Test JSON null tool args are omitted from model-visible args."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((tool (gptel-make-tool
                :name "read_file"
                :description "read"
                :args (list '(:name "path" :type string)
                            '(:name "reason" :type string))
                :function #'ignore))
         (values (magent-agent-loop--tool-arg-values
                  tool
                  '(:path :null :reason :null))))
    (should (equal values '(nil nil)))
    (should
     (equal
      (magent-agent-loop--tool-args-plist
       tool values '(:id "call-1" :name "read_file"))
      nil))))

(ert-deftest magent-test-agent-loop-records-tool-approval-metadata ()
  "Test tool approval metadata is preserved in ledger tool items."
  (require 'magent-agent-loop)
  (let* ((session (magent-session-create :id "session-approval"))
         (loop (magent-test--loop-create-for-session
                session "Read with approval")))
    (magent-agent-loop-record-tool-result
     loop nil '(:path "README.org")
     '(:id "call-1"
	   :name "read_file"
	   :approval-decision allow
	   :approval-source rule-allow)
     (magent-test-tool-result "content"))
    (let* ((thread (magent-session-thread-ledger session))
           (turn (car (magent-thread-turns thread)))
           (item (cl-find 'tool (magent-thread-turn-items turn)
                          :key #'magent-thread-item-type)))
      (should (equal (magent-thread-item-metadata item)
                     '(:source "tool-result"
			       :approval-decision "allow"
			       :approval-source "rule-allow"))))))

(ert-deftest magent-test-agent-loop-dispatches-known-tool-call ()
  "Test agent loop dispatches known tools through the orchestrator."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((session (magent-session-create :id "session-1"))
         (project-root (file-truename default-directory))
         (canonical-readme
          (file-truename (expand-file-name "README.org" project-root)))
         (request-context
          (magent-request-context-create
           :scope project-root :project-root project-root :session session))
         (tool (gptel-make-tool
                :name "read_file"
                :description "read"
                :args (list '(:name "path" :type string))
                :function
                (lambda (path)
                  (magent-test-tool-result (format "read %s" path)))
                :async nil))
         (request (magent-sampling-request-create :tools (list tool)))
         (loop (magent-test--loop-create-for-session
                session "Read README"
                :request request))
         done)
    (magent-agent-loop-apply-event
     loop
     (magent-sampling-tool-call-event
      "call-1" "read_file" '("README.org") '(:id "call-1" :name "read_file")))
    (magent-agent-loop-dispatch-tool-calls
     loop
     (magent-tool-orchestrator-create
      :permission (magent-permission-defaults)
      :request-context request-context
      :run-tool-function
      (lambda (tool-spec cb arg-values _resource-identity)
        (funcall cb (apply (gptel-tool-function tool-spec) arg-values)))
      :file-arg-index-function (lambda (_args-spec) 0)
      :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
      :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
     (lambda (&optional _result) (setq done t)))
    (should done)
    (let* ((message (magent-test--latest-tool-transcript session))
           (content (magent-test--transcript-content message)))
      (should (eq (magent-test--transcript-role message) 'tool))
      (should (equal (plist-get content :id) "call-1"))
      (should (equal (plist-get content :name) "read_file"))
      (should (equal (plist-get content :args)
                     (list :path canonical-readme)))
      (should (equal (plist-get content :result)
                     (format "read %s" canonical-readme))))))

(ert-deftest magent-test-agent-loop-records-unknown-tool-error ()
  "Test agent loop records unknown tools as model-visible errors."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((session (magent-session-create :id "session-1"))
         (known (gptel-make-tool
                 :name "read_file"
                 :description "read"
                 :args nil
                 :function #'ignore
                 :async nil))
         (loop (magent-test--loop-create-for-session
                session "Use missing tool"
                :request (magent-sampling-request-create :tools (list known))))
         done)
    (magent-agent-loop-apply-event
     loop
     (magent-sampling-tool-call-event
      "call-1" "missing_tool" '(:x 1) '(:id "call-1" :name "missing_tool")))
    (magent-agent-loop-dispatch-tool-calls
     loop
     (magent-tool-orchestrator-create
      :run-tool-function (lambda (&rest _args)
                           (error "should not run")))
     (lambda (&optional _result) (setq done t)))
    (should done)
    (let* ((message (magent-test--latest-tool-transcript session))
           (content (magent-test--transcript-content message)))
      (should (eq (magent-test--transcript-role message) 'tool))
      (should (equal (plist-get content :name) "missing_tool"))
      (should (string-match-p
               "tool 'missing_tool' not found"
               (plist-get content :result))))))

(ert-deftest magent-test-agent-loop-continue-rebuilds-prompt-from-session ()
  "Test loop continuation samples from the latest session transcript."
  (require 'magent-agent-loop)
  (let* ((session (magent-session-create :id "session-1"))
         (sampled-prompt nil)
         (request (magent-sampling-request-create
                   :prompt '((prompt . "old"))
                   :system "system"
                   :stream t))
         (loop (magent-test--loop-create-for-session
                session "Run tool"
                :request request
                :sampler (lambda (sample-request)
                           (setq sampled-prompt
                                 (magent-sampling-request-prompt sample-request))
                           'continued))))
    (magent-agent-loop-record-tool-result
     loop nil '(:path "README.org") '(:id "call-1" :name "read_file")
     (magent-test-tool-result "content"))
    (should (eq (magent-agent-loop-continue loop) 'continued))
    (should (equal sampled-prompt
                   '((prompt . "Run tool")
                     (tool :id "call-1"
                           :name "read_file"
                           :args (:path "README.org")
                           :result "content"))))))

(ert-deftest magent-test-agent-loop-runs-duplicate-emacs-eval-calls ()
  "Test duplicate emacs_eval calls flow through normal tool execution."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((tool-runs nil)
         (results nil)
         (tool (gptel-make-tool
                :name "emacs_eval"
                :description "eval"
                :args (list '(:name "sexp" :type string))
                :function (lambda (sexp)
                            (push sexp tool-runs)
                            (magent-test-tool-result
                             (format "result %d" (length tool-runs))))
                :async nil))
         (loop (magent-agent-loop-create))
         (context (magent-request-context-create
                   :ui-visibility 'summary-only)))
    (magent-agent-loop-run-tool
     loop context tool (lambda (result) (push result results))
     (list "(length (buffer-list))"))
    (magent-agent-loop-run-tool
     loop context tool (lambda (result) (push result results))
     (list "(length (buffer-list))"))
    (should (equal (nreverse tool-runs)
                   '("(length (buffer-list))"
                     "(length (buffer-list))")))
    (should (= (length results) 2))
    (should (equal (mapcar #'magent-test-tool-output (nreverse results))
                   '("result 1" "result 2")))))

(ert-deftest magent-test-agent-loop-run-tool-emits-visible-events ()
  "Test loop tool events carry normalized visible presentation data."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((events nil)
         (result nil)
         (tool (gptel-make-tool
                :name "bash"
                :description "shell"
                :args (list '(:name "command" :type string)
                            '(:name "reason" :type string))
                :function (lambda (command)
                            (magent-test-tool-result
                             (format "ran %s" command)))
                :async nil))
         (context (magent-request-context-create
                   :ui-visibility 'full
                   :event-context 'ctx))
         (loop (magent-agent-loop-create)))
    (cl-letf (((symbol-function 'magent-lifecycle-events-emit)
               (lambda (type &rest props)
                 (push (cons type props) events))))
      (magent-agent-loop-run-tool
       loop context tool (lambda (value) (setq result value))
       (list "echo hi" "inspect shell")))
    (should (equal (magent-test-tool-output result) "ran echo hi"))
    (let ((ordered-events (nreverse events)))
      (should (equal (mapcar #'car ordered-events)
                     '(tool-call-start tool-call-end)))
      (let ((start (cdr (car ordered-events))))
        (should (eq (plist-get start :context) 'ctx))
        (should (equal (plist-get start :tool-name) "bash"))
        (should (plist-get start :ui-visible))
        (should (equal (plist-get start :summary)
                       "[inspect shell] echo hi"))))))

(ert-deftest magent-test-agent-loop-start-installs-request-abort-controller ()
  "Test loop start exposes its abort controller on request context."
  (require 'magent-agent-loop)
  (let* ((context (magent-request-context-create))
         (request (magent-sampling-request-create
                   :prompt '((prompt . "hello"))))
         (loop (magent-agent-loop-create
                :request request
                :request-context context
                :sampler (lambda (_request) 'handle))))
    (should (eq (magent-agent-loop-start loop) 'handle))
    (should (eq (magent-request-context-abort-controller context)
                (magent-agent-loop-abort-controller loop)))))

(ert-deftest magent-test-agent-loop-start-schedules-request-timeout ()
  "Test loop start aborts and reports timeout for hung provider requests."
  (require 'magent-agent-loop)
  (let ((scheduled nil)
        (cancelled nil)
        (aborted-handle nil)
        (events nil)
        (magent-request-timeout 5))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (secs repeat fn &rest args)
                 (setq scheduled (list secs repeat fn args))
                 'timeout-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer)
                 (setq cancelled timer)))
              ((symbol-function 'magent-agent-loop--abort-request-handle)
               (lambda (handle)
                 (setq aborted-handle handle))))
      (let* ((request (magent-sampling-request-create
                       :prompt '((prompt . "hello"))
                       :callback (lambda (event) (push event events))))
             (loop (magent-agent-loop-create
                    :request request
                    :sampler (lambda (_request) 'provider-handle))))
        (should (eq (magent-agent-loop-start loop) 'provider-handle))
        (should (equal (car scheduled) 5))
        (should (eq (magent-agent-loop-request-timeout-timer loop)
                    'timeout-timer))
        (apply (nth 2 scheduled) (nth 3 scheduled))
        (should (eq aborted-handle 'provider-handle))
        (should (eq (magent-agent-loop-status loop) 'failed))
        (should (string-match-p "Request timed out after 5 seconds"
                                (magent-agent-loop-error loop)))
        (should (eq (magent-sampling-event-type (car events)) 'error))
        (should-not (magent-agent-loop-request-timeout-timer loop))
        (should-not cancelled)))))

(ert-deftest magent-test-agent-loop-terminal-event-cancels-request-timeout ()
  "Test completed provider requests cancel their timeout timer."
  (require 'magent-agent-loop)
  (let ((cancelled nil)
        (magent-request-timeout 5))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (list :timer fn args)))
              ((symbol-function 'cancel-timer)
               (lambda (timer)
                 (setq cancelled timer))))
      (let* ((sampled-request nil)
             (request (magent-sampling-request-create
                       :prompt '((prompt . "hello"))))
             (loop (magent-agent-loop-create
                    :request request
                    :sampler (lambda (sample-request)
                               (setq sampled-request sample-request)
                               'provider-handle))))
        (magent-agent-loop-start loop)
        (let ((timer (magent-agent-loop-request-timeout-timer loop)))
          (funcall (magent-sampling-request-callback sampled-request)
                   (magent-sampling-completed-event "done"))
          (should (eq cancelled timer))
          (should-not (magent-agent-loop-request-timeout-timer loop)))))))

(ert-deftest magent-test-agent-loop-tool-call-without-batch-end-times-out ()
  "A provider that omits tool-call-batch-end cannot leave the loop hung."
  (require 'magent-agent-loop)
  (let ((magent-request-timeout 5)
        scheduled
        sampled-request
        aborted-handle)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (setq scheduled (cons fn args))
                 (list :timer fn args)))
              ((symbol-function 'cancel-timer) #'ignore)
              ((symbol-function 'magent-agent-loop--abort-request-handle)
               (lambda (handle) (setq aborted-handle handle))))
      (let* ((request (magent-sampling-request-create
                       :prompt '((prompt . "hello"))))
             (loop (magent-agent-loop-create
                    :request request
                    :sampler (lambda (sample-request)
                               (setq sampled-request sample-request)
                               'provider-handle))))
        (magent-agent-loop-start loop)
        (funcall (magent-sampling-request-callback sampled-request)
                 (magent-sampling-tool-call-event
                  "call-1" "read_file" '(:path "README.org")))
        (should (eq (magent-agent-loop-status loop) 'tool-pending))
        (apply (car scheduled) (cdr scheduled))
        (should (eq aborted-handle 'provider-handle))
        (should (eq (magent-agent-loop-status loop) 'failed))
        (should (string-match-p "timed out"
                                (magent-agent-loop-error loop)))))))

(ert-deftest magent-test-agent-loop-synchronous-batch-end-leaves-no-timeout ()
  "A synchronous tool batch terminal event is not re-armed after sampling."
  (require 'magent-agent-loop)
  (let ((magent-request-timeout 5)
        (scheduled-count 0))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (setq scheduled-count (1+ scheduled-count))
                 (list :timer fn args)))
              ((symbol-function 'cancel-timer) #'ignore))
      (let* ((request (magent-sampling-request-create
                       :prompt '((prompt . "hello"))))
             (loop (magent-agent-loop-create
                    :request request
                    :sampler
                    (lambda (sample-request)
                      (let ((callback
                             (magent-sampling-request-callback sample-request)))
                        (funcall callback
                                 (magent-sampling-tool-call-event
                                  "call-1" "read_file"
                                  '(:path "README.org")))
                        (funcall callback
                                 (magent-sampling-tool-call-batch-end-event)))
                      'provider-handle))))
        (magent-agent-loop-start loop)
        (should (= scheduled-count 1))
        (should (eq (magent-agent-loop-status loop) 'tool-pending))
        (should-not (magent-agent-loop-request-timeout-timer loop))))))

(ert-deftest magent-test-agent-loop-abort-clears-request-context-controller ()
  "Test loop abort clears its request-context abort controller."
  (require 'magent-agent-loop)
  (let* ((context (magent-request-context-create))
         (loop (magent-agent-loop-create :request-context context)))
    (setf (magent-request-context-abort-controller context)
          (magent-agent-loop-abort-controller loop))
    (cl-letf (((symbol-function 'magent-lifecycle-events-end-turn) #'ignore))
      (magent-agent-loop-abort loop))
    (should (eq (magent-agent-loop-status loop) 'cancelled))
    (should-not (magent-request-context-abort-controller context))))

(ert-deftest magent-test-agent-loop-abort-ends-only-owned-event-context ()
  "Abort terminalizes a loop-owned turn but never an inherited context."
  (require 'magent-agent-loop)
  (let* ((owned-event (magent-lifecycle-events-context-create :turn-id "owned"))
         (inherited-event
          (magent-lifecycle-events-context-create :turn-id "inherited"))
         (owned-request
          (magent-request-context-create :event-context owned-event))
         (inherited-request
          (magent-request-context-create :event-context inherited-event))
         (owned-loop
          (magent-agent-loop-create
           :request-context owned-request
           :event-context owned-event
           :owns-event-context-p t))
         (inherited-loop
          (magent-agent-loop-create
           :request-context inherited-request
           :event-context inherited-event
           :owns-event-context-p nil))
         ended)
    (cl-letf (((symbol-function 'magent-lifecycle-events-end-turn)
               (lambda (context status &optional detail)
                 (push (list context status detail) ended))))
      (magent-agent-loop-abort inherited-loop)
      (magent-agent-loop-abort owned-loop))
    (should (= (length ended) 1))
    (should (eq (caar ended) owned-event))
    (should (eq (cadar ended) 'cancelled))))

(ert-deftest magent-test-agent-loop-abort-interrupts-ledger-turn ()
  "Test loop abort marks its ledger turn interrupted and schedules a save."
  (require 'magent-agent-loop)
  (let* ((magent-session--current-scope "/tmp/project")
         (session (magent-session-create :id "session-1"))
         (thread (magent-session-thread-ledger session))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'reasoning))
         (context (magent-request-context-create
                   :scope "/tmp/project"
                   :session session
                   :turn-id (magent-thread-turn-id turn)))
         (loop (magent-agent-loop-create
                :session session
                :turn-id (magent-thread-turn-id turn)
                :request-context context))
         saved)
    (setf (magent-request-context-abort-controller context)
          (magent-agent-loop-abort-controller loop))
    (cl-letf (((symbol-function 'magent-lifecycle-events-end-turn) #'ignore)
              ((symbol-function 'magent-session-save-deferred-for-session)
               (lambda (saved-session saved-scope &optional _delay)
                 (setq saved (list saved-session saved-scope)))))
      (magent-agent-loop-abort loop))
    (should (eq (magent-thread-turn-status turn) 'interrupted))
    (should (eq (magent-thread-item-status item) 'cancelled))
    (should (eq (car saved) session))
    (should (equal (cadr saved) "/tmp/project"))))

(ert-deftest magent-test-agent-loop-run-tool-marks-summary-only-events-hidden ()
  "Test summary-only request contexts mark lifecycle events non-visible."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((events nil)
         (result nil)
         (tool (gptel-make-tool
                :name "read_file"
                :description "read"
                :args (list '(:name "path" :type string))
                :function
                (lambda (path)
                  (magent-test-tool-result (format "read %s" path)))
                :async nil))
         (context (magent-request-context-create
                   :ui-visibility 'summary-only))
         (loop (magent-agent-loop-create)))
    (cl-letf (((symbol-function 'magent-lifecycle-events-emit)
               (lambda (type &rest props)
                 (push (cons type props) events))))
      (magent-agent-loop-run-tool
       loop context tool (lambda (value) (setq result value))
       (list "README.org")))
    (should (equal (magent-test-tool-output result) "read README.org"))
    (let ((ordered (nreverse events)))
      (should (equal (mapcar #'car ordered)
                     '(tool-call-start tool-call-end)))
      (dolist (event ordered)
        (should-not (plist-get (cdr event) :ui-visible))))))

(ert-deftest magent-test-agent-loop-tool-queue-serializes-async-tools ()
  "Test loop tool queue runs the next tool after async completion."
  (require 'magent-agent-loop)
  (require 'gptel)
  (let* ((first-callback nil)
         (order nil)
         (results nil)
         (async-tool (gptel-make-tool
                      :name "first"
                      :description "first"
                      :args nil
                      :function (lambda (callback)
                                  (push 'first-start order)
                                  (setq first-callback callback))
                      :async t))
         (sync-tool (gptel-make-tool
                     :name "second"
                     :description "second"
                     :args nil
                     :function (lambda ()
                                 (push 'second-run order)
                                 (magent-test-tool-result "second-result"))
                     :async nil))
         (loop (magent-agent-loop-create)))
    (cl-letf (((symbol-function 'magent-lifecycle-events-emit) #'ignore))
      (magent-agent-loop-run-tool
       loop nil async-tool (lambda (value) (push value results)) nil)
      (magent-agent-loop-run-tool
       loop nil sync-tool (lambda (value) (push value results)) nil)
      (should (equal order '(first-start)))
      (should first-callback)
      (funcall first-callback (magent-test-tool-result "first-result")))
    (should (equal (nreverse order) '(first-start second-run)))
    (should (equal (mapcar #'magent-test-tool-output (nreverse results))
                   '("first-result" "second-result")))))

(ert-deftest magent-test-agent-loop-abort-drops-late-async-tool-result ()
  "Test loop abort suppresses late async tool completions."
  (require 'magent-agent-loop)
  (require 'magent-tools)
  (require 'gptel)
  (let* ((tool-callback nil)
         (cleanup nil)
         (result nil)
         (events nil)
         (tool (gptel-make-tool
                :name "emacs_eval"
                :description "eval"
                :args (list '(:name "sexp" :type string))
                :function (lambda (callback sexp)
                            (should (equal sexp "(sleep-for 1)"))
                            (magent-tools--register-cancel-cleanup
                             (lambda () (setq cleanup 'ran)))
                            (setq tool-callback callback))
                :async t))
         (loop (magent-agent-loop-create)))
    (cl-letf (((symbol-function 'magent-lifecycle-events-emit)
               (lambda (type &rest props)
                 (push (cons type props) events))))
      (magent-agent-loop-run-tool
       loop nil tool (lambda (value) (setq result value))
       (list "(sleep-for 1)"))
      (should tool-callback)
      (should (assq 'tool-call-start events))
      (magent-agent-loop-abort loop)
      (should (eq cleanup 'ran))
      (funcall tool-callback (magent-test-tool-result "\"done\"")))
    (should-not result)
    (should-not (assq 'tool-call-end events))))

(ert-deftest magent-test-session-list-files-prefers-project-then-global ()
  "Test resume ordering groups current project first, then others, then global."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (project-root (file-truename (directory-file-name (make-temp-file "magent-project-" t))))
         (other-project (file-truename (directory-file-name (make-temp-file "magent-project-" t))))
         (project-dir (expand-file-name
                       (concat "projects/" (secure-hash 'sha1 project-root))
                       magent-session-directory))
         (other-project-dir (expand-file-name
                             (concat "projects/" (secure-hash 'sha1 other-project))
                             magent-session-directory))
         (global-file (expand-file-name
                       "session-20260316-100000.json"
                       (expand-file-name "global" magent-session-directory)))
         (project-file (expand-file-name "session-20260317-100000.json" project-dir))
         (other-project-file (expand-file-name "session-20260315-100000.json" other-project-dir))
         (older-time (date-to-time "2026-03-16 10:00:00"))
         (newer-time (date-to-time "2026-03-17 10:00:00"))
         (oldest-time (date-to-time "2026-03-15 10:00:00")))
    (unwind-protect
        (progn
          (magent-test--write-session-fixture
           magent-session-directory "session-20260316-100000"
           'global "Global chat")
          (magent-test--write-session-fixture
           magent-session-directory "session-20260317-100000"
           project-root "Project work item")
          (magent-test--write-session-fixture
           magent-session-directory "session-20260315-100000"
           other-project "Other project item")
          (set-file-times global-file older-time)
          (set-file-times project-file newer-time)
          (set-file-times other-project-file oldest-time)
          (setq magent-session--current-scope project-root)
          (should (equal (magent-session-list-files)
                         (list project-file other-project-file global-file)))
          (should (equal (magent-session--file-group project-file)
                         (format "Current Project: %s"
                                 (abbreviate-file-name project-root))))
          (should (equal (magent-session--file-group other-project-file)
                         (format "Project: %s"
                                 (abbreviate-file-name other-project)))))
      (delete-directory magent-session-directory t)
      (delete-directory project-root t)
      (delete-directory other-project t))))

(ert-deftest magent-test-session-list-files-sorts-within-group-by-mtime ()
  "Test files inside one group are ordered newest-to-oldest by mtime."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (global-directory (expand-file-name "global" magent-session-directory))
         (newer-file (expand-file-name "session-20260317-120000.json"
                                       global-directory))
         (older-file (expand-file-name "session-20260317-110000.json"
                                       global-directory))
         (newer-mtime (encode-time 0 0 1 1 1 2020))
         (older-mtime (encode-time 0 0 1 1 1 2030)))
    (unwind-protect
        (progn
          (magent-test--write-session-fixture
           magent-session-directory "session-20260317-120000"
           'global "Newer session")
          (magent-test--write-session-fixture
           magent-session-directory "session-20260317-110000"
           'global "Older session")
          (set-file-times newer-file newer-mtime)
          (set-file-times older-file older-mtime)
          (should (equal (magent-session-list-files)
                         (list older-file newer-file))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-list-files-caches-metadata-while-sorting ()
  "Test saved-session listing parses each file's metadata at most once."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--metadata-cache (make-hash-table :test #'equal))
         (project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (project-dir (expand-file-name
                       (concat "projects/" (secure-hash 'sha1 project-root))
                       magent-session-directory))
         (global-directory (expand-file-name "global" magent-session-directory))
         (global-file-a (expand-file-name "session-20260317-100000.json"
                                          global-directory))
         (global-file-b (expand-file-name "session-20260317-090000.json"
                                          global-directory))
         (project-file-a (expand-file-name "session-20260317-120000.json"
                                           project-dir))
         (project-file-b (expand-file-name "session-20260317-110000.json"
                                           project-dir))
         (files (list project-file-a project-file-b
                      global-file-a global-file-b))
         (read-count 0)
         (original-read
          (symbol-function 'magent-session--read-file-metadata)))
    (unwind-protect
        (progn
          (dolist (id '("session-20260317-100000"
                        "session-20260317-090000"))
            (magent-test--write-session-fixture
             magent-session-directory id 'global "Global"))
          (dolist (id '("session-20260317-120000"
                        "session-20260317-110000"))
            (magent-test--write-session-fixture
             magent-session-directory id project-root "Project"))
          (setq magent-session--current-scope project-root)
          (cl-letf (((symbol-function 'magent-session--read-file-metadata)
                     (lambda (file)
                       (cl-incf read-count)
                       (funcall original-read file))))
            (should (equal (sort (magent-session-list-files) #'string<)
                           (sort (copy-sequence files) #'string<)))
            (should (<= read-count (length files)))))
      (delete-directory magent-session-directory t)
      (delete-directory project-root t))))

(ert-deftest magent-test-session-list-files-for-scope-does-not-scan-other-scopes ()
  "Test exact-scope listing reads only the requested storage directory."
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--metadata-cache (make-hash-table :test #'equal))
         (project-a (file-truename
                     (directory-file-name
                      (make-temp-file "magent-project-a-" t))))
         (project-b (file-truename
                     (directory-file-name
                      (make-temp-file "magent-project-b-" t))))
         (directory-a (magent-session--scope-storage-directory project-a))
         (directory-b (magent-session--scope-storage-directory project-b))
         (file-a (expand-file-name "session-20260718-120000.json" directory-a))
         (file-b (expand-file-name "session-20260718-130000.json" directory-b))
         (read-files nil)
         (original-read
          (symbol-function 'magent-session--read-file-metadata)))
    (unwind-protect
        (progn
          (magent-test--write-session-fixture
           magent-session-directory "session-20260718-120000"
           project-a "Project A")
          (magent-test--write-session-fixture
           magent-session-directory "session-20260718-130000"
           project-b "Project B")
          (cl-letf (((symbol-function 'magent-session--read-file-metadata)
                     (lambda (file)
                       (push file read-files)
                       (funcall original-read file))))
            (should (equal (magent-session-list-files-for-scope project-a)
                           (list file-a)))
            (should (equal read-files (list file-a)))))
      (delete-directory magent-session-directory t)
      (delete-directory project-a t)
      (delete-directory project-b t))))

(ert-deftest magent-test-session-summary-title-has-one-canonical-projection ()
  "Test live and saved titles share explicit-title and message fallback rules."
  (let ((explicit
         (magent-test--session-with-transcript
          "explicit" '((user "First prompt"))
          '((title . "  Explicit\n title  "))))
        (derived
         (magent-test--session-with-transcript
          "derived" '((user "  First\n prompt  ")))))
    (should (equal (magent-session-summary-title explicit) "Explicit title"))
    (should (equal (magent-session-summary-title derived) "First prompt"))))

(ert-deftest magent-test-runtime-activate-scope-switches-project-overlays ()
  "Runtime activation retains old definitions and loads only the target scope."
  (require 'magent-runtime)
  (let ((magent-runtime--active-project-scope nil)
        (magent-load-custom-agents t)
        (magent-session--scoped-sessions (make-hash-table :test #'equal))
        (events nil)
        (scope-a "/tmp/magent-project-a")
        (scope-b "/tmp/magent-project-b"))
    (puthash scope-a (magent-session-create :id "session-a")
             magent-session--scoped-sessions)
    (puthash scope-b (magent-session-create :id "session-b")
             magent-session--scoped-sessions)
    (cl-letf (((symbol-function 'magent-agent-file-load-project-scope)
               (lambda (scope) (push (list 'load-agent scope) events)))
              ((symbol-function 'magent-skills-load-project-scope)
               (lambda (scope) (push (list 'load-skill scope) events)))
              ((symbol-function 'magent-capability-load-project-scope)
               (lambda (scope) (push (list 'load-capability scope) events)))
              ((symbol-function 'magent-agent-registry-remove-project-scope)
               (lambda (scope) (push (list 'unload-agent scope) events)))
              ((symbol-function 'magent-skills-remove-project-scope)
               (lambda (scope) (push (list 'unload-skill scope) events)))
              ((symbol-function 'magent-capability-remove-project-scope)
               (lambda (scope) (push (list 'unload-capability scope) events)))
              ((symbol-function 'magent-session-refresh-agent)
               (lambda (session scope)
                 (push (list 'refresh (magent-session-id session) scope) events)
                 session))
              ((symbol-function 'magent-log) #'ignore))
      (magent-runtime-activate-scope scope-a)
      (magent-runtime-activate-scope scope-b)
      (magent-runtime-activate-scope 'global))
    (should (equal (nreverse events)
                   `((load-agent ,scope-a)
                     (load-skill ,scope-a)
                     (load-capability ,scope-a)
                     (refresh "session-a" ,scope-a)
                     (load-agent ,scope-b)
                     (load-skill ,scope-b)
                     (load-capability ,scope-b)
                     (refresh "session-b" ,scope-b))))
    (should-not (magent-runtime-active-project-scope))))

(ert-deftest magent-test-runtime-activate-scope-rolls-back-partial-overlay ()
  "A failed project load removes only the partial target definitions."
  (require 'magent-runtime)
  (let* ((old-scope "/tmp/magent-project-old")
         (new-scope "/tmp/magent-project-new")
         (magent-runtime--active-project-scope old-scope)
         (magent-load-custom-agents t)
         events)
    (cl-letf (((symbol-function 'magent-agent-registry-remove-project-scope)
               (lambda (scope)
                 (push (list 'remove-agent scope) events)))
              ((symbol-function 'magent-skills-remove-project-scope)
               (lambda (scope) (push (list 'remove-skill scope) events)))
              ((symbol-function 'magent-capability-remove-project-scope)
               (lambda (scope) (push (list 'remove-capability scope) events)))
              ((symbol-function 'magent-agent-file-load-project-scope)
               (lambda (scope) (push (list 'load-agent scope) events)))
              ((symbol-function 'magent-skills-load-project-scope)
               (lambda (scope) (push (list 'load-skill scope) events)))
              ((symbol-function 'magent-capability-load-project-scope)
               (lambda (scope)
                 (push (list 'load-capability scope) events)
                 (error "broken capability")))
              ((symbol-function 'magent-log) #'ignore))
      (let ((error-data
             (should-error (magent-runtime-activate-scope new-scope)
                           :type 'error)))
        (should (equal (error-message-string error-data)
                       "broken capability")))
      (should (equal (magent-runtime-active-project-scope) old-scope))
      (should
       (equal
        (nreverse events)
        `((load-agent ,new-scope)
          (load-skill ,new-scope)
          (load-capability ,new-scope)
          (remove-agent ,new-scope)
          (remove-skill ,new-scope)
          (remove-capability ,new-scope)))))))

(ert-deftest magent-test-runtime-prepare-context-initializes-and-activates-scope ()
  "Test command-context preparation initializes static state once and activates scope."
  (require 'magent-runtime)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (default-directory project-root)
         (magent--initialized nil)
         (events nil))
    (unwind-protect
        (cl-letf (((symbol-function 'magent-project-root)
                   (lambda (&optional directory no-fallback)
                     (ignore directory no-fallback)
                     project-root))
                  ((symbol-function 'magent-audit-enable)
                   (lambda () (push 'audit events)))
                  ((symbol-function 'magent-agent-initialize-static)
                   (lambda () (push 'agents events)))
                  ((symbol-function 'magent-skills-initialize-static)
                   (lambda () (push 'skills events)))
                  ((symbol-function 'magent-capability-initialize-static)
                   (lambda () (push 'capabilities events)))
                  ((symbol-function 'magent-runtime-activate-scope)
                   (lambda (scope &optional _force)
                     (push (list 'scope scope) events)
                     scope))
                  ((symbol-function 'magent-log) #'ignore))
          (magent-runtime-prepare-context)
          (magent-runtime-prepare-context))
      (delete-directory project-root t))
    (should (equal (nreverse events)
                   `(audit
                     agents
                     skills
                     capabilities
                     (scope ,project-root)
                     (scope ,project-root))))))

(ert-deftest magent-test-config-reload-preserves-buffer-logger ()
  "Test reloading config preserves the core logger and buffer sink."
  (require 'magent-log)
  (let* ((config-file (expand-file-name "lisp/magent-config.el"
                                        magent-test--root-directory))
         (buffer (magent-log-buffer))
         (before-file (symbol-file 'magent-log 'defun))
         (before-fn (symbol-function 'magent-log)))
    (unwind-protect
        (progn
          (should (string-match-p "magent-log\\.elc?$" (or before-file "")))
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (erase-buffer)))
          (load config-file nil t)
          (should (eq (symbol-function 'magent-log) before-fn))
          (should (string-match-p "magent-log\\.elc?$"
                                  (or (symbol-file 'magent-log 'defun) "")))
          (magent-log "reload-safe %s" 1)
          (with-current-buffer buffer
            (should (string-match-p "reload-safe 1" (buffer-string)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-log-buffer-respects-level ()
  "Test the built-in log sink filters messages by configured severity."
  (let ((magent-enable-logging t)
        (magent-log-level 'warn)
        (magent-log-buffer-name "*magent-test-log-level*"))
    (unwind-protect
        (progn
          (magent-log "INFO hidden")
          (magent-log "WARN visible")
          (with-current-buffer (magent-log-buffer)
            (should-not (string-match-p "hidden" (buffer-string)))
            (should (string-match-p "visible" (buffer-string)))))
      (when (get-buffer magent-log-buffer-name)
        (kill-buffer magent-log-buffer-name)))))

(ert-deftest magent-test-log-buffer-can-be-disabled ()
  "Test disabling buffer logging suppresses all buffer writes."
  (let ((magent-enable-logging nil)
        (magent-log-level 'debug)
        (magent-log-buffer-name "*magent-test-log-disabled*"))
    (magent-log "ERROR hidden")
    (should-not (get-buffer magent-log-buffer-name))))

(ert-deftest magent-test-session-reset-clears-only-active-scope ()
  "Test resetting a session only clears the active scope."
  (let* ((magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (project-root (file-truename (directory-file-name (make-temp-file "magent-project-" t)))))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (magent-test--record-session-entry (magent-session-get) 'user "global")
          (magent-session-activate project-root)
          (magent-test--record-session-entry (magent-session-get) 'user "project")
          (magent-session-reset)
          (should-not (gethash project-root magent-session--scoped-sessions))
          (should (gethash 'global magent-session--scoped-sessions))
          (magent-session-activate 'global)
          (should (equal (magent-test--transcript-content
                          (car (magent-test--session-transcript (magent-session-get))))
                         "global")))
      (delete-directory project-root t))))

(ert-deftest magent-test-agent-run-turn-emits-turn-events ()
  "Test `magent-agent-run-turn' emits turn lifecycle and text events."
  (require 'magent-lifecycle-events)
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (captured nil))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((cb (plist-get kwargs :callback)))
                   (funcall cb "Hello" '(:stream t))
                   (funcall cb t (list :content "Hello"))))))
      (unwind-protect
          (progn
            (magent-lifecycle-events-add-sink (lambda (event) (push event captured)))
            (magent-test--run-turn "Hello" #'ignore))
        (magent-lifecycle-events-clear-sinks)))
    (should (cl-find-if (lambda (event)
                          (eq (plist-get event :type) 'turn-start))
                        captured))
    (should (cl-find-if (lambda (event)
                          (eq (plist-get event :type) 'text-delta))
                        captured))
    (should (cl-find-if (lambda (event)
                          (eq (plist-get event :type) 'llm-request-start))
                        captured))
    (should (cl-find-if (lambda (event)
                          (eq (plist-get event :type) 'llm-request-end))
                        captured))
    (should (cl-find-if (lambda (event)
                          (and (eq (plist-get event :type) 'turn-end)
                               (eq (plist-get event :status) 'completed)))
                        captured))))

(ert-deftest magent-test-agent-run-turn-resolves-capability-skills ()
  "Test `magent-agent-run-turn' merges capability-derived skills."
  (require 'magent-capability)
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (magent-capability--registry nil)
        (magent-enable-capabilities t)
        (captured-skill-names nil))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :description "Org structure edits"
      :skills '("auto-skill")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("heading")
      :disclosure 'active))
    (cl-letf (((symbol-function 'magent-skills-get-instruction-prompts)
               (lambda (skill-names _scope)
                 (setq captured-skill-names skill-names)
                 '("## Skill: captured\n\nDo things.")))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((callback (plist-get kwargs :callback)))
                   (funcall callback "Hello" nil)
                   (funcall callback t (list :content "Hello"))))))
      (magent-test--run-turn
       "Please reorganize this heading"
       #'ignore
       nil
       '("manual-skill")
       nil
       '(:major-mode org-mode :features (org))))
    (should (equal captured-skill-names '("manual-skill" "auto-skill")))))

(ert-deftest magent-test-agent-run-turn-dedupes-explicit-and-capability-skills ()
  "Test diagnosis-style explicit skills and capability skills are deduplicated."
  (require 'magent-capability)
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (captured-skill-names nil))
    (cl-letf (((symbol-function 'magent-skills-get-instruction-prompts)
               (lambda (skill-names _scope)
                 (setq captured-skill-names skill-names)
                 '("## Skill: captured\n\nDo things.")))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((callback (plist-get kwargs :callback)))
                   (funcall callback "Hello" nil)
                   (funcall callback t (list :content "Hello"))))))
      (magent-test--run-turn
       "Diagnose why this hook is not running"
       #'ignore
       nil
       '("emacs-runtime-inspection")
       nil
       '(:major-mode emacs-lisp-mode :major-mode-family (emacs-lisp-mode prog-mode))
       (magent-capability-resolution-create
        :skill-names '("emacs-runtime-inspection" "emacs-hook-debugging" "emacs-runtime-inspection"))))
    (should (equal captured-skill-names
                   '("emacs-runtime-inspection" "emacs-hook-debugging")))))

(ert-deftest magent-test-agent-run-turn-emits-capability-resolution-event ()
  "Test `magent-agent-run-turn' emits capability resolution metadata."
  (require 'magent-capability)
  (require 'magent-lifecycle-events)
  (let ((gptel-backend (gptel-make-openai "test" :key "test-key"))
        (gptel-model 'gpt-4o-mini)
        (magent-capability--registry nil)
        (magent-enable-capabilities t)
        (captured nil))
    (magent-capability-register
     (magent-capability-create
      :name "org-structure"
      :description "Org structure edits"
      :skills '("auto-skill")
      :modes '(org-mode)
      :features '(org)
      :prompt-keywords '("heading")
      :disclosure 'active))
    (cl-letf (((symbol-function 'magent-skills-get-instruction-prompts)
               (lambda (_skill-names _scope)
                 '("## Skill: captured\n\nDo things.")))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((callback (plist-get kwargs :callback)))
                   (funcall callback "Hello" nil)
                   (funcall callback t (list :content "Hello"))))))
      (unwind-protect
          (progn
            (magent-lifecycle-events-add-sink (lambda (event) (push event captured)))
            (magent-test--run-turn
             "Please reorganize this heading"
             #'ignore
             nil nil nil
             '(:major-mode org-mode :features (org))))
        (magent-lifecycle-events-clear-sinks)))
    (let* ((event (cl-find-if (lambda (item)
                                (eq (plist-get item :type)
                                    'capability-resolution))
                              captured))
           (resolution (plist-get event :resolution)))
      (should event)
      (should (equal (plist-get resolution :active-capabilities)
                     '("org-structure")))
      (should (equal (plist-get resolution :skill-names)
                     '("auto-skill"))))))

(ert-deftest magent-test-action-run-doctor-dispatches-action ()
  "Test the Doctor M-x wrapper dispatches and shows live buffer progress."
  (let (captured displayed)
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer)
                   (lambda (buffer &rest _)
                     (setq displayed buffer)))
                  ((symbol-function 'magent-action-run)
                   (lambda (name &rest args)
                     (setq captured (cons name args))
                     (let ((observer (plist-get args :observer)))
                       (funcall observer
                                '(:type action-progress
                                  :text "Prepared Doctor task plan."
                                  :doctor-update
                                  (:kind plan
                                   :tasks
                                   ((:id "test"
                                     :kind probe
                                     :title "probe test"
                                     :description
                                     "A bounded test probe."
                                     :related-buffers ("*Messages*")
                                     :status pending
                                     :llm-state pending))
                                   :model-info
                                   (("Backend" . "Test Provider")
                                    ("Model" . "test-model")
                                    ("Provider tools" . "disabled")))))
                       (funcall observer
                                '(:type action-progress
                                  :text "Doctor task test completed."
                                  :doctor-update
                                  (:kind task
                                   :id "test"
                                   :status completed
                                   :llm-state included)))
                       (funcall observer
                                (list :type 'assistant-delta
                                      :text "* Diagnosis\nHealthy"))
                       (funcall observer
                                (list :type 'action-completed
                                      :status 'completed
                                      :result
                                      (magent-execution-result-completed
                                       "* Diagnosis\nHealthy"))))
                     nil)))
          (magent-action-run-doctor)
          (should (equal (car captured) "doctor"))
          (should (functionp (plist-get (cdr captured) :observer)))
          (should (buffer-live-p displayed))
          (should
           (eq (plist-get (plist-get (cdr captured) :options)
                          :interactive-buffer)
               displayed))
          (with-current-buffer displayed
            (should (derived-mode-p 'org-mode))
            (should buffer-read-only)
            (should (looking-at-p "\\* Diagnosis"))
            (goto-char (point-min))
            (should (search-forward "Status: Completed" nil t))
            (should (search-forward "* Environment\n** Runtime" nil t))
            (should (search-forward "Magent version" nil t))
            (should (search-forward "** Doctor model" nil t))
            (should (search-forward "Test Provider" nil t))
            (goto-char (point-min))
            (should (search-forward
                     "Probe results are bounded and redacted" nil t))
            (should (search-forward "** DONE probe test" nil t))
            (should-not (search-forward "Used in diagnosis:" nil t))
            (goto-char (point-min))
            (should (search-forward "Related buffers: *Messages*" nil t))
            (let ((button (button-at (1- (point)))))
              (should (markerp button))
              (should (equal (button-get button 'magent-doctor-buffer-name)
                             "*Messages*")))
            (goto-char (point-min))
            (should-not (search-forward "Cancel: " nil t))
            (goto-char (point-min))
            (should (search-forward "* Diagnosis\nHealthy" nil t))
            (should-not (invisible-p (1- (point))))))
      (when (buffer-live-p displayed)
        (kill-buffer displayed)))))

(ert-deftest magent-test-doctor-library-version-uses-emacs-29-api ()
  "Doctor reads Package-Version without newer `lisp-mnt' helpers."
  (require 'magent-action-builtin-doctor)
  (let ((source (make-temp-file "magent-doctor-version-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";;; example.el --- Example\n"
                    ";; Package-Version: 1.2.3\n"
                    ";;; example.el ends here\n"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (_library) source))
                    ((symbol-function 'lm-package-version) nil))
            (should (equal (magent-doctor--library-version "example")
                           "1.2.3"))))
      (delete-file source))))

(ert-deftest magent-test-doctor-task-kill-cancels-whole-invocation ()
  "KILL on a pending Doctor task cancels the attached Doctor invocation."
  (require 'magent-action-builtin-doctor)
  (let* ((spec (magent-action-spec-create :name "doctor"))
         (invocation (magent-action-invocation-create
                      :id "doctor-kill-test"
                      :spec spec))
         buffer cancelled)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (value &rest _) value)))
            (setq buffer (magent-doctor--interactive-buffer)))
          (with-current-buffer buffer
            (setq magent-doctor--interactive-invocation invocation)
            (magent-doctor--interactive-observe
             buffer
             '(:type action-progress
               :text "Prepared Doctor task plan."
               :doctor-update
               (:kind plan
                :tasks ((:id "probe-one"
                         :kind probe
                         :title "probe probe-one"
                         :description "Read-only test probe."
                         :status pending
                         :llm-state pending))
                :model-info (("Model" . "test-model")))))
            (goto-char (point-min))
            (should (search-forward
                     "Mode: isolated Action; provider tools disabled.\n"
                     nil t))
            (should (search-forward
                     "Cancel: C-c C-t on a TODO task (marks KILL), " nil t))
            (should (search-forward "* Tasks" nil t))
            (goto-char (point-min))
            (should (search-forward "** TODO probe probe-one" nil t))
            (cl-letf (((symbol-function 'magent-action-cancel)
                       (lambda (value reason)
                         (setq cancelled (list value reason)))))
              (magent-doctor-task-kill))
            (goto-char (point-min))
            (should (search-forward "** KILL probe probe-one" nil t)))
          (should (eq (car cancelled) invocation))
          (should (string-match-p "probe-one" (cadr cancelled))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-doctor-failure-keeps-task-outcomes-truthful ()
  "A failed Doctor run distinguishes failed work from unstarted work."
  (require 'magent-action-builtin-doctor)
  (let (buffer)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (value &rest _) value)))
            (setq buffer (magent-doctor--interactive-buffer)))
          (with-current-buffer buffer
            (setq magent-doctor--interactive-tasks
                  '((:id "done" :kind probe :title "probe done"
                     :status completed :llm-state included)
                    (:id "running" :kind probe :title "probe running"
                     :status running :llm-state pending)
                    (:id "pending" :kind probe :title "probe pending"
                     :status pending :llm-state pending)))
            (magent-doctor--interactive-observe
             buffer
             (list :type 'action-completed
                   :status 'failed
                   :result (magent-execution-result-failed
                            "Analysis failed")))
            (should (looking-at-p "\\* Diagnosis"))
            (goto-char (point-min))
            (should (search-forward "Status: Failed (3/3)" nil t))
            (should (search-forward "** DONE probe done" nil t))
            (should (search-forward "** FAIL probe running" nil t))
            (should (search-forward "** KILL probe pending" nil t))
            (goto-char (point-min))
            (should (search-forward "* Diagnosis\nAnalysis failed" nil t))
            (should-not (invisible-p (1- (point))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-doctor-session-id-is-followable-org-link ()
  "The Doctor session id is an Org link to its persisted Action session."
  (require 'magent-action-builtin-doctor)
  (require 'magent-action-session-view)
  (let* ((magent-session-directory (make-temp-file "magent-doctor-link-" t))
         (magent-action-session-directory nil)
         (id "session-doctor-link")
         (directory (magent-session-action-directory "doctor"))
         (file (expand-file-name (concat id ".json") directory))
         buffer opened)
    (unwind-protect
        (progn
          (make-directory directory t)
          (with-temp-file file
            (insert "{}"))
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (value &rest _) value)))
            (setq buffer (magent-doctor--interactive-buffer)))
          (with-current-buffer buffer
            (setq magent-doctor--interactive-session-id id)
            (magent-doctor--interactive-render buffer)
            (goto-char (point-min))
            (let* ((link (format "[[magent-session:%s][%s]]" id id))
                   (start (search-forward link nil t)))
              (should start)
              (goto-char (- start (length id) 2))
              (should (equal
                       (org-link-get-parameter "magent-session" :follow)
                       #'magent-doctor--interactive-open-session-link))
              (cl-letf (((symbol-function 'magent-action-open-session)
                         (lambda (value) (setq opened value))))
                (org-open-at-point))))
          (should (equal opened file)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-request-sender-initialize ()
  "Test in-process ACP request sender handles initialize."
  (require 'magent-acp)
  (let (response failure)
    (cl-letf (((symbol-function 'run-at-time)
              (lambda (_secs _repeat fn &rest args)
                 (apply fn args)))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope)
                 (list (magent-agent-info-create
                        :name "build"
                        :description "Build"
                        :mode 'primary)))))
      (magent-acp--request-sender
       :client '((:notification-handlers . nil)
                 (:request-handlers . nil))
       :request '((:method . "initialize"))
       :on-success (lambda (value) (setq response value))
       :on-failure (lambda (err) (setq failure err))))
    (should-not failure)
    (should (= (map-elt response 'protocolVersion)
               magent-acp-protocol-version))
    (should (equal (map-nested-elt response '(modes currentModeId))
                   magent-default-agent))))

(ert-deftest magent-test-acp-modes-use-runtime-session-scope ()
  "ACP advertises only agents visible in the exact runtime session scope."
  (require 'magent-acp)
  (let* ((magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized t)
         (magent-agent-registry--default-agent "build")
         (project-a "/tmp/magent-acp-modes-a")
         (project-b "/tmp/magent-acp-modes-b")
         (base (magent-agent-info-create
                :name "build" :mode 'primary :source-layer 'builtin))
         (agent-a (magent-agent-info-create
                   :name "project-a" :mode 'primary :source-layer 'project
                   :source-scope project-a))
         (agent-b (magent-agent-info-create
                   :name "project-b" :mode 'primary :source-layer 'project
                   :source-scope project-b))
         (runtime-a
          (magent-runtime-session-create
           :id "session-a" :scope project-a
           :magent-session (magent-session-create :agent base)))
         (runtime-b
          (magent-runtime-session-create
           :id "session-b" :scope project-b
           :magent-session (magent-session-create :agent base))))
    (dolist (agent (list base agent-a agent-b))
      (magent-agent-registry-register agent))
    (cl-labels
        ((mode-ids (runtime)
           (mapcar (lambda (entry) (map-elt entry 'id))
                   (append (map-elt (magent-acp--modes runtime)
                                    'availableModes)
                           nil))))
      (should (equal (mode-ids runtime-a) '("build" "project-a")))
      (should (equal (mode-ids runtime-b) '("build" "project-b"))))))

(ert-deftest magent-test-acp-in-process-client-starts-on-local-host ()
  "Magent's ACP placeholder process cannot inherit a remote shell cwd."
  (require 'magent-acp)
  (let ((client (magent-acp-make-client))
        launch-directory)
    (should (advice-member-p #'magent-acp--start-client-locally
                             'acp--start-client))
    (should
     (eq
      (magent-acp--start-client-locally
       (lambda (&rest _args)
         (setq launch-directory default-directory)
         'started)
       :client client)
      'started))
    (should-not (file-remote-p launch-directory))))

(ert-deftest magent-test-acp-available-commands-list-command-skills ()
  "ACP exposes every instruction skill as an explicit skill command."
  (require 'magent-acp)
  (require 'magent-action-controls)
  (let* ((magent-skills--registry nil)
        (magent-action--registry nil))
    (magent-action-controls-register)
    (magent-skills-register
     (magent-skill-create
      :name "init"
      :description '("Initialize project instructions"
                     "similar to Codex /init.")
      :type 'instruction))
    (magent-skills-register
     (magent-skill-create
      :name "note"
      :description "Plain instruction skill."
      :type 'instruction))
    (let* ((commands (magent-acp--available-commands))
           (names (mapcar (lambda (command)
                            (map-elt command 'name))
                          (append commands nil)))
           (skill-command
            (cl-find-if (lambda (entry)
                          (equal (map-elt entry 'name) "$init"))
                        (append commands nil))))
      (should (equal names '("compact" "continue" "$init" "$note")))
      (should skill-command)
      (should (equal (map-elt skill-command 'description)
                     "Initialize project instructions, similar to Codex /init.")))))

(ert-deftest magent-test-acp-available-commands-lists-all-bundled-slash-commands ()
  "Test ACP available commands expose every bundled Elisp command."
  (require 'magent-acp)
  (let* ((magent-action--registry nil)
        (magent-skills--registry nil))
    (magent-test--register-builtin-commands-only)
    (let* ((commands (append (magent-acp--available-commands) nil))
           (names (mapcar (lambda (command)
                            (map-elt command 'name))
                          commands)))
      (should (equal names
                     (sort (copy-sequence
                            (append
                             magent-test--builtin-control-command-names
                             magent-test--builtin-maintenance-command-names
                             magent-test--builtin-slash-command-names))
                           #'string<)))
      (dolist (command commands)
        (let ((spec (magent-action-get (map-elt command 'name))))
          (should spec)
          (should-not (string-empty-p (map-elt command 'description)))
          (should (equal (map-elt command 'description)
                         (magent-action-spec-description spec))))))))

(ert-deftest magent-test-authority-action-explains-effective-boundaries ()
  "The authority view reports exposure, execution, rules, and eval policy."
  (require 'magent-action-builtins)
  (let* ((magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--default-agent "build")
         (magent-agent-registry--initialized t)
         (agent (magent-agent-builtins--build))
         (session (magent-session-create :id "authority-session"
                                         :agent agent))
         (runtime (magent-runtime-session-create
                   :id "authority-session" :scope 'global
                   :magent-session session))
         (spec (magent-action-spec-create
                :name "authority" :title "Authority"
                :session-policy 'current))
         (invocation (magent-action-invocation-create
                      :id "authority-invocation" :spec spec
                      :runtime-session runtime))
         output)
    (magent-agent-registry-register agent)
    (magent-permission-set-session-override 'emacs_eval 'allow session)
    (condition-case condition
        (iter-next (magent-action-builtins--authority invocation))
      (iter-end-of-sequence
       (setq output (cdr condition))))
    (should (string-match-p "agent: build" output))
    (should (string-match-p
             "emacs_eval[[:space:]]+permission=emacs_eval[[:space:]]+decision=ask"
             output))
    (should (string-match-p "execution=child-emacs" output))
    (should (string-match-p "once-only-ignores-session-allow" output))
    (should (string-match-p "emacs_eval_live.*execution=live-emacs" output))
    (should (string-match-p "read_file.*resource-rules=" output))))

(ert-deftest magent-test-authority-action-reports-bypass-effective-decisions ()
  "Authority reports bypass allow, except once-only eval remains ask."
  (require 'magent-action-builtins)
  (let* ((magent-bypass-permission t)
         (magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--default-agent "build")
         (magent-agent-registry--initialized t)
         (agent (magent-agent-builtins--build))
         (session (magent-session-create :id "authority-bypass" :agent agent))
         (runtime (magent-runtime-session-create
                   :id "authority-bypass" :scope 'global
                   :magent-session session))
         (spec (magent-action-spec-create
                :name "authority" :title "Authority"
                :session-policy 'current))
         (invocation (magent-action-invocation-create
                      :id "authority-bypass-invocation" :spec spec
                      :runtime-session runtime))
         output)
    (setf (magent-agent-info-permission agent)
          '((bash . deny) (emacs_eval . deny) (* . deny)))
    (magent-agent-registry-register agent)
    (condition-case condition
        (iter-next (magent-action-builtins--authority invocation))
      (iter-end-of-sequence
       (setq output (cdr condition))))
    (should (string-match-p
             "bash[[:space:]]+permission=bash[[:space:]]+decision=allow.*source=bypass"
             output))
    (should (string-match-p
             "emacs_eval[[:space:]]+permission=emacs_eval[[:space:]]+decision=ask.*source=once-only-bypass"
             output))))

(ert-deftest magent-test-explain-action-can-read-its-spilled-output ()
  "The explain Action exposes read_tool_output in its exact allowlist."
  (require 'magent-action-builtins)
  (let ((definition
         (cl-find "explain" magent-action-builtins--prompt-actions
                  :key (lambda (entry) (plist-get entry :name))
                  :test #'equal)))
    (should (memq 'read_tool_output (plist-get definition :tools)))))

(ert-deftest magent-test-acp-available-skill-commands-use-session-scope ()
  "ACP skill projection remains exact for concurrently retained projects."
  (require 'magent-acp)
  (let* ((magent-action--registry nil)
         (magent-skills--registry nil)
         (magent-runtime--active-project-scope nil)
         (project-a (file-truename
                     (directory-file-name
                      (make-temp-file "magent-acp-project-a-" t))))
         (project-b (file-truename
                     (directory-file-name
                      (make-temp-file "magent-acp-project-b-" t))))
         (session-a
          (magent-runtime-session-create :id "session-a" :scope project-a))
         (session-b
          (magent-runtime-session-create :id "session-b" :scope project-b)))
    (unwind-protect
        (progn
          (magent-skills-register
           (magent-skill-create
            :name "global-skill" :type 'instruction
            :description "Global."))
          (magent-skills-register
           (magent-skill-create
            :name "project-a" :type 'instruction
            :description "Project A."
            :source-layer 'project :source-scope project-a))
          (magent-skills-register
           (magent-skill-create
            :name "project-b" :type 'instruction
            :description "Project B."
            :source-layer 'project :source-scope project-b))
          (let ((names-a
                 (mapcar
                  (lambda (entry) (map-elt entry 'name))
                  (append (magent-acp--available-commands session-a) nil)))
                (names-b
                 (mapcar
                  (lambda (entry) (map-elt entry 'name))
                  (append (magent-acp--available-commands session-b) nil))))
            (should (equal names-a '("$global-skill" "$project-a")))
            (should (equal names-b '("$global-skill" "$project-b")))))
      (delete-directory project-a t)
      (delete-directory project-b t))))

(ert-deftest magent-test-acp-skill-command-resolves-without-action-adapter ()
  "ACP `/$skill' syntax resolves against instruction skill descriptors."
  (require 'magent-acp)
  (let ((magent-skills--registry nil)
        (project-root (make-temp-file "magent-acp-skill-project-" t)))
    (unwind-protect
        (progn
          (magent-skills-register
           (magent-skill-create
            :name "reviewer"
            :description "Review code."
            :type 'instruction))
          (magent-skills-register
           (magent-skill-create
            :name "project-only"
            :description "Project policy."
            :type 'instruction
            :requires-project t))
          (let ((parsed
                 (magent-acp--skill-command
                  "/$reviewer focus on tests" 'global)))
            (should (eq (plist-get parsed :kind) 'skill))
            (should (equal (plist-get parsed :name) "reviewer"))
            (should (equal (plist-get parsed :argument) "focus on tests")))
          (should-error
           (magent-acp--skill-command "/$missing" 'global)
           :type 'user-error)
          (should-error
           (magent-acp--skill-command "/$project-only" 'global)
           :type 'user-error)
          (should
           (magent-acp--skill-command "/$project-only" project-root)))
      (delete-directory project-root t))))

(ert-deftest magent-test-acp-slash-command-resolves-all-bundled-commands ()
  "Test every bundled slash command resolves to its Elisp Action spec."
  (require 'magent-acp)
  (let ((magent-action--registry nil))
    (magent-test--register-builtin-commands-only)
    (dolist (name magent-test--builtin-slash-command-names)
      (let ((parsed (magent-acp--slash-command
                     (format "/%s focus on tests" name))))
        (should (eq (plist-get parsed :kind) 'command))
        (should (eq (plist-get parsed :spec) (magent-action-get name)))
        (should (equal (plist-get parsed :argument) "focus on tests"))))))

(ert-deftest magent-test-acp-slash-command-resolves-by-session-scope ()
  "Test ACP dispatch resolves same-name commands in the session project."
  (require 'magent-acp)
  (let* ((magent-action--registry nil)
        (magent-action--sequence 0)
        (project-a (magent-runtime-session-create
                    :id "session-a" :scope "/tmp/project-a"))
        (project-b (magent-runtime-session-create
                    :id "session-b" :scope "/tmp/project-b")))
    (let ((command-a
           (magent-action-register
            "project-command" :session-policy 'current :workflow #'magent-test--empty-action-workflow
            :source-layer 'project :source-scope "/tmp/project-a"))
          (command-b
           (magent-action-register
            "project-command" :session-policy 'current :workflow #'magent-test--empty-action-workflow
            :source-layer 'project :source-scope "/tmp/project-b")))
      (should (eq (plist-get (magent-acp--slash-command
                              "/project-command" project-a)
                             :spec)
                  command-a))
      (should (eq (plist-get (magent-acp--slash-command
                              "/project-command" project-b)
                             :spec)
                  command-b)))))

(ert-deftest magent-test-acp-slash-command-parses-session-control ()
  "Test the atomic core rebuild recognizes /compact and removes stale /clear."
  (require 'magent-acp)
  (let ((magent-action--registry nil))
    (let ((magent-action--allow-core-registration t))
      (magent-action-register
       "clear" :session-policy 'current :workflow #'magent-test--empty-action-workflow
       :source-layer 'core))
    (magent-test--register-builtin-commands-only)
    (let ((compact (magent-acp--slash-command
                    "/compact preserve the failing test")))
      (should-not (magent-action-get "clear"))
      (should-not (magent-acp--slash-command "/clear"))
      (should (eq (plist-get compact :spec)
                  (magent-action-get "compact")))
      (should (equal (plist-get compact :argument)
                     "preserve the failing test")))))

(ert-deftest magent-test-acp-session-new-notifies-available-commands ()
  "Test ACP session creation notifies agent-shell of slash commands."
  (require 'magent-acp)
  (let ((runtime-session (magent-runtime-session-create
                          :id "session-1"
                          :scope 'global
                          :magent-session (magent-session-create)))
        response notification failure)
    (cl-letf (((symbol-function 'magent-runtime-prepare-context)
               (lambda (_scope) 'global))
              ((symbol-function 'magent-runtime-session-new)
               (lambda (_scope) runtime-session))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope)
                 (list (magent-agent-info-create
                        :name "build"
                        :description "Build"))))
              ((symbol-function 'magent-acp--available-commands)
               (lambda (&optional _runtime-session)
                 [((name . "init")
                   (description . "Initialize project instructions."))])))
      (magent-acp--handle-request
       `((:notification-handlers
          . (,(lambda (value) (setq notification value))))
         (:request-handlers . nil))
       '((:method . "session/new")
         (:params . ((cwd . "/tmp"))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (equal (map-elt response 'sessionId) "session-1"))
    (should (equal (map-elt notification 'method) "session/update"))
    (should (equal (map-nested-elt notification
                                   '(params update sessionUpdate))
                   "available_commands_update"))
    (should (equal (map-elt
                    (aref (map-nested-elt notification
                                          '(params update availableCommands))
                          0)
                   'name)
                   "init"))))

(ert-deftest magent-test-acp-refresh-commands-isolated-by-session-scope ()
  "Test command refresh publishes each ACP session's scoped command view."
  (require 'magent-acp)
  (let* ((magent-action--registry nil)
         (magent-action--sequence 0)
         (magent-action-registry-changed-hook nil)
         (magent-acp--client-session-scopes
          (make-hash-table :test #'eq))
         (client (list :client "test"))
         (bindings (make-hash-table :test #'equal))
         (project-a
          (magent-runtime-session-create
           :id "session-a" :scope "/tmp/project-a"))
         (project-b
          (magent-runtime-session-create
           :id "session-b" :scope "/tmp/project-b"))
         notifications)
    (magent-action-register
     "global-command" :session-policy 'current :workflow #'magent-test--empty-action-workflow)
    (magent-action-register
     "project-a-command" :session-policy 'current :workflow #'magent-test--empty-action-workflow
     :source-layer 'project :source-scope "/tmp/project-a")
    (magent-action-register
     "project-b-command" :session-policy 'current :workflow #'magent-test--empty-action-workflow
     :source-layer 'project :source-scope "/tmp/project-b")
    (puthash "session-a" "/tmp/project-a" bindings)
    (puthash "session-b" "/tmp/project-b" bindings)
    (puthash client bindings magent-acp--client-session-scopes)
    (cl-letf (((symbol-function 'magent-runtime-session-from-id)
               (lambda (session-id scope)
                 (cond
                  ((and (equal session-id "session-a")
                        (equal scope "/tmp/project-a"))
                   project-a)
                  ((and (equal session-id "session-b")
                        (equal scope "/tmp/project-b"))
                   project-b))))
              ((symbol-function 'magent-acp--session-update)
               (lambda (_client session-id update)
                 (push
                  (cons session-id
                        (mapcar
                         (lambda (command) (map-elt command 'name))
                         (append (map-elt update 'availableCommands) nil)))
                  notifications)
                 nil)))
      (magent-acp--refresh-available-commands))
    (should (equal (sort (cdr (assoc "session-a" notifications)) #'string<)
                   '("global-command" "project-a-command")))
    (should (equal (sort (cdr (assoc "session-b" notifications)) #'string<)
                   '("global-command" "project-b-command")))))

(ert-deftest magent-test-acp-models-use-model-id ()
  "Test ACP available model entries expose modelId for agent-shell."
  (require 'magent-acp)
  (let* ((gptel--known-backends nil)
         (gptel-backend
          (gptel-make-openai "Test" :key "key" :models '(test-model)))
         (gptel-model 'test-model)
         (models (magent-acp--models))
         (available (map-elt models 'availableModels))
         (entry (aref available 0)))
    (should (equal (map-elt entry 'modelId)
                   "gptel/Test/test-model"))
    (should (equal (map-elt entry 'name) "Test:test-model"))
    (should-not (assq 'id entry))))

(ert-deftest magent-test-acp-models-tolerate-unselected-registered-backends ()
  "ACP initialization remains usable before gptel defaults are selected."
  (require 'magent-acp)
  (let* ((gptel--known-backends nil)
         (_backend
          (gptel-make-openai "Configured" :key "key" :models '(model-a)))
         (gptel-backend nil)
         (gptel-model nil)
         (models (magent-acp--models)))
    (should (equal (map-elt models 'currentModelId) "unconfigured"))
    (should (= (length (map-elt models 'availableModels)) 1))))

(ert-deftest magent-test-gptel-model-catalog-distinguishes-providers ()
  "Identical provider model names receive distinct opaque ACP ids."
  (require 'magent-sampling-gptel)
  (let* ((gptel--known-backends nil)
         (_first
          (gptel-make-openai "First Provider" :key "key"
                             :models '(shared-model)))
         (_second
          (gptel-make-openai "Second/Provider" :key "key"
                             :models '(shared-model)))
         (catalog (magent-sampling-gptel-model-catalog))
         (ids (mapcar #'magent-model-descriptor-id catalog))
         (names (mapcar #'magent-model-descriptor-name catalog)))
    (should (= (length catalog) 2))
    (should (= (length (delete-dups (copy-sequence ids))) 2))
    (should (equal (sort names #'string<)
                   '("First Provider:shared-model"
                     "Second/Provider:shared-model")))
    (should (member "gptel/Second%2FProvider/shared-model" ids))))

(ert-deftest magent-test-model-route-resolver-preserves-priority-and-phase-seam ()
  "Session, agent, parent, and gptel routes resolve in documented order."
  (require 'magent-agent)
  (let* ((gptel--known-backends nil)
         (backend-a
          (gptel-make-openai
           "A" :key "key" :models '(default-a agent-a)))
         (backend-b
          (gptel-make-openai
           "B" :key "key" :models '(session-b parent-b)))
         (gptel-backend backend-a)
         (gptel-model 'default-a)
         (explicit
          (magent-model-route-create
           :backend backend-b :model 'session-b :source 'session))
         (parent
          (magent-model-route-create
           :backend backend-b :model 'parent-b :source 'request))
         (profile-agent
          (magent-agent-info-create
           :name "explore" :mode 'subagent
           :backend "A" :model 'agent-a))
         (plain-agent
          (magent-agent-info-create :name "plain" :mode 'subagent))
         (primary
          (magent-agent-resolve-model-route
           profile-agent :explicit-route explicit :phase 'execute))
         (profile-child
          (magent-agent-resolve-model-route
           profile-agent :parent-route parent :phase 'explore))
         (inherited-child
          (magent-agent-resolve-model-route plain-agent :parent-route parent))
         (automatic
          (magent-agent-resolve-model-route plain-agent)))
    (should (eq (magent-model-route-backend primary) backend-b))
    (should (eq (magent-model-route-model primary) 'session-b))
    (should (eq (magent-model-route-source primary) 'session))
    (should (eq (magent-model-route-phase primary) 'execute))
    (should (eq (magent-model-route-model profile-child) 'agent-a))
    (should (eq (magent-model-route-source profile-child) 'agent))
    (should (eq (magent-model-route-phase profile-child) 'explore))
    (should (eq (magent-model-route-model inherited-child) 'parent-b))
    (should (eq (magent-model-route-source inherited-child) 'parent))
    (should (eq (magent-model-route-model automatic) 'default-a))
    (should (eq (magent-model-route-source automatic) 'gptel))))

(ert-deftest magent-test-gptel-model-route-capabilities-and-removal-fail-loud ()
  "Known tool limits and removed registered routes are enforced."
  (require 'magent-sampling-gptel)
  (let* ((gptel--known-backends nil)
         (backend
          (gptel-make-openai
           "Capabilities" :key "key"
           :models '((magent-tool-use-model :capabilities (tool-use json))
                     (magent-tool-model :capabilities (tool reasoning))
                     (magent-no-tool-model :capabilities (json))
                     magent-unknown-tool-model)))
         (tool-use-supported
          (magent-model-route-create
           :backend backend :model 'magent-tool-use-model))
         (tool-supported
          (magent-model-route-create
           :backend backend :model 'magent-tool-model))
         (unsupported
          (magent-model-route-create
           :backend backend :model 'magent-no-tool-model))
         (unknown
          (magent-model-route-create
           :backend backend :model 'magent-unknown-tool-model)))
    (should (eq (magent-sampling-gptel-route-tool-capability tool-use-supported)
                'supported))
    (should (eq (magent-sampling-gptel-route-tool-capability tool-supported)
                'supported))
    (should (eq (magent-sampling-gptel-route-tool-capability unsupported)
                'unsupported))
    (should (eq (magent-sampling-gptel-route-tool-capability unknown)
                'unknown))
    (setq gptel--known-backends nil)
    (should-error (magent-sampling-gptel-validate-route tool-use-supported)
                  :type 'error)))

(ert-deftest magent-test-acp-session-response-advertises-sampling-config ()
  "ACP session responses advertise effort and thinking options."
  (require 'magent-acp)
  (let* ((runtime-session (magent-runtime-session-create
                           :id "session-1"
                           :magent-session (magent-session-create)
                           :effort 'xhigh
                           :thinking 'disabled))
         response option values)
    (cl-letf (((symbol-function 'magent-runtime-session-agent-name)
               (lambda (_session) "build"))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope)
                 (list (magent-agent-info-create
                        :name "build"
                        :description "Build")))))
      (setq response (magent-acp--session-response runtime-session)))
    (setq option (aref (map-elt response 'configOptions) 0)
          values (append (map-elt option 'options) nil))
    (should (equal (map-elt option 'id) "effort"))
    (should (equal (map-elt option 'category) "thought_level"))
    (should (equal (map-elt option 'currentValue) "xhigh"))
    (should (member "xhigh"
                    (mapcar (lambda (entry) (map-elt entry 'value))
                            values)))
    (let ((thinking (aref (map-elt response 'configOptions) 1)))
      (should (equal (map-elt thinking 'id) "thinking"))
      (should (equal (map-elt thinking 'category) "thought_level"))
      (should (equal (map-elt thinking 'currentValue) "disabled")))
    (let ((capabilities (aref (map-elt response 'configOptions) 2)))
      (should (equal (map-elt capabilities 'id) "capabilities"))
      (should (equal (map-elt capabilities 'currentValue) "enabled")))))

(ert-deftest magent-test-acp-prompt-input-preserves-resource-structure ()
  "Test ACP resources remain structured and separate from instruction text."
  (require 'magent-acp)
  (let* ((input
          (magent-acp--prompt-input
           '[((type . "text") (text . "Review this file"))
             ((type . "resource")
              (resource . ((uri . "file:///tmp/example.txt")
                           (mimeType . "text/plain")
                           (text . "line 1\nline 2"))))]))
         (blocks (plist-get input :content-blocks))
         (resource (map-elt (aref blocks 1) 'resource)))
    (should (equal (plist-get input :text) "Review this file"))
    (should-not (string-match-p "line 1" (plist-get input :text)))
    (should (equal (map-elt resource 'text) "line 1\nline 2"))
    (should (equal (plist-get (plist-get input :context) :resource-paths)
                   '("/tmp/example.txt")))))

(ert-deftest magent-test-session-prompt-list-rebuilds-structured-resources ()
  "Test ledger metadata reconstructs ACP resources for model history."
  (require 'magent-session)
  (let* ((session (magent-session-create))
         (thread (magent-session-thread-ledger session))
         (blocks '[((type . "text") (text . "Review"))
                   ((type . "resource")
                    (resource . ((uri . "file:///tmp/example.txt")
                                 (text . "resource body"))))])
         (turn (magent-thread-queue-turn
                thread "Review\n[Attached: example.txt]" nil
                (list :content-blocks blocks))))
    (magent-thread-record-user-message-if-needed
     thread (magent-thread-turn-id turn) "Review\n[Attached: example.txt]"
     nil (list :content-blocks blocks))
    (let ((prompt (cdr (assq 'prompt
                             (magent-test--provider-context session)))))
      (should (string-match-p "Review" prompt))
      (should (string-match-p "URI: file:///tmp/example.txt" prompt))
      (should (string-match-p "resource body" prompt))
      (should-not (string-match-p "Attached: example.txt" prompt)))))

(ert-deftest magent-test-session-save-load-preserves-structured-user-resources ()
  "Test structured ACP resources survive JSON persistence as user context."
  (require 'magent-session)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (blocks '[((type . "text") (text . "Review"))
                   ((type . "resource")
                    (resource . ((uri . "file:///tmp/example.txt")
                                 (text . "persisted body"))))]))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let* ((session (magent-session-get))
                 (thread (magent-session-thread-ledger session))
                 (turn (magent-thread-queue-turn
                        thread "Review\n[Attached: example.txt]" nil
                        (list :content-blocks blocks))))
            (magent-thread-record-user-message-if-needed
             thread (magent-thread-turn-id turn)
             "Review\n[Attached: example.txt]" nil
             (list :content-blocks blocks))
            (magent-thread-start-turn thread (magent-thread-turn-id turn))
            (magent-thread-record-message
             thread (magent-thread-turn-id turn) 'assistant "Reviewed.")
            (magent-thread-complete-turn thread (magent-thread-turn-id turn))
            (magent-test--save-current-session))
          (let* ((file (car (magent-test--session-files
                             magent-session-directory)))
                 (loaded (plist-get (magent-session-read-file file) :session))
                 (prompt (cdr (assq
                               'prompt
                               (magent-test--provider-context loaded)))))
            (should (string-match-p "URI: file:///tmp/example.txt" prompt))
            (should (string-match-p "persisted body" prompt))
            (should-not (string-match-p "Attached: example.txt" prompt))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-session-prompt-forwards-structured-context ()
  "Test ACP submission stores blocks and exposes local resource paths."
  (require 'magent-acp)
  (let* ((runtime-session (magent-runtime-session-create
                           :id "session-1" :scope 'global))
         (client (magent-test--acp-client-for-runtime runtime-session))
        submitted response failure)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (_session-id _scope) runtime-session))
              ((symbol-function 'magent-runtime-submit)
               (lambda (session prompt &rest args)
                 (setq submitted (list session prompt args))
                 (funcall (plist-get args :on-complete)
                          'completed (magent-execution-result-completed "ok")))))
      (magent-acp--handle-request
       client
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt . [((type . "text") (text . "Review"))
                                ((type . "resource")
                                 (resource
                                  . ((uri . "file:///tmp/example.txt")
                                     (text . "body"))))]))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (equal (cadr submitted)
                   "Review\n[Attached: file:///tmp/example.txt]"))
    (let ((args (nth 2 submitted)))
      (should (equal (plist-get (plist-get args :context) :file-path)
                     "/tmp/example.txt"))
      (should (= (length (plist-get (plist-get args :turn-metadata)
                                    :content-blocks))
                 2)))
    (should (equal (map-elt response 'stopReason) "end_turn"))))

(ert-deftest magent-test-acp-session-prompt-selects-skill-as-normal-turn ()
  "ACP `/$skill' keeps raw input while explicitly selecting the skill."
  (require 'magent-acp)
  (let* ((magent-skills--registry nil)
        (runtime-session
         (magent-runtime-session-create
          :id "session-1"
          :scope 'global
          :pending-skills '("existing-skill")))
        (client (magent-test--acp-client-for-runtime runtime-session))
        submitted response failure)
    (magent-skills-register
     (magent-skill-create
      :name "reviewer"
      :description "Review code."
      :type 'instruction))
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1") runtime-session)))
              ((symbol-function 'magent-runtime-submit)
               (lambda (session prompt &rest args)
                 (setq submitted (list session prompt args))
                 (setf (magent-runtime-session-pending-skills session) nil)
                 (funcall (plist-get args :on-complete)
                          'completed (magent-execution-result-completed "ok"))
                 "submission-1")))
      (magent-acp--handle-request
       client
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt
                      . [((type . "text")
                          (text . "/$reviewer focus on tests"))
                         ((type . "resource")
                          (resource
                           . ((uri . "file:///tmp/example.txt")
                              (text . "body"))))]))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (eq (car submitted) runtime-session))
    (should
     (equal (cadr submitted)
            (concat "/$reviewer focus on tests\n"
                    "[Attached: file:///tmp/example.txt]")))
    (let* ((args (nth 2 submitted))
           (metadata (plist-get args :turn-metadata))
           (blocks (plist-get metadata :content-blocks)))
      (should (equal (plist-get args :skills)
                     '("existing-skill" "reviewer")))
      (should (equal (plist-get metadata :explicit-skill) "reviewer"))
      (should (eq (plist-get metadata :skill-invocation) 'acp-command))
      (should (= (length blocks) 2))
      (should (equal (map-elt (aref blocks 0) 'text)
                     "/$reviewer focus on tests")))
    (should-not (magent-runtime-session-pending-skills runtime-session))
    (should (equal (map-elt response 'stopReason) "end_turn"))))

(ert-deftest magent-test-acp-session-prompt-rejects-unknown-skill-command ()
  "Unknown `/$skill' input fails before an ordinary model submission."
  (require 'magent-acp)
  (let* ((magent-skills--registry nil)
        (runtime-session
         (magent-runtime-session-create :id "session-1" :scope 'global))
        (client (magent-test--acp-client-for-runtime runtime-session))
        submitted response failure)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (_session-id _scope) runtime-session))
              ((symbol-function 'magent-runtime-submit)
               (lambda (&rest _args) (setq submitted t))))
      (magent-acp--handle-request
       client
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt . [((type . "text")
                                 (text . "/$missing"))]))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not submitted)
    (should-not response)
    (should failure)
    (should (string-match-p "unknown or unavailable instruction skill"
                            (map-elt failure 'message)))))

(ert-deftest magent-test-acp-command-answer-preserves-resource-context ()
  "Test a terminal Answer retains ACP resources and request context."
  (require 'magent-acp)
  (let* ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session
         (magent-runtime-session-create
          :id "session-1"
          :scope "/tmp/project"
          :magent-session (magent-session-create)))
        (client (magent-test--acp-client-for-runtime runtime-session))
        submitted response failure)
    (magent-action-register
     "review" :description "Review"
     :session-policy 'current
     :workflow
     (iter-lambda (_invocation)
       (magent-workflow-answer
           "Review" "Review the attached context."
         :append-argument-p t))
     :source-layer 'package)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1") runtime-session)))
              ((symbol-function 'magent-runtime-submit)
               (lambda (session prompt &rest args)
                 (setq submitted (list session prompt args))
                 (funcall (plist-get args :on-complete)
                          'completed (magent-execution-result-completed "ok"))
                 "submission-1")))
      (magent-acp--handle-request
       client
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt
                      . [((type . "text") (text . "/review focus on tests"))
                         ((type . "resource")
                          (resource
                           . ((uri . "file:///tmp/example.txt")
                              (mimeType . "text/plain")
                              (text . "resource body"))))]))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (eq (car submitted) runtime-session))
    (should
     (equal
      (cadr submitted)
      (concat "Review the attached context."
              "\n\nAdditional instruction:\nfocus on tests"
              "\n[Attached: file:///tmp/example.txt]")))
    (let* ((args (nth 2 submitted))
           (context (plist-get args :context))
           (metadata (plist-get args :turn-metadata))
           (blocks (plist-get metadata :content-blocks))
           (resource (map-elt (aref blocks 1) 'resource)))
      (should (equal (plist-get context :file-path) "/tmp/example.txt"))
      (should (equal (plist-get context :resource-paths)
                     '("/tmp/example.txt")))
      (should-not (plist-member metadata :workflow))
      (should (equal (map-elt (aref blocks 0) 'text)
                     (concat "Review the attached context."
                             "\n\nAdditional instruction:\nfocus on tests")))
      (should (equal (map-elt resource 'text) "resource body")))
    (should (equal (map-elt response 'stopReason) "end_turn"))))

(ert-deftest magent-test-acp-command-answer-prepends-buffer-snapshots ()
  "Test Answer buffers precede frontend resources and stay immutable."
  (require 'magent-acp)
  (let* ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (runtime-session
         (magent-runtime-session-create
          :id "session-1" :scope 'global
          :magent-session (magent-session-create)))
        (client (magent-test--acp-client-for-runtime runtime-session))
        submitted response failure)
    (with-temp-buffer
      (rename-buffer " *magent-acp-context*")
      (insert "buffer snapshot body")
      (let ((context-buffer (current-buffer)))
        (magent-action-register
         "inspect" :description "Inspect"
         :session-policy 'current
         :workflow
         (iter-lambda (_invocation)
           (magent-workflow-answer
               "Inspect" "Inspect resources."
             :buffers (list context-buffer))))
        (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
                   (lambda (_session-id _scope) runtime-session))
                  ((symbol-function 'magent-runtime-submit)
                   (lambda (session prompt &rest args)
                     (setq submitted (list session prompt args))
                     (funcall (plist-get args :on-complete)
                              'completed (magent-execution-result-completed "ok"))
                     "submission-1")))
          (magent-acp--handle-request
           client
           '((:method . "session/prompt")
             (:params . ((sessionId . "session-1")
                         (prompt
                          . [((type . "text") (text . "/inspect"))
                             ((type . "resource")
                              (resource
                               . ((uri . "file:///tmp/frontend.txt")
                                  (text . "frontend body"))))]))))
           (lambda (value) (setq response value))
           (lambda (err) (setq failure err))))
        (insert " changed after submission")
        (should-not failure)
        (should (eq (car submitted) runtime-session))
        (should
         (equal
          (cadr submitted)
          (concat
           "Inspect resources.\n"
           "[Attached: emacs-buffer:///%20%2Amagent-acp-context%2A, "
           "file:///tmp/frontend.txt]")))
        (let* ((metadata (plist-get (nth 2 submitted) :turn-metadata))
               (blocks (plist-get metadata :content-blocks))
               (buffer-resource (map-elt (aref blocks 1) 'resource))
               (frontend-resource (map-elt (aref blocks 2) 'resource))
               (snapshot (map-elt buffer-resource 'text)))
          (should (= (length blocks) 3))
          (should (equal (map-elt (aref blocks 0) 'text)
                         "Inspect resources."))
          (should (string-match-p "buffer snapshot body" snapshot))
          (should-not (string-match-p "changed after submission" snapshot))
          (should (equal (map-elt frontend-resource 'text) "frontend body"))))
    (should (equal (map-elt response 'stopReason) "end_turn")))))

(ert-deftest magent-test-acp-session-prompt-expands-all-bundled-slash-commands ()
  "Test ACP session prompts dispatch every bundled Elisp prompt command."
  (require 'magent-acp)
  (let ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq)))
    (magent-test--register-builtin-commands-only)
    (dolist (name magent-test--builtin-slash-command-names)
      (let* ((runtime-session
             (magent-runtime-session-create
              :id "session-1"
              :scope "/tmp/project"
              :magent-session (magent-session-create)
              :pending-skills '("existing-skill")))
            (client (magent-test--acp-client-for-runtime runtime-session))
            submitted response failure)
        (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
                   (lambda (session-id _scope)
                     (and (equal session-id "session-1")
                          runtime-session)))
                  ((symbol-function 'magent-runtime-submit)
                   (lambda (session prompt &rest args)
                     (setq submitted (list session prompt args))
                     (setf (magent-runtime-session-pending-skills session) nil)
                     (funcall (plist-get args :on-complete)
                              'completed (magent-execution-result-completed "ok"))
                     "submission-1"))
                  ((symbol-function
                    'magent-runtime-session-available-tool-names)
                   (lambda (&rest _)
                     '(read_file write_file edit_file grep glob bash
                       emacs_read emacs_eval emacs_eval_live
                       read_tool_output))))
          (magent-acp--handle-request
           client
           `((:method . "session/prompt")
             (:params . ((sessionId . "session-1")
                         (prompt . [((type . "text")
                                     (text . ,(format "/%s focus on tests"
                                                      name)))]))))
           (lambda (value) (setq response value))
           (lambda (err) (setq failure err))))
        (should-not failure)
        (should (eq (car submitted) runtime-session))
        (should (equal (cadr submitted)
                       (concat (magent-prompt-read
                                (format "actions/%s.org" name))
                               "\n\nAdditional instruction:\nfocus on tests")))
        (should-not (plist-get (nth 2 submitted) :skills))
        (should-not (magent-runtime-session-pending-skills runtime-session))
        (should (equal (map-elt response 'stopReason) "end_turn"))))))

(ert-deftest magent-test-acp-session-prompt-leaves-unknown-slash-command-unchanged ()
  "Test unknown slash commands are submitted as normal prompt text."
  (require 'magent-acp)
  (let* ((runtime-session (magent-runtime-session-create
                           :id "session-1" :scope 'global
                           :pending-skills '("existing-skill")))
         (client (magent-test--acp-client-for-runtime runtime-session))
        submitted response failure)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1")
                      runtime-session)))
              ((symbol-function 'magent-runtime-submit)
               (lambda (session prompt &rest args)
                 (setq submitted (list session prompt))
                 (funcall (plist-get args :on-complete)
                          'completed (magent-execution-result-completed "ok")))))
      (magent-acp--handle-request
       client
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt . [((type . "text")
                                 (text . "/unknown focus on tests"))]))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (eq (car submitted) runtime-session))
    (should (equal (cadr submitted) "/unknown focus on tests"))
    (should (equal (magent-runtime-session-pending-skills runtime-session)
                   '("existing-skill")))
    (should (equal (map-elt response 'stopReason) "end_turn"))))

(ert-deftest magent-test-acp-session-prompt-compacts-through-runtime ()
  "Test /compact invokes runtime compaction and forwards its completion."
  (require 'magent-acp)
  (require 'magent-action-controls)
  (let* ((magent-action--registry nil)
        (magent-action--active-invocations (make-hash-table :test #'eq))
        (magent-session-directory (make-temp-file "magent-compact-" t))
        (runtime-session
         (magent-runtime-session-create
          :id "session-1" :scope 'global
          :magent-session (magent-session-create)))
        (client (magent-test--acp-client-for-runtime runtime-session))
        compact-args response failure)
    (unwind-protect
        (progn
          (magent-action-controls-register)
          (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
                     (lambda (_session-id _scope) runtime-session))
                    ((symbol-function 'magent-runtime-session-compact)
                     (lambda (session &rest args)
                       (setq compact-args (cons session args))
                       (funcall (plist-get args :on-complete)
                                'completed
                                (magent-execution-result-completed "summary")))))
            (magent-acp--handle-request
             client
             '((:method . "session/prompt")
               (:params . ((sessionId . "session-1")
                           (prompt . [((type . "text")
                                       (text . "/compact keep decisions"))]))))
             (lambda (value) (setq response value))
             (lambda (err) (setq failure err))))
          (should-not failure)
          (should (eq (car compact-args) runtime-session))
          (should (equal (plist-get (cdr compact-args) :instruction)
                         "keep decisions"))
          (let ((metadata (plist-get (cdr compact-args) :turn-metadata)))
            (should (eq (plist-get metadata :source) 'magent-action))
            (should (equal (plist-get metadata :action) "compact"))
            (should (equal (plist-get metadata :action-input)
                           "/compact keep decisions")))
          (should (equal (map-elt response 'stopReason) "end_turn")))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-session-prompt-leaves-unknown-slash-unchanged ()
  "Test unknown slash text is submitted as a normal prompt."
  (require 'magent-acp)
  (let* ((runtime-session (magent-runtime-session-create
                           :id "session-1" :scope 'global))
         notifications
         (client
          (magent-test--acp-client-for-runtime
           runtime-session
           (list (lambda (value) (push value notifications)))))
         submitted response failure)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1")
                      runtime-session)))
              ((symbol-function 'magent-runtime-submit)
               (lambda (session prompt &rest args)
                 (setq submitted (list session prompt))
                 (funcall (plist-get args :on-complete)
                          'completed
                          "ok"))))
      (magent-acp--handle-request
       client
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt . [((type . "text")
                                 (text . "/custom-maintenance"))]))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (equal submitted
                   (list runtime-session "/custom-maintenance")))
    (should (equal (map-elt response 'stopReason) "end_turn"))
    (should-not notifications)))

(ert-deftest magent-test-acp-call-failure-uses-current-callback-contract ()
  "Test ACP failures call the current one-argument callback contract."
  (require 'magent-acp)
  (let (received)
    (magent-acp--call-failure
     (magent-acp--wrap-callback
      '((:context-buffer . nil))
      nil
      (lambda (err)
        (setq received err)))
     'test-error)
    (should (eq received 'test-error))))

(ert-deftest magent-test-acp-notify-runs-in-client-context-buffer ()
  "Test ACP notifications run in the agent-shell client buffer."
  (require 'magent-acp)
  (let ((buffer (generate-new-buffer "*magent-acp-notify-test*"))
        observed-buffer)
    (unwind-protect
        (let ((client `((:context-buffer . ,buffer)
                        (:notification-handlers
                         . (,(lambda (_notification)
                               (setq observed-buffer (current-buffer)))))
                        (:request-handlers . nil))))
          (with-temp-buffer
            (magent-acp--notify client "session/update" nil))
          (should (eq observed-buffer buffer)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-acp-raw-input-object-normalizes-tool-args ()
  "Test ACP rawInput is an alist object, not a Magent plist."
  (require 'magent-acp)
  (let ((raw-input (magent-acp--raw-input-object
                    '(:command "pwd"
			       :timeout nil
			       :count 2
			       :flag t
			       :nested (:path "/tmp")))))
    (should (equal raw-input
                   '((command . "pwd")
                     (count . 2)
                     (flag . t)
                     (nested . ((path . "/tmp"))))))
    (should (equal (mapcar #'car raw-input)
                   '(command count flag nested)))
    (should (equal (map-elt raw-input 'command) "pwd"))
    (should-not (assq 'timeout raw-input))))

(ert-deftest magent-test-acp-session-prompt-responds-after-runtime-completes ()
  "Test ACP prompt requests remain pending until the runtime turn completes."
  (require 'magent-acp)
  (let* ((runtime-session (magent-runtime-session-create
                           :id "session-1" :scope 'global))
         (client (magent-test--acp-client-for-runtime runtime-session))
         success failure submitted-prompt complete)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (apply fn args)))
              ((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1")
                      runtime-session)))
              ((symbol-function 'magent-runtime-submit)
               (lambda (_runtime-session prompt &rest args)
                 (setq submitted-prompt prompt
                       complete (plist-get args :on-complete))
                 "submission-1")))
      (magent-acp--request-sender
       :client client
       :request
       '((:method . "session/prompt")
         (:params . ((sessionId . "session-1")
                     (prompt . [((type . "text")
                                 (text . "hello"))]))))
       :on-success (lambda (value) (setq success value))
       :on-failure (lambda (err) (setq failure err))))
    (should-not failure)
    (should (equal submitted-prompt "hello"))
    (should complete)
    (should-not success)
    (funcall complete 'completed "ok")
    (should (equal (map-elt success 'stopReason) "end_turn"))))

(defmacro magent-test--with-steer-turn (&rest body)
  "Run BODY with a live ACP turn, capturing model REQUESTS without a provider."
  (declare (indent 0) (debug t))
  `(progn
     (require 'magent-acp)
     (let* ((gptel-backend (gptel-make-openai "test" :key "test-key"))
            (gptel-model 'gpt-4o-mini)
            (magent-max-sampling-requests 3)
            (magent-runtime-queue--active nil)
            (magent-runtime-queue--pending nil)
            (magent-runtime-api--sessions (make-hash-table :test #'equal))
            (magent-session--scoped-sessions (make-hash-table :test #'equal))
            (magent--current-session nil)
            (runtime (magent-runtime-session-new 'global))
            (session (magent-runtime-session-magent-session runtime))
            (id (magent-runtime-session-id runtime))
            (client (magent-acp-make-client (current-buffer)))
            (steer (map-elt client :steer))
            (ready (map-elt client :steer-ready-p))
            (extra [((type . "text") (text . "second"))])
            requests accepted rejected finished failed)
       (magent-acp--bind-client-session client runtime)
       (cl-letf (((symbol-function 'magent-sampling-gptel-sample)
                  (lambda (request) (push request requests) nil))
                 ((symbol-function 'magent-session-save-for-session) #'ignore)
                 ((symbol-function 'magent-session-save-deferred-for-session) #'ignore))
         (cl-labels ((emit (event)
                       (funcall (magent-sampling-request-callback (car requests)) event))
                     (send-extra ()
                       (funcall steer client id extra
                                (lambda (turn) (push turn accepted))
                                (lambda (message) (push message rejected)))))
           (unwind-protect
               (progn
                 (magent-acp--handle-request
                  client (acp-make-session-prompt-request
                          :session-id id :prompt [((type . "text") (text . "first"))])
                  (lambda (reply) (setq finished reply))
                  (lambda (err) (setq failed err)))
                 (should-not failed)
                 (should (funcall ready client id))
                 ,@body)
             (when (magent-runtime-queue-active-submission runtime)
               (magent-runtime-cancel runtime))))))))

(ert-deftest magent-test-acp-steer-replays-one-turn-in-order ()
  (magent-test--with-steer-turn
    (let ((other (magent-test--acp-client-for-runtime runtime)))
      (should-not (funcall ready other id))
      (should-not (funcall ready client "unbound")))
    (emit (magent-sampling-event-create 'text-delta :text "partial"))
    (send-extra)
    (should-not (funcall ready client id))
    (send-extra)
    (should (= 1 (length rejected)))
    (should-not accepted)
    (should (= 1 (length requests)))
    (emit (magent-sampling-completed-event "partial"))
    (should-not finished)
    (should (= 2 (length requests)))
    (should (equal (magent-sampling-request-prompt (car requests))
                   '((prompt . "first") (response . "partial") (prompt . "second"))))
    (emit (magent-sampling-completed-event "final"))
    (should finished)
    (should-not failed)
    (should-not (funcall ready client id))
    (let ((turns (magent-thread-turns (magent-session-thread-ledger session))))
      (should (= 1 (length turns)))
      (should (equal accepted (list (magent-thread-turn-id (car turns))))))
    (should (equal (magent-test--provider-context session)
                   '((prompt . "first") (response . "partial")
                     (prompt . "second") (response . "final"))))))

(ert-deftest magent-test-acp-steer-includes-tool-results-before-new-input ()
  (magent-test--with-steer-turn
    (emit (magent-sampling-tool-call-event "id" "unknown_tool" nil))
    (send-extra)
    (let* ((paused (generate-new-buffer " *magent-paused-test*"))
           (loop (magent-runtime-submission-handle
                  (magent-runtime-queue-active-submission runtime))))
      (unwind-protect
          (progn
            (setf (magent-agent-loop-request-handle loop) paused)
            (cl-letf (((symbol-function 'gptel-abort) #'ignore))
              (emit (magent-sampling-tool-call-batch-end-event
                     nil (lambda () (ert-fail "Stale native continuation")))))
            (should-not (buffer-live-p paused)))
        (when (buffer-live-p paused) (kill-buffer paused))))
    (should-not rejected)
    (should (= 1 (length accepted)))
    (should (= 2 (length requests)))
    (let ((prompt (magent-sampling-request-prompt (car requests))))
      (should (equal (mapcar #'car prompt) '(prompt tool prompt)))
      (should (equal (car (last prompt)) '(prompt . "second"))))
    (emit (magent-sampling-completed-event "final"))
    (should finished)))

(ert-deftest magent-test-acp-steer-retry-preserves-original-answer-at-limit ()
  (magent-test--with-steer-turn
    (let ((magent-stream-retry-limit 1)
          (magent-max-sampling-requests 2))
      (send-extra)
      (emit (magent-sampling-event-create
             'error :message "truncated" :metadata '(:retry-attempt 1 :retry-delay 0)
             :continuation (lambda () (emit (magent-sampling-completed-event "recovered")))))
      (should-not accepted)
      (should (= 1 (length rejected)))
      (should (equal (map-elt finished 'stopReason) "end_turn"))
      (should (equal (magent-test--provider-context session)
                     '((prompt . "first") (response . "recovered")))))))

(ert-deftest magent-test-acp-steer-rejects-cancellation-failure-and-limit ()
  (dolist (reason '(cancel failure limit))
    (magent-test--with-steer-turn
      (when (eq reason 'limit)
        (setq magent-max-sampling-requests 1)
        (should-not (funcall ready client id)))
      (send-extra)
      (pcase reason
        ('cancel (magent-runtime-cancel runtime))
        ('failure (emit (magent-sampling-error-event "failed")))
        ('limit (emit (magent-sampling-completed-event "done"))))
      (should (= (length rejected) 1))
      (should-not accepted)
      (should (= (length requests) 1))
      (should (or finished failed))
      (should-not (member '(prompt . "second") (magent-test--provider-context session))))))

(ert-deftest magent-test-acp-stop-reason-preserves-failure-kind ()
  "Test ACP stopReason is limited to protocol-defined terminal conditions."
  (require 'magent-acp)
  (should (equal (magent-acp--stop-reason
                  'failed
                  (magent-execution-result-failed
                   "Maximum sampling requests reached"
                   '(:reason sampling-limit)))
                 "max_turn_requests"))
  (should (equal (magent-acp--stop-reason
                  'failed
                  (magent-execution-result-failed
                   "Request timed out"
                   '(:status timeout)))
                 nil))
  (should (equal (magent-acp--stop-reason
                  'failed
                  (magent-execution-result-failed
                   "Model refused"
                   '(:status refusal)))
                 "refusal")))

(ert-deftest magent-test-acp-provider-failure-uses-json-rpc-error ()
  "Test provider failures do not become an invalid ACP stop reason."
  (require 'magent-acp)
  (let (success failure raw-message)
    (magent-acp--complete-prompt-request
     (lambda (value) (setq success value))
     (lambda (error raw)
       (setq failure error
             raw-message raw))
     'failed
     (magent-execution-result-failed
      "The engine is currently overloaded, please try again later"
      '(:status "HTTP/2 503"
        :provider-error
        (:message "The engine is currently overloaded, please try again later"
         :type "engine_overloaded_error"))))
    (should-not success)
    (should (= (map-elt failure 'code) -32603))
    (should
     (equal (map-elt failure 'message)
            "The engine is currently overloaded, please try again later"))
    (should (equal (plist-get (map-elt failure 'data) :status)
                   "HTTP/2 503"))
    (should (equal (map-elt raw-message 'error) failure))))

(ert-deftest magent-test-acp-turn-error-is-not-assistant-content ()
  "Test runtime failures are reported by the pending ACP request only."
  (require 'magent-acp)
  (let* (notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (observer (magent-acp--observer client "session-1")))
    (funcall observer
             '(:type turn-error
               :message "The engine is currently overloaded"))
    (should-not notifications)))

(ert-deftest magent-test-acp-session-prompt-success-runs-in-request-buffer ()
  "Test deferred ACP prompt callbacks run in the buffer supplied by acp.el."
  (require 'magent-acp)
  (let* ((buffer (generate-new-buffer "*magent-acp-test*"))
         (runtime-session (magent-runtime-session-create
                           :id "session-1" :scope 'global))
         (client (magent-test--acp-client-for-runtime runtime-session))
         complete callback-buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (_secs _repeat fn &rest args)
                     (apply fn args)))
                  ((symbol-function 'magent-acp--runtime-session-by-id)
                   (lambda (session-id _scope)
                     (and (equal session-id "session-1")
                          runtime-session)))
                  ((symbol-function 'magent-runtime-submit)
                   (lambda (_runtime-session _prompt &rest args)
                     (setq complete (plist-get args :on-complete))
                     "submission-1")))
          (magent-acp--request-sender
           :client client
           :buffer buffer
           :request
           '((:method . "session/prompt")
             (:params . ((sessionId . "session-1")
                         (prompt . [((type . "text")
                                     (text . "hello"))]))))
           :on-success (lambda (_value)
                         (setq callback-buffer (current-buffer))))
          (with-temp-buffer
            (funcall complete 'completed "ok"))
          (should (eq callback-buffer buffer)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-acp-observer-wraps-tool-result-content ()
  "Test tool result updates use the shape agent-shell renders."
  (require 'magent-acp)
  (let* (notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (observer (magent-acp--observer client "session-1")))
    (funcall observer
             '(:type tool-call-complete
		     :tool-id "tool-1"
		     :name "bash"
		     :status completed
		     :output-preview "done"))
    (let* ((notification (car notifications))
           (params (map-elt notification 'params))
           (update (map-elt params 'update))
           (content-item (aref (map-elt update 'content) 0))
           (content-block (map-elt content-item 'content)))
      (should (equal (map-elt update 'sessionUpdate) "tool_call_update"))
      (should (equal (map-elt update 'toolCallId) "tool-1"))
      (should (equal (map-elt content-block 'type) "text"))
      (should (equal (map-elt content-block 'text) "done")))))

(ert-deftest magent-test-acp-tool-result-fallback-preserves-failed-status ()
  "Test minimal ACP tool fallback preserves the original failed status."
  (require 'magent-acp)
  (let ((calls 0)
        fallback)
    (cl-letf (((symbol-function 'magent-acp--session-update)
               (lambda (_client _session-id update)
                 (cl-incf calls)
                 (if (= calls 1)
                     (error "Primary tool update failed")
                   (setq fallback update))))
              ((symbol-function 'magent-log) #'ignore))
      (funcall (magent-acp--observer nil "session-1")
               '(:type tool-call-complete
                 :tool-id "tool-1"
                 :name "write_file"
                 :status failed
                 :output-preview "write failed")))
    (should (= calls 2))
    (should (equal (map-elt fallback 'sessionUpdate)
                   "tool_call_update"))
    (should (equal (map-elt fallback 'status) "failed"))))

(ert-deftest magent-test-acp-observer-preserves-factual-tool-title-on-completion ()
  "Test tool UI omits model reason while completion preserves its title."
  (require 'magent-acp)
  (let* (notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (observer (magent-acp--observer client "session-1"))
         (summary "[Find callers] capability in lisp"))
    (funcall observer
             `(:type tool-call-start
		     :tool-id "tool-1"
		     :name "grep"
		     :kind grep
		     :summary ,summary
		     :raw-input (:pattern "capability"
					  :path "lisp"
					  :reason "Find callers")))
    (funcall observer
             '(:type tool-call-complete
		     :tool-id "tool-1"
		     :name "grep"
		     :status completed
		     :output-preview "lisp/magent.el:118"))
    (let* ((updates
            (mapcar (lambda (notification)
                      (map-nested-elt notification '(params update)))
                    (nreverse notifications)))
           (start (nth 0 updates))
           (complete (nth 1 updates)))
      (should (equal (map-elt start 'sessionUpdate) "tool_call"))
      (should (equal (map-elt start 'title) "capability in lisp"))
      (should (equal (map-elt start 'kind) "read"))
      (should (equal (map-nested-elt start '(rawInput pattern))
                     "capability"))
      (should (equal (map-nested-elt start '(rawInput path)) "lisp"))
      (should (equal (map-nested-elt start '(rawInput reason))
                     "Find callers"))
      (should (equal (map-elt complete 'sessionUpdate)
                     "tool_call_update"))
      (should (equal (map-elt complete 'status) "completed"))
      (should-not (assq 'title complete))
      (should (equal
               (map-nested-elt complete '(content 0 content text))
               "lisp/magent.el:118")))))

(ert-deftest magent-test-acp-observer-pushes-session-title-on-completion ()
  "Test turn completion publishes the canonical title through ACP."
  (require 'magent-acp)
  (let* ((magent-acp--client-session-scopes
          (make-hash-table :test #'eq :weakness 'key))
         notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (session
          (magent-test--session-with-transcript
           "session-1" '((user "  Startup\n delay  "))))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1"
           :scope "/project-a"
           :magent-session session))
         (observer (magent-acp--observer client "session-1")))
    (magent-acp--bind-client-session client runtime-session)
    (cl-letf (((symbol-function 'magent-runtime-session-from-id)
               (lambda (session-id scope)
                 (should (equal session-id "session-1"))
                 (should (equal scope "/project-a"))
                 runtime-session)))
      (funcall observer '(:type turn-complete)))
    (let ((update (map-nested-elt (car notifications) '(params update))))
      (should (equal (map-elt update 'sessionUpdate)
                     "session_info_update"))
      (should (equal (map-elt update 'title) "Startup delay")))))

(ert-deftest magent-test-acp-observer-drops-leading-stream-whitespace ()
  "Test ACP observer does not emit blank blocks at stream start."
  (require 'magent-acp)
  (let* ((magent-include-reasoning t)
         notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (observer (magent-acp--observer client "session-1")))
    (funcall observer '(:type assistant-delta :text "\n\n"))
    (funcall observer '(:type assistant-delta :text "  hello"))
    (funcall observer '(:type assistant-delta :text "\n\nworld"))
    (funcall observer '(:type reasoning-delta :text "\n\n"))
    (funcall observer '(:type reasoning-delta :text "  thought"))
    (let ((updates (mapcar (lambda (notification)
                             (map-nested-elt notification
                                             '(params update)))
                           (nreverse notifications))))
      (should (equal (mapcar (lambda (update)
                               (map-elt update 'sessionUpdate))
                             updates)
                     '("agent_message_chunk"
                       "agent_message_chunk"
                       "agent_thought_chunk")))
      (should (equal (map-nested-elt (nth 0 updates) '(content text))
                     "hello"))
      (should (equal (map-nested-elt (nth 1 updates) '(content text))
                     "\n\nworld"))
      (should (equal (map-nested-elt (nth 2 updates) '(content text))
                     "thought")))))

(ert-deftest magent-test-acp-observer-normalizes-tool-call-raw-input ()
  "Test tool_call updates send agent-shell-compatible rawInput."
  (require 'magent-acp)
  (let* (notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (observer (magent-acp--observer client "session-1")))
    (funcall observer
             '(:type tool-call-start
               :tool-id "tool-1"
               :name "bash"
               :kind bash
               :summary "[Print current directory] pwd"
               :raw-input (:command "pwd"
                           :timeout nil
                           :reason "Print current directory")))
    (let* ((update (map-nested-elt (car notifications) '(params update)))
           (raw-input (map-elt update 'rawInput)))
      (should (equal (map-elt update 'sessionUpdate) "tool_call"))
      (should (equal (map-elt update 'title) "pwd"))
      (should (equal raw-input
                     '((command . "pwd")
                       (reason . "Print current directory"))))
      (should (equal (map-elt raw-input 'command) "pwd"))
      (should (equal (mapcar #'car raw-input) '(command reason))))))

(ert-deftest magent-test-acp-tool-title-strips-reason-from-eval-input ()
  "Test execute tools without a command retain their factual input title."
  (require 'magent-acp)
  (should
   (equal
    (magent-acp--tool-display-title
     '(:name "emacs_eval"
       :kind emacs_eval
       :summary "[Inspect value] (+ 20 22)"
       :raw-input (:sexp "(+ 20 22)" :reason "Inspect value")))
    "(+ 20 22)")))

(ert-deftest magent-test-acp-approval-provider-normalizes-raw-input ()
  "Test permission requests expose rawInput as an ACP object."
  (require 'magent-acp)
  (let* (requests
         (client `((:notification-handlers . nil)
                   (:request-handlers
                    . (,(lambda (request)
                          (push request requests)))))))
    (funcall (magent-acp--approval-provider client "session-1")
             '(:request-id "request-1"
				   :tool-name "bash"
				   :summary "[Print current directory] pwd"
				   :perm-key bash
				   :args (:command "pwd" :timeout nil)))
    (let* ((tool-call (map-nested-elt (car requests) '(params toolCall)))
           (raw-input (map-elt tool-call 'rawInput)))
      (should (equal (map-elt tool-call 'title)
                     "[Print current directory] pwd"))
      (should (equal raw-input '((command . "pwd"))))
      (should (equal (map-elt raw-input 'command) "pwd")))))

(ert-deftest magent-test-acp-once-only-approval-hides-always-allow ()
  "ACP does not advertise a persistent grant for once-only eval tools."
  (require 'magent-acp)
  (let* (requests
         (client `((:notification-handlers . nil)
                   (:request-handlers
                    . (,(lambda (request) (push request requests)))))))
    (funcall (magent-acp--approval-provider client "session-1")
             '(:request-id "request-eval"
               :tool-name "emacs_eval"
               :summary "evaluate"
               :perm-key emacs_eval
               :approval-policy once-only
               :args (:sexp "(+ 1 1)")))
    (let* ((options (map-nested-elt (car requests) '(params options)))
           (ids (mapcar (lambda (option) (map-elt option 'optionId))
                        (append options nil))))
      (should (equal ids '("allow_once" "reject_once"))))))

(ert-deftest magent-test-acp-session-replay-normalizes-tool-raw-input ()
  "Test replayed tool calls expose rawInput as an ACP object."
  (require 'magent-acp)
  (let* (notifications
         (client `((:notification-handlers
                    . (,(lambda (notification)
                          (push notification notifications))))
                   (:request-handlers . nil)))
         (item (magent-thread-item-create
                :id "item-1"
                :call-id "tool-1"
                :type 'tool
                :status 'completed
                :name "bash"
                :input '(:command "pwd" :timeout nil)
                :output "/home/jamie")))
    (magent-acp--emit-item-replay client "session-1" item)
    (let* ((updates (mapcar (lambda (notification)
                              (map-nested-elt notification '(params update)))
                            (nreverse notifications)))
           (tool-call (car updates))
           (raw-input (map-elt tool-call 'rawInput)))
      (should (equal (map-elt tool-call 'sessionUpdate) "tool_call"))
      (should (equal raw-input '((command . "pwd")))))))

(ert-deftest magent-test-acp-response-sender-resolves-approval ()
  "Test ACP permission responses resolve Magent approval requests."
  (require 'magent-acp)
  (let (captured)
    (cl-letf (((symbol-function 'magent-approval-resolve-request)
               (lambda (request-id decision)
                 (setq captured (list request-id decision)))))
      (magent-acp--response-sender
       :client nil
       :response
       (acp-make-session-request-permission-response
        :request-id "req-1"
        :option-id "allow_once")))
    (should (equal captured '("req-1" allow-once)))))

(ert-deftest magent-test-acp-set-model-switches-provider-without-global-mutation ()
  "ACP model selection stores a cross-provider session route only."
  (require 'magent-acp)
  (let* ((gptel--known-backends nil)
         (backend-a
          (gptel-make-openai "Provider A" :key "key" :models '(model-a)))
         (backend-b
          (gptel-make-openai "Provider B" :key "key" :models '(model-b)))
         (gptel-backend backend-a)
         (gptel-model 'model-a)
         (magent-default-agent "build")
         (agent (magent-agent-info-create
                 :name "build" :mode 'primary :description "Build"))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1"
           :magent-session (magent-session-create :agent agent)))
         (descriptor-b
          (cl-find backend-b (magent-sampling-gptel-model-catalog)
                   :key #'magent-model-descriptor-backend))
         response)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1")
                      runtime-session)))
              ((symbol-function 'magent-runtime-session-agent-name)
               (lambda (_session) "build"))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) (list agent))))
      (setq response
            (magent-acp--handle-set-model
             '((sessionId . "session-1")
               (modelId . "gptel/Provider%20B/model-b"))))
      (should (equal (map-nested-elt response '(models currentModelId))
                     (magent-model-descriptor-id descriptor-b)))
      (should (eq (magent-model-route-backend
                   (magent-runtime-session-model-route-option runtime-session))
                  backend-b))
      (should (eq (magent-model-route-model
                   (magent-runtime-session-model-route-option runtime-session))
                  'model-b))
      (should (eq gptel-backend backend-a))
      (should (eq gptel-model 'model-a)))))

(ert-deftest magent-test-acp-model-auto-clears-route-and-shows-effective-model ()
  "The model config Auto value clears only the session override."
  (require 'magent-acp)
  (let* ((gptel--known-backends nil)
         (backend-a
          (gptel-make-openai "Provider A" :key "key" :models '(model-a)))
         (backend-b
          (gptel-make-openai "Provider B" :key "key" :models '(model-b)))
         (gptel-backend backend-a)
         (gptel-model 'model-a)
         (agent (magent-agent-info-create :name "build" :mode 'primary))
         (runtime-session
          (magent-runtime-session-create
           :id "session-auto"
           :magent-session (magent-session-create :agent agent)))
         (route-b
          (magent-model-route-create :backend backend-b :model 'model-b))
         response)
    (magent-runtime-session-set-model-route runtime-session route-b)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (_id _scope) runtime-session))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) (list agent))))
      (setq response
            (magent-acp--handle-set-config-option
             '((sessionId . "session-auto")
               (configId . "model")
               (value . "auto")))))
    (should-not
     (magent-runtime-session-model-route-option runtime-session))
    (should (equal (map-nested-elt response '(models currentModelId))
                   "gptel/Provider%20A/model-a"))
    (let* ((options (append (map-elt response 'configOptions) nil))
           (model-option
            (cl-find "model" options :key (lambda (option)
                                             (map-elt option 'id))
                     :test #'equal))
           (auto-entry (aref (map-elt model-option 'options) 0)))
      (should (equal (map-elt model-option 'currentValue) "auto"))
      (should (equal (map-elt auto-entry 'name)
                     "Auto → Provider A:model-a")))))

(ert-deftest magent-test-acp-set-config-option-updates-effort ()
  "Test ACP session/set_config_option updates Magent effort."
  (require 'magent-acp)
  (let* ((runtime-session (magent-runtime-session-create :id "session-1"))
         response)
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (session-id _scope)
                 (and (equal session-id "session-1")
                      runtime-session)))
              ((symbol-function 'magent-runtime-session-agent-name)
               (lambda (_session) "build"))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope)
                 (list (magent-agent-info-create
                        :name "build"
                        :description "Build")))))
      (setq response
            (magent-acp--handle-set-config-option
             '((sessionId . "session-1")
               (configId . "effort")
               (value . "xhigh"))))
      (should (eq (magent-runtime-session-effort runtime-session) 'xhigh))
      (should (equal (map-elt (aref (map-elt response 'configOptions) 0)
                              'currentValue)
                     "xhigh")))))

(ert-deftest magent-test-acp-set-config-option-updates-thinking ()
  "Test ACP session/set_config_option updates Magent thinking mode."
  (require 'magent-acp)
  (let ((runtime-session (magent-runtime-session-create :id "session-1")))
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (_session-id _scope) runtime-session))
              ((symbol-function 'magent-runtime-session-agent-name)
               (lambda (_session) "build"))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) nil)))
      (let ((response
             (magent-acp--handle-set-config-option
              '((sessionId . "session-1")
                (configId . "thinking")
                (value . "disabled")))))
        (should (eq (magent-runtime-session-thinking runtime-session)
                    'disabled))
        (should (equal (map-elt (aref (map-elt response 'configOptions) 1)
                                'currentValue)
                       "disabled"))))))

(ert-deftest magent-test-acp-set-config-option-updates-capabilities ()
  "Test ACP exposes a per-session automatic capability switch."
  (require 'magent-acp)
  (let ((runtime-session (magent-runtime-session-create :id "session-1")))
    (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
               (lambda (_session-id _scope) runtime-session))
              ((symbol-function 'magent-runtime-session-agent-name)
               (lambda (_session) "build"))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) nil)))
      (let ((response
             (magent-acp--handle-set-config-option
              '((sessionId . "session-1")
                (configId . "capabilities")
                (value . "disabled")))))
        (should-not
         (magent-runtime-session-capabilities-enabled-p runtime-session))
        (should (equal (map-elt (aref (map-elt response 'configOptions) 2)
                                'currentValue)
                       "disabled"))))))

(ert-deftest magent-test-agent-shell-config-creates-in-process-client ()
  "Test Magent agent-shell config creates an in-process ACP client."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (let* ((other-maker (lambda () '((:identifier . other))))
         (agent-shell-agent-configs (list other-maker))
         (magent-action-registry-changed-hook nil)
         (identifier (magent-agent-shell-ensure-config))
         (config (funcall (car agent-shell-agent-configs)))
         (client (with-temp-buffer
                   (funcall (map-elt config :client-maker)
                            (current-buffer)))))
    (should (eq identifier 'magent))
    (should (eq (map-elt config :identifier) 'magent))
    (should-not (map-elt config :default-model-id))
    (should (eq (car agent-shell-agent-configs)
                #'magent-agent-shell-make-config))
    (should (eq (cadr agent-shell-agent-configs) other-maker))
    (should (equal (map-elt client :command) "cat"))
    (should (eq (map-elt client :request-sender)
                #'magent-acp--request-sender))
    (should (eq (map-elt client :notification-sender)
                #'magent-acp--notification-sender))
    (should (eq (map-elt client :response-sender)
                #'magent-acp--response-sender))
    (should (memq #'magent-acp--refresh-available-commands
                  magent-action-registry-changed-hook))))

(ert-deftest magent-test-agent-shell-config-installs-magent-session-strategy ()
  "Test generic agent-shell selection uses Magent's session strategy."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (let ((magent-agent-shell-session-strategy 'new))
    (let* ((config (magent-agent-shell-make-config))
           (client-maker (map-elt config :client-maker))
           (previous-strategy
            (default-value 'agent-shell-session-strategy)))
      (unwind-protect
          (progn
            (set-default 'agent-shell-session-strategy 'prompt)
            (with-temp-buffer
              (should-not (local-variable-p 'agent-shell-session-strategy))
              (funcall client-maker (current-buffer))
              (should (local-variable-p 'agent-shell-session-strategy))
              (should
               (eq (buffer-local-value 'agent-shell-session-strategy
                                       (current-buffer))
                   'new))
              ;; agent-shell snapshots its explicit generic-picker strategy
              ;; after the first client construction, then constructs the
              ;; real client once more during bootstrap.
              (setq-local agent-shell-session-strategy 'prompt)
              (funcall client-maker (current-buffer))
              (should (eq agent-shell-session-strategy 'new)))
            (with-temp-buffer
              (set (make-local-variable 'agent-shell-session-strategy)
                   'latest)
              (funcall client-maker (current-buffer))
              (should
               (eq (buffer-local-value 'agent-shell-session-strategy
                                       (current-buffer))
                   'latest))))
        (set-default 'agent-shell-session-strategy previous-strategy)))))

(ert-deftest magent-test-generic-agent-shell-start-uses-magent-session-strategy ()
  "Test generic agent-shell startup cannot overwrite Magent's strategy."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (let ((agent-shell-session-strategy 'prompt)
        (magent-agent-shell-session-strategy 'new)
        shell-buffer)
    (cl-letf (((symbol-function 'magent-acp--request-sender)
               (lambda (&rest _args) nil)))
      (unwind-protect
          (progn
            (setq shell-buffer
                  (agent-shell-start
                   :config (magent-agent-shell-make-config)))
            (should
             (eq (buffer-local-value 'agent-shell-session-strategy
                                     shell-buffer)
                 'new)))
        (when (buffer-live-p shell-buffer)
          (kill-buffer shell-buffer))))))

(ert-deftest magent-test-start-is-canonical-agent-shell-entry-point ()
  "Test `magent-start' opens Magent in agent-shell."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (let ((magent-agent-shell-session-strategy 'new)
        captured-config captured-strategy)
    (cl-letf (((symbol-function 'magent-runtime-ensure-initialized)
               #'ignore)
              ((symbol-function 'agent-shell-start)
               (lambda (&rest args)
                 (setq captured-config (plist-get args :config))
                 (setq captured-strategy agent-shell-session-strategy)
                 'shell-buffer)))
      (should (commandp 'magent-start))
      (should (eq (magent-start) 'shell-buffer))
      (should (eq (map-elt captured-config :identifier) 'magent))
      (should (eq captured-strategy 'new)))))

(ert-deftest magent-test-agent-shell-adapter-has-a-narrow-private-boundary ()
  "Test production coupling is limited to context compatibility advices."
  (require 'magent-agent-shell)
  (let ((source (expand-file-name "lisp/magent-agent-shell.el"
                                  magent-test--root-directory)))
    (with-temp-buffer
      (insert-file-contents source)
      (dolist (private-state '("agent-shell--state"
                               "agent-shell--send-command"
                               "agent-shell--display-buffer"
                               "agent-shell--dwim"
                               "shell-maker--"))
        (goto-char (point-min))
        (should-not (search-forward private-state nil t)))))
  (should
   (equal
    magent-agent-shell--context-compatibility-advices
    '((agent-shell--context . magent-agent-shell--context)
      (agent-shell--get-region-context .
                                       magent-agent-shell--get-region-context)
      (agent-shell--get-files-context . magent-agent-shell--get-files-context)
      (agent-shell--get-current-line-context .
                                             magent-agent-shell--get-current-line-context)))))

(ert-deftest magent-test-agent-shell-suppresses-blank-line-context ()
  "Test blank current-line context does not produce inverted line ranges."
  (require 'magent-agent-shell)
  (with-temp-buffer
    (insert "first\n\nthird\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((called nil)
          (magent-agent-shell--context-request-p t))
      (should-not
       (magent-agent-shell--get-current-line-context
        (lambda (&rest _args)
          (setq called t)
          "bad-context")
        :agent-cwd default-directory))
      (should-not called))
    (goto-char (point-min))
    (let ((called nil)
          (magent-agent-shell--context-request-p t))
      (should
       (equal
        (magent-agent-shell--get-current-line-context
         (lambda (&rest _args)
           (setq called t)
           "line-context")
         :agent-cwd default-directory)
        "line-context"))
      (should called))))

(ert-deftest magent-test-agent-shell-remote-line-context-avoids-file-io ()
  "Test remote current-line context does not query the TRAMP filesystem."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (magent-agent-shell--ensure-loaded)
  (with-temp-buffer
    (insert "remote line\n")
    (goto-char (point-min))
    (setq buffer-file-name "/ssh:test.invalid:/srv/project/example.el"
          default-directory "/ssh:test.invalid:/srv/project/")
    (let ((magent-agent-shell--context-request-p t)
          context)
      (cl-letf (((symbol-function 'file-in-directory-p)
                 (lambda (&rest _args)
                   (ert-fail "Remote line context performed file I/O"))))
        (setq context
              (agent-shell--get-current-line-context
               :agent-cwd "/ssh:test.invalid:/srv/project/")))
      (setq context (substring-no-properties context))
      (should (string-match-p
               (regexp-quote buffer-file-name)
               context))
      (should (string-match-p "remote line" context)))))

(ert-deftest magent-test-agent-shell-remote-region-context-avoids-file-io ()
  "Test explicit remote region context does not query the TRAMP filesystem."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (magent-agent-shell--ensure-loaded)
  (with-temp-buffer
    (insert "first remote line\nsecond remote line\n")
    (setq-local transient-mark-mode t)
    (goto-char (point-min))
    (push-mark (line-end-position) t t)
    (setq buffer-file-name "/ssh:test.invalid:/srv/project/example.el"
          default-directory "/ssh:test.invalid:/srv/project/")
    (let ((magent-agent-shell--context-request-p t)
          context)
      (cl-letf (((symbol-function 'file-in-directory-p)
                 (lambda (&rest _args)
                   (ert-fail "Remote region context performed file I/O"))))
        (setq context
              (agent-shell--get-region-context
               :deactivate t
               :agent-cwd "/ssh:test.invalid:/srv/project/")))
      (setq context (substring-no-properties context))
      (should (string-match-p
               (regexp-quote buffer-file-name)
               context))
      (should (string-match-p "first remote line" context)))))

(ert-deftest magent-test-agent-shell-remote-files-context-avoids-file-io ()
  "Test Dired-style remote file context does not probe the TRAMP host."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (magent-agent-shell--ensure-loaded)
  (let* ((remote-root "/ssh:test.invalid:/srv/project/")
         (remote-file (concat remote-root "README.org"))
         (magent-agent-shell--context-request-p t)
         context)
    (cl-letf (((symbol-function 'agent-shell--load-image)
               (lambda (&rest _args)
                 (ert-fail "Remote file context attempted image I/O")))
              ((symbol-function 'file-in-directory-p)
               (lambda (&rest _args)
                 (ert-fail "Remote file context attempted containment I/O"))))
      (setq context
            (agent-shell--get-files-context
             :files (list remote-file) :agent-cwd remote-root)))
    (should (equal (substring-no-properties context)
                   (concat "@" remote-file)))))

(ert-deftest magent-test-agent-shell-empty-remote-files-context-stays-nil ()
  "An empty files source must not mask later region or line context."
  (skip-unless (require 'agent-shell nil t))
  (require 'magent-agent-shell)
  (magent-agent-shell--ensure-loaded)
  (let ((magent-agent-shell--context-request-p t))
    (should-not
     (agent-shell--get-files-context
      :files nil :agent-cwd "/ssh:test.invalid:/srv/project/"))))

(ert-deftest magent-test-agent-shell-context-workaround-is-magent-scoped ()
  "Remote path handling leaves non-Magent agent-shell backends unchanged."
  (require 'magent-agent-shell)
  (let ((magent-shell (generate-new-buffer " *magent-context-shell*"))
        (other-shell (generate-new-buffer " *other-context-shell*"))
        (remote-cwd "/ssh:test.invalid:/srv/project/"))
    (unwind-protect
        (progn
          (with-current-buffer magent-shell
            (setq major-mode 'agent-shell-mode))
          (with-current-buffer other-shell
            (setq major-mode 'agent-shell-mode))
          (with-temp-buffer
            (setq buffer-file-name
                  "/ssh:test.invalid:/srv/project/example.el")
            (cl-letf (((symbol-function 'agent-shell-get-config)
                       (lambda (buffer)
                         `((:identifier
                            . ,(if (eq buffer magent-shell)
                                   'magent
                                 'other))))))
              (dolist (case `((,magent-shell . nil)
                              (,other-shell . ,remote-cwd)))
                (let (captured-cwd)
                  (magent-agent-shell--context
                   (lambda (&rest _args)
                     (magent-agent-shell--get-region-context
                      (lambda (&rest region-args)
                        (setq captured-cwd
                              (plist-get region-args :agent-cwd)))
                      :agent-cwd remote-cwd))
                   :shell-buffer (car case))
                  (should (equal captured-cwd (cdr case))))))))
      (kill-buffer magent-shell)
      (kill-buffer other-shell))))

(ert-deftest magent-test-runtime-cancel-is-session-scoped ()
  "Test runtime cancellation removes only the requested session's work."
  (require 'magent-runtime-api)
  (let ((magent-runtime-queue--active nil)
        (magent-runtime-queue--pending nil)
        (magent--current-session nil)
        (magent-session--current-scope 'global)
        callbacks notifications started save-calls)
    (cl-labels
        ((make-runtime-session
           (id scope)
           (magent-runtime-session-create
            :id id
            :scope scope
            :magent-session (magent-session-create :id id)))
         (make-submission
           (id session)
           (let* ((magent-session
                   (magent-runtime-session-magent-session session))
                  (thread (magent-session-thread-ledger magent-session))
                  (turn (magent-thread-queue-turn
                         thread id nil (list :source 'test))))
             (magent-runtime-submission-create
              :id id
              :runtime-session session
              :request-context
              (magent-request-context-create
               :id id
               :scope (magent-runtime-session-scope session)
               :session magent-session
               :prompt id
               :turn-id (magent-thread-turn-id turn)
               :submission-id id
               :observer
               (lambda (event)
		 (push (list id (plist-get event :type)) notifications)))
              :on-complete
              (lambda (status result)
		(push (list id status result) callbacks))))))
      (let* ((session-a (make-runtime-session "session-a" "/tmp/project-a"))
             (session-b (make-runtime-session "session-b" "/tmp/project-b"))
             (active-a (make-submission "active-a" session-a))
             (queued-a (make-submission "queued-a" session-a))
             (queued-b (make-submission "queued-b" session-b)))
        (setq magent--current-session
              (magent-runtime-session-magent-session session-b)
              magent-session--current-scope "/tmp/project-b")
        (magent-runtime-queue-submit active-a #'ignore)
        (magent-runtime-queue-submit queued-a #'ignore)
        (cl-letf (((symbol-function 'magent-runtime-api--start-submission)
                   (lambda (submission)
                     (push (magent-runtime-submission-id submission)
                           started)
                     (setf (magent-runtime-submission-status submission)
                           'running)))
                  ((symbol-function
                    'magent-session-save-deferred-for-session)
                   (lambda (session &optional scope _delay)
                     (push (list session scope) save-calls))))
          (magent-runtime-queue-submit
           queued-b #'magent-runtime-api--start-submission)
          (should (eq (magent-runtime-queue-active-submission session-b) queued-b))
          (should (= (magent-runtime-cancel session-a) 2)))
        (should (eq (magent-runtime-submission-status active-a)
                    'cancelled))
        (should (eq (magent-runtime-submission-status queued-a)
                    'cancelled))
        (should (eq (magent-runtime-submission-status queued-b)
                    'running))
        (should (eq (magent-runtime-queue-active-submission)
                    queued-b))
        (should-not magent-runtime-queue--pending)
        (should (equal started '("queued-b")))
        (should (assoc "active-a" callbacks))
        (should (assoc "queued-a" callbacks))
        (should-not (assoc "queued-b" callbacks))
        (should (assoc "active-a" notifications))
        (should (assoc "queued-a" notifications))
        (let* ((thread-a
                (magent-session-thread-ledger
                 (magent-runtime-session-magent-session session-a)))
               (active-turn
                (magent-thread-find-turn
                 thread-a
                 (magent-request-context-turn-id
                  (magent-runtime-submission-request-context active-a))))
               (queued-turn
                (magent-thread-find-turn
                 thread-a
                 (magent-request-context-turn-id
                  (magent-runtime-submission-request-context queued-a)))))
          (should (eq (magent-thread-turn-status active-turn)
                      'interrupted))
          (should (eq (magent-thread-turn-status queued-turn)
                      'dropped)))
        (should (= (cl-count
                    (magent-runtime-session-magent-session session-a)
                    save-calls
                    :key #'car
                    :test #'eq)
                   2))
        (should-not
         (cl-find (magent-runtime-session-magent-session session-b)
                  save-calls
                  :key #'car
                  :test #'eq))
        (should (cl-every
                 (lambda (call)
                   (equal (cadr call) "/tmp/project-a"))
                 save-calls))))))

(ert-deftest magent-test-runtime-session-clear-preserves-runtime-identity ()
  "Test runtime clear replaces conversation state without changing its id."
  (require 'magent-runtime-api)
  (let* ((magent-session-directory
          (make-temp-file "magent-runtime-clear-test-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (agent (magent-agent-info-create :name "build"))
         (old-session (magent-session-create
                       :id "session-1" :agent agent :max-history 42))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1"
           :scope 'global
           :magent-session old-session
           :pending-skills '("review")))
         (persisted (expand-file-name
                     "session-1.json"
                     (magent-session--scope-storage-directory 'global)))
         cancelled overrides-cleared)
    (unwind-protect
        (progn
          (magent-test--record-session-entry old-session 'user "old context")
          (make-directory (file-name-directory persisted) t)
          (with-temp-file persisted (insert "old transcript"))
          (cl-letf (((symbol-function 'magent-runtime-cancel)
                     (lambda (session)
                       (setq cancelled session)
                       0))
                    ((symbol-function
                      'magent-clear-capability-overrides)
                     (lambda () (setq overrides-cleared t))))
            (magent-runtime-session-clear runtime-session))
          (let ((new-session
                 (magent-runtime-session-magent-session runtime-session)))
            (should (eq cancelled runtime-session))
            (should overrides-cleared)
            (should (eq old-session new-session))
            (should (equal (magent-runtime-session-id runtime-session)
                           "session-1"))
            (should (equal (magent-session-id new-session) "session-1"))
            (should (eq (magent-session-agent new-session) agent))
            (should (= (magent-session-max-history new-session) 42))
            (should-not (magent-test--session-transcript new-session))
            (should-not
             (magent-runtime-session-pending-skills runtime-session))
            (should-not (file-exists-p persisted))
            (should (eq (magent-session-get-if-present 'global)
                        new-session))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-runtime-session-compact-keeps-selected-agent ()
  "Test compaction uses a request-local hidden agent and history boundary."
  (require 'magent-runtime-api)
  (let* ((selected-agent (magent-agent-info-create :name "build"))
         (compaction-agent (magent-agent-info-create :name "compaction"))
         (session (magent-session-create
                   :id "session-1" :agent selected-agent))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1" :scope 'global :magent-session session
           :pending-skills '("review")))
         submitted completion pending-during-submit)
    (cl-letf (((symbol-function 'magent-agent-registry-get)
               (lambda (name _scope)
                 (and (equal name "compaction") compaction-agent)))
              ((symbol-function 'magent-runtime-submit)
               (lambda (_runtime prompt &rest args)
                 (setq submitted (cons prompt args)
                       pending-during-submit
                       (magent-runtime-session-pending-skills
                        runtime-session))
                 "submission-1")))
      (magent-runtime-session-compact
       runtime-session
       :instruction "keep exact filenames"
       :turn-metadata '(:source test :request-id "request-1")
       :on-complete
       (lambda (status result)
         (setq completion (list status result))))
      (should (eq (plist-get (cdr submitted) :agent) compaction-agent))
      (should (equal (plist-get (cdr submitted) :turn-metadata)
                     '(:compaction t :source test :request-id "request-1")))
      (should-not (plist-get (cdr submitted) :skills))
      (should-not pending-during-submit)
      (should (equal (magent-runtime-session-pending-skills runtime-session)
                     '("review")))
      (should (string-match-p
               (regexp-quote
                "Additional instruction:\nkeep exact filenames")
               (car submitted)))
      (funcall (plist-get (cdr submitted) :on-complete)
               'completed "summary"))
    (should (eq (magent-session-agent session) selected-agent))
    (should (equal completion '(completed "summary")))))

(ert-deftest magent-test-runtime-submit-agent-is-request-local ()
  "An explicit submission agent does not replace the selected session agent."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-runtime-queue--arbiter-ticket-adapters
          (make-hash-table :test #'eq))
         (selected-agent (magent-agent-info-create :name "build"))
         (review-agent (magent-agent-info-create :name "review"))
         (session
          (magent-session-create :id "session-1" :agent selected-agent))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1" :scope 'global :magent-session session))
         (blocker (magent-runtime-submission-create
                   :id "blocker" :runtime-session runtime-session)))
    (magent-runtime-queue-submit blocker #'ignore)
    (cl-letf (((symbol-function 'magent-agent-registry-get)
               (lambda (name _scope)
                 (and (equal name "review") review-agent))))
      (magent-runtime-submit
       runtime-session "review this" :agent 'review :tools nil))
    (let ((submission (car magent-runtime-queue--pending)))
      (let ((request-context
             (magent-runtime-submission-request-context submission)))
        (should (eq (magent-request-context-agent request-context)
                    review-agent))
        (should-not (magent-request-context-tool-names request-context))
        (should (equal
                 (plist-get
                  (magent-request-context-audit-snapshot request-context)
                  :agent)
                 "review")))
      (should (eq (magent-session-agent session) selected-agent)))))

(ert-deftest magent-test-runtime-cancel-submission-leaves-peer-queued ()
  "Submission cancellation removes only the exact queued request."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-runtime-queue--arbiter-ticket-adapters
          (make-hash-table :test #'eq))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1" :scope 'global
           :magent-session (magent-session-create :id "session-1")))
         (blocker (magent-runtime-submission-create
                   :id "blocker" :runtime-session runtime-session))
         (target
          (magent-runtime-submission-create
           :id "target" :runtime-session runtime-session))
         (peer
          (magent-runtime-submission-create
           :id "peer" :runtime-session runtime-session))
         completion)
    (setf (magent-runtime-submission-on-complete target)
          (lambda (status _result) (setq completion status)))
    (magent-runtime-queue-submit blocker #'ignore)
    (magent-runtime-queue-submit target #'ignore)
    (magent-runtime-queue-submit peer #'ignore)
    (should
     (magent-runtime-cancel-submission runtime-session "target"))
    (should (eq completion 'cancelled))
    (should (eq (magent-runtime-queue-active-submission) blocker))
    (should (equal magent-runtime-queue--pending (list peer)))
    (should-not
     (magent-runtime-cancel-submission runtime-session "missing"))))

(ert-deftest magent-test-runtime-submit-carries-session-sampling-options ()
  "Runtime submissions copy session sampling options into request context."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-session--current-scope 'global)
         (session (magent-session-create :id "session-1"))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1"
           :scope "/tmp/project"
           :magent-session session
           :effort 'xhigh
           :thinking 'disabled))
         captured-context)
    (cl-letf (((symbol-function 'magent-agent-run-turn)
               (lambda (&rest args)
                 (setq captured-context (car args))
                 'loop))
              ((symbol-function 'magent-runtime-api--finish-submission)
               #'ignore)
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (magent-runtime-submit runtime-session "hello" :max-tokens 32768))
    (should (magent-request-context-p captured-context))
    (should (= (magent-request-context-max-tokens captured-context) 32768))
    (should (eq (magent-request-context-effort captured-context) 'xhigh))
    (should (eq (magent-request-context-thinking captured-context) 'disabled))
    (should (eq (magent-request-context-tool-names captured-context) :all))
    (should (eq (magent-thread-turn-status
                 (car (magent-thread-turns
                       (magent-session-thread-ledger session))))
                'in-progress))
    (should (equal (magent-thread-scope
                    (magent-session-thread-ledger session))
                   "/tmp/project"))))

(ert-deftest magent-test-runtime-submit-freezes-cross-provider-route ()
  "Queued submissions retain the effective route from submission time."
  (require 'magent-runtime-api)
  (let* ((gptel--known-backends nil)
         (backend-a
          (gptel-make-openai "Freeze A" :key "key" :models '(model-a)))
         (backend-b
          (gptel-make-openai "Freeze B" :key "key" :models '(model-b)))
         (gptel-backend backend-a)
         (gptel-model 'model-a)
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-runtime-queue--arbiter-ticket-adapters
          (make-hash-table :test #'eq))
         (agent (magent-agent-info-create :name "build" :mode 'primary))
         (runtime-session
          (magent-runtime-session-create
           :id "freeze-session" :scope 'global
           :magent-session (magent-session-create :agent agent)))
         (blocker (magent-runtime-submission-create
                   :id "blocker" :runtime-session runtime-session)))
    (magent-runtime-queue-submit blocker #'ignore)
    (cl-letf (((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (magent-runtime-session-set-model-route
       runtime-session
       (magent-model-route-create :backend backend-a :model 'model-a))
      (magent-runtime-session-set-thinking runtime-session 'disabled)
      (magent-runtime-submit runtime-session "first")
      (magent-runtime-session-set-model-route
       runtime-session
       (magent-model-route-create :backend backend-b :model 'model-b))
      (magent-runtime-session-set-thinking runtime-session 'enabled)
      (magent-runtime-submit runtime-session "second"))
    (let* ((queued magent-runtime-queue--pending)
           (first-route
            (magent-request-context-model-route
             (magent-runtime-submission-request-context (nth 0 queued))))
           (second-route
            (magent-request-context-model-route
             (magent-runtime-submission-request-context (nth 1 queued))))
           (first-thinking
            (magent-request-context-thinking
             (magent-runtime-submission-request-context (nth 0 queued))))
           (second-thinking
            (magent-request-context-thinking
             (magent-runtime-submission-request-context (nth 1 queued)))))
      (should (= (length queued) 2))
      (should (eq (magent-model-route-backend first-route) backend-a))
      (should (eq (magent-model-route-model first-route) 'model-a))
      (should (eq first-thinking 'disabled))
      (should (eq (magent-model-route-backend second-route) backend-b))
      (should (eq (magent-model-route-model second-route) 'model-b))
      (should (eq second-thinking 'enabled)))))

(ert-deftest magent-test-runtime-submit-carries-exact-tool-names ()
  "Explicit runtime tool names reach the request context unchanged."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (session (magent-session-create :id "session-tools"))
         (runtime-session
          (magent-runtime-session-create
           :id "session-tools"
           :scope 'global
           :magent-session session))
         captured-context)
    (cl-letf (((symbol-function 'magent-agent-run-turn)
               (lambda (&rest args)
                 (setq captured-context (car args))
                 'loop))
              ((symbol-function 'magent-runtime-api--finish-submission)
               #'ignore)
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (magent-runtime-submit
       runtime-session "hello" :tools '("read_file" bash)))
    (should (equal (magent-request-context-tool-names captured-context)
                   '(read_file bash)))))

(ert-deftest magent-test-runtime-submit-rejects-project-skill-in-global-scope ()
  "Test project-only skills fail before creating a ledger turn."
  (require 'magent-runtime-api)
  (require 'magent-skills)
  (let* ((magent-skills--registry nil)
         (session (magent-session-create :id "global-session"))
         (runtime-session
          (magent-runtime-session-create
           :id "global-session" :scope 'global :magent-session session))
         prepared)
    (magent-skills-register
     (magent-skill-create
      :name "summarize" :type 'instruction :requires-project t))
    (cl-letf (((symbol-function 'magent-runtime-api--prepare-turn)
               (lambda (&rest _args)
                 (setq prepared t)
                 "unexpected-turn")))
      (should-error
       (magent-runtime-submit
        runtime-session "Summarize the workspace" :skills '("summarize"))
       :type 'user-error))
    (should-not prepared)
    (should-not (magent-session-thread session))))

(ert-deftest magent-test-runtime-submit-omits-unset-session-effort ()
  "Test unset runtime session effort leaves agent/default effort available."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-default-effort nil)
         (session (magent-session-create :id "session-1"))
         (runtime-session
          (magent-runtime-session-create
           :id "session-1"
           :scope "/tmp/project"
           :magent-session session))
         captured-context)
    (cl-letf (((symbol-function 'magent-agent-run-turn)
               (lambda (&rest args)
                 (setq captured-context (car args))
                 'loop))
              ((symbol-function 'magent-runtime-api--finish-submission)
               #'ignore)
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (magent-runtime-submit runtime-session "hello"))
    (should (magent-request-context-p captured-context))
    (should-not (magent-request-context-effort captured-context))))

(ert-deftest magent-test-runtime-start-activates-submission-project-scope ()
  "Test queued runtime work activates its own project overlay at start time."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (session (magent-session-create :id "session-project"))
         (runtime-session
          (magent-runtime-session-create
           :id "session-project"
           :scope "/tmp/project-runtime"
           :magent-session session))
         activated)
    (cl-letf (((symbol-function 'magent-runtime-activate-scope)
               (lambda (scope &optional _force)
                 (push scope activated)))
              ((symbol-function 'magent-agent-run-turn)
               (lambda (&rest _args) 'loop))
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (magent-runtime-submit runtime-session "hello"))
    (should (equal activated '("/tmp/project-runtime")))))

(ert-deftest magent-test-runtime-start-activates-action-origin-scope ()
  "Test isolated Action runtime work activates its originating overlay."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (scope (magent-session-action-scope
                 "command-1" "test" "/tmp/project-origin"))
         (session (magent-session-create :id "command-1"))
         (runtime-session
          (magent-runtime-session-create
           :id "command-1" :scope scope :magent-session session))
         activated)
    (cl-letf (((symbol-function 'magent-runtime-activate-scope)
               (lambda (target &optional _force)
                 (push target activated)))
              ((symbol-function 'magent-agent-run-turn)
               (lambda (&rest _args) 'loop))
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (magent-runtime-submit runtime-session "hello"))
    (should (equal activated '("/tmp/project-origin")))))

(ert-deftest magent-test-runtime-start-error-fails-and-advances-queue ()
  "Test synchronous startup failure terminalizes work and starts the next item."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (dummy (magent-runtime-submission-create :id "dummy"))
         (bad-session (magent-session-create :id "bad-session"))
         (good-session (magent-session-create :id "good-session"))
         (bad-runtime (magent-runtime-session-create
                       :id "bad-session" :scope 'global
                       :magent-session bad-session))
         (good-runtime (magent-runtime-session-create
                        :id "good-session" :scope 'global
                        :magent-session good-session))
         completions started)
    (cl-letf (((symbol-function 'magent-runtime-activate-scope) #'ignore)
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore)
              ((symbol-function 'magent-agent-run-turn)
               (lambda (&rest args)
                 (let ((prompt
                        (magent-request-context-prompt (car args))))
                   (push prompt started)
                   (if (equal prompt "bad")
                       (error "startup exploded")
                     'good-loop)))))
      (magent-runtime-queue-submit dummy #'ignore)
      (magent-runtime-submit
       bad-runtime "bad"
       :on-complete (lambda (status _result)
                      (push (cons 'bad status) completions)))
      (magent-runtime-submit
       good-runtime "good"
       :on-complete (lambda (status _result)
                      (push (cons 'good status) completions)))
      (magent-runtime-api--finish-submission dummy 'completed "done"))
    (should (equal (nreverse started) '("bad" "good")))
    (should (equal (cdr (assq 'bad completions)) 'failed))
    (should (equal (magent-request-context-prompt
                    (magent-runtime-submission-request-context
                     (magent-runtime-queue-active-submission)))
                   "good"))
    (let* ((thread (magent-session-thread-ledger bad-session))
           (turn (car (magent-thread-turns thread))))
      (should (eq (magent-thread-turn-status turn) 'failed)))))

(ert-deftest magent-test-runtime-cancel-isolates-queued-completion-errors ()
  "Test one queued completion error cannot prevent cancelling its siblings."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (session (magent-session-create :id "session-cancel"))
         (runtime-session
          (magent-runtime-session-create
           :id "session-cancel" :scope 'global :magent-session session))
         callbacks)
    (magent-runtime-queue-submit
     (magent-runtime-submission-create :id "active")
     #'ignore)
    (dolist (entry '(("first" . bad) ("second" . good)))
      (let* ((turn (magent-thread-queue-turn
                    (magent-session-thread-ledger session) (car entry)))
             (kind (cdr entry)))
        (magent-runtime-queue-submit
         (magent-runtime-submission-create
          :id (car entry)
          :runtime-session runtime-session
          :request-context
          (magent-request-context-create
           :session session
           :prompt (car entry)
           :turn-id (magent-thread-turn-id turn))
          :on-complete
          (lambda (_status _result)
            (push kind callbacks)
            (when (eq kind 'bad)
              (error "completion exploded"))))
         #'ignore)))
    (cl-letf (((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (should (= (magent-runtime-cancel runtime-session) 2)))
    (should (equal (sort callbacks
                         (lambda (a b)
                           (string< (symbol-name a) (symbol-name b))))
                   '(bad good)))))

(ert-deftest magent-test-runtime-finish-clears-active-before-completion-callback ()
  "Test backend completion callback failures cannot leave runtime busy."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (events nil)
         (submission
          (magent-runtime-submission-create
           :id "submission-1"
           :request-context
           (magent-request-context-create
            :submission-id "submission-1"
            :observer (lambda (event)
                        (push (plist-get event :type) events)))
           :on-complete
           (lambda (_status _result)
             (should-not (magent-runtime-queue-active-submission))
             (error "backend callback failed")))))
    (magent-runtime-queue-submit submission #'ignore)
    (magent-runtime-api--finish-submission submission 'completed "ok")
    (should-not (magent-runtime-queue-active-submission))
    (should (equal events '(turn-complete)))))

(ert-deftest magent-test-runtime-list-sessions-does-not-load-full-sessions ()
  "Test ACP session/list avoids replaying full session files."
  (require 'magent-runtime-api)
  (let ((file "/tmp/session-20260705-231500.json"))
    (cl-letf (((symbol-function 'magent-session-list-files)
               (lambda () (list file)))
              ((symbol-function 'magent-session--read-file-metadata)
               (lambda (_file)
                 (list :scope 'global
                       :project-root nil
                       :summary-title "Hello")))
              ((symbol-function 'magent-session--file-display-time)
               (lambda (_file) (seconds-to-time 0)))
              ((symbol-function 'magent-session-read-file)
               (lambda (_file)
                 (error "session/list should not load full sessions"))))
      (should
       (equal (magent-runtime-list-sessions)
              `((:id "session-20260705-231500"
                     :file ,file
                     :scope global
                     :project-root nil
                     :title "Hello"
                     :updated-at 0.0)))))))

(ert-deftest magent-test-runtime-list-sessions-for-scope-uses-scope-api ()
  "Test scoped runtime listing does not enumerate the all-session catalog."
  (require 'magent-runtime-api)
  (let ((file "/tmp/session-20260718-120000.json"))
    (cl-letf (((symbol-function 'magent-session-list-files-for-scope)
               (lambda (scope)
                 (should (equal scope "/project-a"))
                 (list file)))
              ((symbol-function 'magent-session-list-files)
               (lambda () (error "scoped listing should not enumerate all files")))
              ((symbol-function 'magent-session--read-file-metadata-cached)
               (lambda (_file)
                 '(:valid t
                   :id "session-20260718-120000"
                   :scope project
                   :project-root "/project-a"
                   :summary-title "Scoped chat")))
              ((symbol-function 'magent-session--file-display-time)
               (lambda (_file) (seconds-to-time 0))))
      (should
       (equal (magent-runtime-list-sessions-for-scope "/project-a")
              `((:id "session-20260718-120000"
                     :file ,file
                     :scope "/project-a"
                     :project-root "/project-a"
                     :title "Scoped chat"
                     :updated-at 0.0)))))))

(ert-deftest magent-test-list-agents-loads-project-scope-before-first-prompt ()
  "Test listing agents loads project-local agents without a prior prompt."
  (require 'magent)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (agent-dir (expand-file-name ".magent/agent" project-root))
         (agent-file (expand-file-name "project-helper.md" agent-dir))
         (magent-load-custom-agents t)
         (magent--initialized nil)
         (magent-runtime--active-project-scope nil)
         (magent--current-session nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--initialized nil)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory agent-dir t)
          (with-temp-file agent-file
            (insert "---\n"
                    "description: Project helper\n"
                    "mode: primary\n"
                    "---\n"
                    "You are the project helper.\n"))
          (with-temp-buffer
            (setq default-directory project-root)
            (cl-letf (((symbol-function 'magent-project-root)
                       (lambda (&optional directory no-fallback)
                         (ignore directory no-fallback)
                         project-root))
                      ((symbol-function 'magent-log) #'ignore)
                      ((symbol-function 'display-buffer) #'ignore))
              (magent-list-agents)))
          (with-current-buffer "*Magent Agents*"
            (should (string-match-p "project-helper" (buffer-string)))))
      (when (get-buffer "*Magent Agents*")
        (kill-buffer "*Magent Agents*"))
      (delete-directory project-root t))))

(ert-deftest magent-test-list-skills-loads-project-scope-before-first-prompt ()
  "Test listing skills loads project-local skills without a prior prompt."
  (require 'magent)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (skill-dir (expand-file-name ".magent/skills/project-skill" project-root))
         (skill-file (expand-file-name "SKILL.md" skill-dir))
         (magent--initialized nil)
         (magent-runtime--active-project-scope nil)
         (magent--current-session nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--initialized nil)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory skill-dir t)
          (with-temp-file skill-file
            (insert "---\n"
                    "name: project-skill\n"
                    "description: Project-only helper\n"
                    "type: instruction\n"
                    "---\n"
                    "Use for project tasks.\n"))
          (with-temp-buffer
            (setq default-directory project-root)
            (cl-letf (((symbol-function 'magent-project-root)
                       (lambda (&optional directory no-fallback)
                         (ignore directory no-fallback)
                         project-root))
                      ((symbol-function 'magent-log) #'ignore)
                      ((symbol-function 'display-buffer) #'ignore))
              (magent-list-skills)))
          (with-current-buffer "*Magent Skills*"
            (should (string-match-p "project-skill" (buffer-string)))))
      (when (get-buffer "*Magent Skills*")
        (kill-buffer "*Magent Skills*"))
      (delete-directory project-root t))))

(ert-deftest magent-test-list-capabilities-loads-project-scope-before-first-prompt ()
  "Test capability listing loads project-local capabilities."
  (require 'magent)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (cap-dir (expand-file-name ".magent/skills" project-root))
         (cap-file (expand-file-name "activations.json" cap-dir))
         (magent--initialized nil)
         (magent-runtime--active-project-scope nil)
         (magent--current-session nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--initialized nil)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory cap-dir t)
          (magent-test--write-activations cap-file
           '(:name "project-capability"
             :description "Project-local capability"
             :capability-skills ["project-skill"]
             :notes "Use for project scope.\n"))
          (with-temp-buffer
            (setq default-directory project-root)
            (cl-letf (((symbol-function 'magent-project-root)
                       (lambda (&optional directory no-fallback)
                         (ignore directory no-fallback)
                         project-root))
                      ((symbol-function 'magent-log) #'ignore)
                      ((symbol-function 'display-buffer) #'ignore))
              (magent-list-capabilities)))
          (with-current-buffer "*Magent Capabilities*"
            (should (string-match-p "project-capability" (buffer-string)))))
      (when (get-buffer "*Magent Capabilities*")
        (kill-buffer "*Magent Capabilities*"))
      (delete-directory project-root t))))

(ert-deftest magent-test-describe-skill-completion-loads-project-scope ()
  "Test interactive skill completion sees project-local skills before any prompt."
  (require 'magent)
  (let* ((project-root (file-truename
                        (directory-file-name
                         (make-temp-file "magent-project-" t))))
         (skill-dir (expand-file-name ".magent/skills/project-skill" project-root))
         (skill-file (expand-file-name "SKILL.md" skill-dir))
         (magent--initialized nil)
         (magent-runtime--active-project-scope nil)
         (magent--current-session nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent-agent-registry--agents (make-hash-table :test 'equal))
         (magent-agent-registry--initialized nil)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory skill-dir t)
          (with-temp-file skill-file
            (insert "---\n"
                    "name: project-skill\n"
                    "description: Project-only helper\n"
                    "type: instruction\n"
                    "---\n"
                    "Use for project tasks.\n"))
          (with-temp-buffer
            (setq default-directory project-root)
            (cl-letf (((symbol-function 'magent-project-root)
                       (lambda (&optional directory no-fallback)
                         (ignore directory no-fallback)
                         project-root))
                      ((symbol-function 'magent-log) #'ignore)
                      ((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'completing-read)
                       (lambda (_prompt collection &rest _args)
                         (should (member "project-skill" collection))
                         "project-skill")))
              (call-interactively #'magent-describe-skill)))
          (with-current-buffer "*Magent Skill: project-skill*"
            (should (string-match-p "Project-only helper" (buffer-string)))))
      (when (get-buffer "*Magent Skill: project-skill*")
        (kill-buffer "*Magent Skill: project-skill*"))
      (delete-directory project-root t))))

;; ──────────────────────────────────────────────────────────────────────
;;; Codex-like runtime skeleton tests
;; ──────────────────────────────────────────────────────────────────────

(ert-deftest magent-test-session-truncates-model-visible-tool-results ()
  "Test oversized tool results are truncated before session prompt reuse."
  (require 'magent-session)
  (let ((magent-session-directory (make-temp-file "magent-spill-test-" t))
        (magent-tool-result-model-max-length 80)
        (magent-tool-result-model-preview-length 40)
        (session (magent-session-create))
        (payload (make-string 200 ?x)))
    (unwind-protect
        (progn
          (magent-test--record-session-entry session 'user "Run tool")
          (magent-test--record-tool-entry
           session "call-1" "emacs_eval" '(:sexp "(big)")
           (magent-test-tool-result payload))
          (let* ((tool-msg (cadr (magent-test--session-transcript session)))
                 (result (plist-get (magent-test--transcript-content tool-msg) :result))
                 (prompt (magent-test--provider-context session))
                 (prompt-tool (cdr (cadr prompt))))
            (should (string-prefix-p (make-string 40 ?x) result))
            (should (string-match-p "Tool result truncated" result))
            (should (string-match-p
                     "Full tool result available as result-" result))
            (should-not (equal result payload))
            (should (equal (plist-get prompt-tool :result) result))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-spilled-tool-output-is-session-scoped-and-paged ()
  "Full oversized output is private to its session and retrievable by page."
  (require 'magent-session)
  (require 'magent-tools)
  (let* ((magent-session-directory (make-temp-file "magent-spill-page-" t))
         (magent-session--current-scope 'global)
         (magent-tool-result-model-max-length 30)
         (magent-tool-result-model-preview-length 20)
         (magent-tool-output-spill-page-characters 10000)
         (session (magent-session-create :id "spill_session.1"))
         (other (magent-session-create :id "other-session"))
         (payload (concat "first\n" (make-string 120 ?z) "\nlast\n"))
         result-id page denied spill-file read-file-page-budget)
    (unwind-protect
        (progn
          (magent-test--record-session-entry session 'user "Run large tool")
          (magent-test--record-tool-entry
           session "call-spill" "bash" '(:command "large")
           (magent-test-tool-result payload))
          (let* ((thread (magent-session-thread-ledger session))
                 (turn (car (magent-thread-turns thread)))
                 (item (cl-find-if
                        (lambda (candidate)
                          (eq (magent-thread-item-type candidate) 'tool))
                        (magent-thread-turn-items turn)))
                 (spill (plist-get (magent-thread-item-metadata item) :spill)))
            (setq result-id (plist-get spill :result-id)
                  spill-file (magent-tool-output-spill-file
                              'global "spill_session.1" result-id)))
          (should (string-prefix-p "result-" result-id))
          (should (= (logand (file-modes spill-file) #o777) #o600))
          (let ((magent-tool-result-model-max-length 1000)
                (magent-tools--request-context
                 (magent-request-context-create
                  :scope 'global :session session)))
            (magent-tools--read-tool-output
             (lambda (value)
               (setq page (magent-test-tool-output value)
                     read-file-page-budget
                     magent-tools--read-file-page-max-characters))
             result-id 1 500))
          (should (= read-file-page-budget
                     magent-tools--read-file-page-max-characters))
          (should (string-match-p (regexp-quote payload) page))
          (let ((magent-tools--request-context
                 (magent-request-context-create
                  :scope 'global :session other)))
            (magent-tools--read-tool-output
             (lambda (value) (setq denied (magent-test-tool-output value)))
             result-id))
          (should (string-match-p "tool_result_not_found" denied)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-spilled-tool-output-keys-include-exact-scope ()
  "Equal session ids in different scopes cannot read or clean each other."
  (require 'magent-tools)
  (let* ((magent-session-directory (make-temp-file "magent-spill-scope-" t))
         (magent-tool-result-model-max-length 20)
         (magent-tool-result-model-preview-length 10)
         (scope-a "/tmp/magent-project-a")
         (scope-b "/tmp/magent-project-b")
         (thread-a (magent-thread-create
                    :id "thread-a" :session-id "shared" :scope scope-a))
         (thread-b (magent-thread-create
                    :id "thread-b" :session-id "shared" :scope scope-b))
         (turn-a (magent-thread-create-turn thread-a "a"))
         (turn-b (magent-thread-create-turn thread-b "b"))
         (item-a (magent-thread-record-tool-result
                  thread-a (magent-thread-turn-id turn-a) "call-a" "bash" nil
                  (magent-test-tool-result (make-string 80 ?a))))
         (item-b (magent-thread-record-tool-result
                  thread-b (magent-thread-turn-id turn-b) "call-b" "bash" nil
                  (magent-test-tool-result (make-string 80 ?b))))
         (id-a (plist-get
                (plist-get (magent-thread-item-metadata item-a) :spill)
                :result-id))
         (id-b (plist-get
                (plist-get (magent-thread-item-metadata item-b) :spill)
                :result-id)))
    (unwind-protect
        (progn
          (should (file-regular-p
                   (magent-tool-output-spill-file scope-a "shared" id-a)))
          (should (file-regular-p
                   (magent-tool-output-spill-file scope-b "shared" id-b)))
          (should-error
           (magent-tool-output-spill-file scope-b "shared" id-a))
          (magent-tool-output-spill-cleanup scope-a "shared")
          (should (file-regular-p
                   (magent-tool-output-spill-file scope-b "shared" id-b))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-spilled-single-line-output-uses-character-cursors ()
  "A long line can be reconstructed through character continuation."
  (require 'magent-tools)
  (let* ((magent-session-directory (make-temp-file "magent-spill-char-" t))
         (magent-tool-result-model-max-length 120)
         (magent-tool-result-model-preview-length 40)
         (magent-tool-output-spill-page-characters 25)
         (session (magent-session-create :id "char-session"))
         (thread (magent-session-thread-ledger session))
         (turn (magent-thread-create-turn thread "long line"))
         (payload (make-string 250 ?q))
         (item (magent-thread-record-tool-result
                thread (magent-thread-turn-id turn) "char-call" "bash" nil
                (magent-test-tool-result payload) nil 'global))
         (result-id (plist-get
                     (plist-get (magent-thread-item-metadata item) :spill)
                     :result-id))
         (start 1)
         (rebuilt ""))
    (unwind-protect
        (let ((magent-tool-result-model-max-length 1000)
              (magent-tools--request-context
               (magent-request-context-create
                :scope 'global :session session)))
          (while (<= start (length payload))
            (let (page)
              (magent-tools--read-tool-output
               (lambda (value) (setq page (magent-test-tool-output value)))
               result-id start 25)
              (should (string-match
                       "next_start_character=[0-9]+]\n\\|has_more=false]\n"
                       page))
              (let* ((magent-tool-result-model-max-length 10)
                     (projected
                      (magent-thread-project-tool-result-for-model
                       (magent-tool-result-create
                        :name "read_tool_output"
                        :status 'completed :success t :output page)
                       thread 'global)))
                (should (equal (magent-tool-result-output projected) page))
                (should-not (plist-get
                             (magent-tool-result-metadata projected) :spill)))
              (setq rebuilt
                    (concat rebuilt
                            (substring page (1+ (string-match "\n" page)))))
              (setq start (+ start 25))))
          (should (equal rebuilt payload)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-spill-write-failure-keeps-bounded-tool-result ()
  "Spill I/O errors do not change tool status or escape the ledger boundary."
  (let* ((magent-tool-result-model-max-length 20)
         (magent-tool-result-model-preview-length 10)
         (thread (magent-thread-create :id "spill-failure" :scope 'global))
         (turn (magent-thread-create-turn thread "run"))
         logs
         item)
    (cl-letf (((symbol-function 'magent-tool-output-spill-put)
               (lambda (&rest _args) (error "disk full")))
              ((symbol-function 'magent-log)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) logs))))
      (setq item
            (magent-thread-record-tool-result
             thread (magent-thread-turn-id turn) "spill-call" "bash" nil
             (magent-test-tool-result (make-string 100 ?x)))))
    (should (eq (magent-thread-item-status item) 'completed))
    (should (plist-get (magent-thread-item-metadata item) :spill-error))
    (should (string-match-p
             "Full tool result unavailable: spill storage failed"
             (magent-thread-item-output item)))
    (should (string-match-p "disk full" (car logs)))))

(ert-deftest magent-test-session-keeps-failure-header-outside-body-budget ()
  "Test failure status and diagnostic tail survive a small body preview."
  (require 'magent-session)
  (let* ((magent-tool-result-model-max-length 8)
         (magent-tool-result-model-preview-length 8)
         (magent-tool-output-spill-session-max-bytes 0)
         (thread (magent-thread-create :id "thread-truncated-failure"))
         (turn (magent-thread-create-turn thread "Run failing tool"))
         (result (magent-tool-result-create
                  :status 'failed
                  :success nil
                  :exit-code 23
                  :output "ab0123456789uvwxyz"))
         (item (magent-thread-record-tool-result
                thread (magent-thread-turn-id turn) "call-23" "bash" nil
                result))
         (visible (magent-thread-item-output item)))
    (should (string-prefix-p
             "[Tool result: status=failed; exit-code=23]\nab\n\n"
             visible))
    (should (string-match-p
             "original 18 characters; kept first 2 and last 6; omitted 10"
             visible))
    (should (string-suffix-p "uvwxyz" visible))
    (should-not (string-match-p "0123456789" visible))
    (should (equal "ab0123456789uvwxyz"
                   (magent-tool-result-output result)))))

(ert-deftest magent-test-thread-ledger-turn-and-item-state-machine ()
  "Test explicit thread/turn/item state transitions."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-1"))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'tool
                :id "call-1"
                :call-id "call-1"
                :name "grep"
                :input '(:pattern "hello"))))
    (should (eq (magent-thread-status thread) 'active))
    (should (eq (magent-thread-turn-status turn) 'in-progress))
    (should (eq (magent-thread-item-status item) 'in-progress))
    (magent-thread-complete-item thread item :output "match")
    (should (eq (magent-thread-item-status item) 'completed))
    (should (equal (magent-thread-item-output item) "match"))
    (magent-thread-complete-turn thread (magent-thread-turn-id turn))
    (should (eq (magent-thread-turn-status turn) 'completed))
    (should (eq (magent-thread-status thread) 'idle))))

(ert-deftest magent-test-thread-journal-start-events-are-immutable ()
  "Test early journal events do not grow later item output."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-immutable"))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'tool
                :id "call-1"
                :call-id "call-1"
                :name "emacs_eval"
                :input '(:sexp "(big)")))
         (started-event (cl-find 'item-started
                                 (magent-thread-journal thread)
                                 :key #'magent-thread-event-type)))
    (magent-thread-complete-item thread item :output (make-string 200 ?x))
    (let* ((payload (magent-thread-event-payload started-event))
           (started-item (magent-thread--event-payload-item payload)))
      (should (magent-thread-item-p started-item))
      (should-not (magent-thread-item-output started-item)))
    (let* ((alist (magent-thread-event-to-alist started-event))
           (item-alist (cdr (assq 'item (cdr (assq 'payload alist))))))
      (should-not (cdr (assq 'output item-alist))))))

(ert-deftest magent-test-thread-ledger-replays-journal-from-snapshot ()
  "Test snapshot plus journal replay materializes latest state."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-replay"))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'message
                :role 'assistant
                :content "working"))
         (snapshot (magent-thread-snapshot-to-alist thread)))
    (magent-thread-complete-item thread item :content "done")
    (magent-thread-complete-turn thread (magent-thread-turn-id turn))
    (let* ((events (mapcar #'magent-thread-event-to-alist
                           (cl-remove-if
                            (lambda (event)
                              (<= (magent-thread-event-seq event)
                                  (cdr (assq 'last-event-seq snapshot))))
                            (magent-thread-journal thread))))
           (loaded (magent-thread-replay
                    snapshot
                    (mapcar #'magent-thread-event-from-alist events)))
           (loaded-turn (car (magent-thread-turns loaded)))
           (loaded-item (car (magent-thread-turn-items loaded-turn))))
      (should (eq (magent-thread-status loaded) 'idle))
      (should (eq (magent-thread-turn-status loaded-turn) 'completed))
      (should (eq (magent-thread-item-status loaded-item) 'completed))
      (should (equal (magent-thread-item-content loaded-item) "done")))))

(ert-deftest magent-test-thread-content-append-journals-only-the-increment ()
  "Streaming content is journaled as one small increment per chunk."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-append"))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'message
                :role 'assistant)))
    (magent-thread-append-item-content thread item "alpha")
    (magent-thread-append-item-content thread item "beta")
    (should (equal (magent-thread-item-content item) "alphabeta"))
    (let ((events (cl-remove-if-not
                   (lambda (event)
                     (eq (magent-thread-event-type event)
                         'item-content-appended))
                   (magent-thread-journal thread))))
      (should (= (length events) 2))
      (dolist (event events)
        (should (equal (magent-thread-event-thread-id event) "thread-append"))
        (should (equal (magent-thread-event-turn-id event)
                       (magent-thread-turn-id turn)))
        (should (equal (magent-thread-event-item-id event)
                       (magent-thread-item-id item))))
      ;; The payload carries the increment, never the accumulated text, so a
      ;; persisted event stays proportional to the appended chunk.
      (let ((event (car events)))
        (should (equal (magent-thread-event-to-alist event)
                       `((seq . ,(magent-thread-event-seq event))
                         (type . "item-content-appended")
                         (thread-id . "thread-append")
                         (turn-id . ,(magent-thread-turn-id turn))
                         (item-id . ,(magent-thread-item-id item))
                         (payload . ((content . "alpha")))
                         (created-at . ,(magent-thread-event-created-at
                                         event)))))))))

(ert-deftest magent-test-thread-content-append-replays-from-snapshot ()
  "Snapshot plus appended-chunk events rebuild the same content."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-append-replay"))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'message
                :role 'assistant)))
    (magent-thread-append-item-content thread item "one ")
    (let ((snapshot (magent-thread-snapshot-to-alist thread))
          (persisted-seq (magent-thread-last-event-seq thread)))
      (magent-thread-append-item-content thread item "two ")
      (magent-thread-append-item-content thread item "three")
      (let* ((tail (cl-remove-if
                    (lambda (event)
                      (<= (magent-thread-event-seq event) persisted-seq))
                    (magent-thread-journal thread)))
             (loaded (magent-thread-replay
                      snapshot
                      (mapcar #'magent-thread-event-from-alist
                              (mapcar #'magent-thread-event-to-alist tail))))
             (loaded-item (car (magent-thread-turn-items
                                (car (magent-thread-turns loaded))))))
        (should (equal (magent-thread-item-content loaded-item)
                       "one two three"))))))

(ert-deftest magent-test-thread-journal-tail-tracks-last-event ()
  "The journal tail cursor stays on the last cons so appends stay O(1)."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-tail"))
         (turn (magent-thread-create-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'message
                :role 'assistant)))
    (dotimes (_ 50)
      (magent-thread-append-item-content thread item "x"))
    (let ((journal (magent-thread-journal thread)))
      (should (eq (magent-thread-journal-tail thread) (last journal)))
      (should (= (length journal) (magent-thread-last-event-seq thread)))))
  (let ((thread (magent-thread-create :id "thread-tail-reset")))
    (magent-thread--journal-reset thread)
    (should-not (magent-thread-journal thread))
    (should-not (magent-thread-journal-tail thread))))

(ert-deftest magent-test-thread-content-append-event-validation-fails-closed ()
  "Malformed content-append events are rejected instead of losing text."
  (require 'magent-ledger)
  (let ((base '((seq . 1)
                (type . "item-content-appended")
                (thread-id . "thread-validate")
                (turn-id . "turn-1")
                (item-id . "item-1")
                (created-at . 1.0))))
    (should-error (magent-thread-event-from-alist
                   (cons '(payload . ((content . ""))) base)))
    (should-error (magent-thread-event-from-alist
                   (cons '(payload . ((content . 5))) base)))
    (should-error (magent-thread-event-from-alist
                   (cons '(payload) base)))
    (should-error (magent-thread-event-from-alist
                   (cons '(payload . ((content . "ok") (extra . 1))) base)))
    (should-error (magent-thread-event-from-alist
                   (cons '(payload . ((content . "ok"))) (cons '(seq . 2) base))))
    (should (magent-thread-event-p
             (magent-thread-event-from-alist
              (cons '(payload . ((content . "ok"))) base))))))

(ert-deftest magent-test-session-save-load-preserves-thread-snapshot-and-journal ()
  "Test session persistence stores and restores ledger snapshot plus journal."
  (require 'magent-session)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "hello")
            (magent-test--record-tool-entry
             session "call-1" "grep" '(:pattern "hello")
             (magent-test-tool-result "match"))
            (magent-test--record-session-entry session 'assistant "done")
            (magent-test--save-current-session))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session))
                 (thread (magent-session-thread loaded-session))
                 (turn (car (magent-thread-turns thread)))
                 (tool (cl-find 'tool (magent-thread-turn-items turn)
                                :key #'magent-thread-item-type)))
            (should thread)
            (should (magent-thread-journal thread))
            (should (eq (magent-thread-turn-status turn) 'completed))
            (should (equal (magent-thread-item-call-id tool) "call-1"))
            (should (eq (magent-thread-item-status tool) 'completed))
            (should (equal (magent-thread-item-output tool) "match"))
            (should (equal (mapcar #'magent-test--transcript-role
                                   (magent-test--session-transcript loaded-session))
                           '(user tool assistant)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-log-torn-tail-is-repaired ()
  "An interrupted append is dropped and repaired instead of corrupting the log."
  (let* ((directory (make-temp-file "magent-log-torn-" t))
         (magent-session-directory directory)
         (id "torn-log")
         (file (expand-file-name (concat id ".json") directory))
         (log (expand-file-name (concat id ".jsonl") directory))
         (thread (magent-thread-create :id id :session-id id :scope 'global))
         lines)
    (unwind-protect
        (progn
          (magent-test--write-json-file
           file (magent-test--current-session-json-data id))
          (magent-thread-queue-turn thread "hello")
          ;; Two complete events plus a fragment that a crash left behind.
          (setq lines (mapcar #'magent-session--event-line
                              (magent-thread-journal thread)))
          (with-temp-file log
            (let ((coding-system-for-write 'utf-8-unix))
              (insert (mapconcat #'identity lines "\n") "\n"
                      "{\"seq\":9,\"type\":\"item-star")))
          (magent-test--write-empty-session-snapshot directory id)
          (let ((loaded (magent-session-read-file file)))
            (should loaded)
            (should (equal (magent-session-id (plist-get loaded :session)) id)))
          ;; The torn fragment is gone, so the log stays parseable.
          (let ((text (with-temp-buffer (insert-file-contents log) (buffer-string))))
            (should (string-suffix-p "\n" text))
            (should-not (string-match-p "item-star" text))
            (should (= (length (split-string text "\n" t)) (length lines)))))
      (delete-directory directory t))))

(ert-deftest magent-test-session-log-corrupt-middle-line-fails-closed ()
  "A malformed log line that is not the final fragment refuses to load."
  (let* ((directory (make-temp-file "magent-log-corrupt-" t))
         (magent-session-directory directory)
         (id "corrupt-log")
         (file (expand-file-name (concat id ".json") directory))
         (log (expand-file-name (concat id ".jsonl") directory))
         (thread (magent-thread-create :id id :session-id id :scope 'global)))
    (unwind-protect
        (progn
          (magent-test--write-json-file
           file (magent-test--current-session-json-data id))
          (magent-thread-queue-turn thread "hello")
          (let ((lines (mapcar #'magent-session--event-line
                               (magent-thread-journal thread))))
            (with-temp-file log
              (let ((coding-system-for-write 'utf-8-unix))
                ;; Truncated field in the middle, followed by a good event.
                (insert (car lines) "\n{\"seq\":7,\"nope\":1}\n"
                        (car lines) "\n"))))
          (magent-test--write-empty-session-snapshot directory id)
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (should-not (magent-session-read-file file))))
      (delete-directory directory t))))

(ert-deftest magent-test-session-v6-migration-preserves-ledger ()
  "A schema-6 session migrates to the split layout without changing values."
  (let* ((directory (make-temp-file "magent-migrate-" t))
         (magent-session-directory directory)
         (id "legacy-v6")
         (file (expand-file-name (concat id ".json") directory))
         (thread (magent-thread-create :id id :session-id id :scope 'global))
         (turn (magent-thread-queue-turn thread "hello"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'message
                :role 'assistant)))
    (unwind-protect
        (progn
          (magent-thread-append-item-content thread item "legacy text")
          (magent-thread-complete-item thread item)
          (magent-thread-complete-turn thread (magent-thread-turn-id turn))
          (let ((v6 `((id . ,id)
                      (schema-version . 6)
                      (scope . "global")
                      (snapshot . ,(magent-thread-snapshot-to-alist thread))
                      (journal . ,(vconcat
                                   (mapcar #'magent-thread-event-to-alist
                                           (magent-thread-journal thread))))
                      (agent-jobs . [])
                      (approval-overrides . []))))
            (magent-test--write-json-file file v6))
          (let* ((loaded (magent-session-read-file file))
                 (restored (magent-session-thread-ledger
                            (plist-get loaded :session)))
                 (restored-turn (car (magent-thread-turns restored)))
                 (restored-item (car (magent-thread-turn-items restored-turn))))
            (should (equal (magent-thread-item-content restored-item)
                           "legacy text"))
            (should (eq (magent-thread-item-status restored-item) 'completed))
            (should (eq (magent-thread-turn-status restored-turn) 'completed)))
          ;; Inline journal is gone; the split files and version are in place.
          (let ((header (with-temp-buffer
                          (insert-file-contents file)
                          (json-parse-buffer :object-type 'alist
                                             :array-type 'array
                                             :null-object nil
                                             :false-object :json-false))))
            (should (equal (cdr (assq 'schema-version header))
                           magent-session-schema-version))
            (should-not (assq 'journal header))
            (should-not (assq 'snapshot header)))
          (should (file-exists-p (expand-file-name (concat id ".jsonl") directory)))
          (should (file-exists-p (expand-file-name (concat id ".snapshot") directory)))
          ;; Idempotent: a second load must not rewrite anything.
          (let ((before (file-attribute-modification-time
                         (file-attributes file))))
            (should (magent-session-read-file file))
            (should (equal before (file-attribute-modification-time
                                   (file-attributes file))))))
      (delete-directory directory t))))

(ert-deftest magent-test-thread-metadata-dedupes-keeping-first-value ()
  "Merged tool metadata carries one entry per key, the reader-visible one."
  (require 'magent-ledger)
  (let* ((thread (magent-thread-create :id "thread-meta"))
         (turn (magent-thread-create-turn thread "run"))
         (result (magent-tool-result-create
                  :status 'completed
                  :output "ok"
                  :metadata '(:source "tool-result")))
         (item (magent-thread-record-tool-result
                thread (magent-thread-turn-id turn) "call-1" "bash" nil result
                '(:source "caller"))))
    (let ((metadata (magent-thread-item-metadata item)))
      (should (= (cl-count :source metadata) 1))
      (should (equal (plist-get metadata :source) "tool-result")))))

(ert-deftest magent-test-session-atomic-write-preserves-old-file-on-rename-error ()
  "Test a failed atomic replacement leaves the previous session readable."
  (require 'magent-session)
  (let* ((directory (make-temp-file "magent-session-atomic-" t))
         (file (expand-file-name "session.json" directory)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "{\"old\":true}"))
          (cl-letf (((symbol-function 'rename-file)
                     (lambda (&rest _args) (error "rename failed"))))
            (should-error
             (magent-session--write-json-atomic file '((new . t)))))
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "{\"old\":true}"))
          (should-not
           (directory-files directory nil "\\`\\.magent-session-")))
      (delete-directory directory t))))

(ert-deftest magent-test-session-save-bounds-persisted-journal-tail ()
  "Test compaction keeps only the configured recent journal tail on disk."
  (require 'magent-session)
  (let* ((magent-session-directory (make-temp-file "magent-journal-tail-" t))
         (magent-session-log-max-events 3)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (dotimes (index 8)
              (magent-test--record-session-entry
               session 'user (format "message-%d" index)))
            (should (> (length (magent-thread-journal
                                (magent-session-thread-ledger session)))
                       magent-session-log-max-events))
            (magent-test--save-current-session))
          (let* ((file (car (magent-test--session-files
                             magent-session-directory)))
                 (scope-dir (file-name-directory file))
                 (id (file-name-sans-extension
                      (file-name-nondirectory file)))
                 (header (with-temp-buffer
                           (insert-file-contents file)
                           (json-parse-buffer :object-type 'alist
                                              :array-type 'array
                                              :null-object nil
                                              :false-object :json-false)))
                 (loaded (magent-session-read-file file)))
            ;; The header never carries bulk ledger state any more.
            (should-not (assq 'snapshot header))
            (should-not (assq 'journal header))
            (should (file-exists-p
                     (expand-file-name (concat id ".snapshot") scope-dir)))
            (should (= (length (magent-test--session-log-lines
                                scope-dir id))
                       magent-session-log-max-events))
            (should (= (length (magent-test--session-transcript
                                (plist-get loaded :session)))
                       8))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-tool-orchestrator-denies-file-rule ()
  "Test tool orchestrator preserves Magent file-rule denial behavior."
  (require 'magent-tool-orchestrator)
  (require 'gptel)
  (let* ((permission (magent-permission-defaults))
         (tool (gptel-make-tool
                :name "write_file"
                :description "write"
                :args (list '(:name "path" :type string)
                            '(:name "content" :type string))
                :function (lambda (_path _content) "ok")
                :async nil))
         result ran)
    (magent-tool-orchestrator-handle-tool-calls
     (magent-tool-orchestrator-create
      :permission permission
      :run-tool-function
      (lambda (tool-spec cb arg-values _resource-identity)
        (setq ran t)
        (funcall cb (apply (gptel-tool-function tool-spec) arg-values)))
      :file-arg-index-function (lambda (_args-spec) 0)
      :args-to-plist-function (lambda (_args-spec arg-values) arg-values)
      :summarize-function (lambda (arg-values _args-spec) (car arg-values)))
     (list (list tool (list ".env" "SECRET=1")
                 (lambda (value) (setq result value)))))
    (should-not ran)
    (should (string-match-p "access denied" result))))

(ert-deftest magent-test-tool-orchestrator-freezes-approved-canonical-path ()
  "Approval and execution share one canonical path despite symlink changes."
  (require 'magent-tool-orchestrator)
  (let* ((root (make-temp-file "magent-tool-identity-" t))
         (target-a (expand-file-name "a" root))
         (target-b (expand-file-name "b" root))
         (link (expand-file-name "current" root))
         (context (magent-request-context-create
                   :scope root :project-root root
                   :session (magent-session-create)))
         (tool (gptel-make-tool
                :name "write_file"
                :args (list '(:name "path" :type string)
                            '(:name "content" :type string))
                :function #'ignore
                :async t))
         approval-callback
         approval-request
         executed-path)
    (unwind-protect
        (progn
          (make-directory target-a)
          (make-directory target-b)
          (make-symbolic-link target-a link)
          (cl-letf (((symbol-function 'magent-approval-request)
                     (lambda (request callback)
                       (setq approval-request request
                             approval-callback callback)
                       "approval-1")))
            (magent-tool-orchestrator-handle-tool-calls
             (magent-tool-orchestrator-create
              :permission '((write . ask))
              :request-context context
              :run-tool-function
              (lambda (_tool callback arg-values _resource-identity)
                (setq executed-path (car arg-values))
                (funcall callback (magent-test-tool-result "ok")))
              :file-arg-index-function (lambda (_args-spec) 0)
              :args-to-plist-function
              (lambda (_args-spec arg-values)
                (list :path (car arg-values)
                      :content (cadr arg-values)))
              :summarize-function
              (lambda (arg-values _args-spec) (car arg-values)))
             (list (list tool (list "current/file.txt" "data") nil))))
          (let ((approved-path
                 (plist-get (plist-get approval-request :args) :path)))
            (delete-file link)
            (make-symbolic-link target-b link)
            (funcall approval-callback 'allow-once)
            (should (equal executed-path approved-path))
            (should (equal executed-path
                           (file-truename
                            (expand-file-name "file.txt" target-a))))))
      (delete-directory root t))))

(ert-deftest magent-test-tool-queue-rejects-changed-canonical-identity ()
  "A queued file tool fails when its frozen target becomes a symlink."
  (require 'magent-agent-loop)
  (let* ((project (make-temp-file "magent-identity-project-" t))
         (outside (make-temp-file "magent-identity-outside-"))
         (context (magent-request-context-create
                   :scope project :project-root project
                   :session (magent-session-create)))
         (loop (magent-agent-loop-create :request-context context))
         (queue (magent-agent-loop-tool-queue loop))
         (tool (gptel-make-tool
                :name "write_file"
                :args (list '(:name "path" :type string)
                            '(:name "content" :type string))
                :function #'magent-tools--write-file
                :async t))
         result)
    (unwind-protect
        (progn
          (with-temp-file outside (insert "before"))
          ;; Hold the actual executor busy so orchestration freezes and queues
          ;; the resource before the filesystem identity changes.
          (setf (magent-agent-loop-tool-queue-busy queue) t)
          (magent-tool-orchestrator-handle-tool-calls
           (magent-agent-loop-create-orchestrator
            loop
            '((write . (("new" . allow) (* . deny))))
            context)
           (list (list tool (list "new" "after")
                       (lambda (value) (setq result value)))))
          (should (= (length (magent-agent-loop-tool-queue-items queue)) 1))
          (make-symbolic-link outside (expand-file-name "new" project))
          (setf (magent-agent-loop-tool-queue-busy queue) nil)
          (magent-agent-loop-tool-queue-run queue)
          (should
           (equal result
                  (concat
                   "[Tool result: status=failed; exit-code=unavailable]\n"
                   "Error: resource identity changed after permission evaluation")))
          (should-not (string-match-p "#s(magent-tool-result" result))
          (should (equal (with-temp-buffer
                           (insert-file-contents outside)
                           (buffer-string))
                         "before")))
      (delete-directory project t)
      (delete-file outside))))

(ert-deftest magent-test-tool-orchestrator-canonicalization-fails-closed ()
  "Unresolved variables and canonicalization errors are denied before run."
  (require 'magent-tool-orchestrator)
  (let* ((project (make-temp-file "magent-canonical-project-" t))
         (loop-link (expand-file-name "loop" project))
         (context (magent-request-context-create
                   :scope project :project-root project
                   :session (magent-session-create)))
         (tool (gptel-make-tool
                :name "read_file"
                :args (list '(:name "path" :type string))
                :function #'ignore
                :async nil))
         (variable "MAGENT_TEST_UNRESOLVED_RESOURCE_9182")
         ran
         results)
    (unwind-protect
        (progn
          (setenv variable nil)
          (make-symbolic-link "loop" loop-link)
          (dolist (path (list (format "$%s/file" variable) "loop/file"))
            (magent-tool-orchestrator-handle-tool-calls
             (magent-tool-orchestrator-create
              :permission '((read . allow))
              :request-context context
              :run-tool-function (lambda (&rest _args) (setq ran t))
              :file-arg-index-function (lambda (_args-spec) 0))
             (list (list tool (list path)
                         (lambda (value) (push value results))))))
          (should-not ran)
          (should (= (length results) 2))
          (should (cl-every
                   (lambda (result)
                     (string-match-p "invalid or unstable resource path"
                                     result))
                   results)))
      (setenv variable nil)
      (delete-directory project t))))

(ert-deftest magent-test-session-save-load-sanitizes-ledger-items ()
  "Test canonical ledger items persist with JSON-safe values."
  (require 'magent-protocol)
  (require 'magent-ledger)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "Run tool")
            (let ((thread (magent-session-thread-ledger session))
                  (turn-id (magent-thread-turn-id
                            (magent-thread-active-turn
                             (magent-session-thread-ledger session)))))
              (magent-thread-record-tool-result
               thread
               turn-id
               "call-1"
               'emacs_eval
               '(:tool emacs_eval :values [emacs_eval nil])
               (magent-test-tool-result "ok")
               '(:provider gptel :tool emacs_eval)))
            (magent-test--save-current-session))
          (let* ((files (magent-test--session-files magent-session-directory))
                 (loaded (magent-session-read-file (car files)))
                 (loaded-session (plist-get loaded :session))
                 (item (cl-find 'tool
                                (magent-thread-all-items
                                 (magent-session-thread-ledger loaded-session))
                                :key #'magent-thread-item-type)))
            (should (equal (cdr (assq 'tool (magent-thread-item-input item)))
                           "emacs_eval"))
            (should (equal (cdr (assq 'values (magent-thread-item-input item)))
                           ["emacs_eval" nil]))
            (should (equal (magent-thread-item-name item) "emacs_eval"))
            (should (equal (magent-thread-item-output item) "ok"))
            (should (equal (cdr (assq 'provider (magent-thread-item-metadata item)))
                           "gptel"))
            (should (equal (cdr (assq 'tool (magent-thread-item-metadata item)))
                           "emacs_eval"))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-save-load-sanitizes-agent-job-transcript-and-metadata ()
  "Test child-agent job persistence sanitizes transcript and metadata."
  (require 'magent-agent-job)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
    (unwind-protect
        (progn
          (magent-session-activate 'global)
          (let ((session (magent-session-get)))
            (magent-test--record-session-entry session 'user "spawn child")
            (magent-session-add-agent-job
             session
             (magent-agent-job-create
              :id "agent-1"
              :parent-session-id "parent"
              :agent-name "explore"
              :task-name "scan"
              :status 'completed
              :prompt "inspect files"
              :created-at 100.0
              :updated-at 120.0
              :transcript '(((role . assistant)
                             (content . (:tool emacs_eval :values [emacs_eval nil]))))
              :result 'ok
              :error nil
              :metadata '((permission-profile . (agent bash emacs_eval))
                          (model . gpt-4o-mini)))))
          (magent-test--save-current-session))
      (let* ((files (magent-test--session-files magent-session-directory))
             (loaded (magent-session-read-file (car files)))
             (loaded-session (plist-get loaded :session))
             (job (magent-session-agent-job loaded-session "agent-1")))
        (should (equal (magent-agent-job-result job) "ok"))
        (let ((entry (car (magent-agent-job-transcript job))))
          (should (equal (cdr (assq 'role entry)) "assistant"))
          (let ((content (cdr (assq 'content entry))))
            (should (equal (cdr (assq 'tool content)) "emacs_eval"))
            (should (equal (cdr (assq 'values content))
                           ["emacs_eval" nil]))))
        (let ((metadata (magent-agent-job-metadata job)))
          (should (equal (cdr (assq 'permission-profile metadata))
                         ["agent" "bash" "emacs_eval"]))
          (should (equal (cdr (assq 'model metadata))
                         "gpt-4o-mini")))))
    (delete-directory magent-session-directory t)))

(ert-deftest magent-test-session-read-file-decodes-snapshot-once ()
  "A full session load reuses the validated decoded snapshot."
  (let* ((directory (make-temp-file "magent-session-decode-" t))
         (file (expand-file-name "single-decode.json" directory))
         (original-decoder
          (symbol-function 'magent-thread-snapshot-from-alist))
         (decode-count 0))
    (unwind-protect
        (progn
          (magent-test--write-json-file
           file (magent-test--current-session-json-data "single-decode"))
          (magent-test--write-empty-session-snapshot directory "single-decode")
          (cl-letf (((symbol-function 'magent-thread-snapshot-from-alist)
                     (lambda (snapshot)
                       (cl-incf decode-count)
                       (funcall original-decoder snapshot))))
            (should (magent-session-read-file file)))
          (should (= decode-count 1)))
      (delete-directory directory t))))

(ert-deftest magent-test-session-explicit-save-does-not-use-ambient-state ()
  "Explicit and deferred saves retain the captured session/scope pair."
  (let* ((target (magent-session-create :id "target"))
         (ambient (magent-session-create :id "ambient"))
         (magent--current-session ambient)
         (magent-session--current-scope 'global)
         (magent-session--pending-saves nil)
         (magent-session--save-timer nil)
         scheduled saved)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat fn)
                 (setq scheduled fn)
                 'save-timer))
              ((symbol-function 'magent-session-save-for-session)
               (lambda (session scope)
                 (setq saved (list session scope)))))
      (magent-session-save-deferred-for-session
       target "/tmp/explicit-project" 0.1)
      (funcall scheduled)
      (should (eq (car saved) target))
      (should (equal (cadr saved) "/tmp/explicit-project"))
      (should (eq magent--current-session ambient))
      (should (eq magent-session--current-scope 'global)))))

(ert-deftest magent-test-session-deferred-saves-coalesce-per-session-and-scope ()
  "One timer saves each captured session/scope pair without postponement."
  (let* ((first (magent-session-create :id "first"))
         (second (magent-session-create :id "second"))
         (magent-session--pending-saves nil)
         (magent-session--save-timer nil)
         scheduled
         (timer-count 0)
         saved)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (delay repeat fn)
                 (should (= delay magent-session-save-idle-delay))
                 (should-not repeat)
                 (cl-incf timer-count)
                 (setq scheduled fn)
                 'save-timer))
              ((symbol-function 'magent-session-save-for-session)
               (lambda (session scope)
                 (setq saved (append saved (list (list session scope)))))))
      (magent-session-save-deferred-for-session first "/a")
      (magent-session-save-deferred-for-session first "/a")
      (magent-session-save-deferred-for-session second "/b")
      (should (= timer-count 1))
      (should (= (length magent-session--pending-saves) 2))
      (funcall scheduled)
      (should (equal saved (list (list first "/a")
                                 (list second "/b"))))
      (should-not magent-session--pending-saves)
      (should-not magent-session--save-timer))))

(ert-deftest magent-test-session-deferred-save-failure-isolates-sessions ()
  "A failed save keeps prior files intact and still saves other sessions."
  (let* ((magent-session-directory (make-temp-file "magent-save-failure-" t))
         (magent-session--pending-saves nil)
         (magent-session--save-timer nil)
         (first (magent-test--session-with-transcript
                 "first" '((user "First") (assistant "Original"))))
         (second (magent-test--session-with-transcript
                  "second" '((user "Second") (assistant "Other session"))))
         (append-events (symbol-function 'magent-session--append-events-to-log))
         scheduled warnings)
    (unwind-protect
        (let* ((file (magent-session-save-for-session first 'global))
               (log (magent-session--log-filepath file))
               (before (with-temp-buffer
                         (insert-file-contents file)
                         (buffer-string)))
               (before-log (with-temp-buffer
                             (insert-file-contents log)
                             (buffer-string))))
          (magent-test--record-session-entry first 'user "New unsaved request")
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_delay _repeat callback)
                       (setq scheduled callback)
                       'save-timer))
                    ((symbol-function 'magent-session--append-events-to-log)
                     (lambda (path events)
                       (if (equal path log)
                           (signal 'file-error '("Simulated append failure"))
                         (funcall append-events path events))))
                    ((symbol-function 'magent-log)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) warnings))))
            (magent-session-save-deferred-for-session first 'global)
            (magent-session-save-deferred-for-session second 'global)
            (funcall scheduled))
          (should (equal before (with-temp-buffer
                                  (insert-file-contents file)
                                  (buffer-string))))
          (should (equal before-log (with-temp-buffer
                                      (insert-file-contents log)
                                      (buffer-string))))
          (should (cl-some (lambda (text)
                             (string-match-p "Simulated append failure" text))
                           warnings))
          (should (= (length (magent-test--session-files magent-session-directory)) 2))
          (should-not (directory-files-recursively
                       magent-session-directory "\\.json\\.tmp\\'"))
          ;; A subsequent update can still schedule and persist the failed session.
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_delay _repeat callback)
                       (setq scheduled callback)
                       'save-timer)))
            (magent-session-save-deferred-for-session first 'global)
            (funcall scheduled))
          (let* ((loaded (plist-get (magent-session-read-file file) :session))
                 (thread (magent-session-thread-ledger loaded)))
            (should (= (length (magent-thread-turns thread)) 2))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-clear-deletes-inline-image-media ()
  "Clearing a session removes its stored images and leaves other sessions alone."
  (let* ((magent-session-directory (make-temp-file "magent-media-clear-" t))
         (session (magent-session-create :id "media-one"))
         (other (magent-session-create :id "media-two"))
         (block (magent-session-media-store
                 'global "media-one" "image/png"
                 (magent-test--tiny-png-bytes)))
         (other-block (magent-session-media-store
                       'global "media-two" "image/png"
                       (magent-test--tiny-png-bytes))))
    (unwind-protect
        (progn
          (dolist (entry (list (cons session block) (cons other other-block)))
            (let* ((target (car entry))
                   (image (cdr entry))
                   (thread (magent-session-thread-ledger target))
                   (turn (magent-thread-create-turn thread "look")))
              (magent-thread-record-user-message-if-needed
               thread (magent-thread-turn-id turn) "look" nil
               (list :content-blocks (vector image)))))
          (should (magent-session-media-file 'global "media-one" block))
          (magent-session-clear session 'global)
          (should-not (magent-session-media-file 'global "media-one" block))
          ;; Another session's images are untouched.
          (should (magent-session-media-file 'global "media-two" other-block)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-clear-removes-only-its-deferred-save ()
  "Clearing one session cannot discard another session's pending save."
  (let* ((magent-session-directory (make-temp-file "magent-save-clear-" t))
         (magent-session--pending-saves nil)
         (magent-session--save-timer nil)
         (first (magent-session-create :id "first"))
         (second (magent-session-create :id "second"))
         scheduled saved)
    (unwind-protect
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (_delay _repeat callback)
                     (setq scheduled callback)
                     'save-timer))
                  ((symbol-function 'magent-session-save-for-session)
                   (lambda (session scope) (push (list session scope) saved))))
          (magent-session-save-deferred-for-session first 'global)
          (magent-session-save-deferred-for-session second 'global)
          (magent-session-clear first 'global)
          (should magent-session--save-timer)
          (funcall scheduled)
          (should (equal saved (list (list second 'global)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-install-reconciles-and-persists-restart-state ()
  "Installing persisted work terminalizes non-durable turns, items, and jobs."
  (let* ((magent-session-directory (make-temp-file "magent-recovery-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (session (magent-session-create :id "recovery"))
         (thread (magent-session-thread-ledger session))
         (turn (magent-thread-create-turn thread "running"))
         (item (magent-thread-start-item
                thread (magent-thread-turn-id turn) 'reasoning
                :content "partial"))
         (queued (magent-thread-queue-turn thread "queued"))
         (job (magent-agent-job-create
               :id "child" :status 'waiting :prompt "work")))
    (unwind-protect
        (progn
          (magent-thread-record-user-message-if-needed
           thread (magent-thread-turn-id turn) "running")
          (magent-session-add-agent-job session job)
          (magent-session-save-for-session session 'global)
          (let* ((file (car (magent-test--session-files
                             magent-session-directory)))
                 (loaded (magent-session-read-file file))
                 (restored (plist-get loaded :session)))
            (magent-session-install 'global restored)
            (let* ((restored-thread (magent-session-thread restored))
                   (restored-turn
                    (magent-thread-find-turn
                     restored-thread (magent-thread-turn-id turn)))
                   (restored-item
                    (cl-find (magent-thread-item-id item)
                             (magent-thread-turn-items restored-turn)
                             :key #'magent-thread-item-id :test #'equal))
                   (restored-queued
                    (magent-thread-find-turn
                     restored-thread (magent-thread-turn-id queued)))
                   (restored-job
                    (magent-session-agent-job restored "child")))
              (should (eq (magent-thread-status restored-thread) 'idle))
              (should (eq (magent-thread-turn-status restored-turn)
                          'interrupted))
              (should (eq (magent-thread-item-status restored-item)
                          'cancelled))
              (should (eq (magent-thread-turn-status restored-queued)
                          'dropped))
              (should (eq (magent-agent-job-status restored-job) 'cancelled))
              (should (string-match-p
                       "Emacs restart" (magent-agent-job-error restored-job))))
            ;; Recovery is atomically persisted, so a fresh read is terminal.
            (let* ((again (plist-get (magent-session-read-file file) :session))
                   (again-turn (car (magent-thread-turns
                                     (magent-session-thread again)))))
              (should (memq (magent-thread-turn-status again-turn)
                            '(interrupted dropped)))
              (should (eq (magent-agent-job-status
                           (magent-session-agent-job again "child"))
                          'cancelled)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-continue-action-reuses-interrupted-work-and-child-results ()
  "Inspect progress without sampling, then submit explicit continued work."
  (require 'magent-action-controls)
  (let* ((magent-session-directory (make-temp-file "magent-continue-" t))
         (magent-action--registry nil)
         (magent-action--active-invocations (make-hash-table :test #'eq))
         (session (magent-session-create :id "interrupted-work"))
         (runtime (magent-runtime-session-create
                   :id "interrupted-work" :scope 'global :magent-session session))
         (thread (magent-session-thread-ledger session))
         (turn (magent-thread-create-turn thread "Fix the parser"))
         (turn-id (magent-thread-turn-id turn))
         submitted status-text)
    (unwind-protect
        (progn
          (magent-action-controls-register)
          (magent-thread-record-tool-result
           thread turn-id "spawn-1" "spawn_agent" nil
           (magent-test-tool-result "{\"job\":{\"id\":\"legacy-child\"}}"))
          (magent-thread-start-item thread turn-id 'tool :name "bash" :id "shell-1"
                                    :input '(:command "make test"))
          (dolist (job (list
                        (magent-agent-job-create :id "legacy-child" :status 'completed)
                        (magent-agent-job-create :id "unobserved-child" :status 'running
                                                :metadata `((parent-turn-id . ,turn-id)))
                        (magent-agent-job-create :id "unrelated-child" :status 'completed)))
            (magent-session-add-agent-job session job))
          (magent-session-reconcile-after-restart session)
          (cl-letf (((symbol-function 'magent-runtime-session-available-tool-names)
                     (lambda (_) '(wait_agent)))
                    ((symbol-function 'magent-runtime-submit)
                     (lambda (_runtime prompt &rest arguments)
                       (setq submitted (cons prompt arguments))
                       (funcall (plist-get arguments :on-complete)
                                'completed (magent-execution-result-completed "done"))
                       "continue-submission")))
            (magent-action-invoke
             "continue" runtime :argument "status"
             :on-complete
             (lambda (_status result)
               (setq status-text (magent-execution-result-content-string result))))
            (should-not submitted)
            (should (string-match-p "spawn_agent (spawn-1): completed" status-text))
            (should (string-match-p (regexp-quote "bash (shell-1) [make test]: verify outcome")
                                    status-text))
            (should (string-match-p "legacy-child: completed" status-text))
            (should (string-match-p "unobserved-child: cancelled" status-text))
            (should-not (string-match-p "unrelated-child" status-text))
            (magent-action-invoke "continue" runtime))
          (should (string-match-p "Fix the parser" (car submitted)))
          (should (string-match-p "legacy-child: completed" (car submitted)))
          (should (equal (plist-get (cdr submitted) :tools) '(wait_agent)))
          (let* ((metadata (plist-get (cdr submitted) :turn-metadata))
                 (next (magent-thread-create-turn thread "Resume" nil metadata))
                 (id (magent-thread-turn-id next)))
            (should (equal (plist-get metadata :continued-from) turn-id))
            (magent-thread-interrupt-turn thread id "Interrupted again")
            (should (equal (mapcar #'magent-thread-turn-id
                                   (magent-session-continuation-turns session))
                            (list turn-id id)))
            (let ((last (magent-thread-create-turn thread "Completed later")))
              (magent-thread-complete-turn thread (magent-thread-turn-id last)))
            (should-not (magent-session-continuation-turns session))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-schema-version-requires-exact-current-format ()
  "Unversioned and non-current session schemas fail clearly."
  (let* ((directory (make-temp-file "magent-schema-" t))
         (magent-session-directory directory)
         (unversioned (expand-file-name "unversioned.json" directory))
         (future (expand-file-name "future.json" directory))
         logs)
    (unwind-protect
        (progn
          (with-temp-file unversioned
            (insert (json-encode
                     (assq-delete-all
                      'schema-version
                      (magent-test--current-session-json-data
                       "unversioned")))))
          (with-temp-file future
            (insert (json-encode
                     (magent-test--current-session-json-data
                      "future" (1+ magent-session-schema-version)))))
          (cl-letf (((symbol-function 'magent-log)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) logs))))
            (should-not (magent-session-read-file unversioned))
            (should-not (magent-session-read-file future)))
          (should (cl-some (lambda (line)
                             (string-match-p
                              "Unsupported session schema version" line))
                           logs)))
      (delete-directory directory t))))

(ert-deftest magent-test-session-schema-rejects-redundant-messages-field ()
  "Current session files reject a second persisted conversation projection."
  (let* ((directory (make-temp-file "magent-schema-fields-" t))
         (magent-session-directory directory)
         (file (expand-file-name "redundant.json" directory))
         (data (append (magent-test--current-session-json-data "redundant")
                       '((messages . [])))))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (json-encode data)))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (should-not (magent-session-read-file file))))
      (delete-directory directory t))))

(ert-deftest magent-test-ledger-rejects-flat-journal-payload ()
  "Journal replay accepts only the current nested event payload schema."
  (let* ((thread (magent-thread-create :id "thread" :session-id "session"))
         (_turn (magent-thread-queue-turn thread "hello"))
         (event (magent-thread-event-to-alist
                 (car (magent-thread-journal thread)))))
    (setcdr (assq 'payload event) '((input . "hello")))
    (should-error (magent-thread-event-from-alist event))))

(ert-deftest magent-test-doctor-zero-timeout-disables-local-deadline ()
  "A zero probe timeout runs without installing a local timeout."
  (require 'magent-action-builtin-doctor)
  (let* ((called nil)
         (probe (magent-doctor-probe-create
                 :id "zero"
                 :timeout 0
                 :collector (lambda (_context _state)
                              (setq called t)
                              '((ok . t)))))
         (state (magent-doctor-state-create :deadline nil)))
    (cl-letf (((symbol-function 'magent-action-progress) #'ignore))
      (let ((result (magent-doctor--run-probe probe nil state)))
        (should called)
        (should (equal (cdr (assq 'status result)) "completed"))))))

(ert-deftest magent-test-doctor-project-probe-does-not-freeze-process-timeout ()
  "The project probe leaves subprocess timeout policy to its collector."
  (require 'magent-action-builtin-doctor)
  (let ((probe (gethash "project" magent-doctor--registry)))
    (should probe)
    (should (= (magent-doctor-probe-timeout probe) 0))))

(ert-deftest magent-test-doctor-process-rejects-remote-directory ()
  "Doctor process probes fail closed instead of running through TRAMP."
  (require 'magent-action-builtin-doctor)
  (let ((state (magent-doctor-state-create
                :project-root "/ssh:test.invalid:/srv/project/")))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _args)
                 (ert-fail "Doctor started a remote process"))))
      (should-error
       (magent-doctor-run-process state "true" nil)
       :type 'error))))

(ert-deftest magent-test-permission-child-intersection-preserves-resource-rules ()
  "Child permission intersections keep both profiles' resource rules."
  (require 'magent-tools)
  (let* ((root (make-temp-file "magent-permission-root-" t))
         (other-root (make-temp-file "magent-other-root-" t))
         (parent '((edit . ((".magent/plan/*.md" . allow)
                            ("*.env" . deny)
                            (* . deny)))
                   (bash . deny)
                   (* . allow)))
         (child '((edit . ((".magent/plan/*.md" . allow)
                           (* . deny)))
                  (* . allow)))
         (context (magent-request-context-create
                   :project-root root
                   :permission-profile parent))
         (agent (magent-agent-info-create
                 :name "child"
                 :permission child))
         (effective (magent-tools--effective-child-permission context agent))
         (inside (expand-file-name ".magent/plan/work.md" root))
         (outside (expand-file-name ".magent/plan/work.md" other-root)))
    (unwind-protect
        (progn
          (should (magent-permission-intersection-p effective))
          (should (eq (magent-permission-resolve
                       effective 'edit inside root)
                      'allow))
          (should (eq (magent-permission-resolve
                       effective 'edit (expand-file-name ".env" root) root)
                      'deny))
          (should (eq (magent-permission-resolve
                       effective 'edit outside root)
                      'deny))
          (should (eq (magent-permission-resolve effective 'bash) 'deny)))
      (delete-directory root t)
      (delete-directory other-root t))))

(ert-deftest magent-test-tools-filter-explicit-permission-profile ()
  "Explicit effective permission profiles drive tool exposure."
  (require 'magent-tools)
  (let* ((magent-enable-tools magent-permission-keys)
         (profile (magent-permission-intersect
                   '((edit . (("src/*.el" . allow) (* . deny)))
                     (bash . deny)
                     (* . allow))
                   '((* . allow))))
         (tools (magent-tools-get-gptel-tools-for-permission profile :all))
         (names (mapcar #'gptel-tool-name tools)))
    (should (member "edit_file" names))
    (should-not (member "bash" names))))

(ert-deftest magent-test-tools-hide-empty-resource-permission-intersection ()
  "Do not expose a tool when intersected resource allowlists are disjoint."
  (require 'magent-tools)
  (let* ((magent-enable-tools magent-permission-keys)
         (disjoint
          (magent-permission-intersect
           '((edit . (("src/*.el" . allow) (* . deny))))
           '((edit . (("docs/*.md" . allow) (* . deny))))))
         (overlapping
          (magent-permission-intersect
           '((edit . (("src/*.el" . allow) (* . deny))))
           '((edit . (("src/**" . ask) (* . deny))))))
         (disjoint-names
          (mapcar #'gptel-tool-name
                  (magent-tools-get-gptel-tools-for-permission disjoint :all)))
         (overlapping-names
          (mapcar #'gptel-tool-name
                  (magent-tools-get-gptel-tools-for-permission
                   overlapping :all))))
    (should-not (magent-permission-tool-available-p disjoint 'edit))
    (should-not (member "edit_file" disjoint-names))
    (should (magent-permission-tool-available-p overlapping 'edit))
    (should (member "edit_file" overlapping-names))))

(ert-deftest magent-test-tools-expose-nontrivial-resource-glob-intersection ()
  "Exposure has no witness-heuristic false negative for overlapping globs."
  (require 'magent-tools)
  (let* ((magent-enable-tools magent-permission-keys)
         (permission
          (magent-permission-intersect
           '((edit . (("src/*a.el" . allow) (* . deny))))
           '((edit . (("src/a*.el" . allow) (* . deny))))))
         (names
          (mapcar #'gptel-tool-name
                  (magent-tools-get-gptel-tools-for-permission
                   permission :all))))
    (should (eq (magent-permission-resolve
                 permission 'edit "src/aa.el")
                'allow))
    (should (magent-permission-tool-available-p permission 'edit))
    (should (member "edit_file" names))))

(ert-deftest magent-test-tool-orchestrator-session-allow-cannot-override-deny ()
  "A session allow only resolves asks and never relaxes resource denies."
  (require 'magent-tool-orchestrator)
  (let* ((root (make-temp-file "magent-permission-root-" t))
         (session (magent-session-create))
         (context (magent-request-context-create
                   :scope root
                   :project-root root
                   :session session
                   :approval-session session))
         (tool (gptel-make-tool
                :name "write_file"
                :args (list '(:name "path" :type string)
                            '(:name "content" :type string))
                :function (lambda (&rest _args) "ok")
                :async nil))
         (permission '((write . (("*.env" . deny) (* . ask)))))
         results
         ran)
    (unwind-protect
        (progn
          (magent-permission-set-session-override 'write 'allow session)
          (dolist (path (list ".env" (expand-file-name ".env" root)))
            (magent-tool-orchestrator-handle-tool-calls
             (magent-tool-orchestrator-create
              :permission permission
              :request-context context
              :run-tool-function (lambda (&rest _args) (setq ran t))
              :file-arg-index-function (lambda (_args-spec) 0))
             (list (list tool (list path "SECRET=1")
                         (lambda (value) (push value results))))))
          (should-not ran)
          (should (= (length results) 2))
          (should (cl-every (lambda (result)
                              (string-match-p "access denied" result))
                            results)))
      (delete-directory root t))))

(ert-deftest magent-test-tool-orchestrator-canonical-project-resource ()
  "Absolute and relative project paths resolve against the same policy rule."
  (require 'magent-tool-orchestrator)
  (let* ((root (make-temp-file "magent-permission-root-" t))
         (context (magent-request-context-create
                   :scope root :project-root root))
         (tool (gptel-make-tool
                :name "edit_file"
                :args (list '(:name "path" :type string))
                :function #'identity
                :async nil))
         (permission '((edit . ((".magent/plan/*.md" . allow)
                                (* . deny)))))
         (ran nil))
    (unwind-protect
        (dolist (path (list ".magent/plan/work.md"
                            (expand-file-name ".magent/plan/work.md" root)))
          (magent-tool-orchestrator-handle-tool-calls
           (magent-tool-orchestrator-create
            :permission permission
            :request-context context
            :run-tool-function
            (lambda (_tool cb args _resource-identity)
              (push (car args) ran)
              (funcall cb (magent-test-tool-result "ok")))
            :file-arg-index-function (lambda (_args-spec) 0))
           (list (list tool (list path) #'ignore))))
      (delete-directory root t))
    (should (= (length ran) 2))))

(ert-deftest magent-test-canonical-resource-resolves-symlink-ancestors ()
  "Canonical resource identity follows symlink ancestors before policy checks."
  (require 'magent-tools)
  (let* ((root (make-temp-file "magent-resource-root-" t))
         (outside (make-temp-file "magent-resource-outside-" t))
         (link-parent (expand-file-name ".magent" root))
         (link (expand-file-name "plan" link-parent))
         (permission '((edit . ((".magent/plan/*.md" . allow)
                                (* . deny))))))
    (unwind-protect
        (progn
          (make-directory link-parent t)
          (make-symbolic-link outside link)
          (let ((resource (magent-tools-canonical-resource-path
                           ".magent/plan/work.md" root)))
            (should (string-prefix-p
                     (file-name-as-directory (file-truename outside))
                                     resource))
            (should (eq (magent-permission-resolve
                         permission 'edit resource root)
                        'deny))))
      (delete-directory root t)
      (delete-directory outside t))))

(ert-deftest magent-test-tools-edit-file-rejects-empty-old-text ()
  "edit_file rejects empty old_text without modifying the file."
  (require 'magent-tools)
  (let ((file (make-temp-file "magent-edit-empty-"))
        result)
    (unwind-protect
        (progn
          (with-temp-file file (insert "unchanged"))
          (magent-tools--edit-file
           (lambda (value)
             (setq result (magent-test-tool-output value)))
           file "" "replacement" (magent-tools--file-revision file))
          (should (string-match-p "non-empty" result))
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "unchanged")))
      (delete-file file))))

(ert-deftest magent-test-tools-grep-single-file-and-global-limit ()
  "grep accepts one file and applies its result limit globally."
  (require 'magent-tools)
  (skip-unless (executable-find magent-grep-program))
  (let* ((root (make-temp-file "magent-grep-root-" t))
         (single (expand-file-name "single.txt" root))
         (other (expand-file-name "other.txt" root))
         (magent-grep-max-matches 2)
         single-result
         global-result)
    (unwind-protect
        (progn
          (with-temp-file single
            (insert "needle one\nneedle two\nneedle three\n"))
          (with-temp-file other
            (insert "needle four\nneedle five\nneedle six\n"))
          (magent-tools--grep
           (lambda (value) (setq single-result value)) "needle" single t)
          (let ((deadline (+ (float-time) 5)))
            (while (and (null single-result) (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (should (magent-tool-result-success-p single-result))
          (should (equal (plist-get
                          (magent-tool-result-metadata single-result)
                          :backend)
                         "ripgrep"))
          (let* ((output (magent-tool-result-output-string single-result))
                 (revisions (plist-get
                             (magent-tool-result-metadata single-result)
                             :revisions)))
            (should (string-match-p "needle" output))
            (should (string-prefix-p "[file revisions]\n" output))
            (should (= (length revisions) 1))
            (should (string-match-p
                     (regexp-quote (magent-tools--file-revision single))
                     output)))
          (magent-tools--grep
           (lambda (value) (setq global-result value)) "needle" root t)
          (let ((deadline (+ (float-time) 5)))
            (while (and (null global-result) (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (should (magent-tool-result-success-p global-result))
          (should (plist-get (magent-tool-result-metadata global-result)
                             :truncated))
          (let ((output (magent-tool-result-output-string global-result))
                (count 0)
                (start 0))
            (while (string-match "needle" output start)
              (setq count (1+ count)
                    start (match-end 0)))
            (should (= count 2))))
      (delete-directory root t))))

(ert-deftest magent-test-tools-grep-backend-selection-is-ordered ()
  "Search backend selection prefers ripgrep and falls back only to git."
  (require 'magent-tools)
  (let (available calls)
    (cl-letf (((symbol-function 'magent-tools--project-executable)
               (lambda (program _directory)
                 (push program calls)
                 (and (member program available) (concat "/bin/" program)))))
      (setq available (list magent-grep-program "git")
            calls nil)
      (should (equal (magent-tools--grep-backend "/tmp/")
                     `(:name ripgrep :program ,(concat "/bin/"
                                                       magent-grep-program))))
      (should (equal (nreverse calls) (list magent-grep-program)))
      (setq available '("git")
            calls nil)
      (should (equal (magent-tools--grep-backend "/tmp/")
                     '(:name git-grep :program "/bin/git")))
      (should (equal (nreverse calls) (list magent-grep-program "git")))
      (setq available nil
            calls nil)
      (should-error (magent-tools--grep-backend "/tmp/") :type 'error)
      (should (equal (nreverse calls) (list magent-grep-program "git"))))))

(ert-deftest magent-test-tools-grep-does-not-fall-back-to-basic-grep ()
  "Missing ripgrep and Git fail before any project process starts."
  (require 'magent-tools)
  (let ((root (make-temp-file "magent-no-grep-backend-" t))
        started
        result)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-tools--project-executable)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'magent-tools--start-project-process)
                   (lambda (&rest _args) (setq started t))))
          (let ((magent-tools--request-context
                 (magent-request-context-create
                  :scope root :project-root root)))
            (magent-tools--grep (lambda (value) (setq result value))
                                "needle" "." t))
          (should-not started)
          (should-not (magent-tool-result-success-p result))
          (should (string-match-p
                   "tried .* and git"
                   (magent-tool-result-output-string result))))
      (delete-directory root t))))

(ert-deftest magent-test-tools-git-grep-command-is-self-contained ()
  "The git fallback works inside or outside a Git worktree."
  (require 'magent-tools)
  (let ((command
         (magent-tools--grep-command
          '(:name git-grep :program "/usr/bin/git")
          "pattern" "." nil)))
    (should (equal (car command) "/usr/bin/git"))
    (dolist (argument '("--no-pager" "grep" "--no-index"
                        "--exclude-standard" "-I" "-n" "-z"
                        "--no-color" "--extended-regexp" "--ignore-case"
                        "-e" "pattern" "--" "."))
      (should (member argument command)))))

(ert-deftest magent-test-tools-git-grep-fallback-honors-ignore-files ()
  "git fallback searches untracked files and honors ignores outside a repo."
  (require 'magent-tools)
  (let ((git-program (executable-find "git")))
    (skip-unless git-program)
    (let* ((root (make-temp-file "magent-git-grep-root-" t))
           (file (expand-file-name "untracked.txt" root))
           (ignored (expand-file-name "ignored.txt" root))
           (original-resolver
            (symbol-function 'magent-tools--project-executable))
           result)
      (unwind-protect
          (progn
            (with-temp-file file (insert "fallback needle\n"))
            (with-temp-file ignored (insert "ignored needle\n"))
            (with-temp-file (expand-file-name ".gitignore" root)
              (insert "ignored.txt\n"))
            (cl-letf (((symbol-function 'magent-tools--project-executable)
                       (lambda (program directory)
                         (if (equal program magent-grep-program)
                             nil
                           (funcall original-resolver program directory)))))
              (magent-tools--grep
               (lambda (value) (setq result value)) "needle" root t)
              (let ((deadline (+ (float-time) 5)))
                (while (and (null result) (< (float-time) deadline))
                  (accept-process-output nil 0.05))))
            (should (magent-tool-result-success-p result))
            (should (equal (plist-get (magent-tool-result-metadata result)
                                      :backend)
                           "git-grep"))
            (should (string-match-p "untracked.txt:1:fallback needle"
                                    (magent-tool-result-output-string result)))
            (should-not (string-match-p
                         "ignored needle"
                         (magent-tool-result-output-string result))))
        (delete-directory root t)))))

(ert-deftest magent-test-tools-grep-revision-parser-stops-before-match-text ()
  "NUL-delimited grep parsing ignores colon-number-colon in matched text."
  (require 'magent-tools)
  (let* ((root (make-temp-file "magent-grep-revision-" t))
         (file (expand-file-name "sample.txt" root))
         (raw (concat "sample.txt" (string 0) "1:value:12:tail"))
         revisions)
    (unwind-protect
        (progn
          (with-temp-file file (insert "value:12:tail\n"))
          (setq revisions (magent-tools--grep-revisions raw root))
          (should (equal (mapcar #'car revisions) '("sample.txt")))
          (should (equal (cdar revisions)
                         (magent-tools--file-revision file)))
          (should (equal (magent-tools--grep-display-output raw)
                         "sample.txt:1:value:12:tail")))
      (delete-directory root t))))

(ert-deftest magent-test-tools-git-grep-parser-preserves-colons ()
  "git grep parsing keeps colons in both filenames and matching text."
  (require 'magent-tools)
  (let* ((root (make-temp-file "magent-git-grep-revision-" t))
         (file (expand-file-name "sample:12.txt" root))
         (raw (concat "sample:12.txt" (string 0) "1" (string 0)
                      "value:34:tail"))
         revisions)
    (unwind-protect
        (progn
          (with-temp-file file (insert "value:34:tail\n"))
          (setq revisions
                (magent-tools--grep-revisions raw root 'git-grep))
          (should (equal (mapcar #'car revisions) '("sample:12.txt")))
          (should (equal (cdar revisions)
                         (magent-tools--file-revision file)))
          (should (equal (magent-tools--grep-display-output raw 'git-grep)
                         "sample:12.txt:1:value:34:tail")))
      (delete-directory root t))))

(ert-deftest magent-test-tools-glob-double-star-keeps-prefix ()
  "A ** glob searches recursively without discarding its path prefix."
  (require 'magent-tools)
  (let* ((root (make-temp-file "magent-glob-root-" t))
         (src (expand-file-name "src" root))
         (nested (expand-file-name "nested" src))
         (test-dir (expand-file-name "test" root))
         result)
    (unwind-protect
        (progn
          (make-directory nested t)
          (make-directory test-dir t)
          (dolist (file (list (expand-file-name "one.el" src)
                              (expand-file-name "two.el" nested)
                              (expand-file-name "outside.el" test-dir)
                              (expand-file-name "root.el" root)))
            (with-temp-file file (insert "")))
          (magent-tools--glob
           (lambda (value) (setq result value)) "src/**/*.el" root)
          (let ((deadline (+ (float-time) 2)))
            (while (and (null result) (< (float-time) deadline))
              (sit-for 0.01)))
          (should (magent-tool-result-success-p result))
          (let ((output (magent-test-tool-output result)))
            (should (string-match-p (regexp-quote "src/one.el") output))
            (should (string-match-p
                     (regexp-quote "src/nested/two.el") output))
            (should-not
             (string-match-p (regexp-quote "test/outside.el") output))
            (should-not (string-match-p (regexp-quote "root.el") output))))
      (delete-directory root t))))

(ert-deftest magent-test-tools-glob-enforces-result-limit ()
  "Glob stops at its result limit and reports structured truncation metadata."
  (require 'magent-tools)
  (let* ((root (make-temp-file "magent-glob-limit-" t))
         (magent-glob-max-results 2)
         (magent-glob-max-files-scanned 100)
         (magent-glob-batch-size 1)
         result)
    (unwind-protect
        (progn
          (dotimes (index 4)
            (with-temp-file
                (expand-file-name (format "file-%d.el" index) root)))
          (magent-tools--glob
           (lambda (value) (setq result value)) "*.el" root)
          (let ((deadline (+ (float-time) 2)))
            (while (and (null result) (< (float-time) deadline))
              (sit-for 0.01)))
          (should (magent-tool-result-success-p result))
          (should (plist-get (magent-tool-result-metadata result)
                             :truncated))
          (should (equal (plist-get (magent-tool-result-metadata result)
                                    :reason)
                         "result limit reached"))
          (should (= (plist-get (magent-tool-result-metadata result)
                                :matched)
                     2)))
      (delete-directory root t))))

(ert-deftest magent-test-audit-strict-redaction-and-private-modes ()
  "Audit persistence omits arbitrary free text and enforces private modes."
  (require 'magent-audit)
  (let* ((directory (make-temp-file "magent-audit-private-" t))
         (magent-audit (expand-file-name "audit.jsonl" directory))
         (magent-audit--pending-writes nil)
         (magent-audit--flush-timer nil)
         (magent-session--current-scope 'global)
         (magent--current-session (magent-session-create))
         (file (magent-audit--file-path))
         (secret "alice:hunter2")
         (result-secret "#<closure ((password . winter-is-coming))>"))
    (unwind-protect
        (progn
          (set-file-modes directory #o755)
          (with-temp-file file)
          (set-file-modes file #o644)
          (magent-audit-record
           'tool-call-end
           :tool-name "bash"
           :args (list :command
                       (format "curl -u %s https://example.invalid" secret))
           :result result-secret)
          (magent-audit--flush-pending)
          (let* ((raw (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string))))
            (should-not (string-match-p (regexp-quote secret) raw))
            (should-not (string-match-p (regexp-quote result-secret) raw))
            (should-not (string-match-p "winter-is-coming" raw))
            (should (string-match-p "command_length" raw))
            (should (string-match-p "result_length" raw))
            (should (= (logand (file-modes directory) #o777) #o700))
            (should (= (logand (file-modes file) #o777) #o600))))
      (magent-audit--flush-pending)
      (delete-directory directory t))))

(ert-deftest magent-test-agent-loop-activity-resets-request-timeout ()
  "Each nonterminal provider event restarts the inactivity timeout."
  (require 'magent-agent-loop)
  (let ((magent-request-timeout 5)
        (timer-count 0)
        cancelled
        sampled-request)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args)
                 (setq timer-count (1+ timer-count))
                 (list :timer timer-count fn args)))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (push timer cancelled))))
      (let* ((request (magent-sampling-request-create
                       :prompt '((prompt . "hello"))))
             (loop (magent-agent-loop-create
                    :request request
                    :sampler (lambda (sample-request)
                               (setq sampled-request sample-request)
                               'provider-handle))))
        (magent-agent-loop-start loop)
        (let ((initial (magent-agent-loop-request-timeout-timer loop)))
          (funcall (magent-sampling-request-callback sampled-request)
                   (magent-sampling-text-delta-event "progress"))
          (let ((reset (magent-agent-loop-request-timeout-timer loop)))
            (should (member initial cancelled))
            (should-not (equal initial reset))
            (funcall (magent-sampling-request-callback sampled-request)
                     (magent-sampling-completed-event "done"))
            (should (member reset cancelled))
            (should-not (magent-agent-loop-request-timeout-timer loop))))))))

(ert-deftest magent-test-agent-file-canonical-roundtrip-preserves-policy ()
  "Custom agent save/load preserves canonical fields and permission rules."
  (require 'magent-agent-file)
  (let* ((magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized t)
         (directory (make-temp-file "magent-agent-canonical-" t))
         (permission '((* . deny)
                       (read . allow)
                       (write . (("*.env.example" . allow)
                                 ("*.env" . deny)
                                 ("*" . ask)))))
         (agent (magent-agent-info-create
                 :name "canonical"
                 :description "Review: #safe"
                 :mode 'subagent
                 :color "#aabbcc"
                 :backend "Specific Provider"
                 :model 'model-x
                 :permission permission
                 :prompt "Review carefully.")))
    (unwind-protect
        (let* ((file (magent-agent-file-save agent directory))
               (loaded (magent-agent-file-load file)))
          (should loaded)
          (should (equal (magent-agent-info-description loaded)
                         "Review: #safe"))
          (should (equal (magent-agent-info-color loaded) "#aabbcc"))
          (should (eq (magent-agent-info-model loaded) 'model-x))
          (should (equal (magent-agent-info-backend loaded) "Specific Provider"))
          (should (equal (magent-agent-info-permission loaded) permission)))
      (delete-directory directory t))))

(ert-deftest magent-test-agent-file-simple-roundtrip-preserves-yaml-scalars ()
  "Canonical scalar-only agent files decode JSON-compatible YAML quoting."
  (require 'magent-agent-file)
  (let* ((magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized t)
         (directory (make-temp-file "magent-agent-scalar-" t))
         (description "Say \"hi\", use C:\\tmp\nthen continue")
         (agent (magent-agent-info-create
                 :name "scalar"
                 :description description
                 :mode 'primary
                 :prompt "Keep the prompt.")))
    (unwind-protect
        (let ((loaded
               (magent-agent-file-load
                (magent-agent-file-save agent directory))))
          (should loaded)
          (should (equal (magent-agent-info-description loaded) description))
          (should (equal (string-trim (magent-agent-info-prompt loaded))
                         "Keep the prompt.")))
      (delete-directory directory t))))

(ert-deftest magent-test-skill-capability-loading-preserves-directory-precedence ()
  "Embedded capability metadata follows the same later-directory wins rule."
  (require 'magent-capability)
  (let* ((root (make-temp-file "magent-skill-order-" t))
         (first (expand-file-name "z-first" root))
         (second (expand-file-name "a-second" root))
         (magent-skill-directories (list first second))
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (make-directory first)
          (make-directory second)
          (with-temp-file (expand-file-name "SKILL.md" first)
            (insert "---\nname: ordered\ndescription: First skill\ntype: instruction\ncapability: true\ntitle: First Title\nprompt-keywords: [first-only]\n---\nFirst body."))
          (with-temp-file (expand-file-name "SKILL.md" second)
            (insert "---\nname: ordered\ndescription: Second skill\ntype: instruction\ncapability: true\ntitle: Second Title\nprompt-keywords: [second-only]\n---\nSecond body."))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (magent-skills-load-all (list first second))
            (magent-capability-load-skill-capabilities (list first second)))
          (should (string-match-p
                   "Second body" (magent-skill-prompt
                                  (magent-skills-get "ordered"))))
          (let ((capability (magent-capability-get "ordered")))
            (should (equal (magent-capability-title capability)
                           "Second Title"))
            (should (equal (magent-capability-prompt-keywords capability)
                           '("second-only")))))
      (delete-directory root t))))

(ert-deftest magent-test-agent-file-rejects-ambiguous-or-malformed-permissions ()
  "Explicit malformed and alias-duplicate permissions fail closed."
  (require 'magent-agent-file)
  (should-error
   (magent-agent-file--parse-permissions
    '(:read "allow" :read_file "deny")))
  (should-error
   (magent-agent-file--parse-permissions '(:bash "sometimes")))
  (let* ((magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized t)
         (file (make-temp-file "magent-agent-invalid-" nil ".md")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "---\nmode: primary\npermissions:\n  bash: sometimes\n---\nNo tools."))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (should-not (magent-agent-file-load file)))
          (should (= (hash-table-count magent-agent-registry--agents) 0)))
      (delete-file file))))

(ert-deftest magent-test-agent-file-rejects-retired-tools-field ()
  "Custom agents reject the retired tools field instead of ignoring it."
  (require 'magent-agent-file)
  (let* ((magent-agent-registry--agents (make-hash-table :test #'equal))
         (file (make-temp-file "magent-agent-retired-tools-" nil ".md")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "---\nmode: primary\ntools: [read_file, grep]\n---\n"))
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (should-not (magent-agent-file-load file))))
      (delete-file file))))

(ert-deftest magent-test-agent-info-symbol-model-overrides-gptel-model ()
  "A scalar model selects a model on the default gptel backend."
  (let* ((gptel--known-backends nil)
         (gptel-backend (gptel-make-openai "test" :key "key"
                                          :models '(default-model custom-model)))
         (gptel-model 'default-model)
         (agent (magent-agent-info-create :name "model" :mode 'primary
                                          :model 'custom-model))
         (route (magent-agent-resolve-model-route agent)))
    (should (eq gptel-backend (magent-model-route-backend route)))
    (should (eq 'custom-model (magent-model-route-model route)))))

(ert-deftest magent-test-project-tool-skill-is-rejected-without-loading-code ()
  "Project tool skills fail closed and never load companion Elisp."
  (require 'magent-skills)
  (let* ((root (file-truename (make-temp-file "magent-skill-project-" t)))
         (directory (expand-file-name ".magent/skills/trust-test" root))
         (file (expand-file-name "SKILL.md" directory))
         (companion (expand-file-name "trust-test.el" directory))
         (magent-skills--registry nil)
         loaded)
    (unwind-protect
        (progn
          (make-directory directory t)
          (with-temp-file file
            (insert "---\nname: trust-test\ntype: tool\n---\nTool docs."))
          (with-temp-file companion (insert "; project companion\n"))
          (cl-letf (((symbol-function 'load-file)
                     (lambda (_file) (setq loaded t)))
                    ((symbol-function 'magent-log) #'ignore))
            (should-not (magent-skills-load-file file))
            (should-not loaded)
            (should-not (magent-skills-get "trust-test"))))
      (delete-directory root t))))

(ert-deftest magent-test-project-symlink-definitions-retain-overlay-ownership ()
  "Symlinked project agent, skill, and capability entries unload by scope."
  (require 'magent-agent-file)
  (require 'magent-skills)
  (require 'magent-capability)
  (let* ((root (file-truename (make-temp-file "magent-overlay-link-" t)))
         (outside (make-temp-file "magent-overlay-source-" t))
         (agent-dir (expand-file-name ".magent/agent" root))
         (skill-dir (expand-file-name ".magent/skills/link-skill" root))
         (cap-dir (expand-file-name ".magent/skills" root))
         (agent-source (expand-file-name "link-agent.md" outside))
         (skill-source (expand-file-name "SKILL.md" outside))
         (cap-source (expand-file-name "activations.json" outside))
         (agent-link (expand-file-name "link-agent.md" agent-dir))
         (skill-link (expand-file-name "SKILL.md" skill-dir))
         (cap-link (expand-file-name "activations.json" cap-dir))
         (magent-agent-registry--agents (make-hash-table :test #'equal))
         (magent-agent-registry--initialized t)
         (magent-skills--registry nil)
         (magent-capability--registry nil))
    (unwind-protect
        (progn
          (mapc (lambda (dir) (make-directory dir t))
                (list agent-dir skill-dir cap-dir))
          (with-temp-file agent-source
            (insert "---\nmode: primary\ndescription: linked\n---\nAgent."))
          (with-temp-file skill-source
            (insert "---\nname: link-skill\ndescription: Linked skill\ntype: instruction\n---\nSkill."))
          (magent-test--write-activations cap-source
           '(:name "link-cap"
             :title "Linked"
             :capability-skills ["link-skill"]
             :notes "Cap."))
          (make-symbolic-link agent-source agent-link)
          (make-symbolic-link skill-source skill-link)
          (make-symbolic-link cap-source cap-link)
          (cl-letf (((symbol-function 'magent-log) #'ignore))
            (let ((agent (magent-agent-file-load agent-link))
                  (skill (magent-skills-load-file skill-link))
                  (capability (car (magent-capability-load-activations-file cap-link))))
              (should (equal (magent-agent-info-source-scope agent) root))
              (should (equal (magent-skill-source-scope skill) root))
              (should (equal (magent-capability-source-scope capability) root)))
            (magent-agent-registry-remove-project-scope root)
            (magent-skills-remove-project-scope root)
            (magent-capability-remove-project-scope root)
            (should-not (magent-agent-registry-get "link-agent"))
            (should-not (magent-skills-get "link-skill"))
            (should-not (magent-capability-get "link-cap"))))
      (delete-directory root t)
      (delete-directory outside t))))

(ert-deftest magent-test-project-symlink-tool-skill-remains-rejected ()
  "A symlinked tool SKILL.md remains unsupported and cannot execute."
  (require 'magent-skills)
  (let* ((root (file-truename (make-temp-file "magent-skill-link-" t)))
         (outside (make-temp-file "magent-skill-link-source-" t))
         (directory (expand-file-name ".magent/skills/link-tool" root))
         (source (expand-file-name "SKILL.md" outside))
         (file (expand-file-name "SKILL.md" directory))
         (companion (expand-file-name "link-tool.el" directory))
         (magent-skills--registry nil)
         loaded)
    (unwind-protect
        (progn
          (make-directory directory t)
          (with-temp-file source
            (insert "---\nname: link-tool\ntype: tool\n---\nDocs."))
          (with-temp-file companion (insert "; untrusted\n"))
          (make-symbolic-link source file)
          (cl-letf (((symbol-function 'load-file)
                     (lambda (_file) (setq loaded t)))
                    ((symbol-function 'magent-log) #'ignore))
            (let ((skill (magent-skills-load-file file)))
              (should-not skill)
              (should-not (magent-skills-get "link-tool"))
              (should-not loaded))))
      (delete-directory root t)
      (delete-directory outside t))))

(ert-deftest magent-test-layered-registries-restore-shadowed-definitions ()
  "Layered definitions resolve independently for each retained scope."
  (require 'magent-agent-registry)
  (require 'magent-skills)
  (require 'magent-capability)
  (let ((magent-agent-registry--agents (make-hash-table :test #'equal))
        (magent-agent-registry--initialized t)
        (magent-skills--registry nil)
        (magent-capability--registry nil))
    (let ((base-agent (magent-agent-info-create
                       :name "same" :mode 'primary :source-layer 'builtin))
          (project-agent (magent-agent-info-create
                          :name "same" :mode 'primary :source-layer 'project
                          :source-scope "/project-a"))
          (base-skill (magent-skill-create
                       :name "same" :source-layer 'builtin))
          (project-skill (magent-skill-create
                          :name "same" :source-layer 'project
                          :source-scope "/project-a"))
          (base-cap (magent-capability-create
                     :name "same" :source-layer 'builtin))
          (project-cap (magent-capability-create
                        :name "same" :source-layer 'project
                        :source-scope "/project-a")))
      (magent-agent-registry-register base-agent)
      (magent-agent-registry-register project-agent)
      (magent-skills-register base-skill)
      (magent-skills-register project-skill)
      (magent-capability-register base-cap)
      (magent-capability-register project-cap)
      (should (eq (magent-agent-registry-get "same" "/project-a")
                  project-agent))
      (should (eq (magent-skills-get "same" "/project-a") project-skill))
      (should (eq (magent-capability-get "same" "/project-a") project-cap))
      (should (eq (magent-agent-registry-get "same" "/project-b")
                  base-agent))
      (should (eq (magent-skills-get "same" "/project-b") base-skill))
      (should (eq (magent-capability-get "same" "/project-b") base-cap))
      (should (eq (magent-agent-registry-get "same" 'global) base-agent))
      (should (eq (magent-skills-get "same" 'global) base-skill))
      (should (eq (magent-capability-get "same" 'global) base-cap))
      (magent-agent-registry-remove-project-scope "/project-a")
      (magent-skills-remove-project-scope "/project-a")
      (magent-capability-remove-project-scope "/project-a")
      (should (eq (magent-agent-registry-get "same" "/project-a")
                  base-agent))
      (should (eq (magent-skills-get "same" "/project-a") base-skill))
      (should (eq (magent-capability-get "same" "/project-a") base-cap)))))

(ert-deftest magent-test-session-arbiter-rolls-back-failed-starter-before-next ()
  "A failed backend starter is rolled back before the next FIFO ticket starts."
  (require 'magent-runtime-queue)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (blocker (magent-runtime-submission-create :id "blocker"))
         (bad (magent-runtime-submission-create :id "bad"))
         (good (magent-runtime-submission-create :id "good"))
         (original-rollback
          (symbol-function 'magent-runtime-queue--rollback-start))
         order)
    (cl-letf (((symbol-function 'magent-runtime-queue--rollback-start)
               (lambda (submission err)
                 (push 'rollback order)
                 (funcall original-rollback submission err)))
              ((symbol-function 'display-warning) #'ignore))
      (magent-runtime-queue-submit blocker #'ignore)
      (magent-runtime-queue-submit
       bad (lambda (_submission)
             (push 'bad order)
             (error "starter failed")))
      (magent-runtime-queue-submit
       good (lambda (_submission)
              (should-not (memq bad magent-runtime-queue--active))
              (should (eq (magent-runtime-submission-status bad) 'failed))
              (push 'good order)))
      (magent-runtime-queue-finish
       (magent-runtime-queue-active-submission) 'completed)
      (should (equal (nreverse order) '(bad rollback good)))
      (should (equal magent-runtime-queue--active (list good)))
      (should (eq (magent-runtime-queue-arbiter-owner) 'runtime)))))

(ert-deftest magent-test-session-arbiter-defers-fifo-advance-until-starter-returns ()
  "Synchronous finalization inside a starter cannot reentrantly start its peer."
  (require 'magent-runtime-queue)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (blocker (magent-runtime-submission-create :id "blocker"))
         (synchronous (magent-runtime-submission-create :id "sync"))
         (next (magent-runtime-submission-create :id "next"))
         next-started
         starter-returned)
    (magent-runtime-queue-submit blocker #'ignore)
    (magent-runtime-queue-submit
     synchronous
     (lambda (_submission)
       (magent-runtime-queue-finish
       (magent-runtime-queue-active-submission) 'completed)
       (should-not next-started)
       (setq starter-returned t)))
    (magent-runtime-queue-submit
     next
     (lambda (_submission)
       (should starter-returned)
       (setq next-started t)))
    (magent-runtime-queue-finish
       (magent-runtime-queue-active-submission) 'completed)
    (should next-started)
    (should (equal magent-runtime-queue--active (list next)))))

(ert-deftest magent-test-acp-session-list-filters-exact-cwd-scope ()
  "ACP session/list exposes only sessions belonging to the requested cwd."
  (require 'magent-acp)
  (cl-letf (((symbol-function 'magent-session-scope-from-directory)
             (lambda (cwd) (if (equal cwd "/project-a") "/project-a" 'global)))
            ((symbol-function 'magent-runtime-list-sessions-for-scope)
             (lambda (scope)
               (if (equal scope "/project-a")
                   '((:id "a" :scope "/project-a" :project-root "/project-a"
                          :updated-at 0.0)
                     (:id "b" :scope "/project-b" :project-root "/project-b"
                          :updated-at 0.0))
                 '((:id "g" :scope global :project-root nil
                        :updated-at 0.0))))))
    (let ((project (map-elt (magent-acp--session-list-response "/project-a")
                            'sessions))
          (global (map-elt (magent-acp--session-list-response "/tmp")
                           'sessions)))
      (should (= (length project) 1))
      (should (equal (map-elt (aref project 0) 'sessionId) "a"))
      (should (= (length global) 1))
      (should (equal (map-elt (aref global 0) 'sessionId) "g")))))

(ert-deftest magent-test-runtime-session-registry-keys-by-scope-and-id ()
  "Equal persisted ids in different scopes retain distinct wrappers."
  (require 'magent-runtime-api)
  (let ((magent-runtime-api--sessions (make-hash-table :test #'equal)))
    (let* ((session-a (magent-session-create :id "same-id"))
           (session-b (magent-session-create :id "same-id"))
           (runtime-a (magent-runtime-api--wrap-session session-a "/a"))
           (runtime-b (magent-runtime-api--wrap-session session-b "/b")))
      (should-not (eq runtime-a runtime-b))
      (should (eq (magent-runtime-session-from-id "same-id" "/a") runtime-a))
      (should (eq (magent-runtime-session-from-id "same-id" "/b") runtime-b))
      (should-not (magent-runtime-session-from-id "same-id")))))

(ert-deftest magent-test-runtime-completion-holds-session-lease-through-callback ()
  "Completion releases backend busy state before callbacks, but not FIFO order."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         callback-ran
         next-started
         (first
          (magent-runtime-submission-create
           :id "first"
           :on-complete
           (lambda (_status _result)
             (should-not (magent-runtime-queue-active-submission))
             (should (eq (magent-runtime-queue-arbiter-owner) 'runtime))
             (should-not next-started)
             (setq callback-ran t))))
         (next (magent-runtime-submission-create :id "next")))
    (magent-runtime-queue-submit first #'ignore)
    (magent-runtime-queue-submit
     next (lambda (_submission) (setq next-started t)))
    (magent-runtime-api--finish-submission first 'completed "done")
    (should callback-ran)
    (should next-started)
    (should (eq (magent-runtime-queue-active-submission) next))))

(ert-deftest magent-test-runtime-cancel-distinguishes-equal-ids-across-scopes ()
  "Cancellation and counts use wrapper identity, not an ambiguous session id."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (runtime-a
          (magent-runtime-session-create
           :id "same" :scope "/a"
           :magent-session (magent-session-create :id "same")))
         (runtime-b
          (magent-runtime-session-create
           :id "same" :scope "/b"
           :magent-session (magent-session-create :id "same")))
         completion-a
         started-b
         (submission-a
          (magent-runtime-submission-create
           :id "a" :runtime-session runtime-a
           :on-complete
           (lambda (status _result) (setq completion-a status))))
         (submission-b
          (magent-runtime-submission-create
           :id "b" :runtime-session runtime-b)))
    (magent-runtime-queue-submit submission-a #'ignore)
    (magent-runtime-queue-submit
     submission-b (lambda (_submission) (setq started-b t)))
    (should (= (magent-runtime-pending-count runtime-a) 0))
    (should (= (magent-runtime-pending-count runtime-b) 0))
    (cl-letf (((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore))
      (should (= (magent-runtime-cancel runtime-a) 1)))
    (should (eq completion-a 'cancelled))
    (should started-b)
    (should (= (magent-runtime-pending-count runtime-a) 0))
    (should (= (magent-runtime-pending-count runtime-b) 0))
    (should started-b)
    (should (eq (magent-runtime-queue-active-submission) submission-b))))

(ert-deftest magent-test-runtime-stale-equal-id-finish-keeps-active-token ()
  "A stale object cannot release a different active token with the same id."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (active (magent-runtime-submission-create :id "reused"))
         (stale (magent-runtime-submission-create :id "reused")))
    (magent-runtime-queue-submit active #'ignore)
    (magent-runtime-api--finish-submission stale 'completed "stale")
    (should (eq (magent-runtime-queue-active-submission) active))
    (should (eq (magent-runtime-queue-arbiter-owner) 'runtime))
    (should (magent-runtime-submission-finalized stale))
    (should-not (magent-runtime-submission-finalized active))))

(ert-deftest magent-test-runtime-observer-cancel-at-start-never-launches-loop ()
  "A synchronous turn-start cancellation prevents provider sampling."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--loaded-sessions
          (make-hash-table :test #'eq :weakness 'key))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (session (magent-session-create :id "observer-cancel"))
         (runtime-session
          (magent-runtime-session-create
           :id "observer-cancel" :scope 'global :magent-session session))
         launched
         completion
         events)
    (cl-letf (((symbol-function 'magent-runtime-activate-scope) #'ignore)
              ((symbol-function 'magent-session-refresh-agent) #'ignore)
              ((symbol-function 'magent-session-save-deferred-for-session)
               #'ignore)
              ((symbol-function 'magent-agent-run-turn)
               (lambda (&rest _args) (setq launched t))))
      (magent-runtime-submit
       runtime-session "cancel me"
       :observer
       (lambda (event)
         (push (plist-get event :type) events)
         (when (eq (plist-get event :type) 'turn-start)
           (magent-runtime-cancel runtime-session)))
       :on-complete
       (lambda (status result) (setq completion (list status result)))))
    (should-not launched)
    (should (eq (car completion) 'cancelled))
    (should-not (magent-execution-result-completed-p (cadr completion)))
    (should (equal (magent-execution-result-content-string (cadr completion))
                   "Active turn cancelled"))
    (should (memq 'turn-start events))
    (should (memq 'turn-cancelled events))
    (should-not (magent-runtime-queue-active-submission))
    (should-not (magent-runtime-queue-arbiter-owner))
    (let ((turn (car (magent-thread-turns
                      (magent-session-thread-ledger session)))))
      (should (eq (magent-thread-turn-status turn) 'interrupted)))))

(ert-deftest magent-test-runtime-prepare-context-allows-cross-scope-during-lease ()
  "Interactive activation cannot change an active turn's captured scope."
  (require 'magent-runtime)
  (require 'magent-runtime-queue)
  (let* ((magent--initialized t)
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (runtime-session
          (magent-runtime-session-create
           :id "leased" :scope "/a"
           :magent-session (magent-session-create :id "leased")))
         (submission
          (magent-runtime-submission-create
           :id "leased" :runtime-session runtime-session))
         activated)
    (magent-runtime-queue-submit submission #'ignore)
    (cl-letf (((symbol-function 'magent-runtime-activate-scope)
               (lambda (scope &optional _force) (push scope activated))))
      (magent-runtime-prepare-context "/b")
      (magent-runtime-prepare-context "/a")
      (should (equal activated '("/a" "/b")))
      (should (equal
               (magent-runtime-session-scope
                (magent-runtime-submission-runtime-session submission))
               "/a")))))

(ert-deftest magent-test-acp-prompt-and-cancel-use-client-exact-scope ()
  "ACP does not resolve an equal session id from another project."
  (require 'magent-acp)
  (let* ((magent-runtime-api--sessions (make-hash-table :test #'equal))
         (buffer (generate-new-buffer "*magent-acp-scope-test*"))
         (runtime-a
          (magent-runtime-session-create
           :id "same" :scope "/a"
           :magent-session (magent-session-create :id "same")))
         (runtime-b
          (magent-runtime-session-create
           :id "same" :scope "/b"
           :magent-session (magent-session-create :id "same")))
         (client `((:context-buffer . ,buffer)
                   (:notification-handlers . nil)
                   (:request-handlers . nil)))
         submitted
         cancelled
         failure)
    (unwind-protect
        (progn
          (puthash (list "/a" "same") runtime-a magent-runtime-api--sessions)
          (puthash (list "/b" "same") runtime-b magent-runtime-api--sessions)
          (magent-acp--bind-client-session client runtime-b)
          (cl-letf (((symbol-function 'magent-session-scope-from-directory)
                     (lambda (_directory) "/b"))
                    ((symbol-function 'magent-runtime-submit)
                     (lambda (runtime-session _prompt &rest _args)
                       (setq submitted runtime-session)))
                    ((symbol-function 'magent-runtime-cancel)
                     (lambda (runtime-session)
                       (setq cancelled runtime-session))))
            (magent-acp--handle-request
             client
             '((:method . "session/prompt")
               (:params . ((sessionId . "same")
                           (prompt . [((type . "text") (text . "hello"))]))))
             #'ignore
             (lambda (err) (setq failure err)))
            (magent-acp--notification-sender
             :client client
             :notification
             '((:method . "session/cancel")
               (:params . ((sessionId . "same") (reason . "test"))))))
          (should-not failure)
          (should (eq submitted runtime-b))
          (should (eq cancelled runtime-b)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-acp-client-session-binding-survives-buffer-cwd-change ()
  "ACP prompt and cancel keep the scope captured at session bootstrap."
  (require 'magent-acp)
  (let* ((magent-acp--client-session-scopes
          (make-hash-table :test #'eq :weakness 'key))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (buffer (generate-new-buffer "*magent-acp-fixed-scope*"))
         (client `((:context-buffer . ,buffer)
                   (:notification-handlers . nil)
                   (:request-handlers . nil)))
         (session-id "fixed")
         (fixed
          (magent-runtime-session-create
           :id session-id :scope "/explicit"
           :magent-session (magent-session-create :id session-id)))
         (changed
          (magent-runtime-session-create
           :id session-id :scope "/changed"
           :magent-session (magent-session-create :id session-id)))
         submitted cancelled failure)
    (unwind-protect
        (progn
          (puthash (list "/explicit" session-id) fixed
                   magent-runtime-api--sessions)
          (puthash (list "/changed" session-id) changed
                   magent-runtime-api--sessions)
          (with-current-buffer buffer
            (setq-local default-directory "/buffer-before/"))
          (magent-acp--bind-client-session client fixed)
          (with-current-buffer buffer
            (setq-local default-directory "/changed/"))
          (cl-letf (((symbol-function 'magent-session-scope-from-directory)
                     (lambda (_directory) "/changed"))
                    ((symbol-function 'magent-runtime-submit)
                     (lambda (runtime-session _prompt &rest _args)
                       (setq submitted runtime-session)))
                    ((symbol-function 'magent-runtime-cancel)
                     (lambda (runtime-session)
                       (setq cancelled runtime-session))))
            (magent-acp--handle-request
             client
             `((:method . "session/prompt")
               (:params . ((sessionId . ,session-id)
                           (prompt . [((type . "text")
                                       (text . "hello"))]))))
             #'ignore
             (lambda (err) (setq failure err)))
            (magent-acp--notification-sender
             :client client
             :notification
             `((:method . "session/cancel")
               (:params . ((sessionId . ,session-id))))))
          (should-not failure)
          (should (eq submitted fixed))
          (should (eq cancelled fixed))
          (should (equal (magent-acp--client-session-scope
                          client session-id)
                         "/explicit")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magent-test-acp-failed-load-does-not-prepare-or-switch-scope ()
  "An invalid load candidate fails before command-context activation."
  (require 'magent-acp)
  (let ((session (magent-session-create :id "candidate"))
        prepared failure)
    (cl-letf (((symbol-function 'magent-acp--scope-for-cwd)
               (lambda (_cwd) "/target"))
              ((symbol-function 'magent-acp--load-candidate)
               (lambda (_id _scope) (list :session session)))
              ((symbol-function
                'magent-runtime-session-ensure-registerable)
               (lambda (&rest _args)
                 (user-error "leased session")))
              ((symbol-function 'magent-runtime-prepare-context)
               (lambda (scope) (setq prepared scope))))
      (magent-acp--handle-request
       nil
       '((:method . "session/load")
         (:params . ((sessionId . "candidate") (cwd . "/target"))))
       #'ignore
       (lambda (err) (setq failure err))))
    (should failure)
    (should-not prepared)))

(ert-deftest magent-test-runtime-register-refuses-same-scope-lease-replacement ()
  "A same-scope session cannot replace the exact session owning the lease."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (scope "/same")
         (first (magent-session-create :id "first"))
         (replacement (magent-session-create :id "replacement"))
         (runtime
          (magent-runtime-session-create
           :id "first" :scope scope :magent-session first))
         (submission
          (magent-runtime-submission-create
           :id "leased" :runtime-session runtime)))
    (magent-session-install scope first)
    (puthash (list scope "first") runtime magent-runtime-api--sessions)
    (magent-runtime-queue-submit submission #'ignore)
    (should-error (magent-runtime-session-register scope replacement)
                  :type 'user-error)
    (should (eq (magent-session-get-if-present scope) first))
    (should-not (magent-runtime-session-from-id "replacement" scope))))

(ert-deftest magent-test-acp-session-new-defers-install-under-scope-lease ()
  "ACP can create a fresh same-scope session while another turn executes."
  (require 'magent-acp)
  (let* ((magent--initialized t)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-acp--client-session-scopes
          (make-hash-table :test #'eq :weakness 'key))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (scope "/same")
         (first (magent-session-create :id "first"))
         (active-runtime
          (magent-runtime-session-create
           :id "first" :scope scope :magent-session first))
         (submission
          (magent-runtime-submission-create
           :id "leased" :runtime-session active-runtime))
         (client '((:notification-handlers . nil)
                   (:request-handlers . nil)))
         response failure)
    (magent-session-install scope first)
    (puthash (list scope "first") active-runtime
             magent-runtime-api--sessions)
    (magent-runtime-queue-submit submission #'ignore)
    (cl-letf (((symbol-function 'magent-session-scope-from-directory)
               (lambda (_cwd) scope))
              ((symbol-function 'magent-runtime-prepare-context)
               #'ignore)
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) nil))
              ((symbol-function 'magent-acp--available-commands)
               (lambda (&optional _runtime-session) [])))
      (magent-acp--handle-request
       client
       '((:method . "session/new") (:params . ((cwd . "/same"))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (let* ((fresh-runtime
            (magent-runtime-session-from-id
             (map-elt response 'sessionId) scope))
           (fresh (magent-runtime-session-magent-session fresh-runtime)))
      (should (magent-runtime-session-p fresh-runtime))
      (should-not (eq fresh first))
      (should (eq (magent-session-get-if-present scope) first))
      (should (eq (magent-runtime-session-from-id
                   (magent-session-id fresh) scope)
                  fresh-runtime)))))

(ert-deftest magent-test-runtime-current-does-not-create-under-scope-lease ()
  "Missing scoped state stays missing when another exact session owns it."
  (require 'magent-runtime-api)
  (let* ((magent--initialized t)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (session (magent-session-create :id "leased"))
         (runtime
          (magent-runtime-session-create
           :id "leased" :scope "/same" :magent-session session))
         (submission
          (magent-runtime-submission-create
           :id "active" :runtime-session runtime)))
    (magent-runtime-queue-submit submission #'ignore)
    (should-error (magent-runtime-session-current "/same")
                  :type 'user-error)
    (should-not (magent-session-get-if-present "/same"))))

(ert-deftest magent-test-runtime-register-refuses-queued-wrapper-replacement ()
  "Queued work prevents replacing an equal-id wrapper's session object."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (first (magent-session-create :id "same-id"))
         (replacement (magent-session-create :id "same-id"))
         (runtime
          (magent-runtime-session-create
           :id "same-id" :scope "/queued" :magent-session first))
         (blocker-runtime
          (magent-runtime-session-create
           :id "blocker" :scope "/other"
           :magent-session (magent-session-create :id "blocker")))
         (blocker (magent-runtime-submission-create
                   :id "blocker" :runtime-session blocker-runtime))
         (queued (magent-runtime-submission-create
                  :id "queued" :runtime-session runtime)))
    (magent-session-install "/queued" first)
    (puthash (list "/queued" "same-id") runtime
             magent-runtime-api--sessions)
    (magent-runtime-queue-submit blocker #'ignore)
    (magent-runtime-queue-submit queued #'ignore)
    (should-error
     (magent-runtime-session-register "/queued" replacement)
     :type 'user-error)
    (should (eq (magent-runtime-session-magent-session runtime) first))))

(ert-deftest magent-test-runtime-clear-blocks-reentrant-submit-transaction ()
  "A cancellation callback cannot enqueue a turn into a half-cleared session."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-api--clearing-sessions
          (make-hash-table :test #'eq :weakness 'key))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (session (magent-session-create :id "clear-transaction"))
         (runtime
          (magent-runtime-session-create
           :id "clear-transaction" :scope 'global
           :magent-session session))
         reentrant-error
         (submission
          (magent-runtime-submission-create
           :id "active" :runtime-session runtime
           :on-complete
           (lambda (_status _result)
             (condition-case err
                 (magent-runtime-submit runtime "must not queue")
               (user-error (setq reentrant-error err)))))))
    (magent-session-install 'global session)
    (magent-runtime-queue-submit submission #'ignore)
    (cl-letf (((symbol-function 'magent-log) #'ignore)
              ((symbol-function 'magent-clear-capability-overrides)
               #'ignore))
      (magent-runtime-session-clear runtime))
    (should reentrant-error)
    (should-not (magent-runtime-queue-active-submission))
    (should (= (magent-runtime-pending-count runtime) 0))
    (should-not (magent-test--session-transcript session))))

(ert-deftest magent-test-runtime-clear-refuses-stale-reused-id ()
  "Clearing a stale wrapper cannot delete the registered equal-id session."
  (require 'magent-runtime-api)
  (let* ((magent-runtime-api--clearing-sessions
          (make-hash-table :test #'eq :weakness 'key))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (registered (magent-session-create :id "reused"))
         (stale (magent-session-create :id "reused"))
         (runtime
          (magent-runtime-session-create
           :id "reused" :scope 'global :magent-session stale)))
    (magent-session-install 'global registered)
    (should-error (magent-runtime-session-clear runtime) :type 'user-error)
    (should (eq (magent-session-get-if-present 'global) registered))))

(ert-deftest magent-test-session-id-validation-and-filename-consistency ()
  "Unsafe ids cannot escape storage and mismatched files cannot load."
  (let* ((directory (make-temp-file "magent-session-id-" t))
         (magent-session-directory directory)
         (bad (magent-test--session-with-transcript
               "../escape" '((user "unsafe"))))
         (mismatch (expand-file-name "filename.json" directory))
         (missing (expand-file-name "missing.json" directory))
         (invalid (expand-file-name "invalid.json" directory))
         logs)
    (unwind-protect
        (progn
          (should-error (magent-session-save-for-session bad 'global)
                        :type 'magent-session-schema-error)
          (with-temp-file mismatch
            (insert (json-encode
                     (magent-test--current-session-json-data "other"))))
          (with-temp-file missing
            (insert (json-encode
                     (assq-delete-all
                      'id (magent-test--current-session-json-data "missing")))))
          (with-temp-file invalid
            (insert (json-encode
                     (assq-delete-all
                      'schema-version
                      (magent-test--current-session-json-data "invalid")))))
          (cl-letf (((symbol-function 'magent-log)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) logs))))
            (should-not (magent-session-read-file mismatch))
            (should-not (magent-session-read-file missing))
            (should-not (magent-session-read-file invalid)))
          (should (cl-some
                   (lambda (line)
                     (string-match-p "does not match filename" line))
                   logs))
          (should-not (magent-session-list-files)))
      (delete-directory directory t))))

(ert-deftest magent-test-session-fork-deep-copies-ledger-and-resets-owned-state ()
  "Forked sessions share history but no mutable conversation state."
  (let* ((agent (magent-agent-info-create :name "build" :mode 'primary))
         (source
          (magent-session-create
           :id "source-session"
           :max-history 17
           :agent agent
           :approval-overrides '((bash . allow))
           :agent-jobs '(source-job)
           :metadata '((title . "Source title"))))
         (_ (magent-test--record-session-entry source 'user "hello"))
         (_ (magent-test--record-session-entry source 'assistant "world"))
         (source-thread (magent-session-thread source))
         (source-turn (car (magent-thread-turns source-thread)))
         (source-item (car (magent-thread-turn-items source-turn)))
         (source-transcript (magent-test--session-transcript source))
         (fork (magent-session-fork source 'global))
         (fork-thread (magent-session-thread fork))
         (fork-turn (car (magent-thread-turns fork-thread)))
         (fork-item (car (magent-thread-turn-items fork-turn))))
    (should-not (equal (magent-session-id fork) (magent-session-id source)))
    (should (equal (magent-session-metadata-value fork 'parent-session-id)
                   "source-session"))
    (should (equal (magent-session-metadata-value fork 'title)
                   "Source title"))
    (should (numberp (magent-session-metadata-value fork 'forked-at)))
    (should (= (magent-session-max-history fork) 17))
    (should (eq (magent-session-agent fork) agent))
    (should-not (magent-session-approval-overrides fork))
    (should-not (magent-session-agent-jobs fork))
    (should (equal (magent-test--session-transcript fork) source-transcript))
    (should-not (eq fork-thread source-thread))
    (should-not (eq fork-turn source-turn))
    (should-not (eq fork-item source-item))
    (should-not (eq (magent-thread-item-content fork-item)
                    (magent-thread-item-content source-item)))
    (should (equal (magent-thread-id fork-thread) (magent-session-id fork)))
    (should (equal (magent-thread-session-id fork-thread)
                   (magent-session-id fork)))
    (should (equal (magent-thread-turn-thread-id fork-turn)
                   (magent-session-id fork)))
    (should (eq (magent-thread-status fork-thread) 'idle))
    (should-not (magent-thread-journal fork-thread))
    (should (= (magent-thread-last-event-seq fork-thread) 0))
    (magent-test--record-session-entry fork 'user "fork only")
    (magent-test--record-session-entry fork 'assistant "diverged")
    (should (equal (magent-test--session-transcript source)
                   source-transcript))
    (should (= (length (magent-thread-turns fork-thread)) 2))
    (should (= (length (magent-thread-turns source-thread)) 1))))

(ert-deftest magent-test-session-fork-excludes-non-terminal-ledger ()
  "A fork snapshots committed turns and drops queued work.
Codex forks a thread while an earlier turn is still running and omits the
in-flight work, so Magent keeps the source untouched and starts the branch
from the same durable prefix a restart would recover."
  (let* ((source (magent-session-create :id "busy-source"))
         (thread (magent-session-thread-ledger source))
         (queued (magent-thread-queue-turn thread "queued"))
         (fork (magent-session-fork source 'global))
         (fork-thread (magent-session-thread fork)))
    (should (= (length (magent-thread-turns thread)) 1))
    (should (eq (magent-thread-turn-status queued) 'queued))
    (should-not (magent-thread-turns fork-thread))
    (should-not (magent-thread-find-turn fork-thread
                                         (magent-thread-turn-id queued)))))

(ert-deftest magent-test-session-fork-copies-committed-prefix-only ()
  "Forking a busy conversation keeps completed turns and the source intact."
  (let* ((source (magent-session-create :id "live-source"))
         (thread (magent-session-thread-ledger source)))
    (magent-test--record-session-entry source 'user "committed question")
    (magent-test--record-session-entry source 'assistant "committed answer")
    (let* ((live-thread (magent-session-thread-ledger source))
           (active (magent-thread-create-turn live-thread "in-flight"))
           (fork (magent-session-fork source 'global))
           (fork-thread (magent-session-thread fork)))
      (should (eq (magent-thread-turn-status active) 'in-progress))
      (should (= (length (magent-thread-turns fork-thread)) 1))
      (should (equal (mapcar (lambda (entry)
                               (list (magent-test--transcript-role entry)
                                     (magent-test--transcript-content entry)))
                             (magent-test--session-transcript fork))
                     '((user "committed question")
                       (assistant "committed answer"))))
      ;; The source keeps the active turn it was executing.
      (should (= (length (magent-thread-turns thread)) 2))
      (should (eq (magent-thread-turn-status
                   (magent-thread-active-turn thread))
                  'in-progress)))))

(ert-deftest magent-test-runtime-session-fork-copies-config-spills-and-persists ()
  "Runtime fork preserves stable options and session-private tool results."
  (require 'magent-runtime-api)
  (let* ((magent-session-directory (make-temp-file "magent-fork-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-runtime-api--clearing-sessions
          (make-hash-table :test #'eq :weakness 'key))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-tool-result-model-max-length 30)
         (magent-tool-result-model-preview-length 20)
         (payload (make-string 200 ?f))
         (agent (magent-agent-info-create :name "build" :mode 'primary))
         (model-route
          (magent-model-route-create
           :backend 'test-backend :model 'test-model :source 'session))
         (source
          (magent-session-create :id "fork-source" :agent agent
                                 :approval-overrides '((bash . allow))
                                 :agent-jobs '(source-job)))
         (source-runtime
          (magent-runtime-session-create
           :id "fork-source" :scope 'global :magent-session source
           :model-route model-route
           :effort 'xhigh :thinking 'disabled :pending-skills '(one-shot)
           :metadata '(:capabilities-enabled nil))))
    (unwind-protect
        (progn
          (magent-test--record-session-entry source 'user "large tool")
          (magent-test--record-tool-entry
           source "fork-spill" "bash" '(:command "large")
           (magent-test-tool-result payload))
          (magent-test--record-session-entry source 'assistant "done")
          (magent-session-install 'global source)
          (puthash (list 'global "fork-source") source-runtime
                   magent-runtime-api--sessions)
          (let* ((source-result-id
                  (car (magent-thread-spill-result-ids
                        (magent-session-thread source))))
                 (fork-runtime
                  (magent-runtime-session-fork source-runtime))
                 (fork (magent-runtime-session-magent-session fork-runtime))
                 (fork-id (magent-runtime-session-id fork-runtime))
                 (fork-file
                  (expand-file-name
                   (concat fork-id ".json")
                   (magent-session--scope-storage-directory 'global))))
            (should (eq (magent-session-get-if-present 'global) source))
            (should (eq (magent-runtime-session-effort fork-runtime) 'xhigh))
            (should (eq (magent-runtime-session-thinking fork-runtime)
                        'disabled))
            (should (eq (magent-runtime-session-model-route fork-runtime)
                        model-route))
            (should-not
             (magent-runtime-session-capabilities-enabled-p fork-runtime))
            (should-not (magent-runtime-session-pending-skills fork-runtime))
            (should (eq (magent-session-agent fork) agent))
            (should-not (magent-session-approval-overrides fork))
            (should-not (magent-session-agent-jobs fork))
            (should (file-regular-p fork-file))
            (let ((loaded
                   (plist-get (magent-session-read-file fork-file) :session)))
              (should (equal
                       (magent-session-metadata-value
                        loaded 'parent-session-id)
                       "fork-source"))
              (should
               (equal (magent-test--session-transcript loaded)
                      (magent-test--session-transcript source))))
            (should
             (equal
              (with-temp-buffer
                (insert-file-contents
                 (magent-tool-output-spill-file
                  'global fork-id source-result-id))
                (buffer-string))
              payload))
            (should
             (equal (magent-test--session-transcript fork)
                    (magent-test--session-transcript source)))
            (should (eq (magent-runtime-session-from-id fork-id 'global)
                        fork-runtime))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-child-status-and-cancel-only-the-announced-turn ()
  "Only the negotiated owner may cancel a child.  Siblings keep running."
  (require 'magent-acp)
  (let* ((magent-acp--client-session-scopes (make-hash-table :test #'eq))
         (magent-lifecycle-events--sinks nil)
         (magent-agent-job--runtimes (make-hash-table :test #'equal))
         (magent-agent-job--observers (make-hash-table :test #'equal))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (parent (magent-session-create :id "parent"))
         (runtime (magent-runtime-session-register 'global parent))
         (agent (magent-agent-info-create :name "explore" :mode 'subagent))
         (context (magent-request-context-create
                   :id "request" :scope 'global :session parent :approval-session parent))
         (client (magent-acp-make-client (current-buffer)))
         (other (magent-acp-make-client (current-buffer)))
         (legacy (magent-acp-make-client (current-buffer)))
         updates leaked aborted loops completions)
    (cl-letf (((symbol-function 'magent-tools--persist-parent-session) #'ignore)
              ((symbol-function 'magent-agent-run-turn)
               (lambda (_request &rest args)
                 (push (plist-get args :on-complete) completions)
                 (car (push (magent-agent-loop-create) loops))))
              ((symbol-function 'magent-agent-loop-abort) (lambda (loop) (push loop aborted)))
              ((symbol-function 'magent-runtime-cancel) (lambda (&rest _) (ert-fail "Parent cancelled")))
              ((symbol-function 'magent-action-cancel-session) (lambda (&rest _) (ert-fail "Action cancelled"))))
      (cl-labels
          ((init (peer enabled)
             (magent-acp--handle-request
              peer `((:method . "initialize")
                     (:params . ((clientCapabilities . ,(when enabled '((subagents)))))))
              #'ignore #'ert-fail))
           (start (name)
             (let ((job (magent-agent-job-create :id name :agent-name "explore"
                                                  :task-name name :parent-session-id "parent"
                                                  :prompt "private task")))
               (magent-session-add-agent-job parent job)
               (magent-tools--agent-job-start job agent "private task"
                                              (magent-session-create :agent agent) context parent)
               job))
           (stop (peer id)
             (magent-acp--notification-sender
              :client peer :notification `((:method . "session/cancel") (:params (sessionId . ,id)))))
           (find-update (name)
             (seq-find (lambda (update) (string-match-p name (map-elt update 'title))) updates)))
        (init client t) (init other t) (init legacy nil)
        (magent-acp--bind-client-session client runtime)
        (magent-acp--bind-client-session legacy runtime)
        (magent-acp--bind-client-session
         other (magent-runtime-session-create :id "parent" :scope "/other"
                                              :magent-session (magent-session-create :id "parent")))
        (setf (map-elt client :notification-handlers)
              (list (lambda (event)
                      (when (equal (map-nested-elt event '(params update sessionUpdate)) "subagent_update")
                        (should (equal (map-nested-elt event '(params sessionId)) "parent"))
                        (push (map-nested-elt event '(params update)) updates)))))
        (dolist (peer (list other legacy))
          (setf (map-elt peer :notification-handlers)
                (list (lambda (event) (push event leaked)))))
        (let* ((first (start "first"))
               (first-loop (car loops))
               (late (car completions))
               (second (start "second")))
          (let ((end (+ (float-time) 1)))
            (while (and (< (length updates) 2) (< (float-time) end))
              (accept-process-output nil 0.01)))
          (should-not leaked)
          (should (= 2 (length updates)))
          (let* ((row (find-update "first"))
                 (id (map-elt row 'sessionId)))
            (should (stringp id))
            (should-not (equal id (map-elt (find-update "second") 'sessionId)))
            (should (equal (map-nested-elt row '(state state)) "running"))
            (should (map-contains-key (map-elt row 'capabilities) 'cancel))
            (stop other id)
            (stop legacy id)
            (should-not aborted)
            (stop client id)
            (stop client id)
            (should (equal aborted (list first-loop)))
            (should (eq (magent-agent-job-status first) 'cancelled))
            (should (eq (magent-agent-job-status second) 'running))
            (should (equal (map-nested-elt (find-update "first") '(state stopReason)) "cancelled"))
            (should-not (map-contains-key (map-elt (find-update "first") 'capabilities) 'cancel))
            (funcall late (magent-execution-result-completed "stale"))
            (should (eq (magent-agent-job-status first) 'cancelled))
            (funcall (car completions) (magent-execution-result-completed "done"))
            (should (equal (map-nested-elt (find-update "second") '(_meta jobStatus)) "completed"))
            (should-not leaked)))))))

(ert-deftest magent-test-acp-child-replay-restores-only-live-cancel-handles ()
  "Reopen an active job without exposing transcripts or stale cancellation."
  (require 'magent-acp)
  (let* ((magent-lifecycle-events--sinks nil)
         (magent-acp--client-session-scopes (make-hash-table :test #'eq))
         (magent-agent-job--runtimes (make-hash-table :test #'equal))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (parent (magent-session-create :id "parent"))
         (runtime (magent-runtime-session-register 'global parent))
         (client (magent-acp-make-client (current-buffer)))
         (job (magent-agent-job-create :id "worker" :parent-session-id "parent"
                                       :agent-name "explore" :status 'running
                                       :prompt "private task"))
         cancelled row)
    (cl-letf (((symbol-function 'magent-acp--session-response) #'ignore)
              ((symbol-function 'magent-acp--notify-available-commands) #'ignore)
              ((symbol-function 'magent-acp--notify-session-info) #'ignore))
      (magent-acp--negotiate-children client '((clientCapabilities (subagents))))
      (setf (map-elt client :notification-handlers)
            (list (lambda (event) (setq row (map-nested-elt event '(params update))))))
      (magent-session-add-agent-job parent job)
      (magent-acp--session-success client runtime #'ignore default-directory t)
      (should-not (map-contains-key (map-elt row 'capabilities) 'cancel))
      (let ((id (map-elt row 'sessionId)))
        (should (stringp id))
        (cl-labels ((replace-turn ()
                      (magent-agent-job-put-runtime
                       "worker" (list :job job :turn-token (make-symbol "turn")
                                      :cancel-turn (lambda (_) (setq cancelled t))))))
          (replace-turn)
          (magent-acp--session-success client runtime #'ignore default-directory t)
          (should (map-contains-key (map-elt row 'capabilities) 'cancel))
          (replace-turn)
          (magent-acp--cancel-child client id)
          (should-not cancelled))
        (magent-agent-job-set-status job 'failed nil "Job failed")
        (magent-acp--session-success client runtime #'ignore default-directory t)
        (should (equal (map-elt row 'sessionId) id))
        (should (equal (map-nested-elt row '(_meta jobStatus)) "failed"))
        (should (string-match-p "Job failed" (map-nested-elt row '(_meta jobSummary))))
        (should-not (string-match-p "private task" (prin1-to-string row)))
        (should-not (map-contains-key (map-elt row 'capabilities) 'cancel))))))

(ert-deftest magent-test-acp-workspace-subdirectory-tools-use-session-cwd ()
  "Moving inside a project changes tool paths but preserves the policy root."
  (require 'magent-acp)
  (require 'magent-tool-orchestrator)
  (let* ((magent-session-directory (make-temp-file "magent-cwd-" t))
         (scope (file-truename (expand-file-name "project" magent-session-directory)))
         (sub (expand-file-name "sub/" scope))
         (magent-project-root-function (lambda () scope))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (id "cwd-test")
         (magent-project-instruction-file-names '("AGENTS.md"))
         (magent-project-instructions-max-bytes 1024)
         (session (magent-session-create :id id))
         (client (magent-acp-make-client (current-buffer)))
         context result moved)
    (unwind-protect
        (progn
          (make-directory sub t)
          (with-temp-file (expand-file-name "mark" scope) (insert "root-marker"))
          (with-temp-file (expand-file-name "mark" sub) (insert "sub-marker"))
          (with-temp-file (expand-file-name "AGENTS.md" scope) (insert "project"))
          (with-temp-file (expand-file-name "AGENTS.md" sub) (insert "subdirectory"))
          (magent-acp--bind-client-session client (magent-runtime-session-register scope session))
          (cl-letf (((symbol-function 'magent-acp--notify-available-commands) #'ignore)
                    ((symbol-function 'magent-acp--notify-session-info) #'ignore)
                    ((symbol-function 'magent-runtime-queue-submit)
                     (lambda (submission _start)
                       (setq context (magent-runtime-submission-request-context submission)))))
            (funcall (map-elt client :change-workspace) client id sub
                     (lambda () (setq moved t)) #'ert-fail)
            (should moved)
            ;; Delivery can occur outside the conversation buffer.
            (let ((default-directory (file-name-as-directory scope)))
              (magent-acp--handle-request
               client `((:method . "session/prompt")
                        (:params . ((sessionId . ,id)
                                    (prompt . [((type . "text") (text . "test"))]))))
               #'ignore #'ert-fail)))
          (should (equal (magent-request-context-scope context) scope))
          (setf (magent-request-context-project-root context)
                (magent-agent--request-project-root
                 (magent-request-context-origin-context context) context))
          (let* ((magent-tools--request-context context)
                 (file (expand-file-name "mark" sub))
                 (permission-path (magent-tool-orchestrator--canonical-resource "mark" context)))
            (should (file-equal-p scope (magent-tool-orchestrator--project-root context)))
            (should (equal (mapcar (lambda (entry) (plist-get entry :content))
                                   (magent-project-instructions-discover
                                    (magent-request-context-project-root context)
                                    (magent-request-context-origin-context context)))
                           '("project" "subdirectory")))
            (should (equal permission-path file))
            (should-not (magent-agent-loop--resource-identity-error
                         (list :canonical-resource file :file-arg-index 0) context '("mark")))
            (magent-tools--read-file (lambda (value) (setq result value)) "mark" "disk")
            (should (string-match-p "sub-marker" (magent-tool-result-output-string result)))
            (magent-tools--write-file (lambda (value) (setq result value)) "out" "ok" "absent")
            (should (file-exists-p (expand-file-name "out" sub)))
            (should-not (file-exists-p (expand-file-name "out" scope)))
            (when (magent-tools--bash-executable sub)
              (setq result nil)
              (magent-tools--bash (lambda (value) (setq result value)) "pwd")
              (let ((end (+ (float-time) 5)))
                (while (and (not result) (< (float-time) end)) (accept-process-output nil 0.05)))
              (should (file-equal-p sub (string-trim (magent-tool-result-output-string result)))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-workspace-cwd-is-client-local ()
  "Clients sharing the same session ID retain independent working directories."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-cwd-bind-" t))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (id "cwd-bind")
         (session (magent-session-create :id id))
         (a (expand-file-name "a/" magent-session-directory))
         (b (expand-file-name "b/" magent-session-directory))
         (one (magent-acp-make-client (current-buffer)))
         (two (magent-acp-make-client (current-buffer))))
    (unwind-protect
        (cl-letf (((symbol-function 'magent-acp--scope-for-cwd) (lambda (_) 'global))
                  ((symbol-function 'magent-runtime-prepare-context) #'ignore)
                  ((symbol-function 'magent-acp--session-response) #'ignore)
                  ((symbol-function 'magent-acp--notify-available-commands) #'ignore)
                  ((symbol-function 'magent-acp--notify-session-info) #'ignore)
                  ((symbol-function 'magent-runtime-submit)
                   (lambda (_runtime _prompt &rest args) (plist-get args :context))))
          (make-directory a) (make-directory b)
          (magent-runtime-session-register 'global session)
          (cl-labels ((call (client method cwd)
                        (magent-acp--handle-request
                         client `((:method . ,method)
                                  (:params . ((sessionId . ,id) (cwd . ,cwd)
                                              (prompt . [((type . "text") (text . "test"))]))))
                         #'ignore #'ert-fail))
                      (check (client cwd)
                        (let ((context (call client "session/prompt" nil)))
                          (should (equal (plist-get context :working-directory) cwd)))))
            (call one "session/load" a)
            (call two "session/resume" b)
            (check one a)
            (check two b)
            (funcall (map-elt one :change-workspace) one id b #'ignore #'ert-fail)
            (check one b)
            (call one "session/load" a)
            (check one a)
            (check two b)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-workspace-blocks-unfinished-child-jobs ()
  "An idle parent cannot move or replace a session with unfinished children."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-child-move-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (magent-runtime--active-project-scope nil)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (a (expand-file-name "a/" magent-session-directory))
         (sub (expand-file-name "sub/" a))
         (b (expand-file-name "b/" magent-session-directory))
         (id "job-move")
         (client (magent-acp-make-client (current-buffer)))
         (session (magent-session-create :id id :approval-overrides '((bash . allow))))
         (job (magent-agent-job-create :parent-session-id id :agent-name "worker"
                                       :task-name "check" :prompt "test"))
         (runtime (magent-runtime-session-register a session)))
    (unwind-protect
        (cl-letf (((symbol-function 'magent-acp--scope-for-cwd)
                   (lambda (cwd) (if (equal cwd b) b a)))
                  ((symbol-function 'magent-runtime-prepare-context) #'ignore)
                  ((symbol-function 'magent-acp--notify-available-commands) #'ignore)
                  ((symbol-function 'magent-acp--notify-session-info) #'ignore))
          (make-directory sub t) (make-directory b)
          (magent-acp--bind-client-session client runtime a)
          (magent-session-add-agent-job session job)
          (cl-labels ((move (dir)
                        (let (result)
                          (funcall (map-elt client :change-workspace) client id dir
                                   (lambda () (setq result t))
                                   (lambda (msg) (setq result msg)))
                          result)))
            (dolist (status '(queued running waiting))
              (magent-agent-job-set-status job status)
              (should-not (magent-runtime-queue-session-busy-p session))
              (should (string-match-p "child" (funcall (map-elt client :workspace-blocker) client id)))
              (dolist (target (list sub b))
                (should (string-match-p "child" (move target)))
                (should (equal a (magent-acp--client-session-scope client id)))
                (should (magent-session-approval-overrides session)))
              (should-error (magent-runtime-session-fork runtime b) :type 'user-error)
              (should-not (magent-runtime-session-from-id id b)))
            (dolist (status '(completed failed closed cancelled))
              (magent-agent-job-set-status job status)
              (should-not (funcall (map-elt client :workspace-blocker) client id)))
            (should (eq t (move b)))
            ;; A separate user of the previous workspace can start a job.
            (magent-agent-job-set-status job 'running)
            (should (string-match-p "child" (move a)))
            (should (equal b (magent-acp--client-session-scope client id)))
            (should (eq session (magent-session-get-if-present a)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-workspace-preserves-history-and-rolls-back-failures ()
  "A failed switch must leave the original binding and artifacts intact."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-move-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (magent-runtime--active-project-scope nil)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (scope (file-name-as-directory magent-session-directory))
         (id "move-source")
         (source (magent-session-create :id id :approval-overrides '((bash . allow))))
         (runtime (magent-runtime-session-create
                   :id id :scope 'global :magent-session source
                   :effort 'high :pending-skills '(once)))
         (client (magent-acp-make-client (current-buffer)))
         (move (map-elt client :change-workspace))
         (file (expand-file-name (concat id ".json")
                                 (magent-session--scope-storage-directory scope)))
         (magent-tool-result-model-max-length 30)
         (magent-tool-result-model-preview-length 20)
         (payload (make-string 200 ?m))
         failure success)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-acp--scope-for-cwd) (lambda (_) scope))
                  ((symbol-function 'magent-runtime-prepare-context)
                   (lambda (target) (setq magent-runtime--active-project-scope target)))
                  ((symbol-function 'magent-acp--notify-available-commands) #'ignore)
                  ((symbol-function 'magent-acp--notify-session-info) #'ignore))
          (magent-test--record-session-entry source 'user "history")
          (magent-test--record-tool-entry source "move-spill" "bash" '(:command "large")
                                         (magent-test-tool-result payload))
          (magent-test--record-session-entry source 'assistant "done")
          (magent-session-install 'global source)
          (puthash (list 'global id) runtime magent-runtime-api--sessions)
          (magent-acp--bind-client-session client runtime)
          (cl-labels ((attempt ()
                        (setq success nil failure nil)
                        (funcall move client id scope (lambda () (setq success t))
                                 (lambda (err) (setq failure err)))))
            (cl-letf (((symbol-function 'magent-runtime-queue-session-busy-p) (lambda (_) t)))
              (attempt)
              (should (and failure (not success))))
            (make-directory (file-name-directory file) t)
            (with-temp-file file (insert "occupied"))
            (attempt)
            (should (and failure (not success)))
            (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "occupied"))
            (delete-file file)
            (cl-letf (((symbol-function 'magent-session-save-for-session)
                       (lambda (&rest _) (error "Write failed"))))
              (attempt)
              (should (string-match-p "Write failed" failure))
              (should-not success))
            (should-not magent-runtime--active-project-scope)
            (should-not (magent-runtime-session-from-id id scope))
            (should (eq (magent-acp--client-session-scope client id) 'global))
            (attempt)
            (should-not failure)
            (should success)
            (should (equal (magent-acp--client-session-scope client id) scope))
            (let* ((moved (magent-runtime-session-from-id id scope))
                   (loaded (plist-get (magent-session-read-file file) :session))
                   (spill (car (magent-thread-spill-result-ids (magent-session-thread source)))))
              (should (eq (magent-runtime-session-effort moved) 'high))
              (should-not (magent-runtime-session-pending-skills moved))
              (should-not (magent-session-approval-overrides loaded))
              (should (magent-session-approval-overrides source))
              (should (equal (magent-test--session-transcript loaded)
                             (magent-test--session-transcript source)))
              (dolist (where (list 'global scope))
                (should (equal (with-temp-buffer
                                 (insert-file-contents (magent-tool-output-spill-file where id spill))
                                 (buffer-string))
                               payload))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-workspace-roundtrip-retains-progress ()
  "A return brings new turns and artifacts but never restores old grants."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-return-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (magent-runtime--active-project-scope nil)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (a (file-name-as-directory (expand-file-name "a" magent-session-directory)))
         (b (file-name-as-directory (expand-file-name "b" magent-session-directory)))
         (id "round-trip")
         (client (magent-acp-make-client (current-buffer)))
         (source (magent-session-create :id id :approval-overrides '((bash . allow))))
         (magent-tool-result-model-max-length 30)
         (magent-tool-result-model-preview-length 20)
         (payload (make-string 220 ?w)))
    (unwind-protect
        (cl-letf (((symbol-function 'magent-acp--scope-for-cwd) #'identity)
                  ((symbol-function 'magent-runtime-prepare-context) #'ignore)
                  ((symbol-function 'magent-acp--notify-available-commands) #'ignore)
                  ((symbol-function 'magent-acp--notify-session-info) #'ignore))
          (make-directory a) (make-directory b)
          (cl-labels
              ((header (scope)
                 (expand-file-name (concat id ".json") (magent-session--scope-storage-directory scope)))
               (read-back (scope) (plist-get (magent-session-read-file (header scope)) :session))
               (move (scope)
                 (let (ok reason)
                   (funcall (map-elt client :change-workspace) client id scope
                            (lambda () (setq ok t)) (lambda (msg) (setq reason msg)))
                   (unless ok (error "Move failed: %s" reason))
                   (should (equal (magent-acp--client-session-scope client id) scope))
                   (magent-runtime-session-magent-session (magent-runtime-session-from-id id scope)))))
            (magent-acp--bind-client-session client (magent-runtime-session-register a source))
            (magent-test--record-session-entry source 'user "A")
            (magent-test--record-session-entry source 'assistant "one")
            (let* ((second (move b))
                   (image (magent-session-media-store b id "image/png"
                                                      (magent-test--tiny-png-bytes)))
                   (thread (magent-session-thread-ledger second))
                   (turn (magent-thread-create-turn thread "B")))
              (magent-thread-record-user-message-if-needed
               thread (magent-thread-turn-id turn) "B" nil (list :content-blocks (vector image)))
              (magent-test--record-tool-entry second "return-spill" "bash" '(:command "large")
                                             (magent-test-tool-result payload))
              (magent-test--record-session-entry second 'assistant "two")
              ;; Fail at the last rename, after the new ledger and spill have
              ;; been installed.  Both the disk and live target must roll back.
              (let ((rename (symbol-function 'rename-file))
                    (before (magent-session--workspace-revision a id))
                    (spill (car (magent-thread-spill-result-ids (magent-session-thread second))))
                    failed)
                (cl-letf (((symbol-function 'rename-file)
                           (lambda (src dest &optional replace)
                             (when (equal dest (header a))
                               (setq failed t)
                               (error "Cannot publish header"))
                             (funcall rename src dest replace))))
                  (should-error (move a)))
                (should failed)
                (should (equal before (magent-session--workspace-revision a id)))
                (should-not (magent-session-media-file a id image))
                (should-not (file-exists-p
                             (expand-file-name (concat spill ".txt")
                                               (magent-tool-output-spill--directory-path a id))))
                (should (equal b (magent-acp--client-session-scope client id)))
                (should (eq source (magent-session-get-if-present a))))
              (cl-letf (((symbol-function 'magent-runtime-queue-session-busy-p)
                         (lambda (session) (eq session source))))
                (should-error (move a)))
              (let ((back (move a)))
                (should (eq back (magent-session-get-if-present a)))
                (should-not (magent-session-approval-overrides back))
                (should (equal (magent-session--file-digest (magent-session-media-file a id image))
                               (map-elt image 'mediaId)))
                (dolist (directory (magent-session--workspace-assets a id))
                  (should (= (logand #o777 (file-modes directory)) #o700)))
                (should (equal (magent-test--session-transcript (read-back a))
                               (magent-test--session-transcript second)))
                (let ((spill (car (magent-thread-spill-result-ids (magent-session-thread back)))))
                  (should (equal (with-temp-buffer
                                   (insert-file-contents (magent-tool-output-spill-file a id spill))
                                   (buffer-string))
                                 payload)))
                ;; Restart with only the source loaded.  The next return still
                ;; knows which exact workspace revision it may continue.
                (clrhash magent-runtime-api--sessions)
                (clrhash magent-session--scoped-sessions)
                (setq back (read-back a))
                (magent-acp--bind-client-session client (magent-runtime-session-register a back))
                (magent-test--record-session-entry back 'user "A again")
                (magent-test--record-session-entry back 'assistant "three")
                (let ((again (move b)))
                  (should (equal (magent-test--session-transcript back)
                                 (magent-test--session-transcript (read-back b))))
                  (magent-test--record-session-entry back 'user "independent edit")
                  (should-error (move a))
                  (should (equal (magent-acp--client-session-scope client id) b))
                  (magent-session-save-for-session back a t)
                  (should-error (move a))
                  (should (equal (magent-test--session-transcript back)
                                 (magent-test--session-transcript (read-back a))))
                  (should (eq again (magent-runtime-session-magent-session
                                     (magent-runtime-session-from-id id b)))))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-workspace-rollback-preserves-recovery-files ()
  "A second disk error during rollback must not discard the only backup."
  (require 'magent-runtime-api)
  (let* ((magent-session-directory (make-temp-file "magent-recovery-" t))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil)
         (magent-runtime--active-project-scope nil)
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (a (expand-file-name "a/" magent-session-directory))
         (b (expand-file-name "b/" magent-session-directory))
         (id "recovery")
         (source (magent-session-create :id id))
         (first (magent-runtime-session-register a source))
         (files (magent-session--workspace-files a id))
         (rename (symbol-function 'rename-file))
         restoring)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-runtime-prepare-context) #'ignore))
          (make-directory a) (make-directory b)
          (magent-test--record-session-entry source 'user "A")
          (magent-test--record-session-entry source 'assistant "one")
          (let* ((second (magent-runtime-session-fork first b))
                 (before (mapcar #'magent-session--file-digest files)))
            (cl-letf (((symbol-function 'rename-file)
                       (lambda (src dest &optional replace)
                         (cond ((equal dest (nth 2 files))
                                (setq restoring t)
                                (error "Header write failed"))
                               ((and restoring (equal dest (nth 1 files)))
                                (error "Log restore failed"))
                               (t (funcall rename src dest replace))))))
              (let* ((err (should-error (magent-runtime-session-fork second a)
                                        :type 'magent-session-workspace-rollback-error))
                     (backup (expand-file-name (file-name-nondirectory (nth 1 files)) (cadr err))))
                (should (equal (nth 1 before) (magent-session--file-digest backup)))
                (should (equal (car before) (magent-session--file-digest (car files))))
                (should (eq first (magent-runtime-session-from-id id a)))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-runtime-session-fork-allows-busy-source ()
  "Runtime fork snapshots a busy source instead of rejecting it.
The source keeps executing; only its committed turns reach the branch."
  (require 'magent-runtime-api)
  (let* ((source (magent-session-create :id "queue-source"))
         (fork (magent-session-create :id "queue-fork"))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (runtime
          (magent-runtime-session-create
           :id "queue-source" :scope 'global :magent-session source))
         cloned)
    (cl-letf (((symbol-function 'magent-runtime-queue-session-busy-p)
               (lambda (candidate) (eq candidate source)))
              ((symbol-function 'magent-session-fork)
               (lambda (&rest _args) (setq cloned t) fork))
              ((symbol-function 'magent-tool-output-spill-fork-session)
               (lambda (&rest _args) t))
              ((symbol-function 'magent-session-save-for-session)
               (lambda (&rest _args) t)))
      (let ((forked (magent-runtime-session-fork runtime)))
        (should cloned)
        (should (equal (magent-runtime-session-id forked) "queue-fork"))))))

(ert-deftest magent-test-runtime-session-fork-rolls-back-new-artifacts ()
  "A failed durable save removes only the new fork artifacts."
  (require 'magent-runtime-api)
  (let* ((source (magent-session-create :id "rollback-source"))
         (fork (magent-session-create :id "rollback-fork"))
         (runtime
          (magent-runtime-session-create
           :id "rollback-source" :scope 'global :magent-session source))
         cleared spill-deleted)
    (cl-letf (((symbol-function 'magent-runtime-queue-session-busy-p)
               (lambda (_session) nil))
              ((symbol-function 'magent-session-fork)
               (lambda (_source _scope) fork))
              ((symbol-function 'magent-thread-spill-result-ids)
               (lambda (_thread) '("result-one")))
              ((symbol-function 'magent-tool-output-spill-fork-session)
               (lambda (&rest _args) t))
              ((symbol-function 'magent-session-save-for-session)
               (lambda (&rest _args) (error "disk full")))
              ((symbol-function 'magent-session-clear)
               (lambda (session scope)
                 (setq cleared (list session scope))))
              ((symbol-function 'magent-tool-output-spill-delete-session)
               (lambda (scope id)
                 (setq spill-deleted (list scope id)))))
      (should-error (magent-runtime-session-fork runtime)))
    (should (equal cleared (list fork 'global)))
    (should (equal spill-deleted '(global "rollback-fork")))))

(ert-deftest magent-test-runtime-session-options-survive-session-load ()
  "Session options persist and are restored by a later `session/load'.
Agent Chat and agent-shell both treat these as session state, so a reloaded
conversation must not silently return to the default agent or model policy."
  (require 'magent-runtime-api)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (gptel--known-backends nil)
         (backend (gptel-make-openai "Persistence Provider" :key "key"
                                     :models '(persisted-model)))
         (gptel-backend backend)
         (gptel-model 'persisted-model)
         (agent (magent-agent-info-create
                 :name "build" :mode 'primary :description "Build"))
         (descriptor
          (cl-find backend (magent-sampling-gptel-model-catalog)
                   :key #'magent-model-descriptor-backend))
         (session (magent-test--session-with-transcript
                   "options-session" '((user "Remember my settings"))))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (runtime-session
          (magent-runtime-session-create
           :id "options-session" :scope 'global :magent-session session)))
    (unwind-protect
        (progn
          (magent-session-set-agent session agent)
          (magent-runtime-api--persist-agent-option runtime-session)
          (magent-runtime-session-set-model-route
           runtime-session
           (magent-sampling-gptel-descriptor-route descriptor 'session))
          (magent-runtime-session-set-effort runtime-session 'high)
          (magent-runtime-session-set-thinking runtime-session 'enabled)
          (magent-runtime-session-set-capabilities-enabled runtime-session nil)
          (cl-letf (((symbol-function 'magent-session-save-deferred-for-session)
                     (lambda (&rest _args) nil)))
            (magent-session-save-for-session session 'global))
          (should (equal (magent-session-metadata-value session 'agent-name)
                         "build"))
          (should (equal (magent-session-metadata-value session 'effort)
                         "high"))
          (let* ((loaded (magent-session-read-file
                          (expand-file-name "global/options-session.json"
                                            magent-session-directory)))
                 (restored
                  (magent-runtime-api--wrap-session
                   (plist-get loaded :session) 'global)))
            (should (equal (magent-runtime-session-agent-name restored)
                           "build"))
            (should (equal (magent-model-route-model
                            (magent-runtime-session-model-route restored))
                           'persisted-model))
            (should (eq (magent-runtime-session-effort restored) 'high))
            (should (eq (magent-runtime-session-thinking restored) 'enabled))
            (should-not (magent-runtime-session-capabilities-enabled-p
                         restored))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-runtime-session-restores-unknown-options-safely ()
  "An unavailable saved model is skipped instead of failing the load."
  (require 'magent-runtime-api)
  (let* ((session (magent-test--session-with-transcript
                   "stale-options" '((user "Stale settings"))
                   '((model-id . "gptel/Gone/gone-model"))))
         (runtime-session
          (magent-runtime-session-create
           :id "stale-options" :scope 'global :magent-session session)))
    (cl-letf (((symbol-function 'magent-sampling-gptel-model-descriptor)
               (lambda (_id) nil)))
      (magent-runtime-api--restore-options runtime-session))
    (should-not (magent-runtime-session-model-route runtime-session))))

(defconst magent-test--tiny-png-base64
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFAAH/q842iQAAAABJRU5ErkJggg=="
  "Base64 of a one-pixel PNG used by inline image tests.")

(defun magent-test--tiny-png-bytes ()
  "Return the decoded one-pixel PNG fixture."
  (base64-decode-string magent-test--tiny-png-base64))

(defun magent-test--prompt-entry-media (entry)
  "Return ENTRY's media parts, tolerating a plain text prompt entry."
  (and (consp entry)
       (listp (cdr entry))
       (plist-get (cddr entry) :media)))

(defun magent-test--image-prompt (text)
  "Return an ACP prompt with TEXT and one inline PNG image."
  (vector (list (cons 'type "text") (cons 'text text))
          (list (cons 'type "image")
                (cons 'mimeType "image/png")
                (cons 'data magent-test--tiny-png-base64))))

(ert-deftest magent-test-acp-inline-image-materializes-to-session-media ()
  "ACP inline images become small durable references plus a private file."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-images-" t))
         (session (magent-session-create :id "image-session"))
         (runtime-session
          (magent-runtime-session-create
           :id "image-session" :scope 'global :magent-session session))
         (input (magent-acp--prompt-input (magent-test--image-prompt "look"))))
    (unwind-protect
        (progn
          (should (member "[Attached image: image/png]"
                          (split-string (plist-get input :display-text)
                                        "\n")))
          (should (= (length (plist-get input :image-blocks)) 1))
          (should-not (plist-get input :resource-blocks))
          (let* ((materialized (magent-acp--materialize-images
                                input runtime-session))
                 (blocks (append (plist-get materialized :content-blocks) nil))
                 (image (car (cl-remove-if-not
                              (lambda (block)
                                (equal (map-elt block 'type) "image"))
                              blocks))))
            (should (equal (map-elt image 'type) "image"))
            (should (map-elt image 'mediaId))
            (should-not (map-elt image 'data))
            (should (file-regular-p
                     (magent-session-media-file 'global "image-session" image)))
            ;; The display text and image labels survive materialization.
            (should (string-match-p
                     "\\[Attached image: image/png\\]"
                     (plist-get materialized :display-text)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-inline-image-rejects-invalid-payloads ()
  "Invalid, oversized, or remote image payloads fail before any write."
  (require 'magent-acp)
  (let ((magent-session-directory (make-temp-file "magent-images-" t))
        (magent-inline-image-max-bytes 8))
    (unwind-protect
        (dolist (case `((unsupported-mime
                         . [((type . "image")
                             (mimeType . "image/tiff")
                             (data . ,magent-test--tiny-png-base64))])
                        (empty-payload
                         . [((type . "image")
                             (mimeType . "image/png")
                             (data . ""))])
                        (mismatched-data
                         . [((type . "image")
                             (mimeType . "image/png")
                             (data . ,(base64-encode-string "not a png")))] )
                        (remote-uri
                         . [((type . "image")
                             (mimeType . "image/png")
                             (uri . "https://example.com/a.png"))])
                        (oversized
                         . [((type . "image")
                             (mimeType . "image/png")
                             (data . ,magent-test--tiny-png-base64))])))
          (should-error (magent-acp--prompt-input (cdr case))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-provider-view-attaches-image-media ()
  "A stored image travels as a media part, not as prompt text.
Compaction input drops media because the summarizer only needs text."
  (require 'magent-runtime-api)
  (let* ((magent-session-directory (make-temp-file "magent-images-" t))
         (magent-session--current-scope 'global)
         (session (magent-session-create :id "image-session"))
         (runtime-session
          (magent-runtime-session-create
           :id "image-session" :scope 'global :magent-session session))
         (block (magent-session-media-store
                 'global "image-session" "image/png"
                 (magent-test--tiny-png-bytes))))
    (unwind-protect
        (progn
          (magent-runtime-api--prepare-turn
           runtime-session "look"
           (list :content-blocks
                 (vector (list (cons 'type "text") (cons 'text "look"))
                         block)))
          (let* ((context (magent-session-context-view session 'provider))
                 (prompt-entry
                  (car (cl-remove-if-not (lambda (entry)
                                           (eq (car entry) 'prompt))
                                         context)))
                 (media (magent-test--prompt-entry-media prompt-entry)))
            (should (string-prefix-p "look" (car (cdr prompt-entry))))
            (should (= (length media) 1))
            (should (file-regular-p (plist-get (car media) :media)))
            (should (equal (plist-get (car media) :mime) "image/png"))
            (let* ((compaction
                    (magent-session-context-view session 'compaction))
                   (compaction-entry
                    (car (cl-remove-if-not (lambda (entry)
                                             (eq (car entry) 'prompt))
                                           compaction))))
              (should-not (magent-test--prompt-entry-media compaction-entry)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-steer-image-survives-snapshot-and-old-replies ()
  (let ((magent-session-directory (make-temp-file "magent-steer-images-" t)))
    (unwind-protect
        (magent-test--with-steer-turn
          (setq extra (magent-test--image-prompt "look"))
          (send-extra)
          (emit (magent-sampling-completed-event "before"))
          (should (= 1 (length accepted)))
          (should (= 2 (length requests)))
          (let* ((input (magent-sampling-request-prompt (car requests)))
                 (media (magent-test--prompt-entry-media (nth 2 input))))
            (should (equal (car input) '(prompt . "first")))
            (should (equal (mapcar #'car input) '(prompt response prompt)))
            (should (string-prefix-p "look" (cadr (nth 2 input))))
            (should (= 1 (length media)))
            (should (file-regular-p (plist-get (car media) :media))))
          ;; A late event from the replaced sample cannot close this turn.
          (funcall (magent-sampling-request-callback (cadr requests))
                   (magent-sampling-completed-event "stale"))
          (should-not finished)
          (emit (magent-sampling-completed-event "after"))
          (should finished)
          (let* ((thread (magent-session-thread-ledger session))
                 (snapshot (json-parse-string
                            (magent-json-encode (magent-thread-snapshot-to-alist thread))
                            :object-type 'alist :array-type 'list :null-object nil))
                 (restored (magent-session-create
                            :id id :thread (magent-thread-snapshot-from-alist snapshot))))
            (should (equal (magent-test--provider-context restored)
                           (append (magent-sampling-request-prompt (car requests))
                                   '((response . "after")))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-session-load-replays-inline-images ()
  "Session replay restores the image attachment a frontend originally sent."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-images-" t))
         (session (magent-session-create :id "image-session"))
         (runtime-session
          (magent-runtime-session-create
           :id "image-session" :scope 'global :magent-session session))
         (block (magent-session-media-store
                 'global "image-session" "image/png"
                 (magent-test--tiny-png-bytes)))
         (notifications nil)
         (client (magent-test--acp-client-for-runtime
                  runtime-session
                  (list (lambda (notification)
                          (push notification notifications))))))
    (unwind-protect
        (progn
          (magent-runtime-api--prepare-turn
           runtime-session "look"
           (list :content-blocks
                 (vector (list (cons 'type "text") (cons 'text "look"))
                         block)))
          (let* ((thread (magent-session-thread-ledger session))
                 (item (car (cl-remove-if-not
                             (lambda (candidate)
                               (and (eq (magent-thread-item-type candidate)
                                        'message)
                                    (eq (magent-thread-item-role candidate)
                                        'user)))
                             (magent-thread-all-items thread)))))
            (magent-acp--emit-item-replay client "image-session" item))
          (let ((images
                 (delq nil
                       (mapcar
                        (lambda (notification)
                          (let ((content (map-elt
                                          (map-elt (map-elt notification 'params)
                                                   'update)
                                          'content)))
                            (when (equal (map-elt content 'type) "image")
                              content)))
                        notifications))))
            (should (= (length images) 1))
            (should (equal (map-elt (car images) 'mimeType) "image/png"))
            (should (equal (base64-decode-string (map-elt (car images) 'data))
                           (magent-test--tiny-png-bytes)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-session-fork-copies-inline-images ()
  "A fork keeps the images its copied turns reference."
  (let* ((magent-session-directory (make-temp-file "magent-images-" t))
         (source (magent-session-create :id "image-source"))
         (block (magent-session-media-store
                 'global "image-source" "image/png"
                 (magent-test--tiny-png-bytes))))
    (unwind-protect
        (progn
          (magent-thread-queue-turn
           (magent-session-thread-ledger source) "look" nil
           (list :content-blocks
                 (vector (list (cons 'type "text") (cons 'text "look")) block)))
          (magent-thread-record-user-message-if-needed
           (magent-session-thread-ledger source)
           (magent-thread-turn-id
            (car (magent-thread-turns
                  (magent-session-thread-ledger source))))
           "look" nil
           (list :content-blocks
                 (vector (list (cons 'type "text") (cons 'text "look")) block)))
          (let* ((media-ids (magent-session-media-references
                             (magent-session-thread source)))
                 (fork (magent-session-fork source 'global)))
            (should (= (length media-ids) 1))
            (magent-session-media-fork-session
             'global "image-source" (magent-session-id fork) media-ids)
            (should (file-regular-p
                     (magent-session-media-file
                      'global (magent-session-id fork) block)))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-initialize-advertises-session-capabilities-in-spec-location ()
  "ACP session capabilities appear where conforming frontends read them.
Agent Chat reads only `agentCapabilities.sessionCapabilities', while older
agent-shell releases read the top-level copy, so both must agree."
  (require 'magent-acp)
  (let* ((response (magent-acp--initialize-response))
         (agent-capabilities (map-elt response 'agentCapabilities))
         (nested (map-elt agent-capabilities 'sessionCapabilities))
         (top-level (map-elt response 'sessionCapabilities)))
    (should (eq (map-elt agent-capabilities 'loadSession) t))
    (should (equal nested top-level))
    (dolist (key '(list load resume fork title))
      (should (map-contains-key nested key)))
    (should-not (cdr (assq 'fork nested)))
    (should-not (cdr (assq 'title nested)))))

(ert-deftest magent-test-acp-session-set-title-persists-and-notifies ()
  "ACP `session/set_title' stores, saves, and publishes an explicit title."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (session (magent-test--session-with-transcript
                   "title-session" '((user "First prompt"))))
         (runtime-session
          (magent-runtime-session-create
           :id "title-session" :scope 'global :magent-session session))
         (notifications nil)
         (client (magent-test--acp-client-for-runtime
                  runtime-session
                  (list (lambda (notification)
                          (push notification notifications)))))
         response failure)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'magent-acp--runtime-session-by-id)
                     (lambda (_session-id _scope) runtime-session)))
            (magent-acp--handle-request
             client
             '((:method . "session/set_title")
               (:params . ((sessionId . "title-session")
                           (title . "  Named session  "))))
             (lambda (value) (setq response value))
             (lambda (err) (setq failure err))))
          (should-not failure)
          (should (equal (map-elt response 'title) "Named session"))
          (should (equal (magent-session-metadata-value session 'title)
                         "Named session"))
          (should (equal (magent-session-summary-title session)
                         "Named session"))
          (let* ((file (expand-file-name "global/title-session.json"
                                         magent-session-directory))
                 (saved (magent-session-read-file file)))
            (should (equal (magent-session-summary-title
                            (plist-get saved :session))
                           "Named session")))
          (should (cl-find-if
                   (lambda (notification)
                     (and (equal (map-elt notification 'method) "session/update")
                          (let ((update (map-elt (map-elt notification 'params)
                                                 'update)))
                            (and (equal (map-elt update 'sessionUpdate)
                                        "session_info_update")
                                 (equal (map-elt update 'title)
                                        "Named session")))))
                   notifications)))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-session-set-title-persists-empty-session ()
  "Renaming an untouched session still creates a listable, loadable session."
  (require 'magent-acp)
  (let* ((magent-session-directory (make-temp-file "magent-sessions-" t))
         (session (magent-session-create :id "empty-title"))
         (runtime-session
          (magent-runtime-session-create
           :id "empty-title" :scope 'global :magent-session session)))
    (unwind-protect
        (progn
          (should-not (magent-thread-turns
                       (magent-session-thread-ledger session)))
          (magent-acp--handle-set-title runtime-session "Named before chat")
          (let* ((file (expand-file-name "global/empty-title.json"
                                         magent-session-directory))
                 (loaded (magent-session-read-file file)))
            (should (file-regular-p file))
            (should (equal (magent-session-summary-title
                            (plist-get loaded :session))
                           "Named before chat"))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-acp-session-set-title-rejects-invalid-titles ()
  "ACP `session/set_title' rejects titles a frontend cannot display."
  (require 'magent-acp)
  (dolist (case `((blank . "   ")
                  (multiline . "one\ntwo")
                  (control . "title\0")
                  (non-string . 42)
                  (oversized . ,(make-string 201 ?x))))
    (let ((error-text
           (condition-case err
               (progn (magent-acp--normalized-session-title (cdr case)) nil)
             (error (error-message-string err)))))
      (should error-text))))

(ert-deftest magent-test-acp-loads-fork-without-displacing-busy-source ()
  "A fork-then-load frontend keeps the running source installed.
Agent Chat forks by starting a fresh client, calling `session/fork', and then
loading the fork for history replay; the source conversation must keep running.
A fresh session from disk still replaces the installed session as before."
  (require 'magent-acp)
  (let* ((magent-acp--client-session-scopes
          (make-hash-table :test #'eq :weakness #'key))
         (magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (scope "/project")
         (source-session (magent-session-create :id "acp-source"))
         (fork-session (magent-session-create :id "acp-fork"))
         (source-runtime
          (magent-runtime-session-create
           :id "acp-source" :scope scope :magent-session source-session))
         (fork-runtime
          (magent-runtime-session-create
           :id "acp-fork" :scope scope :magent-session fork-session))
         (client '((:context-buffer . nil)
                   (:notification-handlers . nil)
                   (:request-handlers . nil)))
         response failure)
    (magent-session-install scope source-session)
    (cl-letf (((symbol-function 'magent-runtime-queue-session-busy-p)
               (lambda (session) (eq session source-session)))
              ((symbol-function 'magent-acp--load-candidate)
               (lambda (_id _scope) (list :runtime-session fork-runtime)))
              ((symbol-function 'magent-acp--scope-for-cwd)
               (lambda (_cwd) scope))
              ((symbol-function 'magent-runtime-prepare-context)
               (lambda (_scope) t))
              ((symbol-function 'magent-acp--replay-session)
               (lambda (&rest _args) t))
              ((symbol-function 'magent-acp--available-commands)
               (lambda (&optional _arg) []))
              ((symbol-function 'magent-runtime-session-title)
               (lambda (_session) nil))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) nil)))
      (magent-acp--handle-request
       client
       '((:method . "session/load")
         (:params . ((sessionId . "acp-fork") (cwd . "/project"))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (equal (map-elt response 'sessionId) "acp-fork"))
    (should (eq (magent-session-get-if-present scope) source-session))
    (should (equal (magent-acp--client-session-scope client "acp-fork")
                   scope))))

(ert-deftest magent-test-acp-session-fork-negotiates-and-binds-new-session ()
  "ACP advertises fork only with a working exact-scope request path."
  (require 'magent-acp)
  (let* ((magent-acp--client-session-scopes
          (make-hash-table :test #'eq :weakness 'key))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (source-session (magent-session-create :id "acp-source"))
         (source
          (magent-runtime-session-create
           :id "acp-source" :scope "/project" :magent-session source-session))
         (fork-session (magent-session-create :id "acp-fork"))
         (fork
          (magent-runtime-session-create
           :id "acp-fork" :scope "/project" :magent-session fork-session))
         (client '((:notification-handlers . nil)
                   (:request-handlers . nil)))
         response failure captured)
    (puthash (list "/project" "acp-source") source
             magent-runtime-api--sessions)
    (let* ((capabilities
            (map-elt (magent-acp--initialize-response)
                     'sessionCapabilities))
           (fork-capability (assq 'fork capabilities)))
      (should fork-capability)
      (should-not (cdr fork-capability)))
    (cl-letf (((symbol-function 'magent-session-scope-from-directory)
               (lambda (cwd)
                 (if (equal cwd "/project") "/project" "/other")))
              ((symbol-function 'magent-runtime-session-fork)
               (lambda (runtime-session)
                 (setq captured runtime-session)
                 fork))
              ((symbol-function 'magent-acp--available-commands)
               (lambda (&optional _runtime-session) []))
              ((symbol-function 'magent-runtime-session-title)
               (lambda (_runtime-session) nil))
              ((symbol-function 'magent-agent-registry-primary-agents)
               (lambda (&optional _scope) nil)))
      (magent-acp--handle-request
       client
       '((:method . "session/fork")
         (:params . ((sessionId . "acp-source") (cwd . "/project"))))
       (lambda (value) (setq response value))
       (lambda (err) (setq failure err))))
    (should-not failure)
    (should (eq captured source))
    (should (equal (map-elt response 'sessionId) "acp-fork"))
    (should (equal (magent-acp--client-session-scope client "acp-fork")
                   "/project"))))

(ert-deftest magent-test-acp-session-fork-rejects-cross-scope-source ()
  "ACP fork cannot resolve a source session from another cwd scope."
  (require 'magent-acp)
  (let* ((magent-runtime-api--sessions (make-hash-table :test #'equal))
         (source
          (magent-runtime-session-create
           :id "scope-source" :scope "/source"
           :magent-session (magent-session-create :id "scope-source")))
         failure forked)
    (puthash (list "/source" "scope-source") source
             magent-runtime-api--sessions)
    (cl-letf (((symbol-function 'magent-session-scope-from-directory)
               (lambda (_cwd) "/other"))
              ((symbol-function 'magent-runtime-session-fork)
               (lambda (_runtime-session) (setq forked t))))
      (magent-acp--handle-request
       nil
       '((:method . "session/fork")
         (:params . ((sessionId . "scope-source") (cwd . "/other"))))
       #'ignore
       (lambda (err) (setq failure err))))
    (should failure)
    (should-not forked)))

(ert-deftest magent-test-runtime-struct-layouts-match-current-contract ()
  "Runtime structs expose the current request and submission contract."
  (require 'magent-agent-loop)
  (should (= (length (magent-lifecycle-events-context-create)) 6))
  (should (= (length (magent-request-context-create)) 36))
  (should (= (length (magent-agent-loop-create)) 23))
  (should (= (length (magent-runtime-submission-create)) 13)))


(defun magent-test--chat-stream-chunk (backend info delta reason &optional done)
  "Pass chat DELTA, REASON and optional DONE through the real gptel parser."
  (with-temp-buffer
    (insert "data: "
            (magent-json-encode
             (list :choices (vector (list :index 0 :delta delta
                                           :finish_reason (or reason :null)))))
            "\n\n")
    (when done (insert "data: [DONE]\n\n"))
    (goto-char (point-min))
    (gptel-curl--parse-stream backend info)))

(ert-deftest magent-test-chat-stream-preserves-pre-tool-text-in-native-message ()
  "Visible Chat text before a tool call remains in native continuation."
  (require 'magent-sampling-gptel)
  (require 'gptel-openai)
  (magent-sampling-gptel--install-boundary-advice)
  (let* ((backend (gptel-make-openai
                   "deepseek-fixture" :key "fixture"
                   :host "api.deepseek.com"
                   :endpoint "/v1/chat/completions"))
         (state (magent-sampling-gptel--make-state))
         (request (magent-sampling-request-create :stream t))
         (info (list :stream t :backend backend
                     :data (list :messages [])
                     :context
                     (list :magent-sampling-gptel t
                           :magent-native-context (cons request state))))
         (text (magent-test--chat-stream-chunk
                backend info '(:content "Inspecting the adapter.") nil)))
    ;; gptel delivers the parser result to Magent before parsing the next
    ;; stream chunk, so preserve that real callback order in the fixture.
    (magent-sampling-gptel--callback request state nil text info)
    (magent-test--chat-stream-chunk
     backend info
     '(:tool_calls
       [(:index 0 :id "call_1" :type "function"
         :function (:name "read_file" :arguments "{\"path\":\"README.org\"}"))])
     "tool_calls" t)
    (let* ((messages (plist-get (plist-get info :data) :messages))
           (assistant (aref messages 0)))
      (should (= (length messages) 1))
      (should (equal (plist-get assistant :role) "assistant"))
      (should (equal (plist-get assistant :content)
                     "Inspecting the adapter."))
      (should (= (length (plist-get assistant :tool_calls)) 1)))))

(ert-deftest magent-test-chat-stream-requires-model-completion ()
  "Clean transport EOF cannot complete truncated text or dispatch partial tools."
  (require 'magent-sampling-gptel)
  (magent-sampling-gptel--install-boundary-advice)
  (dolist (case '(((:role "assistant" :content :null :reasoning_content "") nil nil error)
                  ((:content "Partial answer") nil nil error)
                  ((:tool_calls [(:index 0 :id "call_1" :type "function"
                                  :function (:name "read_file" :arguments "{\"path\":"))]) nil nil error)
                  ((:tool_calls [(:index 0 :id "call_1" :type "function"
                                  :function (:name "read_file" :arguments "{\"path\":\"a\"}"))]) "tool_calls" nil error)
                  ((:content "Truncated answer") "length" t error)
                  ((:content "Done") "stop" t completed)))
    (let* ((events nil)
           (backend (gptel-make-openai "stream-fixture" :key "fixture" :host "fixture.invalid"))
           (request (magent-sampling-request-create
                     :stream t :callback (lambda (event) (push event events))))
           (state (magent-sampling-gptel--make-state))
           (buffer (generate-new-buffer " *magent-chat-stream-test*"))
           (info (list :stream t :backend backend :http-status "200"
                       :context (list :magent-native-context (cons request state))))
           (fsm (gptel-make-fsm :info info)))
      (unwind-protect
          (progn
            (puthash :sample-input '(:messages []) state)
            (magent-sampling-gptel--callback
             request state buffer
             (magent-test--chat-stream-chunk backend info (nth 0 case) (nth 1 case) (nth 2 case))
             info)
            (magent-sampling-gptel--callback request state buffer t info fsm)
            (when (or (nth 1 case) (stringp (plist-get (car case) :content)))
              (should-not (magent-sampling-event-continuation (car events))))
            ;; gptel can still attempt a tool callback during sentinel cleanup.
            (magent-sampling-gptel--callback
             request state buffer '(tool-call (nil nil nil (:name "read_file"))) info)
            (should (eq (magent-sampling-event-type (car events)) (nth 3 case)))
            (should-not (cl-find 'tool-call events :key #'magent-sampling-event-type))
            (when (eq (nth 3 case) 'error)
              (should (eq (plist-get (magent-sampling-event-metadata (car events)) :reason)
                          'incomplete-response)))
            (should-not (buffer-live-p buffer)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun magent-test--chat-retry-scenario (retry-limit finish &optional sampling-limit curl-exit)
  "Run a local tool followed by truncated streams and optional FINISH.
RETRY-LIMIT bounds retries; SAMPLING-LIMIT bounds all requests.
CURL-EXIT simulates that exit code through gptel's real process sentinel."
  (let* ((gptel-backend (gptel-make-openai "chat-continuation" :key "fixture" :host "fixture.invalid"))
         (gptel-model 'gpt-4o)
         (gptel-use-curl t)
         (gptel-log-level nil)
         (magent-stream-retry-limit retry-limit)
         (magent-max-sampling-requests (or sampling-limit 0))
         (session (magent-session-create :id "chat-truncation"))
         notices inputs (tool-count 0)
         (context (magent-request-context-create
                   :session session :scope 'global
                   :observer (lambda (event)
                               (when (eq (plist-get event :type) 'sampling-retry)
                                 (push event notices)))))
         (tool (gptel-make-tool :name "read_tool_output" :description "Read fixture"
                                :function (lambda () (cl-incf tool-count)
                                            (magent-test-tool-result "Saved output"))))
         (original-run-at-time (symbol-function 'run-at-time))
         (request-count 0) result)
    (cl-letf (((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _) (list tool)))
              ((symbol-function 'run-at-time)
               (lambda (delay repeat function &rest args)
                 (apply original-run-at-time
                        (if (memq delay '(1 2)) 0.01 delay) repeat function args)))
              ((symbol-function 'gptel-curl-get-response)
               (lambda (fsm)
                 ;; Deliver after WAIT runs its hooks in the request buffer,
                 ;; as real curl does; synchronous completion can kill it early.
                 (run-at-time
                  0 nil
                  (lambda ()
                    (cl-incf request-count)
                    (gptel--fsm-transition fsm 'TYPE)
                    (let* ((info (gptel-fsm-info fsm))
                           (callback (plist-get info :callback)))
                      (push (copy-tree (plist-get info :data) t) inputs)
                      (plist-put info :http-status "200")
                      (cond
                       ((= request-count 1)
                          (progn
                            (funcall callback
                                     (magent-test--chat-stream-chunk
                                      gptel-backend info '(:content "Inspecting saved output.") nil) info)
                            (funcall callback
                                     (magent-test--chat-stream-chunk
                                      gptel-backend info
                                      '(:tool_calls [(:index 0 :id "call_1" :type "function"
                                                      :function (:name "read_tool_output" :arguments "{}"))])
                                      "tool_calls" t) info)))
                       ((and finish (> request-count 2))
                        (funcall callback
                                 (magent-test--chat-stream-chunk
                                  gptel-backend info '(:content "Done.") "stop" t) info))
                       (t
                        ;; Matches the observed response: only an empty initial chunk.
                        (funcall callback
                                 (magent-test--chat-stream-chunk
                                  gptel-backend info
                                  '(:role "assistant" :content :null :reasoning_content "Inspecting a possible fix.") nil) info)
                        (when curl-exit
                          (funcall callback
                                   (magent-test--chat-stream-chunk
                                    gptel-backend info
                                    '(:tool_calls [(:index 0 :id "unfinished_call" :type "function"
                                                    :function (:name "read_tool_output" :arguments "{\"id\":"))])
                                    nil) info))))
                      (if (and curl-exit (> request-count 1)
                               (not (and finish (> request-count 2))))
                          (let ((process-buffer (generate-new-buffer " *magent-curl-exit*"))
                                (gptel--request-alist (list (cons 'fixture-process (list fsm)))))
                            (cl-letf (((symbol-function 'process-buffer) (lambda (_) process-buffer))
                                      ((symbol-function 'process-exit-status) (lambda (_) curl-exit)))
                              (gptel-curl--stream-cleanup 'fixture-process "exited")))
                        (funcall callback t info)
                        (gptel--fsm-transition fsm)))))))
              ((symbol-function 'gptel-request)
               (lambda (_prompt &rest kwargs)
                 (let ((fsm (plist-get kwargs :fsm)))
                   (setf (gptel-fsm-info fsm)
                         (list :backend gptel-backend :model gptel-model
                               :buffer (plist-get kwargs :buffer)
                               :stream t :tools gptel-tools
                               :context (plist-get kwargs :context)
                               :data (list :messages [])
                               :callback (plist-get kwargs :callback)))
                   (gptel--fsm-transition fsm 'WAIT)))))
      (magent-test--run-turn
       "Inspect saved output" (lambda (value) (setq result value))
       (magent-agent-info-create :name "build" :permission '(("*" . allow)))
       nil nil nil nil nil nil context)
      (let ((deadline (+ (float-time) 3)))
        (while (and (not result) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should result))
    (list :requests request-count :tool-count tool-count :result result :session session
          :notices (reverse notices) :inputs (reverse inputs))))

(ert-deftest magent-test-chat-stream-truncation-after-synchronous-tool ()
  "Disabling retries preserves the goal and tool without another request."
  (let* ((run (magent-test--chat-retry-scenario 0 nil))
         (result (plist-get run :result))
         (session (plist-get run :session)))
    (should (= (plist-get run :requests) 2))
    (should (eq (magent-execution-result-status result) 'failed))
    (should (eq (plist-get (magent-execution-result-metadata result) :reason) 'incomplete-response))
    (let* ((turn (car (magent-thread-turns (magent-session-thread-ledger session))))
           (items (magent-thread-turn-items turn)))
      (should (eq (magent-thread-turn-status turn) 'failed))
      (should (cl-find-if (lambda (item) (and (eq (magent-thread-item-type item) 'tool)
                                             (eq (magent-thread-item-status item) 'completed))) items))
      (should (equal (plist-get (magent-thread-item-metadata (car (last items))) :reason)
                     "incomplete-response")))
    (should (equal (mapcar #'car (magent-session-context-view session 'provider))
                   '(prompt response tool)))))

(ert-deftest magent-test-chat-retry-preserves-input-and-tools ()
  "A retry repeats identical provider input, with one tool execution and notice."
  (let* ((run (magent-test--chat-retry-scenario 2 t))
         (session (plist-get run :session)))
    (should (= (plist-get run :requests) 3))
    (should (= (plist-get run :tool-count) 1))
    (should (= (length (plist-get run :notices)) 1))
    (should (equal (nth 1 (plist-get run :inputs)) (nth 2 (plist-get run :inputs))))
    (should (magent-execution-result-completed-p (plist-get run :result)))
    (should (equal (magent-execution-result-content-string (plist-get run :result)) "Done."))
    (should (equal (mapcar #'car (magent-session-context-view session 'provider))
                   '(prompt response tool response)))
    (should (= (cl-count 'notice (magent-thread-all-items (magent-session-thread-ledger session))
                         :key #'magent-thread-item-type) 1))))

(ert-deftest magent-test-chat-retry-is-bounded-by-both-limits ()
  "Repeated truncation obeys retry and total sampling limits without rerunning tools."
  (dolist (case '((2 nil 4 2 incomplete-response) (2 2 2 0 sampling-limit)))
    (dolist (curl-exit '(nil 18))
      (let* ((run (magent-test--chat-retry-scenario (nth 0 case) nil (nth 1 case) curl-exit))
             (result (plist-get run :result)))
        (should (= (plist-get run :requests) (nth 2 case)))
        (should (= (plist-get run :tool-count) 1))
        (should (= (length (plist-get run :notices)) (nth 3 case)))
        (should (eq (magent-execution-result-status result) 'failed))
        (should (eq (plist-get (magent-execution-result-metadata result) :reason) (nth 4 case)))))))

(ert-deftest magent-test-chat-curl18-blocks-partial-tool-before-retry ()
  "Nonzero curl cleanup cannot dispatch partial tools or alter retry input."
  (let* ((run (magent-test--chat-retry-scenario 2 t nil 18))
         (items (magent-thread-all-items
                 (magent-session-thread-ledger (plist-get run :session)))))
    (should (magent-execution-result-completed-p (plist-get run :result)))
    (should (= (plist-get run :requests) 3))
    (should (= (plist-get run :tool-count) 1))
    (should (= (cl-count 'tool items :key #'magent-thread-item-type) 1))
    (should (= (length (plist-get run :notices)) 1))
    (should (equal (nth 1 (plist-get run :inputs)) (nth 2 (plist-get run :inputs))))))

(ert-deftest magent-test-chat-curl-errors-stay-terminal-without-partial-tools ()
  "Disabling retries or another curl error must not execute partial tools."
  (dolist (case '((0 18 incomplete-response) (2 22 nil) (2 60 nil)))
    (let* ((run (magent-test--chat-retry-scenario (nth 0 case) t nil (nth 1 case)))
           (result (plist-get run :result))
           (items (magent-thread-all-items
                   (magent-session-thread-ledger (plist-get run :session)))))
      (should (eq (magent-execution-result-status result) 'failed))
      (should (= (plist-get run :requests) 2))
      (should-not (plist-get run :notices))
      (should (= (cl-count 'tool items :key #'magent-thread-item-type) 1))
      (should (= (plist-get (magent-execution-result-metadata result) :curl-exit-code)
                 (nth 1 case)))
      (should (eq (plist-get (magent-execution-result-metadata result) :reason)
                  (nth 2 case))))))

(ert-deftest magent-test-chat-curl18-retry-eligibility ()
  "Partial transfer never overrides output, finish reasons or provider errors."
  (dolist (case '(("Partial answer" nil nil "200")
                  (nil "length" nil "200") (nil "tool_calls" nil "200")
                  (nil "stop" nil "200")
                  (nil nil (:message "Access denied") "200")
                  (nil nil (:message "Invalid request") "400")))
    (let* ((state (magent-sampling-gptel--make-state))
           (buffer (generate-new-buffer " *magent-curl18-ineligible*"))
           (info (list :stream t :http-status (nth 3 case) :magent-curl-exit-code 18
                       :error "Curl failed with exit code 18"
                       :magent-provider-error (nth 2 case)))
           (fsm (gptel-make-fsm :info info))
           events
           (request (magent-sampling-request-create
                     :callback (lambda (event) (push event events)))))
      (unwind-protect
          (progn
            (puthash :sample-input '(:messages []) state)
            (puthash :chat-stream t state)
            (puthash :chat-finish-reason (nth 1 case) state)
            (when (nth 0 case) (puthash :text-chunks (list (nth 0 case)) state))
            (magent-sampling-gptel--callback request state buffer nil info fsm)
            (should (= (length events) 1))
            (should (eq (magent-sampling-event-type (car events)) 'error))
            (should-not (magent-sampling-event-continuation (car events)))
            (when (nth 2 case)
              (should (equal (magent-sampling-event-message (car events))
                             (plist-get (nth 2 case) :message)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest magent-test-chat-retry-cancel-cleans-up-timer ()
  "Killing the provider request cancels its retry and suppresses late callbacks."
  (let* ((state (magent-sampling-gptel--make-state))
         (buffer (generate-new-buffer " *magent-retry-cancel*"))
         (info (list :data '(:messages []) :stream t))
         (fsm (gptel-make-fsm :info info))
         events
         (request (magent-sampling-request-create
                   :callback (lambda (event)
                               (push event events)
                               (when-let* ((continuation (magent-sampling-event-continuation event)))
                                 (funcall continuation)
                                 (funcall continuation))))))
    (unwind-protect
        (progn
          (puthash :chat-stream t state)
          (puthash :sample-input '(:messages []) state)
          (magent-sampling-gptel--report-incomplete-stream request state buffer info fsm)
          (let ((timer (gethash :retry-timer state)))
            (should (timerp timer))
            (should (memq timer timer-list))
            (magent-sampling-gptel--callback request state buffer t info fsm)
            (should (= (length events) 1))
            (magent-agent-loop--abort-request-handle buffer)
            (should-not (buffer-live-p buffer))
            (should-not (gethash :retry-timer state))
            (should-not (memq timer timer-list))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest magent-test-chat-stream-provider-error-is-not-retried ()
  "An HTTP-200 SSE error remains the provider error, with no retry offered."
  (let* ((backend (gptel-make-openai "error-fixture" :host "fixture.invalid" :key "fixture"))
         (state (magent-sampling-gptel--make-state))
         (buffer (generate-new-buffer " *magent-sse-error*"))
         events
         (request (magent-sampling-request-create :callback (lambda (event) (push event events))))
         (info (list :stream t :backend backend :http-status "200"
                     :context (list :magent-native-context (cons request state))))
         (fsm (gptel-make-fsm :info info)))
    (unwind-protect
        (progn
          (magent-sampling-gptel--install-boundary-advice)
          (puthash :sample-input '(:messages []) state)
          (with-temp-buffer
            (insert "data: {\"error\": {\"message\": \"Access denied\", \"type\": \"authentication_error\"}}\n\n")
            (goto-char (point-min))
            (gptel-curl--parse-stream backend info))
          (magent-sampling-gptel--callback request state buffer t info fsm)
          (should (= (length events) 1))
          (should (eq (magent-sampling-event-type (car events)) 'error))
          (should (equal (magent-sampling-event-message (car events)) "Access denied"))
          (should-not (magent-sampling-event-continuation (car events)))
          (should-not (buffer-live-p buffer)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest magent-test-acp-retry-notice-live-and-replay ()
  "Retry notices render identically live and after ledger restoration."
  (let ((observer (magent-acp--observer nil "retry")) updates)
    (cl-letf (((symbol-function 'magent-acp--notify-agent-message)
               (lambda (_client _session text) (push text updates))))
      (funcall observer '(:type sampling-retry :text "Retrying 1/2."))
      (magent-acp--emit-item-replay
       nil "retry" (magent-thread-item-create :type 'notice :content "Retrying 1/2.")))
    (should (= (length updates) 2))
    (should (equal (car updates) (cadr updates)))))

(defun magent-test--responses-chunk (backend info events)
  "Feed complete SSE EVENTS through the installed gptel BACKEND parser."
  (with-temp-buffer
    (dolist (event events)
      (insert "event: " (plist-get event :type) "\ndata: "
              (magent-json-encode event) "\n\n"))
    (goto-char (point-min))
    (gptel-curl--parse-stream backend info)))

(ert-deftest magent-test-responses-ordered-turn-roundtrip-and-continuation ()
  "Native phases, reasoning and tool calls survive live and saved replay."
  (require 'gptel-openai-responses)
  (let* ((gptel-backend
          (gptel-make-openai-responses
           "ordered" :key "test"
           :models '((magent-ordered-responses-model :capabilities (tool-use reasoning)))))
         (gptel-model 'magent-ordered-responses-model)
         (magent-include-reasoning 'ignore)
         (session (magent-session-create :id "ordered-native"))
         (context (magent-request-context-create :session session :scope 'global))
         (reasoning '(:type "reasoning" :id "rs_1" :summary [(:type "summary_text" :text "Check state.")]
                            :encrypted_content "opaque-token"))
         (commentary '(:type "message" :id "msg_1" :role "assistant" :phase "commentary"
                             :status "completed" :content [(:type "output_text" :text "Inspecting.")]))
         (call '(:type "function_call" :id "fc_1" :call_id "call_1"
                       :name "emacs_read" :arguments "{\"operation\":\"buffers\"}" :status "completed"))
         (final '(:type "message" :id "msg_2" :role "assistant" :phase "final_answer"
                        :status "completed" :content [(:type "output_text" :text "Two buffers.")]))
         (tool (gptel-make-tool :name "emacs_read" :description "Read state"
                               :args '((:name "operation" :type string))
                               :function (lambda (_operation) (magent-test-tool-result "2"))))
         (request-count 0) continued-input result replay-request)
    (cl-letf (((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _) (list tool)))
              ((symbol-function 'magent-tools-approval-policy) (lambda (_) nil))
              ((symbol-function 'gptel--fsm-transition)
               (lambda (fsm target)
                 (should (eq target 'WAIT))
                 (let* ((info (gptel-fsm-info fsm))
                        (callback (plist-get info :callback)))
                   (setq continued-input (copy-sequence (plist-get (plist-get info :data) :input)))
                   (funcall callback
                            (magent-test--responses-chunk
                             gptel-backend info
                             (list (list :type "response.output_item.added" :item final)
                                   '(:type "response.output_text.delta" :item_id "msg_2" :delta "Two buffers.")
                                   (list :type "response.output_item.done" :item final)
                                   (list :type "response.completed"
                                         :response (list :status "completed" :output (vector final))))) info)
                   (funcall callback t info))))
              ((symbol-function 'gptel-request)
               (lambda (prompt &rest kwargs)
                 (cl-incf request-count)
                 (let* ((fsm (plist-get kwargs :fsm))
                        (native (plist-get (plist-get kwargs :context) :magent-native-context))
                        (info (list :backend gptel-backend :model gptel-model
                                    :stream t :tools gptel-tools :context (plist-get kwargs :context)
                                    :callback (plist-get kwargs :callback)
                                    :data (list :input (vconcat (gptel--parse-list gptel-backend prompt))))))
                   (setq replay-request (car native))
                   (setf (gptel-fsm-info fsm) info)
                   (funcall (plist-get kwargs :callback)
                            (magent-test--responses-chunk
                             gptel-backend info
                             (list (list :type "response.output_item.done" :item reasoning)
                                   (list :type "response.output_item.added" :item commentary)
                                   '(:type "response.output_text.delta" :item_id "msg_1" :delta "Inspecting.")
                                   (list :type "response.output_item.done" :item commentary)
                                   (list :type "response.output_item.done" :item call)
                                   (list :type "response.completed"
                                         :response (list :status "completed" :output (vector reasoning commentary call))))) info)
                   (magent-sampling-gptel--handle-tool-use (cdr native) fsm)))))
      (magent-test--run-turn "Count buffers" (lambda (value) (setq result value))
                             nil nil nil nil nil nil nil context))
    (should (= request-count 1))
    (should (magent-execution-result-completed-p result))
    (should (equal (magent-execution-result-content-string result) "Two buffers."))
    (should (equal (seq-subseq continued-input 1 4) (vector reasoning commentary call)))
    (should (equal (plist-get (aref continued-input 4) :type) "function_call_output"))
    (let* ((thread (magent-session-thread-ledger session))
           (snapshot (json-parse-string (magent-json-encode (magent-thread-snapshot-to-alist thread))
                                        :object-type 'alist :array-type 'list :null-object nil))
           (restored (magent-session-create :id "ordered-native"
                                           :thread (magent-thread-snapshot-from-alist snapshot)))
           (messages (cl-remove-if-not (lambda (item) (eq (magent-thread-item-role item) 'assistant))
                                      (magent-thread-all-items (magent-session-thread-ledger restored))))
           (prompt (magent-session-context-view restored 'provider))
           (magent-sampling-gptel--replay-request replay-request)
           (wire (gptel--parse-list gptel-backend prompt)))
      (should (equal (mapcar #'magent-thread-item-content messages) '("Inspecting." "Two buffers.")))
      (should (equal (mapcar #'magent-thread-item-phase messages) '(commentary final_answer)))
      (should (equal (vconcat (butlast wire)) continued-input))
      (should (equal (car (last wire)) final))
      (should (equal (mapcar #'car (magent-session-context-view restored 'compaction))
                     '(prompt response tool response)))
      ;; Changing route strips opaque provider items and uses visible history.
      (let ((other (gptel-make-openai-responses "other" :key "test")))
        (should (equal (mapcar (lambda (item) (or (plist-get item :type) (plist-get item :role)))
                              (gptel--parse-list other prompt))
                       '("user" "assistant" "function_call" "function_call_output" "assistant")))))))

(ert-deftest magent-test-responses-nonstream-preserves-phase-and-empty-final ()
  "Nonstream commentary never becomes a final answer, and items stay intact."
  (require 'gptel-openai-responses)
  (let* ((backend (gptel-make-openai-responses "nonstream" :key "test"))
         (state (magent-sampling-gptel--make-state))
         events
         (request (magent-sampling-request-create :backend backend :model 'gpt-5
                                                 :callback (lambda (event) (push event events))))
         (info (list :backend backend :data (list :input [])
                     :context (list :magent-sampling-gptel t :magent-native-context (cons request state))))
         (item '(:type "message" :id "msg_1" :role "assistant" :phase "commentary"
                       :content [(:type "output_text" :text "Working.")])))
    (magent-sampling-gptel--install-boundary-advice)
    (gptel--parse-response backend (list :status "completed" :output (vector item)) info)
    (magent-sampling-gptel--emit-completed-or-textual-tool-calls request state info "Working.")
    (should (equal (mapcar #'magent-sampling-event-type (reverse events))
                   '(message-start text-delta message-end provider-item completed)))
    (should (equal (magent-sampling-event-text (car events)) ""))
    (should (equal (plist-get (plist-get info :data) :input) (vector item)))))

(ert-deftest magent-test-plan-validation-persistence-and-acp ()
  "Plans validate before mutation and replay identically through ACP."
  (require 'magent-acp)
  (let* ((session (magent-session-create :id "plan-roundtrip"))
         (thread (magent-session-thread-ledger session))
         (turn (magent-thread-create-turn thread "Fix failure"))
         (context (magent-request-context-create :session session :scope 'global
                                                 :turn-id (magent-thread-turn-id turn)))
         (magent-tools--request-context context)
         (updates nil)
         (observer (magent-acp--observer nil "plan-roundtrip")))
    (setf (magent-request-context-observer context) observer)
    (cl-letf (((symbol-function 'magent-acp--session-update)
               (lambda (_client _session update) (push update updates))))
      (should (magent-tool-result-success-p
               (magent-tools--update-plan
                [(:step "Find cause" :status "in_progress") (:step "Verify fix" :status "pending")]
                "Reproduce first")))
      (should (= (length (magent-thread-turn-items turn)) 1))
      (let* ((item (car (magent-thread-turn-items turn)))
             (restored (magent-thread-item-from-alist
                        (json-parse-string (magent-json-encode (magent-thread-item-to-alist item))
                                           :object-type 'alist :array-type 'array :null-object nil))))
        (magent-acp--emit-item-replay nil "plan-roundtrip" restored)
        (should (equal (car updates) (cadr updates))))
      (dolist (invalid '(nil "text" [(:step "" :status "pending")]
                        [(:step "X" :status "blocked")]
                        [(:step "X" :status "in_progress") (:step "Y" :status "in_progress")]))
        (should-error (magent-tools--update-plan invalid))
        (should (= (length (magent-thread-turn-items turn)) 1))))
    (let ((magent-tools--request-context nil))
      (should-error (magent-tools--update-plan [(:step "X" :status "pending")])))))

(ert-deftest magent-test-history-trimming-retains-whole-turn-and-error-text ()
  "Many progress messages cannot orphan tools or erase a legitimate answer."
  (let* ((session (magent-session-create))
         (thread (magent-session-thread-ledger session)))
    (magent-test--record-session-entry session 'user "Old goal")
    (magent-test--record-session-entry session 'assistant "Old answer")
    (let* ((turn (magent-thread-create-turn thread "Current goal"))
           (id (magent-thread-turn-id turn)))
      (magent-thread-record-user-message-if-needed thread id "Current goal")
      (dotimes (_ 5) (magent-thread-record-message thread id 'assistant "Progress" 'commentary))
      (magent-thread-record-message thread id 'assistant "Error: is the prefix printed by this program." 'final_answer)
      (magent-thread-complete-turn thread id)
      (should (equal (magent-session--trim-thread-turns (magent-thread-turns thread) 2) (list turn)))
      (should (= (length (magent-thread-turn-items turn)) 7))
      (should (equal (cdr (car (last (magent-test--provider-context session))))
                     "Error: is the prefix printed by this program.")))))


(ert-deftest magent-test-responses-incomplete-response-fails-sampling ()
  "A truncated response is not completion, even when it contains final text."
  (require 'gptel-openai-responses)
  (let* ((backend (gptel-make-openai-responses "incomplete" :key "test"))
         (state (magent-sampling-gptel--make-state))
         events
         (request (magent-sampling-request-create :backend backend :model 'gpt-5
                                                 :callback (lambda (event) (push event events))))
         (info (list :backend backend :data (list :input [])
                     :context (list :magent-sampling-gptel t :magent-native-context (cons request state))))
         (item '(:type "message" :id "partial" :role "assistant" :phase "final_answer"
                       :content [(:type "output_text" :text "Part of answer")])))
    (magent-sampling-gptel--install-boundary-advice)
    (magent-test--responses-chunk
     backend info (list (list :type "response.incomplete"
                              :response (list :status "incomplete" :output (vector item)))))
    (magent-sampling-gptel--emit-completed-or-textual-tool-calls request state info "Part of answer")
    (should (eq (magent-sampling-event-type (car events)) 'error))
    (should (eq (plist-get (magent-sampling-event-metadata (car events)) :reason) 'incomplete-response))
    (let ((count (length events)))
      (magent-sampling-gptel--callback request state nil '(tool-call . nil) info)
      (should (= (length events) count)))
    (should-not (seq-find (lambda (event) (eq (magent-sampling-event-type event) 'completed)) events))))

(ert-deftest magent-test-responses-interrupted-call-replay-and-endpoint-change ()
  "Replay repairs unanswered calls and never forwards native state to a new endpoint."
  (require 'gptel-openai-responses)
  (let* ((backend (gptel-make-openai-responses "interrupted" :key "test"))
         (request (magent-sampling-request-create :backend backend :model 'gpt-5))
         (magent-sampling-gptel--replay-request request)
         (item '(:type "function_call" :id "fc" :call_id "call" :name "emacs_read"
                       :arguments "{}"))
         (prompt (list '(prompt . "Inspect")
                       (cons 'provider (magent-sampling-gptel--native-metadata request item)))))
    (magent-sampling-gptel--install-boundary-advice)
    (let ((wire (gptel--parse-list backend prompt)))
      (should (= (length wire) 3))
      (should (equal (nth 1 wire) item))
      (should (equal (plist-get (nth 2 wire) :call_id) "call"))
      (should (string-match-p "No result was recorded" (plist-get (nth 2 wire) :output))))
    (setf (gptel-backend-host backend) "different.invalid")
    (should (equal (gptel--parse-list backend prompt) '((:role "user" :content "Inspect"))))))


(ert-deftest magent-test-session-repeated-save-preserves-json-arrays ()
  "Nested singleton/empty arrays and journal snapshots survive repeated saves."
  (let* ((magent-session-directory (make-temp-file "magent-json-roundtrip-" t))
         (session (magent-session-create :id "array-roundtrip"))
         (thread (magent-session-thread-ledger session))
         (turn (magent-thread-create-turn thread "Hello"))
         (id (magent-thread-turn-id turn)))
    (unwind-protect
        (progn
          (magent-thread-record-user-message-if-needed
           thread id "Hello" nil
           '(:content-blocks [((type . "text") (text . "Hello"))] :empty []))
          (magent-thread-record-plan thread id [(:step "One step" :status "completed")])
          (magent-thread-record-message thread id 'assistant "Done" 'final_answer)
          (magent-thread-complete-turn thread id)
          (setf (magent-thread-snapshot-created-at thread) (float-time))
          (let ((expected (magent-json-encode (magent-thread-snapshot-to-alist thread))))
            (dotimes (_ 3)
              (let* ((file (magent-session-save-for-session session 'global))
                     (loaded (magent-session-read-file file)))
                (should loaded)
                (setq session (plist-get loaded :session))
                (should (equal (magent-json-encode
                                (magent-thread-snapshot-to-alist (magent-session-thread-ledger session)))
                               expected))))))
      (delete-directory magent-session-directory t))))

(ert-deftest magent-test-update-plan-schema-is-valid-provider-json ()
  "The plan tool sends an object-array schema with a boolean strictness flag."
  (require 'gptel-openai-responses)
  (let* ((backend (gptel-make-openai-responses "plan-schema" :key "test"))
         (schema (gptel--parse-tools backend (list magent-tools--update-plan-tool)))
         (decoded (json-parse-string (decode-coding-string (gptel--json-encode schema) 'utf-8)
                                    :object-type 'plist :array-type 'array
                                    :false-object :json-false))
         (plan (plist-get (plist-get (plist-get (aref decoded 0) :parameters) :properties) :plan)))
    (should (equal (plist-get plan :type) "array"))
    (should (equal (plist-get (plist-get plan :items) :type) "object"))
    (should (eq (plist-get (plist-get plan :items) :additionalProperties) :json-false))))


(defmacro magent-test--with-session-queues (&rest body)
  "Run BODY with isolated session queue and runtime registries."
  (declare (indent 0) (debug t))
  `(let ((magent-runtime-queue--active nil)
         (magent-runtime-queue--pending nil)
         (magent-runtime-queue--arbiter-active nil)
         (magent-runtime-queue--arbiter-pending nil)
         (magent-runtime-queue--arbiter-ticket-adapters
          (make-hash-table :test #'eq))
         (magent-runtime-api--sessions (make-hash-table :test #'equal))
         (magent-session--scoped-sessions (make-hash-table :test #'equal))
         (magent-session--current-scope 'global)
         (magent--current-session nil))
     ,@body))

(defun magent-test--queue-session (id scope)
  "Create an independent runtime session with ID in SCOPE."
  (magent-runtime-session-create
   :id id :scope scope :magent-session (magent-session-create :id id)))

(ert-deftest magent-test-runtime-concurrent-session-fifos ()
  "Sessions in one project overlap, retain FIFO order, and finish by identity."
  (require 'magent-runtime-api)
  (magent-test--with-session-queues
    (let* ((a (magent-test--queue-session "a" "/same"))
           (b (magent-test--queue-session "b" "/same"))
           (a1 (magent-runtime-submission-create :id "a1" :runtime-session a))
           (a2 (magent-runtime-submission-create :id "a2" :runtime-session a))
           (b1 (magent-runtime-submission-create :id "b1" :runtime-session b))
           (b2 (magent-runtime-submission-create :id "b2" :runtime-session b))
           order)
      (dolist (submission (list a1 a2 b1 b2))
        (magent-runtime-queue-submit
         submission (lambda (started)
                      (push (magent-runtime-submission-id started) order))))
      (should (equal (reverse order) '("a1" "b1")))
      (should (= (length (magent-runtime-queue-active-submissions)) 2))
      (should (eq (magent-runtime-queue-active-submission a) a1))
      (should (eq (magent-runtime-queue-active-submission b) b1))
      (should-error (magent-runtime-queue-active-submission))
      (should (= (magent-runtime-pending-count a) 1))
      (magent-runtime-api--finish-submission b1 'completed "B")
      (should (equal (reverse order) '("a1" "b1" "b2")))
      (should (eq (magent-runtime-queue-active-submission a) a1))
      (should (eq (magent-runtime-queue-active-submission b) b2))
      (magent-runtime-api--finish-submission b1 'completed "late B")
      (should (eq (magent-runtime-queue-active-submission b) b2))
      (cl-letf (((symbol-function 'magent-session-save-deferred-for-session)
                 #'ignore))
        (should (= (magent-runtime-cancel a) 2)))
      (should (eq (magent-runtime-submission-status a1) 'cancelled))
      (should (eq (magent-runtime-submission-status a2) 'cancelled))
      (should (eq (magent-runtime-queue-active-submission b) b2))
      (magent-runtime-api--finish-submission b2 'completed "B2")
      (should-not (magent-runtime-processing-p))
      (should-not (magent-runtime-queue-arbiter-owner)))))

(ert-deftest magent-test-runtime-concurrent-completion-reentrancy ()
  "Callbacks can start another session while this session keeps FIFO order."
  (require 'magent-runtime-api)
  (magent-test--with-session-queues
    (let* ((a (magent-test--queue-session "a" 'global))
           (b (magent-test--queue-session "b" 'global))
           (a1 (magent-runtime-submission-create :id "a1" :runtime-session a))
           (a2 (magent-runtime-submission-create :id "a2" :runtime-session a))
           (a3 (magent-runtime-submission-create :id "a3" :runtime-session a))
           (b1 (magent-runtime-submission-create :id "b1" :runtime-session b))
           order
           (start (lambda (submission)
                    (push (magent-runtime-submission-id submission) order))))
      (setf (magent-runtime-submission-on-complete a1)
            (lambda (_status _result)
              (should-not (magent-runtime-queue-active-submission a))
              (magent-runtime-queue-submit a3 start)
              (magent-runtime-queue-submit b1 start)
              (should (eq (magent-runtime-submission-status a2) 'queued))
              (should (eq (magent-runtime-submission-status a3) 'queued))
              (should (eq (magent-runtime-queue-active-submission b) b1))))
      (magent-runtime-queue-submit a1 start)
      (magent-runtime-queue-submit a2 start)
      (magent-runtime-api--finish-submission a1 'completed "done")
      (should (equal (reverse order) '("a1" "b1" "a2")))
      (magent-runtime-api--finish-submission a2 'completed "done")
      (should (equal (reverse order) '("a1" "b1" "a2" "a3")))
      (should (eq (magent-runtime-queue-active-submission b) b1)))))

(ert-deftest magent-test-runtime-concurrent-starter-failure-isolated ()
  "A queued startup error advances its own FIFO and preserves a running peer."
  (require 'magent-runtime-api)
  (magent-test--with-session-queues
    (let* ((a (magent-test--queue-session "a" 'global))
           (b (magent-test--queue-session "b" 'global))
           (a1 (magent-runtime-submission-create :id "a1" :runtime-session a))
           (bad (magent-runtime-submission-create :id "bad" :runtime-session a))
           (a3 (magent-runtime-submission-create :id "a3" :runtime-session a))
           (b1 (magent-runtime-submission-create :id "b1" :runtime-session b)))
      (magent-runtime-queue-submit a1 #'ignore)
      (magent-runtime-queue-submit bad (lambda (_) (error "Startup failed")))
      (magent-runtime-queue-submit a3 #'ignore)
      (magent-runtime-queue-submit b1 #'ignore)
      (cl-letf (((symbol-function 'display-warning) #'ignore))
        (magent-runtime-api--finish-submission a1 'completed "done"))
      (should (eq (magent-runtime-submission-status bad) 'failed))
      (should (eq (magent-runtime-queue-active-submission a) a3))
      (should (eq (magent-runtime-queue-active-submission b) b1)))))

(ert-deftest magent-test-runtime-concurrent-wrappers-share-session-fifo ()
  "Two wrappers capturing the same ledger cannot run overlapping turns."
  (require 'magent-runtime-api)
  (magent-test--with-session-queues
    (let* ((a (magent-test--queue-session "a" 'global))
           (alias (magent-runtime-session-create
                   :id "a" :scope 'global
                   :magent-session (magent-runtime-session-magent-session a)))
           (a1 (magent-runtime-submission-create :id "a1" :runtime-session a))
           (a2 (magent-runtime-submission-create :id "a2" :runtime-session alias)))
      (magent-runtime-queue-submit a1 #'ignore)
      (magent-runtime-queue-submit a2 #'ignore)
      (should (eq (magent-runtime-submission-status a2) 'queued))
      (magent-runtime-api--finish-submission a1 'completed "done")
      (should (eq (magent-runtime-queue-active-submission alias) a2)))))

(ert-deftest magent-test-runtime-concurrent-streams-preserve-history ()
  "Interleaved provider callbacks remain in their exact session and turn."
  (require 'magent-runtime-api)
  (magent-test--with-session-queues
    (let* ((gptel-backend (gptel-make-openai "concurrent-test" :key "test"))
           (gptel-model 'gpt-4o-mini)
           (magent-enable-capabilities nil)
           (magent-request-timeout 0)
           (agent (magent-agent-info-create :name "build" :mode 'primary))
           (a (magent-test--queue-session "a" 'global))
           (b (magent-test--queue-session "b" 'global))
           callbacks prompts completions)
      (cl-letf (((symbol-function 'magent-runtime-activate-scope) #'ignore)
                ((symbol-function 'magent-session-refresh-agent) #'ignore)
                ((symbol-function 'magent-session-save-deferred-for-session)
                 #'ignore)
                ((symbol-function 'gptel-request)
                 (lambda (prompt &rest args)
                   (setq callbacks (append callbacks
                                           (list (plist-get args :callback))))
                   (push prompt prompts))))
        (magent-runtime-submit a "A first" :agent agent :tools nil)
        (magent-runtime-submit a "A second" :agent agent :tools nil
                               :on-complete
                               (lambda (status _) (push status completions)))
        (magent-runtime-submit b "B first" :agent agent :tools nil)
        (should (= (length callbacks) 2))
        (funcall (nth 0 callbacks) "Alpha " '(:stream t))
        (funcall (nth 1 callbacks) "Beta only" '(:stream t))
        (funcall (nth 1 callbacks) t '(:content "Beta only"))
        (should (magent-runtime-queue-active-submission a))
        (should-not (magent-runtime-queue-active-submission b))
        (funcall (nth 0 callbacks) "answer" '(:stream t))
        (funcall (nth 0 callbacks) t '(:content "Alpha answer"))
        (should (= (length callbacks) 3))
        (let ((next-prompt (format "%S" (car prompts))))
          (should (string-match-p "Alpha answer" next-prompt))
          (should-not (string-match-p "Beta only" next-prompt)))
        (funcall (nth 2 callbacks) "Alpha second" '(:stream t))
        (funcall (nth 2 callbacks) t '(:content "Alpha second")))
      (should (equal completions '(completed)))
      (dolist (pair (list (cons a "Beta only") (cons b "Alpha")))
        (should-not
         (string-match-p
          (cdr pair)
          (format "%S" (magent-test--session-transcript
                         (magent-runtime-session-magent-session (car pair)))))))
      (should-not (magent-runtime-processing-p)))))

(load (expand-file-name "test/magent-web-test.el" magent-test--root-directory) nil t)

(ert-deftest magent-test-native-child-sampling-uses-its-own-route ()
  "A native child uses its configured provider and sampling options."
  (require 'magent-agent)
  (let* ((gptel--known-backends nil)
         (parent (gptel-make-openai "parent-test" :key "key" :models '(parent)))
         (child (gptel-make-openai "child-test" :key "key" :models '(child)))
         (agent (magent-agent-info-create :name "review" :mode 'subagent
                                          :backend "child-test" :model 'child
                                          :effort 'low :thinking 'enabled
                                          :temperature 0.25))
         (session (magent-session-create :agent agent))
         (context (magent-request-context-create
                   :id "child" :scope 'global :prompt "Review" :session session
                   :agent agent
                   :parent-model-route
                   (magent-model-route-create :backend parent :model 'parent)
                   :max-tokens 32768
                   :effort 'xhigh :thinking 'disabled :temperature 0.8 :top-p 0.9))
         request)
    (cl-letf (((symbol-function 'magent-agent-loop-start)
               (lambda (loop) (setq request (magent-agent-loop-request loop))))
              ((symbol-function 'magent-tools-get-gptel-tools-for-permission)
               (lambda (&rest _) nil)))
      (magent-agent-run-turn context :on-complete #'ignore))
    (should (eq child (magent-sampling-request-backend request)))
    (should (eq 'child (magent-sampling-request-model request)))
    (should (eq 'low (magent-request-context-effort context)))
    (should (eq 'enabled (magent-request-context-thinking context)))
    (should (= 0.25 (magent-request-context-temperature context)))
    (should-not (magent-request-context-top-p context))
    (should-not (magent-request-context-max-tokens context))
    (should-not (plist-member (magent-sampling-request-metadata request)
                              :max-tokens))))

(ert-deftest magent-test-codex-job-resumes-saved-thread-and-rejects-late-completion ()
  "Spawn, reload and close a Codex job through the ordinary child-job tools."
  (require 'magent-codex)
  (let* ((magent-codex-enabled t)
         (directory (file-name-as-directory (file-truename temporary-file-directory)))
         (magent-agent-job--runtimes (make-hash-table :test #'equal))
         (session (magent-session-create :id "codex-parent"))
         (agent (magent-agent-info-create :name "codex" :mode 'subagent
                                          :executor 'codex :model "codex-model"))
         (magent-tools--request-context
          (magent-request-context-create :id "request" :session session
                                         :scope directory :project-root directory))
         calls complete cancelled job job-id)
    (cl-letf (((symbol-function 'magent-agent-registry-get)
               (lambda (&rest _) agent))
              ((symbol-function 'magent-tools--persist-parent-session) #'ignore)
              ((symbol-function 'magent-tools--render-agent-job-event) #'ignore)
              ((symbol-function 'magent-codex-run-turn)
               (lambda (cwd thread model prompt &rest options)
                 (push (list cwd thread model prompt) calls)
                 (funcall (plist-get options :on-session) "thread-1" model)
                 (setq complete (plist-get options :on-complete))
                 (lambda () (setq cancelled t)))))
      (magent-tools--spawn-agent #'ignore "codex" "Make a change")
      (setq job (car (magent-session-agent-jobs session))
            job-id (magent-agent-job-id job))
      (should (eq 'running (magent-agent-job-status job)))
      (should (equal "codex-model" (alist-get 'model
                                            (magent-tools--agent-job-summary job))))
      (funcall complete 'completed "First result")
      (should (equal "First result" (magent-agent-job-result job)))
      (magent-agent-job-clear-runtime job-id)
      (setq job (magent-agent-job-from-alist (magent-agent-job-to-alist job)))
      (magent-session-add-agent-job session job)
      (magent-tools--send-agent-message #'ignore job-id "Add a test")
      (should (equal calls (list (list directory "thread-1" "codex-model" "Add a test")
                                 (list directory nil "codex-model" "Make a change"))))
      (magent-tools--close-agent #'ignore job-id)
      (should cancelled)
      (funcall complete 'completed "Late result")
      (should (eq 'closed (magent-agent-job-status job)))
      (should-not (magent-agent-job-runtime job-id)))))

(ert-deftest magent-test-codex-edit-proposal-keeps-host-revision-and-buffer-checks ()
  "Apply only the named Codex edit from the revision captured before delegation."
  (require 'magent-codex)
  (let* ((magent-codex-enabled t)
         (directory (file-name-as-directory
                     (file-truename (make-temp-file "magent-codex-edit-" t))))
         (file (expand-file-name "target.txt" directory))
         (session (magent-session-create :id "codex-edit-parent"))
         (magent-agent-job--runtimes (make-hash-table :test #'equal))
         (agent (magent-agent-info-create :name "codex" :mode 'subagent
                                          :executor 'codex))
         (magent-tools--request-context
          (magent-request-context-create :session session :scope directory
                                         :project-root directory))
         job job-id visiting finish result)
    (unwind-protect
        (cl-letf (((symbol-function 'magent-agent-registry-get)
                   (lambda (&rest _) agent))
                  ((symbol-function 'magent-tools--persist-parent-session) #'ignore)
                  ((symbol-function 'magent-tools--render-agent-job-event) #'ignore)
                  ((symbol-function 'magent-codex-run-turn)
                   (lambda (_cwd _thread _model prompt &rest options)
                     (should (equal (plist-get options :proposal-path) "target.txt"))
                     (should (string-match-p "MAGENT_EDIT_PROPOSAL" prompt))
                     (funcall (plist-get options :on-session) "thread-edit" nil)
                     (setq finish (plist-get options :on-complete))
                     #'ignore)))
          (with-temp-file file (insert "old\nbase"))
          (magent-tools--spawn-agent #'ignore "codex" "Change old" nil "target.txt")
          (setq job (car (magent-session-agent-jobs session))
                job-id (magent-agent-job-id job))
          ;; Change an unrelated line while the child is working. The old
          ;; text still matches, so only the captured revision stops the edit.
          (with-temp-file file (insert "old\nchanged elsewhere"))
          (funcall finish 'completed
                   '((path . "target.txt") (old_text . "old") (new_text . "new")))
          (setq job (magent-agent-job-from-alist
                     (json-parse-string
                      (magent-session--json-text (magent-agent-job-to-alist job))
                      :object-type 'alist :null-object nil)))
          (magent-session-add-agent-job session job)
          (should (equal "ready"
                         (alist-get 'status (alist-get 'edit_proposal
                                                       (magent-tools--agent-job-summary job)))))
          (let ((magent-bypass-permission nil)
                (permission '((edit . deny)))
                denied)
            (magent-tool-orchestrator-handle-tool-calls
             (magent-tool-orchestrator-create
              :permission permission :request-context magent-tools--request-context
              :file-arg-index-function #'magent-agent-loop-find-file-arg-index
              :run-tool-function
              (lambda (&rest _) (ert-fail "A denied Codex proposal reached file I/O")))
             (list (list magent-tools--apply-agent-edit-tool (list "target.txt" job-id)
                         (lambda (reply) (setq denied reply)))))
            (should (string-match-p "access denied" denied)))
          (cl-labels ((apply-edit (path)
                        (magent-tools--apply-agent-edit
                         (lambda (value) (setq result value)) path job-id)
                        (magent-test-tool-output result)))
            (should (string-match-p "does not match" (apply-edit "other.txt")))
            (should (string-match-p "stale_revision" (apply-edit "target.txt")))
            (with-temp-file file (insert "old\nbase"))
            (setq visiting (find-file-noselect file))
            (with-current-buffer visiting (goto-char (point-max)) (insert " unsaved"))
            (should (string-match-p "buffer_conflict" (apply-edit "target.txt")))
            (with-current-buffer visiting (set-buffer-modified-p nil))
            (kill-buffer visiting)
            (apply-edit "target.txt")
            (should (magent-tool-result-success-p result))
            (should (equal (with-temp-buffer
                             (insert-file-contents file)
                             (buffer-string))
                           "new\nbase"))
            (should (string-match-p "no pending" (apply-edit "target.txt")))))
      (when (buffer-live-p visiting)
        (with-current-buffer visiting (set-buffer-modified-p nil))
        (kill-buffer visiting))
      (delete-directory directory t))))

(ert-deftest magent-test-codex-rejects-invalid-edit-proposals ()
  "Reject misdirected, malformed, or sensitive replacement text."
  (require 'magent-codex)
  (dolist (body '("[]"
                  "{\"path\":\"other\",\"old_text\":\"old\",\"new_text\":\"new\"}"
                  "{\"path\":\"target\",\"old_text\":\"old\",\"new_text\":\"new\"} trailing"
                  "{\"path\":\"target\",\"old_text\":\"old\",\"new_text\":\"api_key = secret\"}"))
    (should-error
     (magent-codex--parse-edit-proposal (concat "MAGENT_EDIT_PROPOSAL\n" body)
                                       "target"))))

(ert-deftest magent-test-codex-acp-denies-workspace-approvals-and-cancels ()
  "Codex workspace permission requests cannot escape the read-only job."
  (require 'magent-codex)
  (let (requests sent-response cancel-notification
         permission notification finish-prompt outcome shutdown cancel)
    (cl-letf (((symbol-value 'features) (cons 'codex-acp features))
              ((symbol-function 'codex-acp-make-client)
               (lambda (&rest _) 'mock-client))
              ((symbol-function 'acp-subscribe-to-requests)
               (lambda (&rest args) (setq permission (plist-get args :on-request))))
              ((symbol-function 'acp-subscribe-to-notifications)
               (lambda (&rest args) (setq notification (plist-get args :on-notification))))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (let* ((request (plist-get args :request))
                        (success (plist-get args :on-success))
                        (method (map-elt request :method)))
                   (push method requests)
                   (pcase method
                     ("initialize" (funcall success '((protocolVersion . 1))))
                     ("session/load"
                      (should (equal "thread-1"
                                     (map-nested-elt request '(:params sessionId))))
                      (funcall notification
                               '((method . "session/update")
                                 (params . ((sessionId . "thread-1")
                                            (update . ((sessionUpdate . "agent_message_chunk")
                                                       (content . ((type . "text")
                                                                   (text . "Old transcript")))))))))
                      (funcall success '((sessionId . "thread-1")
                                         (models . ((currentModelId . "old-model"))))))
                     ("session/set_config_option"
                      (should (equal "new-model"
                                     (map-nested-elt request '(:params value))))
                      (funcall success nil))
                     ("session/prompt" (setq finish-prompt success))))))
              ((symbol-function 'magent-approval-request)
               (lambda (&rest _) (ert-fail "Codex tried to ask for workspace access")))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args) (setq sent-response (plist-get args :response))))
              ((symbol-function 'acp-send-notification)
               (lambda (&rest args) (setq cancel-notification (plist-get args :notification))))
              ((symbol-function 'acp-shutdown) (lambda (&rest _) (setq shutdown t))))
      (setq cancel
            (magent-codex-run-turn
             temporary-file-directory "thread-1" "new-model" "Continue"
             :on-session #'ignore
             :on-complete (lambda (status text) (setq outcome (cons status text)))))
      (should (equal requests
                     '("session/prompt" "session/set_config_option"
                       "session/load" "initialize")))
      (dolist (kind '("edit" "execute" "other"))
        (funcall permission
                 `((id . ,kind) (method . "session/request_permission")
                   (params . ((sessionId . "thread-1")
                              (toolCall . ((kind . ,kind)))
                              (options . [((optionId . "allow") (kind . "allow_once"))])))))
        (should (equal (map-elt sent-response :request-id) kind))
        (should (equal (map-nested-elt sent-response '(:result outcome outcome))
                       "cancelled")))
      (funcall cancel)
      (should (equal "session/cancel" (map-elt cancel-notification :method)))
      (funcall finish-prompt '((stopReason . "cancelled")))
      (should (eq 'cancelled (car outcome)))
      (should shutdown)
      (magent-codex-run-turn
       temporary-file-directory "thread-1" "new-model" "Propose an edit"
       :proposal-path "file.txt"
       :on-session #'ignore
       :on-complete (lambda (status value) (setq outcome (cons status value))))
      (dolist (text '("I checked the file." "MAGENT_EDIT_PROPOSAL\n"
                      "{\"path\":\"file.txt\",\"old_text\":\"old\","
                      "\"new_text\":\"new\"}"))
        (funcall notification
                 `((method . "session/update")
                   (params . ((sessionId . "thread-1")
                              (update . ((sessionUpdate . "agent_message_chunk")
                                         (content . ((type . "text") (text . ,text))))))))))
      (funcall finish-prompt '((stopReason . "end_turn")))
      (should (eq (car outcome) 'completed))
      (should (equal (alist-get 'new_text (cdr outcome)) "new")))))

(ert-deftest magent-test-codex-cancel-startup-ignores-late-initialize ()
  "Cancelling an initializing Codex connection cannot start another request."
  (require 'magent-codex)
  (let (initialize requests shutdown result)
    (cl-letf (((symbol-value 'features) (cons 'codex-acp features))
              ((symbol-function 'codex-acp-make-client)
               (lambda (&rest _) 'mock-client))
              ((symbol-function 'acp-subscribe-to-requests) #'ignore)
              ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
              ((symbol-function 'acp-shutdown)
               (lambda (&rest _) (setq shutdown t)))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (push (map-elt (plist-get args :request) :method) requests)
                 (setq initialize (plist-get args :on-success)))))
      (funcall (magent-codex-run-turn
                temporary-file-directory nil nil "Work"
                :on-session #'ignore
                :on-complete (lambda (status _) (setq result status))))
      (funcall initialize '((protocolVersion . 1)))
      (should (equal '("initialize") requests))
      (should (eq 'cancelled result))
      (should shutdown))))

(provide 'magent-test)
;;; magent-test.el ends here
