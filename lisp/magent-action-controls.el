;;; magent-action-controls.el --- Core slash controls  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Define the built-in controls for the current Magent conversation.

;;; Code:

(require 'magent-action)
(require 'magent-prompt)
(require 'magent-runtime-api)

(magent-define-workflow magent-action-controls--compact (invocation)
  "Compact the session belonging to INVOCATION."
  (let ((result
         (magent-workflow-callback
             "Compact conversation"
             (lambda (done)
               (magent-runtime-session-compact
                (magent-action-invocation-runtime-session invocation)
                :instruction (magent-action-invocation-argument invocation)
                :approval-provider
                (magent-action-invocation-approval-provider invocation)
                :turn-metadata (magent-action-turn-metadata invocation)
                :on-complete done)
               (lambda ()
                 (magent-runtime-cancel
                  (magent-action-invocation-runtime-session invocation)))))))
    (magent-execution-result-content-string result)))

(magent-define-workflow magent-action-controls--continue (invocation)
  "Inspect or continue interrupted conversation work in INVOCATION."
  (let* ((runtime (magent-action-invocation-runtime-session invocation))
         (session (magent-runtime-session-magent-session runtime))
         (argument (magent-action-invocation-argument invocation)))
    (unless (member argument '("" "status"))
      (user-error "Use /continue or /continue status"))
    (when (magent-runtime-queue-session-busy-p session)
      (user-error "Wait until this conversation is idle before continuing"))
    (let* ((turns (magent-session-continuation-turns session))
           (latest (car (last turns))))
      (unless latest
        (user-error "There is no interrupted conversation turn to continue"))
      (let ((summary (magent-session-continuation-summary session turns)))
        (if (equal argument "status")
            (format "Interrupted turn %s\n\n%s" (magent-thread-turn-id latest) summary)
          (magent-workflow-answer "Continue interrupted work"
              (magent-prompt-render
               "internal/continue-interrupted.org"
               `((progress . ,summary)
                 (request . ,(magent-session-continuation-request (car turns)))))
            :tools (magent-runtime-session-available-tool-names runtime)
            :turn-metadata (list :continued-from
                                 (magent-thread-turn-id latest))))))))

(defun magent-action-controls-register ()
  "Register the reserved Magent session control Actions."
  (let ((magent-action--allow-core-registration t))
    (magent-action-register
     "compact"
     :description "Summarize and compact the current conversation context."
     :session-policy 'current
     :workflow #'magent-action-controls--compact
     :source-layer 'core)
    (magent-action-register
     "continue"
     :description "Continue interrupted work or inspect it with /continue status."
     :session-policy 'current
     :workflow #'magent-action-controls--continue
     :source-layer 'core)))

(provide 'magent-action-controls)
;;; magent-action-controls.el ends here
