;;; magent-no-frontend-test.el --- Frontend-free startup test  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run in a fresh Emacs with only the core dependencies on the load path.

;;; Code:

(require 'ert)

(ert-deftest magent-test-startup-without-frontends ()
  "Magent works without either UI and explains missing shell commands."
  (should-not (locate-library "agent-shell"))
  (should-not (locate-library "agent-chat"))
  (require 'magent)
  (should (commandp 'magent-start))
  (should-not (featurep 'magent-agent-shell))
  (with-temp-buffer
    (should (eq (map-elt (magent-acp-make-client (current-buffer))
                         :request-sender)
                #'magent-acp--request-sender)))
  (should-not (featurep 'magent-agent-shell))
  (cl-letf (((symbol-function 'magent-runtime-ensure-initialized)
             (lambda () (ert-fail "Missing shell initialized the runtime"))))
    (dolist (entry '(magent-start magent-agent-shell-make-config
                     magent-agent-shell-ensure-config))
      (let ((err (should-error (funcall entry) :type 'user-error)))
        (should (string-match-p "Install agent-shell" (error-message-string err))))))
  (dolist (entry magent-agent-shell--context-compatibility-advices)
    (should-not (advice-member-p (cdr entry) (car entry)))))

;;; magent-no-frontend-test.el ends here
