;;; migrate-capabilities.el --- Export old capability rules to JSON  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'magent-capability)

(defun magent-migrate-capabilities--read-rule (file)
  "Read the legacy definition at FILE as a JSON activation rule."
  (let* ((definition (magent-file-loader-read-definition file))
         (frontmatter (plist-get definition :frontmatter))
         (body (plist-get definition :body))
         rule)
    (unless (plist-member frontmatter :name)
      (error "Missing legacy capability name"))
    (cl-loop for (key value) on frontmatter by #'cddr do
             (unless (and (memq key magent-capability--activation-keys)
                          (not (eq key :notes)))
               (error "Unsupported legacy capability key %s" key))
             (setq rule
                   (plist-put rule key
                              (if (memq key magent-capability--activation-sequence-keys)
                                  (vconcat (magent-capability--normalize-list value))
                                value))))
    (unless (plist-get rule :name)
      (setq rule (plist-put rule :name
                            (file-name-nondirectory
                             (directory-file-name (file-name-directory
                                                   (expand-file-name file)))))))
    (unless (string-empty-p body)
      (setq rule (plist-put rule :notes body)))
    ;; Validate through the new parser before emitting any results.
    (magent-capability--activation-from-json rule file '(:layer user) 'user)
    rule))

(defun magent-migrate-capabilities (files)
  "Return an activations.json string for legacy FILES in load order."
  (let ((rules
         (mapcar (lambda (file)
                   (condition-case err
                       (magent-migrate-capabilities--read-rule file)
                     (error (error "%s: %s" file (error-message-string err)))))
                 files))
        (json-encoding-pretty-print t))
    (concat (json-encode (vconcat rules)) "\n")))

(defun magent-migrate-capabilities-batch ()
  "Write converted activation JSON to standard output in input file order."
  (let ((files (if (equal (car command-line-args-left) "--")
                   (cdr command-line-args-left)
                 command-line-args-left)))
    (setq command-line-args-left nil)
    (condition-case err
        (progn
          (unless files
            (error "Pass legacy capability filenames after -- in load order"))
          (princ (magent-migrate-capabilities files)))
      (error
       (message "%s" (error-message-string err))
       (kill-emacs 1)))))

(provide 'migrate-capabilities)
;;; migrate-capabilities.el ends here
