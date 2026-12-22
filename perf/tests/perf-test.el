;;; perf-test.el --- Deterministic tests for the Magent perf harness  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; These tests cover the harness itself: statistics, invariant evaluation,
;; suite error handling, report formatting, and session fixture invariants.
;; No test asserts a wall-clock time.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)

(defconst magent-perf-test--root
  (expand-file-name
   "../.."
   (file-name-directory
    (file-truename (or load-file-name buffer-file-name)))))

(add-to-list 'load-path (expand-file-name "lisp" magent-perf-test--root))
(require 'magent-session)
(load (expand-file-name "perf/runner.el" magent-perf-test--root) nil t)
(load (expand-file-name "perf/suites/session.el" magent-perf-test--root) nil t)

(declare-function magent-perf-session--sizes "perf/suites/session")
(declare-function magent-perf-session--turns "perf/suites/session")
(declare-function magent-perf-session--session "perf/suites/session")
(declare-function magent-perf-session--rows-for-size "perf/suites/session")
(declare-function magent-perf--print-table "perf/runner")
(declare-function magent-perf--suite-result "perf/runner")
(declare-function magent-perf--write-reports "perf/runner")
(declare-function magent-perf-invariant "perf/runner")
(declare-function magent-perf-measure "perf/runner")
(declare-function magent-perf-merge-results "perf/runner")
(declare-function magent-perf-ratio-invariant "perf/runner")
(declare-function magent-perf-register-suite "perf/runner")
(declare-function magent-perf-repeat-string "perf/runner")
(declare-function magent-perf-row "perf/runner" (case metric stats &rest args))
(declare-function magent-perf-stats "perf/runner")
(defvar magent-perf-report-directory)

(ert-deftest magent-perf-test-session-fixtures-match-advertised-bytes ()
  "Count message contents independently of the fixture's sizing formula."
  (dolist (size (magent-perf-session--sizes 'full))
    (let* ((session (magent-perf-session--session
                     (magent-perf-session--turns size)))
           (items (magent-thread-all-items (magent-session-thread session))))
      (should (= size (cl-loop for item in items
                               sum (string-bytes (magent-thread-item-content item))))))))

(ert-deftest magent-perf-test-session-detects-lost-or-corrupt-stream-writes ()
  "The streamed reload must catch a bad log even if compaction repairs it."
  (let ((append-events (symbol-function 'magent-session--append-events-to-log)))
    (dolist (fault '(nil dropped content sequence))
      (cl-letf (((symbol-function 'magent-perf-session--initial-save)
                 (lambda (_turns) (list (magent-perf-stats '(0.0)) 0)))
                ((symbol-function 'magent-perf-measure)
                 (lambda (thunk &rest _)
                   (funcall thunk)
                   (magent-perf-stats '(0.0))))
                ((symbol-function 'magent-session--append-events-to-log)
                 (lambda (file events)
                   (if (or (null fault)
                           (not (eq (magent-thread-event-type (car events))
                                    'item-content-appended)))
                       (funcall append-events file events)
                     (unless (eq fault 'dropped)
                       (let ((event (copy-sequence (car events))))
                         (pcase fault
                           ('content (setf (magent-thread-event-payload event)
                                           '(:content "wrong")))
                           ('sequence (cl-incf (magent-thread-event-seq event))))
                         (funcall append-events file (list event))))))))
        (ert-info ((format "Stream fault: %s" fault))
          (let* ((result (magent-perf-session--rows-for-size 32768))
                 (checks (plist-get result :invariants)))
            (should (= (length checks) 2))
            (should (eq (plist-get (car checks) :passed) (null fault)))
            (should (plist-get (cadr checks) :passed))))))))

(ert-deftest magent-perf-test-stats-summarizes-samples ()
  "Statistics report median, extremes, p95, and GC share."
  (let ((stats (magent-perf-stats '(0.1 0.3 0.2 0.4 0.0) 2 0.5)))
    (should (= (plist-get stats :samples) 5))
    (should (= (plist-get stats :median) 0.2))
    (should (= (plist-get stats :min) 0.0))
    (should (= (plist-get stats :max) 0.4))
    (should (= (plist-get stats :p95) 0.4))
    (should (= (plist-get stats :gc-runs) 2))
    (should (= (plist-get stats :gc-share) 0.5)))
  (let ((even (magent-perf-stats '(1.0 3.0))))
    (should (= (plist-get even :median) 2.0))
    (should (= (plist-get even :samples) 2))))

(ert-deftest magent-perf-test-measure-counts-calls ()
  "A measurement runs the warm-up and every sample iteration."
  (let ((calls 0))
    (let ((stats (magent-perf-measure
                  (lambda () (cl-incf calls))
                  :samples 3 :iterations 2 :warmup 1)))
      (should (= calls (+ 1 (* 3 2))))
      (should (= (plist-get stats :samples) 3))
      (should (>= (plist-get stats :min) 0.0))
      (should (<= (plist-get stats :min) (plist-get stats :p95)))
      (should (<= (plist-get stats :p95) (plist-get stats :max))))))

(ert-deftest magent-perf-test-ratio-invariant-bounds ()
  "A ratio invariant passes only within its limit with a real denominator."
  (should (plist-get (magent-perf-ratio-invariant "ok" 2.0 1.0 3.0) :passed))
  (should-not (plist-get (magent-perf-ratio-invariant "slow" 4.0 1.0 3.0)
                         :passed))
  (should-not (plist-get (magent-perf-ratio-invariant "zero" 1.0 0.0 3.0)
                         :passed))
  (should (string-match-p "ratio 2.00x"
                          (plist-get (magent-perf-ratio-invariant
                                      "ok" 2.0 1.0 3.0)
                                     :detail))))

(ert-deftest magent-perf-test-repeat-string-length ()
  "Fixture strings have exactly the requested length."
  (should (equal (magent-perf-repeat-string "ab" 5) "ababa"))
  (should (equal (magent-perf-repeat-string "x" 0) ""))
  (should (= (length (magent-perf-repeat-string "abc" 10000)) 10000)))

(ert-deftest magent-perf-test-suite-error-becomes-failed-invariant ()
  "A failing suite is reported as a failed invariant instead of a gap."
  (let* ((result (magent-perf--suite-result
                  'broken (lambda (_scale) (error "boom")) 'quick))
         (invariant (car (plist-get result :invariants))))
    (should-not (plist-get result :rows))
    (should-not (plist-get invariant :passed))
    (should (string-match-p "boom" (plist-get invariant :detail)))))

(ert-deftest magent-perf-test-register-suite-keeps-order ()
  "Registration keeps first-seen order and replaces the implementation."
  (let ((magent-perf--suites (make-hash-table :test #'equal))
        (magent-perf--suite-order nil))
    (magent-perf-register-suite 'first #'ignore)
    (magent-perf-register-suite 'second #'ignore)
    (magent-perf-register-suite 'first #'ignore)
    (should (equal magent-perf--suite-order '(first second)))
    (should (eq (gethash 'first magent-perf--suites) #'ignore))
    (should-error (magent-perf-register-suite "string-name" #'ignore))))

(ert-deftest magent-perf-test-merge-results-concatenates ()
  "Merging suite results keeps every row and invariant."
  (let ((merged (magent-perf-merge-results
                 (list :rows '(a b) :invariants '(i1))
                 (list :rows '(c) :invariants '(i2 i3)))))
    (should (equal (plist-get merged :rows) '(a b c)))
    (should (equal (plist-get merged :invariants) '(i1 i2 i3)))))

(ert-deftest magent-perf-test-table-has-header-and-row ()
  "The printed table has a header, separator, and one row per result."
  (let* ((row (append (list :suite "ledger" :case "journal=1000"
                            :metric "append-event" :unit "us")
                      (magent-perf-stats '(0.000002))))
         (output (with-output-to-string
                   (magent-perf--print-table (list row)))))
    (should (string-match-p "| suite" output))
    (should (string-match-p "ledger" output))
    (should (string-match-p "2.00" output))
    (should (= 3 (cl-count ?\n output)))))

(ert-deftest magent-perf-test-writes-json-and-tsv-reports ()
  "Reports are written as JSON plus a latest.tsv summary."
  (let* ((directory (make-temp-file "magent-perf-report-" t))
         (magent-perf-report-directory directory)
         (result (list :scale 'quick
                       :passed t
                       :rows (list (magent-perf-row
                                    "journal=1000" "append-event"
                                    (magent-perf-stats '(0.002 0.004))
                                    :unit "ms" :detail "note"))
                       :invariants (list (magent-perf-invariant
                                          "fine" t "ok")))))
    (unwind-protect
        (let* ((paths (magent-perf--write-reports result))
               (json (json-parse-string
                      (with-temp-buffer
                        (insert-file-contents (car paths))
                        (buffer-string))
                      :object-type 'alist))
               (tsv (with-temp-buffer
                      (insert-file-contents (cadr paths))
                      (buffer-string))))
          (should (equal (alist-get 'scale json) "quick"))
          (should (eq (alist-get 'passed json) t))
          (should (= 1 (length (alist-get 'rows json))))
          (should (equal (alist-get 'case (aref (alist-get 'rows json) 0))
                         "journal=1000"))
          (should (string-match-p "journal=1000\tappend-event\tms" tsv))
          (should (string-match-p "latest.tsv" (cadr paths))))
      (delete-directory directory t))))

(provide 'magent-perf-test)
;;; perf-test.el ends here
