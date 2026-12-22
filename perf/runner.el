;;; runner.el --- Batch performance suites for Magent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Local, deterministic performance measurement for Magent internals.  This is
;; not the Harbor coding-agent benchmark under benchmark/: it needs no
;; network, Docker, provider key, or API call.
;;
;; Each suite times one Magent primitive at several input sizes and reports a
;; small set of machine-independent invariants, such as "persistence cost does
;; not grow with conversation size".  Absolute timings depend on the host and
;; are informative only; the invariants are what a regression turns red.
;;
;; From the repository root:
;;
;;   make perf-quick   # small fixtures
;;   make perf         # larger fixtures
;;   make perf-check   # quick fixtures; exit non-zero on invariant failure
;;
;; Reports are written under perf/reports/ and are ignored by Git.

;;; Code:

(require 'benchmark)
(require 'cl-lib)
(require 'subr-x)

(declare-function magent-json-encode "magent-json" (value))

(defconst magent-perf--root-directory
  (expand-file-name ".."
                    (file-name-directory
                     (file-truename
                      (or load-file-name buffer-file-name))))
  "Repository root for the performance run.")

(defconst magent-perf--suite-files
  '("perf/suites/ledger.el"
    "perf/suites/session.el")
  "Suite files loaded by `magent-perf-run'.")

(defvar magent-perf-report-directory
  (expand-file-name "perf/reports" magent-perf--root-directory)
  "Directory receiving JSON and TSV performance reports.")

(defvar magent-perf--suites (make-hash-table :test #'equal)
  "Registered suites keyed by name.")

(defvar magent-perf--suite-order nil
  "Suite names in registration order.")

(defvar magent-perf-samples 5
  "Number of timing samples taken per measurement.")

;;; Registration

(defun magent-perf-register-suite (name function)
  "Register FUNCTION as the performance suite named NAME.
FUNCTION is called with the scale symbol (`quick' or `full') and returns a
plist of `:rows' and `:invariants'."
  (unless (symbolp name)
    (error "Expected a suite name symbol, got: %S" name))
  (unless (functionp function)
    (error "Expected a suite function, got: %S" function))
  (puthash name function magent-perf--suites)
  (setq magent-perf--suite-order
        (if (memq name magent-perf--suite-order)
            magent-perf--suite-order
          (append magent-perf--suite-order (list name))))
  name)

;;; Timing helpers

(defun magent-perf--median (sorted)
  "Return the median of SORTED ascending numbers."
  (let ((count (length sorted)))
    (if (cl-oddp count)
        (nth (/ count 2) sorted)
      (/ (+ (nth (1- (/ count 2)) sorted) (nth (/ count 2) sorted)) 2.0))))

(defun magent-perf--quantile (sorted fraction)
  "Return the FRACTION quantile of SORTED ascending numbers."
  (let* ((count (length sorted))
         (index (max 0 (1- (ceiling (* fraction count))))))
    (nth (min (1- count) index) sorted)))

(defun magent-perf-stats (times &optional gc-runs gc-seconds)
  "Return timing statistics for TIMES in seconds.
GC-RUNS and GC-SECONDS default to zero for callers that time their own
samples instead of using `magent-perf-measure'."
  (let* ((sorted (sort (copy-sequence times) #'<))
         (count (length sorted))
         (wall (apply #'+ sorted)))
    (list :median (if (> count 0) (magent-perf--median sorted) 0.0)
          :min (or (car sorted) 0.0)
          :p95 (if (> count 0) (magent-perf--quantile sorted 0.95) 0.0)
          :max (or (car (last sorted)) 0.0)
          :mean (if (> count 0) (/ wall count) 0.0)
          :samples count
          :gc-runs (or gc-runs 0)
          :gc-share (if (> wall 0.0)
                        (/ (or gc-seconds 0.0) (float wall))
                      0.0))))

(defconst magent-perf--sample-gc-threshold (* 128 1024 1024)
  "Minimum `gc-cons-threshold' used while timing a sample.
Garbage collection runs before each sample and is deferred inside it, so a
timed interval measures the operation instead of GC scheduling noise.  The
finish of every sample is still checked through the GC counters.")

(defun magent-perf--defer-gc (thunk)
  "Call THUNK with GC deferred, collecting first so the interval is clean."
  (let ((gc-cons-threshold
         (max gc-cons-threshold magent-perf--sample-gc-threshold)))
    (garbage-collect)
    (funcall thunk)))

(defun magent-perf-elapse (thunk)
  "Return seconds THUNK takes with GC deferred as for samples.
Use this instead of `benchmark-elapse' when a sample is not repeatable."
  (magent-perf--defer-gc (lambda () (benchmark-elapse (funcall thunk)))))

(cl-defun magent-perf-measure (thunk &key (samples magent-perf-samples)
                                         (iterations 1) (warmup 1))
  "Measure THUNK and return timing statistics in seconds.
THUNK runs WARMUP times before sampling and then SAMPLES times, ITERATIONS
calls per sample.  Each sample is one `benchmark-run' taken with GC deferred
\(see `magent-perf--defer-gc'), so `:gc-runs' should stay zero and a nonzero
`:gc-share' means the sample allocated past the deferred threshold.
Return a plist of `:median', `:min', `:p95', `:max', `:mean', `:samples',
`:gc-runs' and `:gc-share' (fraction of wall time spent in GC)."
  (dotimes (_ (max 0 warmup))
    (magent-perf--defer-gc thunk))
  (let ((times nil)
        (gc-runs 0)
        (gc-seconds 0.0))
    (dotimes (_ (max 1 samples))
      (let* ((iterations (max 1 iterations))
             (run (magent-perf--defer-gc
                   (lambda ()
                     (benchmark-run iterations (funcall thunk)))))
             ;; `benchmark-run' subtracts the empty-call overhead it also
             ;; measures, so a near-zero operation can come out slightly
             ;; negative.  That is measurement noise, not negative time.
             (elapsed (max 0.0 (/ (float (nth 0 run)) iterations))))
        (push elapsed times)
        (cl-incf gc-runs (nth 1 run))
        (cl-incf gc-seconds (/ (nth 2 run) iterations))))
    (magent-perf-stats (nreverse times) gc-runs gc-seconds)))

(cl-defun magent-perf-row (case metric stats &key (unit "ms") detail)
  "Return a report row for CASE and METRIC from measured STATS.
UNIT is \"ms\" or \"us\" and controls display only; STATS stores seconds.
DETAIL is an optional human-readable note about the fixture."
  (append (list :case case :metric metric :unit unit :detail detail)
          stats))

;;; Invariants

(defun magent-perf-invariant (name passed detail)
  "Return invariant NAME with PASSED flag and DETAIL text."
  (list :name name :passed (and passed t) :detail detail))

(defun magent-perf-ratio-invariant (name numerator denominator limit)
  "Return an invariant that NUMERATOR/DENOMINATOR stays within LIMIT.
NUMERATOR and DENOMINATOR are seconds; a missing or zero DENOMINATOR fails."
  (let ((ratio (and (numberp numerator) (numberp denominator)
                    (> denominator 0.0)
                    (/ numerator denominator))))
    (magent-perf-invariant
     name
     (and ratio (<= ratio limit))
     (if ratio
         (format "ratio %.2fx, limit %.2fx" ratio limit)
       "missing measurement"))))

(defun magent-perf-merge-results (&rest results)
  "Merge suite RESULT plists into one plist of rows and invariants."
  (list :rows (apply #'append
                     (mapcar (lambda (result) (plist-get result :rows))
                             results))
        :invariants (apply #'append
                           (mapcar (lambda (result)
                                     (plist-get result :invariants))
                                   results))))

(defun magent-perf-repeat-string (text length)
  "Return a string of LENGTH characters made by repeating TEXT."
  (let ((unit (if (string-empty-p text) "x" text)))
    (truncate-string-to-width
     (apply #'concat (make-list (1+ (/ length (length unit))) unit))
     length)))

;;; Loading suites

(defun magent-perf--ensure-load-path ()
  "Add the repository lisp directory to `load-path' when it is missing."
  (let ((lisp (expand-file-name "lisp" magent-perf--root-directory)))
    (unless (member lisp load-path)
      (add-to-list 'load-path lisp))))

(defun magent-perf--load-suite-files ()
  "Load every suite file that has not been loaded yet."
  (dolist (file magent-perf--suite-files)
    (load (expand-file-name file magent-perf--root-directory) nil t)))

;;; Reporting

(defun magent-perf--display-value (seconds unit)
  "Format SECONDS for display in UNIT."
  (pcase unit
    ("us" (format "%.2f" (* seconds 1000000.0)))
    ("ms" (format "%.3f" (* seconds 1000.0)))
    (_ (format "%.6f" seconds))))

(defun magent-perf--table-cells (row)
  "Return the printable table cells for ROW."
  (list (or (plist-get row :suite) "")
        (or (plist-get row :case) "")
        (or (plist-get row :metric) "")
        (magent-perf--display-value (or (plist-get row :median) 0.0)
                                    (plist-get row :unit))
        (magent-perf--display-value (or (plist-get row :p95) 0.0)
                                    (plist-get row :unit))
        (or (plist-get row :unit) "")
        (format "%.1f" (* 100.0 (or (plist-get row :gc-share) 0.0)))))

(defun magent-perf--pad-right (text width)
  "Return TEXT padded with spaces to at least WIDTH characters."
  (concat text (make-string (max 0 (- width (length text))) ?\s)))

(defun magent-perf--print-table (rows)
  "Print ROWS as an aligned Markdown table."
  (let* ((header '("suite" "case" "metric" "median" "p95" "unit" "GC%"))
         (lines (cons header (mapcar #'magent-perf--table-cells rows)))
         (widths (make-vector (length header) 0)))
    (dolist (cells lines)
      (cl-loop for text in cells
               for index from 0
               do (aset widths index
                        (max (aref widths index) (length text)))))
    (cl-flet ((print-line
               (cells)
               (princ "|")
               (cl-loop for text in cells
                        for index from 0
                        do (princ " ")
                           (princ (magent-perf--pad-right
                                   text (aref widths index)))
                           (princ " |"))
               (princ "\n")))
      (print-line header)
      (princ "|")
      (cl-loop for width across widths
               do (princ "-")
                  (princ (make-string width ?-))
                  (princ "-|"))
      (princ "\n")
      (dolist (cells (cdr lines))
        (print-line cells)))))

(defun magent-perf--print-invariants (invariants)
  "Print INVARIANTS with their pass state and detail."
  (princ "Invariants:\n")
  (dolist (invariant invariants)
    (princ (format "  %-4s  %s  (%s)\n"
                   (if (plist-get invariant :passed) "PASS" "FAIL")
                   (plist-get invariant :name)
                   (plist-get invariant :detail)))))

(defun magent-perf--row-alist (row)
  "Return ROW as a JSON-safe alist with symbol keys."
  `((suite . ,(or (plist-get row :suite) ""))
    (case . ,(or (plist-get row :case) ""))
    (metric . ,(or (plist-get row :metric) ""))
    (unit . ,(or (plist-get row :unit) "ms"))
    (median . ,(or (plist-get row :median) 0.0))
    (p95 . ,(or (plist-get row :p95) 0.0))
    (min . ,(or (plist-get row :min) 0.0))
    (max . ,(or (plist-get row :max) 0.0))
    (mean . ,(or (plist-get row :mean) 0.0))
    (samples . ,(or (plist-get row :samples) 0))
    (gc-runs . ,(or (plist-get row :gc-runs) 0))
    (gc-share . ,(or (plist-get row :gc-share) 0.0))
    (detail . ,(or (plist-get row :detail) ""))))

(defun magent-perf--invariant-alist (invariant)
  "Return INVARIANT as a JSON-safe alist with symbol keys."
  `((name . ,(plist-get invariant :name))
    (passed . ,(if (plist-get invariant :passed) t :json-false))
    (detail . ,(or (plist-get invariant :detail) ""))))

(defun magent-perf--report-alist (result)
  "Return RESULT as a JSON-safe alist."
  `((generated-at . ,(float-time))
    (scale . ,(symbol-name (plist-get result :scale)))
    (emacs-version . ,emacs-version)
    (system-configuration . ,system-configuration)
    (native-comp . ,(if (and (fboundp 'native-comp-available-p)
                             (native-comp-available-p))
                        t :json-false))
    (gc-cons-threshold . ,gc-cons-threshold)
    (passed . ,(if (plist-get result :passed) t :json-false))
    (rows . ,(vconcat (mapcar #'magent-perf--row-alist
                              (plist-get result :rows))))
    (invariants . ,(vconcat (mapcar #'magent-perf--invariant-alist
                                    (plist-get result :invariants))))))

(defun magent-perf--tsv-field (value)
  "Return VALUE as one TSV field without embedded separators."
  (replace-regexp-in-string
   "[\t\n\r]+" " " (format "%s" (or value ""))))

(defun magent-perf--tsv-line (row)
  "Return ROW as one tab-separated report line."
  (mapconcat #'magent-perf--tsv-field
             (list (plist-get row :suite)
                   (plist-get row :case)
                   (plist-get row :metric)
                   (plist-get row :unit)
                   (format "%.9f" (or (plist-get row :median) 0.0))
                   (format "%.9f" (or (plist-get row :p95) 0.0))
                   (format "%.9f" (or (plist-get row :min) 0.0))
                   (format "%.9f" (or (plist-get row :max) 0.0))
                   (format "%.4f" (or (plist-get row :gc-share) 0.0))
                   (plist-get row :detail))
             "\t"))

(defun magent-perf--write-reports (result)
  "Write RESULT as a timestamped JSON report and update latest.tsv.
Return the list of written file paths."
  (require 'magent-json)
  (let* ((directory magent-perf-report-directory)
         (stamp (format-time-string "%Y%m%dT%H%M%S"))
         (json-path (expand-file-name
                     (format "perf-%s.json" stamp) directory))
         (tsv-path (expand-file-name "latest.tsv" directory))
         (rows (plist-get result :rows)))
    (make-directory directory t)
    (with-temp-file json-path
      (insert (magent-json-encode (magent-perf--report-alist result)) "\n"))
    (with-temp-file tsv-path
      (insert "suite\tcase\tmetric\tunit\tmedian_s\tp95_s\tmin_s\tmax_s\tgc_share\tdetail\n")
      (dolist (row rows)
        (insert (magent-perf--tsv-line row) "\n")))
    (list json-path tsv-path)))

;;; Running

(defun magent-perf--suite-result (name function scale)
  "Return the normalized result of calling FUNCTION at SCALE for NAME.
A suite error becomes a failed invariant, so one broken suite cannot produce
a silent gap in the report."
  (condition-case err
      (let ((result (funcall function scale)))
        (list :rows (plist-get result :rows)
              :invariants (plist-get result :invariants)))
    (error
     (list :rows nil
           :invariants
           (list (magent-perf-invariant
                  (format "%s suite ran" name)
                  nil
                  (error-message-string err)))))))

(cl-defun magent-perf-run (&key (scale 'quick) (write-reports t)
                                (print t) (suites nil) (check nil))
  "Run the registered SUITES at SCALE and return the result plist.
SCALE is `quick' or `full'.  SUITES defaults to every registered suite.
When WRITE-REPORTS is non-nil, also write JSON and TSV reports.
Return `:passed', `:rows', `:invariants', `:reports' and `:scale'.  With
CHECK non-nil, an invariant failure fails the run; callers decide what to
do with `:passed' otherwise."
  (magent-perf--ensure-load-path)
  (magent-perf--load-suite-files)
  (let* ((names (or suites magent-perf--suite-order))
         (results nil)
         (rows nil))
    (dolist (name names)
      (let ((function (gethash name magent-perf--suites)))
        (unless function
          (error "Unknown performance suite: %s" name))
        (let ((result (magent-perf--suite-result name function scale)))
          (push result results)
          (dolist (row (plist-get result :rows))
            (push (append (list :suite (symbol-name name)) row) rows)))))
    (let* ((merged (apply #'magent-perf-merge-results (nreverse results)))
           (rows (nreverse rows))
           (invariants (plist-get merged :invariants))
           (passed (cl-every (lambda (invariant)
                               (plist-get invariant :passed))
                             invariants))
           (result (list :scale scale
                         :rows rows
                         :invariants invariants
                         :passed passed
                         :reports nil
                         :check check)))
      (when print
        (princ (format "Magent performance suites (scale=%s, Emacs %s, %s)\n\n"
                       scale emacs-version system-configuration))
        (magent-perf--print-table rows)
        (princ "\n")
        (magent-perf--print-invariants invariants))
      (when write-reports
        (let ((paths (magent-perf--write-reports result)))
          (setq result (plist-put result :reports paths))
          (when print
            (princ (format "\nReports: %s\n" (string-join paths ", "))))))
      result)))

;;;###autoload
(defun magent-perf-run-batch (&optional scale check)
  "Run the performance suites for SCALE and exit Emacs with a status.
With CHECK non-nil, invariant failure exits non-zero.  The batch entry point
used by the Makefile targets."
  (let* ((result (magent-perf-run :scale (or scale 'quick) :check check))
         (passed (plist-get result :passed)))
    (kill-emacs (if (or passed (not check)) 0 1))))

(provide 'magent-perf-runner)
;;; runner.el ends here
