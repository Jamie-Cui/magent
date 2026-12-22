;;; session.el --- Session persistence performance suite  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Times the schema 7 persistence path: the first save of a conversation, the
;; incremental save performed for each streamed chunk, the snapshot rewrite
;; that happens once the log passes `magent-session-log-max-events', and
;; reloading a saved session.  The invariants assert the two properties the
;; append-only design promises: incremental save cost does not grow with
;; conversation size, and the files reload to the same conversation.

;;; Code:

(require 'cl-lib)
(require 'magent-session)

(declare-function magent-perf-elapse "perf/runner")
(declare-function magent-perf-invariant "perf/runner")
(declare-function magent-perf-measure "perf/runner")
(declare-function magent-perf-merge-results "perf/runner")
(declare-function magent-perf-ratio-invariant "perf/runner")
(declare-function magent-perf-register-suite "perf/runner")
(declare-function magent-perf-row "perf/runner" (case metric stats &rest args))
(declare-function magent-perf-stats "perf/runner")

(defvar magent-perf-samples)

(defconst magent-perf-session--message-size 16384
  "Characters in each synthetic message body.")

(defconst magent-perf-session--id "perf-session"
  "Session id used by the synthetic fixtures.")

(defun magent-perf-session--sizes (scale)
  "Return the conversation content sizes measured at SCALE."
  (if (eq scale 'full)
      '(1048576 4194304 8388608)
    '(1048576 4194304)))

(defun magent-perf-session--turns (size)
  "Return the turn count giving SIZE characters of message content."
  (max 1 (/ size (* 2 magent-perf-session--message-size))))

(defun magent-perf-session--with-directory (directory function)
  "Call FUNCTION with session persistence routed to DIRECTORY.
Logging is disabled so the log buffer does not grow inside measurements."
  (let ((magent-session-directory directory)
        (magent-enable-logging nil))
    (funcall function)))

(defun magent-perf-session--session (turns)
  "Return an unsaved session holding TURNS turns of synthetic messages."
  (let* ((session (magent-session-create
                   :id magent-perf-session--id
                   :metadata (list (cons 'title "performance fixture"))))
         (thread (magent-thread-create
                  :id magent-perf-session--id
                  :session-id magent-perf-session--id
                  :scope 'global
                  :status 'idle
                  :metadata '(:source magent)))
         (user-body (make-string magent-perf-session--message-size ?u))
         (assistant-body (make-string magent-perf-session--message-size ?z)))
    (setf (magent-session-thread session) thread)
    (dotimes (index turns)
      (let* ((turn (magent-thread-create-turn
                    thread (format "request %d" index)))
             (turn-id (magent-thread-turn-id turn)))
        (magent-thread-record-message thread turn-id 'user user-body)
        (magent-thread-record-message thread turn-id 'assistant assistant-body)
        (magent-thread-complete-turn thread turn-id)))
    session))

(defun magent-perf-session--header-path (directory)
  "Return the header file path for the fixture session under DIRECTORY."
  (expand-file-name
   (concat magent-perf-session--id ".json")
   (expand-file-name "global" directory)))

(defun magent-perf-session--file-bytes (file)
  "Return FILE's size in bytes, or zero when FILE is missing."
  (if (file-exists-p file)
      (file-attribute-size (file-attributes file))
    0))

(defun magent-perf-session--total-bytes (directory)
  "Return the bytes occupied by the fixture session files in DIRECTORY."
  (let ((header (magent-perf-session--header-path directory))
        (stem (file-name-sans-extension
               (magent-perf-session--header-path directory))))
    (+ (magent-perf-session--file-bytes header)
       (magent-perf-session--file-bytes (concat stem ".jsonl"))
       (magent-perf-session--file-bytes (concat stem ".snapshot")))))

(defun magent-perf-session--last-message-item (thread)
  "Return the last item of THREAD's final turn."
  (car (last (magent-thread-turn-items
              (car (last (magent-thread-turns thread)))))))

(defun magent-perf-session--stream-invariant (case-name header thread)
  "Check that HEADER reloads the streamed THREAD for CASE-NAME before compaction."
  (let* ((session (plist-get (magent-session-read-file header) :session))
         (loaded (and session (magent-session-thread session)))
         (actual (and loaded (magent-perf-session--last-message-item loaded)))
         (expected (magent-perf-session--last-message-item thread))
         (seq (and loaded (magent-thread-last-event-seq loaded)))
         (expected-seq (magent-thread-last-event-seq thread))
         (matched
          (and actual
               (equal (magent-thread-item-id actual) (magent-thread-item-id expected))
               (equal (magent-thread-item-content actual)
                      (magent-thread-item-content expected)))))
    (magent-perf-invariant
     (format "%s reloads streamed content before compaction" case-name)
     (and matched (equal seq expected-seq))
     (format "seq %s/%s, message %s" seq expected-seq
             (if matched "matches" "missing or different")))))

(defun magent-perf-session--initial-save (turns)
  "Return (STATS BYTES) for the first save of a TURNS conversation.
Every sample builds a fresh conversation, because only the first save of a
session writes the initial snapshot."
  (let ((times nil)
        (bytes 0))
    (dotimes (_ magent-perf-samples)
      (let ((directory (make-temp-file "magent-perf-initial-" t)))
        (unwind-protect
            (magent-perf-session--with-directory
             directory
             (lambda ()
               (let ((session (magent-perf-session--session turns)))
                 (push (magent-perf-elapse
                        (lambda ()
                          (magent-session-save-for-session session 'global)))
                       times)
                 (setq bytes (magent-perf-session--total-bytes directory)))))
          (delete-directory directory t))))
    (list (magent-perf-stats times) bytes)))

(defun magent-perf-session--rows-for-size (size)
  "Measure every persistence case for conversation content SIZE.
Return a plist with `:rows', `:stream' statistics, and `:invariants'."
  (let* ((turns (magent-perf-session--turns size))
         (case-name (format "content=%d" size))
         (initial (magent-perf-session--initial-save turns))
         (rows (list
                 (magent-perf-row
                  case-name "initial-save" (car initial) :unit "ms"
                  :detail (format "%d turns, %.1f MiB persisted"
                                  turns (/ (cadr initial) 1048576.0))))))
    (let ((directory (make-temp-file "magent-perf-session-" t)))
      (unwind-protect
          (let ((measured
                 (magent-perf-session--with-directory
                  directory
                  (lambda ()
                    (let* ((session (magent-perf-session--session turns))
                           (thread (magent-session-thread session))
                           (header (magent-perf-session--header-path directory))
                           (item (magent-perf-session--last-message-item thread))
                           (chunk "streamed model text chunk ")
                           (save-after-chunk
                            (lambda ()
                              (magent-thread-append-item-content
                               thread item chunk)
                              (magent-session-save-for-session
                               session 'global))))
                      (magent-session-save-for-session session 'global)
                      (let* ((stream
                              (let ((magent-session-log-max-events nil))
                                (magent-perf-measure
                                 save-after-chunk :iterations 5)))
                             (stream-invariant
                              (magent-perf-session--stream-invariant
                               case-name header thread))
                             (snapshot
                              (let ((magent-session-log-max-events 1))
                                (magent-perf-measure
                                 save-after-chunk :iterations 1 :samples 3)))
                             (load (magent-perf-measure
                                    (lambda ()
                                      (magent-session-read-file header))
                                    :iterations 5))
                             (loaded (plist-get
                                      (magent-session-read-file header)
                                      :session)))
                        (list :stream stream
                              :stream-invariant stream-invariant
                              :snapshot snapshot
                              :load load
                              :loaded-turns
                              (length (magent-thread-turns
                                       (magent-session-thread loaded)))
                              :loaded-items
                              (length (magent-thread-all-items
                                       (magent-session-thread loaded)))
                              :expected-turns turns
                              :expected-items
                              (length (magent-thread-all-items thread)))))))))
            (let ((stream (plist-get measured :stream))
                  (snapshot (plist-get measured :snapshot))
                  (load (plist-get measured :load)))
              (list
               :rows
               (append rows
                       (list
                        (magent-perf-row
                         case-name "stream-save" stream :unit "ms"
                         :detail (format "%d turns, one appended chunk" turns))
                        (magent-perf-row
                         case-name "snapshot-save" snapshot :unit "ms"
                         :detail "log-max-events=1, snapshot per save")
                        (magent-perf-row
                         case-name "load" load :unit "ms"
                         :detail (format "%d turns" turns))))
               :stream stream
               :invariants
               (list
                (plist-get measured :stream-invariant)
                (magent-perf-invariant
                 (format "%s reloads every turn and item" case-name)
                 (and (= (plist-get measured :loaded-turns)
                         (plist-get measured :expected-turns))
                      (= (plist-get measured :loaded-items)
                         (plist-get measured :expected-items)))
                 (format "turns %s/%s items %s/%s"
                         (plist-get measured :loaded-turns)
                         (plist-get measured :expected-turns)
                         (plist-get measured :loaded-items)
                         (plist-get measured :expected-items)))))))
        (delete-directory directory t)))))

(defun magent-perf-session-suite (scale)
  "Run the session persistence suite at SCALE."
  (let ((rows nil)
        (invariants nil)
        (smallest nil)
        (largest nil))
    (dolist (size (magent-perf-session--sizes scale))
      (let ((result (magent-perf-session--rows-for-size size)))
        (setq rows (append rows (plist-get result :rows))
              invariants (append invariants (plist-get result :invariants)))
        (if (null smallest)
            (setq smallest (plist-get result :stream))
          (setq largest (plist-get result :stream)))))
    (list :rows rows
          :invariants
          (append invariants
                  (list (magent-perf-ratio-invariant
                         "incremental save is independent of conversation size"
                         (plist-get largest :median)
                         (plist-get smallest :median)
                         2.5))))))

(magent-perf-register-suite 'session #'magent-perf-session-suite)

(provide 'magent-perf-suite-session)
;;; session.el ends here
