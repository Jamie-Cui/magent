;;; ledger.el --- Ledger event, replay, and snapshot performance suite  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Times the ledger primitives that run on every streaming chunk and every
;; persisted turn: event append, streamed content append, item lookup, snapshot
;; round-trip, and journal replay.

;;; Code:

(require 'cl-lib)
(require 'magent-ledger)

(declare-function magent-perf-invariant "perf/runner")
(declare-function magent-perf-measure "perf/runner")
(declare-function magent-perf-merge-results "perf/runner")
(declare-function magent-perf-ratio-invariant "perf/runner")
(declare-function magent-perf-register-suite "perf/runner")
(declare-function magent-perf-repeat-string "perf/runner")
(declare-function magent-perf-row "perf/runner" (case metric stats &rest args))

(defun magent-perf-ledger--status-event (thread)
  "Return a cheap thread status event for THREAD."
  (magent-thread-event-create
   :type 'thread-status-changed
   :thread-id (magent-thread-id thread)
   :payload (list :status 'idle)))

(defun magent-perf-ledger--journal-thread (events)
  "Return a thread whose journal already holds EVENTS status changes."
  (let ((thread (magent-thread-create)))
    (dotimes (_ events)
      (magent-thread-append-event
       thread (magent-perf-ledger--status-event thread)))
    thread))

(defun magent-perf-ledger--conversation-thread (turns message-size)
  "Return a thread with TURNS completed turns of MESSAGE-SIZE text each."
  (let ((thread (magent-thread-create))
        (body (magent-perf-repeat-string "y" message-size)))
    (dotimes (index turns)
      (let* ((turn (magent-thread-create-turn
                    thread (format "request %d" index)))
             (turn-id (magent-thread-turn-id turn)))
        (magent-thread-record-message thread turn-id 'user "hello")
        (magent-thread-record-message thread turn-id 'assistant body)
        (magent-thread-complete-turn thread turn-id)))
    thread))

(defun magent-perf-ledger--journal-append (scale)
  "Measure per-event append cost against journal size at SCALE."
  (let* ((sizes (if (eq scale 'full) '(1000 10000 100000) '(1000 10000)))
         (rows nil)
         (smallest nil)
         (largest nil))
    (dolist (size sizes)
      (let* ((thread (magent-perf-ledger--journal-thread size))
             (stats (magent-perf-measure
                     (lambda ()
                       (magent-thread-append-event
                        thread (magent-perf-ledger--status-event thread)))
                     :iterations 200)))
        (push (magent-perf-row
               (format "journal=%d" size)
               "append-event" stats :unit "us"
               :detail (format "%d journal events" size))
              rows)
        (if (null smallest)
            (setq smallest stats)
          (setq largest stats))))
    (list :rows (nreverse rows)
          :invariants
          (list (magent-perf-ratio-invariant
                 "journal append is independent of journal size"
                 (plist-get largest :median)
                 (plist-get smallest :median)
                 3.0)))))

(defun magent-perf-ledger--content-append (scale)
  "Measure per-chunk append cost against accumulated message size at SCALE."
  (let* ((sizes (if (eq scale 'full)
                    '(16384 262144 1048576)
                  '(16384 262144)))
         (chunk "streamed model text chunk ")
         (rows nil))
    (dolist (size sizes)
      (let* ((thread (magent-thread-create))
             (turn (magent-thread-create-turn thread "request"))
             (item (magent-thread-start-item
                    thread (magent-thread-turn-id turn) 'message
                    :role 'assistant
                    :content (magent-perf-repeat-string "x" size)))
             (iterations (if (> size 65536) 10 100))
             (stats (magent-perf-measure
                     (lambda ()
                       (magent-thread-append-item-content thread item chunk))
                     :iterations iterations)))
        (push (magent-perf-row
               (format "message=%d" size)
               "content-append" stats :unit "us"
               :detail (format "chunk=%d bytes" (length chunk)))
              rows)))
    (list :rows (nreverse rows))))

(defun magent-perf-ledger--lookup (scale)
  "Measure per-chunk lookup cost against conversation turn count at SCALE."
  (let* ((turn-counts (if (eq scale 'full) '(10 100 400) '(10 100)))
         (rows nil))
    (dolist (count turn-counts)
      (let* ((thread (magent-perf-ledger--conversation-thread count 1024))
             (target (car (last (magent-thread-turn-items
                                 (car (last (magent-thread-turns thread)))))))
             (stats (magent-perf-measure
                     (lambda ()
                       (magent-thread-append-item-content
                        thread target "chunk "))
                     :iterations 20)))
        (push (magent-perf-row
               (format "turns=%d" count)
               "content-append-lookup" stats :unit "us"
               :detail (format "%d turns, %d items"
                               count (length (magent-thread-all-items thread))))
              rows)))
    (list :rows (nreverse rows))))

(defun magent-perf-ledger--snapshot (scale)
  "Measure snapshot serialization and restoration at SCALE."
  (let* ((turns (if (eq scale 'full) 200 50))
         (thread (magent-perf-ledger--conversation-thread turns 2048))
         (stats (magent-perf-measure
                 (lambda ()
                   (magent-thread-snapshot-from-alist
                    (magent-thread-snapshot-to-alist thread)))
                 :iterations 1))
         (restored (magent-thread-snapshot-from-alist
                    (magent-thread-snapshot-to-alist thread)))
         (rows (list (magent-perf-row
                      (format "turns=%d" turns)
                      "snapshot-roundtrip" stats :unit "ms"
                      :detail (format "%d turns, %d items"
                                      turns
                                      (length (magent-thread-all-items thread))))))
         (invariant
          (magent-perf-invariant
           "snapshot round-trip preserves turns, items, and event seq"
           (and (= (length (magent-thread-turns restored))
                   (length (magent-thread-turns thread)))
                (= (length (magent-thread-all-items restored))
                   (length (magent-thread-all-items thread)))
                (equal (magent-thread-last-event-seq restored)
                       (magent-thread-last-event-seq thread)))
           (format "turns=%d items=%d seq=%s"
                   (length (magent-thread-turns restored))
                   (length (magent-thread-all-items restored))
                   (magent-thread-last-event-seq restored)))))
    (list :rows rows :invariants (list invariant))))

(defun magent-perf-ledger--replay (scale)
  "Measure full journal replay from scratch at SCALE.
A nil snapshot starts an empty thread, so this measures replay alone."
  (let* ((turns (if (eq scale 'full) 200 50))
         (thread (magent-perf-ledger--conversation-thread turns 2048))
         (events (magent-thread-journal thread))
         (stats (magent-perf-measure
                 (lambda () (magent-thread-replay nil events))
                 :iterations 1))
         (replayed (magent-thread-replay nil events))
         (rows (list (magent-perf-row
                      (format "turns=%d" turns)
                      "journal-replay" stats :unit "ms"
                      :detail (format "%d events" (length events)))))
         (invariant
          (magent-perf-invariant
           "journal replay preserves thread identity, turns, and event seq"
           (and (equal (magent-thread-id replayed) (magent-thread-id thread))
                (= (magent-thread-created-at replayed)
                   (magent-thread-event-created-at (car events)))
                (= (length (magent-thread-turns replayed))
                   (length (magent-thread-turns thread)))
                (equal (magent-thread-last-event-seq replayed)
                       (magent-thread-last-event-seq thread)))
           (format "turns=%d events=%d seq=%s"
                   (length (magent-thread-turns replayed))
                   (length events)
                   (magent-thread-last-event-seq replayed)))))
    (list :rows rows :invariants (list invariant))))

(defun magent-perf-ledger-suite (scale)
  "Run the ledger suite at SCALE and return its report plist."
  (apply #'magent-perf-merge-results
         (list (magent-perf-ledger--journal-append scale)
               (magent-perf-ledger--content-append scale)
               (magent-perf-ledger--lookup scale)
               (magent-perf-ledger--snapshot scale)
               (magent-perf-ledger--replay scale))))

(magent-perf-register-suite 'ledger #'magent-perf-ledger-suite)

(provide 'magent-perf-suite-ledger)
;;; ledger.el ends here
