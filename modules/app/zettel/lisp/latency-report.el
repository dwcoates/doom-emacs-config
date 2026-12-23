;;; latency-report.el --- the editor reports its measurements to the daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; THE ONE PATH EMACS'S MEASUREMENTS TAKE TO THE DAEMON'S METRICS
;; (`ReportLatencies', endpoint_report_latencies.proto).  Two kinds travel
;; it, each queued here by its owner:
;;
;;   startup milestones  startup.el, once the editor's startup has ended
;;   editor latencies    stall.el's command-loop stalls with their
;;                       culprits (stall-culprit.el), elisp-build.el's
;;                       pushed elisp reloads
;;
;; A MEASUREMENT IS KEPT UNTIL A REPORT OF IT IS ACKNOWLEDGED.  It stays in
;; its queue while a report carrying it is out, and leaves only on the
;; daemon's answer, so a report that did not arrive (a daemon handover, no
;; link) loses nothing: the next link edge sends it again.  Every answer ends
;; the batch: a success recorded it, and a refusal is a defect the same batch
;; would only repeat, so it is recorded at ERROR and dropped.
;;
;; ONE REPORT AT A TIME.  Startup milestones are sent at once; an editor
;; latency is sent a short while after it is recorded
;; (`zettel-workspace-latency-report-delay'), so a burst of stalls is one call.
;; Nothing is retried on a timer of its own: a daemon that is down costs no
;; calls until the next link-up or the next measurement.
;;
;; THE EDITOR-LATENCY QUEUE IS BOUNDED (`zettel-workspace-latency-report-max-held'),
;; because a daemon down for a long while would otherwise grow it without
;; end; the oldest are dropped, at WARN, and counted.  A hot reload of this
;; file keeps every queue: they are `defvar's.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

(declare-function zettel-workspace-link-newest "daemon-link" ())
(declare-function zettel-workspace-rpc-report-latencies "rpc" (conn request &rest keys))

(defconst zettel-workspace-latency-report--central
  '(:zettel-workspace-central "the editor's measurements span every workspace")
  "The log scope of every report record.")

(defconst zettel-workspace-latency-report-delay 2.0
  "Seconds after an editor latency is recorded that the batch is sent.")

(defconst zettel-workspace-latency-report-max-held 512
  "The most editor latencies held unsent; the oldest beyond it are dropped.")

(defvar zettel-workspace-latency-report--startup nil
  "Queued startup milestones, oldest first.
Each is a plist (:milestone KEYWORD :daemon KEYWORD :seconds NUMBER) for
`zettel-workspace-wire-encode-reported-editor-startup'.")

(defvar zettel-workspace-latency-report--editor nil
  "Queued editor latencies and stalls, oldest first.
Each is a plist (:kind KEYWORD :seconds NUMBER) for
`zettel-workspace-wire-encode-reported-editor-latency', a stall (:kind
:attributed-stall :seconds NUMBER :culprit PLIST) for
`zettel-workspace-wire-encode-reported-editor-stall', or a memory window (:kind
:memory ...) for `zettel-workspace-wire-encode-reported-editor-memory'.")

(defvar zettel-workspace-latency-report--in-flight nil
  "Non-nil while a report is unanswered.")

(defvar zettel-workspace-latency-report--timer nil
  "The scheduled send of the editor latencies, or nil.")

(defvar zettel-workspace-latency-report--dropped 0
  "Editor latencies dropped to the bound since the last acknowledged report.")

(defun zettel-workspace-latency-report-startup (milestones)
  "Queue the startup MILESTONES, a list of plists, and send them now."
  (setq zettel-workspace-latency-report--startup
        (append zettel-workspace-latency-report--startup milestones))
  (zettel-workspace-latency-report-flush))

(defun zettel-workspace-latency-report-editor (kind seconds)
  "Queue one editor latency of KIND that took SECONDS, and schedule its send."
  (zettel-workspace-latency-report--queue-editor (list :kind kind :seconds seconds)))

(defun zettel-workspace-latency-report-stall (seconds culprit)
  "Queue one command-loop stall of SECONDS held by CULPRIT, and schedule its send.
CULPRIT is the plist `zettel-workspace-stall-culprit-take' answers under
`:culprit'.  It is sent as a ReportedEditorStall."
  (zettel-workspace-latency-report--queue-editor
   (list :kind :attributed-stall :seconds seconds :culprit culprit)))

(defun zettel-workspace-latency-report-memory (collections seconds bytes)
  "Queue one window of the editor's memory work, and schedule its send.
COLLECTIONS garbage collections ran in the window and took SECONDS
together, and the editor allocated BYTES in it.  It is sent as a
ReportedEditorMemory."
  (zettel-workspace-latency-report--queue-editor
   (list :kind :memory :collections collections :collection-seconds seconds
         :allocated-bytes bytes)))

(defun zettel-workspace-latency-report--queue-editor (entry)
  "Queue the editor measurement ENTRY, bounded, and schedule its send."
  (setq zettel-workspace-latency-report--editor
        (append zettel-workspace-latency-report--editor (list entry)))
  (zettel-workspace-latency-report--trim)
  (unless zettel-workspace-latency-report--timer
    (setq zettel-workspace-latency-report--timer
          (run-at-time zettel-workspace-latency-report-delay nil
                       #'zettel-workspace-latency-report--scheduled))))

(defun zettel-workspace-latency-report--trim ()
  "Drop the oldest editor latencies past the bound, at WARN."
  (let ((excess (- (length zettel-workspace-latency-report--editor)
                   zettel-workspace-latency-report-max-held)))
    (when (> excess 0)
      (setq zettel-workspace-latency-report--editor
            (nthcdr excess zettel-workspace-latency-report--editor)
            zettel-workspace-latency-report--dropped
            (+ zettel-workspace-latency-report--dropped excess))
      (zettel-workspace--warn zettel-workspace-latency-report--central
                        "elisp.latency-report.overflow dropped={dropped} held={held}"
                        :dropped zettel-workspace-latency-report--dropped
                        :held (length zettel-workspace-latency-report--editor)))))

(defun zettel-workspace-latency-report--scheduled ()
  "The scheduled send came due."
  (setq zettel-workspace-latency-report--timer nil)
  (zettel-workspace-latency-report-flush))

(defun zettel-workspace-latency-report-flush (&rest _connections)
  "Send every queued measurement, when nothing is in flight and a daemon takes it.
The report is daemon-wide, so it goes to the daemon that serves next
\(`zettel-workspace-link-newest'): never to one a handover is leaving.  Also the
handler of every link edge that answers a new daemon (up, a successor's
acceptance, a promotion), so what waited is sent there."
  (let ((conn (and (not zettel-workspace-latency-report--in-flight)
                   (or zettel-workspace-latency-report--startup
                       zettel-workspace-latency-report--editor)
                   (zettel-workspace-link-newest))))
    (when conn
      (let ((startup zettel-workspace-latency-report--startup)
            (editor zettel-workspace-latency-report--editor))
        (setq zettel-workspace-latency-report--in-flight t)
        (zettel-workspace--log zettel-workspace-latency-report--central
                         "elisp.latency-report.send milestones={milestones} latencies={latencies}"
                         :milestones (length startup) :latencies (length editor))
        (zettel-workspace-rpc-report-latencies
         conn
         (list :editor-startup startup :editor-latencies editor)
         :on-response (lambda (response)
                        (zettel-workspace-latency-report--answered startup editor response))
         :on-failure (lambda (detail)
                       (zettel-workspace-latency-report--failed startup editor detail)))))))

(defun zettel-workspace-latency-report--answered (startup editor response)
  "The daemon answered the report of STARTUP and EDITOR with RESPONSE.
Every answer ends the batch; what was queued meanwhile is sent next."
  (setq zettel-workspace-latency-report--in-flight nil
        zettel-workspace-latency-report--startup
        (cl-set-difference zettel-workspace-latency-report--startup startup :test #'eq)
        zettel-workspace-latency-report--editor
        (cl-set-difference zettel-workspace-latency-report--editor editor :test #'eq))
  (pcase (plist-get response :arm)
    (:success
     (zettel-workspace--info zettel-workspace-latency-report--central
                       "elisp.latency-report.ok milestones={milestones} latencies={latencies} outcome={outcome} dropped={dropped}"
                       :milestones (length startup) :latencies (length editor)
                       :outcome (plist-get (plist-get response :value) :arm)
                       :dropped zettel-workspace-latency-report--dropped)
     (setq zettel-workspace-latency-report--dropped 0))
    (:error
     (zettel-workspace--error zettel-workspace-latency-report--central
                        "elisp.latency-report.refused milestones={milestones} latencies={latencies} cause={cause}"
                        :milestones (length startup) :latencies (length editor) :cause (prin1-to-string (plist-get response :value))))
    (arm
     (zettel-workspace--error zettel-workspace-latency-report--central
                        "elisp.latency-report.unknown-arm milestones={milestones} latencies={latencies} arm={arm}"
                        :milestones (length startup) :latencies (length editor) :arm (prin1-to-string arm))))
  (zettel-workspace-latency-report-flush))

(defun zettel-workspace-latency-report--failed (startup editor detail)
  "The report of STARTUP and EDITOR did not reach the daemon (DETAIL).
Both stay queued for the next link-up or measurement."
  (setq zettel-workspace-latency-report--in-flight nil)
  (zettel-workspace--info zettel-workspace-latency-report--central
                    "elisp.latency-report.deferred milestones={milestones} latencies={latencies} detail={detail}"
                    :milestones (length startup) :latencies (length editor) :detail (prin1-to-string detail)))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-latency-report-flush)
(add-hook 'zettel-workspace-link-handover-functions #'zettel-workspace-latency-report-flush)
(add-hook 'zettel-workspace-link-promote-functions #'zettel-workspace-latency-report-flush)

(provide 'latency-report)

;;; latency-report.el ends here
