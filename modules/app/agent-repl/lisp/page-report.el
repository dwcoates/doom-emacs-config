;;; page-report.el --- the editor tells the daemon which pages its web view holds -*- lexical-binding: t; -*-
;;; Commentary:
;; WHY A PAGE IS LOADED IS THIS EDITOR'S FACT (endpoint_report_page_state.proto).
;; Every load goes through `agent-repl-page-unload-load', and every unload
;; through `agent-repl-webhost-remove'; each tells the daemon here, with its
;; reason, so the daemon's page metrics (agentrepl_pages_loaded and its
;; counters) and the sidebar's loaded-page count know why each page was
;; loaded, not only what visibility makes eligible.  Which pages are held
;; is the daemon's own count of the page views that registered with it:
;; this editor's table is what it holds, and the daemon records any
;; disagreement between the two that stands.
;;
;; THE DAEMON HOLDS THE STATE ONLY WHILE THE WORKSPACE'S HOST STREAM STANDS, so
;; a restarted Emacs or a daemon that took a workspace over never counts a
;; page nobody holds.  This editor therefore RESTATES what it holds each time a
;; workspace's host stream is subscribed (`agent-repl-page-report-restate'),
;; and every streamed workspace each time this file loads
;; (`agent-repl-page-report-restate-streamed'): a restatement is never counted.  A page a host reload deferred is held
;; here and not by the host, so it is restated not held, and again held once
;; it is handed over.
;;
;; THE REASON LIVES WITH THE PAGE.  The web host keeps each held page's load
;; reason in the page's own entry (`agent-repl-webhost-ensure-page'), so a
;; restatement on any host stream, the successor's after a handover
;; included, reads the reason the page was loaded for, and no page is held
;; without one.
;;
;; EACH HELD PAGE NAMES ITS WEB CONTENT PROCESS.  Every loaded page is a web
;; view of its own (webhost.el), in a WebKit process of its own, and a
;; loaded or held report carries that process's pid once the view has one
;; (`agent-repl-webhost-page-pid'), so the daemon names each process's page
;; in its footprint and stall records.  A view's first process, and a reload
;; or a crash relaunch onto another, are each restated with the new pid
;; (`agent-repl--webhost-note-process').
;;
;; EVERY REPORT NAMES THIS EMACS (`agent-repl-editor-instance'), as its host
;; streams and its pages' own streams do: several editors can link to one
;; daemon, and the daemon keeps each editor's reports apart, so a report
;; sets and forgets only this editor's page.
;;
;; FIRE AND FORGET: a report that does not land is recorded by
;; `agent-repl-host--send-subject-verb' and changes nothing here; the next
;; report or restatement corrects the daemon's view.
;;
;; A WORKSPACE'S REPORTS REACH THE DAEMON IN THE ORDER THEY WERE MADE.  Each
;; is a separate unary call, and two in flight at once can land in either
;; order (2026-11-25 12:33, a load sent before a release landed after the
;; release's unload, and the daemon counted a page no web view held).  So a
;; workspace has at most one report in flight, and the next is sent only
;; once the daemon has answered it or the call has failed
;; (`agent-repl-page-report--lines').

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(declare-function agent-repl-host--send-subject-verb "host" (ws op rpc on-success on-not-sent &optional extra))
(declare-function agent-repl-host-ref "host" (ws))
(declare-function agent-repl-host-streamed-workspaces "host" ())
(declare-function agent-repl-serial-queue-send "core" (lines key send))
(declare-function agent-repl-rpc-report-page-state "rpc" (conn request &rest keys))
(declare-function agent-repl-editor-instance "rpc" ())
(declare-function agent-repl-webhost-has-page-p "webhost" (ws))
(declare-function agent-repl-webhost-page-reason "webhost" (ws))
(declare-function agent-repl-webhost-page-deferred-p "webhost" (ws))
(declare-function agent-repl-webhost-page-pid "webhost" (ws))

(defconst agent-repl-page-report-load-reasons
  '(shown allocated slot load-requested ungated)
  "Every reason a page is loaded, as `agent-repl-page-unload-load' names it.")

(defconst agent-repl-page-report-held-reasons
  (append agent-repl-page-report-load-reasons '(held-before-reasons))
  "Every reason a held page may carry: a load reason, or `held-before-reasons',
a page a running Emacs held before it kept a reason with each page
\(`agent-repl--webhost-migrate-page-entries') or held under a reason this
build no longer names (`agent-repl-webhost-page-reason').  It is never a
load's.")

(defconst agent-repl-page-report-unload-reasons
  '(deallocated detached released)
  "Every reason a page is dropped.")

(defun agent-repl-page-report--keyword (why)
  "WHY, a reason symbol, as the wire's keyword."
  (intern (concat ":" (symbol-name why))))

(defvar agent-repl-page-report--lines (make-hash-table :test 'equal)
  "Each workspace's reports not yet answered, by its daemon id, the one in
flight first (`agent-repl-serial-queue-send').")

(defun agent-repl-page-report--send (ws arm reason &optional pid)
  "Send WS's page report ARM with REASON (a symbol, or nil for `:not-held'),
once every earlier report of WS's daemon id has been answered.  PID, the
page view's web content process, rides a `:loaded' or `:held' report.
A workspace with no daemon ref yet is sent at once, which skips it
\(`agent-repl-host--send-subject-verb')."
  (let ((report (append (list :arm arm :value (and reason (agent-repl-page-report--keyword reason)))
                        (and pid (list :pid pid))))
        (id (plist-get (agent-repl-host-ref ws) :id)))
    (if (null id)
        (agent-repl-page-report--call ws report #'ignore)
      (agent-repl-serial-queue-send
       agent-repl-page-report--lines id
       (lambda (done) (agent-repl-page-report--call ws report done))))))

(defun agent-repl-page-report--call (ws report done)
  "Send WS's REPORT, calling DONE once the daemon answered or the call failed.
The report names this Emacs (`agent-repl-editor-instance'), so the daemon
sets and forgets only this editor's page of WS."
  (agent-repl-host--send-subject-verb
   ws "page-state" #'agent-repl-rpc-report-page-state
   done done
   (list :report report :editor (agent-repl-editor-instance))))

(defun agent-repl-page-report-check-load-reason (ws why)
  "Signal unless WHY is a reason WS's page is loaded for.
A reason no load path names is a defect: recorded at ERROR and signalled,
before the page is held or anything is sent."
  (unless (memq why agent-repl-page-report-load-reasons)
    (agent-repl--error ws "elisp.page-report.unknown-reason ws={ws} why={why}" :ws ws :why why)
    (error "page-report: %S is no reason a page is loaded" why)))

(defun agent-repl-page-report-loaded (ws why)
  "Tell the daemon WS's page was just loaded, for WHY."
  (agent-repl-page-report-check-load-reason ws why)
  (agent-repl-page-report--send ws :loaded why (agent-repl-webhost-page-pid ws)))

(defun agent-repl-page-report-unloaded (ws why)
  "Tell the daemon WS's page was just dropped, for WHY."
  (unless (memq why agent-repl-page-report-unload-reasons)
    (agent-repl--error ws "elisp.page-report.unknown-unload-reason ws={ws} why={why}" :ws ws :why why)
    (error "page-report: %S is no reason a page is dropped" why))
  (agent-repl-page-report--send ws :unloaded why))

(defun agent-repl-page-report-restate (ws)
  "Restate to the daemon whether the web view holds WS's page, and why.
Called on every subscribe of WS's host stream, and when a host reload
defers WS's page or hands it over (`agent-repl--webhost-restate-page').
The reason is the one the page holds (`agent-repl-webhost-page-reason').
A DEFERRED PAGE IS RESTATED NOT HELD: a reload kept it held here with no
view until it is shown (`agent-repl-webhost-page-deferred-p'), and the
daemon's view follows the page views (2026-11-27: every handover restated
a dozen deferred pages held, against a census of a few frames).  A page
held with no reason breaks the one-load-path invariant: it is recorded at
ERROR and nothing is restated, so the daemon counts no page it cannot
explain.  A held page names its view's process when it has one."
  (let ((held (and (agent-repl-webhost-has-page-p ws)
                   (not (agent-repl-webhost-page-deferred-p ws))))
        (why (agent-repl-webhost-page-reason ws)))
    (cond
     ((and held why)
      (agent-repl-page-report--send ws :held why (agent-repl-webhost-page-pid ws)))
     (held
      (agent-repl--error ws "elisp.page-report.held-without-reason ws={ws}" :ws ws))
     (t
      (agent-repl-page-report--send ws :not-held nil)))))

;;;; ---- A load restates every streamed workspace ----

(defun agent-repl-page-report-restate-streamed ()
  "Restate the page of every workspace whose host stream stands, and answer
how many.  Run each time this file loads.
A LOAD OF THIS FILE OVER EARLIER STATE CAN FIND THE DAEMON COUNTING A PAGE
THIS EDITOR NO LONGER HOLDS: a build whose page view kill could stop to ask
aborted the removal before it reported the page unloaded, and the daemon
kept the page held with no page view standing until that workspace's host
stream was next subscribed (2026-12-15 12:07:55, `daemon.pageheld.views'
cause=emacs_only).  Restating every streamed workspace makes the daemon's
record follow this editor's table again.  A fresh Emacs has no stream when
this runs, so it restates nothing."
  (let ((workspaces (agent-repl-host-streamed-workspaces)))
    (mapc #'agent-repl-page-report-restate workspaces)
    (agent-repl--info '(:agent-repl-central "the restatement spans every streamed workspace")
                      "elisp.page-report.restated-on-load workspaces={count}"
                      :count (length workspaces))
    (length workspaces)))

(agent-repl-page-report-restate-streamed)

(provide 'page-report)
;;; page-report.el ends here
