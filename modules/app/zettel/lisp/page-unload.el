;;; page-unload.el --- a visible workspace holds its page while the daemon's verdict says so -*- lexical-binding: t; -*-
;;; Commentary:
;; A LOADED PAGE COSTS A WEB CONTENT PROCESS.  Every loaded workspace page is
;; a web view of its own (webhost.el), in a WebKit process of its own with
;; its own JS heap, kept live while hidden.  So a page is loaded only for a
;; workspace the user can see.
;;
;; THE DAEMON DECIDES WHICH (owner rulings, 2026-11-21 and 2026-11-24).  A
;; workspace that is not visible (frontend.v1.RosterRowVisibility) has no
;; slot here at all: this editor holds a perspective, a composer, a host
;; stream and a page for exactly the workspaces the daemon calls visible or
;; selected (`zettel-workspace-roster-row-visible-p'), and tears the rest down
;; whole, page included.  For a visible one, the daemon's PAGE VERDICT
;; (frontend.v1.RosterRowPage, `zettel-workspace-roster-page-loaded-p') says
;; whether its page is held: the selection, a working workspace, an unread
;; result for an hour after its turn ended, and a workspace the user just
;; left for its grace (sixty seconds, or fifteen minutes when the visit first
;; marked it viewed), and past those the ten most recently loaded pages
;; (the daemon's recent floor).  The daemon re-renders when one of those
;; clocks runs out, so nothing here weighs a status or a clock: this file only
;; loads a page the verdict holds and unloads one it lets go while it is not
;; shown.
;;
;; A PAGE IS LOADED AT EXACTLY THREE MOMENTS, all through
;; `zettel-workspace-page-unload-load', the one caller of
;; `zettel-workspace-webhost-ensure-page' (test-page-unload.el holds it so): the
;; user shows the workspace (or clicks a gate's load button, or answers the
;; gate it shows); the daemon's verdict turns `loaded' while its slot holds
;; no page; or its slot is made while the verdict holds it.  No shim is ever
;; started to load a page: a prompt alone starts one.
;;
;; A COLD-GATED PAGE IS HELD BACK UNTIL THE USER ASKS FOR IT (owner request,
;; 2026-10-30).  That hold concerns the cold read, not visibility.  The gate
;; is the webhost's own (webapp/src/host/gate.ts), so it stands without the
;; page, and a user switching rapidly past cold-gated workspaces would
;; otherwise load a whole page for each.  So a cold-gated workspace's slot is
;; made with no page, its show loads nothing: the webhost's chrome view draws
;; a load button where the page would be (`zettel-workspace-webhost-hold-back'),
;; and its click
;; loads the page (`zettel-workspace-page-unload-load-requested').  A gate answered
;; while its page is held back on screen loads the page with no click.
;;
;; THE GATE IS PART OF THE DAEMON'S PAGE VERDICT (owner report, 2026-12-15).
;; The verdict holds no page for a workspace at its cold gate, so whether a
;; page is loaded is ONE pushed fact, never the verdict combined with a
;; status arm: two facts pushed separately race, and a transient arm while
;; the workspace opened once loaded a page behind its gate.  A gate that
;; stands on an already loaded page lets that page go like any other the
;; verdict lets go: it stays while the host shows it (the webapp draws the
;; gate over it), and is unloaded once the user looks away.  The user's ask
;; (the load button) loads a page the verdict does not hold, and that page
;; follows the same rule.
;;
;; A PAGE DROPPED WHILE ITS WORKSPACE STAYS OPEN IS ANNOUNCED FIRST (owner
;; ruling, 2026-10-20).  A hide and a closed panel drop a page their
;; workspace keeps; its web stream ends with the page, and the daemon would
;; draw that end as a broken link, blue.  So the daemon is told first
;; \(`zettel-workspace-page-drop-announced'), and the page goes only once it has
;; answered.  A workspace that stops being visible needs no announcement:
;; the daemon decided it, and reads its streams' close as no severed hop.
;;
;; A DROPPED PAGE KEEPS ITS SLOT.  The slot buffer is free, a display of the
;; chrome view while its page is gone, and its windows are the workspace's
;; panels.  So a page is UNLOADED exactly when its workspace holds a live slot
;; no page is held for (`zettel-workspace-page-unloaded-p'), a fact read off the
;; two, never a
;; flag beside them; and showing that slot puts its page back
;; \(`zettel-workspace-page-unload-note-shown').
;;
;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--ws-put "zettel-workspace-workspace" (ws key value))
(declare-function zettel-workspace--live-ws-names "zettel-workspace-workspace" ())
(declare-function zettel-workspace--log-workspace-departing-p "zettel-workspace-core" (ws))
(declare-function zettel-workspace-webhost-ensure-page "webhost" (ws why))
(declare-function zettel-workspace-webhost-has-page-p "webhost" (ws))
(declare-function zettel-workspace-webhost-hold-back "webhost" (ws))
(declare-function zettel-workspace-webhost-held-back-p "webhost" (ws))
(declare-function zettel-workspace-host-report-page-unloading "host" (ws on-reported on-not-reported))
(declare-function zettel-workspace-roster-status-for-ws "roster" (ws))
(declare-function zettel-workspace-roster-page-loaded-p "roster" (ws))
(declare-function zettel-workspace-webhost-remove "webhost" (ws &optional unloading))
(declare-function zettel-workspace-page-report-loaded "page-report" (ws why))
(declare-function zettel-workspace-page-report-check-load-reason "page-report" (ws why))
(declare-function zettel-workspace-page-report-unloaded "page-report" (ws why))
(defvar zettel-workspace-roster-update-functions)

(defvar zettel-workspace-page-unload--shown nil
  "The workspace whose page the host shows, or nil.")

(defun zettel-workspace-page-unload--gated-p (ws)
  "Non-nil when WS stands at its cold gate, so its page is held back."
  (eq (zettel-workspace-roster-status-for-ws ws) :cold-gate))

(defun zettel-workspace-page-unload-wanted-p (ws)
  "Non-nil when WS's page should be loaded now, before anyone shows it.
It is wanted when the daemon='s page verdict holds it
(`zettel-workspace-roster-page-loaded-p'), the one fact: the verdict holds no
page
for a workspace at its cold gate, so no status is read beside it.  A slot
made for a workspace that is not wanted is made with no page
(`zettel-workspace--frontend-ensure-webview-buffer'); its show loads the page,
or
holds it back at a gate (`zettel-workspace-page-unload-note-shown')."
  (zettel-workspace-roster-page-loaded-p ws))

(defun zettel-workspace-page-unload-load (ws why)
  "Load WS\='s page in the host, for WHY, a symbol the record names.
THE ONE PATH THAT LOADS A PAGE (see the commentary): every load is a
show, a gate the user answered or asked past, a session come up for
work, or a slot made while its page is wanted."
  (zettel-workspace-page-report-check-load-reason ws why)
  (zettel-workspace--info ws "elisp.page-unload.loaded ws={ws} reason={why}" :ws ws :why why)
  (prog1 (zettel-workspace-webhost-ensure-page ws why)
    (zettel-workspace-page-report-loaded ws why)))

(defun zettel-workspace-page-unload-note-shown (ws)
  "Record that the host now shows WS's page.
An unloaded page is loaded first (`zettel-workspace-page-unload-load'),
unless WS is cold-gated: its page is then held back, and the host draws a
load button in its place (`zettel-workspace-webhost-hold-back').  The workspace
shown before keeps its page while the daemon\='s verdict holds it, and is
unloaded by the roster push that lets it go
\(`zettel-workspace-page-unload-on-roster-update')."
  (when (zettel-workspace-page-unloaded-p ws)
    (if (zettel-workspace-page-unload--gated-p ws)
        (zettel-workspace-page-unload--hold-back ws)
      (zettel-workspace-page-unload-load ws 'shown)))
  (setq zettel-workspace-page-unload--shown ws))

(defun zettel-workspace-page-unload--releasable-p (ws)
  "Non-nil when WS's page is loaded and goes: the daemon\='s verdict lets it go.
WS is not the workspace the host shows, and no drop of its page is in
flight."
  (and (zettel-workspace-webhost-has-page-p ws)
       (not (equal ws zettel-workspace-page-unload--shown))
       (not (zettel-workspace--ws-get ws :page-unloading))
       (not (zettel-workspace-roster-page-loaded-p ws))))

(defun zettel-workspace-page-unload--release (ws)
  "Unload WS='s page, the daemon='s verdict letting it go while it is not shown.
WS stays open, so the daemon is told first
(`zettel-workspace-page-drop-announced'),
and the page goes only if it is still releasable then; its slot stays, so
showing WS loads the page again (`zettel-workspace-page-unload-note-shown')."
  (zettel-workspace--info ws "elisp.page-unload.releasing ws={ws}" :ws ws)
  (zettel-workspace-page-drop-announced
   ws
   (lambda () (zettel-workspace-page-unload--releasable-p ws))
   (lambda ()
     (zettel-workspace--info ws "elisp.page-unload.released ws={ws}" :ws ws)
     (when (zettel-workspace-webhost-remove ws t)
       (zettel-workspace-page-report-unloaded ws 'deallocated)))
   (lambda (why)
     (zettel-workspace--info ws "elisp.page-unload.release-kept ws={ws} why={why}" :ws ws :why why))))

(defun zettel-workspace-page-unloaded-p (ws)
  "Non-nil when WS holds a live slot whose page the host does not hold.
That is what a dropped page leaves (`zettel-workspace-page-drop-announced'), and
what a slot made with no page is, read off the slot and the host rather
than kept as a flag beside them."
  (and (buffer-live-p (zettel-workspace--ws-get ws :frontend-buffer))
       (not (zettel-workspace-webhost-has-page-p ws))))

(defun zettel-workspace-page-unload--hold-back (ws)
  "Hold back WS's unloaded page, WS being shown at its cold gate."
  (zettel-workspace--info ws "elisp.page-unload.held-back ws={ws}" :ws ws)
  (zettel-workspace-webhost-hold-back ws))

(defun zettel-workspace-page-unload-load-requested (ws)
  "Load WS's held-back page: the user clicked the host's load button.
A page already loaded is left as it is: a second click, or one that
crossed a load the gate's answer made, has nothing left to load."
  (if (zettel-workspace-page-unloaded-p ws)
      (progn
        (zettel-workspace--info ws "elisp.page-unload.load-requested ws={ws} outcome=loaded" :ws ws)
        (zettel-workspace-page-unload-load ws 'load-requested))
    (zettel-workspace--info ws "elisp.page-unload.load-requested ws={ws} outcome=already-loaded" :ws ws)))

(defun zettel-workspace-page-unload--load-ungated (ws)
  "Load WS's page when it is held back on screen but the verdict holds it now.
The user answered the gate, or it was retracted, while the load button
stood; the daemon's verdict, which holds no page at a gate, holds it again.
A status flicker moves no verdict, so it loads nothing.  A workspace this
editor is finishing loads nothing either: its finish ends the session, and
the gate with it, a moment before the tab goes, and loading the page then
held the tab up about 200ms.  Non-nil if loaded."
  (when (and (zettel-workspace-page-unloaded-p ws)
             (not (zettel-workspace--log-workspace-departing-p ws))
             (equal ws zettel-workspace-page-unload--shown)
             (zettel-workspace-webhost-held-back-p ws)
             (zettel-workspace-roster-page-loaded-p ws))
    (zettel-workspace-page-unload-load ws 'ungated)
    t))

(defun zettel-workspace-page-unload--load-allocated (ws)
  "Load WS\='s unloaded page when the daemon\='s verdict holds it.
Its slot stands, its page is wanted (the verdict holds it),
and no drop of it is in flight.  Non-nil if loaded."
  (when (and (zettel-workspace-page-unloaded-p ws)
             (not (zettel-workspace--ws-get ws :page-unloading))
             (zettel-workspace-page-unload-wanted-p ws))
    (zettel-workspace-page-unload-load ws 'allocated)
    t))

(defun zettel-workspace-page-drop-announced (ws still-p drop on-kept)
  "Drop open workspace WS='s page by calling DROP, once the daemon is told.
EVERY PATH THAT DROPS THE PAGE OF A WORKSPACE THAT STAYS OPEN COMES
THROUGH HERE: a hide, closing the panel.  The page='s web stream ends with
the page, and a stream that ends unannounced is drawn as a broken link,
blue (2026-10-25: a fold of a repository section drew a busy workspace
severed).  So the daemon is told first
(`zettel-workspace-host-report-page-unloading'), and DROP runs only once it has
answered success AND STILL-P, called with no argument, still answers
non-nil: what asked for the drop may have changed while the report was in
flight.  Otherwise ON-KEPT is called with `changed' or `not-reported', and
the page stays loaded.  The caller records each outcome.

WS='s `:page-unloading' is set while the report is in flight.

A workspace that is ENDING (closed, killed, merged, no longer visible)
drops its page unannounced
(`zettel-workspace--frontend-release-workspace-webview'):
the daemon ended it first, so its stream='s end draws nothing."
  (zettel-workspace--ws-put ws :page-unloading t)
  (zettel-workspace-host-report-page-unloading
   ws
   (lambda ()
     (zettel-workspace--ws-put ws :page-unloading nil)
     (if (funcall still-p)
         (funcall drop)
       (funcall on-kept 'changed)))
   (lambda ()
     (zettel-workspace--ws-put ws :page-unloading nil)
     (funcall on-kept 'not-reported))))

(defun zettel-workspace-page-unload-on-roster-update (&optional _roster)
  "Carry out every page verdict a roster push states.
Load every page held back on screen whose gate the push answered, and
every page the daemon\='s verdict holds whose slot holds none; unload every
page the verdict lets go while the host does not show it
\(`zettel-workspace-page-unload--release').  Answers how many were loaded."
  (let ((loaded 0))
    (dolist (ws (zettel-workspace--live-ws-names))
      (when (or (zettel-workspace-page-unload--load-ungated ws)
                (zettel-workspace-page-unload--load-allocated ws))
        (setq loaded (1+ loaded)))
      (when (zettel-workspace-page-unload--releasable-p ws)
        (zettel-workspace-page-unload--release ws)))
    loaded))

(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace-page-unload-on-roster-update)

(provide 'page-unload)
;;; page-unload.el ends here
