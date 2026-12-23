;;; recency-reach.el --- the recency walk's reach, for the sidebar's gutters -*- lexical-binding: t; -*-

;;; Commentary:

;; THE SIDEBAR'S RECENCY GUTTERS TELL WHERE `s-[' AND `s-]' LAND.  Each tab
;; the recency walk reaches in few presses wears a bar beside its sidebar
;; row: orange when `s-[' (older) reaches it sooner, purple when `s-]'
;; (newer) does, the full color at one press and more muted with each press
;; after it.  At most the two nearest each way wear one.
;;
;; THE WALK'S ORDER IS THE DAEMON'S INTERACTION RECENCY, led by the walk's
;; origin, which Emacs reads off the roster
;; (`zettel-workspace-roster-selection-recency-order'); the presses depend on
;; which tabs Emacs draws, so Emacs computes the reach and the daemon only draws it
;; (zettel.v1.ReportRecencyReach).  The presses are counted with the
;; walk's own stepping (`zettel-workspace--ring-walk') over the walk's own ring
;; (`zettel-workspace--recency-ring') from where the next press starts, so a bar
;; can never disagree with the press it describes.
;;
;; The reach is recomputed after every roster push and every perspective
;; activation, and reported only when it changed.  The daemon keeps it for
;; the life of Emacs's WatchDaemon stream, so every link edge reports it
;; again.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'seq)

(declare-function zettel-workspace-serial-create "core")
(declare-function zettel-workspace-serial-send-to-newest "core" (serial report scope label send))
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-add-activated-hook "workspace" (fn))
(declare-function zettel-workspace--drawn-tab-names "commands")
(declare-function zettel-workspace--recency-ring "commands" (current))
(declare-function zettel-workspace--ring-walk "commands" (all drawn current step))
(declare-function zettel-workspace-host-pending-selection "host")
(declare-function zettel-workspace-roster-open-entry-named "roster" (name))
(declare-function zettel-workspace-rpc-report-recency-reach "rpc" (conn request &rest keys))

(defvar zettel-workspace-roster-update-functions)

(defconst zettel-workspace-recency-reach-per-direction 2
  "How many tabs each chord's gutters mark: the nearest this many.")

(defconst zettel-workspace--recency-reach-log-scope
  '(:zettel-workspace-central "the recency walk's reach is Emacs-wide")
  "The log scope every reach record is written under.")

;;;; ---- The reach ----

(cl-defun zettel-workspace--recency-reach (all drawn current &optional (reported nil reported-p))
  "Return each tab the walk reaches soonest from CURRENT, as (NAME ARM PRESSES).
ALL is the ring in walk order and DRAWN the subset a press may land on, as
the walk reads them (`zettel-workspace--ring-walk').  ARM is `:older' when `s-['
lands on NAME in fewer presses than `s-]', or as few, and `:newer'
otherwise; PRESSES is that count, from 1.  CURRENT has no reach.  When
REPORTED is given, only its names are answered, none when it is empty, their
presses still counted over every stop of DRAWN.  At most the
`zettel-workspace-recency-reach-per-direction' nearest of each ARM are kept,
nearest first, the older ones before the newer."
  (let* ((older (zettel-workspace--ring-walk all drawn current 1))
         (newer (zettel-workspace--ring-walk all drawn current -1))
         (reaches
          (cl-loop for name in older
                   for back from 1
                   for forward = (1+ (cl-position name newer :test #'equal))
                   unless (or (equal name current)
                              (and reported-p (not (member name reported))))
                   collect (if (<= back forward)
                               (list name :older back)
                             (list name :newer forward)))))
    (cl-flet ((nearest (arm)
                (seq-take (cl-sort (cl-remove-if-not (lambda (r) (eq (nth 1 r) arm)) reaches)
                                   #'< :key #'caddr)
                          zettel-workspace-recency-reach-per-direction)))
      (append (nearest :older) (nearest :newer)))))

(defun zettel-workspace--recency-reach-now ()
  "Return the reach of the walk as the next press would start it.
The start is the walk's own (`zettel-workspace--step-workspace'): the most
recent request while one is unanswered, else the tab shown."
  (let ((current (or (zettel-workspace-host-pending-selection) (zettel-workspace--ws-current-name))))
    (and current
         ;; EVERY WORKSPACE OF THE RING IS A STOP (`zettel-workspace--recency-walk'),
         ;; so the presses count them all; the sidebar draws a gutter on the
         ;; Open section's rows alone, so only a drawn tab with a row there is
         ;; reported.  A DRAWN TAB MAY BE A BACKLOGGED ONE: at startup the
         ;; Backlog stands unfolded until Emacs's own fold is answered, and
         ;; each start signalled over the first tab in it (2026-12-22).
         (let ((ring (zettel-workspace--recency-ring current)))
           (zettel-workspace--recency-reach
            ring ring current
            (seq-filter #'zettel-workspace-roster-open-entry-named (zettel-workspace--drawn-tab-names)))))))

(defun zettel-workspace--recency-reach-request (reaches)
  "Return the ReportRecencyReachRequest plist for REACHES.
EACH REF IS THE ROSTER'S, read from the Open section.  The ring spans
every section (`zettel-workspace--recency-ring') but only a drawn tab of the
Open section is reported (`zettel-workspace--recency-reach-now'), so every
reached name has an open entry: a name with none is a broken invariant,
recorded and signalled.

The ref was once the host table's (`zettel-workspace-host-ref'), which is a
different record that changes at a different time: killing a workspace
forgets its host entry at once, while its roster row stays until the
daemon's next push.  On 2026-11-25 a reach computed in that window, from
the roster still listing zettel-workspace-slack-threads, found no host ref for
it and signalled.  The daemon keys a reach by id alone, and a gutter for
a row no longer open is drawn nowhere."
  (list :reaches
        (mapcar (pcase-lambda (`(,name ,arm ,presses))
                  (let ((entry (zettel-workspace-roster-open-entry-named name)))
                    (unless entry
                      (zettel-workspace--error zettel-workspace--recency-reach-log-scope
                                         "elisp.recency-reach.unregistered ws={ws} arm={arm} presses={presses}"
                                         :ws name :arm arm :presses presses)
                      (error "zettel: the recency walk reaches %s, which the roster does not list open" name))
                    (list :workspace (plist-get entry :ref)
                          :direction (list :arm arm :value (list :presses presses)))))
              reaches)))

;;;; ---- Reporting it ----

(defvar zettel-workspace--recency-reach-serial (zettel-workspace-serial-create)
  "The reach reports' serializer (`zettel-workspace-serial-send').
One report at a time, the current reach sent once the one in flight is
answered, so the daemon's reach ends on Emacs's.")

(defvar zettel-workspace--recency-reach-reported 'none
  "The reach the daemon last took, or `none' when it holds none of ours.
A link edge resets it, since the daemon's reach dies with the stream.")

(defvar zettel-workspace--recency-reach-timer nil
  "The pending coalesced recompute, or nil.
A switch fires the activation and then the roster push, so the reach is
computed once that settles rather than at every step.")

(defun zettel-workspace--recency-reach-report ()
  "Report the walk's reach to the newest daemon, when it changed.
With no link there is no stream to belong to, and the link edge that
answers the next daemon reports again
(`zettel-workspace--recency-reach-on-link')."
  (zettel-workspace-serial-send-to-newest
   zettel-workspace--recency-reach-serial #'zettel-workspace--recency-reach-report
   zettel-workspace--recency-reach-log-scope "recency-reach.report"
   #'zettel-workspace--recency-reach-send))

(defun zettel-workspace--recency-reach-send (conn done)
  "Send CONN the current reach unless the daemon already holds it; then DONE."
  (let ((reaches (zettel-workspace--recency-reach-now)))
    (if (equal reaches zettel-workspace--recency-reach-reported)
        (progn
          (zettel-workspace--log zettel-workspace--recency-reach-log-scope
                           "elisp.recency-reach.report unchanged reaches={reaches}" :reaches (length reaches))
          (funcall done))
      (zettel-workspace--info zettel-workspace--recency-reach-log-scope
                        "elisp.recency-reach.report send reaches={reaches}" :reaches (prin1-to-string reaches))
      (zettel-workspace-rpc-report-recency-reach
       conn (zettel-workspace--recency-reach-request reaches)
       :on-response (lambda (response) (zettel-workspace--recency-reach-answered reaches response done))
       :on-failure (lambda (detail) (zettel-workspace--recency-reach-failed reaches detail done))))))

(defun zettel-workspace--recency-reach-answered (reaches response done)
  "Record the daemon's RESPONSE to a report of REACHES, then end it with DONE."
  (pcase (plist-get response :arm)
    (:success
     (setq zettel-workspace--recency-reach-reported reaches)
     (zettel-workspace--log zettel-workspace--recency-reach-log-scope
                      "elisp.recency-reach.report taken reaches={reaches}" :reaches (length reaches)))
    (:error
     ;; NO EMACS STREAM STANDS on that daemon: the link is between streams,
     ;; and the link edge that answers the stream reports again.
     (zettel-workspace--info zettel-workspace--recency-reach-log-scope
                       "elisp.recency-reach.report refused reaches={reaches} cause={cause}"
                       :reaches (length reaches) :cause (prin1-to-string (plist-get (plist-get response :value) :cause))))
    (arm
     (zettel-workspace--error zettel-workspace--recency-reach-log-scope
                        "elisp.recency-reach.report unknown-arm reaches={reaches} arm={arm}"
                        :reaches (length reaches) :arm (prin1-to-string arm))))
  (funcall done))

(defun zettel-workspace--recency-reach-failed (reaches detail done)
  "Record a report of REACHES that failed in transport with DETAIL; then DONE."
  (zettel-workspace--error zettel-workspace--recency-reach-log-scope
                     "elisp.recency-reach.report failed reaches={reaches} detail={detail}"
                     :reaches (length reaches) :detail (prin1-to-string detail))
  (funcall done))

(defun zettel-workspace--recency-reach-changed (&rest _)
  "Report the reach once the calling change has settled.
Registered on every roster push and every perspective activation."
  (unless (timerp zettel-workspace--recency-reach-timer)
    (setq zettel-workspace--recency-reach-timer
          (run-at-time 0 nil (lambda ()
                               (setq zettel-workspace--recency-reach-timer nil)
                               (zettel-workspace--recency-reach-report))))))

(defun zettel-workspace--recency-reach-on-link (&rest _connections)
  "Report the reach to a daemon that just became the live one.
The daemon holds the reach of a stream only, so it holds none of a new
stream's: what was taken before is forgotten and reported again."
  (setq zettel-workspace--recency-reach-reported 'none)
  (zettel-workspace--recency-reach-report))

(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace--recency-reach-changed)
(zettel-workspace--ws-add-activated-hook #'zettel-workspace--recency-reach-changed)
(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace--recency-reach-on-link)
(add-hook 'zettel-workspace-link-handover-functions #'zettel-workspace--recency-reach-on-link)
(add-hook 'zettel-workspace-link-promote-functions #'zettel-workspace--recency-reach-on-link)

(provide 'recency-reach)

;;; recency-reach.el ends here
