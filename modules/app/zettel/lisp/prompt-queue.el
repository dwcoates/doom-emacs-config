;;; prompt-queue.el --- the user's deferral, held by the daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; ONE ROLE: THE USER'S DEFERRAL.  `zettel-workspace-queue-deferred-prompt'
;; (`SPC j RET') captures what the user wrote and asks for it to run as its
;; OWN turn after the current one, never interjected into it.
;;
;; EMACS HOLDS NOTHING.  Owner ruling, 2026-09-28: held prompts survive
;; outages AND restarts, deferred ones included.  So the deferral is
;; submitted at once, through the composer's ONE submit path, with
;; `SubmitPromptRequest.delivery = SUBMIT_PROMPT_DELIVERY_DEFERRED'; the
;; DAEMON holds it (it shows in the held tray), never classifies it, and
;; delivers it as a turn of its own when the running turn ends -- or at
;; once when nothing runs.  There is no in-memory queue, no finish-edge
;; release and no liveness gate here any more.
;;
;; A DEFERRAL THE DAEMON DID NOT TAKE IS STILL HELD, on disk: a transport
;; failure and a handover refusal write it to the durable held-prompt
;; ingress (`held-ingress.el') like any other prompt, and a merge in flight,
;; a cold gate or a session still coming up -- which refuse an ordinary
;; prompt -- hold a deferred one there too
;; (`zettel-workspace--input-deferred-held-arms').  Every entry carries its
;; deferred delivery, so the daemon re-drives it deferred.
;;
;; A DEFERRED PROMPT CARRIES `:deferred-prompt', whatever origin it was
;; composed under: this command is that origin's ONE production send site.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--ws-current-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--history-push "zettel-workspace-history" (&optional text))
(declare-function zettel-workspace--history-reset "zettel-workspace-history" ())
(declare-function zettel-workspace--history-save "zettel-workspace-history" (ws))
(declare-function zettel-workspace--input-buffer "zettel-workspace-input" (ws))
(declare-function zettel-workspace--read-input-parts "zettel-workspace-input" (ws))
(declare-function zettel-workspace--input-parts-text "zettel-workspace-input" (parts))
(declare-function zettel-workspace--input-parts-images "zettel-workspace-input" (parts))
(declare-function zettel-workspace--prepare-input-parts "zettel-workspace-input" (ws parts &optional force))
(declare-function zettel-workspace--input-said "zettel-workspace-input" (parts))
(declare-function zettel-workspace--input-refuse-missing-images "zettel-workspace-input" (ws parts))
(declare-function zettel-workspace--input-submit "zettel-workspace-input"
                  (ws said origin raw &optional key from-buffer snapshot delivery))

(defconst zettel-workspace--prompt-queue-drain-origin :deferred-prompt
  "The `PromptOrigin' every deferred prompt carries.
`zettel-workspace-queue-deferred-prompt' is that value's ONE production send
site: a turn stored under it says the prompt was deferred and delivered
later, which is a different editor situation from the one it was typed in.")

(defconst zettel-workspace--prompt-queue-delivery :deferred
  "The `SubmitPromptDelivery' every deferred prompt asks for.
Run as its own turn after the current one, never interjected.")

(defun zettel-workspace-queue-deferred-prompt ()
  "Defer the composer's contents until the agent finishes its current turn.

The vendor UI already buffers keystrokes typed mid-turn, but those
interleave with whatever else is typed before the turn ends -- there is no
guarantee the text fires as its own discrete prompt.  This command gives
that guarantee: the text is captured, the composer is cleared (and the
text pushed onto the input history, so it is recallable), and the prompt
is submitted DEFERRED.  The daemon holds it in the held tray, never
interjects it, and runs it as its own turn once the running one ends --
at once when nothing runs.  Several deferred prompts run as that many
turns, in the order they were written.

The daemon holds it durably, so it survives a restart of Emacs, the
daemon and the shim; one the daemon could not take is held on disk
\(`held-ingress.el').  Returns the submission's idempotency key."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (parts (zettel-workspace--read-input-parts ws))
         (raw (zettel-workspace--input-parts-text parts))
         (empty-p (and (string-empty-p (string-trim raw))
                       (null (zettel-workspace--input-parts-images parts)))))
    (unless ws
      (user-error "No current workspace to queue a prompt for"))
    (if empty-p
        (progn
          (zettel-workspace--log ws "elisp.prompt-queue.defer-empty ws={ws} -- nothing to queue" :ws ws)
          (message "zettel: no input to queue"))
      (zettel-workspace--input-refuse-missing-images ws parts)
      (let* ((said (zettel-workspace--input-said (zettel-workspace--prepare-input-parts ws parts)))
             (buf (zettel-workspace--input-buffer ws)))
        (when buf
          (with-current-buffer buf
            (zettel-workspace--history-push (buffer-string))
            (zettel-workspace--history-reset)
            (erase-buffer)))
        (zettel-workspace--history-save ws)
        (zettel-workspace--info ws "elisp.prompt-queue.deferred ws={ws} origin={origin} delivery={delivery}"
                          :ws ws :origin (prin1-to-string zettel-workspace--prompt-queue-drain-origin)
                          :delivery (prin1-to-string zettel-workspace--prompt-queue-delivery))
        ;; FROM-BUFFER: the words WERE the composer's, cleared and recorded
        ;; above, so the accept must not record them a second time.
        (prog1 (zettel-workspace--input-submit ws said zettel-workspace--prompt-queue-drain-origin raw
                                         nil t nil zettel-workspace--prompt-queue-delivery)
          (message "zettel: deferred the prompt for %s (it runs as its own turn once the current one ends)"
                   ws))))))

(provide 'prompt-queue)

;;; prompt-queue.el ends here
