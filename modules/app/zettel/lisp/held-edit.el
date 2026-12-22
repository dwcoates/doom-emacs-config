;;; held-edit.el --- editing a held prompt in the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; EDITING A HELD PROMPT (owner spec, 2026-09-23; EditHeldPrompt).
;;
;; The webapp tray card's Edit button BEGINS an edit: the daemon claims the
;; held prompt, and while the claim stands it and every prompt queued after
;; it stay held.  The claim reaches Emacs as STATE on the host view --
;; `HostWorkspace.held_prompt_edit' -- and this file is its one reader:
;;
;;   A NEW EDIT (an edit id this composer has not taken) replaces the
;;   composer's contents with the held prompt's content.  Whatever the user
;;   had typed is first saved to the prompt history exactly as a send saves
;;   it (`zettel-workspace--history-push' / `-reset' / `-save'), so non-blank words
;;   are never lost and blank ones are not recorded.
;;
;;   WHILE THE EDIT STANDS the composer's ordinary send COMMITS instead of
;;   submitting (`zettel-workspace-held-edit-commit', called from
;;   `zettel-workspace--send'): the held prompt's content is replaced, it keeps its
;;   place in the queue and is reclassified daemon-side.  The composer's
;;   discard, `C-c C-c', CANCELS the edit (`zettel-workspace-held-edit-cancel',
;;   called from `zettel-workspace-discard-input'): the content is left unchanged
;;   and the queue resumes.
;;
;;   THE FIELD GOING ABSENT ends the edit mode, whatever ended the claim: a
;;   commit, a cancel, the prompt dropped, or this editor's host stream
;;   closing (the daemon scopes the claim to it).  The composer is never
;;   erased on that edge; nothing here decides the claim ended.
;;
;; The edit beginning is recorded in the log and drawn by nothing: the held
;; prompt's words filling the composer are what shows it.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--input-buffer "input" (ws))
(declare-function zettel-workspace--input-restore "input" (ws snapshot))
(declare-function zettel-workspace--input-said-parts "input" (said))
(declare-function zettel-workspace--input-parts-images "input" (parts))
(declare-function zettel-workspace--input-fill-said "input" (ws buf said parts))
(declare-function zettel-workspace--history-push "history" (&optional text))
(declare-function zettel-workspace--history-reset "history" ())
(declare-function zettel-workspace--history-save "history" (&optional ws))
(declare-function zettel-workspace-host-ref "host" (ws))
(declare-function zettel-workspace-rpc-edit-held-prompt "rpc" (conn request &rest keys))
(declare-function zettel-workspace-verbs--conn "verbs" (&optional ws))
(declare-function zettel-workspace-verbs--send "verbs" (rpc conn request &rest keys))
(declare-function zettel-workspace-verbs--refusal-arm "verbs" (value))
(defvar zettel-workspace-verbs--handover-arms)

(defvar-local zettel-workspace--held-edit nil
  "The held-prompt edit this composer took, or nil when none stands.
A plist `(:turn TURN :edit ID)': TURN is the decoded TurnId a commit or
cancel echoes, ID the daemon-minted edit identity that tells a new edit
from the one already taken.  Buffer-local to the composer, because the
edit is about THIS composer's contents.")

;;;; ---- State ----------------------------------------------------------

(defun zettel-workspace-held-edit-state (ws)
  "Return WS's standing held-prompt edit plist, or nil."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (and buf (buffer-local-value 'zettel-workspace--held-edit buf))))

(defun zettel-workspace-held-edit-active-p (ws)
  "Return non-nil when WS's composer is editing a held prompt."
  (and (zettel-workspace-held-edit-state ws) t))

;;;; ---- Entering and leaving -------------------------------------------

(defun zettel-workspace--held-edit-save-draft (ws buf)
  "Save BUF's standing draft for WS to history, exactly as a send saves it.
`zettel-workspace--history-push' skips a blank draft, so only a draft with
words or images is recorded, its images among its words.  Returns
non-nil when the draft was non-blank."
  (let ((draft (with-current-buffer buf (buffer-string))))
    (with-current-buffer buf
      (zettel-workspace--history-push)
      (zettel-workspace--history-reset))
    (zettel-workspace--history-save ws)
    (not (string-empty-p (string-trim draft)))))

(defun zettel-workspace--held-edit-enter (ws edit)
  "Take EDIT, WS's new standing held-prompt edit, into the composer.
The standing draft goes to history first; then the composer is replaced
with the held prompt's content and the edit mode is marked.  With no
composer to edit in, or content no composer can hold, the edit is
cancelled, said, and logged, rather than left claimed by nobody."
  (let* ((buf (zettel-workspace--input-buffer ws))
         (said (plist-get edit :said))
         (filled (zettel-workspace--input-said-parts said))
         ;; A block the composer cannot hold makes the whole content
         ;; unholdable: an edit that silently lost an image would commit
         ;; the prompt without it.
         (parts (if (> (plist-get filled :dropped) 0)
                    :unrepresentable
                  (plist-get filled :parts)))
         (turn (plist-get (plist-get edit :turn) :value)))
    (cond
     ((null buf)
      (zettel-workspace--info ws "elisp.held-edit.no-composer ws={ws} turn={turn} edit={edit}" :ws ws :turn turn :edit (plist-get edit :edit))
      (message "zettel: no composer is open to edit the held prompt in; the edit is cancelled")
      (zettel-workspace--held-edit-send ws (plist-get edit :turn) '(:arm :cancel :value nil) "cancel"))
     ((eq parts :unrepresentable)
      (zettel-workspace--info ws "elisp.held-edit.unrepresentable ws={ws} turn={turn} edit={edit}" :ws ws :turn turn :edit (plist-get edit :edit))
      (message "zettel: the held prompt carries content the composer cannot hold; the edit is cancelled")
      (zettel-workspace--held-edit-send ws (plist-get edit :turn) '(:arm :cancel :value nil) "cancel"))
     (t
      (let ((saved (zettel-workspace--held-edit-save-draft ws buf)))
        (zettel-workspace--input-fill-said ws buf said parts)
        (with-current-buffer buf
          (setq zettel-workspace--held-edit (list :turn (plist-get edit :turn) :edit (plist-get edit :edit))))
        (zettel-workspace--info ws "elisp.held-edit.began ws={ws} turn={turn} edit={edit} draft-saved={draft_saved} images={images}"
                          :ws ws :turn turn :edit (plist-get edit :edit) :draft_saved saved
                          :images (length (zettel-workspace--input-parts-images parts))))))))

(defun zettel-workspace--held-edit-leave (ws buf)
  "End WS's edit mode in BUF: the daemon states no edit stands any more.
The composer's contents are left exactly as they are."
  (let ((standing (buffer-local-value 'zettel-workspace--held-edit buf)))
    (with-current-buffer buf
      (setq zettel-workspace--held-edit nil))
    (zettel-workspace--info ws "elisp.held-edit.ended ws={ws} turn={turn} edit={edit}"
                      :ws ws :turn (plist-get (plist-get standing :turn) :value) :edit (plist-get standing :edit))))

(defun zettel-workspace-held-edit-on-host-update (ws host)
  "Reconcile WS's composer with HOST's standing held-prompt edit.
Registered on `zettel-workspace-host-update-functions'.  A new edit id is taken;
the same id is already taken and changes nothing; an absent edit ends the
edit mode."
  (let* ((edit (plist-get host :held-prompt-edit))
         (buf (zettel-workspace--input-buffer ws))
         (standing (and buf (buffer-local-value 'zettel-workspace--held-edit buf))))
    (cond
     ((and edit (equal (plist-get standing :edit) (plist-get edit :edit)))
      (zettel-workspace--log ws "elisp.held-edit.unchanged ws={ws} edit={edit}" :ws ws :edit (plist-get edit :edit)))
     (edit (zettel-workspace--held-edit-enter ws edit))
     (standing (zettel-workspace--held-edit-leave ws buf))
     (t nil))))

;;;; ---- Commit and cancel -----------------------------------------------

(defun zettel-workspace--held-edit-on-refusal (ws step value snapshot)
  "Report the daemon's refusal VALUE of WS's edit STEP; restore SNAPSHOT.
Every arm but the two handover ones is CLAIMED here: the composer gets its
words back, and the refusal is logged and said.  A handover arm is left to
the verbs dispatcher's handover path (answering nil)."
  (let* ((arm (zettel-workspace-verbs--refusal-arm value))
         (keyword (plist-get arm :arm)))
    (zettel-workspace--input-restore ws snapshot)
    (if (memq keyword zettel-workspace-verbs--handover-arms)
        nil
      (zettel-workspace--info ws "elisp.held-edit.refused ws={ws} step={step} arm={arm} fields={fields}"
                        :ws ws :step step :arm (prin1-to-string keyword) :fields (prin1-to-string (plist-get arm :value)))
      (message "zettel: editing the held prompt was refused -- %s"
               (if keyword (substring (symbol-name keyword) 1) "unstated"))
      t)))

(defun zettel-workspace--held-edit-send (ws turn action step &optional snapshot)
  "Send WS's EditHeldPrompt ACTION on TURN; STEP names it for the log.
SNAPSHOT is the composer as a commit's clear found it, restored on a
refusal or a transport failure so the user's words are never lost."
  (zettel-workspace--info ws "elisp.held-edit.send ws={ws} step={step} turn={turn}"
                    :ws ws :step step :turn (plist-get turn :value))
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-edit-held-prompt (zettel-workspace-verbs--conn ws)
   (list :workspace (zettel-workspace-host-ref ws) :turn turn :action action)
   :ws ws :op "edit-held-prompt"
   :on-success
   (lambda (_)
     (zettel-workspace--info ws "elisp.held-edit.acked ws={ws} step={step} turn={turn}"
                       :ws ws :step step :turn (plist-get turn :value)))
   :on-error
   (lambda (value) (zettel-workspace--held-edit-on-refusal ws step value snapshot))
   :on-transport-failure
   (lambda (_) (zettel-workspace--input-restore ws snapshot))))

(defun zettel-workspace-held-edit-commit (ws said snapshot)
  "Commit SAID as the new content of the held prompt WS's composer edits.
SNAPSHOT is what the send's optimistic clear erased."
  (let ((standing (zettel-workspace-held-edit-state ws)))
    (zettel-workspace--info ws "elisp.held-edit.commit ws={ws} turn={turn} edit={edit} blocks={blocks}"
                      :ws ws :turn (plist-get (plist-get standing :turn) :value) :edit (plist-get standing :edit)
                      :blocks (length (plist-get (plist-get said :content) :blocks)))
    (zettel-workspace--held-edit-send ws (plist-get standing :turn)
                                (list :arm :commit :value (list :said said))
                                "commit" snapshot)))

(defun zettel-workspace-held-edit-cancel (ws)
  "Cancel the held-prompt edit WS's composer stands in; content unchanged."
  (let ((standing (zettel-workspace-held-edit-state ws)))
    (zettel-workspace--info ws "elisp.held-edit.cancel ws={ws} turn={turn} edit={edit}"
                      :ws ws :turn (plist-get (plist-get standing :turn) :value) :edit (plist-get standing :edit))
    (zettel-workspace--held-edit-send ws (plist-get standing :turn)
                                '(:arm :cancel :value nil) "cancel")))

(add-hook 'zettel-workspace-host-update-functions #'zettel-workspace-held-edit-on-host-update)

(provide 'held-edit)

;;; held-edit.el ends here
