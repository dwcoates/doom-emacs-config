;;; slack-channel-completion.el --- Slack channel completion in the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; A WORD STARTING WITH `#' IN THE COMPOSER COMPLETES AGAINST THE USER'S
;; SLACK CHANNELS: every public and private channel the user is a member of
;; on their work Slack.  Typing `#gen' offers `#general'; `#back' offers
;; `#team-backend'.
;;
;; WHERE THE LIST COMES FROM.  The daemon reads it through the GNS CLI and
;; answers it on `ListSlackChannels'.  The list is the user's, not a
;; workspace's, so this Emacs keeps ONE copy for every composer.
;;
;; WHEN IT ASKS.  Each time the user types a `#' that begins a word -- a bare
;; `#' not yet asked for at this edit -- and once for a longer hash word
;; while no list is in hand.  The ask is asynchronous: completion is served
;; from the list already in hand and never waits on the daemon.  The
;; daemon's first read takes seconds, so the first `#' after a daemon starts
;; may offer nothing; the next one offers what that read found.
;;
;; A HASH WORD IS THE `#' SIGIL WORD (sigil-word.el): it may follow opening
;; brackets and quotes and drops trailing closing punctuation, so `(#gen).'
;; completes.  `##' and `#'foo' name no channel and fall through.
;;
;; MATCHING IS AT A NAME PART'S START, as the workspace names match: a
;; channel's parts split at `-', `_' and `.', and a word matches a channel
;; it begins a part of (`zettel-workspace-completion-match-part-starts').  `#12'
;; in prose (an issue number) therefore offers only channels a part of
;; which starts with `12', and a word matching nothing falls through.
;;
;; THE ORDER IS THE READER'S, then Slack's: a channel taken from this
;; completion before is offered first (completion-order.el), then the rest
;; in the order Slack listed them.
;;
;; EACH CHANNEL IS ANNOTATED with whether it is private and its purpose, cut
;; to `zettel-workspace-slack-channel-completion-annotation-width' columns; the
;; full purpose is the candidate's doc signature.
;;
;; A KNOWN CHANNEL IS PURPLE IN THE COMPOSER, as a known command is: every
;; hash word naming a channel in hand takes `zettel-workspace-composer-known'
;; (composer-mark.el).  An edit re-marks the lines it touched; a new list
;; re-marks every composer whole.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--buffer-owner "zettel-workspace-core" (buf))
(declare-function zettel-workspace-annotation-column "zettel-workspace-core" (names gap))
(declare-function zettel-workspace-host-conn-or-primary "zettel-workspace-host" (ws))
(declare-function zettel-workspace-sigil-word-bounds "sigil-word" (sigil))
(declare-function zettel-workspace-sigil-word-table "sigil-word" (category sigil candidates &optional sort))
(declare-function zettel-workspace-sigil-word-ask-key "sigil-word" (bounds unanswered))
(declare-function zettel-workspace-sigil-word-next-known "sigil-word" (sigil known-p limit))
(declare-function zettel-workspace-completion-match-capf "completion-match" (beg end table &rest props))
(declare-function zettel-workspace-completion-match-part-starts "completion-match" (word names separators))
(declare-function zettel-workspace-completion-order-sorter "completion-order" (kind mentioned key))
(declare-function zettel-workspace-completion-order-exit-function "completion-order" (ws kind key))
(declare-function zettel-workspace-composer-mark-lines "composer-mark" (beg end tag find))
(declare-function zettel-workspace--input-composers "input" ())
(declare-function zettel-workspace-rpc-list-slack-channels "zettel-workspace-rpc" (conn request &rest keys))

(defcustom zettel-workspace-slack-channel-completion-annotation-width 40
  "Columns a channel's annotation (privacy, then purpose) may take in the popup."
  :type 'natnum
  :group 'zettel-workspace)

(defface zettel-workspace-slack-channel-completion-annotation
  '((t :inherit shadow))
  "Face of the annotation beside each channel the composer offers."
  :group 'zettel-workspace)

(defvar zettel-workspace--slack-channel-completion-channels nil
  "The channels every composer completes, or nil when none are known.
A list of decoded `SlackChannel' plists, in Slack's order, as the daemon
last answered them.  One copy for the Emacs: the channels are the user's.")

(defvar-local zettel-workspace--slack-channel-completion-asked-at nil
  "The edit this composer last asked for the channels at, or nil if never.
A cons (START . TICK), as `zettel-workspace--command-completion-asked-at' is.")

(defconst zettel-workspace--slack-channel-completion-separators "-_."
  "The characters that split a channel name into the parts a word may begin.")

;;;; ---- The hash word at point ----

(defun zettel-workspace--slack-channel-completion-bounds ()
  "Return (START . END) of the hash word around point, or nil.
The hash word is the `#' sigil word (`zettel-workspace-sigil-word-bounds')."
  (zettel-workspace-sigil-word-bounds ?#))

;;;; ---- Candidates ----

(defconst zettel-workspace--slack-channel-completion-category 'zettel-workspace-slack-channel
  "This capf's own completion category, named to no other table's.
Registered just below with the `substring' style: the candidates are
already narrowed to the channels the word begins a part of, and the style
only keeps a completion UI from narrowing them again by prefix.")

(add-to-list 'completion-category-defaults
             (list zettel-workspace--slack-channel-completion-category '(styles substring basic)))

(defun zettel-workspace--slack-channel-completion-name (candidate)
  "Return the channel name CANDIDATE completes: CANDIDATE less any leading `#'."
  (string-remove-prefix "#" candidate))

(defun zettel-workspace--slack-channel-completion-table (candidates &optional sort)
  "Return a completion table over CANDIDATES, `#'-prefixed channel names.
SORT, when given, is the order a completion UI offers them in.  The table
is the `#' sigil table (`zettel-workspace-sigil-word-table')."
  (zettel-workspace-sigil-word-table zettel-workspace--slack-channel-completion-category "#" candidates sort))

(defun zettel-workspace--slack-channel-completion-candidates (word channels)
  "Return the `#'-prefixed names of CHANNELS whose name WORD begins a part of."
  (mapcar (lambda (name) (concat "#" name))
          (zettel-workspace-completion-match-part-starts
           word (mapcar (lambda (channel) (plist-get channel :name)) channels)
           zettel-workspace--slack-channel-completion-separators)))

(defun zettel-workspace--slack-channel-completion-entry (channels candidate)
  "Return the channel of CHANNELS CANDIDATE names, or nil."
  (let ((name (zettel-workspace--slack-channel-completion-name candidate)))
    (cl-find-if (lambda (channel) (equal (plist-get channel :name) name)) channels)))

(defun zettel-workspace--slack-channel-completion-private-p (channel)
  "Return non-nil when CHANNEL is private."
  (eq (plist-get (plist-get channel :visibility) :arm) :private-channel))

(defun zettel-workspace--slack-channel-completion-annotation (channels candidates)
  "Return the `:annotation-function' over CANDIDATES, drawn from CHANNELS.
Each annotation is `private' for a private channel, then the channel's
purpose, cut to `zettel-workspace-slack-channel-completion-annotation-width'
columns, in a column two spaces past the longest candidate.  Empty for a
public channel stating no purpose."
  (let ((column (zettel-workspace-annotation-column candidates 2)))
    (lambda (candidate)
      (let* ((channel (zettel-workspace--slack-channel-completion-entry channels candidate))
             (parts (delq nil (list (when (zettel-workspace--slack-channel-completion-private-p channel)
                                      "private")
                                    (plist-get channel :purpose)))))
        (if parts
            (concat (make-string (max 1 (- column (string-width candidate))) ?\s)
                    (propertize (truncate-string-to-width
                                 (string-join parts "  ")
                                 zettel-workspace-slack-channel-completion-annotation-width nil nil "…")
                                'face 'zettel-workspace-slack-channel-completion-annotation))
          "")))))

(defun zettel-workspace--slack-channel-completion-purpose (channels candidate)
  "Return CANDIDATE's purpose from CHANNELS, or nil when it states none."
  (plist-get (zettel-workspace--slack-channel-completion-entry channels candidate) :purpose))

;;;; ---- Marking known channels ----

(defun zettel-workspace--slack-channel-completion-next-known (limit)
  "Return (START . END) of the next hash word naming a known channel before LIMIT.
Nil when none is left (`zettel-workspace-sigil-word-next-known').  Point is left
past the word answered."
  (when-let* ((channels zettel-workspace--slack-channel-completion-channels))
    (zettel-workspace-sigil-word-next-known
     ?# (lambda (word) (zettel-workspace--slack-channel-completion-entry channels word)) limit)))

(defun zettel-workspace--slack-channel-completion-mark (beg end)
  "Mark every known hash word on the lines BEG to END, and unmark the rest."
  (zettel-workspace-composer-mark-lines beg end 'zettel-workspace-slack-channel-completion-known
                                  #'zettel-workspace--slack-channel-completion-next-known))

(defun zettel-workspace--slack-channel-completion-on-change (beg end _len)
  "Re-mark the composer's lines BEG to END after an edit.
The composer's `after-change-functions' entry; unlogged, as it runs per
keystroke."
  (zettel-workspace--slack-channel-completion-mark beg end))

(defun zettel-workspace--slack-channel-completion-install (channels)
  "Make CHANNELS every composer's channels and re-mark every composer whole."
  (setq zettel-workspace--slack-channel-completion-channels channels)
  (dolist (buf (zettel-workspace--input-composers))
    (with-current-buffer buf
      (zettel-workspace--slack-channel-completion-mark (point-min) (point-max)))))

;;;; ---- Asking the daemon ----

(defun zettel-workspace--slack-channel-completion-answered (ws response)
  "Install RESPONSE, a decoded `ListSlackChannelsResponse'.
WS names the asking composer's workspace, for the log.  Pending leaves the
channels in hand as they stood; a failed read is warned of and leaves them
too, since the daemon's next read may succeed."
  (pcase (plist-get response :arm)
    (:success
     (let ((listing (plist-get response :value)))
       (pcase (plist-get listing :arm)
         (:listed
          (let ((channels (plist-get (plist-get listing :value) :channels)))
            (zettel-workspace--log ws "elisp.slack-channel-completion.answered ws={ws} outcome=listed channels={channels}"
                             :ws ws :channels (length channels))
            (zettel-workspace--slack-channel-completion-install channels)))
         (:pending
          (zettel-workspace--log ws "elisp.slack-channel-completion.answered ws={ws} outcome=pending" :ws ws))
         (:off
          ;; The Slack features are off: nothing is completed, and nothing in
          ;; hand stands, since no channel was ever read.
          (zettel-workspace--log ws "elisp.slack-channel-completion.answered ws={ws} outcome=off" :ws ws)
          (zettel-workspace--slack-channel-completion-install nil))
         (other
          (zettel-workspace--error ws "elisp.slack-channel-completion.unknown-listing-arm ws={ws} arm={arm}"
                             :ws ws :arm (prin1-to-string other))))))
    (:error
     (let ((cause (plist-get (plist-get response :value) :cause)))
       (pcase (plist-get cause :arm)
         (:read-failed
          (zettel-workspace--warn ws "elisp.slack-channel-completion.read-failed ws={ws} detail={detail}"
                            :ws ws :detail (prin1-to-string (plist-get (plist-get cause :value) :detail))))
         (other
          (zettel-workspace--error ws "elisp.slack-channel-completion.unknown-cause-arm ws={ws} arm={arm}"
                             :ws ws :arm (prin1-to-string other))))))
    (other
     (zettel-workspace--error ws "elisp.slack-channel-completion.unknown-response-arm ws={ws} arm={arm}"
                        :ws ws :arm (prin1-to-string other)))))

(defun zettel-workspace-slack-channel-completion-refresh (ws)
  "Ask the daemon for the user's Slack channels, on behalf of WS's composer.
Asynchronous: the answer replaces every composer's channels when it
arrives.  No connection asks nothing and says so in the log -- the next
hash word asks again."
  (let ((conn (zettel-workspace-host-conn-or-primary ws)))
    (if (null conn)
        (zettel-workspace--log ws "elisp.slack-channel-completion.refresh-skipped ws={ws} reason=no-connection" :ws ws)
      (zettel-workspace--log ws "elisp.slack-channel-completion.refresh ws={ws}" :ws ws)
      (zettel-workspace-rpc-list-slack-channels
       conn nil
       :on-response (lambda (response)
                      (zettel-workspace--slack-channel-completion-answered ws response))
       :on-failure (lambda (detail)
                     (zettel-workspace--warn ws "elisp.slack-channel-completion.transport-failure ws={ws} detail={detail}"
                                       :ws ws :detail (prin1-to-string detail)))))))

;;;; ---- completion-at-point ----

(defun zettel-workspace--slack-channel-completion-ask-key (bounds)
  "Return the ask key for the hash word at BOUNDS, or nil when it asks nothing.
A bare `#' asks; a longer hash word asks only while no channels are in hand
\(`zettel-workspace-sigil-word-ask-key')."
  (zettel-workspace-sigil-word-ask-key bounds (null zettel-workspace--slack-channel-completion-channels)))

(defun zettel-workspace-slack-channel-completion-at-point ()
  "Complete the hash word at point against the user's Slack channels.
The composer's `completion-at-point-functions' entry.  Asks the daemon
again when a `#' has just been typed (see
`zettel-workspace--slack-channel-completion-ask-key'), and answers from the
channels in hand, or nil when none matches.  Deliberately unlogged per
call: completion runs per keystroke."
  (when-let* ((bounds (zettel-workspace--slack-channel-completion-bounds))
              (ws (zettel-workspace--buffer-owner (current-buffer))))
    (let ((key (zettel-workspace--slack-channel-completion-ask-key bounds)))
      (when (and key (not (equal key zettel-workspace--slack-channel-completion-asked-at)))
        (setq zettel-workspace--slack-channel-completion-asked-at key)
        (zettel-workspace-slack-channel-completion-refresh ws)))
    (let* ((channels zettel-workspace--slack-channel-completion-channels)
           (word (buffer-substring-no-properties (1+ (car bounds)) (cdr bounds)))
           (candidates (zettel-workspace--slack-channel-completion-candidates word channels)))
      (when candidates
        (zettel-workspace-completion-match-capf
         (car bounds) (cdr bounds)
         (zettel-workspace--slack-channel-completion-table
          candidates
          (zettel-workspace-completion-order-sorter
           'channel nil #'zettel-workspace--slack-channel-completion-name))
         :exit-function
         (zettel-workspace-completion-order-exit-function ws 'channel #'zettel-workspace--slack-channel-completion-name)
         :annotation-function
         (zettel-workspace--slack-channel-completion-annotation channels candidates)
         :company-docsig
         (lambda (candidate) (zettel-workspace--slack-channel-completion-purpose channels candidate)))))))

(provide 'slack-channel-completion)
;;; slack-channel-completion.el ends here
