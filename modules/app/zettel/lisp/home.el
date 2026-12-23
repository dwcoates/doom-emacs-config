;;; home.el --- where Zettel keeps everything -*- lexical-binding: t; -*-

;;; Commentary:

;; Elisp's one resolver of proto/vocab/home.json's contract, which every other
;; runtime's resolver is asserted against too: the one directory Zettel
;; installs and stores everything in.  No other file joins a default path of
;; its own (test-home.el).

;;; Code:

(defconst zettel-home-env "ZETTEL_HOME"
  "The environment variable naming the home, overriding the platform's.")

(defconst zettel-home-state-env "ZETTEL_STATE_DIR"
  "The environment variable naming the state directory, overriding the home's.")

(defconst zettel-home--defaults
  '((darwin . "Library/Application Support/Zettel")
    (gnu/linux . ".local/share/zettel"))
  "Each platform's home, by `system-type', under the user's home directory.")

(defun zettel-home--named (variable)
  "Return the directory the environment's VARIABLE names, or nil for none.
A path that is not absolute is refused, never resolved against whatever
directory this Emacs stands in."
  (let ((named (getenv variable)))
    (when (and named (not (string-empty-p named)))
      (unless (string-prefix-p "/" named)
        (error "zettel: %s is %S, which is not an absolute path" variable named))
      (directory-file-name named))))

(defun zettel-home--default ()
  "Return the platform's own home, or nil when it has none."
  (let ((under (alist-get system-type zettel-home--defaults))
        (user (getenv "HOME")))
    (and under user (string-prefix-p "/" user)
         (concat (file-name-as-directory user) under))))

(defun zettel-home (&optional path)
  "Return Zettel's home directory, or PATH beneath it."
  (let ((home (or (zettel-home--named zettel-home-env)
                  (zettel-home--default)
                  (error "zettel: no home directory on %s with HOME %S; set %s"
                         system-type (getenv "HOME") zettel-home-env))))
    (if path (concat (file-name-as-directory home) path) home)))

(defun zettel-home-state-dir ()
  "Return the daemon's state directory."
  (or (zettel-home--named zettel-home-state-env) (zettel-home "state")))

(defun zettel-home-label-suffix ()
  "Return what keeps this install's names apart from another's.
Empty for the platform's own home, else a dot and eight hex digits of the
home's SHA-256."
  (let ((home (zettel-home)))
    (if (equal home (zettel-home--default))
        ""
      (concat "." (substring (secure-hash 'sha256 (encode-coding-string home 'utf-8)) 0 8)))))

;; Emacs's own server, declared here for the byte compiler.
(defvar server-name)

(defun zettel-home-name-server ()
  "Name this Emacs's server after its install, before anything starts it.
The platform's own home keeps Emacs's usual name; another home's Emacs takes
its suffix, so `emacsclient' never reaches the wrong one of the two."
  (let ((suffix (zettel-home-label-suffix)))
    (unless (string-empty-p suffix)
      (setq server-name (concat "server" suffix)))))

(provide 'home)

;;; home.el ends here
