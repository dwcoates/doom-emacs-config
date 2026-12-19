;;; test-frontend.el --- ERT tests for frontend.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the xwidget webview panel layer.  Batch Emacs has no
;; xwidget support, so the boundary wrapper
;; (`agent-repl--frontend-make-webview-buffer') is mocked to hand back
;; ordinary buffers; window placement runs against the batch frame's
;; real (single) window.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-frontend.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Helpers -----------------------------------------------------------

(defconst agent-repl-test--frontend-build-id "bid1"
  "Artifact identity every webview URL in this suite is addressed by.

`agent-repl--frontend-build-id' reads the real stamp
\(`webapp/dist/.build-id') and — deliberately — signals when it is
absent, because a URL without the artifact's identity is the
stale-cache bug.  That makes the stamp a BUILD ARTIFACT the suite
would otherwise depend on: a clean checkout has no `webapp/dist', so
every URL-building test failed for want of a `bin/build-frontend.sh'
run rather than for anything about the code under test.

The stamp itself is not this suite's subject — reading it and refusing
a missing one are covered directly, against the real file, by
`agent-repl-test-frontend-build-id-reads-the-stamp' and
`agent-repl-test-frontend-build-id-refuses-a-missing-stamp' in
test-frontend-client.el, which is where that boundary belongs.")

(defvar agent-repl-test--frontend-sidebar-shown nil
  "One `shown' for every time a mount showed the sidebar.")

(defmacro agent-repl-test--with-frontend-ws (ws plist &rest body)
  "Register workspace WS with PLIST for BODY, cleaning buffers after.
Also pins the webapp build id (see
`agent-repl-test--frontend-build-id'), so the URLs BODY builds are
independent of whether the webapp has been built in this checkout."
  (declare (indent 2))
  `(progn
     (unwind-protect
         (cl-letf (((symbol-function 'agent-repl--frontend-build-id)
                    (lambda () agent-repl-test--frontend-build-id))
                   ;; The sidebar's web view is its own boundary
                   ;; (sidebar-view.el); a mount records that it was shown.
                   ((symbol-function 'agent-repl-sidebar-view-show)
                    (lambda () (push 'shown agent-repl-test--frontend-sidebar-shown))))
           (setq agent-repl-test--frontend-sidebar-shown nil)
           (puthash ,ws (copy-sequence ,plist) agent-repl--workspaces)
           ,@body)
       (let ((buf (agent-repl--ws-get ,ws :frontend-buffer)))
         (when (buffer-live-p buf) (kill-buffer buf)))
       (remhash ,ws agent-repl--workspaces))))

;; The webview boundary mock (`agent-repl-test--fake-webview-factory')
;; lives in test-helpers.el — the explain-config popup mounts the same
;; wrapper, and the two must not drift on what they pretend a webview is.

;;;; ---- Buffer naming -------------------------------------------------------

(ert-deftest agent-repl-test-frontend-webview-name-format ()
  "The webview buffer name follows the pinned `*agent-frontend-WS*' format."
  ;; Act
  (let ((name (agent-repl--frontend-webview-buffer-name "myws")))
    ;; Assert
    (should (equal name "*agent-frontend-myws*"))))

(ert-deftest agent-repl-test-frontend-webview-name-of-a-thread-is-an-agent-view ()
  "A thread's `chat/NAME' names a webview the agent-view predicate matches.
Its identity segment is the input buffer's, so the two are partners."
  ;; Act
  (let ((name (agent-repl--frontend-webview-buffer-name "chat/why-blue")))
    ;; Assert
    (should (equal name "*agent-frontend-chat_why-blue*"))
    (should (agent-repl--agent-view-buffer-name-p name))
    (should (equal (agent-repl--extract-panel-id name)
                   (agent-repl--extract-panel-id
                    (agent-repl--input-buffer-name "chat/why-blue" "chat/why-blue"))))))

(ert-deftest agent-repl-test-frontend-webview-name-distinct-from-input-namespace ()
  "The webview name does not collide with the input buffer's naming scheme.
The two buffers are named by entirely different schemes
\(`agent-panel-input-' vs `agent-frontend-'), so a workspace's webview is
never mistaken for its input composer."
  ;; Act
  (let ((name (agent-repl--frontend-webview-buffer-name "myws")))
    ;; Assert
    (should-not (string-match-p agent-repl--input-buffer-re name))))

(ert-deftest agent-repl-test-frontend-webview-name-is-an-agent-panel-buffer ()
  "The webview name is recognized as an agent panel buffer.
Now that vterm is gone, the webview is one of a workspace's two panel
buffers (alongside the input composer) — `agent-repl--agent-panel-buffer-p'
matches it so the orphan sweep and close-panels-on-open treat it as the
agent panel it is, with no special-casing left to carve out."
  ;; Arrange
  (let* ((name (agent-repl--frontend-webview-buffer-name "myws"))
         (buf (get-buffer-create name)))
    (unwind-protect
        ;; Act / Assert
        (should (agent-repl--agent-panel-buffer-p buf))
      (kill-buffer buf))))

;;;; ---- ensure-webview-buffer ------------------------------------------------

;;;; The mount's quit deferral.
;;
;; The mount runs from the paced pre-creation drain, which the desktop focus
;; edge sets off — the same instant a keypress arrives — so a real `C-g' lands
;; in it often enough to have been observed.  Two claims: the quit does not
;; break the mount, and it is not lost either.

(defmacro agent-repl-test-frontend--with-slot-mount (slot &rest body)
  "Run BODY with the host present and a slot creation answering SLOT.
The host, the page call and every decoration are stubbed: what is under
test is the mount's own binding of the slot to its workspace."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-repl-webhost-ensure) (lambda () 'host-xwidget))
             ((symbol-function 'agent-repl-host-conn) (lambda (_ws) 'conn))
             ((symbol-function 'agent-repl-webhost-ensure-page) (lambda (_ws _why) "id"))
             ((symbol-function 'agent-repl--frontend-adopt-webview-buffer) (lambda (&rest _) nil))
             ((symbol-function 'agent-repl--align-buffer-to-ws-dir) (lambda (&rest _) nil))
             ((symbol-function 'agent-repl--frontend-make-slot-buffer) (lambda (_name _xw) ,slot)))
     ,@body))

(ert-deftest agent-repl-test-frontend-ensure-webview-defers-a-quit-that-lands-in-it ()
  "A C-g arriving mid-mount is held for the command loop, not taken here."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (agent-repl-test-frontend--with-slot-mount buf
            (cl-letf (((symbol-function 'agent-repl--frontend-make-slot-buffer)
                       (lambda (_name _xw) (setq quit-flag t) buf)))
              ;; Act / Assert
              (should (agent-repl-test--quit-deferred-p
                        (agent-repl--frontend-ensure-webview-buffer "ws1")))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest agent-repl-test-frontend-ensure-webview-binds-the-buffer-despite-a-pending-quit ()
  "A quit already requested leaves no slot the registry does not name."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (agent-repl-test-frontend--with-slot-mount buf
            ;; Act
            (agent-repl-test--with-pending-quit
              (agent-repl--frontend-ensure-webview-buffer "ws1"))
            ;; Assert
            (should (eq (agent-repl--ws-get "ws1" :frontend-buffer) buf)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(defmacro agent-repl-test-frontend--with-host-pages (wanted &rest body)
  "Run BODY with page-unload answering WANTED, and a host holding `held'.
`held' lists every page ensured, newest first."
  (declare (indent 1))
  `(let ((held nil))
     (cl-letf (((symbol-function 'agent-repl-page-unload-wanted-p) (lambda (_ws) ,wanted))
               ((symbol-function 'agent-repl-webhost-has-page-p) (lambda (ws) (member ws held)))
               ((symbol-function 'agent-repl-webhost-ensure-page) (lambda (ws _why) (push ws held))))
       ,@body)))

(ert-deftest agent-repl-test-frontend-ensure-webview-holds-a-wanted-page-in-the-host ()
  "Every ensure of a wanted workspace asks the host to hold its page."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (agent-repl-test-frontend--with-slot-mount buf
            (agent-repl-test-frontend--with-host-pages t
              ;; Act
              (agent-repl--frontend-ensure-webview-buffer "ws1")
              (agent-repl--frontend-ensure-webview-buffer "ws1")
              ;; Assert
              (should (equal held '("ws1" "ws1")))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest agent-repl-test-frontend-ensure-webview-makes-an-unwanted-slot-with-no-page ()
  "A workspace whose page is not wanted gets its slot and no page (owner ruling, 2026-10-29)."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (agent-repl-test-frontend--with-slot-mount buf
            (agent-repl-test-frontend--with-host-pages nil
              ;; Act
              (let ((slot (agent-repl--frontend-ensure-webview-buffer "ws1")))
                ;; Assert
                (should (equal (list (eq slot buf) held) '(t nil))))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

;;;; ---- The slot ---------------------------------------------------------------

(ert-deftest agent-repl-test-frontend-a-slot-displays-the-host ()
  "A slot holds no web view of its own: it displays the host's xwidget."
  ;; Act
  (let ((slot (agent-repl--frontend-make-slot-buffer "*test-slot*" 'host-xwidget)))
    (unwind-protect
        ;; Assert
        (should (equal (get-text-property 1 'display slot) '(xwidget :xwidget host-xwidget)))
      (kill-buffer slot))))

(ert-deftest agent-repl-test-frontend-a-slot-takes-the-web-view-mode ()
  "A slot meets forwarded keys with the bindings a web view's buffer had."
  ;; Arrange
  (let (moded)
    (cl-letf (((symbol-function 'xwidget-webkit-mode) (lambda () (setq moded (current-buffer)))))
      ;; Act
      (let ((slot (agent-repl--frontend-make-slot-buffer "*test-slot*" 'host-xwidget)))
        (unwind-protect
            ;; Assert
            (should (eq moded slot))
          (kill-buffer slot))))))

(ert-deftest agent-repl-test-frontend-a-slot-is-read-only ()
  "Nothing types into a slot."
  ;; Act
  (let ((slot (agent-repl--frontend-make-slot-buffer "*test-slot*" 'host-xwidget)))
    (unwind-protect
        ;; Assert
        (should (buffer-local-value 'buffer-read-only slot))
      (kill-buffer slot))))

;;;; ---- A killed xwidget is never displayed ----

(defun agent-repl-test-frontend--make-slot (name xw ws)
  "A slot buffer NAME displaying XW, standing for workspace WS."
  (let ((slot (agent-repl--frontend-make-slot-buffer name xw)))
    (with-current-buffer slot (setq-local agent-repl--owning-workspace ws))
    slot))

(defmacro agent-repl-test-frontend--with-owned (owners successor &rest body)
  "Run BODY with OWNERS, an alist of (BUFFER . XWIDGET), owning their xwidgets.
SUCCESSOR is a function of (WS DYING) standing for
`agent-repl-webhost-slot-successor'; the chrome view's xwidget is `host-xw'.
Binds `logged' to the INFO records written."
  (declare (indent 2))
  `(let ((logged nil))
     (cl-letf (((symbol-function 'agent-repl--frontend-owned-widget)
                (lambda (buf) (and (buffer-live-p buf) (alist-get buf ,owners))))
               ((symbol-function 'agent-repl-webhost-slot-successor) ,successor)
               ((symbol-function 'agent-repl-webhost-xwidget) (lambda () 'host-xw))
               ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
       ,@body)))

(ert-deftest agent-repl-test-frontend-releasing-a-view-points-every-slot-that-displays-it-onward ()
  "Every slot displaying a dying view's xwidget displays what outlives it, and others are left alone."
  (let ((view (generate-new-buffer " *test-view*"))
        (showing (agent-repl-test-frontend--make-slot "*test-slot-a*" 'page-xw "alpha"))
        (other (agent-repl-test-frontend--make-slot "*test-slot-b*" 'other-xw "beta")))
    (unwind-protect
        (agent-repl-test-frontend--with-owned (list (cons view 'page-xw))
            (lambda (ws dying) (and (equal ws "alpha") (eq dying 'page-xw) 'host-xw))
          ;; Act
          (should (= (agent-repl--frontend-release-slots view) 1))
          ;; Assert
          (should (equal (get-text-property 1 'display showing) '(xwidget :xwidget host-xw)))
          (should (equal (get-text-property 1 'display other) '(xwidget :xwidget other-xw)))
          (should (seq-some (lambda (text) (string-search "elisp.frontend.slot-released slot=*test-slot-a* buffer= *test-view* then=chrome" text))
                            logged)))
      (mapc #'kill-buffer (list view showing other)))))

(ert-deftest agent-repl-test-frontend-a-released-slot-nothing-outlives-displays-nothing ()
  "A slot whose workspace has nothing left to display is made to display nothing."
  (let ((view (generate-new-buffer " *test-view*"))
        (slot (agent-repl-test-frontend--make-slot "*test-slot*" 'page-xw "alpha")))
    (unwind-protect
        (agent-repl-test-frontend--with-owned (list (cons view 'page-xw)) (lambda (_ws _dying) nil)
          ;; Act
          (should (= (agent-repl--frontend-release-slots view) 1))
          ;; Assert
          (should (equal (get-text-property 1 'display slot) ""))
          (should (seq-some (lambda (text) (string-search "slot=*test-slot* buffer= *test-view* then=nothing" text))
                            logged)))
      (mapc #'kill-buffer (list view slot)))))

(ert-deftest agent-repl-test-frontend-releasing-a-buffer-with-no-xwidget-changes-nothing ()
  "A buffer owning no live xwidget releases no slot."
  (let ((view (generate-new-buffer " *test-view*"))
        (slot (agent-repl-test-frontend--make-slot "*test-slot*" 'page-xw "alpha")))
    (unwind-protect
        (agent-repl-test-frontend--with-owned nil (lambda (_ws _dying) (error "Nothing is released"))
          ;; Act
          (should (= (agent-repl--frontend-release-slots view) 0))
          ;; Assert
          (should (equal (get-text-property 1 'display slot) '(xwidget :xwidget page-xw))))
      (mapc #'kill-buffer (list view slot)))))

(ert-deftest agent-repl-test-frontend-killing-a-slot-releases-nothing ()
  "A pageless workspace's slot, displaying the chrome view, dies leaving every other slot and the host alone."
  (let ((host (generate-new-buffer " *test-host*"))
        (dying (agent-repl-test-frontend--make-slot "*test-slot-dying*" 'host-xw "alpha"))
        (other (agent-repl-test-frontend--make-slot "*test-slot-other*" 'host-xw "beta")))
    (with-current-buffer host
      (insert "*")
      (put-text-property 1 2 'display '(xwidget :xwidget host-xw)))
    (unwind-protect
        (agent-repl-test-frontend--with-owned (list (cons host 'host-xw))
            (lambda (_ws _dying) (error "Nothing is released"))
          ;; Act
          (should (agent-repl--frontend-kill-webview dying))
          ;; Assert
          (should-not (buffer-live-p dying))
          (should (equal (get-text-property 1 'display other) '(xwidget :xwidget host-xw)))
          (should (equal (get-text-property 1 'display host) '(xwidget :xwidget host-xw)))
          (should-not (seq-some (lambda (text) (string-search "slot-released" text)) logged)))
      (mapc #'kill-buffer (seq-filter #'buffer-live-p (list host dying other))))))

(ert-deftest agent-repl-test-frontend-killing-a-web-view-points-its-slots-onward-first ()
  "A web view's kill leaves no slot displaying its xwidget, the slot points onward, and the view is dead."
  (let ((view (generate-new-buffer " *test-view*"))
        (slot (agent-repl-test-frontend--make-slot "*test-slot*" 'page-xw "alpha")))
    (unwind-protect
        (agent-repl-test-frontend--with-owned (list (cons view 'page-xw)) (lambda (_ws _dying) 'host-xw)
          ;; Act
          (should (agent-repl--frontend-kill-webview view))
          ;; Assert
          (should-not (buffer-live-p view))
          (should (equal (get-text-property 1 'display slot) '(xwidget :xwidget host-xw))))
      (when (buffer-live-p view) (kill-buffer view))
      (kill-buffer slot))))

;;;; ---- Showing the page on screen ---------------------------------------------

(ert-deftest agent-repl-test-frontend-a-displayed-slot-shows-its-page ()
  "The host shows the page of the workspace whose slot is on screen."
  ;; Arrange
  (let ((slot (generate-new-buffer "*test-slot*"))
        (shown nil))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer slot
            (setq-local agent-repl-frontend-webview-mode t)
            (setq-local agent-repl--owning-workspace "alpha"))
          (set-window-buffer (selected-window) slot)
          (cl-letf (((symbol-function 'agent-repl-webhost-show) (lambda (ws) (push ws shown))))
            ;; Act
            (agent-repl--frontend-show-displayed-pages (selected-frame))
            ;; Assert
            (should (equal shown '("alpha")))))
      (kill-buffer slot))))

(ert-deftest agent-repl-test-frontend-a-window-of-another-buffer-shows-nothing ()
  "A window showing anything but a slot tells the host nothing."
  ;; Arrange
  (let ((shown nil))
    (with-temp-buffer
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'agent-repl-webhost-show) (lambda (ws) (push ws shown))))
          ;; Act
          (agent-repl--frontend-show-displayed-pages (selected-frame))
          ;; Assert
          (should (null shown)))))))

(ert-deftest agent-repl-test-frontend-another-frame-shows-nothing ()
  "Only the selected frame decides which page the one host shows."
  ;; Arrange
  (let ((shown nil))
    (cl-letf (((symbol-function 'agent-repl-webhost-show) (lambda (ws) (push ws shown)))
              ((symbol-function 'walk-windows) (lambda (&rest _) (push "walked" shown))))
      ;; Act
      (agent-repl--frontend-show-displayed-pages 'some-other-frame)
      ;; Assert
      (should (null shown)))))

(ert-deftest agent-repl-test-frontend-showing-rides-the-window-buffer-change ()
  "A switch puts the arriving slot on the frame; that change shows its page."
  (should (memq #'agent-repl--frontend-show-displayed-pages
                (default-value 'window-buffer-change-functions))))

;;;; ---- webview URL ------------------------------------------------------------

;;;; ---- remount-webview (bundle reload) ----------------------------------------

;;;; ---- rescue-webview (navigated away) ----------------------------------------

;; Page hosts: one per workspace, so pages never share a connection pool.

(ert-deftest agent-repl-test-frontend-page-host-is-the-workspace-id ()
  "A real (hex) workspace id names its own page host, readable as is."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "3e2d9cadc6794e13" :dir "/w") "127.0.0.1:61878"
      ;; Act / Assert
      (should (string-prefix-p "http://ws-3e2d9cadc6794e13.localhost:61878/"
                               (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-page-hosts-differ-per-workspace ()
  "Two workspaces on one daemon never share a page host."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let (first second)
      (agent-repl-test-frontend--with-ref '(:id "aaaa" :dir "/a") "127.0.0.1:1"
        (setq first (url-host (url-generic-parse-url (agent-repl-frontend-webview-url "alpha")))))
      (agent-repl-test-frontend--with-ref '(:id "bbbb" :dir "/b") "127.0.0.1:1"
        (setq second (url-host (url-generic-parse-url (agent-repl-frontend-webview-url "alpha")))))
      ;; Act / Assert
      (should-not (equal first second)))))

(ert-deftest agent-repl-test-frontend-page-host-hashes-an-id-that-is-not-a-label ()
  "An id that is not a DNS label is hashed into one, never used raw."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "a b/c" :dir "/w") "127.0.0.1:1"
      ;; Act / Assert
      (should (string-match-p "\\`http://ws-[0-9a-f]\\{16\\}\\.localhost:1/"
                              (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-page-host-refuses-a-non-loopback-daemon ()
  "A localhost page host for a daemon that is not on loopback would address the wrong machine."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "10.0.0.5:7777"
      ;; Act / Assert
      (should-error (agent-repl-frontend-webview-url "alpha")))))

(ert-deftest agent-repl-test-frontend-host-at-home-accepts-the-host-page ()
  "The host page where the host last loaded it is home."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((agent-repl--webhost-url "http://host.localhost:7777/?host=1"))
      ;; Act / Assert
      (should (agent-repl--frontend-host-at-home-p "alpha" "http://host.localhost:7777/?host=1")))))

(ert-deftest agent-repl-test-frontend-host-at-home-ignores-the-path-and-query ()
  "Home is the ORIGIN."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((agent-repl--webhost-url "http://host.localhost:7777/?host=1"))
      ;; Act / Assert
      (should (agent-repl--frontend-host-at-home-p "alpha" "http://host.localhost:7777/elsewhere")))))

(ert-deftest agent-repl-test-frontend-host-at-home-stays-home-after-a-handover ()
  "A handover moves the workspace without reloading the host, so the host's origin stays home."
  ;; Arrange: the workspace is on the successor now, the host where it loaded.
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:7778"
      (let ((agent-repl--webhost-url "http://host.localhost:7777/?host=1"))
        ;; Act / Assert
        (should (agent-repl--frontend-host-at-home-p "alpha" "http://host.localhost:7777/?host=1"))))))

(ert-deftest agent-repl-test-frontend-host-at-home-refuses-another-daemons-port ()
  "A host page on a port other than its last load's is astray."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((agent-repl--webhost-url "http://host.localhost:7777/?host=1"))
      ;; Act / Assert
      (should-not (agent-repl--frontend-host-at-home-p "alpha" "http://host.localhost:7778/?host=1")))))

(ert-deftest agent-repl-test-frontend-host-at-home-refuses-a-host-never-loaded ()
  "With no host load to measure against, nothing is home."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((agent-repl--webhost-url nil))
      ;; Act / Assert
      (should-not (agent-repl--frontend-host-at-home-p "alpha" "http://host.localhost:7777/?host=1")))))

(ert-deftest agent-repl-test-frontend-host-at-home-refuses-a-page-that-left-the-web ()
  "`about:blank' -- where an external hyperlink can strand a web view -- is not home."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:7777"
      ;; Act / Assert
      (should-not (agent-repl--frontend-host-at-home-p "alpha" "about:blank")))))

(ert-deftest agent-repl-test-frontend-host-at-home-refuses-a-web-view-with-no-uri ()
  "A web view that cannot say where it is has no claim on being left alone."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:7777"
      ;; Act / Assert
      (should-not (agent-repl--frontend-host-at-home-p "alpha" "")))))

(ert-deftest agent-repl-test-frontend-host-at-home-refuses-when-the-daemon-is-unknown ()
  "With no connection there is no origin to certify a page against."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil)))
      ;; Act / Assert
      (should-not (agent-repl--frontend-host-at-home-p "alpha" "http://host.localhost:7777/?host=1")))))

(defmacro agent-repl-test--with-rescue-webview (uri effects &rest body)
  "Run BODY with a slot open for \"ws1\" and the host at URI.
EFFECTS collects what the rescue did: (:page WS) for a page reload and
(:host) for a host reload."
  (declare (indent 2))
  `(let ((,effects nil)
         (slot (generate-new-buffer "*fake-slot*")))
     (unwind-protect
         (progn
           (agent-repl--ws-put "ws1" :frontend-buffer slot)
           (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:7777"
             (cl-letf* ((agent-repl--webhost-url "http://host.localhost:7777/?host=1")
                        ((symbol-function 'agent-repl-webhost-xwidget) (lambda () 'host-xwidget))
                        ;; The host holds the page: only a held page is reloaded.
                        ((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) t))
                       ((symbol-function 'agent-repl--frontend-webview-uri) (lambda (_xw) ,uri))
                       ((symbol-function 'agent-repl-webhost-reload-page)
                        (lambda (ws) (push (list :page ws) ,effects) "ws-1"))
                       ((symbol-function 'agent-repl-webhost-reload)
                        (lambda () (push (list :host) ,effects)))
                       ((symbol-function 'agent-repl--emit-message) #'ignore))
               ,@body)))
       (kill-buffer slot))))

(ert-deftest agent-repl-test-frontend-rescue-reloads-the-page-when-the-host-is-home ()
  "With the host at home, the workspace's own page is what may have strayed."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test--with-rescue-webview "http://host.localhost:7777/?host=1" effects
      ;; Act
      (agent-repl-frontend-rescue-webview "ws1")
      ;; Assert
      (should (equal effects '((:page "ws1")))))))

(ert-deftest agent-repl-test-frontend-rescue-reloads-the-host-when-it-strayed ()
  "A host that left the host page is reloaded, bringing every page home."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test--with-rescue-webview "https://example.com/" effects
      ;; Act
      (agent-repl-frontend-rescue-webview "ws1")
      ;; Assert
      (should (equal effects '((:host)))))))

(ert-deftest agent-repl-test-frontend-rescue-webview-errors-without-webview ()
  "The rescue signals when the workspace has no webview open at all."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws1")))
      ;; Act / Assert
      (should-error (agent-repl-frontend-rescue-webview) :type 'user-error))))

(ert-deftest agent-repl-test-frontend-rescue-webview-uri-probe-is-a-registered-boundary ()
  "The read-only URI probe is registered as an external boundary wrapper."
  (should (memq 'agent-repl--frontend-webview-uri
                agent-repl--external-boundary-functions)))

;;;; ---- Copy chords ------------------------------------------------------------

;;;; ---- Snapping the feed to its newest message -------------------------------

;;;; ---- Closing the topbar dropdowns on an input-window click -----------------

;;;; ---- Adjusting the webview's text size -------------------------------------

;;;; ---- Placement ---------------------------------------------------------------

(ert-deftest agent-repl-test-frontend-display-hides-panels-first ()
  "Visible agent panels are hidden through the module's own path.
Swapping the webview under the strongly-dedicated output window would
orphan the input panel for the sync sweep and break the next
show-panels — hiding first sidesteps the whole class."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (hidden nil))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                     (lambda () t))
                    ((symbol-function 'agent-repl--hide-panels)
                     (lambda () (setq hidden t)))
                    ((symbol-function 'agent-repl--ensure-input-buffer)
                     (lambda (_ws) (get-buffer-create "*hides-input*")))
                    ((symbol-function 'agent-repl-window--harden)
                     (lambda (&rest _) nil)))
            ;; Act
            (agent-repl--frontend-display-webview "ws1" buf)
            ;; Assert — panels were hidden and the webview is displayed.
            (should hidden)
            (should (get-buffer-window buf)))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer "*hides-input*")))))

(ert-deftest agent-repl-test-frontend-display-uses-main-area-window ()
  "Without panels, the webview takes a live main-area window."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                     (lambda () nil))
                    ((symbol-function 'agent-repl--ensure-input-buffer)
                     (lambda (_ws) (get-buffer-create "*main-input*")))
                    ((symbol-function 'agent-repl-window--harden)
                     (lambda (&rest _) nil)))
            ;; Act
            (agent-repl--frontend-display-webview "ws1" buf)
            ;; Assert — the webview occupies a main-area window.
            (should (get-buffer-window buf)))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer "*main-input*")))))

(ert-deftest agent-repl-test-frontend-display-mounts-input-panel-below ()
  "Hybrid UI: the classic input buffer splits in below the webview and takes focus."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (input-buf (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                     (lambda () nil))
                    ((symbol-function 'agent-repl--ensure-input-buffer)
                     (lambda (_ws) input-buf))
                    ((symbol-function 'agent-repl-window--harden)
                     (lambda (&rest _) nil)))
            ;; Act
            (agent-repl--frontend-display-webview "ws1" buf)
            ;; Assert — both visible, focus on the input window.
            (should (get-buffer-window buf))
            (should (get-buffer-window input-buf))
            (should (eq (window-buffer (selected-window)) input-buf)))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer input-buf)))))

(defvar agent-repl-test-frontend--told nil
  "Workspaces whose page was told its docked gate's height, newest first.")

(defun agent-repl-test-frontend--display-under (gated ws)
  "Mount WS's webview with GATED naming the workspaces a gate stands on.
Answers (VIEW-SHOWN INPUT-SHOWN SELECTED-IS-VIEW)."
  (let ((buf (generate-new-buffer "*fake-webview*"))
        (input-buf (generate-new-buffer (format "*agent-panel-input-%s*" ws))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-repl--panels-visible-p) (lambda () nil))
                  ((symbol-function 'agent-repl--ensure-input-buffer) (lambda (_ws) input-buf))
                  ((symbol-function 'agent-repl-window--harden) (lambda (&rest _) nil))
                  ((symbol-function 'agent-repl-host-state)
                   (lambda (w) (and (member w gated) '(:gate (:arm :cold-gate :value nil)))))
                  ((symbol-function 'agent-repl-window-tell-gate-dock)
                   (lambda (w) (push w agent-repl-test-frontend--told) 100)))
          (agent-repl--frontend-display-webview ws buf)
          (list (and (get-buffer-window buf) t)
                (and (get-buffer-window input-buf) t)
                (eq (window-buffer (selected-window)) buf)))
      (delete-other-windows)
      (kill-buffer buf)
      (kill-buffer input-buf))))

(ert-deftest agent-repl-test-frontend-display-under-a-gate-mounts-no-input ()
  "A standing gate hides the input: the webview alone fills the main area
and is where focus lands, so the docked banner is the landing."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    ;; Act / Assert
    (should (equal (agent-repl-test-frontend--display-under '("ws1") "ws1")
                   '(t nil t)))))

(ert-deftest agent-repl-test-frontend-display-under-a-gate-tells-the-page-the-input-height ()
  "Mounting under a gate tells the page the input's height for its dock."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((agent-repl-test-frontend--told nil))
      ;; Act
      (agent-repl-test-frontend--display-under '("ws1") "ws1")
      ;; Assert
      (should (equal agent-repl-test-frontend--told '("ws1"))))))

(ert-deftest agent-repl-test-frontend-switching-keeps-each-workspaces-own-layout ()
  "Switching while a gate stands on one workspace: the gated one mounts
without its input, the other with it."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (agent-repl--ws-put "ws2" :project-dir "/w2")
    ;; Act
    (let ((gated (agent-repl-test-frontend--display-under '("ws1") "ws1"))
          (open (agent-repl-test-frontend--display-under '("ws1") "ws2")))
      ;; Assert
      (should (equal gated '(t nil t)))
      (should (equal open '(t t nil))))))

(ert-deftest agent-repl-test-frontend-display-clears-other-main-windows ()
  "display-webview wipes pre-existing main-area windows (fullscreen layout).
Whatever the frame carried before the mount (magit, the dashboard,
another workspace's leftovers) must not survive beside the webview +
input panels — the extra-windows-on-first-switch bug."
  ;; Arrange — a second main-area window shows an unrelated buffer.
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (leftover (generate-new-buffer "*leftover*")))
      (unwind-protect
          (progn
            (set-window-buffer (split-window) leftover)
            (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                       (lambda () nil))
                      ((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) (get-buffer-create "*clears-input*")))
                      ((symbol-function 'agent-repl-window--harden)
                       (lambda (&rest _) nil)))
              ;; Act
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert — the leftover window is gone; the webview is up.
              (should-not (get-buffer-window leftover))
              (should (get-buffer-window buf))))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer leftover)
        (kill-buffer "*clears-input*")))))

(ert-deftest agent-repl-test-frontend-display-reclaims-stale-input-window ()
  "Remounting over a surviving dedicated input window must not error.
The webview died but its input window survived (dedicated): the display
path removes or reclaims it instead of erroring \"Window is dedicated\"."
  ;; Arrange — the input window is visible AND dedicated, webview gone.
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (input-buf (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) input-buf)
            (set-window-dedicated-p (selected-window) t)
            (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                       (lambda () nil))
                      ((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input-buf))
                      ((symbol-function 'agent-repl-window--harden)
                       (lambda (&rest _) nil)))
              ;; Act — must not signal.
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert — canonical layout rebuilt: webview + input both visible.
              (should (get-buffer-window buf))
              (should (get-buffer-window input-buf))))
        (set-window-dedicated-p (selected-window) nil)
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer input-buf)))))

;; THE SIDEBAR IS A SIDE WINDOW, so a workspace whose saved layout kept only
;; its composer arrives with the composer as the frame's MAIN window, beside
;; the sidebar.  The frame is not `one-window-p' then, and deleting the
;; composer signalled "Attempt to delete main window", aborting the switch's
;; activation with no webview on screen (2026-11-20).

(defmacro agent-repl-test-frontend--with-stale-input (side &rest body)
  "Run BODY with ws1's dedicated composer as the frame's only main window.
SIDE non-nil also stands a left side window beside it, as the sidebar
stands.  BODY sees `buf' (the webview slot), `input-buf', `input-win' and
`logged', the INFO records newest first."
  (declare (indent 1))
  `(agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
     (let* ((buf (generate-new-buffer "*fake-webview*"))
            (input-buf (generate-new-buffer "*agent-panel-input-ws1*"))
            (side-buf (generate-new-buffer " *fake-sidebar*"))
            (logged nil)
            (wconf (current-window-configuration)))
       (unwind-protect
           (progn
             (delete-other-windows)
             (when ,side
               (display-buffer-in-side-window side-buf '((side . left) (slot . -1))))
             (let ((input-win (selected-window)))
               (set-window-buffer input-win input-buf)
               (agent-repl-window--harden input-win :dedicate t :size-fix 'height
                                          :delete-protect t :preserve-size 'height)
               (cl-letf (((symbol-function 'agent-repl--panels-visible-p) (lambda () nil))
                         ((symbol-function 'agent-repl--ensure-input-buffer)
                          (lambda (_ws) input-buf))
                         ((symbol-function 'agent-repl--emit-info)
                          (agent-repl-test--record-into logged)))
                 ,@body)))
         (dolist (win (window-list nil 'no-minibuffer))
           (set-window-dedicated-p win nil))
         (set-window-configuration wconf)
         (kill-buffer buf)
         (kill-buffer input-buf)
         (kill-buffer side-buf)))))

(ert-deftest agent-repl-test-frontend-display-reclaims-stale-input-beside-sidebar ()
  "A composer that is the main window beside the sidebar is reclaimed, not deleted."
  (agent-repl-test-frontend--with-stale-input t
    ;; Act -- must not signal "Attempt to delete main window".
    (agent-repl--frontend-display-webview "ws1" buf)
    ;; Assert -- the webview took the composer's window, the composer is below.
    (should (eq (window-buffer input-win) buf))
    (should (get-buffer-window input-buf))))

(ert-deftest agent-repl-test-frontend-display-reclaimed-host-is-unhardened ()
  "The reclaimed composer window hosts the webview as a plain window."
  (agent-repl-test-frontend--with-stale-input t
    ;; Act
    (agent-repl--frontend-display-webview "ws1" buf)
    ;; Assert
    (should-not (window-dedicated-p input-win))
    (should-not (window-parameter input-win 'no-delete-other-windows))
    (should-not (window-preserved-size input-win nil))))

(ert-deftest agent-repl-test-frontend-display-records-stale-input-reclaimed ()
  "The reclaim of an undeletable composer is recorded at INFO."
  (agent-repl-test-frontend--with-stale-input t
    ;; Act
    (agent-repl--frontend-display-webview "ws1" buf)
    ;; Assert
    (should (seq-some (lambda (text)
                        (string-match-p "\\`elisp\\.frontend\\.display-webview-stale-input ws=ws1 window=.* outcome=reclaimed-as-host\\'" text))
                      logged))))

(ert-deftest agent-repl-test-frontend-display-deletes-deletable-stale-input ()
  "A composer beside another main window is deleted, and that is recorded."
  (agent-repl-test-frontend--with-stale-input nil
    ;; Arrange -- a second main window beside the composer.
    (split-window input-win nil 'right)
    ;; Act
    (agent-repl--frontend-display-webview "ws1" buf)
    ;; Assert
    (should-not (window-live-p input-win))
    (should (get-buffer-window buf))
    (should (get-buffer-window input-buf))
    (should (seq-some (lambda (text)
                        (string-match-p "outcome=deleted\\'" text))
                      logged))))

(ert-deftest agent-repl-test-frontend-display-asks-the-shared-deletability ()
  "The stale-composer reclaim asks `agent-repl-window--deletable-p'.
A hand-rolled `one-window-p' in its place is the defect this guards."
  (agent-repl-test-frontend--with-stale-input t
    (let ((asked nil))
      (cl-letf* ((real (symbol-function 'agent-repl-window--deletable-p))
                 ((symbol-function 'agent-repl-window--deletable-p)
                  (lambda (win) (push win asked) (funcall real win))))
        ;; Act
        (agent-repl--frontend-display-webview "ws1" buf))
      ;; Assert
      (should (memq input-win asked)))))

(ert-deftest agent-repl-test-frontend-display-mounts-over-foreign-dedicated-input ()
  "Mounting succeeds when a FOREIGN workspace's dedicated input window is selected.
The real crash: `agent-repl--maybe-autoselect-input' leaves the previous
workspace's hardened (dedicated) input panel selected, the stale-input
reclaim only knows the NEW workspace's own input buffer, and the host
search handed that foreign dedicated window to `set-window-buffer'."
  ;; Arrange — selected window is dedicated to ANOTHER workspace's input.
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (foreign (generate-new-buffer "*agent-panel-input-other*"))
          (mine (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) foreign)
            (set-window-dedicated-p (selected-window) t)
            (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                       (lambda () nil))
                      ((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) mine))
                      ((symbol-function 'agent-repl-window--harden)
                       (lambda (&rest _) nil)))
              ;; Act — must not signal "Window is dedicated to ...".
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert — the webview actually mounted.
              (should (get-buffer-window buf))))
        (dolist (win (window-list nil 'no-minibuffer))
          (set-window-dedicated-p win nil))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer foreign)
        (kill-buffer mine)))))

(ert-deftest agent-repl-test-frontend-display-clears-foreign-dedicated-input ()
  "The foreign workspace's dedicated input window does not survive the mount.
Fullscreen is the sole display format: after the mount the main area
holds this workspace's webview + input and nothing else."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (foreign (generate-new-buffer "*agent-panel-input-other*"))
          (mine (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) foreign)
            (set-window-dedicated-p (selected-window) t)
            (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                       (lambda () nil))
                      ((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) mine))
                      ((symbol-function 'agent-repl-window--harden)
                       (lambda (&rest _) nil)))
              ;; Act
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert
              (should-not (get-buffer-window foreign))))
        (dolist (win (window-list nil 'no-minibuffer))
          (set-window-dedicated-p win nil))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer foreign)
        (kill-buffer mine)))))

(ert-deftest agent-repl-test-frontend-display-mounts-own-input-over-foreign-dedicated ()
  "The mounting workspace's own input panel comes up beside its webview.
Recovering from the foreign dedicated window must rebuild the FULL
canonical layout, not just get the webview on screen."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*"))
          (foreign (generate-new-buffer "*agent-panel-input-other*"))
          (mine (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) foreign)
            (set-window-dedicated-p (selected-window) t)
            (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                       (lambda () nil))
                      ((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) mine))
                      ((symbol-function 'agent-repl-window--harden)
                       (lambda (&rest _) nil)))
              ;; Act
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert
              (should (get-buffer-window mine))))
        (dolist (win (window-list nil 'no-minibuffer))
          (set-window-dedicated-p win nil))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer foreign)
        (kill-buffer mine)))))

(ert-deftest agent-repl-test-frontend-main-area-window-skips-dedicated ()
  "The host search never returns the dedicated selected window.
Regression: the fallback used to hand back `(selected-window)' WITHOUT
re-checking dedication — contradicting this test's own contract — so a
hardened input panel became the mount target and `set-window-buffer'
signalled \"Window is dedicated to ...\"."
  (let ((sel (selected-window)))
    (unwind-protect
        (progn
          ;; Arrange — the frame's only main-area window is dedicated.
          (set-window-dedicated-p sel t)
          ;; Act
          (let ((host (agent-repl--frontend-main-area-window)))
            ;; Assert
            (should-not (eq host sel))))
      (set-window-dedicated-p sel nil)
      (delete-other-windows))))

(ert-deftest agent-repl-test-frontend-main-area-window-host-is-undedicated ()
  "The host made when every window is dedicated is itself undedicated.
A split's child does not inherit its parent's dedication, which is why
splitting beats lifting a dedication another panel recipe set."
  (let ((sel (selected-window)))
    (unwind-protect
        (progn
          ;; Arrange
          (set-window-dedicated-p sel t)
          ;; Act
          (let ((host (agent-repl--frontend-main-area-window)))
            ;; Assert
            (should-not (window-dedicated-p host))))
      (set-window-dedicated-p sel nil)
      (delete-other-windows))))

(ert-deftest agent-repl-test-frontend-main-area-window-preserves-dedication ()
  "Making a host must not clear the dedication of the window it split.
The dedicated window belongs to another workspace's panel recipe;
reclaiming it here would orphan that panel."
  (let ((sel (selected-window)))
    (unwind-protect
        (progn
          ;; Arrange
          (set-window-dedicated-p sel t)
          ;; Act
          (agent-repl--frontend-main-area-window)
          ;; Assert
          (should (window-dedicated-p sel)))
      (set-window-dedicated-p sel nil)
      (delete-other-windows))))

(ert-deftest agent-repl-test-frontend-largest-main-area-window-excludes-side-windows ()
  "The split parent is never a side window.
Splitting a side window keeps the child inside the side-window tree,
so the webview would not land in the main area at all."
  (let ((sel (selected-window)))
    (unwind-protect
        (progn
          ;; Arrange — a second window, and everything but SEL reads as side.
          (split-window sel nil 'below)
          (cl-letf (((symbol-function 'agent-repl-window--side-window-p)
                     (lambda (win &optional _ws) (not (eq win sel)))))
            ;; Act / Assert
            (should (eq (agent-repl--frontend-largest-main-area-window) sel))))
      (delete-other-windows))))

(ert-deftest agent-repl-test-frontend-main-area-window-skips-side-windows ()
  "The webview host window is never a side window."
  ;; Arrange — mark every window EXCEPT the selected one as side.
  (let ((sel (selected-window)))
    (cl-letf (((symbol-function 'agent-repl-window--side-window-p)
               (lambda (win) (not (eq win sel)))))
      ;; Act / Assert
      (should (eq (agent-repl--frontend-main-area-window) sel)))))

;;;; ---- require-xwidget: the one error with no way forward --------------------

;; The gui is the only frontend, so an Emacs without xwidget-webkit cannot
;; open a workspace at all.  There is nothing to fall back to, which is why
;; this error is required to carry the recipe out, not just the diagnosis.

(ert-deftest agent-repl-test-frontend-require-xwidget-signals-when-unavailable ()
  "require-xwidget signals a `user-error' on a build without xwidget support."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p)
             (lambda () nil)))
    ;; Act / Assert
    (should-error (agent-repl--frontend-require-xwidget) :type 'user-error)))

(ert-deftest agent-repl-test-frontend-require-xwidget-passes-when-available ()
  "require-xwidget is a no-op on a build that has xwidget support."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p)
             (lambda () t))
((symbol-function 'agent-repl--frontend-page-views-available-p)
 (lambda () t)))
    ;; Act / Assert
    (should-not (agent-repl--frontend-require-xwidget))))

(ert-deftest agent-repl-test-frontend-require-xwidget-message-carries-the-remedy ()
  "The error names the flag that fixes it, not merely the capability that is missing.
A user hitting this has no working frontend, so a bare diagnosis strands them."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p)
             (lambda () nil)))
    ;; Act
    (let ((msg (condition-case err
                   (agent-repl--frontend-require-xwidget)
                 (user-error (error-message-string err)))))
      ;; Assert
      (should (string-match-p "--with-xwidgets" msg)))))

(ert-deftest agent-repl-test-frontend-require-xwidget-message-carries-the-verification ()
  "The error tells the user how to confirm the rebuild worked."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p)
             (lambda () nil)))
    ;; Act
    (let ((msg (condition-case err
                   (agent-repl--frontend-require-xwidget)
                 (user-error (error-message-string err)))))
      ;; Assert
      (should (string-match-p "featurep 'xwidget-internal" msg)))))

(ert-deftest agent-repl-test-frontend-xwidget-remedy-offers-homebrew-on-darwin ()
  "On darwin the remedy names the two Homebrew formulae that carry xwidgets."
  ;; Arrange
  (let ((system-type 'darwin))
    ;; Act
    (let ((remedy (agent-repl--xwidget-remedy)))
      ;; Assert
      (should (string-match-p "brew reinstall emacs-mac" remedy)))))

(ert-deftest agent-repl-test-frontend-xwidget-remedy-omits-homebrew-off-darwin ()
  "Off darwin the remedy does not advertise Homebrew formulae that do not apply."
  ;; Arrange
  (let ((system-type 'gnu/linux))
    ;; Act
    (let ((remedy (agent-repl--xwidget-remedy)))
      ;; Assert
      (should-not (string-match-p "brew" remedy)))))

(ert-deftest agent-repl-test-frontend-xwidget-remedy-always-offers-the-source-build ()
  "Every platform gets the from-source configure flag, Homebrew or not."
  ;; Arrange
  (let ((system-type 'gnu/linux))
    ;; Act
    (let ((remedy (agent-repl--xwidget-remedy)))
      ;; Assert
      (should (string-match-p "\\./configure --with-xwidgets" remedy)))))

;;;; ---- Page views: the zettel-emacs primitives ------------------------------

(ert-deftest agent-repl-test-frontend-require-xwidget-refuses-without-the-page-primitives ()
  "An xwidget Emacs without zettel-emacs's page primitives opens no workspace page."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () t))
            ((symbol-function 'agent-repl--frontend-page-views-available-p) (lambda () nil))
            ((symbol-function 'agent-repl--emit-error) #'ignore))
    ;; Act
    (let ((err (should-error (agent-repl--frontend-require-xwidget) :type 'user-error)))
      ;; Assert
      (should (string-match-p "xwidget-agent-repl-pages" (cadr err))))))

(ert-deftest agent-repl-test-frontend-require-xwidget-records-the-missing-primitives-at-error ()
  "The refusal for want of the page primitives reaches the canonical error log."
  ;; Arrange
  (let ((errors nil))
    (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () t))
              ((symbol-function 'agent-repl--frontend-page-views-available-p) (lambda () nil))
              ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
      ;; Act
      (ignore-errors (agent-repl--frontend-require-xwidget "alpha")))
    ;; Assert
    (should (string-match-p "page-views-unavailable" (car errors)))))

(ert-deftest agent-repl-test-frontend-precreate-refuses-without-the-page-primitives ()
  "A workspace is owed no page by an Emacs that cannot keep one live."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl--ws-gui-frontend-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl-host-ref) (lambda (_ws) '(:id "ws-1" :dir "/w")))
              ((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () t))
              ((symbol-function 'agent-repl--frontend-page-views-available-p) (lambda () nil)))
      ;; Act / Assert
      (should (eq (agent-repl--frontend-precreate-refusal "alpha") :no-page-views)))))

(defmacro agent-repl-test-frontend--with-editor (xwidget page-views &rest body)
  "Run BODY in an Emacs whose xwidget and page view support are XWIDGET and PAGE-VIEWS.
The startup check's record is bound fresh, so BODY's writes to
`agent-repl--frontend-missing' never outlive it."
  (declare (indent 2))
  `(let ((agent-repl--frontend-missing nil))
     (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () ,xwidget))
               ((symbol-function 'agent-repl--frontend-page-views-available-p) (lambda () ,page-views)))
       ,@body)))

(ert-deftest agent-repl-test-frontend-the-startup-records-a-missing-xwidget ()
  "An Emacs built without xwidget-webkit records that it cannot host the gui."
  ;; Arrange
  (agent-repl-test-frontend--with-editor nil nil
    (cl-letf (((symbol-function 'display-warning) #'ignore)
              ((symbol-function 'agent-repl--emit-error) #'ignore))
      ;; Act
      (agent-repl--frontend-check-editor)
      ;; Assert
      (should (eq agent-repl--frontend-missing :xwidget)))))

(ert-deftest agent-repl-test-frontend-the-startup-warns-without-xwidget-at-error ()
  "An Emacs without xwidget-webkit is told so at once, with the recipe out."
  ;; Arrange
  (let ((errors nil) (warned nil))
    (agent-repl-test-frontend--with-editor nil nil
      (cl-letf (((symbol-function 'display-warning) (lambda (&rest args) (push args warned)))
                ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl--frontend-check-editor)))
    ;; Assert
    (should (equal (mapcar #'cadr warned) (list (agent-repl--frontend-missing-remedy :xwidget))))
    (should (string-match-p "editor-cannot-host-gui missing=:xwidget" (car errors)))))

(ert-deftest agent-repl-test-frontend-the-startup-records-missing-page-primitives ()
  "An xwidget Emacs without the page primitives records that it cannot host the gui."
  ;; Arrange
  (agent-repl-test-frontend--with-editor t nil
    (cl-letf (((symbol-function 'display-warning) #'ignore)
              ((symbol-function 'agent-repl--emit-error) #'ignore))
      ;; Act
      (agent-repl--frontend-check-editor)
      ;; Assert
      (should (eq agent-repl--frontend-missing :page-views)))))

(ert-deftest agent-repl-test-frontend-the-startup-warns-without-the-page-primitives ()
  "An xwidget Emacs without the page primitives is told so at once, at ERROR."
  ;; Arrange
  (let ((errors nil) (warned nil))
    (agent-repl-test-frontend--with-editor t nil
      (cl-letf (((symbol-function 'display-warning) (lambda (&rest args) (push args warned)))
                ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl--frontend-check-editor)))
    ;; Assert
    (should (equal (mapcar #'cadr warned) (list agent-repl--page-views-remedy)))
    (should (string-match-p "editor-cannot-host-gui missing=:page-views" (car errors)))))

(ert-deftest agent-repl-test-frontend-the-startup-is-quiet-in-an-editor-that-hosts-the-gui ()
  "An Emacs with both capabilities is told nothing and records nothing missing."
  ;; Arrange
  (agent-repl-test-frontend--with-editor t t
    (setq agent-repl--frontend-missing :xwidget)
    (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (error "warned"))))
      ;; Act / Assert
      (should-not (agent-repl--frontend-check-editor))
      (should-not agent-repl--frontend-missing))))

(defmacro agent-repl-test-frontend--with-link (held &rest body)
  "Run BODY with the daemon link HELD, counting teardowns into `teardowns'."
  (declare (indent 1))
  `(let ((teardowns 0))
     (cl-letf (((symbol-function 'agent-repl-link-held-p) (lambda () ,held))
               ((symbol-function 'agent-repl-link-teardown) (lambda () (cl-incf teardowns))))
       ,@body)))

(ert-deftest agent-repl-test-frontend-the-check-ends-a-held-link-in-an-editor-without-xwidget ()
  "A link that stood before the check ran (a reload brought it) is torn down."
  ;; Arrange
  (agent-repl-test-frontend--with-editor nil nil
    (agent-repl-test-frontend--with-link t
      (cl-letf (((symbol-function 'display-warning) #'ignore)
                ((symbol-function 'agent-repl--emit-error) #'ignore))
        ;; Act
        (agent-repl--frontend-check-editor)
        ;; Assert
        (should (= teardowns 1))))))

(ert-deftest agent-repl-test-frontend-the-check-ends-a-held-link-without-the-page-primitives ()
  "An xwidget Emacs without the page primitives ends its held link too."
  ;; Arrange
  (agent-repl-test-frontend--with-editor t nil
    (agent-repl-test-frontend--with-link t
      (cl-letf (((symbol-function 'display-warning) #'ignore)
                ((symbol-function 'agent-repl--emit-error) #'ignore))
        ;; Act
        (agent-repl--frontend-check-editor)
        ;; Assert
        (should (= teardowns 1))))))

(ert-deftest agent-repl-test-frontend-the-severed-link-is-recorded-at-error ()
  "Ending a held link is on the record, naming what this Emacs lacks."
  ;; Arrange
  (let ((errors nil))
    (agent-repl-test-frontend--with-editor nil nil
      (agent-repl-test-frontend--with-link t
        (cl-letf (((symbol-function 'display-warning) #'ignore)
                  ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl--frontend-check-editor))))
    ;; Assert
    (should (string-match-p "link-severed missing=:xwidget" (car errors)))))

(ert-deftest agent-repl-test-frontend-the-check-tears-nothing-down-when-no-link-is-held ()
  "With no link held there is nothing to end, and no severing is recorded."
  ;; Arrange
  (let ((errors nil))
    (agent-repl-test-frontend--with-editor nil nil
      (agent-repl-test-frontend--with-link nil
        (cl-letf (((symbol-function 'display-warning) #'ignore)
                  ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl--frontend-check-editor)
          ;; Assert
          (should (= teardowns 0)))))
    (should-not (seq-some (lambda (e) (string-match-p "link-severed" e)) errors))))

(ert-deftest agent-repl-test-frontend-the-check-keeps-the-link-of-an-editor-that-hosts-the-gui ()
  "An Emacs with both capabilities keeps its link through the check."
  ;; Arrange
  (agent-repl-test-frontend--with-editor t t
    (agent-repl-test-frontend--with-link t
      ;; Act
      (agent-repl--frontend-check-editor)
      ;; Assert
      (should (= teardowns 0)))))

(ert-deftest agent-repl-test-frontend-the-link-is-not-refused-in-an-editor-that-hosts-the-gui ()
  "Nothing missing means the link stands, and nothing is recorded."
  ;; Arrange
  (let ((agent-repl--frontend-missing nil))
    (cl-letf (((symbol-function 'agent-repl--emit-error) (lambda (&rest _) (error "logged"))))
      ;; Act / Assert
      (should-not (agent-repl--frontend-link-refused-p "link-connect")))))

(ert-deftest agent-repl-test-frontend-the-link-is-refused-at-error-in-an-editor-without-the-gui ()
  "A missing capability refuses the link and records which, for which operation."
  ;; Arrange
  (let ((errors nil)
        (agent-repl--frontend-missing :xwidget))
    (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
      ;; Act
      (let ((refused (agent-repl--frontend-link-refused-p "daemon-ensure")))
        ;; Assert
        (should refused)
        (should (string-match-p "link-refused operation=daemon-ensure missing=:xwidget"
                                (car errors)))))))

(ert-deftest agent-repl-test-frontend-the-missing-remedy-for-xwidget-carries-the-recipe ()
  "The text for a missing xwidget build names the rebuild and how to verify it."
  ;; Act
  (let ((text (agent-repl--frontend-missing-remedy :xwidget)))
    ;; Assert
    (should (string-match-p "no xwidget-webkit support" text))
    (should (string-search (agent-repl--xwidget-remedy) text))
    (should (string-match-p "featurep 'xwidget-internal" text))))

(ert-deftest agent-repl-test-frontend-the-missing-remedy-for-page-views-is-the-page-views-remedy ()
  "The text for missing page primitives is the one page view remedy."
  ;; Act / Assert
  (should (equal (agent-repl--frontend-missing-remedy :page-views)
                 agent-repl--page-views-remedy)))

(ert-deftest agent-repl-test-frontend-the-missing-remedy-refuses-an-unknown-capability ()
  "A capability the record never holds is an invariant violation."
  ;; Act / Assert
  (should-error (agent-repl--frontend-missing-remedy :vterm)))

(ert-deftest agent-repl-test-frontend-the-open-refusal-shows-the-startup-text-without-xwidget ()
  "The open's refusal and the startup's warning share one text."
  ;; Arrange
  (agent-repl-test-frontend--with-editor nil nil
    ;; Act
    (let ((err (should-error (agent-repl--frontend-require-xwidget) :type 'user-error)))
      ;; Assert
      (should (equal (cadr err) (agent-repl--frontend-missing-remedy :xwidget))))))

(ert-deftest agent-repl-test-frontend-the-open-refusal-shows-the-startup-text-without-page-views ()
  "The open's refusal and the startup's warning share one text."
  ;; Arrange
  (agent-repl-test-frontend--with-editor t nil
    (cl-letf (((symbol-function 'agent-repl--emit-error) #'ignore))
      ;; Act
      (let ((err (should-error (agent-repl--frontend-require-xwidget) :type 'user-error)))
        ;; Assert
        (should (equal (cadr err) (agent-repl--frontend-missing-remedy :page-views)))))))

(ert-deftest agent-repl-test-frontend-the-page-primitives-are-external-boundaries ()
  "Each page primitive wrapper is registered, so an unmocked call fails loudly."
  (dolist (fn '(agent-repl--frontend-attach-hidden
                agent-repl--frontend-webview-process-id
                agent-repl--frontend-widget-view-window))
    (should (memq fn agent-repl--external-boundary-functions))))

(ert-deftest agent-repl-test-frontend-a-slot-displays-the-xwidget-it-is-handed ()
  "A slot made for an xwidget displays it."
  ;; Act
  (let ((buf (agent-repl--frontend-make-slot-buffer " *slot-test*" 'xw-a)))
    (unwind-protect
        ;; Assert
        (with-current-buffer buf
          (should (equal (get-text-property (point-min) 'display) '(xwidget :xwidget xw-a))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-a-slot-moves-to-another-xwidget ()
  "A slot handed another xwidget displays it, and says it changed."
  (let ((buf (agent-repl--frontend-make-slot-buffer " *slot-test*" 'xw-a)))
    (unwind-protect
        (progn
          ;; Act
          (should (agent-repl--frontend-slot-display buf 'xw-b))
          ;; Assert
          (with-current-buffer buf
            (should (equal (get-text-property (point-min) 'display) '(xwidget :xwidget xw-b)))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-a-slot-handed-another-xwidget-fits-it-to-its-windows ()
  "A slot handed another xwidget fits it to every window showing the slot."
  ;; Arrange
  (let ((buf (agent-repl--frontend-make-slot-buffer " *slot-test*" 'xw-a))
        (fitted nil))
    (unwind-protect
        (cl-letf (((symbol-function 'get-buffer-window-list)
                   (lambda (b &rest _) (and (eq b buf) '(win-1 win-2))))
                  ((symbol-function 'agent-repl--frontend-fit-webview-to-window)
                   (lambda (w) (push w fitted))))
          ;; Act
          (agent-repl--frontend-slot-display buf 'xw-b)
          ;; Assert
          (should (equal (nreverse fitted) '(win-1 win-2))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-a-slot-handed-its-own-xwidget-fits-nothing ()
  "A slot already displaying the xwidget handed it resizes nothing."
  ;; Arrange
  (let ((buf (agent-repl--frontend-make-slot-buffer " *slot-test*" 'xw-a))
        (fitted nil))
    (unwind-protect
        (cl-letf (((symbol-function 'get-buffer-window-list)
                   (lambda (&rest _) '(win-1)))
                  ((symbol-function 'agent-repl--frontend-fit-webview-to-window)
                   (lambda (w) (push w fitted))))
          ;; Act
          (agent-repl--frontend-slot-display buf 'xw-a)
          ;; Assert
          (should-not fitted))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-a-slot-handed-its-own-xwidget-changes-nothing ()
  "A slot already displaying the xwidget handed it answers nil."
  (let ((buf (agent-repl--frontend-make-slot-buffer " *slot-test*" 'xw-a)))
    (unwind-protect
        ;; Act / Assert
        (should-not (agent-repl--frontend-slot-display buf 'xw-a))
      (kill-buffer buf))))

;;;; ---- open-panel ------------------------------------------------------------------

(ert-deftest agent-repl-test-frontend-open-panel-errors-without-xwidgets ()
  "open-panel refuses on an Emacs build without xwidget support.
The build feature is simulated absent: the test host's batch Emacs may
itself be an xwidget build (featurep reflects the BUILD, not the
session), so the no-support branch must be forced."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws1"))
              ((symbol-function 'featurep)
               (lambda (f &optional _sub) (not (eq f 'xwidget-internal)))))
      (should-not (agent-repl--frontend-xwidget-available-p))
      ;; Act / Assert
      (should-error (agent-repl-frontend-open-panel) :type 'user-error))))

(ert-deftest agent-repl-test-frontend-refused-open-panel-persists-no-frontend ()
  "A refused open leaves no durable frontend choice on the workspace.
Persisting ahead of the mount pinned a workspace to `gui' on a build
that can never show it — silently, and across restarts."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws1"))
              ((symbol-function 'featurep)
               (lambda (f &optional _sub) (not (eq f 'xwidget-internal)))))
      ;; Act
      (should-error (agent-repl-frontend-open-panel) :type 'user-error)
      ;; Assert
      (should (null (agent-repl--ws-get "ws1" :frontend)))
      (should (null (agent-repl--ws-get "ws1" :frontend-explicit))))))

(ert-deftest agent-repl-test-frontend-xwidget-available-requires-before-probe ()
  "The capability probe loads xwidget.el before the fboundp check.
The creator fn is not autoloaded, so probing first false-negatives on
every xwidget-capable build that has not loaded xwidget.el yet — the
exact failure seen live in the fresh instance."
  ;; Arrange — simulate an xwidget build where the fn appears only
  ;; after (require 'xwidget).
  (let ((required nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (f &optional _sub) (eq f 'xwidget-internal)))
              ((symbol-function 'require)
               (lambda (f &optional _file _noerror)
                 (when (eq f 'xwidget) (setq required t) f)))
              ((symbol-function 'fboundp)
               (lambda (sym)
                 (if (eq sym 'xwidget-webkit--create-new-session-buffer)
                     required
                   t))))
      ;; Act / Assert
      (should (agent-repl--frontend-xwidget-available-p))
      (should required))))

(ert-deftest agent-repl-test-frontend-open-panel-marks-the-choice-explicit ()
  "Asking for the web panel by name is a DELIBERATE frontend choice."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p)
               (lambda () t))
((symbol-function 'agent-repl--frontend-page-views-available-p)
 (lambda () t))
              ((symbol-function 'agent-repl--ws-current-name) (lambda () "ws1"))
              ((symbol-function 'agent-repl--gui-open) #'ignore))
      ;; Act
      (agent-repl-frontend-open-panel)
      ;; Assert
      (should (eq (agent-repl--ws-get "ws1" :frontend) 'gui))
      (should (agent-repl--ws-get "ws1" :frontend-explicit)))))

;;;; ---- gui boot (headless) ----------------------------------------------------------

(ert-deftest agent-repl-test-frontend-gui-boot-mounts-no-webview ()
  "The gui boot mounts nothing SYNCHRONOUSLY and touches no window.
A generated workspace is not the current one, so displaying its view
here would evict the caller's windows.  The page itself is now
pre-created, but only from the establishment continuation and only
without display (`agent-repl--frontend-precreate-webview')."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((displayed nil)
          (mounted nil))
      (cl-letf (((symbol-function 'agent-repl--frontend-ensure-session)
                 (lambda (_ws &optional _purpose) "s_42"))
                ((symbol-function 'agent-repl--frontend-ensure-webview-buffer)
                 (lambda (&rest _) (setq mounted t) 'fake-buffer))
                ((symbol-function 'agent-repl--frontend-display-webview)
                 (lambda (&rest _) (setq displayed t))))
        ;; Act
        (agent-repl--gui-boot "ws1" "/w" :bare-metal)
        ;; Assert
        (should-not mounted)
        (should-not displayed)))))

(ert-deftest agent-repl-test-frontend-gui-boot-refuses-an-undeclared-env ()
  "The gui boot refuses a workspace whose env the gui does not declare.
`:bare-metal' is the gui's only declared environment, so any other value
must be rejected before the daemon is ever contacted."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :active-env :container)
    (cl-letf (((symbol-function 'agent-repl--frontend-ensure-session)
               (lambda (&rest _) (error "must not reach the daemon"))))
      ;; Act / Assert
      (should-error (agent-repl--gui-boot "ws1" "/w" :container) :type 'user-error))))

(ert-deftest agent-repl-test-frontend-gui-declares-bare-metal-only ()
  "The registered gui frontend declares :bare-metal as its only environment."
  ;; Act / Assert
  (should (equal (agent-repl-frontend-supported-envs (agent-repl-frontend-get 'gui))
                 '(:bare-metal))))

(ert-deftest agent-repl-test-frontend-gui-registers-a-boot-capability ()
  "The gui frontend registers its headless boot capability."
  ;; Act / Assert
  (should (eq (agent-repl-frontend-boot-fn (agent-repl-frontend-get 'gui))
              'agent-repl--gui-boot)))

;;;; ---- close-panel ------------------------------------------------------------------

(defmacro agent-repl-test-frontend--closing-panel (answer &rest body)
  "Run BODY with ws1 current, holding live webview `buf', the daemon answering ANSWER.
ANSWER is `reported' or `refused'.  `events' collects (report WS) and
(drop WS), oldest first."
  (declare (indent 1))
  `(agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
     (let ((buf (generate-new-buffer "*fake-webview*"))
           (events nil))
       (agent-repl--ws-put "ws1" :frontend-buffer buf)
       (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws1"))
                 ((symbol-function 'agent-repl--frontend-owned-widget) (lambda (_buf) nil))
                 ((symbol-function 'agent-repl-host-report-page-unloading)
                  (agent-repl-test--page-unloading-reporter
                   (lambda () ,answer)
                   (lambda (ws) (setq events (append events (list (list 'report ws)))))
                   (lambda (held) (error "close-panel's report was held: %S" held))))
                 ((symbol-function 'agent-repl-webhost-remove)
                  (lambda (ws) (setq events (append events (list (list 'drop ws)))))))
         (unwind-protect (progn ,@body)
           (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest agent-repl-test-frontend-close-panel-reports-the-page-detached ()
  "A closed panel's dropped page is reported unloaded as detached."
  (agent-repl-test-frontend--closing-panel 'reported
    (let ((unloads nil))
      (cl-letf (((symbol-function 'agent-repl-page-report-unloaded)
                 (lambda (ws why) (push (list ws why) unloads))))
        ;; Act
        (agent-repl-frontend-close-panel)
        ;; Assert
        (should (equal unloads '(("ws1" detached))))))))

(ert-deftest agent-repl-test-frontend-releasing-a-workspace-reports-its-page-released ()
  "A workspace released from the editor reports its held page unloaded as released."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((unloads nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-remove) (lambda (_ws &optional _u) t))
                ((symbol-function 'agent-repl-page-report-unloaded)
                 (lambda (ws why) (push (list ws why) unloads))))
        ;; Act
        (agent-repl--frontend-release-workspace-webview "ws1")
        ;; Assert
        (should (equal unloads '(("ws1" released))))))))

(ert-deftest agent-repl-test-frontend-releasing-a-workspace-with-no-page-reports-nothing ()
  "A workspace released with no page held reports no unload."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((unloads nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-remove) (lambda (_ws &optional _u) nil))
                ((symbol-function 'agent-repl-page-report-unloaded)
                 (lambda (ws why) (push (list ws why) unloads))))
        ;; Act
        (agent-repl--frontend-release-workspace-webview "ws1")
        ;; Assert
        (should-not unloads)))))

(ert-deftest agent-repl-test-frontend-close-panel-kills-and-clears ()
  "close-panel kills the webview and clears its plist key."
  (agent-repl-test-frontend--closing-panel 'reported
    ;; Act
    (agent-repl-frontend-close-panel)
    ;; Assert
    (should-not (buffer-live-p buf))
    (should (null (agent-repl--ws-get "ws1" :frontend-buffer)))))

(ert-deftest agent-repl-test-frontend-close-panel-tells-the-daemon-first ()
  "close-panel reports the page unloading before it drops the page."
  (agent-repl-test-frontend--closing-panel 'reported
    ;; Act
    (agent-repl-frontend-close-panel)
    ;; Assert
    (should (equal events '((report "ws1") (drop "ws1"))))))

(ert-deftest agent-repl-test-frontend-close-panel-whose-report-did-not-land-keeps-the-webview ()
  "A report the daemon did not take keeps the webview, and records why."
  (agent-repl-test-frontend--closing-panel 'refused
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-frontend-close-panel)
        ;; Assert
        (should (equal (list (buffer-live-p buf) (eq (agent-repl--ws-get "ws1" :frontend-buffer) buf) events)
                       '(t t ((report "ws1")))))
        (should (seq-some (lambda (text) (string-search "elisp.frontend.close-panel-kept ws=ws1 why=not-reported" text))
                          logged))))))

(ert-deftest agent-repl-test-frontend-detach-webview-kills-and-clears ()
  "Detaching a webview both kills the buffer and clears the plist key.
Either half alone is a bug: a stale key hands a dead buffer to the next
mount, a cleared key over a live buffer leaks the WKWebView."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (agent-repl--ws-put "ws1" :frontend-buffer buf)
      (cl-letf (((symbol-function 'agent-repl--frontend-owned-widget) (lambda (_buf) nil)))
        ;; Act
        (agent-repl--frontend-detach-webview "ws1" buf))
      ;; Assert
      (should-not (buffer-live-p buf))
      (should (null (agent-repl--ws-get "ws1" :frontend-buffer))))))

(ert-deftest agent-repl-test-frontend-kill-webview-suppresses-query-prompt ()
  "Webview kills bypass kill-buffer query functions.
The xwidget query fn raises a blocking yes-or-no prompt, which would
deadlock the non-interactive kill hook."
  ;; Arrange — a query fn that refuses every kill.
  (let ((buf (generate-new-buffer "*fake-webview*"))
        (kill-buffer-query-functions (list (lambda () nil))))
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--frontend-owned-widget) (lambda (_buf) nil)))
      (agent-repl--frontend-kill-webview buf))
    ;; Assert — killed despite the refusing query fn.
    (should-not (buffer-live-p buf))))

(ert-deftest agent-repl-test-frontend-gui-running-p-holds-for-a-mounted-webview ()
  "A workspace holding a live webview reads as running, so the toggle SHOWS it."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "ws1" :frontend-buffer buf)
            ;; Act / Assert
            (should (agent-repl--gui-running-p "ws1")))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-gui-running-p-holds-for-a-hidden-webview ()
  "The plain close hides the panels and keeps the buffer, so the ws still runs.
This is the branch `SPC o c' toggles on: a second press must SHOW the page
back rather than mount a second one."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "ws1" :frontend-buffer buf)
            (delete-other-windows)
            ;; Act — no window shows it, the buffer is alive.
            ;; Assert
            (should-not (get-buffer-window buf))
            (should (agent-repl--gui-running-p "ws1")))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-gui-running-p-fails-without-a-webview ()
  "A workspace that was never opened has nothing to show, so the toggle OPENS."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    ;; Act / Assert
    (should-not (agent-repl--gui-running-p "ws1"))))

(ert-deftest agent-repl-test-frontend-gui-running-p-fails-for-a-killed-webview ()
  "A webview that died leaves a dead buffer, and a dead buffer is not a page."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (agent-repl--ws-put "ws1" :frontend-buffer buf)
      (kill-buffer buf)
      ;; Act / Assert
      (should-not (agent-repl--gui-running-p "ws1")))))

(ert-deftest agent-repl-test-frontend-gui-running-p-answers-a-boolean ()
  "The capability answers t or nil, never the buffer it looked at.
The registry's callers treat the answer as a predicate, and leaking the
buffer would make a truthy answer carry state no caller may rely on."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "ws1" :frontend-buffer buf)
            ;; Act / Assert
            (should (eq (agent-repl--gui-running-p "ws1") t)))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-gui-registry-running-p-fn-is-defined ()
  "The gui registration's `:running-p-fn' names a function that EXISTS.
A registry slot pointing at a void symbol is a defect no unit test of the
function itself can catch: the toggle finds it only when a user presses
`SPC o c' on a workspace whose panels are hidden."
  ;; Act / Assert
  (should (fboundp (agent-repl-frontend-running-p-fn
                    (agent-repl-frontend-get 'gui)))))

(ert-deftest agent-repl-test-frontend-gui-registry-every-capability-is-defined ()
  "EVERY function-valued slot of the gui registration names a live function.
The registry is the one place a capability can name a symbol nothing
defines and no compiler complains: a `declare-function' satisfies the byte
compiler, and the void function surfaces only when a user reaches that
capability.  Deleting a source file (frontend-client.el) left three slots
in exactly that state, so this walks the struct rather than naming slots
one by one — a capability added later is covered the day it is added."
  ;; Arrange
  (let ((fe (agent-repl-frontend-get 'gui))
        (undefined nil))
    ;; Act
    (dolist (slot (cdr (cl-struct-slot-info 'agent-repl-frontend)))
      (let* ((name (car slot))
             (value (cl-struct-slot-value 'agent-repl-frontend name fe)))
        (when (and (string-suffix-p "-fn" (symbol-name name))
                   value
                   (not (functionp value)))
          (push name undefined))))
    ;; Assert
    (should (equal undefined nil))))

(ert-deftest agent-repl-test-frontend-gui-registry-declares-no-cancel-detached ()
  "The gui cannot stop detached work, and leaves the capability UNSET.
Stopping detached work is the `Interrupt' verb's `all_agents' target, and
`Interrupt' is a feed verb the webapp footer owns; Emacs calls no
interrupt rpc.  An unset slot makes the dispatch warn loudly instead of
sending something that could not reach the work."
  ;; Act / Assert
  (should-not (agent-repl-frontend-cancel-detached-fn
               (agent-repl-frontend-get 'gui))))

(ert-deftest agent-repl-test-frontend-gui-registry-declares-no-adopt-session ()
  "The gui cannot adopt a named vendor session, and leaves the slot UNSET.
No post-overhaul verb binds a workspace to a session uuid a client names:
the daemon owns session identity and resumes a workspace's own
conversation from its own record."
  ;; Act / Assert
  (should-not (agent-repl-frontend-adopt-session-fn
               (agent-repl-frontend-get 'gui))))

(ert-deftest agent-repl-test-frontend-gui-durable-session-id-is-the-vendor-id ()
  "The durable id is the vendor conversation's, read off the host stream."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl-host-vendor-session-id)
             (lambda (ws) (and (equal ws "ws1") "sess-uuid-1"))))
    ;; Act / Assert
    (should (equal (agent-repl--gui-durable-session-id "ws1") "sess-uuid-1"))))

(ert-deftest agent-repl-test-frontend-gui-durable-session-id-is-nil-without-a-conversation ()
  "No vendor conversation durably identifies nothing, which is an answer."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl-host-vendor-session-id)
             (lambda (_ws) nil)))
    ;; Act / Assert
    (should-not (agent-repl--gui-durable-session-id "ws1"))))

(ert-deftest agent-repl-test-frontend-display-shows-the-sidebar-beside-the-panels ()
  "Mounting the panels shows the sidebar."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview-sb*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--panels-visible-p) (lambda () nil))
                    ((symbol-function 'agent-repl-window--harden) (lambda (&rest _) nil))
                    ((symbol-function 'agent-repl--ensure-input-buffer)
                     (lambda (_ws) (get-buffer-create "*sb-input*"))))
            ;; Act
            (agent-repl--frontend-display-webview "ws1" buf)
            ;; Assert
            (should (equal agent-repl-test--frontend-sidebar-shown '(shown))))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer "*sb-input*")))))

(ert-deftest agent-repl-test-frontend-gui-hide-hides-the-sidebar ()
  "Closing the current workspace's panels takes the sidebar off too."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((hidden 0))
      (cl-letf (((symbol-function 'agent-repl--current-ws-p) (lambda (_ws) t))
                ((symbol-function 'agent-repl--restore-fullscreen-config) (lambda (_ws) t))
                ((symbol-function 'agent-repl-sidebar-view-hide) (lambda () (cl-incf hidden))))
        ;; Act
        (agent-repl--gui-hide "ws1")
        ;; Assert
        (should (= hidden 1))))))

(ert-deftest agent-repl-test-frontend-gui-hide-of-a-background-workspace-keeps-the-sidebar ()
  "A background workspace's close leaves the frame, and its sidebar, alone."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((hidden 0))
      (cl-letf (((symbol-function 'agent-repl--current-ws-p) (lambda (_ws) nil))
                ((symbol-function 'agent-repl-sidebar-view-hide) (lambda () (cl-incf hidden))))
        ;; Act
        (agent-repl--gui-hide "ws1")
        ;; Assert
        (should (= hidden 0))))))

(ert-deftest agent-repl-test-frontend-gui-hide-restores-saved-layout ()
  "gui hide restores the pre-panel layout when one was saved.
Restoring is what removes BOTH gui windows, since the input window
cannot be deleted once it is the sole survivor.  Only fires for the
workspace currently on the frame, so the ws is stubbed active."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((restored nil)
          (closed nil))
      (cl-letf (((symbol-function 'agent-repl--current-ws-p)
                 (lambda (_ws) t))
                ((symbol-function 'agent-repl--restore-fullscreen-config)
                 (lambda (_ws) (setq restored t) t))
                ((symbol-function 'agent-repl--close-buffer-windows)
                 (lambda (&rest _) (setq closed t))))
        ;; Act
        (agent-repl--gui-hide "ws1")
        ;; Assert — restore path taken, no per-window closing.
        (should restored)
        (should-not closed)))))

(ert-deftest agent-repl-test-frontend-gui-hide-falls-back-to-window-close ()
  "Without a saved layout, gui hide closes the windows individually,
resolving the input buffer by name when the plist key is stale nil.
Only fires for the workspace on the frame, so the ws is stubbed active."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((named (get-buffer-create "*agent-panel-input-ws1*"))
          (closed nil))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--current-ws-p)
                     (lambda (_ws) t))
                    ((symbol-function 'agent-repl--restore-fullscreen-config)
                     (lambda (_ws) nil))
                    ((symbol-function 'agent-repl--close-buffer-windows)
                     (lambda (&rest bufs) (setq closed bufs))))
            ;; Act — :input-buffer is nil; the named buffer must resolve.
            (agent-repl--gui-hide "ws1")
            ;; Assert
            (should (memq named closed)))
        (kill-buffer named)))))

(ert-deftest agent-repl-test-frontend-gui-hide-leaves-frame-alone-when-ws-not-current ()
  "gui hide never restores the layout of a NON-current workspace.
A background merge tearing down a DIFFERENT workspace routes through
`agent-repl--gui-kill' -> `agent-repl--gui-hide'.  Restoring that
workspace's saved config (a frame-global `set-window-configuration')
would clobber the visible workspace's windows, so the frame must be
left untouched — neither restore nor per-window close fires."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((restored nil)
          (closed nil))
      (cl-letf (((symbol-function 'agent-repl--current-ws-p)
                 (lambda (_ws) nil))
                ((symbol-function 'agent-repl--restore-fullscreen-config)
                 (lambda (_ws) (setq restored t) t))
                ((symbol-function 'agent-repl--close-buffer-windows)
                 (lambda (&rest _) (setq closed t))))
        ;; Act
        (agent-repl--gui-hide "ws1")
        ;; Assert — neither frame-global window op ran.
        (should-not restored)
        (should-not closed)))))

(ert-deftest agent-repl-test-frontend-gui-hide-drops-stale-layout-when-ws-not-current ()
  "Tearing down a non-current workspace drops its now-moot saved layout.
Leaving `:fullscreen-config' set would let a later reopen of the
workspace restore a stale configuration, so the plist key is cleared."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w"
                                             :fullscreen-config (fake-config))
    (cl-letf (((symbol-function 'agent-repl--current-ws-p)
               (lambda (_ws) nil)))
      ;; Act
      (agent-repl--gui-hide "ws1")
      ;; Assert
      (should (null (agent-repl--ws-get "ws1" :fullscreen-config))))))

(ert-deftest agent-repl-test-frontend-display-saves-layout-once ()
  "The display path saves :fullscreen-config only on a genuine open.
The workspace carries its panel buffers on the plist exactly as
production does — `--frontend-ensure-webview' records `:frontend-buffer'
before the display and `--ensure-input-buffer' records `:input-buffer'
on the way in — because that is how the re-show is RECOGNIZED as one:
the mount is a re-show when the frame holds nothing but this
workspace's own panels (`agent-repl--panels-cover-frame-p')."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                     (lambda () nil))
                    ((symbol-function 'agent-repl--ensure-input-buffer)
                     (lambda (ws)
                       (let ((input (get-buffer-create "*layout-input*")))
                         (agent-repl--ws-put ws :input-buffer input)
                         input)))
                    ((symbol-function 'agent-repl-window--harden)
                     (lambda (&rest _) nil)))
            (agent-repl--ws-put "ws1" :frontend-buffer buf)
            ;; Act
            (agent-repl--frontend-display-webview "ws1" buf)
            (let ((saved (agent-repl--ws-get "ws1" :fullscreen-config)))
              ;; Assert — saved on first display, not clobbered on re-show.
              (should saved)
              (agent-repl--frontend-display-webview "ws1" buf)
              (should (eq (agent-repl--ws-get "ws1" :fullscreen-config) saved))))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer "*layout-input*")))))

(ert-deftest agent-repl-test-frontend-display-replaces-a-stale-layout ()
  "A remount over a dead mount saves the USER's layout, not the landing's.
`delete-other-windows' from the composer takes the webview window and
leaves the delete-protected composer alone, so the landing-era
`:fullscreen-config' outlives the mount it belongs to.  The next
display must therefore record the layout it is ACTUALLY covering — the
user's own work windows — so the close that follows restores those and
not the landing."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((view-buf    (generate-new-buffer "*fake-webview*"))
          (landing-buf (get-buffer-create "*stale-landing*"))
          (work-buf    (get-buffer-create "*stale-user-work*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--panels-visible-p)
                     (lambda () nil))
                    ((symbol-function 'agent-repl--ensure-input-buffer)
                     (lambda (_ws) (get-buffer-create "*stale-input*")))
                    ((symbol-function 'agent-repl-window--harden)
                     (lambda (&rest _) nil)))
            (agent-repl--ws-put "ws1" :frontend-buffer view-buf)
            ;; The landing the panels first went up over.
            (delete-other-windows)
            (set-window-buffer (selected-window) landing-buf)
            (agent-repl--ws-put "ws1" :fullscreen-config
                                (current-window-configuration))
            ;; The frame the user has since built for themselves; the
            ;; webview holds no window, exactly as the sweep left it.
            (set-window-buffer (selected-window) work-buf)
            (should-not (get-buffer-window view-buf))
            ;; Act
            (agent-repl--frontend-display-webview "ws1" view-buf)
            ;; Assert — restoring what was saved brings the user's
            ;; window back, and the landing does not return.
            (set-window-configuration (agent-repl--ws-get "ws1" :fullscreen-config))
            (should (get-buffer-window work-buf))
            (should-not (get-buffer-window landing-buf)))
        (delete-other-windows)
        (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
              (list view-buf landing-buf work-buf (get-buffer "*stale-input*")))))))

(ert-deftest agent-repl-test-frontend-gui-kill-tears-down-layout-first ()
  "gui kill hides the webview/input windows BEFORE releasing the webview.
The registry's `:restart-fn' composes this kill immediately followed by
`agent-repl--gui-open'; a leftover dedicated input window aborts that
reopen mid-initialize (the \"webview buffer is null/dead\" cascade)."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((order nil))
      (cl-letf (((symbol-function 'agent-repl--gui-hide)
                 (lambda (_ws) (push 'hide order)))
                ((symbol-function 'agent-repl--frontend-release-workspace-webview)
                 (lambda (_ws) (push 'release-webview order))))
        ;; Act
        (agent-repl--gui-kill "ws1")
        ;; Assert — layout teardown precedes the release.
        (should (equal (nreverse order) '(hide release-webview)))
        (should (null (agent-repl--ws-get "ws1" :frontend-buffer)))))))

(ert-deftest agent-repl-test-frontend-gui-kill-leaves-the-daemon-session-alone ()
  "Closing a panel is not discarding the conversation.
A teardown that ended the session would stamp its record with a death
reason `resume-resolve' reads as the user discarding the conversation,
which is not what closing a panel says.  The daemon locates a session by
cwd, so a reopened workspace reattaches to the same record."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((commands nil))
      (cl-letf (((symbol-function 'agent-repl--gui-hide) #'ignore)
                ((symbol-function 'agent-repl--frontend-release-workspace-webview) #'ignore)
                ((symbol-function 'agent-repl--uds-send-command)
                 (lambda (field &rest _) (push field commands) "req")))
        ;; Act
        (agent-repl--gui-kill "ws1")
        ;; Assert
        (should (null commands))))))

(ert-deftest agent-repl-test-frontend-webview-killed-on-ws-kill ()
  "The kill hook kills the webview so the WKWebView never outlives the ws."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (agent-repl--ws-put "ws1" :frontend-buffer buf)
      ;; Act — simulate the pre-tombstone hook dispatch.
      (cl-letf (((symbol-function 'agent-repl--frontend-owned-widget) (lambda (_buf) nil)))
        (agent-repl--frontend-release-workspace-webview "ws1"))
      ;; Assert
      (should-not (buffer-live-p buf)))))

(ert-deftest agent-repl-test-frontend-webview-release-registered-on-ws-del-hook ()
  "The webview release fn is registered on the pre-tombstone hook."
  ;; Assert
  (should (memq #'agent-repl--frontend-release-workspace-webview
                agent-repl-ws-del-hook)))

(ert-deftest agent-repl-test-frontend-close-panel-errors-without-webview ()
  "close-panel on a workspace with no webview raises a user-error."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws1")))
      ;; Act / Assert
      (should-error (agent-repl-frontend-close-panel) :type 'user-error))))


;;;; ---- The webview URL -------------------------------------------------

(defmacro agent-repl-test-frontend--with-ref (ref address &rest body)
  "Run BODY with WS's ref answered by REF and its connection at ADDRESS.
A REAL connection object rather than a stubbed accessor: cl-defstruct
accessors are inlined into their callers at load time, so stubbing the
accessor would not reach the code under test."
  (declare (indent 2))
  `(let ((conn (agent-repl-connect-connection-create :address ,address))
         (process-environment
          (append '("AGENT_REPL_LOG_LEVEL" "AGENT_REPL_LOG_LEVEL_UNTIL")
                  process-environment)))
     (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) ,ref))
               ((symbol-function 'agent-repl-host-conn) (lambda (_ws) conn))
               ((symbol-function 'agent-repl-editor-instance) (lambda () "emacs-1-2.5")))
       ,@body)))

(ert-deftest agent-repl-test-frontend-url-is-the-daemon-address-and-the-ref ()
  "The URL is the owning daemon's address plus the ref's id and dir."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w/one") "127.0.0.1:7777"
      ;; Act / Assert
      (should (equal (agent-repl-frontend-webview-url "alpha")
                     "http://ws-ws-1.localhost:7777/?workspace=ws-1&dir=%2Fw%2Fone&editor=emacs-1-2.5&log_level=info")))))

(ert-deftest agent-repl-test-frontend-url-names-this-emacs-hexified ()
  "The page is told which Emacs holds it, encoded, so it can name that editor
on its own stream."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:1"
      (cl-letf (((symbol-function 'agent-repl-editor-instance) (lambda () "emacs 1/2")))
        ;; Act / Assert
        (should (string-match-p "&editor=emacs%201%2F2&"
                                (agent-repl-frontend-webview-url "alpha")))))))

(ert-deftest agent-repl-test-frontend-url-hexifies-the-id ()
  "An opaque id is echoed verbatim, URL-encoded — never parsed or rebuilt."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "a b/c" :dir "/w") "127.0.0.1:1"
      ;; Act / Assert
      (should (string-match-p "workspace=a%20b%2Fc"
                              (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-url-hexifies-the-dir ()
  "The dir rides along encoded, for display and for opening files."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w/my ws") "127.0.0.1:1"
      ;; Act / Assert
      (should (string-match-p "dir=%2Fw%2Fmy%20ws"
                              (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-url-carries-no-composer-flag ()
  "The webapp runs composer-less unless `&composer=1', which is dev only."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:1"
      ;; Act / Assert
      (should-not (string-match-p "composer"
                                  (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-url-carries-the-configured-log-level ()
  "The page receives the daemon process's effective logging threshold."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:1"
      ;; Re-introduce the test's configured value after the helper removes
      ;; ambient host configuration for every ordinary URL case.
      (let ((process-environment
             (append '("AGENT_REPL_LOG_LEVEL=debug" "AGENT_REPL_LOG_LEVEL_UNTIL=1000300")
                     process-environment))
            (agent-repl--log-level-clock (lambda () 1000000)))
        ;; Act / Assert
        (should (string-match-p "log_level=debug&log_level_until=1000300\\'"
                                (agent-repl-frontend-webview-url "alpha")))))))

(ert-deftest agent-repl-test-frontend-url-carries-info-for-a-level-without-a-window ()
  "A debug level with no window is a leftover: the page boots at info."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:1"
      (let ((process-environment
             (cons "AGENT_REPL_LOG_LEVEL=debug" process-environment)))
        ;; Act / Assert
        (should (string-match-p "log_level=info\\'"
                                (agent-repl-frontend-webview-url "alpha")))))))

(ert-deftest agent-repl-test-frontend-url-refuses-a-malformed-log-level-window ()
  "A window nobody can read aborts before a webview can hide the defect."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:1"
      (let ((process-environment
             (append '("AGENT_REPL_LOG_LEVEL=debug" "AGENT_REPL_LOG_LEVEL_UNTIL=soon")
                     process-environment)))
        ;; Act / Assert
        (should-error (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-url-refuses-an-invalid-log-level ()
  "A misspelled threshold aborts before a webview can hide the defect."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:1"
      (let ((process-environment
             (cons "AGENT_REPL_LOG_LEVEL=trace" process-environment)))
      ;; Act / Assert
        (should-error (agent-repl-frontend-webview-url "alpha"))))))

(ert-deftest agent-repl-test-frontend-url-refuses-a-workspace-with-no-ref ()
  "A URL invented without a ref would address the wrong workspace."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil))
              ((symbol-function 'agent-repl-host-conn) (lambda (_ws) 'conn)))
      ;; Act / Assert
      (should-error (agent-repl-frontend-webview-url "alpha")))))

(ert-deftest agent-repl-test-frontend-url-refuses-a-workspace-with-no-connection ()
  "During a handover a workspace's page must load from the daemon that owns it."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl-host-ref)
               (lambda (_ws) '(:id "ws-1" :dir "/w")))
              ((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil)))
      ;; Act / Assert
      (should-error (agent-repl-frontend-webview-url "alpha")))))

(ert-deftest agent-repl-test-frontend-url-of-a-detached-workspace-names-the-live-daemon ()
  "A detached workspace\='s page loads from the live daemon its walk re-attaches to.
2026-11-03: every switch to a detached workspace recorded `no connection'
and loaded no page."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal))
          (live (agent-repl-connect-connection-create :address "127.0.0.1:50074"))
          (process-environment
           (append '("AGENT_REPL_LOG_LEVEL" "AGENT_REPL_LOG_LEVEL_UNTIL") process-environment)))
      (agent-repl-host--put "alpha" :detached t)
      (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) '(:id "ws-1" :dir "/w")))
                ((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
                ((symbol-function 'agent-repl-link-live) (lambda () live))
                ((symbol-function 'agent-repl-editor-instance) (lambda () "emacs-1-2.5")))
        ;; Act / Assert
        (should (equal (agent-repl-frontend-webview-url "alpha")
                       "http://ws-ws-1.localhost:50074/?workspace=ws-1&dir=%2Fw&editor=emacs-1-2.5&log_level=info"))))))

;;;; ---- Reloading the webview -------------------------------------------

(ert-deftest agent-repl-test-frontend-reload-asks-the-host-to-reload-the-page ()
  "A reload loads the workspace's page again in the host."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil)
          (buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "alpha" :frontend-buffer buf)
            (cl-letf (((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) t))
                      ((symbol-function 'agent-repl-webhost-reload-page)
                       (lambda (ws) (setq reloaded ws) "ws-1")))
              ;; Act
              (agent-repl-frontend-reload-webview "alpha")
              ;; Assert
              (should (equal reloaded "alpha"))))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-reload-of-an-unloaded-page-loads-nothing ()
  "A slot standing with no page is not loaded by a reload: a handover re-points every slot."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil)
          (buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "alpha" :frontend-buffer buf)
            (cl-letf (((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) nil))
                      ((symbol-function 'agent-repl-webhost-reload-page)
                       (lambda (ws) (setq reloaded ws) "ws-1")))
              ;; Act
              (let ((answer (agent-repl-frontend-reload-webview "alpha")))
                ;; Assert
                (should-not answer)
                (should-not reloaded))))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-reload-without-a-slot-reloads-nothing ()
  "A workspace with no page has nothing to reload."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-reload-page)
                 (lambda (ws) (setq reloaded ws))))
        ;; Act
        (agent-repl-frontend-reload-webview "alpha")
        ;; Assert
        (should (null reloaded))))))

(ert-deftest agent-repl-test-frontend-reload-webapp-reloads-the-host-onto-the-build ()
  "A deploy's push reloads the one host onto the build it names."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-reload-onto)
                 (lambda (build) (setq reloaded build)))
                ((symbol-function 'agent-repl-frontend-reload-webview)
                 (lambda (ws) (error "Reloaded the page of %s" ws))))
        ;; Act
        (agent-repl-frontend-reload-webapp "alpha" "Web2")
        ;; Assert
        (should (equal reloaded "Web2"))))))

(ert-deftest agent-repl-test-frontend-reload-webapp-without-a-build-reloads-the-page ()
  "A push naming no build (a restart's) reloads that workspace's page alone."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-reload-onto)
                 (lambda (&rest _) (error "Reloaded the host")))
                ((symbol-function 'agent-repl-frontend-reload-webview)
                 (lambda (ws) (setq reloaded ws))))
        ;; Act
        (agent-repl-frontend-reload-webapp "alpha" nil)
        ;; Assert
        (should (equal reloaded "alpha"))))))

(ert-deftest agent-repl-test-frontend-reload-does-not-remount-the-buffer ()
  "The webview is bound to its buffer for life: the widget is navigated."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "alpha" :frontend-buffer buf)
            (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w") "127.0.0.1:9"
              ;; THE PAGE IS HELD, in a view at its URL: only a held page is
              ;; reloaded, and one at its URL is reloaded in its own view.
              (let ((url (agent-repl-frontend-webview-url "alpha")))
                (puthash "ws-1" (list :url url :why 'shown) agent-repl--webhost-pages)
                (puthash "ws-1" (agent-repl-webhost--view-create :id "ws-1" :url url :buffer buf)
                         agent-repl--webhost-views))
              (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget)
                         (lambda (_buf) 'widget))
                        ((symbol-function 'agent-repl--frontend-owned-widget)
                         (lambda (_buf) nil))
                        ((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                         #'ignore))
                ;; Act
                (agent-repl-frontend-reload-webview "alpha")
                ;; Assert
                (should (eq (agent-repl--ws-get "alpha" :frontend-buffer) buf)))))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-reload-without-a-webview-is-a-noop ()
  "A workspace with no page has nothing to reload."
  ;; Arrange
  (agent-repl-test--with-clean-state
    ;; Act / Assert
    (should (null (agent-repl-frontend-reload-webview "alpha")))))

;;;; ---- Following a directory move ---------------------------------------

(ert-deftest agent-repl-test-frontend-dir-move-re-points-a-held-page-with-no-slot ()
  "A moved workspace's held page is re-pointed even when no slot shows it."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) t))
                ((symbol-function 'agent-repl-webhost-reload-page)
                 (lambda (ws) (setq reloaded ws) "ws-1")))
        ;; Act
        (let ((answer (agent-repl-frontend-follow-dir-move "alpha")))
          ;; Assert
          (should (equal answer "ws-1"))
          (should (equal reloaded "alpha")))))))

(ert-deftest agent-repl-test-frontend-dir-move-of-an-unheld-page-loads-nothing ()
  "A moved workspace with no held page has nothing to re-point."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((reloaded nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) nil))
                ((symbol-function 'agent-repl-webhost-reload-page)
                 (lambda (ws) (setq reloaded ws) "ws-1")))
        ;; Act
        (let ((answer (agent-repl-frontend-follow-dir-move "alpha")))
          ;; Assert
          (should-not answer)
          (should-not reloaded))))))

(ert-deftest agent-repl-test-frontend-dir-move-points-a-deferred-page-at-the-new-dir ()
  "A held page with no view takes the URL naming the directory the ref moved to."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (agent-repl-test-frontend--with-ref '(:id "ws-1" :dir "/w/new") "127.0.0.1:9"
      (puthash "ws-1" (list :url "http://ws-ws-1.localhost:9/?workspace=ws-1&dir=%2Fw%2Fold"
                            :why 'shown :deferred t)
               agent-repl--webhost-pages)
      ;; Act
      (agent-repl-frontend-follow-dir-move "alpha")
      ;; Assert
      (should (equal (plist-get (gethash "ws-1" agent-repl--webhost-pages) :url)
                     (agent-repl-frontend-webview-url "alpha")))
      (should (string-match-p "dir=%2Fw%2Fnew"
                              (plist-get (gethash "ws-1" agent-repl--webhost-pages) :url))))))

;;;; ---- Pre-creation eligibility ----------------------------------------

(ert-deftest agent-repl-test-frontend-precreate-refuses-a-workspace-with-no-ref ()
  "No ref means no URL to mount at, and a guessed one is not an option."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl--ws-gui-frontend-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      ;; Act / Assert
      (should (eq (agent-repl--frontend-precreate-refusal "alpha") :no-ref)))))

(ert-deftest agent-repl-test-frontend-precreate-refuses-an-already-mounted-workspace ()
  "Pre-creation is idempotent: every driver may call it freely."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((buf (generate-new-buffer "*fake-webview*")))
      (unwind-protect
          (progn
            (agent-repl--ws-put "alpha" :frontend-buffer buf)
            (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) t))
                      ((symbol-function 'agent-repl--ws-gui-frontend-p) (lambda (_ws) t))
                      ((symbol-function 'agent-repl-host-ref)
                       (lambda (_ws) '(:id "ws-1" :dir "/w"))))
              ;; Act / Assert
              (should (eq (agent-repl--frontend-precreate-refusal "alpha")
                          :already-mounted))))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-frontend-precreate-accepts-the-backlogged-workspace-looked-at ()
  "A hidden workspace the user stands on is owed its page like any other."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl--ws-gui-frontend-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl-host-ref)
               (lambda (_ws) '(:id "ws-1" :dir "/w")))
              ((symbol-function 'agent-repl-open-tabs-backlogged-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl--ws-current-name) (lambda () "alpha"))
              ((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () t))
              ((symbol-function 'agent-repl--frontend-page-views-available-p) (lambda () t)))
      ;; Act / Assert
      (should-not (agent-repl--frontend-precreate-refusal "alpha")))))

(ert-deftest agent-repl-test-frontend-precreate-leaves-an-unloaded-pages-slot-alone ()
  "An unloaded page keeps its slot, so pre-creation finds it already mounted.
Only the page went (page-unload.el); its return is the slot's showing."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((slot (get-buffer-create " *agent-frontend-alpha-slot*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) t))
                    ((symbol-function 'agent-repl--ws-gui-frontend-p) (lambda (_ws) t))
                    ((symbol-function 'agent-repl-host-ref)
                     (lambda (_ws) '(:id "ws-1" :dir "/w")))
                    ((symbol-function 'agent-repl-open-tabs-backlogged-p) (lambda (_ws) nil)))
            (agent-repl--ws-put "alpha" :frontend-buffer slot)
            ;; Act / Assert
            (should (eq (agent-repl--frontend-precreate-refusal "alpha") :already-mounted)))
        (kill-buffer slot)))))

(ert-deftest agent-repl-test-frontend-precreate-refuses-a-dead-workspace ()
  "A workspace that is gone gets no page."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) nil)))
      ;; Act / Assert
      (should (eq (agent-repl--frontend-precreate-refusal "alpha") :not-live)))))

(ert-deftest agent-repl-test-frontend-precreate-accepts-an-eligible-workspace ()
  "A live gui workspace with a ref and no page is owed one."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl--ws-live-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl--ws-gui-frontend-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl-host-ref)
               (lambda (_ws) '(:id "ws-1" :dir "/w")))
              ((symbol-function 'agent-repl--frontend-xwidget-available-p)
               (lambda () t))
              ((symbol-function 'agent-repl--frontend-page-views-available-p)
               (lambda () t)))
      ;; Act / Assert
      (should (null (agent-repl--frontend-precreate-refusal "alpha"))))))

(ert-deftest agent-repl-test-frontend-precreate-mounts-without-waiting ()
  "There is no session to establish first: the mount waits on nothing."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((mounted nil))
      (cl-letf (((symbol-function 'agent-repl--frontend-precreate-refusal)
                 (lambda (_ws) nil))
                ((symbol-function 'agent-repl--frontend-precreate-mount)
                 (lambda (ws) (setq mounted ws))))
        ;; Act
        (should (eq (agent-repl--frontend-precreate-webview "alpha") :created))
        ;; Assert
        (should (equal mounted "alpha"))))))

;;;; ---- No JavaScript surface remains -----------------------------------

(ert-deftest agent-repl-test-frontend-defines-no-script-evaluator ()
  "Every `xwidget-webkit-execute-script' call and script helper is deleted:
there is no `window.agentRepl*' hook surface at all, and the webview is
purely daemon-driven."
  ;; Act / Assert
  (should-not (fboundp 'agent-repl--frontend-webview-execute-script)))

(provide 'test-frontend)

;;; test-frontend.el ends here

;;;; ---- Refreshing live webviews -----------------------------------------

(defmacro agent-repl-test--with-webview-buffers (names &rest body)
  "Create a buffer per name in NAMES for BODY, killing them afterwards."
  (declare (indent 1))
  `(let ((agent-repl-test--bufs (mapcar #'get-buffer-create ,names)))
     (unwind-protect (progn ,@body)
       (dolist (b agent-repl-test--bufs)
         (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest agent-repl-test-frontend-webview-live-widget-is-a-registered-boundary ()
  "The live-widget probe is registered as an external boundary wrapper."
  (should (memq 'agent-repl--frontend-webview-live-widget
                agent-repl--external-boundary-functions)))

(ert-deftest agent-repl-test-frontend-owned-widget-is-a-registered-boundary ()
  "The ownership probe is registered as an external boundary wrapper."
  (should (memq 'agent-repl--frontend-owned-widget
                agent-repl--external-boundary-functions)))

(ert-deftest agent-repl-test-frontend-webview-reload-is-a-registered-boundary ()
  "The reload wrapper is registered as an external boundary wrapper."
  (should (memq 'agent-repl--frontend-webview-reload-widget
                agent-repl--external-boundary-functions)))

;;;; ---- The webview READ channel, and its crash invariants -------------------

;; WHY THESE ARE CRASH TESTS AND NOT STYLE TESTS: see the docstring of
;; `agent-repl--frontend-webview-execute-script-value'.  The NS port captures
;; the callback into a GC-invisible Objective-C block, so a non-symbol
;; callback is a use-after-free waiting on WebKit's reply, and a widget
;; resolved through the session fallback can be a dead or foreign one.

(ert-deftest agent-repl-test-webview-read-channel-is-a-registered-boundary ()
  "The webview read channel is registered as an external boundary wrapper."
  (should (memq 'agent-repl--frontend-webview-execute-script-value
                agent-repl--external-boundary-functions)))

(ert-deftest agent-repl-test-webview-read-channel-rejects-a-closure-callback ()
  "A freshly-consed closure is refused: the NS port cannot keep it alive."
  ;; Arrange
  (agent-repl-test--with-webview-buffers '("*agent-frontend-ws1*")
    (let ((buf (get-buffer "*agent-frontend-ws1*")))
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget)
                 (lambda (_buf) 'live-widget)))
        ;; Act / Assert
        (should-error (agent-repl--frontend-webview-read-script
                       buf "1" (lambda (_raw) nil))
                      :type 'error)))))

(ert-deftest agent-repl-test-webview-read-channel-rejects-a-nil-callback ()
  "A nil callback is refused rather than silently injecting a write."
  ;; Arrange
  (agent-repl-test--with-webview-buffers '("*agent-frontend-ws1*")
    (let ((buf (get-buffer "*agent-frontend-ws1*")))
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget)
                 (lambda (_buf) 'live-widget)))
        ;; Act / Assert
        (should-error (agent-repl--frontend-webview-read-script buf "1" nil)
                      :type 'error)))))

;;;; ---- The webview's external boundaries ------------------------------------

(ert-deftest agent-repl-test-frontend-webview-wrappers-are-registered-boundaries ()
  "Every webview wrapper frontend.el defines is a registered boundary."
  ;; Arrange
  (let ((wrappers '(agent-repl--frontend-make-webview-buffer
                    agent-repl--frontend-webview-execute-script-value
                    agent-repl--frontend-webview-live-widget
                    agent-repl--frontend-webview-reload-widget
                    agent-repl--frontend-webview-navigate-widget
                    agent-repl--frontend-webview-uri)))
    ;; Act / Assert
    (should (equal (seq-remove (lambda (w) (memq w agent-repl--external-boundary-functions))
                               wrappers)
                   nil))))

;;;; ---- snap-webview-to-tail skip-record routing ----

;;;; ---- The open path never holds the main thread ---------------------------
;;
;; `gui-open' and `gui-show' used to complete while the caller waited: the
;; lazy daemon ensure ran a whole-stack deploy through `call-process', so
;; the editor was frozen for the length of a Go/npm build and the only
;; escape was `C-g'.  Every test below pins one half of the replacement —
;; the command returns at once, the outcome (mount OR failure) arrives from
;; a continuation, and nothing the open touches is left half-written when a
;; quit lands.

;;;; ---- the restart/rebuild rendezvous ------------------------------------

(ert-deftest agent-repl-test-rendezvous-rejects-a-non-positive-party-count ()
  "A rendezvous of nobody is a caller bug and fails hard rather than firing."
  ;; Act / Assert
  (cl-letf (((symbol-function 'agent-repl--emit-log) (lambda (&rest _) nil)))
    (should-error (agent-repl--frontend-make-rendezvous 0 #'ignore) :type 'error)))

;;;; ---- the rebuild's success routing: gate vs direct bounce --------------

;;;; ---- Open-placeholder resolution -----------------------------------------
;;
;; The placeholder `SPC o c' raises must be resolved by the open it describes,
;; on every path.  These tests pin gui-open's and gui-show's half of that
;; contract: the ladder advances while establishment runs, teardown follows a
;; real mount, and a failure REPLACES the placeholder with the stated cause
;; rather than leaving it spinning forever.

(defmacro agent-repl-test--with-pending-open (ws &rest body)
  "Run BODY with a placeholder standing for WS over a private registry."
  (declare (indent 1))
  `(let ((agent-repl--open-progress (make-hash-table :test 'equal)))
     (cl-letf (((symbol-function 'agent-repl--open-progress-show)
                (lambda (_ws buf) buf)))
       (unwind-protect
           (progn (agent-repl--open-progress-start ,ws) ,@body)
         (when-let ((entry (agent-repl--open-progress-entry ,ws)))
           (when-let ((timer (plist-get entry :timer)))
             (when (timerp timer) (cancel-timer timer)))
           (when (buffer-live-p (plist-get entry :buffer))
             (kill-buffer (plist-get entry :buffer))))))))

;;;; ---- The gui open under an active minibuffer ------------------------------

(defmacro agent-repl-test--with-gui-open-boundaries (held displayed finished &rest body)
  "Run BODY with `agent-repl--gui-open' wired to fakes.
HELD non-nil makes the background anchor answer `:held' without running
the build.  DISPLAYED and FINISHED are bound to whether the webview was
displayed and the placeholder finished."
  (declare (indent 3))
  `(let ((,displayed nil) (,finished nil))
     (cl-letf (((symbol-function 'agent-repl--frontend-require-xwidget) #'ignore)
               ((symbol-function 'agent-repl--frontend-validate-for-ws) #'ignore)
               ((symbol-function 'agent-repl--open-progress-note) #'ignore)
               ((symbol-function 'agent-repl--open-progress-finish)
                (lambda (_ws) (setq ,finished t)))
               ((symbol-function 'agent-repl--frontend-ensure-webview-buffer)
                (lambda (_ws) 'the-buffer))
               ((symbol-function 'agent-repl--frontend-display-webview)
                (lambda (_ws _buf) (setq ,displayed t)))
               ((symbol-function 'agent-repl--call-in-background-workspace)
                (lambda (_ws fn) (if ,held :held (funcall fn)))))
       ,@body)))

(ert-deftest agent-repl-test-frontend-gui-open-held-by-a-minibuffer-is-pending ()
  "A mount held for an active minibuffer answers `:pending' and displays nothing.
The open still owns its outcome, so the placeholder stays up until the
held mount runs."
  ;; Arrange
  (agent-repl-test--with-gui-open-boundaries t displayed finished
    ;; Act
    (let ((outcome (agent-repl--gui-open "ws1")))
      ;; Assert
      (should (eq outcome :pending))
      (should-not displayed)
      (should-not finished))))

(ert-deftest agent-repl-test-frontend-gui-open-without-a-minibuffer-answers-the-buffer ()
  "A mount that runs at once displays, finishes the placeholder and answers the buffer."
  ;; Arrange
  (agent-repl-test--with-gui-open-boundaries nil displayed finished
    ;; Act
    (let ((outcome (agent-repl--gui-open "ws1")))
      ;; Assert
      (should (eq outcome 'the-buffer))
      (should displayed)
      (should finished))))

;;;; ---- Non-displaying pre-creation -------------------------------------------

(defvar agent-repl-test--precreate-urls nil
  "URLs the mocked webview factory was asked to mount, in call order.")

(defmacro agent-repl-test--with-precreate-boundaries (displayed &rest body)
  "Run BODY with the mount wired to a fake webview and display recorded.
DISPLAYED is bound to the flag the display path would set — a
pre-creation that ever reaches it is the defect these tests cover."
  (declare (indent 1))
  `(let ((,displayed nil)
         (agent-repl-test--precreate-urls nil))
     (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () t))
               ((symbol-function 'agent-repl--frontend-after-ensure-session)
                (lambda (_ws ok _fail &rest _) (funcall ok) :pending))
               ((symbol-function 'agent-repl--call-in-background-workspace)
                (lambda (_ws fn) (funcall fn)))
               ((symbol-function 'agent-repl--frontend-make-webview-buffer)
                (agent-repl-test--fake-webview-factory 'agent-repl-test--precreate-urls))
               ((symbol-function 'agent-repl--frontend-display-webview)
                (lambda (_ws _buf) (setq ,displayed t))))
       ,@body)))

(ert-deftest agent-repl-test-frontend-precreate-never-displays ()
  "Pre-creation never reaches the display path."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :frontend gui)
    (agent-repl-test--with-precreate-boundaries displayed
      ;; Act
      (agent-repl--frontend-precreate-webview "ws1")
      ;; Assert
      (should-not displayed))))

(ert-deftest agent-repl-test-frontend-precreate-leaves-the-window-configuration ()
  "Pre-creation leaves the frame's window configuration untouched."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :frontend gui)
    (agent-repl-test--with-precreate-boundaries _displayed
      (let ((before (current-window-configuration)))
        ;; Act
        (agent-repl--frontend-precreate-webview "ws1")
        ;; Assert
        (should (compare-window-configurations before (current-window-configuration)))))))

(ert-deftest agent-repl-test-frontend-precreate-skips-an-already-mounted-workspace ()
  "A workspace already holding a live webview mounts nothing further."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :frontend gui)
    (agent-repl-test--with-precreate-boundaries _displayed
      (agent-repl--ws-put "ws1" :frontend-buffer (generate-new-buffer "*pre-ws1*"))
      ;; Act
      (agent-repl--frontend-precreate-webview "ws1")
      ;; Assert
      (should (null agent-repl-test--precreate-urls)))))

(ert-deftest agent-repl-test-frontend-precreate-skips-a-fenced-workspace ()
  "A terminally fenced workspace is not given a page."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :frontend gui :open-fenced t)
    (agent-repl-test--with-precreate-boundaries _displayed
      ;; Act
      (agent-repl--frontend-precreate-webview "ws1")
      ;; Assert
      (should (null agent-repl-test--precreate-urls)))))

(ert-deftest agent-repl-test-frontend-precreate-skips-a-killed-workspace ()
  "A tombstoned workspace is not given a page."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :frontend gui :killed-at 1)
    (agent-repl-test--with-precreate-boundaries _displayed
      ;; Act
      (agent-repl--frontend-precreate-webview "ws1")
      ;; Assert
      (should (null agent-repl-test--precreate-urls)))))

(ert-deftest agent-repl-test-frontend-precreate-skips-without-xwidget-support ()
  "An Emacs with no xwidget support is refused quietly rather than erroring."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w" :frontend gui)
    (agent-repl-test--with-precreate-boundaries _displayed
      (cl-letf (((symbol-function 'agent-repl--frontend-xwidget-available-p) (lambda () nil)))
        ;; Act + Assert
        (should (null (agent-repl--frontend-precreate-webview "ws1")))))))

;;;; ---- Pre-creating a SNAPSHOT-RESTORED workspace -------------------------

;; The fixture below is the shape a startup restore actually leaves behind
;; (`agent-repl--establish-workspace' + `agent-repl--initialize-ws-env'):
;; `:project-dir' and a cleared `:killed-at', the hydrated env, and the
;; display/priority state read back off the project's state.el.  There is NO
;; `:frontend' key — only a DELIBERATE choice is persisted, so a restored
;; workspace resolves its presentation from the default — and no `:type' key,
;; which the registry has never carried at all.  Idealizing the entry with an
;; explicit `:frontend gui' is what hid this bug.
(defconst agent-repl-test--restored-ws-plist
  '(:project-dir "/w/feed-tail" :killed-at nil :active-env :bare-metal
    :repl-state :idle :priority 3 :worktree-p t :source-ws-dir "/w/parent")
  "The registry entry a snapshot-restored gui workspace comes back as.")

(ert-deftest agent-repl-test-frontend-precreate-refuses-a-fenced-restored-workspace ()
  "A restored entry the daemon fenced is still refused a page."
  ;; Arrange
  (agent-repl-test--with-frontend-ws "wsr"
      (append '(:open-fenced t) agent-repl-test--restored-ws-plist)
    (agent-repl-test--with-precreate-boundaries _displayed
      ;; Act
      (should (null (agent-repl--frontend-precreate-webview "wsr")))
      ;; Assert
      (should (null agent-repl-test--precreate-urls)))))


;;;; ---- Adopting a mounted webview ----

(ert-deftest agent-repl-test-frontend-adopt-webview-buffer-completes ()
  "Adoption runs to completion and hands the buffer back.
Every mount site funnels through `agent-repl--frontend-adopt-webview-buffer',
so a single stale call inside it to a command deleted with its feature
takes down EVERY webview mount with a void-function — the mount is the
one place where a decoration failing may not cost the user a page."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt*")))
    (unwind-protect
        ;; Act
        (let ((adopted (agent-repl--frontend-adopt-webview-buffer
                        buf "*agent-repl-test-adopted*" "ws-1")))
          ;; Assert
          (should (eq adopted buf)))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-adopt-webview-buffer-stamps-the-owner ()
  "Adoption records the OWNER every owner-keyed predicate reads."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt-owner*")))
    (unwind-protect
        (progn
          ;; Act
          (agent-repl--frontend-adopt-webview-buffer
           buf "*agent-repl-test-adopted-owner*" "ws-1")
          ;; Assert
          (should (equal (buffer-local-value 'agent-repl--owning-workspace buf)
                         "ws-1")))
      (kill-buffer buf))))

;;;; ---- Renaming a workspace's webview ----

(defmacro agent-repl-test-frontend--with-webview (var name ws &rest body)
  "Run BODY with VAR a webview buffer called NAME recorded as WS's."
  (declare (indent 3))
  `(let ((,var (generate-new-buffer ,name))
         (agent-repl--workspaces (make-hash-table :test 'equal)))
     (unwind-protect
         (progn
           (agent-repl--ws-put ,ws :frontend-buffer ,var)
           ,@body)
       (kill-buffer ,var))))

(ert-deftest agent-repl-test-frontend-rename-webview-takes-the-workspaces-name ()
  "A renamed workspace's webview is named for the new workspace."
  ;; Arrange
  (agent-repl-test-frontend--with-webview buf "*agent-frontend-old-ws*" "new-ws"
    ;; Act
    (agent-repl--frontend-rename-webview "new-ws")
    ;; Assert
    (should (equal (buffer-name buf) "*agent-frontend-new-ws*"))))

(ert-deftest agent-repl-test-frontend-rename-webview-takes-the-workspaces-owner ()
  "A renamed workspace's webview is owned by the new workspace."
  ;; Arrange
  (agent-repl-test-frontend--with-webview buf "*agent-frontend-old-ws*" "new-ws"
    (with-current-buffer buf (setq-local agent-repl--owning-workspace "old-ws"))
    ;; Act
    (agent-repl--frontend-rename-webview "new-ws")
    ;; Assert
    (should (equal (buffer-local-value 'agent-repl--owning-workspace buf) "new-ws"))))

(ert-deftest agent-repl-test-frontend-rename-webview-pins-the-new-name ()
  "The webview's pinned name format is the new name, so a page title cannot undo it."
  ;; Arrange
  (agent-repl-test-frontend--with-webview buf "*agent-frontend-old-ws*" "new-ws"
    ;; Act
    (agent-repl--frontend-rename-webview "new-ws")
    ;; Assert
    (should (equal (buffer-local-value 'xwidget-webkit-buffer-name-format buf)
                   "*agent-frontend-new-ws*"))))

(ert-deftest agent-repl-test-frontend-rename-webview-without-a-webview-is-nil ()
  "A workspace with no live webview has nothing to rename."
  ;; Arrange
  (let ((agent-repl--workspaces (make-hash-table :test 'equal)))
    (agent-repl--ws-put "new-ws" :project-dir "/w/x")
    ;; Act / Assert
    (should (null (agent-repl--frontend-rename-webview "new-ws")))))

(ert-deftest agent-repl-test-frontend-rename-webview-onto-a-taken-name-is-an-error ()
  "A target name another buffer holds is logged as an error and the webview keeps its name."
  ;; Arrange
  (let ((taken (generate-new-buffer "*agent-frontend-new-ws*"))
        errors)
    (unwind-protect
        (agent-repl-test-frontend--with-webview buf "*agent-frontend-old-ws*" "new-ws"
          (cl-letf (((symbol-function 'agent-repl--emit-error)
                     (agent-repl-test--record-into errors)))
            ;; Act
            (should (null (agent-repl--frontend-rename-webview "new-ws"))))
          ;; Assert
          (should (equal (buffer-name buf) "*agent-frontend-old-ws*"))
          (should (equal errors
                         '("elisp.frontend.webview-rename-target-taken ws=new-ws buffer=*agent-frontend-old-ws* target=*agent-frontend-new-ws*"))))
      (kill-buffer taken))))

(ert-deftest agent-repl-test-frontend-adopt-hook-failure-uses-the-explicit-owner ()
  "A failed webview decoration is attributed to the adopted workspace."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt-log-owner*"))
        (agent-repl-frontend-webview-adopt-hook
         (list (lambda () (error "decoration failed"))))
        logged-workspace)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-repl--emit-warn)
                   (lambda (ws _fmt &rest _args)
                     (setq logged-workspace ws))))
          ;; Act
          (agent-repl--frontend-adopt-webview-buffer
           buf "*agent-repl-test-adopted-log-owner*" "owner-ws")
          ;; Assert
          (should (equal logged-workspace "owner-ws")))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-adopt-webview-buffer-clears-the-header-line ()
  "Adoption clears `xwidget-webkit-mode's header line: a webview is a
panel, not a browser."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt-header*")))
    (unwind-protect
        (progn
          (with-current-buffer buf (setq-local header-line-format "WebKit: x"))
          ;; Act
          (agent-repl--frontend-adopt-webview-buffer
           buf "*agent-repl-test-adopted-header*" "ws-1")
          ;; Assert
          (should (null (buffer-local-value 'header-line-format buf))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-adopt-webview-buffer-clears-the-mode-line ()
  "Adoption clears the mode line: a webview is a panel, and the editor's
mode line under it is noise."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt-mode-line*")))
    (unwind-protect
        (progn
          (with-current-buffer buf (setq-local mode-line-format '("%b")))
          ;; Act
          (agent-repl--frontend-adopt-webview-buffer
           buf "*agent-repl-test-adopted-mode-line*" "ws-1")
          ;; Assert
          (should (null (buffer-local-value 'mode-line-format buf))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-adopt-remaps-stock-history-reload ()
  "Adoption remaps the broken stock `xwidget-webkit-history-reload' to ours.
The stock command calls `xwidget-webkit-back-forward-list', void in this
Emacs build, so an adopted panel routes the reload keystroke to
`agent-repl-frontend-reload-webview' instead."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt-remap-hist*")))
    (unwind-protect
        (progn
          (with-current-buffer buf (use-local-map (make-sparse-keymap)))
          ;; Act
          (agent-repl--frontend-adopt-webview-buffer
           buf "*agent-repl-test-adopted-remap-hist*" "ws-1")
          ;; Assert
          (with-current-buffer buf
            (should (eq (command-remapping 'xwidget-webkit-history-reload)
                        #'agent-repl-frontend-reload-webview))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-adopt-remaps-stock-reload ()
  "Adoption also remaps the sibling stock `xwidget-webkit-reload' to ours."
  ;; Arrange
  (let ((buf (generate-new-buffer " *agent-repl-test-adopt-remap-reload*")))
    (unwind-protect
        (progn
          (with-current-buffer buf (use-local-map (make-sparse-keymap)))
          ;; Act
          (agent-repl--frontend-adopt-webview-buffer
           buf "*agent-repl-test-adopted-remap-reload*" "ws-1")
          ;; Assert
          (with-current-buffer buf
            (should (eq (command-remapping 'xwidget-webkit-reload)
                        #'agent-repl-frontend-reload-webview))))
      (kill-buffer buf))))

;;;; ---- The composer mounts at a fixed height -------------------------------
;;
;; The owner's report: the composer is not a consistent height —
;; different workspaces show different heights, and one workspace's
;; height changes.  Both were the same bug: the mount split its host
;; window by a fraction of THAT window's height at THAT instant.  The
;; height now comes from `agent-repl-window--input-height', derived once
;; per frame, so every mount asks for the same number of lines.

(defmacro agent-repl-test-frontend--mounting (&rest body)
  "Run BODY with the display path's non-window collaborators stubbed out."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'agent-repl--panels-visible-p) (lambda () nil))
             ((symbol-function 'agent-repl-window--harden) (lambda (&rest _) nil)))
     ,@body))

(ert-deftest agent-repl-test-frontend-composer-mounts-at-the-declared-height ()
  "The composer is created at the frame's declared composer height."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview-h1*"))
          (input-buf (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (agent-repl-test-frontend--mounting
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input-buf)))
              ;; Act
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert
              (should (= (window-total-height (get-buffer-window input-buf))
                         (agent-repl-window--input-height)))))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer input-buf)))))

(ert-deftest agent-repl-test-frontend-composer-height-matches-across-workspaces ()
  "Two workspaces mounted on the same frame get the SAME composer height."
  (let ((buf1 (generate-new-buffer "*fake-webview-h2a*"))
        (buf2 (generate-new-buffer "*fake-webview-h2b*"))
        (input1 (generate-new-buffer "*agent-panel-input-ws1*"))
        (input2 (generate-new-buffer "*agent-panel-input-ws2*"))
        (first nil))
    (unwind-protect
        (agent-repl-test-frontend--mounting
          ;; Arrange / Act — ws1 mounts, then ws2 over it.
          (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input1)))
              (agent-repl--frontend-display-webview "ws1" buf1)
              (setq first (window-total-height (get-buffer-window input1)))))
          (agent-repl-test--with-frontend-ws "ws2" '(:project-dir "/w2")
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input2)))
              (agent-repl--frontend-display-webview "ws2" buf2)
              ;; Assert
              (should (= (window-total-height (get-buffer-window input2))
                         first)))))
      (delete-other-windows)
      (dolist (b (list buf1 buf2 input1 input2))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest agent-repl-test-frontend-composer-height-survives-a-remount ()
  "A remount of the same workspace lands on the same composer height.
`agent-repl-window--ensure-layout' repairs a broken pair by re-running
this very display path, which is how one workspace's composer used to
change height under the user."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview-h3*"))
          (input-buf (generate-new-buffer "*agent-panel-input-ws1*")))
      (unwind-protect
          (agent-repl-test-frontend--mounting
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input-buf)))
              ;; Arrange
              (agent-repl--frontend-display-webview "ws1" buf)
              (let ((before (window-total-height (get-buffer-window input-buf))))
                ;; Act — the repair path's remount.
                (agent-repl--frontend-display-webview "ws1" buf)
                ;; Assert
                (should (= (window-total-height (get-buffer-window input-buf))
                           before)))))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer input-buf)))))

(ert-deftest agent-repl-test-frontend-composer-height-ignores-a-shrunken-main-area ()
  "A side window eating the frame's main area does not shrink the composer.
The old fraction was taken from the host window, so a workspace mounted
while a bottom side window stood came out shorter than its siblings."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview-h4*"))
          (input-buf (generate-new-buffer "*agent-panel-input-ws1*"))
          (side-buf (generate-new-buffer "*fake-side-h4*"))
          (side nil))
      (unwind-protect
          (agent-repl-test-frontend--mounting
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input-buf)))
              ;; Arrange — mount clean, then again under a side window.
              (agent-repl--frontend-display-webview "ws1" buf)
              (let ((clean (window-total-height (get-buffer-window input-buf))))
                (setq side (display-buffer-in-side-window
                            side-buf '((side . bottom) (slot . 0))))
                ;; Act
                (agent-repl--frontend-display-webview "ws1" buf)
                ;; Assert
                (should (= (window-total-height (get-buffer-window input-buf))
                           clean)))))
        (when (window-live-p side) (delete-window side))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer input-buf)
        (kill-buffer side-buf)))))

(ert-deftest agent-repl-test-frontend-a-restored-composer-mounts-grown-to-its-text ()
  "A RESTORED workspace — composer buffer already alive and full of text —
mounts grown to its text, which stops at `agent-repl-input-max-height-factor'
times the height a freshly created one mounts at."
  (let ((buf1 (generate-new-buffer "*fake-webview-h5a*"))
        (buf2 (generate-new-buffer "*fake-webview-h5b*"))
        (fresh (generate-new-buffer "*agent-panel-input-ws1*"))
        (restored (generate-new-buffer "*agent-panel-input-ws2*"))
        (created nil))
    (unwind-protect
        (agent-repl-test-frontend--mounting
          ;; Arrange — ws1 is created; ws2's composer pre-exists with content.
          (with-current-buffer restored
            (insert (mapconcat #'identity (make-list 40 "carried-over text") "\n")))
          (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) fresh)))
              (agent-repl--frontend-display-webview "ws1" buf1)
              (setq created (window-total-height (get-buffer-window fresh)))))
          (agent-repl-test--with-frontend-ws "ws2" '(:project-dir "/w2")
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) restored)))
              ;; Act
              (let ((agent-repl-input-max-height-factor 3))
                (agent-repl--frontend-display-webview "ws2" buf2))
              ;; Assert
              (should (= (window-total-height (get-buffer-window restored))
                         (* 3 created))))))
      (delete-other-windows)
      (dolist (b (list buf1 buf2 fresh restored))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest agent-repl-test-frontend-composer-mount-records-its-height ()
  "The mount record carries the height the composer actually got."
  (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
    (let ((buf (generate-new-buffer "*fake-webview-h6*"))
          (input-buf (generate-new-buffer "*agent-panel-input-ws1*"))
          (records nil))
      (unwind-protect
          (agent-repl-test-frontend--mounting
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input-buf))
                      ((symbol-function 'agent-repl--emit-log)
                       (agent-repl-test--record-into records)))
              ;; Act
              (agent-repl--frontend-display-webview "ws1" buf)
              ;; Assert
              (should (cl-find-if
                       (lambda (m)
                         (string-match-p "display-webview: mounted .*input-height=[0-9]+ target-height=[0-9]+" m))
                       records))))
        (delete-other-windows)
        (kill-buffer buf)
        (kill-buffer input-buf)))))

(ert-deftest agent-repl-test-frontend-composer-height-matches-across-differing-frame-states ()
  "Two workspaces mounted with DIFFERENT main areas still agree on the height.
This is the owner's second symptom directly: one workspace built while
the frame carried something extra came out a different height from its
sibling built on a clean frame."
  (let ((buf1 (generate-new-buffer "*fake-webview-h7a*"))
        (buf2 (generate-new-buffer "*fake-webview-h7b*"))
        (input1 (generate-new-buffer "*agent-panel-input-ws1*"))
        (input2 (generate-new-buffer "*agent-panel-input-ws2*"))
        (side-buf (generate-new-buffer "*fake-side-h7*"))
        (side nil)
        (clean nil))
    (unwind-protect
        (agent-repl-test-frontend--mounting
          ;; Arrange — ws1 on a clean frame.
          (agent-repl-test--with-frontend-ws "ws1" '(:project-dir "/w")
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input1)))
              (agent-repl--frontend-display-webview "ws1" buf1)
              (setq clean (window-total-height (get-buffer-window input1)))))
          ;; Act — ws2 while a side window holds part of the main area.
          (setq side (display-buffer-in-side-window
                      side-buf '((side . bottom) (slot . 0))))
          (agent-repl-test--with-frontend-ws "ws2" '(:project-dir "/w2")
            (cl-letf (((symbol-function 'agent-repl--ensure-input-buffer)
                       (lambda (_ws) input2)))
              (agent-repl--frontend-display-webview "ws2" buf2)
              ;; Assert
              (should (= (window-total-height (get-buffer-window input2))
                         clean)))))
      (when (window-live-p side) (delete-window side))
      (delete-other-windows)
      (dolist (b (list buf1 buf2 input1 input2 side-buf))
        (when (buffer-live-p b) (kill-buffer b))))))

;;;; ---- Copying the webview's highlighted text -------------------------------

(defvar agent-repl-test--copy-ran nil
  "The keys the fall-through test commands ran under, newest first.")

(defun agent-repl-test--copy-record-y ()
  "Stand in for whatever `y' did before the copy chords."
  (interactive)
  (push 'y agent-repl-test--copy-ran))

(defun agent-repl-test--copy-record-c-c-c-k ()
  "Stand in for a `C-c C-k' binding behind the `C-c' prefix."
  (interactive)
  (push 'c-c-c-k agent-repl-test--copy-ran))

(defmacro agent-repl-test--with-copy-buffer (&rest body)
  "Run BODY in a webview-like buffer with the copy chords on.
Its local map binds `y' and `C-c C-k' to recording commands, standing
in for the keys' behavior before the chords existed."
  (declare (indent 0))
  `(let ((agent-repl-test--copy-ran nil)
         (unread-command-events nil)
         (kill-ring nil))
     (with-temp-buffer
       (let ((map (make-sparse-keymap)))
         (define-key map (kbd "y") #'agent-repl-test--copy-record-y)
         (define-key map (kbd "C-c C-k") #'agent-repl-test--copy-record-c-c-c-k)
         (use-local-map map))
       (agent-repl-frontend-webview-mode 1)
       ,@body)))

(defmacro agent-repl-test--answering (text focused &rest body)
  "Run BODY with the slot holding TEXT selected, FOCUSED or not.
What Emacs mirrors of the page (`agent-repl-webhost-selection')."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'agent-repl-webhost-selection)
              (lambda (_ws) (list :text ,text :focused ,focused :held nil))))
     ,@body))

(defun agent-repl-test--press (keys)
  "Run the copy command as though KEYS (a `kbd' string) invoked it."
  (cl-letf (((symbol-function 'this-command-keys-vector)
             (lambda () (kbd keys))))
    (agent-repl-frontend-copy-selection)))

(ert-deftest agent-repl-test-copy-keys-share-one-command ()
  "`y', `C-c' and `s-c' are all bound to the ONE copy command."
  ;; Arrange / Act
  (let ((bound (mapcar (lambda (key)
                         (lookup-key agent-repl-frontend-webview-mode-map (kbd key)))
                       '("y" "C-c" "s-c"))))
    ;; Assert
    (should (equal bound (make-list 3 #'agent-repl-frontend-copy-selection)))))

(ert-deftest agent-repl-test-copy-keys-share-one-command-in-every-evil-state ()
  "Every Evil state map gets the same three keys, all on the one command."
  ;; Arrange
  (let ((planted nil))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state _map key def)
                 (push (list state (key-description key) def) planted))))
      ;; Act
      (agent-repl--frontend-copy-bind-evil-keys))
    ;; Assert
    (should (equal (seq-uniq (mapcar #'caddr planted))
                   (list #'agent-repl-frontend-copy-selection)))
    (should (= (length planted) (* 5 3)))))

(ert-deftest agent-repl-test-the-webview-zooms-the-feed-too ()
  "The webview buffer's map carries the zoom chords, as the composer's does."
  (should (eq (lookup-key agent-repl-frontend-webview-mode-map (kbd "C-+"))
              #'agent-repl-feed-text-scale-increase))
  (should (eq (lookup-key agent-repl-frontend-webview-mode-map (kbd "C--"))
              #'agent-repl-feed-text-scale-decrease)))

(ert-deftest agent-repl-test-the-webview-zooms-the-feed-in-on-c-equal ()
  "The webview buffer's map binds `C-=' to zoom in, as the composer's does."
  (should (eq (lookup-key agent-repl-frontend-webview-mode-map (kbd "C-="))
              #'agent-repl-feed-text-scale-increase)))

(defmacro agent-repl-test--with-fitted-window (size &rest body)
  "Run BODY with a webview buffer in the selected window whose widget reports SIZE.
Binds `resized' to the resize calls made, newest first."
  (declare (indent 1))
  `(let ((resized nil)
         (buf (generate-new-buffer "*agent-frontend-fit*")))
     (unwind-protect
         (with-current-buffer buf
           (setq-local agent-repl-frontend-webview-mode t)
           (set-window-buffer (selected-window) buf)
           (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget) (lambda (_b) 'xw))
                     ((symbol-function 'agent-repl--frontend-widget-size) (lambda (_xw) ,size))
                     ((symbol-function 'agent-repl--frontend-resize-widget)
                      (lambda (xw w h) (push (list xw w h) resized)))
                     ((symbol-function 'agent-repl--emit-log) #'ignore))
             ,@body))
       (kill-buffer buf))))

(ert-deftest agent-repl-test-a-webview-smaller-than-its-window-is-fitted ()
  "A webview created at another window's size is resized to its own window."
  (agent-repl-test--with-fitted-window '(10 10)
    ;; Act
    (agent-repl--frontend-fit-webviews)
    ;; Assert
    (let ((edges (window-inside-pixel-edges (selected-window))))
      (should (equal resized (list (list 'xw (- (nth 2 edges) (nth 0 edges))
                                         (- (nth 3 edges) (nth 1 edges)))))))))

(ert-deftest agent-repl-test-a-webview-already-its-windows-size-is-left-alone ()
  "A webview that already fits its window is not resized again."
  (let* ((edges (window-inside-pixel-edges (selected-window)))
         (fit (list (- (nth 2 edges) (nth 0 edges)) (- (nth 3 edges) (nth 1 edges)))))
    (agent-repl-test--with-fitted-window fit
      ;; Act
      (agent-repl--frontend-fit-webviews)
      ;; Assert
      (should-not resized))))

(ert-deftest agent-repl-test-a-window-showing-another-buffer-is-not-fitted ()
  "Only agent-repl webviews are sized; any other buffer is ignored."
  (agent-repl-test--with-fitted-window '(10 10)
    ;; Arrange
    (setq-local agent-repl-frontend-webview-mode nil)
    ;; Act
    (agent-repl--frontend-fit-webviews)
    ;; Assert
    (should-not resized)))

(ert-deftest agent-repl-test-webviews-are-fitted-on-size-and-buffer-changes ()
  "The fit runs whenever a window's size or buffer changes."
  (should (memq #'agent-repl--frontend-fit-webviews (default-value 'window-size-change-functions)))
  (should (memq #'agent-repl--frontend-fit-webviews (default-value 'window-buffer-change-functions))))

(ert-deftest agent-repl-test-copy-mode-arms-on-every-adopted-webview ()
  "The adoption hook enables the copy chords."
  (should (memq #'agent-repl-frontend-webview-mode
                agent-repl-frontend-webview-adopt-hook)))

(ert-deftest agent-repl-test-copy-mode-normalizes-evil-keymaps ()
  "Enabling the mode rebuilds Evil's keymaps, or its state maps still win."
  ;; Arrange
  (let ((normalized 0))
    (cl-letf (((symbol-function 'evil-normalize-keymaps)
               (lambda (&optional _state) (cl-incf normalized))))
      (with-temp-buffer
        ;; Act
        (agent-repl-frontend-webview-mode 1)
        ;; Assert
        (should (= normalized 1))))))

(ert-deftest agent-repl-test-copy-nonempty-focused-selection-is-killed ()
  "A nonempty selection on a focused page goes onto the kill ring."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "boot_failed" t
      ;; Act
      (agent-repl-test--press "y"))
    ;; Assert
    (should (equal (current-kill 0 t) "boot_failed"))))

(ert-deftest agent-repl-test-copy-nonempty-selection-skips-the-old-binding ()
  "A copy does not also run the key's old binding."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "boot_failed" t
      ;; Act
      (agent-repl-test--press "y"))
    ;; Assert
    (should (null agent-repl-test--copy-ran))))

(ert-deftest agent-repl-test-copy-command-c-copies-like-y ()
  "Command-c copies through the same path as `y'."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "frame unreadable" t
      ;; Act
      (agent-repl-test--press "s-c"))
    ;; Assert
    (should (equal (current-kill 0 t) "frame unreadable"))))

(ert-deftest agent-repl-test-copy-empty-selection-runs-the-old-binding ()
  "With nothing selected, `y' does what it did before the chords."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "" t
      ;; Act
      (agent-repl-test--press "y"))
    ;; Assert
    (should (equal agent-repl-test--copy-ran '(y)))))

(ert-deftest agent-repl-test-copy-empty-selection-kills-nothing ()
  "With nothing selected, the kill ring is left alone."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "" t
      ;; Act
      (agent-repl-test--press "y"))
    ;; Assert
    (should (null kill-ring))))

(ert-deftest agent-repl-test-copy-unfocused-page-runs-the-old-binding ()
  "A selection on an unfocused page falls through to the old binding."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "boot_failed" nil
      ;; Act
      (agent-repl-test--press "y"))
    ;; Assert
    (should (equal (list agent-repl-test--copy-ran kill-ring) '((y) nil)))))

(ert-deftest agent-repl-test-copy-no-live-webview-runs-the-old-binding ()
  "A workspace with no slot standing falls through to the old binding."
  (agent-repl-test--with-copy-buffer
    (cl-letf (((symbol-function 'agent-repl-webhost-selection) (lambda (_ws) nil)))
      ;; Act
      (agent-repl-test--press "y"))
    ;; Assert
    (should (equal agent-repl-test--copy-ran '(y)))))

(ert-deftest agent-repl-test-copy-c-c-falls-through-as-a-prefix ()
  "With nothing selected, `C-c' stays the prefix it was: `C-c C-k' still runs."
  (agent-repl-test--with-copy-buffer
    (agent-repl-test--answering "" t
      (setq unread-command-events (listify-key-sequence (kbd "C-k")))
      ;; Act
      (agent-repl-test--press "C-c"))
    ;; Assert
    (should (equal agent-repl-test--copy-ran '(c-c-c-k)))))

(ert-deftest agent-repl-test-copy-null-selection-object-signals ()
  "A page with no selection object is an invariant violation."
  (cl-letf (((symbol-function 'agent-repl--emit-error) #'ignore))
    (should-error (agent-repl--frontend-copy-decision '(:id 1 :text nil :focused t)))))

(ert-deftest agent-repl-test-copy-null-selection-object-is-logged ()
  "The missing selection object reaches the canonical error log."
  ;; Arrange
  (let ((errors nil))
    (cl-letf (((symbol-function 'agent-repl--emit-error)
               (agent-repl-test--record-into errors)))
      ;; Act
      (ignore-errors (agent-repl--frontend-copy-decision '(:id 1 :text nil :focused t))))
    ;; Assert
    (should (string-match-p "no selection object" (car errors)))))

(ert-deftest agent-repl-test-copy-answer-missing-text-signals ()
  "An answer with no text key at all is refused."
  (should-error (agent-repl--frontend-copy-decision '(:id 1 :focused t))))

;;;; ---- The composer's Command-c copies the held response highlight ----

(defun agent-repl-test--copy-record-s-c ()
  "Stand-in for `s-c' before the composer's chord: records that it ran."
  (interactive)
  (push 's-c agent-repl-test--copy-ran))

(defmacro agent-repl-test--with-composer-copy (held &rest body)
  "Run BODY in a composer-like buffer whose workspace's page holds HELD.
Its local map binds `s-c' to a recorder standing in for the key's
behavior before the chord existed.  Binds `asked' to how many times
Emacs's mirror of the page was read."
  (declare (indent 1))
  `(let ((agent-repl-test--copy-ran nil)
         (unread-command-events nil)
         (kill-ring nil)
         (asked 0)
         (webview (generate-new-buffer "*agent-frontend-copy-held*")))
     (unwind-protect
         (with-temp-buffer
           (let ((map (make-sparse-keymap)))
             (define-key map (kbd "s-c") #'agent-repl-test--copy-record-s-c)
             (use-local-map map))
           (agent-repl-frontend-composer-copy-mode 1)
           (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws-1"))
                     ((symbol-function 'agent-repl--ws-get)
                      (lambda (_ws key) (and (eq key :frontend-buffer) webview)))
                     ((symbol-function 'agent-repl-webhost-selection)
                      (lambda (ws)
                        (cl-incf asked)
                        (and (agent-repl--ws-get ws :frontend-buffer)
                             (list :text "" :focused nil :held ,held))))
                     ((symbol-function 'this-command-keys-vector) (lambda () (kbd "s-c"))))
             ,@body))
       (kill-buffer webview))))

(ert-deftest agent-repl-test-composer-command-c-is-the-held-copy ()
  "Command-c in the composer's copy mode is the held-highlight copy."
  (should (eq (lookup-key agent-repl-frontend-composer-copy-mode-map (kbd "s-c"))
              #'agent-repl-frontend-copy-held)))

(ert-deftest agent-repl-test-composer-command-c-in-every-evil-state ()
  "Every Evil state map of the composer's copy mode gets Command-c."
  ;; Arrange
  (let ((planted nil))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state map key def) (push (list state map (key-description key) def) planted))))
      ;; Act
      (agent-repl--frontend-composer-copy-bind-evil-keys))
    ;; Assert
    (should (equal (sort (mapcar #'car planted) #'string<)
                   (sort (list 'normal 'motion 'visual 'insert 'emacs) #'string<)))
    (should (equal (seq-uniq (mapcar #'cdr planted))
                   (list (list agent-repl-frontend-composer-copy-mode-map "s-c"
                               #'agent-repl-frontend-copy-held))))))

(ert-deftest agent-repl-test-both-copy-modes-plant-evil-keys-through-one-helper ()
  "The webview's and the composer's chords are planted by the one helper."
  ;; Arrange
  (let ((maps nil))
    (cl-letf (((symbol-function 'agent-repl--frontend-bind-evil-copy-keys)
               (lambda (map _keys command) (push (cons map command) maps))))
      ;; Act
      (agent-repl--frontend-copy-bind-evil-keys)
      (agent-repl--frontend-composer-copy-bind-evil-keys))
    ;; Assert
    (should (equal (nreverse maps)
                   (list (cons agent-repl-frontend-webview-mode-map #'agent-repl-frontend-copy-selection)
                         (cons agent-repl-frontend-composer-copy-mode-map #'agent-repl-frontend-copy-held))))))

(ert-deftest agent-repl-test-composer-copy-mode-arms-in-every-composer ()
  "Every composer turns its Command-c copy on."
  (should (memq #'agent-repl-frontend-composer-copy-mode agent-repl-input-mode-hook)))

(ert-deftest agent-repl-test-composer-copies-the-held-highlight ()
  "With no region, Command-c copies the words the page holds highlighted."
  (agent-repl-test--with-composer-copy "entropy rises"
    ;; Act
    (agent-repl-frontend-copy-held)
    ;; Assert
    (should (equal (list (current-kill 0 t) agent-repl-test--copy-ran) '("entropy rises" nil)))))

(ert-deftest agent-repl-test-composer-with-nothing-held-runs-the-old-binding ()
  "With no words held, Command-c does what it did before and kills nothing."
  (agent-repl-test--with-composer-copy nil
    ;; Act
    (agent-repl-frontend-copy-held)
    ;; Assert
    (should (equal (list agent-repl-test--copy-ran kill-ring) '((s-c) nil)))))

(ert-deftest agent-repl-test-composer-region-is-emacs-own-to-copy ()
  "With a region active, Command-c runs the old binding without asking the page."
  (agent-repl-test--with-composer-copy "entropy"
    ;; Arrange
    (insert "some words")
    (set-mark (point-min))
    (let ((transient-mark-mode t))
      (activate-mark)
      ;; Act
      (agent-repl-frontend-copy-held))
    ;; Assert
    (should (equal (list agent-repl-test--copy-ran asked) '((s-c) 0)))))

(ert-deftest agent-repl-test-composer-with-no-webview-runs-the-old-binding ()
  "A workspace with no live webview buffer falls through to the old binding."
  (agent-repl-test--with-composer-copy "entropy"
    (cl-letf (((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) nil)))
      ;; Act
      (agent-repl-frontend-copy-held))
    ;; Assert
    (should (equal agent-repl-test--copy-ran '(s-c)))))

(ert-deftest agent-repl-test-composer-copy-is-logged ()
  "The copy's decision is recorded."
  (agent-repl-test--with-composer-copy "entropy"
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-frontend-copy-held))
      ;; Assert
      (should (seq-find (lambda (line) (string-match-p "copy-held: keys=s-c decision=copy" line)) logged)))))

(ert-deftest agent-repl-test-held-copy-decision-copies-held-words ()
  "An answer holding words decides `copy'."
  (should (eq (agent-repl--frontend-held-copy-decision '(:id 1 :text "" :held "w")) 'copy)))

(ert-deftest agent-repl-test-held-copy-decision-without-words-is-none ()
  "An answer holding no words, or empty ones, decides `none'."
  (should (equal (list (agent-repl--frontend-held-copy-decision '(:id 1 :text "" :held nil))
                       (agent-repl--frontend-held-copy-decision '(:id 1 :text "" :held "")))
                 '(none none))))

(ert-deftest agent-repl-test-held-copy-decision-without-a-page-is-no-webview ()
  "No answer at all decides `no-webview'."
  (should (eq (agent-repl--frontend-held-copy-decision nil) 'no-webview)))

(ert-deftest agent-repl-test-webview-read-channel-injects-into-a-live-webview ()
  "A read into a live webview is injected and answers non-nil."
  ;; Arrange
  (let ((injected nil))
    (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget)
               (lambda (_buf) 'live-widget))
              ((symbol-function 'agent-repl--frontend-webview-execute-script-value)
               (lambda (xw script callback) (setq injected (list xw script callback)))))
      (with-temp-buffer
        ;; Act
        (let ((result (agent-repl--frontend-webview-read-script
                       (current-buffer) "1" 'agent-repl--frontend-webview-live-widget)))
          ;; Assert
          (should (equal (list result injected)
                         '(t (live-widget "1" agent-repl--frontend-webview-live-widget)))))))))

(ert-deftest agent-repl-test-webview-read-channel-skips-a-dead-webview ()
  "A buffer with no live webview injects nothing and answers nil."
  (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget)
             (lambda (_buf) nil)))
    (with-temp-buffer
      (should-not (agent-repl--frontend-webview-read-script
                   (current-buffer) "1" 'agent-repl--frontend-webview-live-widget)))))

(ert-deftest agent-repl-test-webview-read-channel-logs-a-refused-callback ()
  "A refused callback reaches the canonical error log."
  ;; Arrange
  (let ((errors nil))
    (cl-letf (((symbol-function 'agent-repl--emit-error)
               (agent-repl-test--record-into errors)))
      (with-temp-buffer
        ;; Act
        (ignore-errors (agent-repl--frontend-webview-read-script
                        (current-buffer) "1" (lambda (_raw) nil)))))
    ;; Assert
    (should (string-match-p "read-script: refused" (car errors)))))

;;;; ---- Webview presence on a switch ------------------------------------

(defmacro agent-repl-test--with-view-presence-stubs (view &rest body)
  "Run BODY with the xwidget primitives stubbed to display VIEW.
The current window shows the buffer, which displays a live web view, and
`xwidget-view-lookup' answers VIEW (a symbol stands in for a view)."
  (declare (indent 1))
  `(let ((agent-repl-frontend--last-view-on-switch (make-hash-table :test #'equal)))
     (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget) (lambda (_buf) 'xw))
               ((symbol-function 'xwidget-view-lookup) (lambda (_x &optional _w) ,view)))
       ,@body)))

(ert-deftest agent-repl-test-frontend-view-presence-first-switch-says-first ()
  ;; Arrange
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (agent-repl-test--with-view-presence-stubs 'view-a
      ;; Act
      (let ((presence (agent-repl-frontend--view-presence "ws" (current-buffer))))
        ;; Assert
        (should (eq (plist-get presence :view) 'first))))))

(ert-deftest agent-repl-test-frontend-view-presence-same-view-says-same ()
  ;; Arrange
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (agent-repl-test--with-view-presence-stubs 'view-a
      (agent-repl-frontend--view-presence "ws" (current-buffer))
      ;; Act
      (let ((presence (agent-repl-frontend--view-presence "ws" (current-buffer))))
        ;; Assert
        (should (eq (plist-get presence :view) 'same))))))

(ert-deftest agent-repl-test-frontend-view-presence-fresh-view-says-new ()
  ;; Arrange
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (let ((view 'view-a)
          (agent-repl-frontend--last-view-on-switch (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-live-widget) (lambda (_buf) 'xw))
                ((symbol-function 'xwidget-view-lookup) (lambda (_x &optional _w) view)))
        (agent-repl-frontend--view-presence "ws" (current-buffer))
        (setq view 'view-b)
        ;; Act
        (let ((presence (agent-repl-frontend--view-presence "ws" (current-buffer))))
          ;; Assert
          (should (eq (plist-get presence :view) 'new)))))))

(ert-deftest agent-repl-test-frontend-view-presence-undisplayed-buffer-says-none ()
  ;; Arrange
  (let ((buf (generate-new-buffer " *undisplayed-view*")))
    (unwind-protect
        (agent-repl-test--with-view-presence-stubs 'view-a
          ;; Act
          (let ((presence (agent-repl-frontend--view-presence "ws" buf)))
            ;; Assert
            (should (eq (plist-get presence :view) 'none))
            (should (= (plist-get presence :windows) 0))))
      (kill-buffer buf))))

(ert-deftest agent-repl-test-frontend-view-presence-dead-buffer-says-none ()
  ;; Arrange
  (let ((buf (generate-new-buffer " *dead-view*")))
    (kill-buffer buf)
    (agent-repl-test--with-view-presence-stubs 'view-a
      ;; Act
      (let ((presence (agent-repl-frontend--view-presence "ws" buf)))
        ;; Assert
        (should (eq (plist-get presence :view) 'none))))))
