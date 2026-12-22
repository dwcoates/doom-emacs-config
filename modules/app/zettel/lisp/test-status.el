;;; test-status.el --- ERT tests for status.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the workspace status state machine and tab bar rendering.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-status.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-roster--tab-numbers)
(defvar zettel-workspace-roster--unnumbered-tabs)

;;;; ---- Tests: Typed state setters (ws-set-agent-state, ws-set-repl-state) ----

(ert-deftest zettel-workspace-test-ws-set-agent-state-nil-ws-errors ()
  "ws-set-agent-state signals error on nil workspace."
  (should-error (zettel-workspace--ws-set-agent-state nil :thinking) :type 'error))

(ert-deftest zettel-workspace-test-ws-set-repl-state-nil-ws-errors ()
  "ws-set-repl-state signals error on nil workspace."
  (should-error (zettel-workspace--ws-set-repl-state nil :inactive) :type 'error))

(ert-deftest zettel-workspace-test-ws-agent-state-clear-if-nil-ws-errors ()
  "ws-agent-state-clear-if signals error on nil workspace."
  (should-error (zettel-workspace--ws-agent-state-clear-if nil :thinking) :type 'error))

;;;; ---- Tests: composed-state mapping ----
;;
;; The legacy `zettel-workspace--composed-state' pure-mapping tests were
;; removed along with that function.  The render-state contract is
;; now owned by `zettel-workspace--ws-render-status' in workspace.el and
;; its tests live in test-workspace.el.  The tests below cover only
;; the palette tab-bar wiring + the `--ws-display-state' panel-
;; visibility layer that sits on top of the unified render-state.

;;;; ---- Tests: the palette-row builder ----

(ert-deftest zettel-workspace-test-tab-palette-row-carries-the-face ()
  "The builder puts the caller\='s face on the row."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should (eq 'zettel-workspace-tab-done (plist-get row :face)))))

(ert-deftest zettel-workspace-test-tab-palette-row-unselected-paints-the-color ()
  "The unselected look takes the state color as its background."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should (equal "#123456" (plist-get (plist-get row :unselected) :bg)))))

(ert-deftest zettel-workspace-test-tab-palette-row-unselected-ink-is-light-on-a-dark-fill ()
  "On a dark fill the unselected text takes the light ink."
  ;; Arrange / Act
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Assert
    (should (equal zettel-workspace--color-light (plist-get (plist-get row :unselected) :fg)))))

(ert-deftest zettel-workspace-test-tab-palette-row-unselected-ink-is-dark-on-a-light-fill ()
  "On a pastel fill the unselected text takes the dark ink."
  ;; Arrange / Act
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#96bbff")))
    ;; Assert
    (should (equal zettel-workspace--color-dark (plist-get (plist-get row :unselected) :fg)))))

(ert-deftest zettel-workspace-test-tab-palette-row-unselected-bracket-numeral-wears-the-text-ink ()
  "The unselected [N] numeral wears the same ink as the tab\='s text."
  ;; Arrange / Act
  (let* ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#96bbff"))
         (look (plist-get row :unselected)))
    ;; Assert
    (should (equal (plist-get look :fg) (plist-get look :bracket-fg)))))

(ert-deftest zettel-workspace-test-tab-palette-every-row-clears-the-contrast-floor ()
  "Every palette row\='s unselected text clears the contrast floor on its fill."
  ;; Arrange / Act / Assert
  (dolist (entry zettel-workspace--tab-palette)
    (let ((look (plist-get (cdr entry) :unselected)))
      (should (>= (zettel-workspace-color-contrast-ratio (plist-get look :fg) (plist-get look :bg))
                  zettel-workspace-tab-contrast-floor)))))

(ert-deftest zettel-workspace-test-tab-palette-row-unselected-has-no-bracket-bg ()
  "The unselected look carries NO `:bracket-bg\=', so the entry is one color.
The renderer falls back to `:bg\=' only when the key is absent, and a row
that set it would paint a two-color entry."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should-not (plist-member (plist-get row :unselected) :bracket-bg))))

(ert-deftest zettel-workspace-test-tab-palette-row-selected-paints-the-selection-grey ()
  "The selected look paints `zettel-workspace--color-selected-bg\=', not the STATE
color (owner ruling, 2026-09-14): a selected tab's background is now the
lightish grey regardless of its connection state."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should (equal zettel-workspace--color-selected-bg
                   (plist-get (plist-get row :selected) :bg)))))

(ert-deftest zettel-workspace-test-tab-palette-row-selected-foreground-clears-the-floor ()
  "The selected look\='s foreground is chosen against the selection grey and
clears `zettel-workspace-tab-contrast-floor\=' against it."
  ;; Arrange
  (let* ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456"))
         (spec (plist-get row :selected)))
    ;; Act / Assert
    (should (>= (zettel-workspace-color-contrast-ratio (plist-get spec :fg)
                                                 (plist-get spec :bg))
                zettel-workspace-tab-contrast-floor))))

(ert-deftest zettel-workspace-test-tab-palette-row-selected-carries-the-underline ()
  "The selected look\='s only difference from the unselected one is the
`:underline\=' marker — the subtle, distinct selection indicator that does
not reuse a background."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should (eq t (plist-get (plist-get row :selected) :underline)))))

(ert-deftest zettel-workspace-test-tab-palette-row-unselected-has-no-underline ()
  "The unselected look carries NO underline, so the marker is the selected
tab\='s alone."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should-not (plist-member (plist-get row :unselected) :underline))))

(ert-deftest zettel-workspace-test-tab-palette-row-selected-background-differs-from-unselected ()
  "The selection grey is a SECOND ground, distinct from the unselected
one: the selected look\='s background differs from the unselected look\='s
STATE color (owner ruling, 2026-09-14 — grey now IS the selection
background, not merely the underline)."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should-not (equal (plist-get (plist-get row :unselected) :bg)
                       (plist-get (plist-get row :selected) :bg)))))

(ert-deftest zettel-workspace-test-tab-palette-row-weight-is-the-shared-one ()
  "Both looks take `zettel-workspace--tab-weight\=', which no row has ever varied."
  ;; Arrange
  (let ((row (zettel-workspace--tab-palette-row 'zettel-workspace-tab-done "#123456")))
    ;; Act / Assert
    (should (equal zettel-workspace--tab-weight
                   (plist-get (plist-get row :unselected) :weight)))
    (should (equal zettel-workspace--tab-weight
                   (plist-get (plist-get row :selected) :weight)))))

(ert-deftest zettel-workspace-test-tab-palette-every-row-has-the-builder-shape ()
  "Every palette row carries the SAME selection grey and underline.
The selected background is `zettel-workspace--color-selected-bg\=' on every
row regardless of its state color — the shape the builder guarantees
and the thing a hand-written row could silently drop."
  ;; Act / Assert
  (dolist (entry zettel-workspace--tab-palette)
    (let ((row (cdr entry)))
      (should (equal zettel-workspace--color-selected-bg
                     (plist-get (plist-get row :selected) :bg)))
      (should (eq t (plist-get (plist-get row :selected) :underline))))))

(ert-deftest zettel-workspace-test-tab-palette-no-row-splits-its-entry ()
  "No palette row paints its [N] bracket differently from its name region.
An entry is one color end to end, and a second color inside one entry
would be a second vocabulary saying what the state color already says."
  ;; Act / Assert
  (dolist (entry zettel-workspace--tab-palette)
    (should-not (plist-member (plist-get (cdr entry) :unselected) :bracket-bg))))

(ert-deftest zettel-workspace-test-tab-spec-merge-failed-is-green ()
  "`:merge-failed' paints the tab GREEN (owner ruling, 2026-10-13): the
workspace is back with the user, ready to be looked at."
  ;; Act / Assert
  (should (equal zettel-workspace--color-done-green
                 (plist-get (zettel-workspace--tab-spec :merge-failed nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-merged-is-green ()
  "`:merged' paints the tab GREEN (owner ruling, 2026-09-28): a merge in
progress is purple, and one that landed successfully is green."
  ;; Act / Assert
  (should (equal zettel-workspace--color-done-green
                 (plist-get (zettel-workspace--tab-spec :merged nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-merging-is-purple ()
  "A merge the daemon is RUNNING paints the tab purple.
Purple is the tab bar\='s merge color: the work in flight is the SYSTEM\='s
rather than the agent\='s, and red would have claimed a turn was running."
  ;; Act / Assert
  (should (equal zettel-workspace--color-merging-purple
                 (plist-get (zettel-workspace--tab-spec :merging nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-merge-queued-is-purple ()
  "A merge waiting behind a sibling is in flight from the user\='s side.
They can no more act on the workspace than during the merge itself."
  ;; Act / Assert
  (should (equal zettel-workspace--color-merging-purple
                 (plist-get (zettel-workspace--tab-spec :merge-queued nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-vendor-blocked-is-turquoise ()
  "A vendor-blocked tab paints TURQUOISE: a vendor fault leaves the
workspace usable (owner ruling, 2026-10-02)."
  ;; Act / Assert
  (should (equal zettel-workspace--color-usable-fault-turquoise
                 (plist-get (zettel-workspace--tab-spec :vendor-blocked nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-vendor-fault-is-turquoise ()
  "A vendor that will not start paints TURQUOISE: a vendor fault."
  ;; Act / Assert
  (should (equal zettel-workspace--color-usable-fault-turquoise
                 (plist-get (zettel-workspace--tab-spec :vendor-fault nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-network-fault-is-blue ()
  "An unreachable network paints BLUE: a network fault is unusable."
  ;; Act / Assert
  (should (equal zettel-workspace--color-init-blue
                 (plist-get (zettel-workspace--tab-spec :network-fault nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-api-retrying-is-turquoise ()
  "An api-retrying tab paints TURQUOISE: a call the vendor retries is a
vendor fault (owner ruling, 2026-10-02)."
  ;; Act / Assert
  (should (equal zettel-workspace--color-usable-fault-turquoise
                 (plist-get (zettel-workspace--tab-spec :api-retrying nil) :bg))))

(ert-deftest zettel-workspace-test-status-color-table-api-retrying-is-turquoise ()
  "An api-retrying row takes TURQUOISE in the shared assignment, the
footer's `vendor_fault' color, so every surface agrees."
  ;; Act / Assert
  (should (equal "turquoise" (alist-get :api-retrying zettel-workspace-status-color-table))))

(ert-deftest zettel-workspace-test-status-color-table-turn-failed-is-turquoise ()
  "A failed turn end takes TURQUOISE in the shared assignment (owner
ruling, 2026-09-28), where done and interrupted take green."
  ;; Act / Assert
  (should (equal (alist-get :turn-failed zettel-workspace-status-color-table) "turquoise")))

(ert-deftest zettel-workspace-test-tab-spec-turn-failed-is-turquoise ()
  "A turn-failed tab paints TURQUOISE on the tab bar, unselected."
  ;; Act / Assert
  (should (equal zettel-workspace--color-usable-fault-turquoise
                 (plist-get (zettel-workspace--tab-spec :turn-failed nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-degraded-is-turquoise ()
  "A degraded tab paints TURQUOISE: the session serves, so the workspace
is usable, but the daemon's view of it is compromised."
  ;; Act / Assert
  (should (equal zettel-workspace--color-usable-fault-turquoise
                 (plist-get (zettel-workspace--tab-spec :degraded nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-vendor-blocked-is-not-purple ()
  "Nothing but a merge in flight may paint purple on this surface.
The collision is the whole reason vendor-blocked moved, so it is pinned
directly rather than left implied by the blue assertion."
  ;; Act / Assert
  (should-not (equal zettel-workspace--color-merging-purple
                     (plist-get (zettel-workspace--tab-spec :vendor-blocked nil) :bg))))

(ert-deftest zettel-workspace-test-tab-spec-merging-bracket-inherits-the-name-color ()
  "A merging entry is ONE color end to end.
The [N] bracket takes no color of its own, so the tab reads as a single
purple region rather than a two-color entry."
  ;; Act / Assert
  (should-not (plist-get (zettel-workspace--tab-spec :merging nil) :bracket-bg)))

(ert-deftest zettel-workspace-test-tab-spec-merging-selected-is-the-selection-grey ()
  "A SELECTED merging tab paints the selection grey, not purple (owner
ruling, 2026-09-14): the grey wins over the connection color once a tab
is selected, and the underline is kept as the secondary marker."
  ;; Arrange
  (let ((spec (zettel-workspace--tab-spec :merging t)))
    ;; Act / Assert
    (should (equal zettel-workspace--color-selected-bg (plist-get spec :bg)))
    (should-not (equal zettel-workspace--color-merging-purple (plist-get spec :bg)))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-bracket-only-merging-is-purple ()
  "A merging tab whose panels are dismissed keeps purple on the bracket.
The bracket-only path is what a workspace the user closed the panels on
renders with, and a merge must stay visible through it."
  ;; Arrange
  (let ((spec (zettel-workspace--tab-spec-bracket-only :merging nil)))
    ;; Act / Assert
    (should (equal 'unspecified (plist-get spec :bg)))
    (should (equal zettel-workspace--color-merging-purple (plist-get spec :bracket-bg)))))

(ert-deftest zettel-workspace-test-tab-spec-bracket-only-vendor-blocked-is-turquoise ()
  "A vendor-blocked tab with panels dismissed keeps TURQUOISE on the bracket.
The bracket is the only colored region left there, so it has to carry
the color this surface actually assigns the state."
  ;; Arrange
  (let ((spec (zettel-workspace--tab-spec-bracket-only :vendor-blocked nil)))
    ;; Act / Assert
    (should (equal zettel-workspace--color-usable-fault-turquoise (plist-get spec :bracket-bg)))))

(ert-deftest zettel-workspace-test-tab-spec-bracket-only-ready-stays-green ()
  "A `:ready\=' tab with panels dismissed keeps green on the bracket."
  ;; Arrange
  (let ((spec (zettel-workspace--tab-spec-bracket-only :ready nil)))
    ;; Act / Assert
    (should (equal zettel-workspace--color-done-green (plist-get spec :bracket-bg)))))

(ert-deftest zettel-workspace-test-tab-spec-none-falls-back-to-default ()
  "`:none\=' takes no tab color, so its spec is the default one.
The default\='s unselected background is the TAB BAR\='s own, so a tab with
no arm sits flush on the bar instead of painting a ground of its own."
  ;; Arrange
  (let ((spec (zettel-workspace--tab-spec :none nil)))
    ;; Act / Assert
    (should (equal (plist-get spec :bg) (zettel-workspace--tab-bar-background)))))

(ert-deftest zettel-workspace-test-tab-spec-idle-async-is-yellow ()
  ":idle-async resolves to the amber background so an idle-but-working tab
reads distinctly from :idle orange and :thinking red."
  (should (equal zettel-workspace--color-idle-async-yellow
                 (plist-get (zettel-workspace--tab-spec :idle-async nil) :bg))))

;;;; ---- Tests: ws-display-state suppresses all coloring when panels closed ----

;;;; ---- Tests: the tab background extent is the panels-open fact ----
;;
;; Owner ruling 5 (2026-09-13): FULL (the whole `[N] <name>' entry carries
;; the status color) IF AND ONLY IF the workspace's Zettel panels are
;; open; PARTIAL (only `[N]' carries it) IF AND ONLY IF they are not.
;; Nothing else may suppress the full color — the ready-view dwell fade
;; that used to is gone, apparatus and all.

(ert-deftest zettel-workspace-test-display-state-full-when-panels-are-open ()
  "Panels open: the render-state drives the whole entry."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
    (cl-letf (((symbol-function 'zettel-workspace--ws-render-status)
               (lambda (_ws) :ready))
              ((symbol-function 'zettel-workspace--ws-agent-open-p)
               (lambda (_ws) t)))
      ;; Act / Assert
      (should (eq (zettel-workspace--ws-display-state "ws1") :ready)))))

(ert-deftest zettel-workspace-test-display-state-partial-when-panels-are-closed ()
  "Panels closed: the full color is suppressed and only [N] keeps it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
    (cl-letf (((symbol-function 'zettel-workspace--ws-render-status)
               (lambda (_ws) :ready))
              ((symbol-function 'zettel-workspace--ws-agent-open-p)
               (lambda (_ws) nil)))
      ;; Act / Assert
      (should-not (zettel-workspace--ws-display-state "ws1"))
      (should (eq (zettel-workspace--ws-bracket-state "ws1") :ready)))))

(ert-deftest zettel-workspace-test-display-state-full-when-panels-open-and-not-viewed ()
  "A panels-open workspace whose row is not viewed draws FULL.
PARTIAL is driven by the roster row's `:viewed' marker alone, not a raw
comparison against `:last-viewed-at' inside the hot redisplay path, so a
stale `:last-viewed-at' does not by itself make it PARTIAL."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-row-viewed
      (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
      (zettel-workspace--ws-put "ws1" :last-viewed-at (time-subtract (current-time) 3600))
      (cl-letf (((symbol-function 'zettel-workspace--ws-render-status)
                 (lambda (_ws) :ready))
                ((symbol-function 'zettel-workspace--ws-agent-open-p)
                 (lambda (_ws) t)))
        ;; Act / Assert
        (should (eq (zettel-workspace--ws-display-state "ws1") :ready))))))

(ert-deftest zettel-workspace-test-display-state-partial-when-the-row-is-viewed ()
  "A panels-open workspace whose roster row is viewed draws PARTIAL.
The status still shows on the bracket (`zettel-workspace--ws-bracket-state'),
so this is the viewed mode, not a removal of the status."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-row-viewed
      (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
      (puthash "ws1" '(:viewed t) zettel-workspace-test--row-viewed)
      (cl-letf (((symbol-function 'zettel-workspace--ws-render-status)
                 (lambda (_ws) :ready))
                ((symbol-function 'zettel-workspace--ws-agent-open-p)
                 (lambda (_ws) t)))
        ;; Act / Assert
        (should-not (zettel-workspace--ws-display-state "ws1"))
        (should (eq (zettel-workspace--ws-bracket-state "ws1") :ready))))))

(ert-deftest zettel-workspace-test-display-state-partial-when-panels-closed-ignores-viewed ()
  "A panels-CLOSED workspace draws PARTIAL whether or not its row is viewed.
The panels-closed suppression short-circuits before the viewed branch, so
the marker cannot change a closed tab's already-partial extent."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-row-viewed
      (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
      (puthash "ws1" '(:viewed t) zettel-workspace-test--row-viewed)
      (cl-letf (((symbol-function 'zettel-workspace--ws-render-status)
                 (lambda (_ws) :ready))
                ((symbol-function 'zettel-workspace--ws-agent-open-p)
                 (lambda (_ws) nil)))
        ;; Act / Assert
        (should-not (zettel-workspace--ws-display-state "ws1"))
        (should (eq (zettel-workspace--ws-bracket-state "ws1") :ready))))))

(ert-deftest zettel-workspace-test-ready-view-fade-apparatus-is-gone ()
  "The ready-view latch no longer exists: the extent rule is panels alone."
  (should-not (fboundp 'zettel-workspace--ws-ready-view-acknowledged-p))
  (should-not (fboundp 'zettel-workspace--note-ready-view-dwell))
  (should-not (boundp 'zettel-workspace-ready-view-fade-delay)))

(ert-deftest zettel-workspace-test-tab-background-mode-flip-is-logged ()
  "A tab whose background mode FLIPS writes one debug record naming the reason."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((records nil)
          (zettel-workspace--tab-background-modes (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                 (zettel-workspace-test--record-into records)))
        (zettel-workspace--note-tab-background-mode "ws1" :full "panels-open")
        ;; Act
        (zettel-workspace--note-tab-background-mode "ws1" :partial "panels-closed")
        ;; Assert
        (should (equal (length records) 2))
        (should (string-match-p "mode=:partial" (car records)))
        (should (string-match-p "reason=panels-closed" (car records)))))))

(ert-deftest zettel-workspace-test-tab-background-mode-steady-is-not-logged ()
  "A mode that holds writes nothing: this runs inside tab-bar redisplay."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((records 0)
          (zettel-workspace--tab-background-modes (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                 (lambda (&rest _) (cl-incf records))))
        (zettel-workspace--note-tab-background-mode "ws1" :full "panels-open")
        ;; Act
        (zettel-workspace--note-tab-background-mode "ws1" :full "panels-open")
        ;; Assert
        (should (equal records 1))))))

(ert-deftest zettel-workspace-test-panel-change-repaints-on-a-flip ()
  "Opening or closing a panel repaints the tab bar on that redisplay."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
    (let ((repainted 0)
          (zettel-workspace--tab-background-modes (make-hash-table :test 'equal)))
      (puthash "ws1" :full zettel-workspace--tab-background-modes)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--ws-agent-open-p) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--force-tab-bar-redraw)
                 (lambda () (cl-incf repainted))))
        ;; Act
        (zettel-workspace--repaint-tab-on-panel-change)
        ;; Assert
        (should (equal repainted 1))))))

(ert-deftest zettel-workspace-test-panel-change-does-not-repaint-without-a-flip ()
  "A window-configuration change that leaves the mode alone repaints nothing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/w/1")
    (let ((repainted 0)
          (zettel-workspace--tab-background-modes (make-hash-table :test 'equal)))
      (puthash "ws1" :full zettel-workspace--tab-background-modes)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--ws-agent-open-p) (lambda (_ws) t))
                ((symbol-function 'zettel-workspace--force-tab-bar-redraw)
                 (lambda () (cl-incf repainted))))
        ;; Act
        (zettel-workspace--repaint-tab-on-panel-change)
        ;; Assert
        (should (equal repainted 0))))))

(ert-deftest zettel-workspace-test-panel-change-hook-is-registered ()
  "The repaint runs as a window-configuration subscriber, not an ad hoc call."
  (should (memq #'zettel-workspace--repaint-tab-on-panel-change
                window-configuration-change-hook)))

;;;; ---- Tests: the viewed mode is the daemon's marker alone ----

(defvar zettel-workspace-test--row-viewed nil
  "Workspace -> the stubbed roster row's decoded `:viewed' marker.")

(defmacro zettel-workspace-test--with-row-viewed (&rest body)
  "Run BODY with `zettel-workspace-roster-viewed-for-ws' reading a stub table.
The table is `zettel-workspace-test--row-viewed'; putting a marker for a
workspace stands in for a roster push whose row carries `RosterRowViewed'."
  (declare (indent 0))
  `(let ((zettel-workspace-test--row-viewed (make-hash-table :test 'equal)))
     (cl-letf (((symbol-function 'zettel-workspace-roster-viewed-for-ws)
                (lambda (ws) (gethash ws zettel-workspace-test--row-viewed))))
       ,@body)))

(ert-deftest zettel-workspace-test-tab-viewed-p-follows-the-rows-marker ()
  "A row carrying the viewed marker is viewed; one without it is not."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-row-viewed
      ;; Arrange / Act / Assert
      (should-not (zettel-workspace--tab-viewed-p "ws1"))
      (puthash "ws1" '(:viewed t) zettel-workspace-test--row-viewed)
      (should (zettel-workspace--tab-viewed-p "ws1"))
      (remhash "ws1" zettel-workspace-test--row-viewed)
      (should-not (zettel-workspace--tab-viewed-p "ws1")))))

(ert-deftest zettel-workspace-test-the-view-dwell-apparatus-is-gone ()
  "No timer, threshold or reaction decides viewed: the daemon\='s marker does."
  (dolist (symbol '(zettel-workspace--tab-dwell-pending zettel-workspace--tab-dwell-generation
                    zettel-workspace-tab-dwell-demote-seconds zettel-workspace-tab-dwell-fast-demote-seconds))
    (should-not (boundp symbol)))
  (dolist (symbol '(zettel-workspace--tab-dwell-arm zettel-workspace--tab-dwell-note zettel-workspace--tab-dwell-seconds
                    zettel-workspace--tab-view-partial zettel-workspace--tab-dwell-on-activation
                    zettel-workspace--tab-view-restore-on-viewed-cleared))
    (should-not (fboundp symbol)))
  (should-not (memq 'zettel-workspace--tab-dwell-rearm-on-status-change
                    zettel-workspace-roster-status-change-functions)))

;;;; ---- Tests: Legacy wrappers still populate both axes ----

;;;; ---- Tests: Workspace state accessors (ws-set, ws-clear, ws-state) ----

(ert-deftest zettel-workspace-test-ws-set-nil-error ()
  "ws-set with nil workspace should signal an error."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-set nil :thinking) :type 'error)))

(ert-deftest zettel-workspace-test-ws-clear-nil-error ()
  "`ws-clear' with nil ws should signal error."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-agent-state-clear-if nil :done) :type 'error)))

;;;; ---- Tests: Tabline rendering ----

;;;; ---- Tests: ws-bracket-state ignores panel visibility ----

(ert-deftest zettel-workspace-test-bracket-state-nil-when-no-state ()
  "ws-bracket-state returns nil when WS has no agent/repl state."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-bracket-state "untouched"))))

;;;; ---- Tests: tab-spec-bracket-only ----

(ert-deftest zettel-workspace-test-tab-spec-bracket-only-unselected-thinking ()
  "Bracket-only spec for :thinking unselected: bg/fg unspecified, bracket gets
thinking-red."
  (let ((spec (zettel-workspace--tab-spec-bracket-only :thinking nil)))
    (should (eq 'unspecified (plist-get spec :bg)))
    (should (eq 'unspecified (plist-get spec :fg)))
    (should (equal zettel-workspace--color-thinking-red (plist-get spec :bracket-bg)))
    (should (equal (zettel-workspace--tab-bar-legible-fg zettel-workspace--color-thinking-red)
                   (plist-get spec :bracket-fg)))))

(ert-deftest zettel-workspace-test-tab-spec-bracket-only-selected-thinking ()
  "Bracket-only spec for :thinking selected keeps THINKING-RED on the
bracket (owner ruling, 2026-10-01): a selected panels-closed tab shows its
status on [N] and the selection marker under its name."
  (let ((spec (zettel-workspace--tab-spec-bracket-only :thinking t)))
    (should (eq 'unspecified (plist-get spec :bg)))
    (should (eq 'unspecified (plist-get spec :fg)))
    (should (equal zettel-workspace--color-thinking-red (plist-get spec :bracket-bg)))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-bracket-only-unselected-has-no-underline ()
  "An UNSELECTED bracket-only spec carries no underline marker."
  (let ((spec (zettel-workspace--tab-spec-bracket-only :thinking nil)))
    (should-not (plist-member spec :underline))))

;;;; ---- Tests: tabline renders bracket-only spec when panels closed ----

;;;; ---- Tests: ws-state edge cases ----

;;;; ---- Tests: ws-set edge cases ----

;;;; ---- Tests: ws-clear-if-status edge cases ----

;;;; ---- Tests: ws-dir ----

(ert-deftest zettel-workspace-test-ws-dir-returns-project-dir ()
  "ws-dir should return the :project-dir value when set."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/home/user/project")
    (should (equal (zettel-workspace--ws-dir "ws1") "/home/user/project"))))

(ert-deftest zettel-workspace-test-ws-dir-errors-when-missing ()
  "ws-dir should signal an error when :project-dir is not set."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-dir "ws1") :type 'error)))

;;;; ---- Tests: align-buffer-to-ws-dir ----

(ert-deftest zettel-workspace-test-align-buffer-to-ws-dir-repoints ()
  "align-buffer-to-ws-dir sets the buffer's `default-directory' to :project-dir."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*align-test*")))
      (unwind-protect
          (progn
            (with-current-buffer buf (setq default-directory "/some/foreign/repo/"))
            (zettel-workspace--ws-put "ws1" :project-dir "/home/user/project")
            (zettel-workspace--align-buffer-to-ws-dir buf "ws1")
            (should (equal (buffer-local-value 'default-directory buf)
                           "/home/user/project/")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-align-buffer-to-ws-dir-trailing-slash ()
  "align-buffer-to-ws-dir appends a trailing slash to a slashless :project-dir."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*align-test*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir "/home/user/project")
            (zettel-workspace--align-buffer-to-ws-dir buf "ws1")
            (should (equal (buffer-local-value 'default-directory buf)
                           "/home/user/project/")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-align-buffer-to-ws-dir-noop-when-dir-missing ()
  "align-buffer-to-ws-dir leaves `default-directory' untouched when :project-dir is
unset."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*align-test*")))
      (unwind-protect
          (progn
            (with-current-buffer buf (setq default-directory "/some/foreign/repo/"))
            (zettel-workspace--align-buffer-to-ws-dir buf "ws1")
            (should (equal (buffer-local-value 'default-directory buf)
                           "/some/foreign/repo/")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-align-buffer-to-ws-dir-noop-when-buffer-dead ()
  "align-buffer-to-ws-dir is a silent no-op when the buffer is dead."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*align-test*")))
      (kill-buffer buf)
      (zettel-workspace--ws-put "ws1" :project-dir "/home/user/project")
      ;; Must not error on a dead buffer.
      (should-not (zettel-workspace--align-buffer-to-ws-dir buf "ws1")))))

;;;; ---- Tests: tab-spec ----

(ert-deftest zettel-workspace-test-tab-spec-unselected-known-state ()
  "tab-spec returns the :unselected plist from the palette for a known state."
  (let ((spec (zettel-workspace--tab-spec :thinking nil)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-thinking-red))
    (should (equal (plist-get spec :fg) (zettel-workspace--tab-bar-legible-fg zettel-workspace--color-thinking-red)))))

(ert-deftest zettel-workspace-test-tab-spec-selected-known-state ()
  "tab-spec returns the :selected plist from the palette for a known state:
the selection GREY on the whole entry (owner ruling, 2026-09-14, in
place of the state color) plus the selection underline."
  (let ((spec (zettel-workspace--tab-spec :done t)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-unknown-state-falls-back-to-default ()
  "tab-spec returns the default spec for states absent from the palette.
The numeral takes the foreground chosen against the BAR (the ground it is
drawn on now) rather than a fixed white, and the SELECTED default paints
the selection grey (owner ruling, 2026-09-14) with the underline as a
secondary selection mark."
  (let ((unsel (zettel-workspace--tab-spec :bogus nil))
        (sel   (zettel-workspace--tab-spec :bogus t)))
    (should (equal (plist-get unsel :bracket-fg)
                   (zettel-workspace--tab-bar-legible-fg)))
    (should (equal (plist-get sel :bg) zettel-workspace--color-selected-bg))
    (should (eq t (plist-get sel :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-nil-state-uses-default ()
  "tab-spec with nil state returns the default spec."
  (should (equal (plist-get (zettel-workspace--tab-spec nil nil) :bracket-fg)
                 (zettel-workspace--tab-bar-legible-fg))))

(ert-deftest zettel-workspace-test-tab-spec-permission-selected-no-face-override ()
  "The :permission :selected spec carries no :face-override: the selected
grey (owner ruling, 2026-09-14) and the underline are applied through the
existing :bg/:underline keys, no separate face-swap mechanism."
  (let ((spec (zettel-workspace--tab-spec :permission t)))
    (should-not (plist-get spec :face-override))))

(ert-deftest zettel-workspace-test-tab-spec-dead-has-a-blue-palette-row ()
  "The :dead state is BLUE on the tab bar unselected: it borrows init's
palette row.  Selected, it paints the selection grey like every other
row, not blue."
  (let ((unsel (zettel-workspace--tab-spec :dead nil))
        (sel   (zettel-workspace--tab-spec :dead t)))
    (should (equal (plist-get unsel :bg) zettel-workspace--color-init-blue))
    (should (equal (plist-get sel :bg) zettel-workspace--color-selected-bg))
    (should (eq t (plist-get sel :underline)))))

;;;; ---- Tests: selected tabs paint the selection grey end to end ----
;;
;; Owner ruling, 2026-09-14: the SELECTED tab's background is the lightish
;; grey `zettel-workspace--color-selected-bg', in place of its connection color,
;; on every row — the [N] bracket inherits `:bg' since the entry is one
;; color end to end, so the whole selected entry is grey.  The underline
;; is kept as a secondary marker.

(ert-deftest zettel-workspace-test-tab-spec-selected-severed-is-grey-not-blue ()
  "Selected :severed paints its name the selection grey, not the fault
blue, keeps the blue on its bracket, and carries the underline."
  (let ((spec (zettel-workspace--tab-spec :severed t)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should (equal (plist-get spec :bracket-bg) zettel-workspace--color-init-blue))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-init-takes-no-palette-row ()
  "A booting session has no palette row: it draws as an uncolored tab
\(owner ruling, 2026-10-13: an expected step, never a fault)."
  (should-not (assq :init zettel-workspace--tab-palette)))

(ert-deftest zettel-workspace-test-tab-spec-selected-thinking-is-grey-not-red ()
  "Selected :thinking paints the selection grey, not the thinking red."
  (let ((spec (zettel-workspace--tab-spec :thinking t)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-selected-ready-is-grey-not-green ()
  "Selected :ready paints the selection grey, not the done green."
  (let ((spec (zettel-workspace--tab-spec :ready t)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should-not (equal (plist-get spec :bg) zettel-workspace--color-done-green))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-selected-permission-is-grey-not-green ()
  "Selected :permission paints the selection grey, not the done green."
  (let ((spec (zettel-workspace--tab-spec :permission t)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-tab-spec-selected-foreground-clears-the-floor ()
  "Every armed row's SELECTED foreground clears the contrast floor against
the selection grey — the exact pairing the owner's change must not break."
  (dolist (state (mapcar #'car zettel-workspace--tab-palette))
    (let ((spec (zettel-workspace--tab-spec state t)))
      (should (>= (zettel-workspace-color-contrast-ratio (plist-get spec :fg)
                                                   (plist-get spec :bg))
                  zettel-workspace-tab-contrast-floor)))))

(ert-deftest zettel-workspace-test-tab-spec-unselected-carries-no-bracket-bg ()
  "The unselected look carries no :bracket-bg: the entry is ONE color end
to end, so the bracket inherits :bg in the renderer."
  (dolist (state '(:init :thinking :done :permission :ready))
    (should-not (plist-get (zettel-workspace--tab-spec state nil) :bracket-bg))))

(ert-deftest zettel-workspace-test-tab-spec-selected-bracket-is-the-unselected-ground ()
  "The selected look's bracket is the UNSELECTED look's ground and
foreground (owner ruling, 2026-10-01), for every state."
  (dolist (state '(:init :thinking :done :permission :ready))
    (let ((status (zettel-workspace--tab-spec state nil))
          (selected (zettel-workspace--tab-spec state t)))
      (should (equal (plist-get selected :bracket-bg) (plist-get status :bg)))
      (should (equal (plist-get selected :bracket-fg)
                     (or (plist-get status :bracket-fg) (plist-get status :fg)))))))

(ert-deftest zettel-workspace-test-render-tab-bracket-bg-applied ()
  "render-tab should use :bracket-bg for the bracket background when present."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-bg "#cc3333" :bracket-fg "white" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face nil))
         (bracket-pos (string-match "\\[" result))
         (face (get-text-property bracket-pos 'face result)))
    (should (equal (plist-get face :background) "#cc3333"))
    (should (equal (plist-get face :foreground) "white"))))

(ert-deftest zettel-workspace-test-render-tab-gap-sits-on-the-bar-over-a-distinct-bracket ()
  "The space after [N] is on the bar\='s own ground, never the bracket\='s or
the name\='s (owner ruling, 2026-10-18)."
  ;; Arrange
  (let* ((spec '(:bg "#22c55e" :fg "black" :bracket-bg "#a21caf" :bracket-fg "white" :weight bold))
         ;; Act
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face nil))
         (gap-pos (1+ (string-match "\\]" result))))
    ;; Assert
    (should (eq (plist-get (get-text-property gap-pos 'face result) :background) 'unspecified))))

(ert-deftest zettel-workspace-test-render-tab-gap-sits-on-the-bar-with-a-badge ()
  "With a badge, the space after [N] is still on the bar\='s ground and directly
precedes the name: the badge is drawn before [N] and splits nothing after it."
  ;; Arrange
  (let* ((spec '(:bg "#22c55e" :fg "black" :bracket-bg "#a21caf" :bracket-fg "white" :weight bold))
         ;; Act
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face "IMG"))
         (gap-pos (1+ (string-match "\\]" result)))
         (name-pos (string-match "ws1" result)))
    ;; Assert
    (should (eq (plist-get (get-text-property gap-pos 'face result) :background) 'unspecified))
    (should (= name-pos (1+ gap-pos)))))

(ert-deftest zettel-workspace-test-render-tab-bracket-bg-falls-back-to-bg ()
  "render-tab should fall back to :bg for bracket background when :bracket-bg is
absent."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face nil))
         (bracket-pos (string-match "\\[" result))
         (face (get-text-property bracket-pos 'face result)))
    (should (equal (plist-get face :background) "#c0c0c0"))))

;;;; ---- Tests: render-tab (spec-driven) ----

(ert-deftest zettel-workspace-test-render-tab-with-img-str ()
  "render-tab should include img-str when non-nil."
  (let* ((spec '(:bg unspecified :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face "IMG")))
    (should (string-match-p "IMG" result))
    (should (string-match-p "ws1" result))))

(ert-deftest zettel-workspace-test-render-tab-draws-the-badge-before-the-bracket ()
  "render-tab draws `<badge> [N] <name>\=': the badge run comes before [N],
one space from it, and [N] is one space from the name (owner request,
2026-10-13)."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face "IMG")))
    (should (string-match-p (regexp-quote " IMG [1] ws1") result))))

(ert-deftest zettel-workspace-test-render-tab-paints-nothing-between-the-badge-and-the-bracket ()
  "The space between the badge run and [N] carries no background, so the
entry\='s paint starts at [N]."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-bg "#a21caf" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face "IMG"))
         (space-pos (+ (string-match "IMG" result) 3)))
    (should (equal (substring result space-pos (1+ space-pos)) " "))
    (should (eq (plist-get (get-text-property space-pos 'face result) :background) 'unspecified))
    (should (equal (plist-get (get-text-property (1+ space-pos) 'face result) :background) "#a21caf"))))

(ert-deftest zettel-workspace-test-render-tab-empty-name ()
  "render-tab should handle an empty name string."
  (let* ((spec '(:bg unspecified :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "" spec "1" '+workspace-tab-face nil)))
    (should (string-match-p "\\[1\\]" result))))

(ert-deftest zettel-workspace-test-render-tab-selected-spec-bg ()
  "render-tab applies the spec :bg to the bracket face's background."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "#2a8c2a" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face nil))
         (pos (string-match "\\[1\\]" result))
         (face (get-text-property pos 'face result)))
    (should (equal (plist-get face :background) "#c0c0c0"))
    (should (equal (plist-get face :foreground) "#2a8c2a"))))

(ert-deftest zettel-workspace-test-render-tab-ends-with-unfaced-space ()
  "render-tab's last character is an unfaced space.
Without this terminator the name-face background bleeds to the row's
right edge via `extend_face_to_end_of_line'."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face nil))
         (last-idx (1- (length result))))
    (should (equal (substring result last-idx) " "))
    (should-not (get-text-property last-idx 'face result))))

(ert-deftest zettel-workspace-test-render-tab-ends-with-unfaced-space-with-img ()
  "render-tab's last character is an unfaced space even when img-str is supplied."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face "IMG"))
         (last-idx (1- (length result))))
    (should (equal (substring result last-idx) " "))
    (should-not (get-text-property last-idx 'face result))))

(ert-deftest zettel-workspace-test-render-tab-penultimate-is-faced-name-fill ()
  "The character immediately before the unfaced terminator is the
name-face's trailing padding fill — confirms the terminator was
appended *after* the faced fill, not merged into it."
  (let* ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" '+workspace-tab-face nil))
         (penultimate (- (length result) 2)))
    (should (equal (substring result penultimate (1+ penultimate)) " "))
    (should (eq (get-text-property penultimate 'face result)
                '+workspace-tab-face))))

;;;; ---- Tests: exactly one space between [N] and the name (owner ruling, 2026-09-13) ----
;;
;; One edge case per test.  The gap is measured off the rendered string
;; itself: everything between the bracket's closing `]' and the first
;; character of the name must be a single space.

(defun zettel-workspace-test--tab-gap (rendered name)
  "Return the substring of RENDERED between the bracket and NAME."
  (let ((close (1+ (string-match "\\]" rendered)))
        (name-pos (string-match (regexp-quote name) rendered)))
    (substring rendered close name-pos)))

(ert-deftest zettel-workspace-test-render-tab-plain-name-gap-is-one-space ()
  "A plain name is separated from [N] by exactly one space."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold)))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab "ws1" spec "3" '+workspace-tab-face nil)))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "ws1") " ")))))

(ert-deftest zettel-workspace-test-render-tab-leading-space-in-name-is-trimmed ()
  "A name the daemon hands over with leading whitespace still draws one space."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold)))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab "   ws1" spec "3" '+workspace-tab-face nil)))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "ws1") " ")))))

(ert-deftest zettel-workspace-test-render-tab-selected-gap-is-one-space ()
  "A SELECTED tab (spec carrying :underline) draws the same single space."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold
                :underline t)))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab "ws1" spec "3" '+workspace-tab-face nil)))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "ws1") " ")))))

(ert-deftest zettel-workspace-test-render-tab-unselected-gap-is-one-space ()
  "An UNSELECTED tab draws the same single space as a selected one."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold)))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab "ws1" spec "3" '+workspace-tab-face nil)))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "ws1") " ")))))

(ert-deftest zettel-workspace-test-render-tab-name-longer-than-the-fill-width ()
  "A name wider than the padding format's fill still draws one space."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
        (zettel-workspace-tab-name-padding " %-8s "))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab
                     "a-very-long-workspace-name" spec "3"
                     '+workspace-tab-face nil)))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "a-very-long-workspace-name")
                     " ")))))

(ert-deftest zettel-workspace-test-render-tab-name-shorter-than-the-fill-width ()
  "A name NARROWER than the fill keeps the fill, and still one space before it."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold))
        (zettel-workspace-tab-name-padding " %-8s "))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab "ws1" spec "3"
                                            '+workspace-tab-face nil)))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "ws1") " "))
      (should (equal (substring-no-properties rendered) " [3] ws1       ")))))

(ert-deftest zettel-workspace-test-render-tab-blank-badge-run-draws-one-space ()
  "A blank badge run reaching the renderer is treated as no badge at all."
  ;; Arrange
  (let ((spec '(:bg "#c0c0c0" :fg "black" :bracket-fg "blue" :weight bold)))
    ;; Act
    (let ((rendered (zettel-workspace--render-tab "ws1" spec "3"
                                            '+workspace-tab-face "  ")))
      ;; Assert
      (should (equal (zettel-workspace-test--tab-gap rendered "ws1") " ")))))

;;;; ---- Tests: bracket label is the index alone ----

;;;; ---- Tests: tab-face direct tests ----

(ert-deftest zettel-workspace-test-tab-face-nil-state-selected ()
  "tab-face with nil state SELECTED returns the selection-grey face spec
\(owner ruling, 2026-09-14), not this module\='s un-armed face: selection
now overrides the name face for every state, armed or not."
  (should-not (memq 'zettel-workspace-tab-unarmed (zettel-workspace--tab-face nil t)))
  (should (equal zettel-workspace--color-selected-bg
                 (plist-get (car (zettel-workspace--tab-face nil t)) :background))))

(ert-deftest zettel-workspace-test-tab-face-nil-state-unselected ()
  "tab-face with nil state and unselected names this module\='s OWN un-armed
face, not Doom\='s `+workspace-tab-face\='.  That one inherits both its colors
from the frame, which is why an un-armed tab drew black glyphs on
`#14141a\=' — the one appearance in the palette with no pairing at all."
  (should (memq 'zettel-workspace-tab-unarmed (zettel-workspace--tab-face nil nil))))

;;;; ---- Tests: selection overrides the arm's face with the selection grey ----

(ert-deftest zettel-workspace-test-tab-face-selected-overrides-the-arm-face ()
  "A SELECTED armed tab takes the selection-grey face spec, not its ARM's
face (owner ruling, 2026-09-14): the grey now wins over the connection
color for the name region too, and the underline (added by the renderer)
is the secondary marker."
  ;; Arrange / Act / Assert
  (should-not (eq (zettel-workspace--tab-face :ready t) 'zettel-workspace-tab-ready))
  (should (equal zettel-workspace--color-selected-bg
                 (plist-get (car (zettel-workspace--tab-face :ready t)) :background))))

(ert-deftest zettel-workspace-test-tab-face-unselected-armed-takes-the-arm-face ()
  "An UNSELECTED tab with an arm still takes that arm's own face,
untouched by the selection override."
  ;; Arrange / Act / Assert
  (should (eq (zettel-workspace--tab-face :ready nil) 'zettel-workspace-tab-ready)))

(ert-deftest zettel-workspace-test-tab-face-depends-on-selection ()
  "EVERY arm now gives a DIFFERENT face selected vs. unselected: selected
is the selection-grey spec, unselected is the arm's own face — the shape
that would break silently if the grey override were ever dropped."
  ;; Arrange
  (dolist (arm (cons nil (mapcar #'car zettel-workspace--tab-palette)))
    ;; Act / Assert
    (should-not (equal (zettel-workspace--tab-face arm t)
                       (zettel-workspace--tab-face arm nil)))))

(ert-deftest zettel-workspace-test-tab-face-selected-foreground-clears-the-floor ()
  "The selection-grey face spec\='s foreground clears the contrast floor
against the selection grey, for every arm."
  (dolist (arm (cons nil (mapcar #'car zettel-workspace--tab-palette)))
    (let ((face-spec (car (zettel-workspace--tab-face arm t))))
      (should (>= (zettel-workspace-color-contrast-ratio
                   (plist-get face-spec :foreground)
                   (plist-get face-spec :background))
                  zettel-workspace-tab-contrast-floor)))))

;;;; ---- Tests: the un-armed tab's ground and its legibility ----
;;
;; TWO rules, one edge case per test.  An UNSELECTED tab's ground is the TAB
;; BAR's own background, read off the `tab-bar' face, so the tab sits flush on
;; the bar; and the text drawn on that ground clears
;; `zettel-workspace-tab-contrast-floor' against it, whatever color the bar is.
;;
;; The second rule is the one the un-armed tab used to break outright: it
;; stated neither half of its pair and drew black glyphs on `#14141a' (about
;; 1.06:1) with a white numeral on `#d9d9d9' (about 1.3:1) on a headless
;; sandbox frame.  The stated dark grey that first answered it is GONE — an
;; unselected tab that paints its own ground is a ground the bar does not
;; have — so the tests that held that grey clear of the state colors and of
;; the selection grey went with it: there is no such constant to hold, and
;; the color a THEME gives its own tab bar is not this module's to constrain.

(defmacro zettel-workspace-test--with-tab-bar-background (color &rest body)
  "Run BODY with the `tab-bar' face's background set to COLOR, then restore it.
This is how a THEMED frame is reached from a batch run: the readers under
test ask the live frame what the bar is, so the only way to test another
theme's answer is to give the frame another answer."
  (declare (indent 1))
  `(let ((zettel-workspace-test--saved-bar-bg
          (face-attribute 'tab-bar :background nil nil)))
     (unwind-protect
         (progn (set-face-attribute 'tab-bar nil :background ,color)
                ,@body)
       (set-face-attribute 'tab-bar nil
                           :background zettel-workspace-test--saved-bar-bg))))

(ert-deftest zettel-workspace-test-contrast-ratio-of-a-color-with-itself-is-one ()
  "Two identical colors have a contrast ratio of 1, the floor of the scale."
  ;; Arrange / Act
  (let ((ratio (zettel-workspace-color-contrast-ratio "#4a4a4a" "#4a4a4a")))
    ;; Assert
    (should (< (abs (- ratio 1.0)) 0.0001))))

(ert-deftest zettel-workspace-test-contrast-ratio-of-black-on-white-is-twenty-one ()
  "Black on white is 21:1, the ceiling of the scale."
  ;; Arrange / Act
  (let ((ratio (zettel-workspace-color-contrast-ratio "black" "white")))
    ;; Assert
    (should (< (abs (- ratio 21.0)) 0.01))))

(ert-deftest zettel-workspace-test-contrast-ratio-is-symmetric ()
  "Which color is the foreground does not change how readable the pair is."
  ;; Arrange / Act
  (let ((forward (zettel-workspace-color-contrast-ratio "white" "#4a4a4a"))
        (reverse (zettel-workspace-color-contrast-ratio "#4a4a4a" "white")))
    ;; Assert
    (should (< (abs (- forward reverse)) 0.0001))))

(ert-deftest zettel-workspace-test-contrast-ratio-of-an-unresolvable-color-is-an-error ()
  "A color Emacs cannot read is refused, never guessed at: a luminance
invented here would let an illegible pair pass this very check."
  ;; Arrange / Act / Assert
  (should-error (zettel-workspace-color-contrast-ratio "not-a-color-at-all" "white")))

(ert-deftest zettel-workspace-test-unselected-ground-is-the-tab-bar-background ()
  "An UNSELECTED un-armed tab\='s background is the bar\='s own background.
This is the ruling the stated grey was replaced by: the tab is flush on
the bar, so the only thing separating the two is the text."
  ;; Arrange
  (let ((spec (plist-get (zettel-workspace--tab-default) :unselected)))
    ;; Act / Assert
    (should (equal (plist-get spec :bg)
                   (face-background 'tab-bar nil t)))))

(ert-deftest zettel-workspace-test-selected-default-ground-is-the-selection-grey ()
  "The SELECTED default tab paints the selection grey (owner ruling,
2026-09-14), unlike the unselected one which still sits flush on the
bar: the owner's grey wins for the selected tab even when the state has
no palette row of its own."
  ;; Arrange
  (let ((spec (plist-get (zettel-workspace--tab-default) :selected)))
    ;; Act / Assert
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should-not (equal (plist-get spec :bg) (zettel-workspace--tab-bar-background)))
    (should (eq t (plist-get spec :underline)))))

(ert-deftest zettel-workspace-test-selected-default-foreground-clears-the-floor ()
  "The SELECTED default tab's foreground clears the contrast floor
against the selection grey."
  ;; Arrange
  (let ((spec (plist-get (zettel-workspace--tab-default) :selected)))
    ;; Act / Assert
    (should (>= (zettel-workspace-color-contrast-ratio (plist-get spec :fg)
                                                 (plist-get spec :bg))
                zettel-workspace-tab-contrast-floor))))

(ert-deftest zettel-workspace-test-unselected-foreground-clears-the-floor-on-a-dark-bar ()
  "On a DARK themed bar the chosen foreground still clears the floor.
`#14141a\=' is the frame the illegible tab was measured on, where an
inherited foreground drew black on near-black at about 1.06:1."
  ;; Arrange
  (zettel-workspace-test--with-tab-bar-background "#14141a"
    ;; Act
    (let* ((bg (zettel-workspace--tab-bar-background))
           (fg (zettel-workspace--tab-bar-legible-fg bg)))
      ;; Assert
      (should (>= (zettel-workspace-color-contrast-ratio fg bg)
                  zettel-workspace-tab-contrast-floor)))))

(ert-deftest zettel-workspace-test-unselected-foreground-clears-the-floor-on-a-light-bar ()
  "On a LIGHT themed bar the chosen foreground still clears the floor.
`#d9d9d9\=' is the bar the un-armed numeral was drawn white on, at about
1.3:1 — the same defect from the other end of the scale."
  ;; Arrange
  (zettel-workspace-test--with-tab-bar-background "#d9d9d9"
    ;; Act
    (let* ((bg (zettel-workspace--tab-bar-background))
           (fg (zettel-workspace--tab-bar-legible-fg bg)))
      ;; Assert
      (should (>= (zettel-workspace-color-contrast-ratio fg bg)
                  zettel-workspace-tab-contrast-floor)))))

(ert-deftest zettel-workspace-test-unselected-foreground-clears-the-floor-with-no-theme ()
  "With NO theme loaded the chosen foreground clears the floor as well.
This is the sandbox frame the headless suite runs on, where `tab-bar\=' falls
through to its own defface and the whole defect first appeared."
  ;; Arrange / Act
  (let* ((bg (zettel-workspace--tab-bar-background))
         (fg (zettel-workspace--tab-bar-legible-fg bg)))
    ;; Assert
    (should (>= (zettel-workspace-color-contrast-ratio fg bg)
                zettel-workspace-tab-contrast-floor))))

(ert-deftest zettel-workspace-test-a-bar-with-no-resolvable-background-is-an-error ()
  "A bar this frame cannot resolve is refused, never guessed at: a color
invented here would let an illegible pair pass the floor check."
  ;; Arrange / Act / Assert
  (zettel-workspace-test--with-tab-bar-background 'unspecified
    (should-error (zettel-workspace--tab-bar-background))))

(ert-deftest zettel-workspace-test-default-spec-unselected-bracket-meets-the-contrast-floor ()
  "The default spec's unselected NUMERAL is readable on its own background.
It was white over an inherited
background, which resolved to about 1.3:1 on a headless sandbox frame."
  ;; Arrange
  (let* ((spec (plist-get (zettel-workspace--tab-default) :unselected))
         (bg   (or (plist-get spec :bracket-bg) (plist-get spec :bg)))
         (fg   (plist-get spec :bracket-fg)))
    ;; Act / Assert
    (should (>= (zettel-workspace-color-contrast-ratio fg bg)
                zettel-workspace-tab-contrast-floor))))

(ert-deftest zettel-workspace-test-default-spec-unselected-name-meets-the-contrast-floor ()
  "The default spec's unselected NAME region is readable on its background."
  ;; Arrange
  (let ((spec (plist-get (zettel-workspace--tab-default) :unselected)))
    ;; Act / Assert
    (should (>= (zettel-workspace-color-contrast-ratio (plist-get spec :fg)
                                                 (plist-get spec :bg))
                zettel-workspace-tab-contrast-floor))))

(ert-deftest zettel-workspace-test-default-spec-selected-bracket-meets-the-contrast-floor ()
  "The SELECTED half of the default spec was already a stated pair, and it
is held to the same number so a later edit cannot quietly break it."
  ;; Arrange
  (let* ((spec (plist-get (zettel-workspace--tab-default) :selected))
         (bg   (or (plist-get spec :bracket-bg) (plist-get spec :bg)))
         (fg   (plist-get spec :bracket-fg)))
    ;; Act / Assert
    (should (>= (zettel-workspace-color-contrast-ratio fg bg)
                zettel-workspace-tab-contrast-floor))))

(ert-deftest zettel-workspace-test-a-hex-color-is-measured-by-its-digits-not-the-display ()
  "A `#rrggbb' color's luminance is its own, whatever the display: a batch
run rounds `#0891b2' to pure cyan through `color-name-to-rgb', and white on
that measured 1.25:1 where the declared turquoise is about 3.7:1."
  ;; Act
  (let ((ratio (zettel-workspace-color-contrast-ratio "white" "#0891b2")))
    ;; Assert
    (should (< 3.6 ratio 3.8))))

(ert-deftest zettel-workspace-test-every-palette-row-unselected-pair-meets-the-contrast-floor ()
  "EVERY armed row is held to the same floor as the un-armed one, so the
rule is the palette's rather than one row's exception."
  ;; Arrange
  (dolist (row zettel-workspace--tab-palette)
    (let ((spec (plist-get (cdr row) :unselected)))
      ;; Act / Assert
      (should (>= (zettel-workspace-color-contrast-ratio (plist-get spec :fg)
                                                   (plist-get spec :bg))
                  zettel-workspace-tab-contrast-floor)))))

(ert-deftest zettel-workspace-test-unarmed-face-takes-the-bar-background ()
  "The face the renderer puts on an un-armed name run resolves to the BAR\='s
background, because it inherits `tab-bar\=' for exactly that half."
  ;; Arrange / Act / Assert
  (should (equal (face-background 'tab-bar nil t)
                 (face-background 'zettel-workspace-tab-unarmed nil t))))

(ert-deftest zettel-workspace-test-unarmed-name-face-states-the-chosen-foreground ()
  "The spec the renderer draws the name run with states the foreground
chosen against the bar, rather than inheriting one from the frame — the
inherited foreground is the whole defect."
  ;; Arrange / Act
  (let ((face (zettel-workspace--tab-face nil nil)))
    ;; Assert
    (should (equal (zettel-workspace--tab-bar-legible-fg)
                   (plist-get (car face) :foreground)))))

(ert-deftest zettel-workspace-test-an-armed-unselected-tab-keeps-its-arm-color ()
  "An ARMED unselected tab is untouched by the flush-on-the-bar rule: its
name run is still the arm\='s own face, so the arm\='s color is what the
user sees."
  ;; Arrange / Act / Assert
  (should (eq 'zettel-workspace-tab-thinking (zettel-workspace--tab-face :thinking nil))))

(ert-deftest zettel-workspace-test-an-armed-unselected-tab-keeps-its-arm-background ()
  "The same armed tab\='s spec still states the arm\='s color as its ground,
not the bar\='s."
  ;; Arrange / Act / Assert
  (should (equal zettel-workspace--color-thinking-red
                 (plist-get (zettel-workspace--tab-spec :thinking nil) :bg))))

(ert-deftest zettel-workspace-test-a-bracket-only-tab-name-takes-the-unarmed-face ()
  "A workspace whose full-tab color is suppressed — panels dismissed, or a
`:ready' view acknowledged — draws its NAME with the un-armed face while
its bracket keeps the arm's color.  That is the exact path the illegible
tab was reached by."
  ;; Arrange / Act / Assert
  (should (memq 'zettel-workspace-tab-unarmed (zettel-workspace--tab-face nil nil))))

;;;; ---- Tests: render-tab-entry edge cases ----

(ert-deftest zettel-workspace-test-render-tab-entry-selected-bracket-keeps-status-and-name-is-grey ()
  "A rendered SELECTED tab's [N] bracket keeps its STATUS color and only its
name carries the selection grey (owner ruling, 2026-10-01, replacing the
2026-09-14 all-grey look), exercised end to end through the real renderer."
  ;; Arrange
  (let* ((state :thinking)
         (spec  (zettel-workspace--tab-spec state t))
         (face  (zettel-workspace--tab-face state t))
         (result (zettel-workspace--render-tab "ws1" spec "1" face nil))
         (bracket-pos (string-match "\\[" result))
         (name-pos (string-match "ws1" result))
         (bracket-face (get-text-property bracket-pos 'face result))
         (name-face (get-text-property name-pos 'face result)))
    ;; Act / Assert
    (should (equal zettel-workspace--color-thinking-red
                   (plist-get bracket-face :background)))
    (should (equal zettel-workspace--color-selected-bg
                   (plist-get (nth 1 name-face) :background)))))

(defmacro zettel-workspace-test-status--with-unread-entry (state unread-end &rest body)
  "Run BODY with tab \"ws1\" drawing STATE, its row carrying UNREAD-END as the
unread-turn-end marker's turn end (nil for no marker)."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'zettel-workspace--ws-display-state) (lambda (_) ,state))
             ((symbol-function 'zettel-workspace--ws-bracket-state) (lambda (_) :idle-async))
             ((symbol-function 'zettel-workspace-roster-idle-async-unread-for-ws) (lambda (_) ,unread-end))
             ((symbol-function 'zettel-workspace--tab-badge-str) (lambda (&rest _) nil)))
     ,@body))

(ert-deftest zettel-workspace-test-tab-name-state-takes-the-unread-turn-end ()
  "A FULL idle_async tab over an unread turn end draws its name in that turn end's
state."
  (dolist (end '(:done :interrupted :turn-failed))
    (cl-letf (((symbol-function 'zettel-workspace-roster-idle-async-unread-for-ws) (lambda (_) end)))
      (should (eq (zettel-workspace--tab-name-state "ws1" :idle-async) end)))))

(ert-deftest zettel-workspace-test-tab-name-state-keeps-idle-async-once-read ()
  "A FULL idle_async tab with no unread turn end keeps the idle_async state."
  (cl-letf (((symbol-function 'zettel-workspace-roster-idle-async-unread-for-ws) (lambda (_) nil)))
    (should (eq (zettel-workspace--tab-name-state "ws1" :idle-async) :idle-async))))

(ert-deftest zettel-workspace-test-tab-name-state-leaves-a-partial-tab-alone ()
  "A PARTIAL tab (nil display state) keeps its uncolored name whatever the marker."
  (cl-letf (((symbol-function 'zettel-workspace-roster-idle-async-unread-for-ws) (lambda (_) :done)))
    (should-not (zettel-workspace--tab-name-state "ws1" nil))))

(ert-deftest zettel-workspace-test-render-tab-entry-unread-turn-end-greens-the-name-only ()
  "An idle_async tab over an unread done reads yellow `[N]\=' then a green name
\(owner request, 2026-10-20)."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-unread-entry :idle-async :done
      ;; Act
      (let* ((result (zettel-workspace--render-tab-entry "ws1" "other" 1))
             (bracket-pos (string-match "\\[" result))
             (name-pos (string-match "ws1" result)))
        ;; Assert
        (should (equal (plist-get (get-text-property bracket-pos 'face result) :background)
                       zettel-workspace--color-idle-async-yellow))
        (should (eq (get-text-property name-pos 'face result)
                    (zettel-workspace--tab-face :done nil)))))))

(ert-deftest zettel-workspace-test-render-tab-entry-read-idle-async-is-yellow-throughout ()
  "An idle_async tab whose result is read draws its name in the idle_async face."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-unread-entry :idle-async nil
      ;; Act
      (let* ((result (zettel-workspace--render-tab-entry "ws1" "other" 1))
             (name-pos (string-match "ws1" result)))
        ;; Assert
        (should (eq (get-text-property name-pos 'face result)
                    (zettel-workspace--tab-face :idle-async nil)))))))

(ert-deftest zettel-workspace-test-render-tab-entry-selected-unread-turn-end-keeps-the-selection-name ()
  "A SELECTED idle_async tab draws the same name face with or without the marker."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((name-face (lambda (unread-end)
                       (zettel-workspace-test-status--with-unread-entry :idle-async unread-end
                         (let ((result (zettel-workspace--render-tab-entry "ws1" "ws1" 1)))
                           (get-text-property (string-match "ws1" result) 'face result))))))
      ;; Act / Assert
      (should (equal (funcall name-face :done) (funcall name-face nil))))))

(ert-deftest zettel-workspace-test-render-tab-entry-selected-foreground-clears-the-floor ()
  "A rendered SELECTED tab's bracket and name foregrounds both clear
`zettel-workspace-tab-contrast-floor' against the selection grey."
  ;; Arrange
  (let* ((state :thinking)
         (spec  (zettel-workspace--tab-spec state t))
         (face  (zettel-workspace--tab-face state t))
         (result (zettel-workspace--render-tab "ws1" spec "1" face nil))
         (bracket-pos (string-match "\\[" result))
         (name-pos (string-match "ws1" result))
         (bracket-face (get-text-property bracket-pos 'face result))
         (name-face (get-text-property name-pos 'face result)))
    ;; Act / Assert
    (should (>= (zettel-workspace-color-contrast-ratio
                 (plist-get bracket-face :foreground)
                 (plist-get bracket-face :background))
                zettel-workspace-tab-contrast-floor))
    (should (>= (zettel-workspace-color-contrast-ratio
                 (plist-get (nth 1 name-face) :foreground)
                 (plist-get (nth 1 name-face) :background))
                zettel-workspace-tab-contrast-floor))))

;;;; ---- Tests: tabline-advice edge cases ----

(ert-deftest zettel-workspace-test-tabline-advice-empty-names ()
  "tabline-advice with an empty names list should return an empty string."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--tabline-space-toggle nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1")))
        (let ((result (zettel-workspace--tabline-advice '())))
          (should (equal result "")))))))

(ert-deftest zettel-workspace-test-tabline-rendered-entries-paint-the-daemons-numbers ()
  "Each tab is painted the daemon's number, so a tab held for its open leaves a
gap."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-roster--tab-numbers '(("a" . 1) ("held" . 2) ("c" . 3))))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
                ((symbol-function 'zettel-workspace--render-tab-entry)
                 (lambda (name _current number) (format "%s=%d" name number))))
        (should (equal (zettel-workspace--tabline-rendered-entries '("a" "c")) '("a=1" "c=3")))))))

(ert-deftest zettel-workspace-test-tabline-rendered-entries-draw-an-unnumbered-tab-with-no-number ()
  "A tab the narrowed keys leave unnumbered is still drawn, handed no number."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-roster--tab-numbers '(("b" . 1)))
          (zettel-workspace-roster--unnumbered-tabs '("a")))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
                ((symbol-function 'zettel-workspace--render-tab-entry)
                 (lambda (name _current number) (format "%s=%S" name number))))
        (should (equal (zettel-workspace--tabline-rendered-entries '("a" "b")) '("a=nil" "b=1")))))))

(ert-deftest zettel-workspace-test-render-tab-entry-of-an-unnumbered-tab-draws-an-empty-bracket ()
  "An unnumbered tab draws its bracket with no number in it, and its name."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-display-state) (lambda (_) :done))
              ((symbol-function 'zettel-workspace-roster-row-for-ws) (lambda (_) nil))
              ((symbol-function 'zettel-workspace-status-attention-visible-p) (lambda (_) nil)))
      ;; Act
      (let ((result (substring-no-properties (zettel-workspace--render-tab-entry "ws1" "other" nil))))
        ;; Assert
        (should (string-match-p (concat (regexp-quote (format zettel-workspace-tab-bracket-format ""))
                                        " ws1")
                                result))))))

;;;; ---- Tests: tabline space toggle ----

(ert-deftest zettel-workspace-test-tabline-cache-buster-is-invisible ()
  "The toggled cache-buster is a single `invisible'-propertized space.
It must change the string's CONTENTS (the repaint cache compares with
`equal', which ignores text properties) while contributing zero
rendered width — a visible-width tick can push the tabline across a
row-wrap threshold and set off the tab-bar-height/frame-resize
livelock."
  (let ((zettel-workspace--tabline-space-toggle t))
    (let ((buster (zettel-workspace--tabline-cache-buster)))
      (should (equal buster " "))
      (should (get-text-property 0 'invisible buster))))
  (let ((zettel-workspace--tabline-space-toggle nil))
    (should (equal (zettel-workspace--tabline-cache-buster) ""))))

(ert-deftest zettel-workspace-test-force-tab-bar-redraw-preserves-fixed-height ()
  "A repaint invalidates tab data without invoking Emacs's line recalculator.
On Emacs 30.2 `tab-bar--update-tab-bar-lines' sets every frame and the
future-frame default to one line when `tab-bar-show' is t.  The fixed
line-count contract therefore requires the redraw path never to call it."
  ;; Arrange
  (let ((zettel-workspace--tabline-space-toggle nil)
        (zettel-workspace--tabbar-observation-states
         (make-hash-table :test #'eq))
        (zettel-workspace--tabbar-diagnostic-until nil)
        (tabs-set nil)
        (mode-line-forced nil))
    (cl-letf (((symbol-function 'tab-bar-tabs)
               (lambda () '(current-tabs)))
              ((symbol-function 'tab-bar-tabs-set)
               (lambda (&rest args) (setq tabs-set args)))
              ((symbol-function 'tab-bar--update-tab-bar-lines)
               (lambda (&rest _)
                 (error "redraw must not recalculate tab-bar line count")))
              ((symbol-function 'force-mode-line-update)
               (lambda (&optional all)
                 (setq mode-line-forced all)))
              ((symbol-function 'selected-frame) (lambda () 'frame-a))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter)
                 (pcase parameter
                   ('tab-bar-lines 2)
                   ('tab-bar-lines-keep-state t))))
              ((symbol-function 'zettel-workspace--ws-current-name)
               (lambda () "ws"))
              ((symbol-function 'zettel-workspace--ws-known-p)
               (lambda (_ws) t))
              ((symbol-function 'zettel-workspace--emit-log-verbose) #'ignore))
      ;; Act
      (zettel-workspace--force-tab-bar-redraw)
      ;; Assert
      (should zettel-workspace--tabline-space-toggle)
      (should (equal tabs-set '((current-tabs))))
      (should mode-line-forced))))

;;;; ---- Tests: workspace-tabline-formatted (extracted from the personal config) ----

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-alternates-across-toggle ()
  "Consecutive renders with opposite toggle values produce different strings.
This is the core cache-bust property of the alternating-space hack — Emacs's
tab-bar caches on string equality, so the format function must return strings
that differ each tick or no repaint happens."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-list-names) (lambda () '("ws1" "ws2")))
              ((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'frame-width) (lambda () 80)))
      (let* ((zettel-workspace--tabline-space-toggle nil)
             (r-off (zettel-workspace-workspace-tabline-formatted))
             (zettel-workspace--tabline-space-toggle t)
             (r-on (zettel-workspace-workspace-tabline-formatted)))
        (should (stringp r-off))
        (should (stringp r-on))
        (should-not (equal r-off r-on))
        ;; Toggle-on is exactly one space longer than toggle-off — the
        ;; only delta is the trailing-space append, not anything else.
        (should (= (1+ (length r-off)) (length r-on)))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-toggle-on-appends-one-extra-trailing-space ()
  "When the toggle is non-nil, the result has one MORE trailing space than
when the toggle is nil; rendering and join already contribute some trailing
whitespace from the unfaced terminators in `zettel-workspace--render-tab' and
`zettel-workspace--join-tabline-rows', and the toggle layers exactly one more."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-list-names) (lambda () '("ws1")))
              ((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'frame-width) (lambda () 80)))
      (let* ((zettel-workspace--tabline-space-toggle nil)
             (off (zettel-workspace-workspace-tabline-formatted))
             (zettel-workspace--tabline-space-toggle t)
             (on (zettel-workspace-workspace-tabline-formatted)))
        (should (string-suffix-p " " on))
        (should (string-suffix-p (concat off " ") on))
        ;; The extra space is the zero-width cache-buster, not a
        ;; visible-width tick that could re-wrap the row.
        (should (get-text-property (1- (length on)) 'invisible on))))))

(defmacro zettel-workspace-test--with-eight-registered-workspaces (&rest body)
  "Run BODY with ws-one..ws-eight registered and ws-five current.
Registers each workspace via `zettel-workspace--ws-put' AND lists it in
`persp-names-cache' so `zettel-workspace--ws-list-names' (which intersects
the two) actually returns them, unlike a bare `+workspace-list-names'
mock."
  `(let ((names '("ws-one" "ws-two" "ws-three" "ws-four"
                  "ws-five" "ws-six" "ws-seven" "ws-eight")))
     (dolist (n names)
       (zettel-workspace--ws-put n :project-dir (concat "/tmp/" n)))
     (let ((persp-names-cache names))
       (cl-letf (((symbol-function '+workspace-current-name)
                  (lambda () "ws-five")))
         ,@body))))

(defun zettel-workspace-test-status--visible (line)
  "Return LINE's characters that are not `invisible', without properties.
The formatter's render key and cache-buster are invisible runs, so a
test about what the bar SHOWS reads only the rest."
  (apply #'string
         (cl-loop for i below (length line)
                  unless (get-text-property i 'invisible line)
                  collect (aref line i))))

(ert-deftest zettel-workspace-test-status-visible-drops-invisible-runs ()
  "The visible-text helper drops exactly the `invisible' characters."
  (should (equal (zettel-workspace-test-status--visible
                  (concat (propertize "7" 'invisible t) "ab" (propertize " " 'invisible t)))
                 "ab")))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-is-one-row ()
  "The segment is exactly ONE row: the fixed one-row count is what keeps
the tab-bar's pixel height constant."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-list-names) (lambda () '("ws1" "ws2")))
              ((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'frame-width) (lambda () 80)))
      (let ((zettel-workspace--tabline-space-toggle nil))
        (should (= 0 (cl-count ?\n (zettel-workspace-workspace-tabline-formatted))))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-pads-an-empty-row ()
  "With no tabs the one row is blank-padded to the full line width.
A zero-length line would not occupy the pixel row the pinned
`tab-bar-lines' reserves for it."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-tabline-names) (lambda () nil))
              ((symbol-function '+workspace-current-name) (lambda () nil))
              ((symbol-function 'frame-width) (lambda () 80)))
      (let* ((zettel-workspace--tabline-space-toggle nil)
             (line (zettel-workspace-test-status--visible
                    (zettel-workspace-workspace-tabline-formatted))))
        ;; 79 pad columns plus the join's unfaced terminator.
        (should (string-blank-p line))
        (should (= 80 (length line)))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-draws-the-newest-turns ()
  "Tabs that do not all fit are filtered to those whose turns most recently
started or ended, drawn in the bar's order behind a trailing count."
  ;; Arrange: six tabs at a 40-column frame overflow the line.
  (zettel-workspace-test--with-clean-state
    (let ((names '("alpha" "bravo" "charlie" "delta" "echo" "foxtrot"))
          (ranks '(("alpha" . 10) ("bravo" . 60) ("charlie" . 20)
                   ("delta" . 50) ("echo" . 30) ("foxtrot" . 40))))
      (cl-letf (((symbol-function 'zettel-workspace--ws-tabline-names) (lambda () names))
                ((symbol-function '+workspace-current-name) (lambda () "alpha"))
                ((symbol-function 'frame-width) (lambda () 40))
                ((symbol-function 'zettel-workspace-roster-drawn-tab-numbers)
                 (lambda (ns) (number-sequence 1 (length ns))))
                ((symbol-function 'zettel-workspace-roster-last-turn-boundary-ms)
                 (lambda (ws) (cdr (assoc ws ranks)))))
        (let ((zettel-workspace--tabline-space-toggle nil))
          ;; Act
          (let ((visible (string-trim (zettel-workspace-test-status--visible
                                       (zettel-workspace-workspace-tabline-formatted)))))
            ;; Assert: bravo (60) then delta (50), in bar order, the rest counted.
            (should (string-match-p "bravo .*delta .*\\+[0-9]+\\'" visible))
            (dolist (omitted '("alpha" "charlie" "echo"))
              (should-not (string-search omitted visible)))))))))

;;;; ---- Tests: the render key (structural repaint identity) ----

(ert-deftest zettel-workspace-test-tabline-render-key-advances-when-only-a-face-changes ()
  "Two renders equal in content but different in face get DIFFERENT keys.
This is the whole point: the tab bar's C-side items cache compares with
`equal', which ignores faces, so a face-only arm change must be made a
content change or it is never repainted."
  ;; Arrange
  (let ((zettel-workspace--tabline-render-identities (make-hash-table :test 'eq))
        (red (propertize "[1] ws " 'face '(:background "#cc3333")))
        (green (propertize "[1] ws " 'face '(:background "#1a7a1a"))))
    ;; Act
    (let ((first (zettel-workspace--tabline-render-key red 'frame-a))
          (second (zettel-workspace--tabline-render-key green 'frame-a)))
      ;; Assert
      (should (equal red green))
      (should-not (equal first second))
      (should (get-text-property 0 'invisible first))
      (should (get-text-property 0 'invisible second)))))

(ert-deftest zettel-workspace-test-tabline-render-key-holds-when-the-render-is-identical ()
  "An identical render keeps its key, so an unchanged bar is not repainted."
  ;; Arrange
  (let ((zettel-workspace--tabline-render-identities (make-hash-table :test 'eq))
        (render (propertize "[1] ws " 'face '(:background "#cc3333"))))
    ;; Act
    (let ((first (zettel-workspace--tabline-render-key render 'frame-a))
          (second (zettel-workspace--tabline-render-key
                   (propertize "[1] ws " 'face '(:background "#cc3333"))
                   'frame-a)))
      ;; Assert
      (should (equal first second)))))

(ert-deftest zettel-workspace-test-tabline-render-key-is-per-frame ()
  "Each frame keeps its own generation, so two frames rendering
differently do not thrash each other's identity."
  ;; Arrange
  (let ((zettel-workspace--tabline-render-identities (make-hash-table :test 'eq))
        (a (propertize "a" 'face 'bold))
        (b (propertize "b" 'face 'bold)))
    ;; Act
    (zettel-workspace--tabline-render-key a 'frame-a)
    (zettel-workspace--tabline-render-key b 'frame-b)
    (let ((a-again (zettel-workspace--tabline-render-key a 'frame-a)))
      ;; Assert
      (should (equal a-again (propertize "1" 'invisible t))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-changes-content-when-the-arm-changes ()
  "The drawn string differs by CONTENT, not only by face, across an arm change.
Same workspaces, same toggle, same selection; only the roster arm moved.
If the two strings were `equal' the tab bar would keep painting the old
arm until the repaint heartbeat's next tick.

\"ws1\" is deliberately UNSELECTED here (current name is a different,
absent workspace): a SELECTED tab now paints the owner's selection grey
regardless of arm (2026-09-14 ruling), so its rendered string is
IDENTICAL across an arm change by design — that is covered separately by
the selected-tab tests above, and would falsify this test's premise if
exercised on the selected tab instead."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (let ((persp-names-cache '("ws1"))
          (zettel-workspace--tabline-space-toggle nil)
          (arm :thinking))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "current-ws"))
                ((symbol-function 'frame-width) (lambda () 80))
                ;; Before the roster's first push the registered names are drawn.
                ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-display-state)
                 (lambda (_ws) arm)))
        ;; Act
        (progn
          (let ((thinking (zettel-workspace-workspace-tabline-formatted)))
            (setq arm :done)
            (let ((done (zettel-workspace-workspace-tabline-formatted)))
              ;; Assert: the visible characters are identical, the string is not.
              (should (equal (zettel-workspace-test-status--visible thinking)
                             (zettel-workspace-test-status--visible done)))
              (should-not (equal thinking done)))))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-selected-tab-shows-arm-change ()
  "A SELECTED tab's drawn string CHANGES across an arm change (owner ruling,
2026-10-01): its [N] bracket keeps the status color, so the tab the user is
standing in still says when its status moves."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (let ((persp-names-cache '("ws1"))
          (zettel-workspace--tabline-space-toggle nil)
          (arm :thinking))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'frame-width) (lambda () 80))
                ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-display-state)
                 (lambda (_ws) arm)))
        ;; Act
        (let ((thinking (zettel-workspace-workspace-tabline-formatted)))
          (setq arm :done)
          (let ((done (zettel-workspace-workspace-tabline-formatted)))
            ;; Assert
            (should-not (equal-including-properties thinking done))))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-keeps-content-when-nothing-changed ()
  "Two renders of an unchanged world are `equal', so no repaint is forced."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (let ((persp-names-cache '("ws1"))
          (zettel-workspace--tabline-space-toggle nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'frame-width) (lambda () 80))
                ;; Before the roster's first push the registered names are drawn.
                ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-display-state)
                 (lambda (_ws) :thinking)))
        (should (equal (zettel-workspace-workspace-tabline-formatted)
                       (zettel-workspace-workspace-tabline-formatted)))))))

(ert-deftest zettel-workspace-test-roster-push-repaints-the-tab-bar ()
  "A roster push drives the tab-bar repaint itself, not the heartbeat."
  ;; Arrange
  (let ((redraws 0))
    (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw)
               (lambda () (cl-incf redraws))))
      ;; Act
      (run-hook-with-args 'zettel-workspace-roster-update-functions 'roster)
      ;; Assert
      (should (memq #'zettel-workspace-status-repaint-on-roster-push
                    zettel-workspace-roster-update-functions))
      (should (= 1 redraws)))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-one-workspace-one-tab ()
  "One registered workspace is drawn as exactly one tab."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "solo" :project-dir "/tmp/solo")
    (let ((persp-names-cache '("solo"))
          (zettel-workspace--tabline-space-toggle nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "solo"))
                ((symbol-function 'frame-width) (lambda () 80))
                ;; Before the roster's first push the registered names are drawn.
                ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil)))
        (let ((visible (substring-no-properties
                        (zettel-workspace-workspace-tabline-formatted))))
          (should (= 1 (cl-count ?\[ visible)))
          (should (string-match-p "\\[1\\] solo" visible)))))))

(ert-deftest zettel-workspace-test-workspace-tabline-formatted-two-workspaces-two-tabs ()
  "Two registered workspaces are drawn as exactly two tabs, in order."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "first" :project-dir "/tmp/first")
    (zettel-workspace--ws-put "second" :project-dir "/tmp/second")
    (let ((persp-names-cache '("first" "second"))
          (zettel-workspace--tabline-space-toggle nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "second"))
                ((symbol-function 'frame-width) (lambda () 80))
                ;; Before the roster's first push the registered names are drawn.
                ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil)))
        (let ((visible (substring-no-properties
                        (zettel-workspace-workspace-tabline-formatted))))
          (should (= 2 (cl-count ?\[ visible)))
          (should (string-match-p "\\[1\\] first .*\\[2\\] second" visible)))))))

;;;; ---- Tests: clickable, quiet tab-bar items ----

(defun zettel-workspace-test-status--ws-run (name text)
  "Return TEXT tagged as workspace NAME's tab entry."
  (propertize text zettel-workspace--tab-workspace-property name 'face 'bold))

(ert-deftest zettel-workspace-test-render-tab-entry-tags-every-char-with-its-workspace ()
  "Every character of a rendered entry names its workspace, so the items
splitter can find the whole entry again after packing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-display-state) (lambda (_) :done))
              ((symbol-function 'zettel-workspace-roster-row-for-ws) (lambda (_) nil))
              ((symbol-function 'zettel-workspace-status-attention-visible-p) (lambda (_) nil)))
      ;; Act
      (let ((result (zettel-workspace--render-tab-entry "ws1" "other" 1)))
        ;; Assert
        (should (cl-every (lambda (i)
                            (equal "ws1" (get-text-property
                                          i zettel-workspace--tab-workspace-property result)))
                          (number-sequence 0 (1- (length result)))))))))

(ert-deftest zettel-workspace-test-tabline-items-captions-rebuild-the-rendered-string ()
  "The items' captions concatenate back to the rendered tabline exactly,
properties included, so height and repaint keys carry over."
  ;; Arrange
  (let ((rendered (concat (propertize "7" 'invisible t) "  "
                          (zettel-workspace-test-status--ws-run "a" "[1] a ")
                          " "
                          (zettel-workspace-test-status--ws-run "b" "[2] b ")
                          " \n    ")))
    ;; Act
    (let ((items (zettel-workspace--tabline-items rendered)))
      ;; Assert
      (should (equal-including-properties
               rendered (mapconcat (lambda (item) (nth 2 item)) items ""))))))

(ert-deftest zettel-workspace-test-tabline-items-one-item-per-run ()
  "Filler and entries alternate as separate items, in rendered order."
  ;; Arrange
  (let ((rendered (concat "  " (zettel-workspace-test-status--ws-run "a" "[1] a")
                          " " (zettel-workspace-test-status--ws-run "b" "[2] b")
                          " \n ")))
    ;; Act
    (let ((captions (mapcar (lambda (item) (substring-no-properties (nth 2 item)))
                            (zettel-workspace--tabline-items rendered))))
      ;; Assert
      (should (equal captions '("  " "[1] a" " " "[2] b" " \n "))))))

(ert-deftest zettel-workspace-test-tabline-items-adjacent-entries-split ()
  "Two workspaces' entries with nothing between them are still two items."
  ;; Arrange
  (let ((rendered (concat (zettel-workspace-test-status--ws-run "a" "[1] a")
                          (zettel-workspace-test-status--ws-run "b" "[2] b"))))
    ;; Act
    (let ((items (zettel-workspace--tabline-items rendered)))
      ;; Assert
      (should (equal (mapcar (lambda (item) (substring-no-properties (nth 2 item))) items)
                     '("[1] a" "[2] b"))))))

(ert-deftest zettel-workspace-test-tabline-items-keys-are-unique ()
  "Every item has its own key, so no tab-bar lookup can land on a sibling."
  ;; Arrange
  (let ((rendered (concat " " (zettel-workspace-test-status--ws-run "a" "a")
                          " " (zettel-workspace-test-status--ws-run "b" "b") " ")))
    ;; Act
    (let ((keys (mapcar #'car (zettel-workspace--tabline-items rendered))))
      ;; Assert
      (should (= 5 (length keys)))
      (should (equal keys (cl-remove-duplicates keys))))))

(ert-deftest zettel-workspace-test-tabline-items-empty-string-has-no-items ()
  "An empty rendered tabline yields no items at all."
  ;; Act / Assert
  (should (null (zettel-workspace--tabline-items ""))))

(ert-deftest zettel-workspace-test-tabline-items-filler-is-bound-to-ignore ()
  "A run naming no workspace is inert when clicked."
  ;; Arrange
  (let ((items (zettel-workspace--tabline-items
                (concat "  " (zettel-workspace-test-status--ws-run "a" "a")))))
    ;; Act / Assert
    (should (eq #'ignore (nth 3 (car items))))))

(ert-deftest zettel-workspace-test-tabline-items-click-requests-the-switch ()
  "Clicking an entry's item requests a switch to ITS workspace, trigger `click'."
  ;; Arrange
  (let ((requests nil)
        (items (zettel-workspace--tabline-items
                (concat " " (zettel-workspace-test-status--ws-run "a" "a")
                        " " (zettel-workspace-test-status--ws-run "b" "b")))))
    (cl-letf (((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (ws trigger) (push (list ws trigger) requests) t)))
      ;; Act
      (call-interactively (nth 3 (nth 3 items)))
      ;; Assert
      (should (equal requests '(("b" click)))))))

(ert-deftest zettel-workspace-test-tabline-items-every-item-is-quiet ()
  "Every item's help is the function that shows nothing, so no item falls
back to echoing its caption (the whole bar) in the echo area."
  ;; Arrange
  (let ((items (zettel-workspace--tabline-items
                (concat " " (zettel-workspace-test-status--ws-run "a" "a") " \n "))))
    ;; Act / Assert
    (should (cl-every (lambda (item)
                        (eq #'zettel-workspace--tab-bar-item-help
                            (plist-get (nthcdr 4 item) :help)))
                      items))))

(ert-deftest zettel-workspace-test-tab-bar-item-help-shows-nothing ()
  "The help function answers nil, which `show_help_echo' displays as nothing."
  ;; Act / Assert
  (should (null (zettel-workspace--tab-bar-item-help (selected-window) nil 0))))

(ert-deftest zettel-workspace-test-tab-bar-switch-to-workspace-requests-with-click ()
  "The click command requests the switch through the shared host path."
  ;; Arrange
  (let ((requests nil))
    (cl-letf (((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (ws trigger) (push (list ws trigger) requests) t)))
      ;; Act
      (zettel-workspace-tab-bar-switch-to-workspace "ws1")
      ;; Assert
      (should (equal requests '(("ws1" click)))))))

(ert-deftest zettel-workspace-test-workspace-tabline-items-splits-the-formatted-tabline ()
  "The `tab-bar-format' entry is exactly the formatter's string, split."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "first" :project-dir "/tmp/first")
    (zettel-workspace--ws-put "second" :project-dir "/tmp/second")
    (let ((persp-names-cache '("first" "second"))
          (zettel-workspace--tabline-space-toggle nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "second"))
                ((symbol-function 'frame-width) (lambda () 80))
                ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil)))
        ;; Act
        (let* ((formatted (zettel-workspace-workspace-tabline-formatted))
               (items (zettel-workspace-workspace-tabline-items)))
          ;; Assert
          (should (equal (substring-no-properties formatted)
                         (mapconcat (lambda (item) (substring-no-properties (nth 2 item)))
                                    items "")))
          (should (equal '("[1] first" "[2] second")
                         (delq nil
                               (mapcar (lambda (item)
                                         (unless (eq #'ignore (nth 3 item))
                                           (string-trim
                                            (substring-no-properties (nth 2 item)))))
                                       items)))))))))

;;;; ---- Tests: current-workspace-name-segment (extracted from the personal config) ----

(ert-deftest zettel-workspace-test-current-workspace-name-segment-is-invisible ()
  "The right-aligned current-workspace segment carries `invisible t' so its only
purpose is the alternating-space cache-bust."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'safe-persp-name) (lambda (_p) "ws1"))
              ((symbol-function 'get-current-persp) (lambda () nil)))
      (let ((result (zettel-workspace-current-workspace-name-segment)))
        (should (get-text-property 0 'invisible result))))))

(ert-deftest zettel-workspace-test-current-workspace-name-segment-alternates-across-toggle ()
  "Consecutive renders with opposite toggle values produce different segment
strings."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'safe-persp-name) (lambda (_p) "ws1"))
              ((symbol-function 'get-current-persp) (lambda () nil)))
      (let* ((zettel-workspace--tabline-space-toggle nil)
             (r-off (zettel-workspace-current-workspace-name-segment))
             (zettel-workspace--tabline-space-toggle t)
             (r-on (zettel-workspace-current-workspace-name-segment)))
        (should-not (equal r-off r-on))))))

;; The ws-queued-segment tests were deleted in the S9 endgame: the queued-
;; message status segment and the queue plane it rendered are retired.

;;;; ---- Tests: wconf-has-agent-p ----

(ert-deftest zettel-workspace-test-wconf-has-agent-nil ()
  "wconf-has-agent-p should return nil for nil wconf."
  (should-not (zettel-workspace--wconf-has-agent-p nil)))

(ert-deftest zettel-workspace-test-wconf-has-agent-non-list ()
  "wconf-has-agent-p should return nil for a non-list wconf."
  (should-not (zettel-workspace--wconf-has-agent-p "not-a-list")))

(ert-deftest zettel-workspace-test-wconf-has-agent-no-buffer ()
  "wconf-has-agent-p should return nil for a wconf with no buffer entries."
  (let ((wconf '((something "other"))))
    (should-not (zettel-workspace--wconf-has-agent-p wconf))))

(ert-deftest zettel-workspace-test-wconf-has-agent-non-agent-buffer ()
  "wconf-has-agent-p should return nil for a wconf with non-agent buffers."
  (let ((wconf '((buffer "*scratch*"))))
    (should-not (zettel-workspace--wconf-has-agent-p wconf))))

(ert-deftest zettel-workspace-test-wconf-has-agent-both-panels ()
  "A BACKGROUND workspace's saved layout carrying BOTH panels is agent-open.
This is the half of the rule that reaches every tab the user is not
currently looking at."
  (let ((wconf '((buffer "*agent-frontend-my-ws*")
                 (child ((buffer "*agent-panel-input-my-ws*"))))))
    (should (zettel-workspace--wconf-has-agent-p wconf))))

(ert-deftest zettel-workspace-test-wconf-has-agent-both-panels-nested ()
  "Both panels are found however deep the saved layout nests them."
  (let ((wconf '((child ((child ((buffer "*agent-frontend-my-ws*"))
                                ((buffer "*agent-panel-input-my-ws*"))))))))
    (should (zettel-workspace--wconf-has-agent-p wconf))))

(ert-deftest zettel-workspace-test-wconf-has-agent-gui-webview-only ()
  "A layout holding ONLY the webapp panel is NOT agent-open.
Owner ruling 5 (2026-09-13): the full background belongs to a workspace
whose webapp panel AND input window are open."
  (let ((wconf '((buffer "*agent-frontend-my-ws*"))))
    (should-not (zettel-workspace--wconf-has-agent-p wconf))))

(ert-deftest zettel-workspace-test-wconf-has-agent-gui-input-only ()
  "A gui layout holding ONLY the input panel is not a workspace showing its agent."
  (let ((wconf '((buffer "*agent-panel-input-my-ws*"))))
    (should-not (zettel-workspace--wconf-has-agent-p wconf))))

;;;; ---- Tests: visible-agent-buffer-p ----

(ert-deftest zettel-workspace-test-visible-agent-buffer-dead-buffer ()
  "visible-agent-buffer-p should return nil for a dead buffer."
  (let ((buf (generate-new-buffer "*agent-panel-deadbeef*")))
    (kill-buffer buf)
    (should-not (zettel-workspace--visible-agent-buffer-p buf))))

(ert-deftest zettel-workspace-test-visible-agent-buffer-non-agent ()
  "visible-agent-buffer-p should return nil for a live non-agent buffer."
  (zettel-workspace-test--with-temp-buffer "*not-agent*"
    (should-not (zettel-workspace--visible-agent-buffer-p (current-buffer)))))

(ert-deftest zettel-workspace-test-visible-agent-buffer-gui-webview-with-window ()
  "A displayed gui webview IS a visible agent view.
The CURRENT workspace's half of the fix: the tab-bar walks live buffers
asking whether the agent view is on screen, and a gui workspace's answer
is its webview."
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-my-ws*"
    (cl-letf (((symbol-function 'get-buffer-window)
               (lambda (_buf) 'fake-window)))
      (should (zettel-workspace--visible-agent-buffer-p (current-buffer))))))

(ert-deftest zettel-workspace-test-visible-agent-buffer-gui-webview-no-window ()
  "A gui webview that is not on screen is not a visible agent view."
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-my-ws*"
    (should-not (zettel-workspace--visible-agent-buffer-p (current-buffer)))))

;;;; ---- Tests: the gui tab fills, end to end ----
;;
;; The bug this closes: a gui workspace's `:agent-state' was always correct,
;; but `--ws-display-state' suppressed it because `--ws-agent-open-p' could
;; only see a vterm.  Every gui tab was therefore drawn in the bracket-only
;; "panels closed" style forever, whatever the agent was doing.

;;;; ---- Tests: agent-visible-in-current-ws-p ----

(ert-deftest zettel-workspace-test-agent-visible-in-current-ws-none ()
  "agent-visible-in-current-ws-p should return nil when no agent buffers exist."
  (cl-letf (((symbol-function 'buffer-list)
             (lambda () nil)))
    (should-not (zettel-workspace--agent-visible-in-current-ws-p))))

(ert-deftest zettel-workspace-test-agent-visible-in-current-ws-found ()
  "agent-visible-in-current-ws-p should return non-nil when a visible agent buffer
exists.

The `get-buffer-window' mock takes an optional second arg because on
Emacs 30 native-compiled callers pass the ALL-FRAMES slot explicitly
(as nil) even when the source only writes `(get-buffer-window buf)' —
without it, the test fails with `wrong-number-of-arguments' under AOT
native-comp."
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-aabbccdd*"
    (let ((view-buf (current-buffer)))
      (zettel-workspace-test--with-temp-buffer "*agent-panel-input-aabbccdd*"
        (let ((input-buf (current-buffer)))
          (cl-letf (((symbol-function 'buffer-list)
                     (lambda () (list view-buf input-buf)))
                    ((symbol-function 'get-buffer-window)
                     (lambda (_buf &optional _all-frames) 'fake-window)))
            (should (zettel-workspace--agent-visible-in-current-ws-p))))))))

(ert-deftest zettel-workspace-test-agent-visible-in-current-ws-view-without-input ()
  "A visible webapp panel with NO visible input window is not panels-open.
Owner ruling 5 (2026-09-13) asks for both."
  ;; Arrange
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-aabbccdd*"
    (let ((view-buf (current-buffer)))
      (cl-letf (((symbol-function 'buffer-list)
                 (lambda () (list view-buf)))
                ((symbol-function 'get-buffer-window)
                 (lambda (_buf &optional _all-frames) 'fake-window)))
        ;; Act / Assert
        (should-not (zettel-workspace--agent-visible-in-current-ws-p))))))

(ert-deftest zettel-workspace-test-agent-visible-in-current-ws-input-without-view ()
  "A visible input window with NO visible webapp panel is not panels-open."
  ;; Arrange
  (zettel-workspace-test--with-temp-buffer "*agent-panel-input-aabbccdd*"
    (let ((input-buf (current-buffer)))
      (cl-letf (((symbol-function 'buffer-list)
                 (lambda () (list input-buf)))
                ((symbol-function 'get-buffer-window)
                 (lambda (_buf &optional _all-frames) 'fake-window)))
        ;; Act / Assert
        (should-not (zettel-workspace--agent-visible-in-current-ws-p))))))

;;;; ---- Tests: agent-in-saved-wconf-p ----

(ert-deftest zettel-workspace-test-agent-in-saved-wconf-persp-not-found ()
  "agent-in-saved-wconf-p should return nil when persp is not found."
  (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_name) nil)))
    (should-not (zettel-workspace--agent-in-saved-wconf-p "ws1"))))

(ert-deftest zettel-workspace-test-agent-in-saved-wconf-persp-is-symbol ()
  "agent-in-saved-wconf-p should return nil when persp-get-by-name returns the
sentinel keyword."
  ;; persp-not-persp is :nil — a keyword; --ws-resolve-persp normalizes it to nil.
  (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_name) :nil)))
    (should-not (zettel-workspace--agent-in-saved-wconf-p "ws1"))))

(ert-deftest zettel-workspace-test-agent-in-saved-wconf-with-claude ()
  "agent-in-saved-wconf-p should return t when saved wconf contains an agent
buffer."
  (let ((fake-persp (list 'fake-persp-struct))
        (fake-wconf '((buffer "*agent-frontend-ab12cd34*")
                      (child ((buffer "*agent-panel-input-ab12cd34*"))))))
    (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_name) fake-persp))
              ((symbol-function 'persp-window-conf) (lambda (_persp) fake-wconf)))
      (should (zettel-workspace--agent-in-saved-wconf-p "ws1")))))

(ert-deftest zettel-workspace-test-agent-in-saved-wconf-without-claude ()
  "agent-in-saved-wconf-p should return nil when saved wconf has no agent buffer."
  (let ((fake-persp (list 'fake-persp-struct))
        (fake-wconf '((buffer "*scratch*"))))
    (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_name) fake-persp))
              ((symbol-function 'persp-window-conf) (lambda (_persp) fake-wconf)))
      (should-not (zettel-workspace--agent-in-saved-wconf-p "ws1")))))

;;;; ---- Tests: ws-agent-open-p ----

(ert-deftest zettel-workspace-test-ws-agent-open-current-ws ()
  "ws-agent-open-p should delegate to visible check for the current workspace."
  (let ((visible-called nil))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'zettel-workspace--agent-visible-in-current-ws-p)
               (lambda () (setq visible-called t) t)))
      (should (zettel-workspace--ws-agent-open-p "ws1"))
      (should visible-called))))

(ert-deftest zettel-workspace-test-ws-agent-open-background-ws ()
  "ws-agent-open-p should delegate to saved wconf check for a background workspace."
  (let ((wconf-called nil))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "current-ws"))
              ((symbol-function 'zettel-workspace--agent-in-saved-wconf-p)
               (lambda (ws) (setq wconf-called ws) t)))
      (should (zettel-workspace--ws-agent-open-p "bg-ws"))
      (should (equal wconf-called "bg-ws")))))

;;;; ---- Tests: the removed :done->:idle decay ----
;;
;; `zettel-workspace--update-ws-state' and the `:done-acked' / `:done-acked-at'
;; viewed-bookkeeping it read are GONE.  The decay moved a workspace off the
;; green "ready for review" color once the user had looked at it, which made
;; sense while green and orange were two different claims.  They are not:
;; `:done', `:ready' and `:idle' are ALL green, so the decay changed the
;; color without changing anything true.

(ert-deftest zettel-workspace-test-decay-function-is-gone ()
  "The :done->:idle decay entrypoint no longer exists."
  (should-not (fboundp 'zettel-workspace--update-ws-state)))

(ert-deftest zettel-workspace-test-done-idle-delay-custom-is-gone ()
  "The decay's dwell knob went with the decay."
  (should-not (boundp 'zettel-workspace-done-idle-delay)))

(ert-deftest zettel-workspace-test-orange-is-gone ()
  "The orange that used to mean :idle is gone from every constant.
Orange claimed a state between working and ready that does not exist:
an idle workspace IS ready."
  (should-not (boundp 'zettel-workspace--color-idle-orange)))

(ert-deftest zettel-workspace-test-stop-failed-magenta-is-gone ()
  "The magenta that used to mean :stop-failed is gone.
It was a sixth vocabulary word for a condition purple already covers."
  (should-not (boundp 'zettel-workspace--color-stop-failed-magenta)))

;;;; ---- Tests: update-all-workspace-states ----

;;;; ---- Tests: mark-dead ----

;; The mark-dead → :dead display-state test was deleted in the agent-shim
;; cutover (design §10): `zettel-workspace--mark-dead' still sets `:repl-state
;; :dead' (asserted by `zettel-workspace-test-mark-dead-clears-agent-state'),
;; but that no longer drives `--ws-render-status' / `--ws-display-state',
;; which now read the daemon-pushed `:pushed-render-state'.  The daemon
;; pushes RENDER_STATE_DEAD for the dead badge.

;;;; ---- Tests: status-react-to-pushed-death ----

;;;; ---- Tests: on-frame-focus ----

(ert-deftest zettel-workspace-test-on-frame-focus-no-focus ()
  "on-frame-focus should be a no-op when frame does not have focus.
Mocks the unguarded `-now' entrypoint; matches what production code calls."
  (zettel-workspace-test--with-clean-state
    (let ((update-called nil))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda () nil))
                ((symbol-function 'zettel-workspace--update-all-workspace-states-now)
                 (lambda () (setq update-called t))))
        (zettel-workspace--on-frame-focus)
        (should-not update-called)))))


;;;; ---- Tests: ws-clear-if-status cross-state edge cases ----

;;;; ---- Tests: update-all-workspace-states multi-workspace dispatch ----

;;;; ---- Tests: mod-N git tick gate ----

;;;; ---- Tests: chain teardown ----

;;;; ---- Tests: mid-chain ws removal ----

;;;; ---- Tests: per-step error isolation ----

;;;; ---- Tests: per-workspace step ----

;;;; ---- Tests: priority-rank ----

(ert-deftest zettel-workspace-test-priority-rank-p05-is-zero ()
  "priority-rank returns 0 for p05 (highest priority)."
  (let ((zettel-workspace-priority-levels '("p05" "p1" "p2" "p3")))
    (should (= (zettel-workspace--priority-rank "p05") 0))))

(ert-deftest zettel-workspace-test-priority-rank-p1-is-one ()
  "priority-rank returns 1 for p1."
  (let ((zettel-workspace-priority-levels '("p05" "p1" "p2" "p3")))
    (should (= (zettel-workspace--priority-rank "p1") 1))))

(ert-deftest zettel-workspace-test-priority-rank-p3-is-three ()
  "priority-rank returns 3 for p3 (lowest recognized priority)."
  (let ((zettel-workspace-priority-levels '("p05" "p1" "p2" "p3")))
    (should (= (zettel-workspace--priority-rank "p3") 3))))

(ert-deftest zettel-workspace-test-priority-rank-nil-sorts-last ()
  "priority-rank returns most-positive-fixnum for nil priority."
  (should (= (zettel-workspace--priority-rank nil) most-positive-fixnum)))

(ert-deftest zettel-workspace-test-priority-rank-unknown-sorts-last ()
  "priority-rank returns most-positive-fixnum for unrecognized priority."
  (let ((zettel-workspace-priority-levels '("p05" "p1" "p2" "p3")))
    (should (= (zettel-workspace--priority-rank "p99") most-positive-fixnum))))

;; The Stop / SubagentStop tracking-helper tests (pending-subagents
;; get/incf/decf, stop-received get/set, fully-stopped-p, clear-stop-tracking)
;; were DELETED in the agent-shim cutover (design §10): that whole
;; hook-counter block was removed from status.el.  The daemon's SSM now
;; owns turn-finished / subagent-in-flight resolution and pushes it as a
;; `frontend.v1' WorkspaceState frame.

;;;; ---- Tests: :vendor-blocked ws-display-state behavior ----
;;
;; `:vendor-blocked' superseded the retired `:stop-failed' keyword in
;; the status-semantics cutover.  The legacy `--composed-state'
;; pure-mapping coverage moved into test-workspace.el's
;; `--ws-render-status' coverage.  Only the display-state (panel-gated)
;; wrapper assertion remains here.

;;;; ---- Tests: :vendor-blocked palette resolution ----

(ert-deftest zettel-workspace-test-tab-spec-vendor-blocked-unselected ()
  "tab-spec for :vendor-blocked unselected returns the turquoise plist."
  (let ((spec (zettel-workspace--tab-spec :vendor-blocked nil)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-usable-fault-turquoise))
    (should (equal (plist-get spec :fg)
                   (zettel-workspace--tab-bar-legible-fg zettel-workspace--color-usable-fault-turquoise)))))

(ert-deftest zettel-workspace-test-tab-spec-vendor-blocked-selected ()
  "tab-spec for :vendor-blocked selected paints the selection grey, not
blue (owner ruling, 2026-09-14), plus the underline."
  (let ((spec (zettel-workspace--tab-spec :vendor-blocked t)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-selected-bg))
    (should (eq t (plist-get spec :underline)))))

;;;; ---- Tests: unfilled-row padding ----

(ert-deftest zettel-workspace-test-pad-tabline-row-pads-empty-row ()
  "An empty row is padded out to WIDTH columns of spaces so it actually
occupies the pixel row that the pinned `tab-bar-lines' reserves."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace--pad-tabline-row "" 5) "     ")))

(ert-deftest zettel-workspace-test-pad-tabline-row-leaves-filled-row-alone ()
  "A row with entries is returned untouched: its width is measured in
PIXELS for image-bearing entries, so padding it to WIDTH character
columns could overflow the frame and wrap to a further physical row."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace--pad-tabline-row "abc" 40) "abc")))

;;;; ---- Tests: rendered-width row centering ----

(ert-deftest zettel-workspace-test-center-tabline-row-plain-text ()
  "Plain text is centered by its rendered column width."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace--center-tabline-row "abc" 9) "   abc")))

(ert-deftest zettel-workspace-test-center-tabline-row-measures-display-image ()
  "Image width rather than source character count determines left padding."
  ;; Arrange
  (cl-letf (((symbol-function 'string-pixel-width)
             (lambda (string)
               (+ (string-width (substring-no-properties string))
                  (if (text-property-not-all
                       0 (length string) 'display nil string)
                      7
                    0))))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 1)))
    (let ((row (propertize " " 'display "eight-column-image")))
      ;; Act
      (let ((centered (zettel-workspace--center-tabline-row row 10)))
        ;; Assert: the image is eight columns, so exactly one column is added.
        (should (string-prefix-p " " centered))
        (should (= 9 (zettel-workspace--tabline-entry-width centered)))))))

;;;; ---- Tests: tab-bar boundary instrumentation ----

(ert-deftest zettel-workspace-test-tabbar-keymap-caption-observes-final-newlines ()
  "The Lisp-to-C boundary records the caption after tab-bar transforms it."
  ;; Arrange
  (let* ((caption "first row\nsecond row")
         (keymap `((mouse-1 . ignore)
                   (str-1 menu-item ,caption ignore)))
         ;; Act
         (observations
          (zettel-workspace--tabbar-keymap-caption-observations keymap))
         (observation (car observations)))
    ;; Assert
    (should (= 1 (length observations)))
    (should (eq 'str-1 (plist-get observation :key)))
    (should (= 1 (plist-get observation :newlines)))
    (should (equal caption (plist-get observation :caption)))
    (should (equal caption (plist-get observation :visible-caption)))))

(ert-deftest zettel-workspace-test-tabbar-backtrace-capture-is-available-unstubbed ()
  "The mutation tracing's backtrace capture resolves without a test stub.

The live Emacs 30 runtime does not provide `backtrace-to-string', even though
batch test startup can incidentally load the library that defines it.  This
test deliberately exercises zettel's portable `backtrace' capture helper
without a stub so the suite covers the live-runtime dependency surface."
  ;; Arrange / Act / Assert — the load of status.el is the code under test.
  (should (stringp (zettel-workspace--tabbar-backtrace-string))))

(ert-deftest zettel-workspace-test-tabbar-set-frame-lines-audit-preserves-result ()
  "The setter boundary logs requested and final line counts with a backtrace."
  ;; Arrange
  (let ((lines 2)
        (record nil)
        (zettel-workspace--tabbar-frame-parameter-audit-active nil))
    (cl-letf (((symbol-function 'selected-frame) (lambda () 'frame-a))
              ((symbol-function 'frame-parameter)
               (lambda (_frame _parameter) lines))
              ((symbol-function 'zettel-workspace--tabbar-backtrace-string)
               (lambda () "caller-trace"))
              ((symbol-function 'zettel-workspace--ws-current-name)
               (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (_ws format-string &rest args)
                 (setq record (zettel-workspace-log-site-render format-string args)))))
      ;; Act
      (let ((result
             (zettel-workspace--tabbar-audit-set-frame-parameter
              (lambda (_frame _parameter value)
                (setq lines value)
                'setter-result)
              nil 'tab-bar-lines 0)))
        ;; Assert
        (should (eq result 'setter-result))
        (should (= lines 0))
        (should (string-match-p "prior=2 requested=0 final=0" record))
        (should (string-match-p "caller-trace" record))))))

(ert-deftest zettel-workspace-test-tabbar-frame-lines-audit-is-central-before-workspace-activation ()
  "A startup frame mutation explicitly uses the central log sink."
  ;; Arrange.
  (let (logged-workspace)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (ws &rest _args) (setq logged-workspace ws))))
      ;; Act.
      (zettel-workspace--tabbar-log-frame-lines-mutation
       'set-frame-parameter 'frame-a 0 1 1 'returned "trace")
      ;; Assert.
      (should (zettel-workspace--central-log-scope-reason logged-workspace)))))

(ert-deftest zettel-workspace-test-tabbar-modify-frame-lines-audit-resignals-errors ()
  "The bulk setter boundary logs failures and preserves the original signal."
  ;; Arrange
  (let ((record nil)
        (zettel-workspace--tabbar-frame-parameter-audit-active nil))
    (cl-letf (((symbol-function 'selected-frame) (lambda () 'frame-a))
              ((symbol-function 'frame-parameter)
               (lambda (_frame _parameter) 2))
              ((symbol-function 'zettel-workspace--tabbar-backtrace-string)
               (lambda () "bulk-caller-trace"))
              ((symbol-function 'zettel-workspace--ws-current-name)
               (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (_ws format-string &rest args)
                 (setq record (zettel-workspace-log-site-render format-string args)))))
      ;; Act / Assert
      (should-error
       (zettel-workspace--tabbar-audit-modify-frame-parameters
        (lambda (&rest _) (error "setter failed"))
        nil '((tab-bar-lines . 0) (width . 100)))
       :type 'error)
      (should (string-match-p "requested=0 final=2" record))
      (should (string-match-p "setter failed" record))
      (should (string-match-p "bulk-caller-trace" record)))))

(ert-deftest zettel-workspace-test-tabbar-keymap-audit-logs-state-changes-only ()
  "The hot keymap boundary logs once until its actual caption changes."
  ;; Arrange
  (let ((zettel-workspace--tabbar-observation-states
         (make-hash-table :test #'eq))
        (zettel-workspace--tabbar-diagnostic-until nil)
        (tab-bar-auto-width nil)
        (log-count 0)
        (first '((str-1 menu-item "row one\nrow two" ignore)))
        (first-with-cache-buster
         `((str-1 menu-item
                  ,(concat "row one\nrow two"
                           (propertize " " 'invisible t))
                  ignore)))
        (second '((str-1 menu-item "changed\nrow two" ignore))))
    (cl-letf (((symbol-function 'selected-frame) (lambda () 'frame-a))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter)
                 (pcase parameter
                   ('tab-bar-lines 2)
                   ('tab-bar-lines-keep-state t))))
              ((symbol-function 'zettel-workspace--ws-current-name)
               (lambda () "ws"))
              ((symbol-function 'zettel-workspace--ws-known-p)
               (lambda (_ws) t))
              ((symbol-function 'zettel-workspace--emit-log-verbose)
               (lambda (&rest _) (cl-incf log-count))))
      ;; Act
      (should (eq first (zettel-workspace--tabbar-audit-keymap first)))
      (should
       (equal
        (plist-get
         (car (zettel-workspace--tabbar-keymap-caption-observations first))
         :visible-caption)
        (plist-get
         (car (zettel-workspace--tabbar-keymap-caption-observations
               first-with-cache-buster))
         :visible-caption)))
      (zettel-workspace--tabbar-audit-keymap first-with-cache-buster)
      (zettel-workspace--tabbar-audit-keymap second)
      ;; Assert
      (should (= 2 log-count)))))

(ert-deftest zettel-workspace-test-tabbar-render-log-records-changed-pipeline ()
  "The visible formatter boundary logs identical state once and changed rows."
  ;; Arrange
  (let ((zettel-workspace--tabbar-observation-states
         (make-hash-table :test #'eq))
        (zettel-workspace--tabbar-diagnostic-until nil)
        (tab-bar-mode t)
        (tab-bar-show t)
        (auto-resize-tab-bars nil)
        (tab-bar-auto-width nil)
        (tab-bar-format '(zettel-workspace-workspace-tabline-formatted))
        (frame-inhibit-implied-resize '(tab-bar-lines))
        (log-count 0))
    (cl-letf (((symbol-function 'frame-parameter)
               (lambda (_frame parameter)
                 (pcase parameter
                   ('tab-bar-lines 2)
                   ('tab-bar-lines-keep-state t))))
              ((symbol-function 'frame-pixel-width) (lambda (_frame) 800))
              ((symbol-function 'frame-char-width) (lambda (&optional _frame) 10))
              ((symbol-function 'zettel-workspace--ws-known-p)
               (lambda (_ws) t))
              ((symbol-function 'zettel-workspace--emit-log-verbose)
               (lambda (&rest _) (cl-incf log-count))))
      ;; Act: two identical observations followed by one changed raw row.
      (dotimes (_ 2)
        (zettel-workspace--tabbar-log-render
         'frame-a 80 79 '("ws") '(("ws" . :ready)) "ws" '(8) '(nil)
         '("row" "") '("row" "   ") '(" row" "   ")
         " row \n    " " row \n    "))
      (zettel-workspace--tabbar-log-render
       'frame-a 80 79 '("ws") '(("ws" . :thinking)) "ws" '(12) '(nil)
       '("changed" "") '("changed" "   ") '(" changed" "   ")
       " changed \n    " " changed \n    ")
      ;; Assert
      (should (= 2 log-count)))))

;;;; ---- Tests: tabline entry width (pixel-accurate measurement) ----

(ert-deftest zettel-workspace-test-tabline-entry-width-plain-text ()
  "A plain-text entry (no display property) is measured by `string-width'."
  (should (= 3 (zettel-workspace--tabline-entry-width "abc"))))

(ert-deftest zettel-workspace-test-tabline-entry-width-image-measured-in-pixels ()
  "An entry carrying a `display' property is measured in pixels and
converted to columns, not by its (tiny) character length."
  (cl-letf (((symbol-function 'string-pixel-width) (lambda (&rest _) 40))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 10)))
    ;; character length is 1, but 40px / 10px-per-column = 4 columns.
    (should (= 4 (zettel-workspace--tabline-entry-width
                  (propertize " " 'display "img"))))))

(ert-deftest zettel-workspace-test-tabline-entry-width-rounds-up ()
  "A pixel width that is not a whole number of columns rounds UP, so the
estimate never under-reserves and a row can never pixel-overflow."
  (cl-letf (((symbol-function 'string-pixel-width) (lambda (&rest _) 41))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 10)))
    ;; 41px / 10 = 4.1 columns -> ceil -> 5.
    (should (= 5 (zettel-workspace--tabline-entry-width
                  (propertize " " 'display "img"))))))

(ert-deftest zettel-workspace-test-tabline-entry-width-minimum-one ()
  "An empty entry never measures less than one column."
  (should (= 1 (zettel-workspace--tabline-entry-width ""))))

;;;; ---- Tests: the one-line recency filter ----
;;
;; `zettel-workspace--tabline-recency-keep' chooses which tabs one line draws:
;; newest turn boundary first, stopping at the first that does not fit,
;; returned in tab order.  Fixture arithmetic: N 4-column entries joined
;; by single spaces; once they overflow, `2 + digits(N)' columns are
;; reserved for the trailing " +N".

(ert-deftest zettel-workspace-test-tabline-recency-order-newest-first ()
  "Indices are ordered newest rank first."
  (should (equal (zettel-workspace--tabline-recency-order '(10 30 20)) '(1 2 0))))

(ert-deftest zettel-workspace-test-tabline-recency-order-ties-keep-tab-order ()
  "Equal ranks keep their tab order."
  (should (equal (zettel-workspace--tabline-recency-order '(5 9 5)) '(1 0 2))))

(ert-deftest zettel-workspace-test-tabline-recency-order-unranked-come-last ()
  "A tab with no turn yet ranks after every ranked tab, in tab order."
  (should (equal (zettel-workspace--tabline-recency-order '(nil 1 nil 2)) '(3 1 0 2))))

(ert-deftest zettel-workspace-test-tabline-recency-keep-all-fit ()
  "When every entry fits the line, every index is kept, whatever the ranks."
  (should (equal (zettel-workspace--tabline-recency-keep '(3 3 3) '(1 nil 2) 80)
                 '(0 1 2))))

(ert-deftest zettel-workspace-test-tabline-recency-keep-newest-in-tab-order ()
  "On overflow the newest entries that fit are kept, returned in tab order."
  ;; Arrange: five 4-wide entries at width 14 overflow (24 columns); the
  ;; budget is 14 - 3 = 11, which holds two entries (4 + 1 + 4).
  ;; Act
  (let ((kept (zettel-workspace--tabline-recency-keep
               '(4 4 4 4 4) '(10 50 20 40 30) 14)))
    ;; Assert: ranks 50 (index 1) and 40 (index 3), in tab order.
    (should (equal kept '(1 3)))))

(ert-deftest zettel-workspace-test-tabline-recency-keep-stops-at-first-misfit ()
  "The fill stops at the first entry that does not fit, so no drawn tab is
older than an omitted one."
  ;; Arrange: budget 12 - 3 = 9; the newest (4) fits, the next (8) does
  ;; not, and the narrow oldest (2) would fit but must not be drawn.
  ;; Act / Assert
  (should (equal (zettel-workspace--tabline-recency-keep '(4 8 2) '(30 20 10) 12)
                 '(0))))

(ert-deftest zettel-workspace-test-tabline-recency-keep-newest-even-when-too-wide ()
  "The newest entry is kept even when it alone is wider than the line."
  (should (equal (zettel-workspace--tabline-recency-keep '(4 40 4) '(1 3 2) 20)
                 '(1))))

(ert-deftest zettel-workspace-test-tabline-row-empty ()
  "No entries render an empty line."
  (should (equal (zettel-workspace--tabline-row nil nil 80) "")))

(ert-deftest zettel-workspace-test-tabline-row-all-fit-has-no-badge ()
  "Entries that all fit join with single spaces and carry no badge."
  (should (equal (zettel-workspace--tabline-row '("abc" "def" "ghi") '(nil nil nil) 80)
                 "abc def ghi")))

(ert-deftest zettel-workspace-test-tabline-row-counts-the-omitted ()
  "On overflow the kept entries are drawn in tab order and a trailing
\" +N\" counts the omitted ones."
  (should (equal (zettel-workspace--tabline-row
                  '("aaaa" "bbbb" "cccc" "dddd" "eeee") '(10 50 20 40 30) 14)
                 "bbbb dddd +3")))

(ert-deftest zettel-workspace-test-tabline-row-never-contains-newline ()
  "No line ever contains a newline: overflow is filtered, never wrapped."
  (dolist (width '(1 4 10 20 40))
    (should-not (string-search
                 "\n" (zettel-workspace--tabline-row
                       '("aaaa" "bbbb" "cccc" "dddd" "eeee" "ffff")
                       '(1 2 3 4 5 6) width)))))

(ert-deftest zettel-workspace-test-tabline-row-image-pixel-width-is-truncated ()
  "An image-bearing entry is measured by its PIXEL width, and a newest
entry wider than the line is physically truncated to it.  Character-count
truncation cannot enforce this because the image occupies one source
character but thirty rendered columns.  The identical hot-path overflow
is logged once."
  ;; Arrange
  (let ((zettel-workspace--tabline-last-truncation nil)
        (log-count 0))
    (cl-letf (((symbol-function 'string-pixel-width)
               (lambda (string)
                 (+ (string-width (substring-no-properties string))
                    (if (text-property-not-all
                         0 (length string) 'display nil string)
                        29
                      0))))
              ((symbol-function 'frame-char-width) (lambda (&rest _) 1))
              ((symbol-function 'zettel-workspace--emit-log-verbose)
               (lambda (&rest _) (cl-incf log-count))))
      (let ((entries (list "aa" (propertize " " 'display "badge") "bb")) ; 30 columns
            (ranks '(1 3 2)))
        ;; Act
        (let ((first (zettel-workspace--tabline-row entries ranks 20))
              (second (zettel-workspace--tabline-row entries ranks 20)))
          ;; Assert
          (should (<= (zettel-workspace--tabline-entry-width first) 20))
          (should (equal first second))
          (should (= 1 log-count)))))))

;;;; ---- Tests: tabline row join (face-extension guard) ----

(ert-deftest zettel-workspace-test-join-tabline-rows-empty ()
  "Joining an empty list returns an empty string."
  (should (equal (zettel-workspace--join-tabline-rows nil) "")))

(ert-deftest zettel-workspace-test-join-tabline-rows-single ()
  "A single line is suffixed with an unfaced space so the tab-bar's
per-row face extension paints the default face on the row remainder,
not the row's last entry's faced padding space."
  (should (equal (zettel-workspace--join-tabline-rows '("only")) "only ")))

(ert-deftest zettel-workspace-test-join-tabline-rows-multi-uses-space-newline ()
  "Adjacent rows are separated by ` \\n' and the final row also gets a
trailing ` ' so EVERY row ends with an unfaced space terminator."
  (should (equal (zettel-workspace--join-tabline-rows '("a" "b" "c"))
                 "a \nb \nc ")))

(ert-deftest zettel-workspace-test-join-tabline-rows-non-final-rows-end-with-unfaced-space ()
  "The character immediately before each newline is an unfaced space.
This is what stops the tab-bar's per-row face extension from painting
the last entry's face to the row's right edge — if the char before
`\\n' carried a face, the extension would paint that face across the
gap.  We assert: (a) every char preceding a newline is a space, and
(b) none of those spaces carry a face text-property."
  (let* ((faced-a (propertize "alpha" 'face '+workspace-tab-selected-face))
         (faced-b (propertize "beta"  'face '+workspace-tab-face))
         (faced-c (propertize "gamma" 'face '+workspace-tab-selected-face))
         (joined  (zettel-workspace--join-tabline-rows
                   (list faced-a faced-b faced-c)))
         (newline-positions
          (cl-loop for i from 0 below (length joined)
                   when (eq (aref joined i) ?\n)
                   collect i)))
    (should (= (length newline-positions) 2))
    (dolist (pos newline-positions)
      (let ((prev (1- pos)))
        (should (>= prev 0))
        (should (eq (aref joined prev) ?\s))
        (should-not (get-text-property prev 'face joined))))))

(ert-deftest zettel-workspace-test-join-tabline-rows-final-row-ends-with-unfaced-space ()
  "The last character of the joined string is an unfaced space.
Without this, the tab-bar's per-row face extension would paint the
final entry's name-face background across the last row's remainder
(the bug visible whenever multi-line tab-bar wraps and the last
entry on the bottom row carries a stateful background)."
  (let* ((faced-a (propertize "alpha" 'face '+workspace-tab-selected-face))
         (faced-b (propertize "beta"  'face '+workspace-tab-face))
         (joined  (zettel-workspace--join-tabline-rows (list faced-a faced-b)))
         (last    (1- (length joined))))
    (should (eq (aref joined last) ?\s))
    (should-not (get-text-property last 'face joined))))

(ert-deftest zettel-workspace-test-join-tabline-rows-single-line-final-char-unfaced ()
  "Even a single-row tab-bar gets the trailing unfaced space.
Same face-extension reasoning as the multi-row case: when a single
centered row is shorter than the frame width, the face extension would
paint the rightmost entry's background to the right edge."
  (let* ((faced (propertize "alpha" 'face '+workspace-tab-selected-face))
         (joined (zettel-workspace--join-tabline-rows (list faced)))
         (last (1- (length joined))))
    (should (eq (aref joined last) ?\s))
    (should-not (get-text-property last 'face joined))))

(ert-deftest zettel-workspace-test-join-tabline-rows-preserves-row-faces ()
  "Joining does not strip text properties from the original row content."
  (let* ((faced (propertize "abc" 'face '+workspace-tab-selected-face))
         (joined (zettel-workspace--join-tabline-rows (list faced "def"))))
    (should (eq (get-text-property 0 'face joined)
                '+workspace-tab-selected-face))
    (should (eq (get-text-property 2 'face joined)
                '+workspace-tab-selected-face))))

;;;; ---- Tests: pack-width / center-width reserve room for terminator ----

(ert-deftest zettel-workspace-test-tabline-rows-reserve-room-for-terminator ()
  "Callers must size the row to `(- frame-width 1)' (not `frame-width') so
the unfaced terminator appended by `zettel-workspace--join-tabline-rows' lands
within the visible columns (0..frame-width-1) after centering.

This test pins the contract: a row built for width W is never wider
than W chars, its `+N' badge included, whichever tabs the ranks keep.
Combined with center-target = W, this guarantees the centered+terminated
row source is `<= W + 1' chars total -- with the caller passing
`(1- frame-width)' as W, the terminator lands at col `<= frame-width - 1'
\(visible)."
  (dolist (n '(5 10 20))
    (let ((entries (mapcar #'number-to-string (number-sequence 1 n))))
      (dolist (w '(4 8))
        (dotimes (newest n)
          (let ((ranks (mapcar (lambda (i) (if (= i newest) 100 i))
                               (number-sequence 0 (1- n)))))
            (should (<= (length (zettel-workspace--tabline-row entries ranks w)) w))))))))

;;;; ---- Tests: +workspace--message-body override (suppress tabline flash) ----

(ert-deftest zettel-workspace-test-workspace-message-body-advice-strips-tabline ()
  "Override returns ONLY the message text — no tabline prefix, no ` | ' separator.
Pins the merge-teardown contract: when `+workspace/kill' (called via
`zettel-workspace--kill-one-workspace' during the merge-completed close) hits
`+workspace--message-body', the resulting echo-area string must not flash
the workspaces tabline."
  (let ((result (zettel-workspace--workspace-message-body-advice
                 "Deleted 'foo' workspace" 'success)))
    (should (equal (substring-no-properties result) "Deleted 'foo' workspace"))
    (should-not (string-match-p " | " result))))

(ert-deftest zettel-workspace-test-workspace-message-body-advice-faces-by-type ()
  "Override applies the correct face per TYPE (error/warn/success/info)."
  (dolist (case '((error . error)
                  (warn . warning)
                  (success . success)
                  (info . font-lock-comment-face)))
    (let* ((type (car case))
           (expected-face (cdr case))
           (result (zettel-workspace--workspace-message-body-advice "msg" type)))
      (should (equal (get-text-property 0 'face result) expected-face)))))

(ert-deftest zettel-workspace-test-workspace-message-body-advice-installed ()
  "The override is installed on `+workspace--message-body' at load time.
Guards against accidental removal of the `advice-add' at the bottom of
status.el — without it, the stock body (tabline + separator + message)
would resurface."
  (let ((advice-installed nil))
    (advice-mapc (lambda (fn _props)
                   (when (eq fn #'zettel-workspace--workspace-message-body-advice)
                     (setq advice-installed t)))
                 '+workspace--message-body)
    (should advice-installed)))

(ert-deftest zettel-workspace-test-workspace-message-body-advice-no-tabline-call ()
  "Override must not invoke `+workspace--tabline' — the whole point is to
avoid rendering the workspace list at all when the body is built for an
echo-area message.  Counter-stubs `+workspace--tabline' to signal if
called and verifies the advice runs cleanly."
  (cl-letf (((symbol-function '+workspace--tabline)
             (lambda (&optional _names)
               (error "+workspace--tabline must not be called from the message-body override"))))
    (let ((result (zettel-workspace--workspace-message-body-advice "ok" 'success)))
      (should (equal (substring-no-properties result) "ok")))))

;;;; ---- Tests: fixed-height tab-bar livelock prevention ----

(ert-deftest zettel-workspace-test-retire-storm-watchdog-cancels-old-timer ()
  "Hot reload cancels the old reactive watchdog heartbeat timer."
  (let ((zettel-workspace--storm-tick-timer 'old-timer)
        (zettel-workspace--timers '(other-timer old-timer))
        (pre-redisplay-function nil)
        (cancelled nil))
    (cl-letf (((symbol-function 'timerp) (lambda (timer) (eq timer 'old-timer)))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer))))
      (let ((result (zettel-workspace--retire-redisplay-storm-watchdog)))
        (should (eq cancelled 'old-timer))
        (should-not zettel-workspace--storm-tick-timer)
        (should (equal zettel-workspace--timers '(other-timer)))
        (should (plist-get result :timer-cancelled))))))

(ert-deftest zettel-workspace-test-retire-storm-watchdog-removes-old-hook ()
  "Hot reload removes the old watchdog from `pre-redisplay-function'."
  (let ((pre-redisplay-function nil)
        (zettel-workspace--storm-tick-timer nil))
    (add-function :after pre-redisplay-function
                  #'zettel-workspace--redisplay-storm-watchdog)
    (let ((result (zettel-workspace--retire-redisplay-storm-watchdog)))
      (should (plist-get result :hook-present))
      (should-not pre-redisplay-function))))

(defvar persp-activated-functions)

(defmacro zettel-workspace-test-status--with-tabbar-install (frames &rest body)
  "Run BODY around `zettel-workspace--install-fixed-height-tab-bar' in isolation.
FRAMES is evaluated to the graphical frame list the installer sees.  Every
global the installer writes (the tab-bar options, `default-frame-alist',
`frame-inhibit-implied-resize' and the three hooks it appends to) is
let-bound, so a test leaks nothing into the batch Emacs.  `tab-bar-mode'
is stubbed to write its real one-line `default-frame-alist' entry, the
watchdog cleanup and the log are stubbed out, and `pinned' collects each
`zettel-workspace--tabbar-pin-frame' call as (FRAME ROWS)."
  (declare (indent 1))
  `(let ((auto-resize-tab-bars t)
         (tab-bar-auto-width t)
         (tab-bar-format nil)
         (default-frame-alist nil)
         (frame-inhibit-implied-resize t)
         (window-setup-hook nil)
         (window-configuration-change-hook nil)
         (persp-activated-functions nil)
         (frames ,frames)
         (pinned nil))
     (cl-letf (((symbol-function 'frame-list) (lambda () frames))
               ((symbol-function 'display-graphic-p) (lambda (_frame) t))
               ((symbol-function 'frame-parameter) (lambda (_frame _param) nil))
               ((symbol-function 'zettel-workspace--tabbar-pin-frame)
                (lambda (frame rows) (push (list frame rows) pinned) rows))
               ((symbol-function 'tab-bar-mode)
                (lambda (_arg)
                  (setf (alist-get 'tab-bar-lines default-frame-alist) 1)))
               ((symbol-function 'zettel-workspace--retire-redisplay-storm-watchdog)
                (lambda () '(:timer-cancelled nil :hook-present nil)))
               ((symbol-function 'zettel-workspace--emit-log) #'ignore))
       ,@body)))

(ert-deftest zettel-workspace-test-fixed-height-tab-bar-default-covers-future-frames ()
  "Installation pins `default-frame-alist' even with no current GUI frame."
  (zettel-workspace-test-status--with-tabbar-install nil
    (zettel-workspace--install-fixed-height-tab-bar)
    (should-not auto-resize-tab-bars)
    (should-not tab-bar-auto-width)
    (should (eq 'zettel-workspace-workspace-tabline-items (car tab-bar-format)))
    (should (= (alist-get 'tab-bar-lines default-frame-alist)
               zettel-workspace--tabline-row-count))
    (should (eq t (alist-get 'tab-bar-lines-keep-state
                             default-frame-alist)))))

(ert-deftest zettel-workspace-test-tabbar-apply-row-count-sets-selected-frame ()
  "The interactive command forces NS through zero, then reapplies ROWS."
  ;; Arrange
  (let ((params '((tab-bar-lines . 1)
                  (tab-bar-lines-keep-state)))
        (applied nil))
    (cl-letf (((symbol-function 'selected-frame) (lambda () 'frame-a))
              ((symbol-function 'zettel-workspace--tabbar-webview-shown-p)
               (lambda (_frame) nil))
              ((symbol-function 'framep-on-display) (lambda (_frame) 'ns))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter) (alist-get parameter params)))
              ((symbol-function 'set-frame-parameter)
               (lambda (frame parameter value)
                 (push (list frame parameter value) applied)
                 (setf (alist-get parameter params) value)))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'message) #'ignore))
      ;; Act
      (let ((result (zettel-workspace-tabbar-apply-row-count)))
        ;; Assert
        (should (= zettel-workspace--tabline-row-count result))
        (should (= zettel-workspace--tabline-row-count
                   (alist-get 'tab-bar-lines params)))
        (should (eq t (alist-get 'tab-bar-lines-keep-state params)))
        (should
         (equal (nreverse applied)
                (list (list 'frame-a 'tab-bar-lines-keep-state t)
                      (list 'frame-a 'tab-bar-lines 0)
                      (list 'frame-a 'tab-bar-lines
                            zettel-workspace--tabline-row-count))))))))

(ert-deftest zettel-workspace-test-tabbar-pin-frame-non-ns-sets-target-directly ()
  "Non-NS frames do not take the macOS-specific zero transition."
  (let ((params '((tab-bar-lines . 1)
                  (tab-bar-lines-keep-state)))
        (applied nil)
        (frame-inhibit-implied-resize '(tab-bar-lines)))
    (cl-letf (((symbol-function 'framep-on-display) (lambda (_frame) 'x))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter) (alist-get parameter params)))
              ((symbol-function 'set-frame-parameter)
               (lambda (frame parameter value)
                 (push (list frame parameter value) applied)
                 (setf (alist-get parameter params) value)))
              ((symbol-function 'zettel-workspace--ws-current-name)
               (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      (should (= 2 (zettel-workspace--tabbar-pin-frame 'frame-a 2)))
      (should
       (equal (nreverse applied)
              '((frame-a tab-bar-lines-keep-state t)
                (frame-a tab-bar-lines 2)))))))

(defmacro zettel-workspace-test-status--with-tabbar-frame (params &rest body)
  "Run BODY with `frame-a' as the only graphical frame, parameterized by PARAMS.
PARAMS is evaluated to an alist of frame parameters, bound in BODY as
`frame-params'; reads and writes go through it.  BODY also sees
`pinned', which collects each `zettel-workspace--tabbar-pin-frame' call so a
test can assert the re-assertion left an already-correct frame alone, and
`webview-shown', which BODY sets non-nil to put the webview on `frame-a'."
  (declare (indent 1))
  `(let ((frame-params ,params)
         (pinned nil)
         (webview-shown nil))
     (cl-letf (((symbol-function 'frame-list) (lambda () '(frame-a)))
               ((symbol-function 'display-graphic-p) (lambda (_frame) t))
               ((symbol-function 'zettel-workspace--tabbar-webview-shown-p)
                (lambda (_frame) webview-shown))
               ((symbol-function 'frame-parameter)
                (lambda (_frame parameter) (alist-get parameter frame-params)))
               ((symbol-function 'zettel-workspace--tabbar-pin-frame)
                (lambda (frame rows)
                  (push (list frame rows) pinned)
                  (setf (alist-get 'tab-bar-lines frame-params) rows
                        (alist-get 'tab-bar-lines-keep-state frame-params) t)
                  rows))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
               ((symbol-function 'zettel-workspace--emit-log) #'ignore))
       ,@body)))

(ert-deftest zettel-workspace-test-tabbar-reassert-repairs-startup-frame-reset ()
  "A `frame-notice-user-settings'-style frame without the keep-state lock is
re-pinned: `tab-bar-mode' writes `(tab-bar-lines . 1)' into
`default-frame-alist' alone, so the initial frame carries the row count
but nothing stops Emacs's own line recalculation from moving it."
  ;; Arrange: startup applied an alist that `tab-bar-mode' rewrote.
  (let ((default-frame-alist '((tab-bar-lines . 1))))
    (zettel-workspace-test-status--with-tabbar-frame
        (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count))
      ;; Act
      (let ((repinned (zettel-workspace--tabbar-reassert-row-count)))
        ;; Assert
        (should (equal repinned
                       (list (list 'frame-a zettel-workspace--tabline-row-count))))
        (should (= zettel-workspace--tabline-row-count
                   (alist-get 'tab-bar-lines frame-params)))
        (should (eq t (alist-get 'tab-bar-lines-keep-state frame-params)))))))

(ert-deftest zettel-workspace-test-tabbar-reassert-repairs-persp-hook-reset ()
  "The persp hook's `default-frame-alist' clobber is undone for new frames."
  ;; Arrange: `tab-bar--update-tab-bar-lines' with FRAMES = t rewrites the
  ;; alist to one line, which `tab-bar-lines-keep-state' does not protect.
  (let ((default-frame-alist '((tab-bar-lines . 1)
                               (tab-bar-lines-keep-state . t))))
    (zettel-workspace-test-status--with-tabbar-frame
        (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
              (cons 'tab-bar-lines-keep-state t))
      ;; Act
      (zettel-workspace--tabbar-reassert-row-count)
      ;; Assert
      (should (= zettel-workspace--tabline-row-count
                 (alist-get 'tab-bar-lines default-frame-alist)))
      (should (eq t (alist-get 'tab-bar-lines-keep-state
                               default-frame-alist))))))

(ert-deftest zettel-workspace-test-tabbar-reassert-leaves-two-line-frame-alone ()
  "An already-pinned frame is not pushed through the pin path again."
  ;; Arrange
  (let ((default-frame-alist
         (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
               (cons 'tab-bar-lines-keep-state t))))
    (zettel-workspace-test-status--with-tabbar-frame
        (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
              (cons 'tab-bar-lines-keep-state t))
      ;; Act
      (let ((repinned (zettel-workspace--tabbar-reassert-row-count)))
        ;; Assert
        (should-not repinned)
        (should-not pinned)))))

(ert-deftest zettel-workspace-test-fixed-height-tab-bar-appends-reassert-hooks ()
  "Installation appends the re-assertion after Doom's persp handler."
  (zettel-workspace-test-status--with-tabbar-install nil
    ;; Arrange
    (setq persp-activated-functions (list '+workspaces-load-tab-bar-data-h))
    ;; Act
    (zettel-workspace--install-fixed-height-tab-bar)
    ;; Assert
    (should (equal window-setup-hook
                   '(zettel-workspace--tabbar-reassert-row-count)))
    (should (equal persp-activated-functions
                   '(+workspaces-load-tab-bar-data-h
                     zettel-workspace--tabbar-reassert-row-count)))))

(ert-deftest zettel-workspace-test-fixed-height-tab-bar-hooks-window-changes ()
  "Installation puts the re-assertion on `window-configuration-change-hook'."
  (zettel-workspace-test-status--with-tabbar-install nil
    ;; Act
    (zettel-workspace--install-fixed-height-tab-bar)
    ;; Assert
    (should (equal window-configuration-change-hook
                   '(zettel-workspace--tabbar-reassert-row-count)))))

(ert-deftest zettel-workspace-test-fixed-height-tab-bar-hides-on-webview-frame ()
  "Installation pins a frame already showing the webview to zero rows."
  (zettel-workspace-test-status--with-tabbar-install '(frame-a)
    (cl-letf (((symbol-function 'zettel-workspace--tabbar-webview-shown-p)
               (lambda (_frame) t)))
      ;; Act
      (zettel-workspace--install-fixed-height-tab-bar)
      ;; Assert
      (should (equal pinned '((frame-a 0))))
      (should (= zettel-workspace--tabline-row-count
                 (alist-get 'tab-bar-lines default-frame-alist))))))

(ert-deftest zettel-workspace-test-tabbar-install-macro-leaks-no-hook ()
  "The install harness restores every hook the installer appends to."
  ;; Arrange
  (let ((outer-window-hook window-configuration-change-hook)
        (outer-setup-hook window-setup-hook))
    ;; Act
    (zettel-workspace-test-status--with-tabbar-install nil
      (zettel-workspace--install-fixed-height-tab-bar))
    ;; Assert
    (should (eq outer-window-hook window-configuration-change-hook))
    (should (eq outer-setup-hook window-setup-hook))))

(ert-deftest zettel-workspace-test-tabbar-reassert-hides-bar-when-webview-shown ()
  "A two-row frame that now shows the webview is re-pinned to zero rows."
  ;; Arrange
  (let ((default-frame-alist
         (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
               (cons 'tab-bar-lines-keep-state t))))
    (zettel-workspace-test-status--with-tabbar-frame
        (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
              (cons 'tab-bar-lines-keep-state t))
      (setq webview-shown t)
      ;; Act
      (let ((repinned (zettel-workspace--tabbar-reassert-row-count)))
        ;; Assert
        (should (equal repinned '((frame-a 0))))
        (should (= 0 (alist-get 'tab-bar-lines frame-params)))))))

(ert-deftest zettel-workspace-test-tabbar-reassert-shows-bar-when-webview-leaves ()
  "A hidden frame whose webview went off screen gets the fixed rows back."
  ;; Arrange: the webview was closed (`SPC o c') or a file took the frame.
  (let ((default-frame-alist
         (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
               (cons 'tab-bar-lines-keep-state t))))
    (zettel-workspace-test-status--with-tabbar-frame
        '((tab-bar-lines . 0) (tab-bar-lines-keep-state . t))
      ;; Act
      (let ((repinned (zettel-workspace--tabbar-reassert-row-count)))
        ;; Assert
        (should (equal repinned
                       (list (list 'frame-a zettel-workspace--tabline-row-count))))
        (should (= zettel-workspace--tabline-row-count
                   (alist-get 'tab-bar-lines frame-params)))))))

(ert-deftest zettel-workspace-test-tabbar-reassert-leaves-hidden-webview-frame-alone ()
  "A zero-row frame still showing the webview is not re-pinned."
  ;; Arrange
  (let ((default-frame-alist
         (list (cons 'tab-bar-lines zettel-workspace--tabline-row-count)
               (cons 'tab-bar-lines-keep-state t))))
    (zettel-workspace-test-status--with-tabbar-frame
        '((tab-bar-lines . 0) (tab-bar-lines-keep-state . t))
      (setq webview-shown t)
      ;; Act
      (let ((repinned (zettel-workspace--tabbar-reassert-row-count)))
        ;; Assert
        (should-not repinned)
        (should-not pinned)))))

(ert-deftest zettel-workspace-test-tabbar-reassert-keeps-default-rows-while-hidden ()
  "A hidden frame never writes zero rows into `default-frame-alist'."
  ;; Arrange: new frames start without the webview, so they need the bar.
  (let ((default-frame-alist '((tab-bar-lines . 1)
                               (tab-bar-lines-keep-state . t))))
    (zettel-workspace-test-status--with-tabbar-frame
        '((tab-bar-lines . 0) (tab-bar-lines-keep-state . t))
      (setq webview-shown t)
      ;; Act
      (zettel-workspace--tabbar-reassert-row-count)
      ;; Assert
      (should (= zettel-workspace--tabline-row-count
                 (alist-get 'tab-bar-lines default-frame-alist))))))

(ert-deftest zettel-workspace-test-tabbar-apply-row-count-keeps-webview-frame-hidden ()
  "The manual repair applies zero rows to a frame showing the webview."
  ;; Arrange
  (let ((params '((tab-bar-lines . 1) (tab-bar-lines-keep-state)))
        (pinned nil))
    (cl-letf (((symbol-function 'selected-frame) (lambda () 'frame-a))
              ((symbol-function 'zettel-workspace--tabbar-webview-shown-p)
               (lambda (_frame) t))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter) (alist-get parameter params)))
              ((symbol-function 'zettel-workspace--tabbar-pin-frame)
               (lambda (frame rows) (push (list frame rows) pinned) rows))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'message) #'ignore))
      ;; Act
      (let ((result (zettel-workspace-tabbar-apply-row-count)))
        ;; Assert
        (should (= 0 result))
        (should (equal pinned '((frame-a 0))))))))

(ert-deftest zettel-workspace-test-tabbar-target-rows-zero-with-webview ()
  "A frame showing the webview targets zero tab-bar rows."
  (cl-letf (((symbol-function 'zettel-workspace--tabbar-webview-shown-p)
             (lambda (_frame) t)))
    (should (= 0 (zettel-workspace--tabbar-target-rows 'frame-a)))))

;;;; Fullscreen mode keeps the bar over a shown workspace.
(ert-deftest zettel-workspace-test-tabbar-target-rows-fixed-in-fullscreen-mode ()
  "A frame showing a workspace's webview keeps the bar in fullscreen mode."
  (cl-letf (((symbol-function 'zettel-workspace--tabbar-webview-shown-p) (lambda (_frame) t))
            ((symbol-function 'zettel-workspace--ws-frame-name) (lambda (_frame) "one"))
            ((symbol-function 'zettel-workspace-roster-thread-p) (lambda (_ws) nil)))
    (let ((zettel-workspace-fullscreen-mode t))
      (should (= zettel-workspace--tabline-row-count
                 (zettel-workspace--tabbar-target-rows 'frame-a))))))

(ert-deftest zettel-workspace-test-tabbar-target-rows-fixed-for-a-shown-thread ()
  "A frame showing a chat thread's webview keeps the fixed row count."
  (cl-letf (((symbol-function 'zettel-workspace--tabbar-webview-shown-p) (lambda (_frame) t))
            ((symbol-function 'zettel-workspace--ws-frame-name)
             (lambda (frame) (and (eq frame 'frame-a) "chat/why")))
            ((symbol-function 'zettel-workspace-roster-thread-p) (lambda (ws) (equal ws "chat/why"))))
    (should (= zettel-workspace--tabline-row-count
               (zettel-workspace--tabbar-target-rows 'frame-a)))))

(ert-deftest zettel-workspace-test-tabbar-target-rows-zero-for-a-shown-workspace ()
  "A frame showing an agent workspace's webview hides the bar."
  (cl-letf (((symbol-function 'zettel-workspace--tabbar-webview-shown-p) (lambda (_frame) t))
            ((symbol-function 'zettel-workspace--ws-frame-name) (lambda (_frame) "one"))
            ((symbol-function 'zettel-workspace-roster-thread-p) (lambda (_ws) nil)))
    (should (= 0 (zettel-workspace--tabbar-target-rows 'frame-a)))))

(ert-deftest zettel-workspace-test-tabbar-target-rows-fixed-without-webview ()
  "A frame without the webview targets the fixed row count."
  (cl-letf (((symbol-function 'zettel-workspace--tabbar-webview-shown-p)
             (lambda (_frame) nil)))
    (should (= zettel-workspace--tabline-row-count
               (zettel-workspace--tabbar-target-rows 'frame-a)))))

(defmacro zettel-workspace-test-status--with-sole-window-buffer (name &rest body)
  "Run BODY with the selected frame's layout reduced to one window on NAME.
The buffer and the prior window configuration are both restored after."
  (declare (indent 1))
  `(let ((buf (get-buffer-create ,name)))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (set-window-buffer (selected-window) buf)
           ,@body)
       (kill-buffer buf))))

(ert-deftest zettel-workspace-test-tabbar-webview-shown-p-sees-webview-window ()
  "A window on the frame showing an agent webview buffer counts as shown."
  (zettel-workspace-test-status--with-sole-window-buffer "*agent-frontend-tabbar-ws*"
    (should (zettel-workspace--tabbar-webview-shown-p (selected-frame)))))

(ert-deftest zettel-workspace-test-tabbar-webview-shown-p-ignores-file-window ()
  "A frame whose only window shows an ordinary buffer has no webview."
  (zettel-workspace-test-status--with-sole-window-buffer "tabbar-plain-file.el"
    (should-not (zettel-workspace--tabbar-webview-shown-p (selected-frame)))))

(ert-deftest zettel-workspace-test-tabbar-webview-shown-p-ignores-input-panel ()
  "The input composer alone is not the webapp, so the bar stays shown."
  (zettel-workspace-test-status--with-sole-window-buffer "*agent-panel-input-tabbar-ws*"
    (should-not (zettel-workspace--tabbar-webview-shown-p (selected-frame)))))

;;;; ---- The hibernation split --------------------------------------------

;;;; ---- The two context cuts --------------------------------------------

;;;; ---- Daemon-link indicator (Emacs's own command-plane fact) ----------


;;;; ---- The roster is the state ----------------------------------------

(defmacro zettel-workspace-test-status--with-arm (ws arm &rest body)
  "Run BODY with WS's roster status arm answered as ARM."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-status-for-ws)
              (lambda (name) (if (equal name ,ws) ,arm nil))))
     ,@body))

(ert-deftest zettel-workspace-test-status-tab-state-is-the-rows-arm ()
  "A workspace's tab state is its roster row's status arm."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-arm "alpha" :thinking
      ;; Act / Assert
      (should (eq (zettel-workspace-status-tab-state "alpha") :thinking)))))

(ert-deftest zettel-workspace-test-status-tab-state-is-recorded-once-per-arm ()
  "Every redisplay resolves the tab state; only a new arm is recorded."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-test-status--with-arm "alpha" :thinking
          ;; Act
          (zettel-workspace-status-tab-state "alpha")
          (zettel-workspace-status-tab-state "alpha")))
      ;; Assert
      (should (equal logged '("elisp.status.tab-state: ws=alpha arm=:thinking"))))))

(ert-deftest zettel-workspace-test-status-tab-state-is-recorded-when-its-arm-changes ()
  "A tab whose arm moved records the new one."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-test-status--with-arm "alpha" :thinking
          (zettel-workspace-status-tab-state "alpha"))
        ;; Act
        (zettel-workspace-test-status--with-arm "alpha" :done
          (zettel-workspace-status-tab-state "alpha")))
      ;; Assert
      (should (equal (car logged) "elisp.status.tab-state: ws=alpha arm=:done")))))

(ert-deftest zettel-workspace-test-status-tab-state-is-nil-before-the-first-push ()
  "A workspace the roster has not spoken about is drawn uncoloured."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-arm "alpha" :ready
      ;; Act / Assert
      (should (null (zettel-workspace-status-tab-state "beta"))))))

;;;; ---- Rendering a workspace that owns no durable log sink -------------
;;
;; The tab renderer logs against the workspace it is drawing.  A workspace
;; whose directory is a scratch path or has been deleted owns no durable
;; sink, and a single render of one such workspace once wrote 22 ERROR
;; lines.  RENDERING MUST NOT FAIL OR SPAM over an unavailable directory.

(ert-deftest zettel-workspace-test-status-tab-state-renders-a-workspace-with-no-sink ()
  "A tab whose workspace owns no durable sink is still drawn."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-log-sink-on
      (let ((zettel-workspace--log-context-workspace nil)
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          (zettel-workspace-test-status--with-arm "sinkless" :thinking
            ;; Act / Assert
            (should (eq (zettel-workspace-status-tab-state "sinkless") :thinking))))))))

(ert-deftest zettel-workspace-test-status-tab-state-with-no-sink-records-no-routing-error ()
  "Drawing such a tab repeatedly must not produce a routing-error flood."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-log-sink-on
      (let ((zettel-workspace--log-context-workspace nil)
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          (zettel-workspace-test-status--with-arm "sinkless" :thinking
            ;; Act
            (dotimes (_ 5) (zettel-workspace-status-tab-state "sinkless"))))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents sink)
          (should-not (string-match-p "log-routing-error" (buffer-string))))))))

;;;; ---- The five colour classes, arm by arm ----------------------------

(defun zettel-workspace-test-status--arms-taking (color)
  "Return every arm the tab bar paints COLOR."
  (mapcar #'car
          (cl-remove-if-not (lambda (row) (equal (cdr row) color))
                            zettel-workspace-status-tab-bar-color-table)))

(ert-deftest zettel-workspace-test-status-every-arm-has-a-tab-colour ()
  "Every arm answers with a colour: an unpainted dot is not a state."
  ;; Act / Assert
  (dolist (arm zettel-workspace-wire-roster-row-status-keywords)
    (should (stringp (zettel-workspace-status-tab-color arm)))))

(ert-deftest zettel-workspace-test-status-the-blue-band-is-the-unusable-workspace ()
  "Blue is every way the workspace is UNUSABLE right now (owner ruling,
2026-10-02): an zettel fault, a network fault and a refused close.  A
turn that died with zettel's machinery is one (owner ruling,
2026-10-06), and so is the daemon itself being impaired.  Every wait on
the vendor (submitting, awaiting a response, a silent vendor) is blue too
(owner ruling, 2026-12-01), which leaves the composer open."
  ;; Act / Assert
  (should (equal (sort (zettel-workspace-test-status--arms-taking "blue") #'string<)
                 (sort (list :severed :dead :start-failed :turn-died :network-fault
                             :finishing :daemon-impaired
                             :submitting :awaiting-response :vendor-silent)
                       #'string<))))

(ert-deftest zettel-workspace-test-tab-spec-turn-died-is-blue ()
  "A turn-died tab paints BLUE on the tab bar, unselected."
  (should (equal (plist-get (zettel-workspace--tab-spec :turn-died nil) :bg)
                 zettel-workspace--color-init-blue)))

(ert-deftest zettel-workspace-test-status-the-turquoise-band-is-the-usable-fault ()
  "Turquoise is every way something went wrong while the workspace stays
usable (owner ruling, 2026-09-28)."
  ;; Act / Assert
  (should (equal (sort (zettel-workspace-test-status--arms-taking "turquoise") #'string<)
                 (sort (list :degraded :turn-failed
                             :vendor-blocked :vendor-fault :api-retrying)
                       #'string<))))

(ert-deftest zettel-workspace-test-status-purple-is-the-queued-or-running-merge ()
  "Purple is spent on the merges with no verdict yet, and on nothing
else: no merge fact is shown before the requesting turn ends, so there is
no enqueuing arm (merge-landing.md, Landed change 1); a merge that holds
the workspace and waits for it to fall free is `:merge-queued' (owner
ruling, 2026-10-13).  An async merge of the workspace's own branch is no
arm: it paints only the tab's [N] run."
  ;; Act / Assert
  (should (equal (sort (zettel-workspace-test-status--arms-taking "purple") #'string<)
                 (sort (list :merge-queued :merging) #'string<))))

(ert-deftest zettel-workspace-test-status-every-settled-or-waiting-merge-arm-draws-the-merge-glyph ()
  "Every merge arm but an active merge maps to the merge glyph (owner ruling,
2026-10-13)."
  (dolist (row zettel-workspace-status-merge-glyphs)
    (unless (eq (car row) :merging)
      (should (equal (cdr row) "merge")))))

(ert-deftest zettel-workspace-test-status-an-active-merge-draws-the-exchange-glyph ()
  "An active merge maps to the exchange glyph, the sidebar's and the feed's mark."
  (should (equal (cdr (assq :merging zettel-workspace-status-merge-glyphs)) "exchange")))

(ert-deftest zettel-workspace-test-status-red-is-the-agent-holding-the-turn ()
  "Red is a turn in flight the vendor is answering."
  ;; Act / Assert
  (should (equal (sort (zettel-workspace-test-status--arms-taking "red") #'string<)
                 (sort (list :thinking :clearing :compacting)
                       #'string<))))

(ert-deftest zettel-workspace-test-status-every-wait-on-the-vendor-is-blue ()
  "A turn waiting on the vendor takes blue (owner ruling, 2026-11-30)."
  ;; Act / Assert
  (dolist (arm zettel-workspace-status-vendor-wait-arms)
    (should (equal (alist-get arm zettel-workspace-status-color-table) "blue"))))

(ert-deftest zettel-workspace-test-status-yellow-is-detached-work-alone ()
  "Yellow is the one state between a running turn and nothing running."
  ;; Act / Assert
  (should (equal (zettel-workspace-test-status--arms-taking "yellow") '(:idle-async))))

(ert-deftest zettel-workspace-test-status-green-is-ready-or-landed ()
  "Green covers ready, done, interrupted, a permission, question or cold
gate, an interrupt landing and a terminal merge, landed or failed: the
workspace is ready for the user (owner ruling, 2026-10-13)."
  ;; Act / Assert
  (should (equal (sort (zettel-workspace-test-status--arms-taking "green") #'string<)
                 (sort (list :ready :done :interrupted :permission :question
                             :cold-gate :waiting :merged :merge-failed)
                       #'string<))))

(ert-deftest zettel-workspace-test-status-a-question-gate-paints-the-tab-done-green ()
  "A question gate paints the tab the green a finished turn does (owner
ruling, 2026-10-08), never the red of a working turn."
  ;; Arrange
  (let ((question (alist-get :question zettel-workspace--tab-palette))
        (done (alist-get :done zettel-workspace--tab-palette)))
    ;; Act / Assert
    (should (equal (plist-get (plist-get question :unselected) :bg)
                   (plist-get (plist-get done :unselected) :bg)))))

(ert-deftest zettel-workspace-test-status-none-is-a-real-answer ()
  "The grey arms take no colour: no session, incidentally inactive, a
session booting (owner ruling, 2026-10-13)."
  ;; Act / Assert
  (should (equal (sort (zettel-workspace-test-status--arms-taking "none") #'string<)
                 (sort (list :none :inactive :init) #'string<))))

(ert-deftest zettel-workspace-test-status-an-unknown-arm-paints-nothing ()
  "An arm this build does not know is a breach the codec already refused;
reaching the palette with one paints nothing rather than guessing."
  ;; Arrange
  (cl-letf (((symbol-function 'zettel-workspace--emit-error) #'ignore))
    ;; Act / Assert
    (should (equal (zettel-workspace-status-tab-color :not-an-arm) "none"))))

;;;; ---- Glyphs ----------------------------------------------------------

(ert-deftest zettel-workspace-test-status-a-merge-in-flight-or-landed-draws-no-glyph ()
  "A queued, waiting, running or landed merge draws no glyph on the tab: the
purple already says a merge is in flight, and a landed merge shows nothing
\(owner ruling, 2026-10-11)."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (dolist (arm '(:merge-queued :merging :merged))
      ;; Act / Assert
      (should (null (zettel-workspace-status-tab-glyph "alpha" arm))))))

(ert-deftest zettel-workspace-test-status-a-merge-failed-tab-draws-the-merge-glyph ()
  "A `:merge-failed\=' tab draws the merge glyph before its name."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (equal (zettel-workspace-status-tab-glyph "alpha" :merge-failed) "merge"))))

(ert-deftest zettel-workspace-test-status-a-merge-failed-glyph-is-inked-red ()
  "A failed merge\='s glyph is red on its green tab (owner ruling, 2026-10-13)."
  ;; Act / Assert
  (should (equal (zettel-workspace-status--glyph-ink-color :merge-failed)
                 zettel-workspace--color-thinking-red)))

(ert-deftest zettel-workspace-test-status-a-compacting-tab-draws-an-orange-dot ()
  "A compacting turn draws the dot inked orange on its red tab."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (equal (list (zettel-workspace-status-tab-glyph "alpha" :compacting)
                         (zettel-workspace-status--glyph-ink-color :compacting))
                   (list zettel-workspace-status-dot-glyph zettel-workspace--color-compaction-orange)))))

(ert-deftest zettel-workspace-test-status-a-wait-on-the-vendor-draws-the-blue-tab ()
  "A turn waiting on the vendor draws the same palette row as a severed one."
  ;; Act / Assert
  (dolist (arm zettel-workspace-status-vendor-wait-arms)
    (should (equal (alist-get arm zettel-workspace--tab-palette)
                   (alist-get :severed zettel-workspace--tab-palette)))))

(ert-deftest zettel-workspace-test-status-an-uninked-glyph-takes-no-foreground ()
  "A glyph on an arm with no ink keeps the tab\='s foreground."
  ;; Act / Assert
  (should (null (zettel-workspace-status--glyph-ink-color :permission))))

(ert-deftest zettel-workspace-test-status-an-ink-with-no-color-fails-loudly ()
  "An ink this renderer has no color for is logged and signalled."
  ;; Arrange
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into logged)))
      (let ((zettel-workspace-status-glyph-inks '((:thinking . "chartreuse"))))
        ;; Act / Assert
        (should-error (zettel-workspace-status--glyph-ink-color :thinking))
        (should (string-match-p "ink \"chartreuse\" of arm :thinking has no color" (car logged)))))))

(ert-deftest zettel-workspace-test-status-every-drawn-merge-arm-has-a-glyph ()
  "Every merge arm the tab bar draws takes its character from the one
merge glyph table, so a drawn arm cannot carry a hand-rolled character."
  ;; Act / Assert
  (dolist (arm zettel-workspace-status-tab-bar-merge-glyph-arms)
    (should (stringp (alist-get arm zettel-workspace-status-merge-glyphs)))))

(defmacro zettel-workspace-test-status--with-one-shot (one-shot &rest body)
  "Run BODY with every workspace's roster one-shot mark stubbed to ONE-SHOT."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-one-shot-for-ws)
              (lambda (_ws) ,one-shot)))
     ,@body))

(ert-deftest zettel-workspace-test-status-a-working-one-shot-draws-the-target ()
  "A one-shot draws its target while it works: submitting, thinking or clearing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-one-shot t
      (dolist (arm '(:submitting :thinking :clearing))
        ;; Act / Assert
        (should (equal (zettel-workspace-status-tab-glyph "alpha" arm)
                       zettel-workspace-status-one-shot-glyph))))))

(ert-deftest zettel-workspace-test-status-a-one-shot-not-working-draws-its-arms-own-glyph ()
  "A one-shot on any other arm draws as any workspace does (owner ruling,
2026-10-13): no target on a compaction, a turn end, a gate or a merge."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-one-shot t
      (dolist (arm '(:compacting :done :idle-async :permission :cold-gate
                     :merge-queued :merging :merge-failed))
        ;; Act
        (let ((drawn (zettel-workspace-status-tab-glyph "alpha" arm)))
          ;; Assert
          (should-not (equal drawn zettel-workspace-status-one-shot-glyph)))))))

(ert-deftest zettel-workspace-test-status-the-working-one-shot-outranks-the-attention-marker ()
  "A working one-shot with an unseen notification draws its mark."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-one-shot t
      (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
        (puthash "alpha" t zettel-workspace-status--marker-on)
        ;; Act / Assert
        (should (equal (zettel-workspace-status-tab-glyph "alpha" :thinking)
                       zettel-workspace-status-one-shot-glyph))))))

(ert-deftest zettel-workspace-test-status-a-workspace-that-is-no-one-shot-draws-no-mark ()
  "A workspace with no one-shot mark draws no one-shot glyph."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-one-shot nil
      ;; Act / Assert
      (should (null (zettel-workspace-status-tab-one-shot-glyph "alpha" :thinking))))))

(ert-deftest zettel-workspace-test-status-a-cold-gate-tab-draws-a-snowflake ()
  "A `:cold-gate\=' tab draws the snowflake between `[N]\=' and its name: the session
has gone cold (owner ruling, 2026-10-13)."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (equal (zettel-workspace-status-tab-glyph "alpha" :cold-gate) "snowflake"))))

(ert-deftest zettel-workspace-test-status-a-permission-tab-draws-an-exclamation-emoji ()
  "A `:permission\=' tab draws the exclamation mark between `[N]\=' and its name."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (equal (zettel-workspace-status-tab-glyph "alpha" :permission) "exclaim"))))

(ert-deftest zettel-workspace-test-status-a-question-tab-draws-a-question-emoji ()
  "A `:question\=' tab draws the question mark between `[N]\=' and its name."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (equal (zettel-workspace-status-tab-glyph "alpha" :question) "ask"))))

(ert-deftest zettel-workspace-test-status-a-gate-glyph-outranks-the-attention-marker ()
  "A gate with an unseen notification draws its glyph, not the marker."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
      (puthash "alpha" t zettel-workspace-status--marker-on)
      ;; Act / Assert
      (should (equal (zettel-workspace-status-tab-glyph "alpha" :permission) "exclaim")))))

(ert-deftest zettel-workspace-test-status-a-waiting-tab-draws-no-gate-glyph ()
  "`:waiting\=' is not a gate's card, so it draws no gate glyph."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (null (zettel-workspace-status-tab-glyph "alpha" :waiting)))))

(ert-deftest zettel-workspace-test-status-an-inactive-or-booting-row-draws-no-glyph ()
  "An incidentally inactive workspace and a booting one draw no glyph: they
are grey, with nothing to report (owner ruling, 2026-10-13)."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (dolist (arm '(:inactive :init))
      ;; Act / Assert
      (should (null (zettel-workspace-status-tab-glyph "alpha" arm))))))

(ert-deftest zettel-workspace-test-status-an-ordinary-arm-draws-no-glyph ()
  "A lifecycle arm reports itself with its colour."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should (null (zettel-workspace-status-tab-glyph "alpha" :thinking)))))

(ert-deftest zettel-workspace-test-status-an-attention-marker-draws-a-glyph ()
  "An unseen notification is the marker, on any lifecycle arm."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
      (puthash "alpha" t zettel-workspace-status--marker-on)
      ;; Act / Assert
      (should (equal (zettel-workspace-status-tab-glyph "alpha" :thinking)
                     zettel-workspace-status-attention-glyph)))))

;;;; ---- The glyph's image: one shared height, never a taller row ------------

(defmacro zettel-workspace-test-status--on-graphic-frame (row scale &rest body)
  "Run BODY as on a graphic frame whose tab bar\='s text row is ROW pixels.
The frame\='s backing scale is SCALE and its text font Menlo-13.  Every
row measured answers ROW, as a row holding an image no taller than the
text\='s does."
  (declare (indent 2))
  `(let ((zettel-workspace-status--glyph-image-heights (make-hash-table :test 'equal)))
     (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
               ((symbol-function 'face-font) (lambda (&rest _) "Menlo-13"))
               ((symbol-function 'frame-scale-factor) (lambda (&rest _) ,scale))
               ((symbol-function 'zettel-workspace--emit-log) #'ignore)
               ((symbol-function 'zettel-workspace-status--row-height) (lambda (_frame _text) ,row)))
       ,@body)))

(ert-deftest zettel-workspace-test-status-glyph-image-height-is-the-text-row ()
  "Every glyph image draws exactly as tall as the measured text row."
  ;; Arrange
  (zettel-workspace-test-status--on-graphic-frame 15 2.0
    ;; Act / Assert
    (should (= (zettel-workspace-status-glyph-image-height) 15))))

(ert-deftest zettel-workspace-test-status-glyph-image-height-measures-the-image-row ()
  "The row holding an image of the text row\='s height is measured beside it."
  ;; Arrange
  (let (measured)
    (zettel-workspace-test-status--on-graphic-frame 15 2.0
      (cl-letf (((symbol-function 'zettel-workspace-status--row-height)
                 (lambda (_frame text) (push text measured) 15)))
        ;; Act
        (zettel-workspace-status-glyph-image-height)
        ;; Assert
        (should (equal (image-property (get-text-property 1 'display (car measured)) :height)
                       30))))))

(ert-deftest zettel-workspace-test-status-glyph-image-height-with-a-grown-row-fails-loudly ()
  "An image the text row\='s height growing the row is an invariant
violation: logged with its measurements, then signalled, and nothing cached."
  ;; Arrange
  (let (logged)
    (zettel-workspace-test-status--on-graphic-frame 15 2.0
      (cl-letf (((symbol-function 'zettel-workspace-status--row-height)
                 (lambda (_frame text) (if (= (length text) 1) 15 16)))
                ((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into logged)))
        ;; Act / Assert
        (should-error (zettel-workspace-status-glyph-image-height))
        (should (string-match-p "glyph-image-height: text-font=Menlo-13 text-row=15 image-row=16"
                                (car logged)))
        (should (= (hash-table-count zettel-workspace-status--glyph-image-heights) 0))))))

(ert-deftest zettel-workspace-test-status-glyph-image-height-is-measured-once-per-text-font ()
  "A second ask with the same text font answers from the cache."
  ;; Arrange
  (let ((measures 0))
    (zettel-workspace-test-status--on-graphic-frame 15 2.0
      (cl-letf (((symbol-function 'zettel-workspace-status--row-height)
                 (lambda (_frame _text) (cl-incf measures) 15)))
        (zettel-workspace-status-glyph-image-height)
        (let ((first measures))
          ;; Act
          (zettel-workspace-status-glyph-image-height)
          ;; Assert
          (should (= measures first)))))))

(ert-deftest zettel-workspace-test-status-glyph-image-cases ()
  "A glyph image is its picture, rasterized at the backing scale, drawn
centered at its logical height, filled with the ink when there is one."
  (dolist (case
           ;; (NAME HEIGHT COLOR SCALE) -> (:height :scale :ascent :foreground)
           `(("a Retina frame rasterizes at twice the height"
              ("dot" 15 nil 2.0) (30 0.5 center nil))
             ("a 1x frame rasterizes at the height"
              ("dot" 15 nil 1.0) (15 1.0 center nil))
             ("an ink fills the picture's currentColor"
              ("merge" 15 "#ff0000" 2.0) (30 0.5 center "#ff0000"))))
    (pcase-let ((`(,label (,name ,height ,color ,scale) ,want) case))
      (cl-letf (((symbol-function 'frame-scale-factor) (lambda (&rest _) scale)))
        ;; Act
        (let ((image (zettel-workspace-status--glyph-image name height color nil)))
          ;; Assert
          (should (equal (cons label (mapcar (lambda (prop) (image-property image prop))
                                             '(:height :scale :ascent :foreground)))
                         (cons label want))))))))

(ert-deftest zettel-workspace-test-status-glyph-image-draws-the-named-picture ()
  "A glyph image is NAME\='s SVG from images/glyphs/."
  ;; Arrange
  (cl-letf (((symbol-function 'frame-scale-factor) (lambda (&rest _) 1.0)))
    ;; Act
    (let ((image (zettel-workspace-status--glyph-image "snowflake" 15 nil nil)))
      ;; Assert
      (should (equal (list (image-property image :type)
                           (file-name-nondirectory (image-property image :file)))
                     '(svg "snowflake.svg"))))))

(ert-deftest zettel-workspace-test-status-every-glyph-name-has-a-character-and-a-picture ()
  "Every glyph name a tab can draw resolves through the one shared shape:
a character in `zettel-workspace-status-glyph-chars' and a picture in
images/glyphs/.  A table naming a glyph drawn some other way fails here."
  ;; Arrange
  (let ((names (delete-dups
                (append (mapcar #'cdr zettel-workspace-status-gate-glyphs)
                        (mapcar #'cdr zettel-workspace-status-merge-glyphs)
                        (list zettel-workspace-status-one-shot-glyph
                              zettel-workspace-status-dot-glyph
                              zettel-workspace-status-attention-glyph)))))
    (dolist (name names)
      ;; Act / Assert
      (should (stringp (zettel-workspace-status--glyph-char name)))
      (should (file-exists-p (zettel-workspace-status--glyph-file name))))))

(ert-deftest zettel-workspace-test-status-every-picture-is-cropped-to-its-full-height ()
  "Every glyph picture\='s viewBox is 16 units tall, as its picture is: drawn
at one height, every glyph is that tall on screen."
  (dolist (row zettel-workspace-status-glyph-chars)
    ;; Arrange
    (let ((svg (with-temp-buffer
                 (insert-file-contents (zettel-workspace-status--glyph-file (car row)))
                 (buffer-string))))
      ;; Act / Assert
      (should (equal (cons (car row) (and (string-match "viewBox=\"0 0 [0-9.]+ \\([0-9.]+\\)\"" svg)
                                          (match-string 1 svg)))
                     (cons (car row) "16"))))))

(ert-deftest zettel-workspace-test-status-glyph-file-with-no-picture-fails-loudly ()
  "A glyph name with no picture is a broken checkout: logged, then signalled."
  ;; Arrange
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into logged)))
      ;; Act / Assert
      (should-error (zettel-workspace-status--glyph-file "no-such-glyph"))
      (should (string-match-p "glyph-file: glyph \"no-such-glyph\" has no picture at .*no-such-glyph\\.svg"
                              (car logged))))))

(ert-deftest zettel-workspace-test-status-glyph-char-with-no-row-fails-loudly ()
  "A glyph name with no character is an inconsistent table: logged, then signalled."
  ;; Arrange
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into logged)))
      ;; Act / Assert
      (should-error (zettel-workspace-status--glyph-char "no-such-glyph"))
      (should (string-match-p "glyph-char: glyph \"no-such-glyph\" has no character"
                              (car logged))))))

(ert-deftest zettel-workspace-test-status-tab-glyph-run-on-a-graphic-frame-is-the-image ()
  "On a graphic frame the run is the glyph\='s character displayed as its
image, at the text row\='s height."
  ;; Arrange
  (zettel-workspace-test-status--on-graphic-frame 15 1.0
    ;; Act
    (let* ((run (zettel-workspace-status-tab-glyph-run :permission "exclaim"))
           (image (get-text-property 0 'display run)))
      ;; Assert
      (should (equal (list (substring-no-properties run)
                           (file-name-nondirectory (image-property image :file))
                           (image-property image :height))
                     '("❗" "exclaim.svg" 15))))))

(ert-deftest zettel-workspace-test-status-tab-glyph-run-on-a-graphic-frame-carries-the-ink ()
  "An inked arm\='s image is filled with the ink."
  ;; Arrange
  (zettel-workspace-test-status--on-graphic-frame 15 1.0
    ;; Act
    (let ((run (zettel-workspace-status-tab-glyph-run :merge-failed "merge")))
      ;; Assert
      (should (equal (image-property (get-text-property 0 'display run) :foreground)
                     zettel-workspace--color-thinking-red)))))

(ert-deftest zettel-workspace-test-status-tab-glyph-run-on-a-text-frame-is-the-inked-character ()
  "A text frame cannot draw an image: the run is the character, in the ink."
  ;; Arrange
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    ;; Act
    (let ((run (zettel-workspace-status-tab-glyph-run :compacting "dot")))
      ;; Assert
      (should (equal (list run (get-text-property 0 'face run))
                     (list "●" (list :foreground zettel-workspace--color-compaction-orange)))))))

(ert-deftest zettel-workspace-test-status-tab-glyph-run-on-a-text-frame-without-ink-is-plain ()
  "An uninked glyph on a text frame is its character with no face."
  ;; Arrange
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    ;; Act
    (let ((run (zettel-workspace-status-tab-glyph-run :question "ask")))
      ;; Assert
      (should (equal (list run (get-text-property 0 'face run)) '("❓" nil))))))

;;;; ---- The blink cadence (frontend.v1 RosterRowAttention) --------------

(defmacro zettel-workspace-test-status--capturing-timers (var &rest body)
  "Run BODY recording every `run-with-timer' delay and thunk onto VAR."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'run-with-timer)
                (lambda (delay _repeat fn &rest args)
                  (push (list delay fn args) ,var)
                  (timer-create)))
               ((symbol-function 'zettel-workspace--register-timer)
                (lambda (_key timer) timer))
               ((symbol-function 'zettel-workspace--cancel-timer-key) #'ignore))
       ,@body)))

;;;; ---- Timed on/off schedules (arm and cancel) -------------------------

(ert-deftest zettel-workspace-test-status-arm-schedule-arms-one-timer-per-step ()
  "Every step of the schedule gets its own timer at its own delay."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status--arm-schedule '((0.0 . t) (0.3 . nil)) #'identity #'ignore)
      ;; Assert
      (should (equal (mapcar #'car (nreverse steps)) '(0.0 0.3))))))

(ert-deftest zettel-workspace-test-status-arm-schedule-passes-args-then-on ()
  "A step calls FN with the caller's ARGS followed by the step's ON."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status--arm-schedule '((0.0 . t) (0.3 . nil)) #'identity #'ignore "a" "b")
      ;; Assert
      (should (equal (mapcar (lambda (step) (nth 2 step)) (nreverse steps))
                     '(("a" "b" t) ("a" "b" nil)))))))

(ert-deftest zettel-workspace-test-status-arm-schedule-keys-each-step-by-index ()
  "Step INDEX is registered under KEY-FN's key for INDEX."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((keys nil))
      (cl-letf (((symbol-function 'run-with-timer) (lambda (&rest _) (timer-create)))
                ((symbol-function 'zettel-workspace--register-timer)
                 (lambda (key timer) (push key keys) timer)))
        ;; Act
        (zettel-workspace-status--arm-schedule
         '((0.0 . t) (0.3 . nil) (0.6 . t))
         (lambda (i) (intern (format "k%d" i))) #'ignore))
      ;; Assert
      (should (equal (nreverse keys) '(k0 k1 k2))))))

(ert-deftest zettel-workspace-test-status-arm-schedule-answers-the-step-count ()
  "The return value is the number of steps armed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers _steps
      ;; Act / Assert
      (should (= (zettel-workspace-status--arm-schedule '((0.0 . t) (0.3 . nil)) #'identity #'ignore)
                 2)))))

(ert-deftest zettel-workspace-test-status-arm-schedule-of-nothing-arms-nothing ()
  "An empty schedule arms no timer."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status--arm-schedule nil #'identity #'ignore)
      ;; Assert
      (should (null steps)))))

(ert-deftest zettel-workspace-test-status-cancel-schedule-cancels-every-step-key ()
  "Cancelling cancels the key of every step, in index order."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((cancelled nil))
      (cl-letf (((symbol-function 'zettel-workspace--cancel-timer-key)
                 (lambda (key) (push key cancelled))))
        ;; Act
        (zettel-workspace-status--cancel-schedule
         '((0.0 . t) (0.3 . nil)) (lambda (i) (intern (format "k%d" i)))))
      ;; Assert
      (should (equal (nreverse cancelled) '(k0 k1))))))

(ert-deftest zettel-workspace-test-status-blink-arms-through-the-schedule-helper ()
  "The attention blink arms its cadence through the shared schedule helper,
not a hand-rolled timer loop that could drift from it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((armed nil))
      (cl-letf (((symbol-function 'zettel-workspace-status--arm-schedule)
                 (lambda (schedule _key-fn fn &rest args)
                   (push (list schedule fn args) armed))))
        ;; Act
        (zettel-workspace-status-blink-tab "alpha"))
      ;; Assert
      (should (equal armed (list (list zettel-workspace-status-blink-schedule
                                       #'zettel-workspace-status--set-marker
                                       '("alpha"))))))))

(ert-deftest zettel-workspace-test-status-clear-attention-cancels-through-the-schedule-helper ()
  "Clearing the marker cancels the blink through the shared schedule helper."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((cancelled nil))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
                ((symbol-function 'zettel-workspace-status--cancel-schedule)
                 (lambda (schedule _key-fn) (push schedule cancelled))))
        ;; Act
        (zettel-workspace-status-clear-attention "alpha"))
      ;; Assert
      (should (equal cancelled (list zettel-workspace-status-blink-schedule))))))

(ert-deftest zettel-workspace-test-status-blink-schedules-five-steps ()
  "Two blinks then steady is five marker changes, not four and not six."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status-blink-tab "alpha")
      ;; Assert
      (should (equal (length (nreverse steps)) 5)))))

(ert-deftest zettel-workspace-test-status-blink-uses-the-canonical-instants ()
  "ON at 0 ms, OFF at 500, ON at 1000, OFF at 1500, steady from 2000 —
exactly the cadence specified once on frontend.v1 RosterRowAttention."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status-blink-tab "alpha")
      ;; Assert
      (should (equal (mapcar #'car (nreverse steps)) '(0.0 0.5 1.0 1.5 2.0))))))

(ert-deftest zettel-workspace-test-status-blink-alternates-the-marker ()
  "The marker goes on, off, on, off, then steady ON."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status-blink-tab "alpha")
      ;; Assert
      (should (equal (mapcar (lambda (step) (cadr (nth 2 step))) (nreverse steps))
                     '(t nil t nil t))))))

(ert-deftest zettel-workspace-test-status-blink-targets-the-named-workspace ()
  "Every step is about the workspace the notification named."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status-blink-tab "alpha")
      ;; Assert
      (should (cl-every (lambda (step) (equal (car (nth 2 step)) "alpha"))
                        (nreverse steps))))))

(ert-deftest zettel-workspace-test-status-blink-restarts-under-a-second-call ()
  "A second call while blinking RESTARTS the cadence: each step is armed
under a deterministic per-workspace key that replaces its predecessor."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((keys nil))
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (&rest _) (timer-create)))
                ((symbol-function 'zettel-workspace--register-timer)
                 (lambda (key timer) (push key keys) timer)))
        (zettel-workspace-status-blink-tab "alpha")
        ;; Act
        (zettel-workspace-status-blink-tab "alpha"))
      ;; Assert — ten registrations over five distinct keys.
      (should (equal (length (delete-dups (copy-sequence keys))) 5)))))

(ert-deftest zettel-workspace-test-status-a-blink-step-draws-the-marker ()
  "The step's effect is the marker, and it repaints."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore))
        ;; Act
        (zettel-workspace-status--set-marker "alpha" t)
        ;; Assert
        (should (zettel-workspace-status-attention-visible-p "alpha"))))))

(ert-deftest zettel-workspace-test-status-clearing-attention-removes-the-marker ()
  "The marker is cleared when it leaves the row — the daemon retracts it
on SelectWorkspace and re-pushes the roster."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
                ((symbol-function 'zettel-workspace--cancel-timer-key) #'ignore))
        (puthash "alpha" t zettel-workspace-status--marker-on)
        ;; Act
        (zettel-workspace-status-clear-attention "alpha")
        ;; Assert
        (should-not (zettel-workspace-status-attention-visible-p "alpha"))))))

(ert-deftest zettel-workspace-test-status-clearing-attention-cancels-the-blink ()
  "A blink still in flight must not paint a marker already retracted."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((cancelled nil))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
                ((symbol-function 'zettel-workspace--cancel-timer-key)
                 (lambda (key) (push key cancelled))))
        ;; Act
        (zettel-workspace-status-clear-attention "alpha")
        ;; Assert
        (should (equal (length cancelled)
                       (length zettel-workspace-status-blink-schedule)))))))


;;;; ---- The switch flash -------------------------------------------------

(ert-deftest zettel-workspace-test-status-switch-flash-flashes-once-for-250ms ()
  "Selected at 0 ms, unselected from 150, selected again from 400."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status-flash-switched-tab "alpha")
      ;; Assert
      (should (equal (mapcar (lambda (step) (cons (car step) (cadr (nth 2 step))))
                             (nreverse steps))
                     '((0.0 . nil) (0.15 . t) (0.4 . nil)))))))

(ert-deftest zettel-workspace-test-status-switch-flash-targets-the-switched-to-workspace ()
  "Every step is about the workspace switched to."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--capturing-timers steps
      ;; Act
      (zettel-workspace-status-flash-switched-tab "alpha")
      ;; Assert
      (should (cl-every (lambda (step) (equal (car (nth 2 step)) "alpha"))
                        steps)))))

(ert-deftest zettel-workspace-test-status-switch-flash-keys-are-shared-across-workspaces ()
  "A flash for a second workspace re-arms the SAME keys, replacing the first
workspace's pending steps rather than running beside them."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((keys nil))
      (cl-letf (((symbol-function 'run-with-timer) (lambda (&rest _) (timer-create)))
                ((symbol-function 'zettel-workspace--register-timer)
                 (lambda (key timer) (push key keys) timer)))
        (zettel-workspace-status-flash-switched-tab "alpha")
        ;; Act
        (zettel-workspace-status-flash-switched-tab "beta"))
      ;; Assert
      (should (equal (length (delete-dups (copy-sequence keys)))
                     (length zettel-workspace-status-switch-flash-schedule))))))

(ert-deftest zettel-workspace-test-status-switch-flash-arms-through-the-schedule-helper ()
  "The switch flash arms through the shared schedule helper."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((armed nil))
      (cl-letf (((symbol-function 'zettel-workspace-status--arm-schedule)
                 (lambda (schedule _key-fn fn &rest args)
                   (push (list schedule fn args) armed))))
        ;; Act
        (zettel-workspace-status-flash-switched-tab "alpha"))
      ;; Assert
      (should (equal armed (list (list zettel-workspace-status-switch-flash-schedule
                                       #'zettel-workspace-status--set-switch-flash
                                       '("alpha"))))))))

(ert-deftest zettel-workspace-test-status-switch-flash-step-on-flashes-the-workspace ()
  "An ON step draws that workspace's entry flashed, and no other."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--switch-flash-ws nil))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore))
        ;; Act
        (zettel-workspace-status--set-switch-flash "alpha" t)
        ;; Assert
        (should (zettel-workspace-status-switch-flash-on-p "alpha"))
        (should-not (zettel-workspace-status-switch-flash-on-p "beta"))))))

(ert-deftest zettel-workspace-test-status-switch-flash-step-off-unflashes ()
  "An OFF step draws the entry normally again."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--switch-flash-ws "alpha"))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore))
        ;; Act
        (zettel-workspace-status--set-switch-flash "alpha" nil)
        ;; Assert
        (should-not (zettel-workspace-status-switch-flash-on-p "alpha"))))))

(ert-deftest zettel-workspace-test-status-switch-flash-step-repaints ()
  "Every step repaints the tab bar, so the flash reaches the pixels."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--switch-flash-ws nil)
          (repaints 0))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw)
                 (lambda () (setq repaints (1+ repaints)))))
        ;; Act
        (zettel-workspace-status--set-switch-flash "alpha" t)
        ;; Assert
        (should (= repaints 1))))))

(defmacro zettel-workspace-test-status--with-entry (state &rest body)
  "Run BODY with tab \"ws1\" drawing STATE and no badge."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace--ws-display-state) (lambda (_) ,state))
             ((symbol-function 'zettel-workspace--tab-badge-str) (lambda (&rest _) nil)))
     ,@body))

(ert-deftest zettel-workspace-test-render-tab-entry-draws-the-flashed-workspace-unselected ()
  "The selected entry being flashed renders exactly as it would unselected."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-entry :done
      (let ((unselected (let ((zettel-workspace-status--switch-flash-ws nil))
                          (zettel-workspace--render-tab-entry "ws1" "ws2" 1)))
            (zettel-workspace-status--switch-flash-ws "ws1"))
        ;; Act
        (let ((result (zettel-workspace--render-tab-entry "ws1" "ws1" 1)))
          ;; Assert
          (should (equal-including-properties result unselected)))))))

(ert-deftest zettel-workspace-test-render-tab-entry-keeps-unflashed-selection-highlighted ()
  "The selected entry renders selected while another workspace is flashed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--with-entry :done
      (let ((selected (let ((zettel-workspace-status--switch-flash-ws nil))
                        (zettel-workspace--render-tab-entry "ws1" "ws1" 1)))
            (zettel-workspace-status--switch-flash-ws "ws2"))
        ;; Act
        (let ((result (zettel-workspace--render-tab-entry "ws1" "ws1" 1)))
          ;; Assert
          (should (equal-including-properties result selected)))))))

(ert-deftest zettel-workspace-test-render-tab-entry-flash-off-draws-the-selection ()
  "With no flash on, the selected entry differs from its unselected look."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--switch-flash-ws nil))
      (zettel-workspace-test-status--with-entry :done
        ;; Act
        (let ((selected (zettel-workspace--render-tab-entry "ws1" "ws1" 1))
              (unselected (zettel-workspace--render-tab-entry "ws1" "ws2" 1)))
          ;; Assert
          (should-not (equal-including-properties selected unselected)))))))

;;;; ---- Following the roster's attention marker -------------------------

(defmacro zettel-workspace-test-status--syncing-attention (attention &rest body)
  "Run BODY with a one-row roster walk whose row's attention is ATTENTION."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-walk)
              (lambda (_roster) (list (list :row (list :attention ,attention)))))
             ((symbol-function 'zettel-workspace-roster-row-id) (lambda (_row) "id-alpha"))
             ((symbol-function 'zettel-workspace--ws-ref-id-table)
              (lambda () (let ((table (make-hash-table :test 'equal)))
                           (puthash "id-alpha" "alpha" table)
                           table)))
             ((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
             ((symbol-function 'zettel-workspace--cancel-timer-key) #'ignore))
     ,@body))

(ert-deftest zettel-workspace-test-status-an-arriving-marker-blinks ()
  "A marker that ARRIVES runs the canonical cadence — the cadence IS
blink-then-steady, stated on frontend.v1 RosterRowAttention at the marker."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal))
          (blinked nil))
      (zettel-workspace-test-status--syncing-attention t
        (cl-letf (((symbol-function 'zettel-workspace-status-blink-tab)
                   (lambda (ws) (push ws blinked))))
          ;; Act
          (zettel-workspace-status-sync-attention 'roster)))
      ;; Assert
      (should (equal blinked '("alpha"))))))

(ert-deftest zettel-workspace-test-status-a-persisting-marker-does-not-re-blink ()
  "A marker still standing across a re-push is left alone: re-blinking
would blink at the daemon's push rate rather than the notification's."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal))
          (blinked nil))
      (puthash "alpha" t zettel-workspace-status--marker-on)
      (zettel-workspace-test-status--syncing-attention t
        (cl-letf (((symbol-function 'zettel-workspace-status-blink-tab)
                   (lambda (ws) (push ws blinked))))
          ;; Act
          (zettel-workspace-status-sync-attention 'roster)))
      ;; Assert
      (should-not blinked))))

(ert-deftest zettel-workspace-test-status-an-arriving-marker-is-visible-before-its-first-step ()
  "The marker is recorded BEFORE the cadence is armed, so a push landing
between the arming and the 0 ms step cannot restart the blink."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
      (zettel-workspace-test-status--syncing-attention t
        (cl-letf (((symbol-function 'zettel-workspace-status-blink-tab) #'ignore))
          ;; Act
          (zettel-workspace-status-sync-attention 'roster)))
      ;; Assert
      (should (zettel-workspace-status-attention-visible-p "alpha")))))

(ert-deftest zettel-workspace-test-status-a-departed-marker-is-cleared ()
  "A row that arrives WITHOUT the marker retracts it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal)))
      (puthash "alpha" t zettel-workspace-status--marker-on)
      (zettel-workspace-test-status--syncing-attention nil
        (cl-letf (((symbol-function 'zettel-workspace-status-blink-tab)
                   (lambda (&rest _) (error "a departed marker must not blink"))))
          ;; Act
          (zettel-workspace-status-sync-attention 'roster)))
      ;; Assert
      (should-not (zettel-workspace-status-attention-visible-p "alpha")))))

;;;; ---- The paint -------------------------------------------------------

(ert-deftest zettel-workspace-test-status-display-state-is-the-arm-with-panels-open ()
  "An open workspace paints its arm across the whole entry."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (zettel-workspace-test-status--with-arm "alpha" :thinking
      (cl-letf (((symbol-function 'zettel-workspace--ws-agent-open-p) (lambda (_ws) t)))
        ;; Act / Assert
        (should (eq (zettel-workspace--ws-display-state "alpha") :thinking))))))

(ert-deftest zettel-workspace-test-status-display-state-is-nil-with-panels-dismissed ()
  "Panels dismissed is a LOCAL modifier: the entry falls back to the
bracket-only paint, which is the blessed treatment."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (zettel-workspace-test-status--with-arm "alpha" :thinking
      (cl-letf (((symbol-function 'zettel-workspace--ws-agent-open-p) (lambda (_ws) nil)))
        ;; Act / Assert
        (should (null (zettel-workspace--ws-display-state "alpha")))))))

(ert-deftest zettel-workspace-test-status-display-state-is-the-arm-while-panels-are-open ()
  "Panels open is the ONLY thing the extent asks about: the arm comes through."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (zettel-workspace-test-status--with-arm "alpha" :ready
      (cl-letf (((symbol-function 'zettel-workspace--ws-agent-open-p) (lambda (_ws) t)))
        ;; Act / Assert
        (should (eq (zettel-workspace--ws-display-state "alpha") :ready))))))

(ert-deftest zettel-workspace-test-status-bracket-state-ignores-panel-visibility ()
  "The bracket keeps the arm's colour even with the panels dismissed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (zettel-workspace-test-status--with-arm "alpha" :thinking
      (cl-letf (((symbol-function 'zettel-workspace--ws-agent-open-p) (lambda (_ws) nil)))
        ;; Act / Assert
        (should (eq (zettel-workspace--ws-bracket-state "alpha") :thinking))))))

(ert-deftest zettel-workspace-test-status-the-badge-run-carries-the-names-prefix ()
  "The roster row's name prefix, the priority icon, draws before the name."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
               (lambda (_ws) '(:name (:text "alpha" :prefix (:priority "p1")))))
              ((symbol-function 'zettel-workspace-status-glyph-image-height) (lambda (&rest _) 15)))
      ;; Act / Assert
      (should (equal (substring-no-properties (zettel-workspace--tab-badge-str "alpha" :thinking)) "P1")))))

(ert-deftest zettel-workspace-test-status-the-badge-run-carries-the-glyph-after-the-prefix ()
  "The name's prefix first, then the arm's glyph."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
               (lambda (_ws) '(:name (:text "alpha" :prefix (:priority "p1")))))
              ((symbol-function 'zettel-workspace-status-glyph-image-height) (lambda (&rest _) 15)))
      ;; Act / Assert
      (should (equal (substring-no-properties (zettel-workspace--tab-badge-str "alpha" :merge-failed))
                     "P1 ≡")))))

(ert-deftest zettel-workspace-test-status-the-badge-run-draws-the-prefix-at-the-glyph-height ()
  "On a graphic frame the tab's priority icon is as tall as the tab's glyphs."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--on-graphic-frame 15 2.0
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                 (lambda (_ws) '(:name (:text "alpha" :prefix (:priority "p2"))))))
        ;; Act
        (let ((image (get-text-property 0 'display (zettel-workspace--tab-badge-str "alpha" :thinking))))
          ;; Assert
          (should (equal (image-property image :file) (zettel-workspace-status--priority-file "p2")))
          (should (= (image-property image :height) 15)))))))

(ert-deftest zettel-workspace-test-status-the-badge-run-draws-the-glyph-as-its-image ()
  "On a graphic frame the badge run\='s glyph is the glyph\='s image."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-status--on-graphic-frame 15 2.0
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws) (lambda (_ws) nil)))
        ;; Act
        (let ((run (zettel-workspace--tab-badge-str "alpha" :merge-failed)))
          ;; Assert
          (should (equal (image-property (get-text-property 0 'display run) :file)
                         (zettel-workspace-status--glyph-file "merge"))))))))

(ert-deftest zettel-workspace-test-status-an-unprioritized-plain-row-draws-no-badge ()
  "The ordinary case is name and bracket alone."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws) (lambda (_ws) nil)))
      ;; Act / Assert
      (should (null (zettel-workspace--tab-badge-str "alpha" :thinking))))))

;;;; ---- The name's prefix ----------------------------------------------

(ert-deftest zettel-workspace-test-status-name-prefix-on-a-text-frame-is-the-label ()
  "A text frame draws each priority icon as its level's label."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (dolist (case '(("p05" . "P0.5") ("p1" . "P1") ("p2" . "P2") ("p3" . "P3")))
      (should (equal (zettel-workspace-name-prefix-string (list :priority (car case)) 15)
                     (cdr case))))))

(ert-deftest zettel-workspace-test-status-name-prefix-on-a-graphic-frame-is-the-picture ()
  "A graphic frame displays the label as the level's own PNG, at HEIGHT."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
    (let* ((drawn (zettel-workspace-name-prefix-string '(:priority "p05") 17))
           (image (get-text-property 0 'display drawn)))
      (should (equal (substring-no-properties drawn) "P0.5"))
      (should (equal (image-property image :file)
                     (expand-file-name "p05.png" zettel-workspace-status--priority-dir)))
      (should (= (image-property image :height) 17)))))

(ert-deftest zettel-workspace-test-status-name-prefix-height-defaults-to-the-text-line ()
  "With no HEIGHT the picture is as tall as the frame's text line."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
            ((symbol-function 'frame-char-height) (lambda (&rest _) 19)))
    (should (= (image-property (get-text-property 0 'display (zettel-workspace-name-prefix-string '(:priority "p1")))
                               :height)
               19))))

(ert-deftest zettel-workspace-test-status-name-prefix-ships-every-levels-picture ()
  "Every level the label table names has its picture in images/."
  (dolist (case zettel-workspace-status--priority-labels)
    (should (file-exists-p (zettel-workspace-status--priority-file (car case))))))

(ert-deftest zettel-workspace-test-status-name-prefix-draws-the-emoji-ack-glyph-at-the-measured-height ()
  "The emoji-ack glyph is drawn verbatim, scaled to the name's own line."
  (cl-letf (((symbol-function 'zettel-workspace-name-glyph-height) (lambda (_glyph &optional _frame) 0.5)))
    (let ((drawn (zettel-workspace-name-prefix-string '(:emoji-ack "👍") 15)))
      (should (equal (substring-no-properties drawn) "👍"))
      (should (equal (get-text-property 0 'face drawn) '(:height 0.5))))))

(ert-deftest zettel-workspace-test-status-name-prefix-emoji-ack-unscaled-without-fonts ()
  "A frame with no fonts draws the emoji-ack glyph as it is."
  (cl-letf (((symbol-function 'zettel-workspace-name-glyph-height) (lambda (_glyph &optional _frame) nil)))
    (let ((drawn (zettel-workspace-name-prefix-string '(:emoji-ack "👍") 15)))
      (should (equal drawn "👍"))
      (should-not (get-text-property 0 'face drawn)))))

(ert-deftest zettel-workspace-test-status-name-prefix-draws-the-priority-icon-then-the-glyph ()
  "Both marks draw in the proto's field order, parted by one space."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
            ((symbol-function 'zettel-workspace-name-glyph-height) (lambda (&rest _) nil)))
    (should (equal (zettel-workspace-name-prefix-string '(:priority "p3" :emoji-ack "👍") 15)
                   "P3 👍"))))

(ert-deftest zettel-workspace-test-status-name-prefix-empty-emoji-ack-fails-hard ()
  "An emoji-ack glyph with no text is refused by the decoder, so drawing one fails."
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into logged)))
      (should-error (zettel-workspace-status--name-emoji-ack-string "" (selected-frame)))
      (should (string-match-p "elisp.status.name-emoji-ack: glyph \"\" carries no glyph" (car logged))))))

(ert-deftest zettel-workspace-test-status-the-badge-run-carries-the-emoji-ack-glyph ()
  "The tab bar's badge run draws an emoji-ack workspace's glyph too."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
               (lambda (_ws) '(:name (:text "alpha" :prefix (:priority nil :emoji-ack "👍")))))
              ((symbol-function 'zettel-workspace-status-glyph-image-height) (lambda (&rest _) 15))
              ((symbol-function 'zettel-workspace-name-glyph-height) (lambda (&rest _) nil)))
      (should (equal (zettel-workspace--tab-badge-str "alpha" :thinking) "👍")))))

(ert-deftest zettel-workspace-test-status-name-prefix-with-no-mark-fails-hard ()
  "A prefix carrying no mark is refused by the decoder, so drawing one fails."
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into logged)))
      (should-error (zettel-workspace-name-prefix-string '(:priority nil) 15))
      (should (string-match-p "elisp.status.name-prefix: prefix .* carries no mark" (car logged))))))

(ert-deftest zettel-workspace-test-status-name-prefix-with-an-unknown-level-fails-hard ()
  "A level outside the four is never decoded, so drawing one fails loudly."
  (let (logged)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into logged)))
      (should-error (zettel-workspace-name-prefix-string '(:priority "p9") 15))
      (should (string-match-p "elisp.status.name-priority: priority \"p9\" is no level" (car logged))))))

(ert-deftest zettel-workspace-test-status-name-prefix-missing-picture-fails-hard ()
  "A level whose picture the checkout lacks fails at the file, logged."
  (let (logged
        (zettel-workspace-status--priority-dir (make-temp-file "zettel-workspace-no-pictures-" t)))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into logged)))
      (should-error (zettel-workspace-status--priority-file "p1"))
      (should (string-match-p "elisp.status.priority-file: priority \"p1\" has no picture" (car logged))))))

;;;; ---- The heartbeat ---------------------------------------------------

(ert-deftest zettel-workspace-test-status-the-dwell-tick-repaints ()
  "The whole heartbeat: repaint.  Nothing is polled and nothing is written."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((repainted 0))
      (cl-letf (((symbol-function 'zettel-workspace--force-tab-bar-redraw)
                 (lambda () (cl-incf repainted))))
        ;; Act
        (zettel-workspace--status-dwell-tick)
        ;; Assert
        (should (equal repainted 1))))))

(ert-deftest zettel-workspace-test-status-frame-focus-repaints-and-polls-nothing ()
  "Regaining focus draws what already arrived on the roster stream."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((repainted 0))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t))
                ((symbol-function 'zettel-workspace--force-tab-bar-redraw)
                 (lambda () (cl-incf repainted))))
        ;; Act
        (zettel-workspace--on-frame-focus)
        ;; Assert
        (should (equal repainted 1))))))

(ert-deftest zettel-workspace-test-status-frame-focus-before-workspace-is-central ()
  "A frame focus event before workspace activation names its central scope."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (logged-scope)
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t))
                ((symbol-function 'zettel-workspace--ws-current-name)
                 (lambda () "none"))
                ((symbol-function 'zettel-workspace--ws-known-p) (lambda (_) nil))
                ((symbol-function 'zettel-workspace--emit-log)
                 (lambda (scope &rest _args) (setq logged-scope scope)))
                ((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore))
        ;; Act
        (zettel-workspace--on-frame-focus)
        ;; Assert
        (should
         (equal logged-scope
                '(:zettel-workspace-central
                  "frame focus can change before workspace activation")))))))

(ert-deftest zettel-workspace-test-status-losing-focus-repaints-nothing ()
  "An unfocused frame has nothing to redraw for."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((repainted 0))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--force-tab-bar-redraw)
                 (lambda () (cl-incf repainted))))
        ;; Act
        (zettel-workspace--on-frame-focus)
        ;; Assert
        (should (equal repainted 0))))))

;;;; ---- Tests: the two orthogonal axes — EXTENT (panels) and COLOR (link) ----
;;
;; BACKGROUND EXTENT encodes panels open/closed and NOTHING else: panels
;; open paints the whole tab, panels closed paints only the [N] bracket.
;; COLOR encodes connection state regardless of extent: blue is
;; disconnected/bad, green is a live idle session.  All four combinations
;; are valid, which is what these four tests pin.

(defmacro zettel-workspace-test--with-tab-axes (state panels-open &rest body)
  "Run BODY with WS \"ws1\" reporting render-state STATE and PANELS-OPEN.
Stubs the two inputs the tab renderer reads —
`zettel-workspace--ws-render-status'
(the roster arm) and `zettel-workspace--ws-agent-open-p' (panel visibility) — so
a test drives the EXTENT and COLOR axes independently."
  (declare (indent 2))
  `(zettel-workspace-test--with-clean-state
     (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
     (cl-letf (((symbol-function 'zettel-workspace--ws-render-status)
                (lambda (_ws) ,state))
               ((symbol-function 'zettel-workspace--ws-agent-open-p)
                (lambda (_ws) ,panels-open)))
       ,@body)))

(ert-deftest zettel-workspace-test-axes-full-and-green ()
  "Panels OPEN + connected(:ready): FULL green background."
  (zettel-workspace-test--with-tab-axes :ready t
    (let* ((display (zettel-workspace--ws-display-state "ws1"))
           (spec    (zettel-workspace--tab-spec display nil)))
      ;; Extent: full — display-state is non-nil, so the whole tab is colored.
      (should (eq display :ready))
      ;; Color: green on the whole entry.
      (should (equal (plist-get spec :bg) zettel-workspace--color-done-green)))))

(ert-deftest zettel-workspace-test-axes-partial-and-green ()
  "Panels CLOSED + connected(:ready): [N]-only green, name blends into bar."
  (zettel-workspace-test--with-tab-axes :ready nil
    (let* ((display (zettel-workspace--ws-display-state "ws1"))
           (bracket (zettel-workspace--ws-bracket-state "ws1"))
           (spec    (zettel-workspace--tab-spec-bracket-only bracket nil)))
      ;; Extent: partial — display-state suppressed, bracket-state still armed.
      (should-not display)
      (should (eq bracket :ready))
      (should (eq (plist-get spec :bg) 'unspecified))
      ;; Color: green survives on the bracket alone.
      (should (equal (plist-get spec :bracket-bg) zettel-workspace--color-done-green)))))

(ert-deftest zettel-workspace-test-axes-full-and-blue ()
  "Panels OPEN + disconnected(:severed): FULL blue background."
  (zettel-workspace-test--with-tab-axes :severed t
    (let* ((display (zettel-workspace--ws-display-state "ws1"))
           (spec    (zettel-workspace--tab-spec display nil)))
      (should (eq display :severed))
      (should (equal (plist-get spec :bg) zettel-workspace--color-init-blue)))))

(ert-deftest zettel-workspace-test-axes-partial-and-blue ()
  "Panels CLOSED + disconnected(:severed): [N]-only blue."
  (zettel-workspace-test--with-tab-axes :severed nil
    (let* ((display (zettel-workspace--ws-display-state "ws1"))
           (bracket (zettel-workspace--ws-bracket-state "ws1"))
           (spec    (zettel-workspace--tab-spec-bracket-only bracket nil)))
      (should-not display)
      (should (eq bracket :severed))
      (should (eq (plist-get spec :bg) 'unspecified))
      (should (equal (plist-get spec :bracket-bg) zettel-workspace--color-init-blue)))))

(ert-deftest zettel-workspace-test-axes-extent-is-driven-by-panels-not-color ()
  "One state, two panel states: OPEN is full, CLOSED is bracket-only.
The EXTENT axis follows panel visibility alone."
  ;; Panels open -> full.
  (zettel-workspace-test--with-tab-axes :ready t
    (should (zettel-workspace--ws-display-state "ws1")))
  ;; Same state, panels closed -> bracket-only (display-state suppressed).
  (zettel-workspace-test--with-tab-axes :ready nil
    (should-not (zettel-workspace--ws-display-state "ws1"))
    (should (zettel-workspace--ws-bracket-state "ws1"))))

(ert-deftest zettel-workspace-test-axes-color-is-independent-of-extent ()
  "The COLOR axis is the same whether the tab is full or bracket-only:
green stays green and blue stays blue across the extent change."
  ;; Green: full and partial both resolve to the done-green.
  (should (equal (plist-get (zettel-workspace--tab-spec :ready nil) :bg)
                 zettel-workspace--color-done-green))
  (should (equal (plist-get (zettel-workspace--tab-spec-bracket-only :ready nil) :bracket-bg)
                 zettel-workspace--color-done-green))
  ;; Blue: full and partial both resolve to the init-blue.
  (should (equal (plist-get (zettel-workspace--tab-spec :severed nil) :bg)
                 zettel-workspace--color-init-blue))
  (should (equal (plist-get (zettel-workspace--tab-spec-bracket-only :severed nil) :bracket-bg)
                 zettel-workspace--color-init-blue)))

;;;; ---- Tests: blue means disconnected/bad ONLY (the idle-blue bug) ----
;;
;; A connected, idle session resolves to `:ready' on the wire (idle and
;; ready share the `RosterRowStatusReady' arm), and this surface paints
;; `:ready' GREEN.  Blue is reserved for the link-fault arms.  The daemon
;; half of this fix — a connected route no longer stuck at `:init' — has
;; its own Go test; these pin the Emacs half: the arm an idle session
;; carries is colored green, never blue.

(ert-deftest zettel-workspace-test-idle-ready-arm-is-green-not-blue ()
  "The arm a connected/idle session carries (:ready) is GREEN on the tab bar."
  (should (equal (zettel-workspace-status-tab-color :ready) "green"))
  (should-not (equal (zettel-workspace-status-tab-color :ready) "blue")))

(ert-deftest zettel-workspace-test-idle-ready-spec-is-green-not-blue ()
  "A `:ready' tab paints green end to end, never the init blue."
  (let ((spec (zettel-workspace--tab-spec :ready nil)))
    (should (equal (plist-get spec :bg) zettel-workspace--color-done-green))
    (should-not (equal (plist-get spec :bg) zettel-workspace--color-init-blue))))

(ert-deftest zettel-workspace-test-blue-is-reserved-for-link-faults ()
  "Only the link-fault arms take blue; a live session's arms never do."
  ;; Link faults are blue.
  (dolist (arm '(:severed :dead :start-failed))
    (should (equal (zettel-workspace-status-tab-color arm) "blue")))
  ;; A booting session is grey, never a fault (owner ruling, 2026-10-13).
  (should (equal (zettel-workspace-status-tab-color :init) "none"))
  ;; A live idle/ready session is not.
  (dolist (arm '(:ready :done :interrupted :permission))
    (should-not (equal (zettel-workspace-status-tab-color arm) "blue"))))

;;;; ---- Tests: the selection indicator (underline), distinct from extent ----
;;
;; The tests below exercise `zettel-workspace--render-tab' directly against a
;; hand-built spec, so they cover the UNDERLINE PLACEMENT MECHANIC alone
;; (exactly the name's characters, nothing else) and are unaffected by
;; which background `zettel-workspace--tab-spec'/`zettel-workspace--tab-face' choose
;; upstream.  As of the owner's 2026-09-14 ruling the underline is a
;; SECONDARY marker layered on top of the selection grey, not the sole
;; selection indicator it once was — see the `zettel-workspace--tab-spec' and
;; `zettel-workspace--tab-face' selected-vs-unselected tests above for the
;; background/face override itself.

(ert-deftest zettel-workspace-test-render-tab-selected-does-not-underline-the-bracket ()
  "A selected spec leaves the [N] bracket un-underlined, color intact.
Owner ruling 4 (2026-09-13): the marker is under the NAME alone."
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (pos (string-match "\\[" result))
         (face (get-text-property pos 'face result)))
    (should-not (plist-get face :underline))
    ;; The bracket still carries the state color: only the underline went.
    (should (equal (plist-get face :background) "#1a7a1a"))))

(ert-deftest zettel-workspace-test-render-tab-selected-underline-covers-exactly-the-name ()
  "The underlined run is exactly the name's character range, nothing else.
Every position outside `ws1' — the leading separator, the bracket, the
space between, the trailing fill and the terminator — is un-underlined."
  ;; Arrange
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (start (string-match "ws1" result))
         (end (+ start 3)))
    ;; Act / Assert
    (dotimes (i (length result))
      (let* ((face (get-text-property i 'face result))
             (marked (and (listp face) (member '(:underline t) face) t)))
        (if (and (>= i start) (< i end))
            (should marked)
          (should-not marked))))))

(ert-deftest zettel-workspace-test-render-tab-selected-does-not-underline-the-gap ()
  "The one space between [N] and the name carries no underline."
  ;; Arrange
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (gap (1- (string-match "ws1" result)))
         (face (get-text-property gap 'face result)))
    ;; Act / Assert
    (should (equal (substring result gap (1+ gap)) " "))
    (should-not (and (listp face) (member '(:underline t) face)))))

(ert-deftest zettel-workspace-test-render-tab-selected-does-not-underline-the-fill ()
  "The padding format's trailing width fill carries no underline."
  ;; Arrange
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (zettel-workspace-tab-name-padding " %-8s ")
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (fill (+ (string-match "ws1" result) 3))
         (face (get-text-property fill 'face result)))
    ;; Act / Assert
    (should (equal (substring result fill (1+ fill)) " "))
    (should-not (and (listp face) (member '(:underline t) face)))))

(ert-deftest zettel-workspace-test-render-tab-selected-does-not-underline-the-badge ()
  "The badge run before [N] carries no underline."
  ;; Arrange
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready "IMG"))
         (pos (string-match "IMG" result))
         (face (get-text-property pos 'face result)))
    ;; Act / Assert
    (should-not (and (listp face) (member '(:underline t) face)))))

(ert-deftest zettel-workspace-test-render-tab-selected-does-not-underline-the-separator ()
  "The entry's own leading separator space carries no underline."
  ;; Arrange
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (face (get-text-property 0 'face result)))
    ;; Act / Assert
    (should (equal (substring result 0 1) " "))
    (should-not (plist-get face :underline))))

(ert-deftest zettel-workspace-test-render-tab-unselected-entry-carries-no-underline-anywhere ()
  "An UNSELECTED entry carries no underline at any position."
  ;; Arrange
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready "IMG")))
    ;; Act / Assert
    (dotimes (i (length result))
      (let ((face (get-text-property i 'face result)))
        (should-not (and (listp face) (member '(:underline t) face)))
        (should-not (and (listp face) (keywordp (car face))
                         (plist-get face :underline)))))))

(ert-deftest zettel-workspace-test-render-tab-selected-underlines-the-name ()
  "A selected spec layers `:underline t' over the name face."
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :underline t :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (pos (string-match "ws1" result))
         (face (get-text-property pos 'face result)))
    ;; The name face is a list whose first element carries the underline
    ;; and whose remainder is the original arm face.
    (should (member '(:underline t) face))
    (should (member 'zettel-workspace-tab-ready face))))

(ert-deftest zettel-workspace-test-render-tab-unselected-has-no-underline ()
  "An unselected spec draws no underline anywhere: the marker is the
selected tab's alone."
  (let* ((spec '(:bg "#1a7a1a" :fg "white" :bracket-fg "white" :weight bold))
         (result (zettel-workspace--render-tab "ws1" spec "1" 'zettel-workspace-tab-ready nil))
         (bpos (string-match "\\[" result))
         (npos (string-match "ws1" result)))
    (should-not (plist-get (get-text-property bpos 'face result) :underline))
    ;; The name face is the plain arm symbol, not a list carrying an underline.
    (should (eq (get-text-property npos 'face result) 'zettel-workspace-tab-ready))))

(ert-deftest zettel-workspace-test-selection-grey-wins-over-the-panels-open-background ()
  "Owner ruling, 2026-09-14: a selected FULL tab paints the selection grey
INSTEAD OF its panels-open connection color — the grey wins for the
selected tab wherever it would otherwise conflict with the panels-open
extent's color — and gains the underline besides."
  (let ((sel   (zettel-workspace--tab-spec :ready t))
        (unsel (zettel-workspace--tab-spec :ready nil)))
    ;; The selected background is the grey, not the unselected one's color.
    (should-not (equal (plist-get sel :bg) (plist-get unsel :bg)))
    (should (equal (plist-get sel :bg) zettel-workspace--color-selected-bg))
    ;; It also gains the underline.
    (should (eq t (plist-get sel :underline)))
    (should-not (plist-get unsel :underline))))

;;;; ---- The sidebar's mark, drawn outside the tab bar ----

(ert-deftest zettel-workspace-test-status-roster-mark-color-is-the-shared-assignment ()
  "An arm with no ink takes its color from the SHARED assignment."
  ;; Act / Assert
  (should (equal (zettel-workspace-status-roster-mark-color :ready)
                 (cdr (assoc (alist-get :ready zettel-workspace-status-color-table)
                             zettel-workspace--color-by-name)))))

(ert-deftest zettel-workspace-test-status-roster-mark-color-prefers-the-ink ()
  "An inked arm takes its ink: a failed merge is marked red."
  ;; Act / Assert
  (should (equal (zettel-workspace-status-roster-mark-color :merge-failed)
                 zettel-workspace--color-thinking-red)))

(ert-deftest zettel-workspace-test-status-roster-mark-color-of-a-grey-arm-is-none ()
  "An arm whose color is `none' answers nil: the sidebar draws it grey."
  ;; Act / Assert
  (should (null (zettel-workspace-status-roster-mark-color :inactive))))

(ert-deftest zettel-workspace-test-status-roster-mark-color-of-an-unknown-arm-fails-hard ()
  "An arm missing from the shared assignment is logged and signalled."
  ;; Arrange
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into logged)))
      ;; Act / Assert
      (should-error (zettel-workspace-status-roster-mark-color :no-such-arm))
      (should (string-match-p "arm :no-such-arm has no color" (car logged))))))

(ert-deftest zettel-workspace-test-status-roster-mark-is-the-dot-for-a-lifecycle-arm ()
  "A lifecycle arm draws the dot in its color."
  ;; Act
  (let ((mark (zettel-workspace-status-roster-mark :thinking)))
    ;; Assert
    (should (equal mark (zettel-workspace-status--glyph-char zettel-workspace-status-dot-glyph)))
    (should (equal (get-text-property 0 'face mark)
                   (list :foreground (zettel-workspace-status-roster-mark-color :thinking))))))

(ert-deftest zettel-workspace-test-status-roster-mark-is-the-merge-glyph-for-a-merge-arm ()
  "Every merge arm draws the one merge glyph in place of the dot."
  ;; Act / Assert
  (dolist (arm (mapcar #'car zettel-workspace-status-merge-glyphs))
    (should (equal (zettel-workspace-status-roster-mark arm)
                   (zettel-workspace-status--glyph-char (alist-get arm zettel-workspace-status-merge-glyphs))))))

(ert-deftest zettel-workspace-test-status-roster-mark-of-a-grey-arm-is-shadowed ()
  "A grey arm's mark takes the `shadow' face."
  ;; Act / Assert
  (should (eq (get-text-property 0 'face (zettel-workspace-status-roster-mark :none)) 'shadow)))

(ert-deftest zettel-workspace-test-status-roster-mark-draws-a-given-glyph-in-the-arms-color ()
  "A given glyph replaces the character and keeps the arm's color."
  ;; Act
  (let ((mark (zettel-workspace-status-roster-mark :done "◌")))
    ;; Assert
    (should (equal mark "◌"))
    (should (equal (get-text-property 0 'face mark)
                   (list :foreground (zettel-workspace-status-roster-mark-color :done))))))

(provide 'test-status)

;;; test-status.el ends here

(ert-deftest zettel-workspace-test-status-a-push-of-many-tabless-rows-records-nothing ()
  "A push walks every roster row, most of them Recently Merged rows with no
tab: none of them is an event, so the walk records nothing however many
rows the roster holds (812 records per switch before, 2026-10-15)."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-status--marker-on (make-hash-table :test 'equal))
          (rows (mapcar (lambda (i) (list :row (list :ref (list :id (format "merged-%d" i)))))
                        (number-sequence 1 300)))
          (records 0))
      (zettel-workspace--ws-put "alpha" :ref '(:id "id-alpha" :dir "/w/a"))
      (cl-letf (((symbol-function 'zettel-workspace-roster-walk) (lambda (_roster) rows))
                ((symbol-function 'zettel-workspace-roster-row-id)
                 (lambda (row) (plist-get (plist-get row :ref) :id)))
                ((symbol-function 'zettel-workspace--emit-log-record)
                 (lambda (&rest _) (setq records (1+ records)))))
        ;; Act
        (zettel-workspace-status-sync-attention nil)
        ;; Assert
        (should (zerop records))))))

;;;; ---- Tests: the status colors' values come from render-colors.json ----

(defconst zettel-workspace-test-status--color-constants
  '(("blue"      . zettel-workspace--color-init-blue)
    ("purple"    . zettel-workspace--color-merging-purple)
    ("red"       . zettel-workspace--color-thinking-red)
    ("turquoise" . zettel-workspace--color-usable-fault-turquoise)
    ("yellow"    . zettel-workspace--color-idle-async-yellow)
    ("green"     . zettel-workspace--color-done-green)
    ("orange"    . zettel-workspace--color-compaction-orange))
  "Each color or ink name and the constant the tab bar paints it with.")

(defun zettel-workspace-test-status--dark-value (color)
  "Return COLOR's dark value, read straight off render-colors.json."
  (with-temp-buffer
    (insert-file-contents zettel-workspace-test--render-colors-path)
    (gethash color (gethash "dark" (gethash "color_values" (json-parse-buffer))))))

(ert-deftest zettel-workspace-test-status-every-color-constant-is-the-files-dark-value ()
  "Each tab color constant is render-colors.json\='s dark value for its color."
  ;; Arrange / Act / Assert
  (dolist (pair zettel-workspace-test-status--color-constants)
    (should (equal (symbol-value (cdr pair))
                   (zettel-workspace-test-status--dark-value (car pair))))))

(ert-deftest zettel-workspace-test-status-color-constants-cover-every-color ()
  "The constants cover exactly the colors and inks the file gives a value."
  ;; Arrange
  (let ((values zettel-workspace-status--color-values)
        (named (sort (mapcar #'car zettel-workspace-test-status--color-constants) #'string<)))
    ;; Act / Assert
    (should (equal named (sort (hash-table-keys values) #'string<)))))

(ert-deftest zettel-workspace-test-status-color-value-signals-on-an-unknown-color ()
  "A color the file gives no value is a broken contract, and signals."
  ;; Arrange / Act
  (let ((err (should-error (zettel-workspace-status--color-value "chartreuse"))))
    ;; Assert
    (should (string-match-p "no dark value for \"chartreuse\"" (cadr err)))))

;;;; ---- Tests: the tab faces derive from the palette ----

(ert-deftest zettel-workspace-test-tab-face-spec-fills-with-the-color-and-its-legible-ink ()
  "A tab face spec fills with COLOR and inks with the legible ink against it."
  ;; Arrange / Act
  (let ((attrs (cdar (zettel-workspace--tab-face-spec "#1a7a1a"))))
    ;; Assert
    (should (equal (list (plist-get attrs :background) (plist-get attrs :foreground))
                   (list "#1a7a1a" (zettel-workspace--tab-bar-legible-fg "#1a7a1a"))))))

(ert-deftest zettel-workspace-test-every-colored-tab-face-matches-its-palette-row ()
  "Each colored tab face\='s ground and ink are the palette row\='s own."
  ;; Arrange / Act / Assert
  (dolist (pair zettel-workspace--tab-state-faces)
    (let ((attrs (cdar (face-default-spec (car pair))))
          (row (zettel-workspace--tab-palette-row (car pair) (cdr pair))))
      (should (equal (list (plist-get attrs :background) (plist-get attrs :foreground))
                     (list (plist-get (plist-get row :unselected) :bg)
                           (plist-get (plist-get row :unselected) :fg)))))))

