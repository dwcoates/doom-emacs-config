;;; test-open-tabs.el --- ERT tests for Zettel open-tabs.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-open-tabs.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; The opens are driven with roster-walk rows and DECODED `OpenTabsResponse'
;; frames, the shape wire-host.el produces.  The daemon (the sender), the
;; workspace registry, the page and the roster are stubbed at their
;; boundaries; what was asked, what is held, which pages were made or
;; dropped, the lines said and the switches asked are the observations.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-open-tabs--requests nil
  "Every request sent, oldest first, as (WORKSPACES ON-FRAME ON-CLOSE).")
(defvar zettel-workspace-test-open-tabs--cancelled nil
  "The indexes of every request whose stream was cancelled, newest first.")
(defvar zettel-workspace-test-open-tabs--connected t "Whether the stand-in daemon takes a request.")
(defvar zettel-workspace-test-open-tabs--lines nil "The lines said, in order.")
(defvar zettel-workspace-test-open-tabs--paged nil "Workspaces that have a live page.")
(defvar zettel-workspace-test-open-tabs--no-page nil "Workspaces this Emacs makes no page for.")
(defvar zettel-workspace-test-open-tabs--slot-only nil
  "Workspaces whose slot is made with no page: not wanted (page-unload.el).")
(defvar zettel-workspace-test-open-tabs--dropped nil "Workspaces whose page was dropped.")
(defvar zettel-workspace-test-open-tabs--switches nil "Every switch asked, as (WS . TRIGGER).")
(defvar zettel-workspace-test-open-tabs--undrawn nil "Workspaces the bar never draws.")
(defvar zettel-workspace-test-open-tabs--armed 0 "How often Doom's one-time setup was armed.")
(defvar zettel-workspace-test-open-tabs--noted nil "Workspaces whose open placeholder learned the page is up.")
(defvar zettel-workspace-test-open-tabs--buffer nil "The live buffer standing in for every page.")
(defvar zettel-workspace-test-open-tabs--rows-noted nil "Every roster row an answer indexed, oldest first.")
(defvar zettel-workspace-test-open-tabs--noted-at-show nil "The rows indexed when each tab was drawn.")

(defvar zettel-workspace-test-open-tabs--report 'reported
  "How the stand-in daemon answers a page-unloading report.
`reported' answers success at once, `refused' answers failure at once, and
`pending' holds the answer in `zettel-workspace-test-open-tabs--pending'.")
(defvar zettel-workspace-test-open-tabs--pending nil
  "The held reports, newest first, each (WS ON-REPORTED ON-NOT-REPORTED).")
(defvar zettel-workspace-test-open-tabs--events nil
  "Every report and dropped page, oldest first, as (KIND WS).")

(defvar zettel-workspace-test-open-tabs--milestones nil
  "Every startup milestone the open reached, and `:ended' for the startup's end, in
order.")

(defmacro zettel-workspace-test-open-tabs--with (&rest body)
  "Run BODY with fresh opens in their process-start state, boundaries stubbed.
A ref id names the workspace of the same name."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-open-tabs--startup 'expected)
           (zettel-workspace-roster-view nil)
           (zettel-workspace-open-tabs-sender
            (lambda (workspaces on-frame on-close &optional conn)
              (when zettel-workspace-test-open-tabs--connected
                (let ((n (length zettel-workspace-test-open-tabs--requests)))
                  (setq zettel-workspace-test-open-tabs--requests
                        (append zettel-workspace-test-open-tabs--requests
                                (list (list workspaces on-frame on-close conn))))
                  ;; The cancel closes the stream as the transport does.
                  (lambda ()
                    (push n zettel-workspace-test-open-tabs--cancelled)
                    (funcall on-close (list :cancelled)))))))
           (zettel-workspace-test-open-tabs--requests nil)
           (zettel-workspace-test-open-tabs--cancelled nil)
           (zettel-workspace-test-open-tabs--connected t)
           (zettel-workspace-test-open-tabs--lines nil)
           (zettel-workspace-test-open-tabs--paged nil)
           (zettel-workspace-test-open-tabs--no-page nil)
           (zettel-workspace-test-open-tabs--slot-only nil)
           (zettel-workspace-test-open-tabs--dropped nil)
           (zettel-workspace-test-open-tabs--report 'reported)
           (zettel-workspace-test-open-tabs--pending nil)
           (zettel-workspace-test-open-tabs--events nil)
           (zettel-workspace-test-open-tabs--switches nil)
           (zettel-workspace-test-open-tabs--undrawn nil)
           (zettel-workspace-test-open-tabs--armed 0)
           (zettel-workspace-test-open-tabs--noted nil)
           (zettel-workspace-test-open-tabs--milestones nil)
           (zettel-workspace-test-open-tabs--rows-noted nil)
           (zettel-workspace-test-open-tabs--noted-at-show nil)
           (zettel-workspace-test-open-tabs--buffer (generate-new-buffer " *open-tabs-page*")))
       (unwind-protect
           (cl-letf (((symbol-function 'zettel-workspace--emit-phase-echo)
                      (lambda (_ws fmt &rest args)
                        (setq zettel-workspace-test-open-tabs--lines
                              (append zettel-workspace-test-open-tabs--lines
                                      (list (zettel-workspace-log-site-render fmt args))))))
                     ((symbol-function 'zettel-workspace--ws-by-ref-id) #'identity)
                     ((symbol-function 'zettel-workspace--ws-get)
                      (lambda (ws key)
                        (pcase key
                          (:ref (list :id ws :dir (concat "/w/" ws)))
                          (:frontend-buffer
                           (and (member ws zettel-workspace-test-open-tabs--paged)
                                zettel-workspace-test-open-tabs--buffer)))))
                     ((symbol-function 'zettel-workspace--ensure-input-buffer) #'ignore)
                     ((symbol-function 'zettel-workspace-webhost-has-page-p)
                      (lambda (ws) (and (member ws zettel-workspace-test-open-tabs--paged)
                                        (not (member ws zettel-workspace-test-open-tabs--slot-only)))))
                     ((symbol-function 'zettel-workspace--frontend-precreate-webview)
                      (lambda (ws)
                        (unless (member ws zettel-workspace-test-open-tabs--no-page)
                          (cl-pushnew ws zettel-workspace-test-open-tabs--paged :test #'equal)
                          :created)))
                     ((symbol-function 'zettel-workspace-host-report-page-unloading)
                      (zettel-workspace-test--page-unloading-reporter
                       (lambda () zettel-workspace-test-open-tabs--report)
                       (lambda (ws)
                         (setq zettel-workspace-test-open-tabs--events
                               (append zettel-workspace-test-open-tabs--events (list (list 'report ws)))))
                       (lambda (held) (push held zettel-workspace-test-open-tabs--pending))))
                     ((symbol-function 'zettel-workspace--frontend-detach-webview)
                      (lambda (ws _buf)
                        (setq zettel-workspace-test-open-tabs--events
                              (append zettel-workspace-test-open-tabs--events (list (list 'drop ws))))
                        (push ws zettel-workspace-test-open-tabs--dropped)
                        (setq zettel-workspace-test-open-tabs--paged
                              (remove ws zettel-workspace-test-open-tabs--paged))))
                     ((symbol-function 'zettel-workspace-roster-note-row)
                      (lambda (row _revision)
                        (setq zettel-workspace-test-open-tabs--rows-noted
                              (append zettel-workspace-test-open-tabs--rows-noted (list row)))))
                     ((symbol-function 'zettel-workspace-roster-refresh-order)
                      (lambda ()
                        (push (copy-sequence zettel-workspace-test-open-tabs--rows-noted)
                              zettel-workspace-test-open-tabs--noted-at-show)))
                     ((symbol-function 'zettel-workspace-roster-apply-current) #'ignore)
                     ((symbol-function 'zettel-workspace-roster-drawn-tab-order)
                      (lambda ()
                        (cl-remove-if (lambda (n) (member n zettel-workspace-test-open-tabs--undrawn))
                                      (mapcar (lambda (row) (plist-get row :name))
                                              zettel-workspace-open-tabs--rows))))
                     ((symbol-function 'zettel-workspace-host-request-switch)
                      (lambda (ws trigger)
                        (setq zettel-workspace-test-open-tabs--switches
                              (append zettel-workspace-test-open-tabs--switches
                                      (list (cons ws trigger))))
                        t))
                     ((symbol-function 'zettel-workspace-startup-first-hooks-arm)
                      (lambda () (cl-incf zettel-workspace-test-open-tabs--armed)))
                     ((symbol-function 'zettel-workspace-startup-reach)
                      (lambda (milestone)
                        (setq zettel-workspace-test-open-tabs--milestones
                              (append zettel-workspace-test-open-tabs--milestones (list milestone)))))
                     ((symbol-function 'zettel-workspace-startup-ended)
                      (lambda ()
                        (setq zettel-workspace-test-open-tabs--milestones
                              (append zettel-workspace-test-open-tabs--milestones (list :ended)))))
                     ((symbol-function 'zettel-workspace-open-progress-note-loaded)
                      (lambda (ws) (push ws zettel-workspace-test-open-tabs--noted)))
                     ;; No host unless a test stages one.
                     ((symbol-function 'zettel-workspace-webhost-xwidget) #'ignore))
             ,@body)
         (kill-buffer zettel-workspace-test-open-tabs--buffer)))))

(defun zettel-workspace-test-open-tabs--row (id &optional off-bar)
  "A roster-walk row for workspace ID, drawn unless OFF-BAR says otherwise.
OFF-BAR is `backlogged' for a workspace the user hid, `folded' for one in a
collapsed section, `untabbed' for a space's lead that takes no tab: all are
`:collapsed', only the first `:backlogged'."
  (list :id id :name id :ref (list :id id :dir (concat "/w/" id))
        :collapsed (and (memq off-bar '(backlogged folded untabbed)) t)
        :backlogged (eq off-bar 'backlogged)))

(defun zettel-workspace-test-open-tabs--walk (&rest rows)
  "Reconcile the opens with ROWS, as one roster walk."
  (zettel-workspace-open-tabs-reconcile rows))

(defun zettel-workspace-test-open-tabs--asked (&optional n)
  "The ids the Nth request (default the last) named, in its order."
  (let ((request (if n (nth n zettel-workspace-test-open-tabs--requests)
                   (car (last zettel-workspace-test-open-tabs--requests)))))
    (mapcar (lambda (w) (plist-get (plist-get w :workspace) :id)) (car request))))

(defun zettel-workspace-test-open-tabs--page-arm (id)
  "The page arm the last request asked for workspace ID."
  (let ((workspace (cl-find id (car (car (last zettel-workspace-test-open-tabs--requests)))
                            :key (lambda (w) (plist-get (plist-get w :workspace) :id))
                            :test #'equal)))
    (plist-get (plist-get workspace :page) :arm)))

(defun zettel-workspace-test-open-tabs--frame (frame &optional n)
  "Hand FRAME to the Nth request's stream (default the last)."
  (funcall (nth 1 (if n (nth n zettel-workspace-test-open-tabs--requests)
                    (car (last zettel-workspace-test-open-tabs--requests))))
           frame))

(defun zettel-workspace-test-open-tabs--close (outcome &optional n)
  "Close the Nth request's stream (default the last) with OUTCOME."
  (funcall (nth 2 (if n (nth n zettel-workspace-test-open-tabs--requests)
                    (car (last zettel-workspace-test-open-tabs--requests))))
           outcome))

(defun zettel-workspace-test-open-tabs--opened (id arm &optional value)
  "An `opened' frame answering workspace ID with outcome ARM and VALUE."
  (list :arm :opened
        :value (list :workspace (list :id id :dir (concat "/w/" id)) :at-ms 1
                     :outcome (list :arm arm :value value))))

(defun zettel-workspace-test-open-tabs--step (id arm &optional value)
  "A `step' frame for workspace ID with step ARM and VALUE."
  (list :arm :step
        :value (list :workspace (list :id id :dir (concat "/w/" id)) :at-ms 1
                     :step (list :arm arm :value value))))

(defun zettel-workspace-test-open-tabs--finished (ready total &rest failed)
  "A `finished' frame: READY of TOTAL, FAILED naming the failed workspaces."
  (list :arm :finished
        :value (list :ready ready :total total
                     :failed (mapcar (lambda (id) (list :workspace (list :id id) :name id))
                                     failed))))

(defun zettel-workspace-test-open-tabs--selected-before (id)
  "Stage a roster naming workspace ID as the selection the restart found."
  (setq zettel-workspace-roster-view (list :current (list :workspace (list :id id)))))

;;;; ---- Holding ----

(ert-deftest zettel-workspace-test-open-tabs-holds-a-tab-never-asked-for ()
  "A tab nothing has asked open is held."
  (zettel-workspace-test-open-tabs--with
    (should (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-holds-a-tab-while-its-open-is-in-flight ()
  "A tab whose open is unanswered is held."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-draws-a-tab-answered-ready ()
  "A ready answer releases the tab."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-draws-a-tab-answered-failed ()
  "A failed answer releases the tab too: it draws the fault."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :failed '(:reason "spawn refused")))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-a-failed-answer-says-its-reason ()
  "A failed answer is one line naming its reason."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :failed '(:reason "spawn refused")))
    ;; Assert
    (should (member "a: could not be opened: spawn refused." zettel-workspace-test-open-tabs--lines))))

(ert-deftest zettel-workspace-test-open-tabs-one-answer-releases-only-its-own-tab ()
  "A ready answer for one workspace never releases another's tab."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "b" :ready))
    ;; Assert
    (should (equal (list (zettel-workspace-open-tabs-holds-p "a") (zettel-workspace-open-tabs-holds-p "b"))
                   '(t nil)))))

(ert-deftest zettel-workspace-test-open-tabs-an-open-in-flight-waits-on-its-page ()
  "An open asked with a page waits on that page until it is answered."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (zettel-workspace-open-tabs-waits-on-page-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-an-answered-open-waits-on-no-page ()
  "An answered open waits on its page no longer."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-waits-on-page-p "a"))))

;;;; ---- Asking ----

(ert-deftest zettel-workspace-test-open-tabs-one-request-names-every-row-of-a-walk ()
  "A walk asks for all its rows in one request."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Assert
    (should (equal (list (length zettel-workspace-test-open-tabs--requests)
                         (zettel-workspace-test-open-tabs--asked))
                   '(1 ("a" "b"))))))

(ert-deftest zettel-workspace-test-open-tabs-loads-a-visible-rows-page-as-it-asks ()
  "A visible row's page is made when it is asked for, and asked `loading'."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (equal (list zettel-workspace-test-open-tabs--paged
                         (zettel-workspace-test-open-tabs--page-arm "a"))
                   '(("a") :loading)))))

(ert-deftest zettel-workspace-test-open-tabs-asks-a-slot-made-with-no-page-none ()
  "A row whose slot is made with no page, its page not wanted, is asked `none'."
  (zettel-workspace-test-open-tabs--with
    (setq zettel-workspace-test-open-tabs--slot-only '("a"))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (equal (list zettel-workspace-test-open-tabs--paged
                         (zettel-workspace-test-open-tabs--page-arm "a"))
                   '(("a") :none)))))

;;;; ---- A page dropped while its open waits on it ----

(ert-deftest zettel-workspace-test-open-tabs-a-page-dropped-while-asked-ends-its-open ()
  "An open asked with a page loading is ended when that page is dropped before its
answer."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-open-tabs--page-removed "a")
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--cancelled '(0)))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-dropped-while-asked-is-asked-again-without-it ()
  "The ended open is asked again at once, with the page the workspace holds then."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (setq zettel-workspace-test-open-tabs--slot-only '("a"))
    ;; Act
    (zettel-workspace-open-tabs--page-removed "a")
    ;; Assert
    (should (equal (list (length zettel-workspace-test-open-tabs--requests)
                         (zettel-workspace-test-open-tabs--asked)
                         (zettel-workspace-test-open-tabs--page-arm "a")
                         (gethash "a" zettel-workspace-open-tabs--state))
                   '(2 ("a") :none in-flight)))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-dropped-while-asked-asks-again-for-the-rest ()
  "Every other workspace the ended open left unanswered is asked again with it."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-open-tabs--page-removed "a")
    ;; Assert
    (should (equal (zettel-workspace-test-open-tabs--asked) '("a" "b")))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-dropped-after-its-answer-ends-nothing ()
  "A page dropped once its open answered ends no stream and asks nothing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-open-tabs--page-removed "a")
    ;; Assert
    (should (equal (list zettel-workspace-test-open-tabs--cancelled
                         (length zettel-workspace-test-open-tabs--requests))
                   '(nil 1)))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-dropped-for-an-open-asked-none-ends-nothing ()
  "An open asked with no page waits on none, so a page drop does not end it."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--slot-only '("a"))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-open-tabs--page-removed "a")
    ;; Assert
    (should-not zettel-workspace-test-open-tabs--cancelled)))

(ert-deftest zettel-workspace-test-open-tabs-a-page-dropped-while-asked-is-recorded ()
  "Ending an open for its dropped page, and asking again, are each recorded at
INFO."
  (zettel-workspace-test-open-tabs--with
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-open-tabs--page-removed "a"))
      ;; Assert
      (should (member "elisp.open-tabs.page-dropped-while-asked ws=a id=a" infos))
      (should (member "elisp.open-tabs.ask-again-page-dropped unanswered=(\"a\")" infos)))))

;;;; ---- A tab torn down forgets its open ----

(ert-deftest zettel-workspace-test-open-tabs-a-forgotten-open-ends-nothing-when-its-page-drops ()
  "A torn-down tab's page dropping while its open was asked ends no stream and asks
nothing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-open-tabs-forget "a")
    ;; Act
    (zettel-workspace-open-tabs--page-removed "a")
    ;; Assert
    (should (equal (list zettel-workspace-test-open-tabs--cancelled
                         (length zettel-workspace-test-open-tabs--requests))
                   '(nil 1)))))

(ert-deftest zettel-workspace-test-open-tabs-a-forgotten-open-is-not-asked-again-with-the-rest ()
  "Another page of the same open dropping asks again for the rest, never the
torn-down tab."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-open-tabs-forget "a")
    ;; Act
    (zettel-workspace-open-tabs--page-removed "b")
    ;; Assert
    (should (equal (list (zettel-workspace-test-open-tabs--asked)
                         (gethash "a" zettel-workspace-open-tabs--state))
                   '(("b") nil)))))

(ert-deftest zettel-workspace-test-open-tabs-a-forgotten-open-answered-draws-no-tab ()
  "The daemon's answer to a forgotten open finds no row and draws nothing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-open-tabs-forget "a")
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal (list (gethash "a" zettel-workspace-open-tabs--state)
                         zettel-workspace-open-tabs--rows)
                   '(nil nil)))))

(ert-deftest zettel-workspace-test-open-tabs-forgetting-keeps-every-other-row ()
  "Forgetting one tab's open leaves every other row and its open standing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-open-tabs-forget "a")
    ;; Assert
    (should (equal (list (mapcar (lambda (row) (plist-get row :id)) zettel-workspace-open-tabs--rows)
                         (gethash "b" zettel-workspace-open-tabs--state)
                         (and (gethash "b" zettel-workspace-open-tabs--page-waits) t))
                   '(("b") in-flight t)))))

(ert-deftest zettel-workspace-test-open-tabs-forgetting-is-recorded ()
  "Forgetting a torn-down tab's open is recorded at INFO with its id."
  (zettel-workspace-test-open-tabs--with
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-open-tabs-forget "a"))
      ;; Assert
      (should (member "elisp.open-tabs.forgotten ws=a id=a" infos)))))

(ert-deftest zettel-workspace-test-open-tabs-forgetting-a-workspace-with-no-ref-changes-nothing ()
  "A workspace with no ref has no open to forget, and every open stands."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get) #'ignore))
      ;; Act
      (zettel-workspace-open-tabs-forget "a"))
    ;; Assert
    (should (equal (list (length zettel-workspace-open-tabs--rows)
                         (gethash "a" zettel-workspace-open-tabs--state))
                   '(1 in-flight)))))

(ert-deftest zettel-workspace-test-open-tabs-a-stream-closed-unprovoked-is-not-asked-again-at-once ()
  "A stream that closed of itself is asked again on the next walk or link-up, not
at once."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--close '(:error "connection reset"))
    ;; Assert
    (should (equal (list (length zettel-workspace-test-open-tabs--requests)
                         (gethash "a" zettel-workspace-open-tabs--page-waits))
                   '(1 nil)))))

(ert-deftest zettel-workspace-test-open-tabs-forgetting-a-requests-page-waits-keeps-a-later-ones ()
  "A request forgets only the page waits it holds, never a later request's."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (let ((earlier (zettel-workspace-open-tabs--request-make))
          (later (zettel-workspace-open-tabs--request-make)))
      (puthash "a" later zettel-workspace-open-tabs--page-waits)
      (puthash "b" earlier zettel-workspace-open-tabs--page-waits)
      ;; Act
      (zettel-workspace-open-tabs--forget-page-waits '("a" "b") earlier)
      ;; Assert
      (should (equal (list (gethash "a" zettel-workspace-open-tabs--page-waits)
                           (gethash "b" zettel-workspace-open-tabs--page-waits))
                     (list later nil))))))

(ert-deftest zettel-workspace-test-open-tabs-a-sender-answering-no-cancel-is-fatal ()
  "A sender that says it sent but answers no cancel breaks its contract."
  (zettel-workspace-test-open-tabs--with
    (let (fatals
          (zettel-workspace-open-tabs-sender (lambda (&rest _) t)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Act / Assert
        (should-error (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")))
        (should (equal fatals '("elisp.open-tabs.sender-answered-no-cancel answer=t")))))))

(ert-deftest zettel-workspace-test-open-tabs-every-page-the-host-drops-is-heard ()
  "The host's page drops reach the opens: the hook carries the handler."
  ;; Assert
  (should (memq #'zettel-workspace-open-tabs--page-removed
                (default-value 'zettel-workspace-webhost-page-removed-functions))))

(ert-deftest zettel-workspace-test-open-tabs-the-daemon-sender-answers-a-cancel-of-its-stream ()
  "The daemon sender answers a function that cancels the stream it opened."
  (zettel-workspace-test-open-tabs--with
    (let (cancelled)
      (cl-letf (((symbol-function 'zettel-workspace-open-tabs--conn) (lambda () 'conn))
                ((symbol-function 'zettel-workspace-rpc-open-tabs) (lambda (&rest _) 'stream))
                ((symbol-function 'zettel-workspace-connect-stream-cancel)
                 (lambda (stream) (push stream cancelled))))
        ;; Act
        (funcall (zettel-workspace-open-tabs--send-to-daemon nil #'ignore #'ignore))
        ;; Assert
        (should (equal cancelled '(stream)))))))

(ert-deftest zettel-workspace-test-open-tabs-the-daemon-sender-answers-nil-with-no-daemon ()
  "With no daemon connection the daemon sender sends nothing and answers nil."
  (zettel-workspace-test-open-tabs--with
    (cl-letf (((symbol-function 'zettel-workspace-open-tabs--conn) #'ignore))
      ;; Act / Assert
      (should-not (zettel-workspace-open-tabs--send-to-daemon nil #'ignore #'ignore)))))

(ert-deftest zettel-workspace-test-open-tabs-makes-a-visible-rows-input-buffer-as-it-asks ()
  "A visible row's input buffer is made when it is asked for."
  (zettel-workspace-test-open-tabs--with
    (let (made)
      (cl-letf (((symbol-function 'zettel-workspace--ensure-input-buffer)
                 (lambda (ws) (push ws made))))
        ;; Act
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                         (zettel-workspace-test-open-tabs--row "b" 'backlogged)))
      ;; Assert
      (should (equal made '("a"))))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-that-fails-is-asked-as-none ()
  "A page that fails to load still lets its workspace be asked, as `none'."
  (zettel-workspace-test-open-tabs--with
    (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
               (lambda (_ws) (error "the host would not start")))
              ((symbol-function 'zettel-workspace--emit-error) #'ignore))
      ;; Act
      (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")))
    ;; Assert
    (should (eq (zettel-workspace-test-open-tabs--page-arm "a") :none))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-that-fails-is-an-error-record ()
  "A page that fails to load is recorded at ERROR."
  (zettel-workspace-test-open-tabs--with
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
                 (lambda (_ws) (error "the host would not start")))
                ((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")))
      ;; Assert
      (should (equal errors '("elisp.open-tabs.page-failed ws=a error=the host would not start"))))))

(ert-deftest zettel-workspace-test-open-tabs-a-page-that-fails-costs-no-other-row ()
  "One workspace's failed page never costs another its open."
  (zettel-workspace-test-open-tabs--with
    (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
               (lambda (ws) (if (equal ws "a") (error "the host would not start")
                              (push ws zettel-workspace-test-open-tabs--paged))))
              ((symbol-function 'zettel-workspace--emit-error) #'ignore))
      ;; Act
      (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                       (zettel-workspace-test-open-tabs--row "b")))
    ;; Assert
    (should (equal (zettel-workspace-test-open-tabs--asked) '("a" "b")))))

(ert-deftest zettel-workspace-test-open-tabs-asks-a-row-with-no-page-as-none ()
  "A row this Emacs makes no page for is asked `none'."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--no-page '("a"))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (eq (zettel-workspace-test-open-tabs--page-arm "a") :none))))

(ert-deftest zettel-workspace-test-open-tabs-asks-a-hidden-row-without-loading-its-page ()
  "A hidden row is asked for, as `none', and no page is made for it."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should (equal (list (zettel-workspace-test-open-tabs--asked) zettel-workspace-test-open-tabs--paged
                         (zettel-workspace-test-open-tabs--page-arm "a"))
                   '(("a") nil :none)))))

(ert-deftest zettel-workspace-test-open-tabs-does-not-ask-again-while-in-flight ()
  "A row still in flight is not asked for by the next walk."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-does-not-ask-again-once-open ()
  "An open row is not asked for by the next walk."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-asks-again-for-a-row-shown-again ()
  "A row answered hidden is asked for again once it is shown."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :hidden))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (equal (list (length zettel-workspace-test-open-tabs--requests)
                         (zettel-workspace-test-open-tabs--page-arm "a"))
                   '(2 :loading)))))

(ert-deftest zettel-workspace-test-open-tabs-does-not-ask-again-while-hidden ()
  "A row answered hidden is not asked for again while it stays hidden."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :hidden))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-does-not-ask-again-once-refused ()
  "A refused row is not asked for again by the next walk."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :refused '(:cause (:arm :not-yet-adopted :value nil))))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-leaves-rows-unasked-without-a-connection ()
  "A request that cannot be sent leaves its rows unasked."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--connected nil)
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (= (hash-table-count zettel-workspace-open-tabs--state) 0))))

(ert-deftest zettel-workspace-test-open-tabs-forgets-a-row-gone-from-the-walk ()
  "A workspace the walk no longer names is forgotten."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "b"))
    ;; Assert
    (should-not (gethash "a" zettel-workspace-open-tabs--state))))

;;;; ---- Hiding ----

(ert-deftest zettel-workspace-test-open-tabs-hiding-an-open-row-drops-its-page ()
  "An open workspace that is backlogged loses its page."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--dropped '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-an-open-row-folded-keeps-its-page ()
  "A visible row folded off the bar is not hidden: it stays open with its page."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'folded))
    ;; Assert
    (should (eq (gethash "a" zettel-workspace-open-tabs--state) 'open))
    (should-not zettel-workspace-test-open-tabs--dropped)))

(ert-deftest zettel-workspace-test-open-tabs-an-open-untabbed-lead-stays-open-on-every-walk ()
  "A space's untabbed lead is visible: each later roster walk keeps it open,
unasked."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'untabbed))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'untabbed))
    ;; Assert
    (should (eq (gethash "a" zettel-workspace-open-tabs--state) 'open))
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))
    (should-not zettel-workspace-test-open-tabs--dropped)))

(ert-deftest zettel-workspace-test-open-tabs-an-untabbed-lead-is-asked-for ()
  "A space's untabbed lead is off the bar but visible, so it is asked for."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'untabbed))
    ;; Assert
    (should (equal (zettel-workspace-test-open-tabs--asked) '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-a-row-folded-while-it-opened-is-opened ()
  "A row folded before its answer is still visible, so its ready answer opens it."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'folded))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (eq (gethash "a" zettel-workspace-open-tabs--state) 'open))
    (should-not zettel-workspace-test-open-tabs--dropped)))

(ert-deftest zettel-workspace-test-open-tabs-a-hidden-row-shown-folded-is-asked-again ()
  "A backlogged row brought back into a fold is visible again, so it is asked for."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'folded))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 2))
    (should (equal (zettel-workspace-test-open-tabs--asked) '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-withdrawing-a-row-that-is-not-backlogged-is-fatal ()
  "Only the user's hide is withdrawn: a caller withdrawing any other row is fatal."
  (zettel-workspace-test-open-tabs--with
    (let (fatals)
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Act / Assert
        (should-error (zettel-workspace-open-tabs--withdraw (zettel-workspace-test-open-tabs--row "a" 'folded)))
        (should (equal fatals '("elisp.open-tabs.withdraw-not-backlogged ws=a id=a")))
        (should-not zettel-workspace-test-open-tabs--dropped)))))

(ert-deftest zettel-workspace-test-open-tabs-a-held-untabbed-lead-is-never-withdrawn ()
  "A selected lead that takes no tab, open and walked again, keeps its page and
raises no fatal."
  (zettel-workspace-test-open-tabs--with
    (let (fatals)
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Arrange
        (let ((lead (plist-put (zettel-workspace-test-open-tabs--row "lead") :untabbed t)))
          (zettel-workspace-test-open-tabs--walk lead)
          (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "lead" :ready))
          ;; Act
          (zettel-workspace-test-open-tabs--walk lead))
        ;; Assert
        (should-not fatals)
        (should-not zettel-workspace-test-open-tabs--dropped)))))

(ert-deftest zettel-workspace-test-open-tabs-a-hide-tells-the-daemon-before-it-drops-the-page ()
  "The daemon answers the report first, so the page's end is never drawn severed."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--events '((report "a") (drop "a"))))))

(ert-deftest zettel-workspace-test-open-tabs-a-hide-whose-report-did-not-land-keeps-the-page ()
  "A report the daemon did not take leaves the page loaded, the tab dormant."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    (setq zettel-workspace-test-open-tabs--report 'refused)
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should (equal (list zettel-workspace-test-open-tabs--dropped
                         (and (member "a" zettel-workspace-test-open-tabs--paged) t)
                         (gethash "a" zettel-workspace-open-tabs--state))
                   '(nil t dormant)))))

(ert-deftest zettel-workspace-test-open-tabs-a-row-shown-while-its-hide-is-reported-keeps-the-page ()
  "A row shown again before the daemon answers the hide's report keeps its page."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    (setq zettel-workspace-test-open-tabs--report 'pending)
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (funcall (nth 1 (car zettel-workspace-test-open-tabs--pending)))
    ;; Assert
    (should (equal (list zettel-workspace-test-open-tabs--dropped
                         (and (member "a" zettel-workspace-test-open-tabs--paged) t))
                   '(nil t)))))

(ert-deftest zettel-workspace-test-open-tabs-a-hidden-row-keeps-its-place ()
  "An open workspace that is backlogged keeps its place in the order, undrawn."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-a-row-shown-again-is-held-for-its-open ()
  "A backlogged workspace shown again is held until its new open is answered."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :hidden))
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-a-row-hidden-while-opening-drops-its-page ()
  "A ready answer for a workspace hidden meanwhile drops its page."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--dropped '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-a-hidden-answer-keeps-its-place ()
  "A workspace answered hidden keeps its place in the order, undrawn."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :hidden))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-an-answer-within-a-walk-leaves-the-order-to-it ()
  "A tab answered open while a walk asks leaves ordering and selection to the walk."
  (zettel-workspace-test-open-tabs--with
    (let ((applied 0))
      (cl-letf (((symbol-function 'zettel-workspace-roster-apply-current)
                 (lambda () (cl-incf applied))))
        ;; Arrange
        (setq zettel-workspace-open-tabs--startup 'done)
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (let ((zettel-workspace-roster--walking t))
          (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))))
      ;; Assert
      (should (= applied 0)))))

(ert-deftest zettel-workspace-test-open-tabs-a-hidden-answer-re-derives-the-order ()
  "A hidden answer outside a walk puts its tab back in the order at once."
  (zettel-workspace-test-open-tabs--with
    (let ((refreshed 0))
      (cl-letf (((symbol-function 'zettel-workspace-roster-refresh-order)
                 (lambda () (cl-incf refreshed))))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
        ;; Act
        (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :hidden)))
      ;; Assert
      (should (= refreshed 1)))))

(ert-deftest zettel-workspace-test-open-tabs-backlogged-p-answers-for-a-backlogged-row ()
  "A workspace the walk met backlogged is backlogged."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Assert
    (should (zettel-workspace-open-tabs-backlogged-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-backlogged-p-is-nil-for-a-workspace-never-walked ()
  "A workspace no walk met is not backlogged."
  (zettel-workspace-test-open-tabs--with
    (should-not (zettel-workspace-open-tabs-backlogged-p "a"))))

;;;; ---- A workspace's row ----

(ert-deftest zettel-workspace-test-open-tabs-ws-row-answers-the-walked-row ()
  "A walked workspace's row is found through its ref id."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (equal (plist-get (zettel-workspace-open-tabs--ws-row "a") :id) "a"))))

(ert-deftest zettel-workspace-test-open-tabs-ws-row-is-nil-for-a-workspace-never-walked ()
  "A workspace the last walk did not meet has no row."
  (zettel-workspace-test-open-tabs--with
    ;; Act / Assert
    (should-not (zettel-workspace-open-tabs--ws-row "a"))))

(ert-deftest zettel-workspace-test-open-tabs-ws-id-answers-a-workspaces-ref-id ()
  "A workspace's id is its ref's."
  (zettel-workspace-test-open-tabs--with
    ;; Act / Assert
    (should (equal (zettel-workspace-open-tabs--ws-id "a") "a"))))

(ert-deftest zettel-workspace-test-open-tabs-ws-id-is-nil-for-a-workspace-with-no-ref ()
  "A workspace with no ref has no id."
  (zettel-workspace-test-open-tabs--with
    (cl-letf (((symbol-function 'zettel-workspace--ws-get) #'ignore))
      ;; Act / Assert
      (should-not (zettel-workspace-open-tabs--ws-id "a")))))

;;;; ---- Folding ----

(ert-deftest zettel-workspace-test-open-tabs-backlogged-p-is-nil-for-a-folded-row ()
  "A workspace in a collapsed section is not backlogged but folded."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'folded))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-backlogged-p "a"))))

;;;; ---- Refusals ----

(ert-deftest zettel-workspace-test-open-tabs-a-refusal-holds-the-tab ()
  "A refused workspace gets no tab."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :refused '(:cause (:arm :unknown-workspace :value nil))))
    ;; Assert
    (should (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-a-refusal-says-its-cause ()
  "A refusal is one line naming its cause."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :refused '(:cause (:arm :unknown-workspace :value nil))))
    ;; Assert
    (should (member "a: the daemon refused to open it (unknown-workspace)."
                    zettel-workspace-test-open-tabs--lines))))

(ert-deftest zettel-workspace-test-open-tabs-a-refusal-is-an-error-record ()
  "A refusal is recorded at ERROR."
  (zettel-workspace-test-open-tabs--with
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-test-open-tabs--frame
         (zettel-workspace-test-open-tabs--opened "a" :refused '(:cause (:arm :unknown-workspace :value nil)))))
      ;; Assert
      (should (cl-some (lambda (line) (string-prefix-p "elisp.open-tabs.refused" line)) errors)))))

;;;; ---- Handover refusals ----

(defun zettel-workspace-test-open-tabs--handover (id &optional cause)
  "A `refused' frame for workspace ID with the handover CAUSE (default
`not_yet_adopted')."
  (zettel-workspace-test-open-tabs--opened
   id :refused (list :cause (list :arm (or cause :not-yet-adopted) :value nil))))

(ert-deftest zettel-workspace-test-open-tabs-a-handover-refusal-holds-the-tab ()
  "A workspace refused while it moves between daemons gets no tab yet."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
    ;; Assert
    (should (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-a-handover-refusal-is-no-error-record ()
  "A handover refusal is the rollout's ordering, so nothing is recorded at ERROR."
  (zettel-workspace-test-open-tabs--with
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a")))
      ;; Assert
      (should (null errors)))))

(ert-deftest zettel-workspace-test-open-tabs-a-handover-refusal-is-an-info-record-naming-its-cause ()
  "A handover refusal is recorded at INFO with its cause."
  (zettel-workspace-test-open-tabs--with
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-test-open-tabs--frame
         (zettel-workspace-test-open-tabs--handover "a" :transferring-away)))
      ;; Assert
      (should (member "elisp.open-tabs.refused-handover ws=a id=a cause=transferring-away reattached=nil serving=nil"
                      infos)))))

(ert-deftest zettel-workspace-test-open-tabs-a-handover-refusal-says-the-tab-waits-for-the-move ()
  "A handover refusal is one line saying the tab opens once the move is done."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
    ;; Assert
    (should (member "a: moving to the new daemon; its tab opens once it has."
                    zettel-workspace-test-open-tabs--lines))))

(ert-deftest zettel-workspace-test-open-tabs-a-link-up-asks-nothing-for-a-handover-refusal ()
  "A link-up does not ask again for a tab held by a handover: its reattach does."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
    ;; Act
    (zettel-workspace-open-tabs--ask-owed 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-asks-again-for-a-not-yet-adopted-tab ()
  "The reattach of a workspace refused `not_yet_adopted' asks for it again."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a" :not-yet-adopted))
    ;; Act
    (run-hook-with-args 'zettel-workspace-host-reattached-functions "a")
    ;; Assert
    (should (equal (zettel-workspace-test-open-tabs--asked) '("a")))))

(defun zettel-workspace-test-open-tabs--served-elsewhere (id address)
  "A `refused' frame for workspace ID whose `not_yet_adopted' names ADDRESS."
  (zettel-workspace-test-open-tabs--opened
   id :refused (list :cause (list :arm :not-yet-adopted :value (list :address address)))))

(defmacro zettel-workspace-test-open-tabs--with-serving (already-there &rest body)
  "Run BODY with the host's view-where-served recorded into `viewed'.
ALREADY-THERE non-nil answers that the workspace already stands on the
named daemon, so no walk is started."
  (declare (indent 1))
  `(let ((viewed nil))
     (cl-letf (((symbol-function 'zettel-workspace-host-view-where-served)
                (lambda (ws address trigger)
                  (push (list ws address trigger) viewed)
                  (not ,already-there))))
       ,@body)))

(ert-deftest zettel-workspace-test-open-tabs-a-not-yet-adopted-naming-a-daemon-views-the-workspace-there ()
  "A `not_yet_adopted' naming the serving daemon re-attaches the workspace there."
  (zettel-workspace-test-open-tabs--with
    (zettel-workspace-test-open-tabs--with-serving nil
      ;; Arrange
      (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
      ;; Act
      (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--served-elsewhere "a" "127.0.0.1:6666"))
      ;; Assert
      (should (equal viewed '(("a" "127.0.0.1:6666" "open-tabs-not-yet-adopted")))))))

(ert-deftest zettel-workspace-test-open-tabs-a-not-yet-adopted-naming-a-daemon-says-nothing-of-waiting ()
  "A workspace viewed where it is served is not announced as waiting for the move."
  (zettel-workspace-test-open-tabs--with
    (zettel-workspace-test-open-tabs--with-serving nil
      ;; Arrange
      (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
      ;; Act
      (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--served-elsewhere "a" "127.0.0.1:6666"))
      ;; Assert
      (should-not (member "a: moving to the new daemon; its tab opens once it has."
                          zettel-workspace-test-open-tabs--lines)))))

(ert-deftest zettel-workspace-test-open-tabs-a-workspace-already-on-its-serving-daemon-is-asked-there-at-once ()
  "A workspace already standing on the named daemon is asked for there at once."
  (zettel-workspace-test-open-tabs--with
    (zettel-workspace-test-open-tabs--with-serving t
      (let ((roster (zettel-workspace-connect-open "127.0.0.1:7777"))
            (serving (zettel-workspace-connect-open "127.0.0.1:6666")))
        (cl-letf (((symbol-function 'zettel-workspace-open-tabs--conn) (lambda () roster))
                  ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) serving)))
          ;; Arrange
          (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
          ;; Act
          (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--served-elsewhere "a" "127.0.0.1:6666"))
          ;; Assert
          (should (eq (nth 3 (car (last zettel-workspace-test-open-tabs--requests))) serving)))))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-asks-again-on-the-serving-daemon ()
  "The reattach of a workspace now served by another daemon asks for it there."
  (zettel-workspace-test-open-tabs--with
    (let ((roster (zettel-workspace-connect-open "127.0.0.1:7777"))
          (serving (zettel-workspace-connect-open "127.0.0.1:6666")))
      (cl-letf (((symbol-function 'zettel-workspace-open-tabs--conn) (lambda () roster))
                ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) serving)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
        ;; Act
        (zettel-workspace-open-tabs--on-reattached "a")
        ;; Assert
        (should (eq (nth 3 (car (last zettel-workspace-test-open-tabs--requests))) serving))))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-onto-the-rosters-daemon-names-no-other ()
  "A workspace on the roster's own daemon is asked for on the roster's connection."
  (zettel-workspace-test-open-tabs--with
    (let ((roster (zettel-workspace-connect-open "127.0.0.1:7777")))
      (cl-letf (((symbol-function 'zettel-workspace-open-tabs--conn) (lambda () roster))
                ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) roster)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
        ;; Act
        (zettel-workspace-open-tabs--on-reattached "a")
        ;; Assert
        (should (null (nth 3 (car (last zettel-workspace-test-open-tabs--requests)))))))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-asks-again-for-a-transferring-away-tab ()
  "The reattach of a workspace refused `transferring_away' asks for it again."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a" :transferring-away))
    ;; Act
    (zettel-workspace-open-tabs--on-reattached "a")
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 2))))

(ert-deftest zettel-workspace-test-open-tabs-a-tab-asked-again-after-its-handover-is-drawn-once-ready ()
  "The tab a reattach asked for again is drawn when that open answers ready."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
    (zettel-workspace-open-tabs--on-reattached "a")
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-asking-again-after-a-handover-is-an-info-record ()
  "Asking again after a handover is recorded at INFO, naming why."
  (zettel-workspace-test-open-tabs--with
    (let (infos)
      ;; Arrange
      (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
      (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace-open-tabs--on-reattached "a"))
      ;; Assert
      (should (member "elisp.open-tabs.handover-ask-again ws=a id=a why=reattached" infos)))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-asks-nothing-for-a-tab-refused-for-good ()
  "A refusal that is no handover is not asked for again by a reattach."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :refused '(:cause (:arm :unknown-workspace :value nil))))
    ;; Act
    (zettel-workspace-open-tabs--on-reattached "a")
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-asks-nothing-for-an-open-tab ()
  "A reattach of a workspace whose tab is open asks for nothing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-open-tabs--on-reattached "a")
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-while-asked-asks-nothing-at-once ()
  "A reattach while the open is in flight leaves that open to answer."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-open-tabs--on-reattached "a")
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-a-handover-refusal-after-its-reattach-asks-again-at-once ()
  "A handover refusal that arrives after the workspace's reattach asks again at
once."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-open-tabs--on-reattached "a")
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
    ;; Assert
    (should (equal (zettel-workspace-test-open-tabs--asked 1) '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-a-reattach-while-asked-is-forgotten-once-answered ()
  "A reattach during an open that answered ready does not carry over to a later
handover."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-open-tabs--on-reattached "a")
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "a"))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 2))))

(ert-deftest zettel-workspace-test-open-tabs-a-handover-selection-lands-on-a-tab-already-open ()
  "The selection the startup waited for is handed over, so it lands on a tab
already drawn."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--handover "b"))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("a" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-the-reattach-hook-carries-the-handover-ask ()
  "The host's reattach hook carries the handover's ask-again."
  ;; Assert
  (should (memq #'zettel-workspace-open-tabs--on-reattached zettel-workspace-host-reattached-functions)))

;;;; ---- The stream ending ----

(ert-deftest zettel-workspace-test-open-tabs-a-stream-that-ends-unanswered-unasks-its-rows ()
  "Rows a closed stream left unanswered are unasked."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--close '(:error "connection reset"))
    ;; Assert
    (should-not (gethash "a" zettel-workspace-open-tabs--state))))

(ert-deftest zettel-workspace-test-open-tabs-a-stream-that-ends-asks-nothing-at-once ()
  "A closed stream does not dial the daemon again by itself."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--close '(:error "connection reset"))
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

(ert-deftest zettel-workspace-test-open-tabs-a-link-up-asks-again-for-the-unanswered ()
  "The link-up after a stream ended unanswered asks for its rows again."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--close '(:error "connection reset"))
    ;; Act
    (zettel-workspace-open-tabs--ask-owed 'conn)
    ;; Assert
    (should (equal (zettel-workspace-test-open-tabs--asked) '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-a-stream-ending-keeps-every-open-tab ()
  "A DAEMON-ONLY RESTART NEVER CLOSES A TAB: a stream ending after its answer
leaves the tab open."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--close '(:error "connection reset"))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-holds-p "a"))))

(ert-deftest zettel-workspace-test-open-tabs-a-link-up-asks-nothing-for-open-tabs ()
  "A link-up after a daemon restart asks nothing for tabs already open."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-open-tabs--ask-owed 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-open-tabs--requests) 1))))

;;;; ---- The startup ----

(ert-deftest zettel-workspace-test-open-tabs-the-first-request-says-how-many-it-opens ()
  "The startup's request is one line counting its workspaces."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Assert
    (should (equal (car zettel-workspace-test-open-tabs--lines) "opening 2 workspaces…"))))

(ert-deftest zettel-workspace-test-open-tabs-the-startup-selects-the-first-tab-it-opens ()
  "The startup's first drawn tab answered open is selected."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "b" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("b" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-the-startup-keeps-its-first-selection ()
  "Later tabs opening never move the startup's selection."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "b" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("b" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-the-startup-never-selects-an-undrawn-tab ()
  "A tab the bar does not draw is never the startup's selection."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--undrawn '("a"))
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (null zettel-workspace-test-open-tabs--switches))))

;;;; ---- The startup keeps the selection before the restart ----

(ert-deftest zettel-workspace-test-open-tabs-the-startup-lands-on-the-selection-before-the-restart ()
  "The roster's `current' is the startup's landing, though another tab opened
first."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "b" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("b" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-the-startup-selects-nothing-before-the-selection-opens ()
  "A tab opened ahead of the selection before the restart is not selected."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (null zettel-workspace-test-open-tabs--switches))))

(ert-deftest zettel-workspace-test-open-tabs-the-startup-keeps-choosing-while-the-selection-opens ()
  "The startup is still choosing while it waits for the selection before the
restart."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (zettel-workspace-open-tabs-choosing-p))))

(ert-deftest zettel-workspace-test-open-tabs-a-hidden-selection-lands-on-the-first-drawn-tab ()
  "A selection in a collapsed section has no tab, so the first drawn tab is the
landing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b" 'folded))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("a" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-an-undrawn-selection-lands-on-the-first-drawn-tab ()
  "A selection the bar does not draw is not waited for."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--undrawn '("b"))
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("a" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-a-selection-outside-the-walk-lands-on-the-first-drawn-tab ()
  "A selection naming no row of the walk is not waited for."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "gone")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("a" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-a-refused-selection-lands-on-a-tab-already-open ()
  "The selection the startup waited for is refused, so it lands on a tab already
drawn."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "b" :refused '(:cause (:arm :unknown-workspace :value nil))))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("a" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-a-refused-selection-with-nothing-open-still-waits ()
  "The selection is refused before any tab is drawn, so nothing is selected yet."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "b" :refused '(:cause (:arm :unknown-workspace :value nil))))
    ;; Assert
    (should (null zettel-workspace-test-open-tabs--switches))))

(ert-deftest zettel-workspace-test-open-tabs-a-refused-selection-lands-on-the-next-tab-drawn ()
  "Once the selection is refused, the next tab drawn is the landing."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--selected-before "b")
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "b" :refused '(:cause (:arm :unknown-workspace :value nil))))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("a" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-a-selected-untabbed-lead-is-the-startups-landing ()
  "A selected lead takes no drawn tab but is held, so the startup lands on it."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--undrawn '("lead"))
    (zettel-workspace-test-open-tabs--selected-before "lead")
    (zettel-workspace-test-open-tabs--walk (plist-put (zettel-workspace-test-open-tabs--row "lead") :untabbed t)
                                     (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "lead" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--switches '(("lead" . startup))))))

(ert-deftest zettel-workspace-test-open-tabs-the-startups-landing-is-an-info-record-naming-its-source ()
  "The landing is recorded at INFO with the source that decided it."
  (zettel-workspace-test-open-tabs--with
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--selected-before "b")
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                         (zettel-workspace-test-open-tabs--row "b"))
        ;; Act
        (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "b" :ready)))
      ;; Assert
      (should (member "elisp.open-tabs.startup-lands ws=b source=roster" infos)))))

(ert-deftest zettel-workspace-test-open-tabs-a-landing-with-no-selection-names-the-first-drawn-source ()
  "With no selection before the restart, the landing record names `first-drawn'."
  (zettel-workspace-test-open-tabs--with
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready)))
      ;; Assert
      (should (member "elisp.open-tabs.startup-lands ws=a source=first-drawn" infos)))))

(ert-deftest zettel-workspace-test-open-tabs-the-startup-is-choosing-until-it-selects ()
  "Until the startup selects, the frame has no workspace to move to."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (should (zettel-workspace-open-tabs-choosing-p))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-choosing-p))))

(ert-deftest zettel-workspace-test-open-tabs-a-tab-opened-in-the-startup-reaches-the-first-tab ()
  "Every tab the startup opens reaches the first-tab milestone, which keeps only
the first."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "b" :ready))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--milestones '(:first-tab)))))

(ert-deftest zettel-workspace-test-open-tabs-a-later-open-reaches-no-milestone ()
  "A tab opened after the startup is no startup milestone."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-open-tabs--startup 'done)
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should-not zettel-workspace-test-open-tabs--milestones)))

(ert-deftest zettel-workspace-test-open-tabs-a-later-open-selects-nothing ()
  "A tab opened after the startup is not selected by the open."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-open-tabs--startup 'done)
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (null zettel-workspace-test-open-tabs--switches))))

(ert-deftest zettel-workspace-test-open-tabs-the-startups-finish-ends-it ()
  "The startup ends with its request's finish."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--finished 1 1))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-starting-p))))

(ert-deftest zettel-workspace-test-open-tabs-the-startups-finish-says-all-ready ()
  "A finish with no failure says every workspace is ready."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--finished 1 1))
    ;; Assert
    (should (equal (car (last zettel-workspace-test-open-tabs--lines)) "all 1 workspaces ready."))))

(ert-deftest zettel-workspace-test-open-tabs-the-startups-finish-names-the-failed ()
  "A finish with failures names them."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a")
                                     (zettel-workspace-test-open-tabs--row "b"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--finished 1 2 "b"))
    ;; Assert
    (should (equal (car (last zettel-workspace-test-open-tabs--lines))
                   "1 of 2 workspaces ready; b could not be opened."))))

(ert-deftest zettel-workspace-test-open-tabs-the-startups-finish-arms-doom-setup ()
  "The startup's finish arms Doom's one-time setup."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--finished 1 1))
    ;; Assert
    (should (= zettel-workspace-test-open-tabs--armed 1))))

(ert-deftest zettel-workspace-test-open-tabs-doom-setup-waits-for-the-startups-finish ()
  "Nothing is armed while the startup's request is still answering."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (= zettel-workspace-test-open-tabs--armed 0))))

(ert-deftest zettel-workspace-test-open-tabs-a-later-finish-says-nothing ()
  "A finish of a request after the startup says no summary."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-open-tabs--startup 'done)
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--finished 1 1))
    ;; Assert
    (should (null zettel-workspace-test-open-tabs--lines))))

(ert-deftest zettel-workspace-test-open-tabs-a-startup-stream-that-ends-ends-the-startup ()
  "The startup ends when its stream ends before its finish."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--close '(:error "connection reset"))
    ;; Assert
    (should-not (zettel-workspace-open-tabs-starting-p))))

(ert-deftest zettel-workspace-test-open-tabs-every-end-of-the-startup-tells-the-milestones ()
  "However the startup ends, its end is the all-tabs milestone."
  (dolist (end (list (lambda () (zettel-workspace-test-open-tabs--walk))
                     (lambda ()
                       (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
                       (zettel-workspace-test-open-tabs--close '(:error "connection reset")))
                     (lambda ()
                       (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
                       (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--finished 0 1)))))
    (zettel-workspace-test-open-tabs--with
      ;; Act
      (funcall end)
      ;; Assert
      (should (equal zettel-workspace-test-open-tabs--milestones '(:ended))))))

(ert-deftest zettel-workspace-test-open-tabs-an-empty-roster-ends-the-startup ()
  "A registry with no workspaces still ends the startup."
  (zettel-workspace-test-open-tabs--with
    ;; Act
    (zettel-workspace-test-open-tabs--walk)
    ;; Assert
    (should-not (zettel-workspace-open-tabs-starting-p))))

(ert-deftest zettel-workspace-test-open-tabs-an-unsent-startup-stays-expected ()
  "A startup request that could not be sent is the startup still to come."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-test-open-tabs--connected nil)
    ;; Act
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Assert
    (should (eq zettel-workspace-open-tabs--startup 'expected))))

;;;; ---- The row rides the answer ----

(ert-deftest zettel-workspace-test-open-tabs-a-ready-answer-indexes-its-row ()
  "A ready answer's roster row is indexed."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready '(:listing (:arm :row :value (:name "a")))))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--rows-noted '((:name "a"))))))

(ert-deftest zettel-workspace-test-open-tabs-the-row-is-indexed-before-the-tab-draws ()
  "The tab is drawn with the answer's row already indexed."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (setq zettel-workspace-open-tabs--startup 'done)
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready '(:listing (:arm :row :value (:name "a")))))
    ;; Assert
    (should (equal (car zettel-workspace-test-open-tabs--noted-at-show) '((:name "a"))))))

(ert-deftest zettel-workspace-test-open-tabs-a-failed-answer-indexes-its-row ()
  "A failed answer's roster row is indexed too: it draws the failure."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :failed '(:reason "x" :listing (:arm :row :value (:name "a")))))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--rows-noted '((:name "a"))))))

(ert-deftest zettel-workspace-test-open-tabs-a-thread-answer-draws-and-indexes-no-row ()
  "A chat thread's ready answer releases its tab and indexes no row: it has none."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame
     (zettel-workspace-test-open-tabs--opened "a" :ready '(:listing (:arm :thread :value nil))))
    ;; Assert
    (should (equal (list (zettel-workspace-open-tabs-holds-p "a") zettel-workspace-test-open-tabs--rows-noted)
                   '(nil nil)))))

(ert-deftest zettel-workspace-test-open-tabs-a-hidden-answer-indexes-no-row ()
  "A hidden answer carries no row and indexes none."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a" 'backlogged))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :hidden))
    ;; Assert
    (should (null zettel-workspace-test-open-tabs--rows-noted))))

;;;; ---- Lines ----

(ert-deftest zettel-workspace-test-open-tabs-says-each-step-as-the-design-lists-it ()
  "Every step arm is one line, worded as the contract lists it."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    (setq zettel-workspace-test-open-tabs--lines nil)
    ;; Act
    (dolist (step '((:starting-session) (:waking) (:resuming) (:vendor-retrying (:attempt 2))
                    (:vendor-rejected (:cause "bad key")) (:vendor-failed) (:cold-gate)
                    (:offline) (:served) (:page-connected) (:conversation-read)
                    (:resuming-cut-turn) (:page-drawn)))
      (zettel-workspace-test-open-tabs--frame
       (zettel-workspace-test-open-tabs--step "a" (car step) (cadr step))))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--lines
                   '("a: starting session…"
                     "a: waking from sleep…"
                     "a: resuming the conversation…"
                     "a: Claude did not start, retrying (attempt 2)…"
                     "a: Claude refused to start: bad key."
                     "a: Claude failed to start after 10 minutes."
                     "a: needs your answer to resume (large context)."
                     "a: offline, waiting for the network…"
                     "a: session up, waiting for its page…"
                     "a: page connected, drawing the conversation…"
                     "a: conversation read."
                     "a: resuming the turn the restart cut…"
                     "a: page drawn.")))))

(ert-deftest zettel-workspace-test-open-tabs-a-drawn-page-tells-its-open-placeholder ()
  "The page-drawn step tells the workspace's open placeholder the page is up."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--step "a" :page-drawn))
    ;; Assert
    (should (equal zettel-workspace-test-open-tabs--noted '("a")))))

(ert-deftest zettel-workspace-test-open-tabs-a-ready-answer-says-ready ()
  "A ready answer is one line."
  (zettel-workspace-test-open-tabs--with
    ;; Arrange
    (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
    ;; Act
    (zettel-workspace-test-open-tabs--frame (zettel-workspace-test-open-tabs--opened "a" :ready))
    ;; Assert
    (should (equal (car (last zettel-workspace-test-open-tabs--lines)) "a: ready."))))

(ert-deftest zettel-workspace-test-open-tabs-an-unknown-frame-is-an-error ()
  "A frame arm this build does not know is recorded at ERROR."
  (zettel-workspace-test-open-tabs--with
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Arrange
        (zettel-workspace-test-open-tabs--walk (zettel-workspace-test-open-tabs--row "a"))
        ;; Act
        (zettel-workspace-test-open-tabs--frame '(:arm :mystery :value nil)))
      ;; Assert
      (should (equal errors '("elisp.open-tabs.unknown-frame arm=:mystery"))))))


(provide 'test-open-tabs)
;;; test-open-tabs.el ends here
