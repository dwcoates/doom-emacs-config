;;; test-wire-roster.el --- ERT tests for agent-repl wire-roster.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-wire-roster.el -f ert-run-tests-batch-and-exit
;;
;; Fixtures are hand-written from `frontend/v1/sidebar.proto' in Go's
;; protojson shape.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Local harness ----

(defmacro agent-repl-test-wire-roster--quiet (&rest body)
  "Run BODY with the logging ladder stubbed out."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'agent-repl--emit-error) (lambda (&rest _) nil))
             ((symbol-function 'agent-repl--emit-log) (lambda (&rest _) nil)))
     ,@body))

(defun agent-repl-test-wire-roster--parse (json)
  "Parse JSON exactly as the codec's callers do."
  (json-parse-string json :object-type 'alist :array-type 'list
                     :null-object :null :false-object :false))

(defun agent-repl-test-wire-roster--decode (decoder json)
  "Decode JSON with DECODER, quietly."
  (agent-repl-test-wire-roster--quiet
    (funcall decoder (agent-repl-test-wire-roster--parse json))))

(defun agent-repl-test-wire-roster--breach (decoder json)
  "Return the `agent-repl-wire-error' data decoding JSON with DECODER raises."
  (agent-repl-test-wire-roster--quiet
    (condition-case err
        (progn (funcall decoder (agent-repl-test-wire-roster--parse json)) nil)
      (agent-repl-wire-error (cdr err)))))

(defun agent-repl-test-wire-roster--row-json (last-updated fragments)
  "Return a minimal valid RosterRow JSON whose `lastUpdated' is LAST-UPDATED.
LAST-UPDATED is the field's raw JSON, or nil to leave the field absent.  A
row's other non-optional message fields are all present, its visibility
`unselectedVisible' unless a fragment states one; FRAGMENTS supply the
status arm and whatever else the case is about.  Its page verdict is
`loaded' unless a fragment states one."
  (concat "{\"workspace\":{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"}},"
          "\"name\":{\"text\":\"fix-flaky\"},"
          "\"current\":{},\"when\":{\"noTurnRunning\":{}},\"detail\":{},\"closed\":{},"
          "\"availability\":{\"available\":{}},\"click\":{\"select\":{}}"
          (if last-updated (concat ",\"lastUpdated\":" last-updated) "")
          (if (seq-some (lambda (f) (string-prefix-p "\"visibility\":" f)) fragments)
              ""
            ",\"visibility\":{\"unselectedVisible\":{}}")
          (if (seq-some (lambda (f) (string-prefix-p "\"page\":" f)) fragments)
              ""
            ",\"page\":{\"loaded\":{}}")
          (mapconcat (lambda (f) (concat "," f)) fragments "")
          "}"))

(defun agent-repl-test-wire-roster--row (&rest fragments)
  "Return a minimal valid RosterRow JSON carrying FRAGMENTS.
See `agent-repl-test-wire-roster--row-json'."
  (agent-repl-test-wire-roster--row-json "{\"atMs\":\"1\"}" fragments))

;;;; ---- RosterRow, whole ----

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-message-tree ()
  "A row decodes with the contract's nesting preserved, nothing flattened."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}"))
                 '(:workspace (:workspace (:id "ws-1" :dir "/w/1"))
                   :attention nil
                   :viewed nil
                   :idle-async-unread nil
                   :reviving nil
                   :page :loaded
                   :detached-live nil
                   :one-shot nil
                   :opening nil
                   :click (:arm :select :value t)
                   :merge-paused nil
                   :merge-turn nil
                   :open-owned-pull-request nil
                   :context-heat nil
                   :visibility :unselected-visible
                   :last-selected nil
                   :last-interacted nil
                   :last-turn-ended nil
                   :last-turn-boundary nil
                   :last-turn-started nil
                   :closure nil
                   :last-updated (:at-ms 1)
                   :availability (:arm :available :value nil)
                   :name (:text "fix-flaky" :prefix nil)
                   :repository nil
                   :status (:arm :ready :value nil)
                   :current (:current nil)
                   :when (:arm :no-turn-running :value (:last-turn-ended-at-ms nil))
                   :detail (:branch nil :parent-branch nil :summary nil :commits nil :children nil)
                   :closed (:closed nil)))))

(ert-deftest agent-repl-test-wire-roster-row-accepts-its-merge-queue-standing ()
  "A row's merge queue standing is accepted and not decoded."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"ready\":{}" "\"queue\":{\"waiting\":{\"place\":{\"number\":2}}}"))
                            :name)
                 '(:text "fix-flaky" :prefix nil))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-its-repository ()
  "A row carrying `repository' decodes the repository's name."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"ready\":{}" "\"repository\":{\"name\":\"doom\"}"))
                            :repository)
                 '(:name "doom"))))

(ert-deftest agent-repl-test-wire-roster-row-repository-refuses-an-extra-key ()
  "An unknown field inside `RosterRowRepository' is a breach naming that message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"repository\":{\"name\":\"doom\",\"dir\":\"/d\"}"))
                 '("RosterRowRepository" dir "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-names-emoji-ack-glyph ()
  "A name whose prefix carries `emojiAck' decodes its glyph beside the name's text."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-name
                  "{\"text\":\"acked\",\"prefix\":{\"emojiAck\":{\"text\":\"👍\"}}}")
                 '(:text "acked" :prefix (:priority nil :emoji-ack "👍")))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-both-marks-of-the-prefix ()
  "A prefix carrying both marks decodes the level and the glyph."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-workspace-name-prefix
                  "{\"priority\":{\"p2\":{}},\"emojiAck\":{\"text\":\"👍\"}}")
                 '(:priority "p2" :emoji-ack "👍"))))

(ert-deftest agent-repl-test-wire-roster-name-emoji-ack-refuses-an-extra-key ()
  "An unknown field inside `WorkspaceNameEmojiAck' is a breach naming that message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-name
                  "{\"text\":\"acked\",\"prefix\":{\"emojiAck\":{\"text\":\"👍\",\"size\":1}}}")
                 '("WorkspaceNameEmojiAck" size "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-name-refuses-the-retired-glyph ()
  "`RosterRowName.glyph' is folded into the prefix: a name carrying it is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-name
                  "{\"text\":\"acked\",\"glyph\":{\"text\":\"👍\"}}")
                 '("RosterRowName" glyph "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-one-shot-mark ()
  "A row carrying `oneShot' decodes it as PRESENT."
  (should (eq (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-row
                          (agent-repl-test-wire-roster--row "\"ready\":{}" "\"oneShot\":{}"))
                         :one-shot)
              t)))

(ert-deftest agent-repl-test-wire-roster-row-one-shot-mark-carries-no-payload ()
  "`RosterRowOneShot' is EMPTY: a retired outcome inside it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"oneShot\":{\"failed\":{}}"))
                 '("RosterRowOneShot" failed "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-idle-async-unread-marker ()
  "A row carrying `idleAsyncUnread\=' decodes it as the turn end\='s arm keyword."
  (dolist (case '(("done" . :done) ("interrupted" . :interrupted) ("turnFailed" . :turn-failed)))
    ;; Act
    (let ((row (agent-repl-test-wire-roster--decode
                #'agent-repl-wire-decode-roster-row
                (agent-repl-test-wire-roster--row
                 "\"idleAsync\":{}"
                 (format "\"idleAsyncUnread\":{\"%s\":{}}" (car case))))))
      ;; Assert
      (should (eq (plist-get row :idle-async-unread) (cdr case))))))

(ert-deftest agent-repl-test-wire-roster-row-idle-async-unread-marker-names-a-turn-end ()
  "`RosterRowIdleAsyncUnread\=' with no turn end set is a contract breach."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"idleAsync\":{}" "\"idleAsyncUnread\":{}"))
                 '("RosterRowIdleAsyncUnread" turn_end "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-row-idle-async-unread-marker-only-on-idle-async ()
  "The unread-turn-end marker on any arm but `idle_async\=' is a contract breach."
  ;; Act
  (let ((breach (agent-repl-test-wire-roster--breach
                 #'agent-repl-wire-decode-roster-row
                 (agent-repl-test-wire-roster--row "\"done\":{}" "\"idleAsyncUnread\":{\"done\":{}}"))))
    ;; Assert
    (should (equal (seq-take breach 2) '("RosterRow" idle_async_unread)))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-merge-paused-marker ()
  "A row carrying `mergePaused\=' decodes it as PRESENT, beside its status arm."
  ;; Act
  (let ((row (agent-repl-test-wire-roster--decode
              #'agent-repl-wire-decode-roster-row
              (agent-repl-test-wire-roster--row "\"merging\":{}" "\"mergePaused\":{}"))))
    ;; Assert
    (should (eq (plist-get row :merge-paused) t))
    (should (equal (plist-get row :status) '(:arm :merging :value nil)))))

(ert-deftest agent-repl-test-wire-roster-row-merge-paused-marker-carries-no-payload ()
  "`RosterRowMergePaused\=' is EMPTY: a field inside it is an unknown field."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"merging\":{}" "\"mergePaused\":{\"repo\":{}}"))
                 '("RosterRowMergePaused" repo "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-merge-turn-marker ()
  "A row carrying `mergeTurn\=' decodes it as PRESENT, beside the turn\='s arm."
  ;; Act
  (let ((row (agent-repl-test-wire-roster--decode
              #'agent-repl-wire-decode-roster-row
              (agent-repl-test-wire-roster--row "\"thinking\":{}" "\"mergeTurn\":{}"))))
    ;; Assert
    (should (eq (plist-get row :merge-turn) t))
    (should (equal (plist-get row :status) '(:arm :thinking :value nil)))))

(ert-deftest agent-repl-test-wire-roster-row-merge-turn-marker-carries-no-payload ()
  "`RosterRowMergeTurn\=' is EMPTY: a field inside it is an unknown field."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"thinking\":{}" "\"mergeTurn\":{\"step\":{}}"))
                 '("RosterRowMergeTurn" step "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-context-heat-marker ()
  "A row carrying `contextHeat\=' decodes its window fill."
  ;; Act
  (let ((row (agent-repl-test-wire-roster--decode
              #'agent-repl-wire-decode-roster-row
              (agent-repl-test-wire-roster--row
               "\"ready\":{}" "\"contextHeat\":{\"windowFill\":0.5}"))))
    ;; Assert
    (should (equal (plist-get row :context-heat) 0.5))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-open-owned-pull-request-marker ()
  "A row carrying `openOwnedPullRequest\=' decodes it as PRESENT."
  ;; Act
  (let ((row (agent-repl-test-wire-roster--decode
              #'agent-repl-wire-decode-roster-row
              (agent-repl-test-wire-roster--row "\"ready\":{}" "\"openOwnedPullRequest\":{}"))))
    ;; Assert
    (should (eq (plist-get row :open-owned-pull-request) t))
    (should (equal (plist-get row :status) '(:arm :ready :value nil)))))

(ert-deftest agent-repl-test-wire-roster-row-open-owned-pull-request-marker-carries-no-payload ()
  "`RosterRowOpenOwnedPullRequest\=' is EMPTY: a field in it is unknown."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"openOwnedPullRequest\":{\"url\":{}}"))
                 '("RosterRowOpenOwnedPullRequest" url "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-each-visibility ()
  "A row's `visibility' decodes to its arm, one keyword per arm."
  (dolist (case '(("notVisible" . :not-visible)
                  ("unselectedVisible" . :unselected-visible)
                  ("selected" . :selected)))
    ;; Act
    (let ((row (agent-repl-test-wire-roster--decode
                #'agent-repl-wire-decode-roster-row
                (agent-repl-test-wire-roster--row
                 "\"ready\":{}" (format "\"visibility\":{\"%s\":{}}" (car case))))))
      ;; Assert
      (should (eq (plist-get row :visibility) (cdr case))))))

(ert-deftest agent-repl-test-wire-roster-row-without-visibility-is-a-breach ()
  "Every row states its visibility: an absent one is a contract breach."
  ;; Arrange
  (let ((json (agent-repl-test-wire-roster--row "\"ready\":{}" "\"visibility\":{\"selected\":{}}")))
    ;; Act / Assert
    (should (equal (agent-repl-test-wire-roster--breach
                    #'agent-repl-wire-decode-roster-row
                    (replace-regexp-in-string ",\"visibility\":{\"selected\":{}}" "" json t t))
                   '("RosterRow" visibility "required message field is absent")))))

(ert-deftest agent-repl-test-wire-roster-row-visibility-with-no-arm-is-a-breach ()
  "A visibility with no arm set is a contract breach, never a default."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}" "\"visibility\":{}"))
                 '("RosterRowVisibility" visibility "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-row-visibility-with-two-arms-is-a-breach ()
  "A visibility with two arms set is a contract breach."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"visibility\":{\"selected\":{},\"notVisible\":{}}"))
                 '("RosterRowVisibility" visibility "oneof has more than one arm set"))))

(ert-deftest agent-repl-test-wire-roster-row-visibility-arm-carries-no-payload ()
  "Each visibility arm is EMPTY: a field in it is unknown."
  ;; Act / Assert
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}" "\"visibility\":{\"selected\":{\"why\":{}}}"))
                 '("RosterVisibilitySelected" why "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-thread-row-decodes-its-visibility ()
  "A thread row decodes its `visibility' as a workspace row does."
  ;; Act
  (let ((row (agent-repl-test-wire-roster--decode
              #'agent-repl-wire-decode-roster-thread-row
              (concat "{\"thread\":{\"id\":\"t1\",\"dir\":\"/z/a\"},\"name\":{\"text\":\"a\"},"
                      "\"standing\":{\"open\":{}},\"visibility\":{\"selected\":{}}}"))))
    ;; Assert
    (should (eq (plist-get row :visibility) :selected))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-opening-marker ()
  "A row carrying `opening' decodes it as PRESENT, beside its status arm."
  (let ((row (agent-repl-test-wire-roster--decode
              #'agent-repl-wire-decode-roster-row
              (agent-repl-test-wire-roster--row "\"inactive\":{}" "\"opening\":{}"))))
    (should (equal (list (plist-get row :opening) (plist-get row :status))
                   '(t (:arm :inactive :value nil))))))

(ert-deftest agent-repl-test-wire-roster-row-opening-marker-carries-no-payload ()
  "`RosterRowOpening' is EMPTY: a field inside it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"inactive\":{}" "\"opening\":{\"why\":1}"))
                 '("RosterRowOpening" why "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-viewed-marker ()
  "A row carrying `viewed' decodes it as PRESENT — the PARTIAL display mode."
  (should (eq (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-row
                          (agent-repl-test-wire-roster--row
                           "\"ready\":{}" "\"viewed\":{}"))
                         :viewed)
              t)))

(ert-deftest agent-repl-test-wire-roster-row-viewed-carries-no-payload ()
  "`RosterRowViewed' is EMPTY: a field inside it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"viewed\":{\"mode\":\"partial\"}"))
                 '("RosterRowViewed" mode "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-reviving-marker ()
  "A row carrying `reviving' decodes it as PRESENT."
  (should (eq (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-row
                          (agent-repl-test-wire-roster--row
                           "\"ready\":{}" "\"reviving\":{}"))
                         :reviving)
              t)))

(ert-deftest agent-repl-test-wire-roster-row-decodes-its-page-verdict ()
  "A row decodes the daemon's page verdict onto its arm."
  (dolist (case '(("\"page\":{\"loaded\":{}}" . :loaded) ("\"page\":{\"unloaded\":{}}" . :unloaded)))
    (should (eq (plist-get (agent-repl-test-wire-roster--decode
                            #'agent-repl-wire-decode-roster-row
                            (agent-repl-test-wire-roster--row "\"ready\":{}" (car case)))
                           :page)
                (cdr case)))))

(ert-deftest agent-repl-test-wire-roster-a-row-without-a-page-verdict-is-a-breach ()
  "Every row carries the page verdict; an absent one is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (replace-regexp-in-string ",\"page\":{\"loaded\":{}}" ""
                                            (agent-repl-test-wire-roster--row "\"ready\":{}") t t))
                 '("RosterRow" page "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-page-verdict-on-no-arm-is-a-breach ()
  "A page verdict naming no arm is a breach."
  (should (equal (car (agent-repl-test-wire-roster--breach
                       #'agent-repl-wire-decode-roster-row
                       (agent-repl-test-wire-roster--row "\"ready\":{}" "\"page\":{}")))
                 "RosterRowPage")))

(ert-deftest agent-repl-test-wire-roster-the-retired-dormant-marker-is-a-breach ()
  "A row naming the retired `dormant' marker is refused as unknown."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}" "\"dormant\":{}"))
                 '("RosterRow" dormant "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-reviving-carries-no-payload ()
  "`RosterRowReviving' is EMPTY: a field inside it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"reviving\":{\"since\":1}"))
                 '("RosterRowReviving" since "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-detached-live-marker ()
  "A row carrying `detachedLive' decodes it as PRESENT."
  (should (eq (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-row
                          (agent-repl-test-wire-roster--row
                           "\"done\":{}" "\"detachedLive\":{}"))
                         :detached-live)
              t)))

(ert-deftest agent-repl-test-wire-roster-row-detached-live-carries-no-payload ()
  "`RosterRowDetachedLive' is EMPTY: a field inside it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"done\":{}" "\"detachedLive\":{\"count\":1}"))
                 '("RosterRowDetachedLive" count "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-refuses-the-retired-merge-workspace-marker ()
  "`RosterRow.merge_workspace' is retired (tag 58 reserved): a row carrying it is unknown."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"merging\":{}" "\"mergeWorkspace\":{\"label\":{\"text\":\"merge → master\"}}"))
                 '("RosterRow" mergeWorkspace "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-last-selected-instant ()
  "A row carrying `lastSelected' decodes its durable selection instant."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"ready\":{}" "\"lastSelected\":{\"atMs\":\"1756400000000\"}"))
                            :last-selected)
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-row-last-selected-refuses-an-unknown-field ()
  "`RosterRowLastSelected' carries only its instant: anything else is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"ready\":{}" "\"lastSelected\":{\"atMs\":\"1\",\"by\":\"emacs\"}"))
                 '("RosterRowLastSelected" by "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-last-interacted-instant ()
  "A row carrying `lastInteracted' decodes its durable interaction instant."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"ready\":{}" "\"lastInteracted\":{\"atMs\":\"1756400000000\"}"))
                            :last-interacted)
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-thread-row-decodes-its-last-interacted-instant ()
  "A thread row decodes its own `lastInteracted' instant, and nil when absent."
  (dolist (case '(("" nil)
                  (",\"lastInteracted\":{\"atMs\":\"7\"}" (:at-ms 7))))
    (let ((row (agent-repl-test-wire-roster--decode
                #'agent-repl-wire-decode-roster-thread-row
                (concat "{\"thread\":{\"id\":\"t1\",\"dir\":\"/z/a\"},\"name\":{\"text\":\"a\"},"
                        "\"standing\":{\"open\":{}},\"visibility\":{\"selected\":{}}" (car case) "}"))))
      (should (equal (plist-get row :last-interacted) (cadr case))))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-last-turn-ended-instant ()
  "A row carrying `lastTurnEnded' decodes its durable turn-end instant."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"done\":{}" "\"lastTurnEnded\":{\"atMs\":\"1756400000000\"}"))
                            :last-turn-ended)
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-last-turn-boundary-instant ()
  "A row carrying `lastTurnBoundary' decodes its newest turn start or end."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"done\":{}" "\"lastTurnBoundary\":{\"atMs\":\"1756400000000\"}"))
                            :last-turn-boundary)
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-last-turn-started-instant ()
  "A row carrying `lastTurnStarted' decodes its newest turn start."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"done\":{}" "\"lastTurnStarted\":{\"atMs\":\"1756400000000\"}"))
                            :last-turn-started)
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-row-last-turn-ended-refuses-an-unknown-field ()
  "`RosterRowLastTurnEnded' carries only its instant: anything else is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row
                   "\"done\":{}" "\"lastTurnEnded\":{\"atMs\":\"1\",\"kind\":\"done\"}"))
                 '("RosterRowLastTurnEnded" kind "unknown field"))))

(defun agent-repl-test-wire-roster--row-updated-at (last-updated)
  "Return a minimal valid RosterRow JSON whose `lastUpdated' is LAST-UPDATED.
LAST-UPDATED is the field's raw JSON, or nil to leave the field absent."
  (agent-repl-test-wire-roster--row-json last-updated '("\"ready\":{}")))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-last-updated-instant ()
  "A row's `lastUpdated' decodes to its update recency in epoch ms."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row-updated-at
                              "{\"atMs\":\"1756400000000\"}"))
                            :last-updated)
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-row-without-last-updated-is-a-breach ()
  "Every row states its update recency: an absent one is a contract breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row-updated-at nil))
                 '("RosterRow" lastUpdated "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-row-last-updated-refuses-an-unknown-field ()
  "`RosterRowLastUpdated' carries only its instant: anything else is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row-updated-at
                   "{\"atMs\":\"1\",\"by\":\"emacs\"}"))
                 '("RosterRowLastUpdated" by "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-the-close-record ()
  "A row carrying `closure' decodes its durable close instant and its cause."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"inactive\":{}"
                              "\"closure\":{\"atMs\":\"1756400000000\",\"user\":{}}"))
                            :closure)
                 '(:at-ms 1756400000000 :by (:arm :user :value nil)))))

(ert-deftest agent-repl-test-wire-roster-row-closure-decodes-every-cause ()
  "Every declared close cause decodes to its own keyword."
  (dolist (arm agent-repl-wire-roster-row-closure-by-arms)
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-row-closure
                               (format "{\"atMs\":\"1\",\"%s\":{}}" (nth 0 arm)))
                              :by)
                   (list :arm (nth 1 arm) :value nil)))))

(ert-deftest agent-repl-test-wire-roster-row-closure-refuses-an-unset-cause ()
  "A close record with no cause is a breach, never a default."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-closure
                  "{\"atMs\":\"1\"}")
                 '("RosterRowClosure" by "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-row-closure-refuses-an-unknown-field ()
  "`RosterRowClosure' carries only its instant and its cause."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-closure
                  "{\"atMs\":\"1\",\"user\":{},\"why\":\"x\"}")
                 '("RosterRowClosure" why "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-closure-arms-match-the-contract ()
  "The cause table names exactly the generated oneof's arms."
  (should (equal (sort (mapcar (lambda (arm) (symbol-name (nth 0 arm)))
                               agent-repl-wire-roster-row-closure-by-arms)
                       #'string<)
                 (sort (agent-repl-test--generated-oneof-arms
                        "frontend/v1/sidebar.pb.go" "RosterRowClosure")
                       #'string<))))

(ert-deftest agent-repl-test-wire-roster-row-decodes-every-status-arm ()
  "Every one of the declared status arms decodes to its own keyword."
  (dolist (arm agent-repl-wire-roster-row-status-arms)
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-row
                               (agent-repl-test-wire-roster--row
                                (format "\"%s\":{}" (nth 0 arm))))
                              :status)
                   (list :arm (nth 1 arm) :value nil)))))

(ert-deftest agent-repl-test-wire-roster-row-status-arms-match-the-bindings ()
  "The arm table is exactly the frozen schema's, read from the Go bindings.
An arm landed in the contract without a decoder fails here rather than
arriving as an unknown field on some later push."
  (let ((declared (sort (agent-repl-test--generated-oneof-arms
                         "frontend/v1/sidebar.pb.go" "RosterRow")
                        #'string<))
        (spelled (sort (mapcar (lambda (arm) (symbol-name (nth 0 arm)))
                               agent-repl-wire-roster-row-status-arms)
                       #'string<)))
    (should (equal spelled declared))))

(ert-deftest agent-repl-test-wire-roster-row-status-count-is-thirty-three ()
  "The status vocabulary is the 33 arms the contract declares."
  (should (equal (length agent-repl-wire-roster-row-status-keywords) 33)))

(ert-deftest agent-repl-test-wire-roster-decodes-the-awaiting-response-arm ()
  "A request awaiting the vendor\='s answer decodes to its empty arm."
  (should (equal (agent-repl-wire--decode-oneof
                  "RosterRow" 'status '((awaitingResponse))
                  agent-repl-wire-roster-row-status-arms)
                 '(:arm :awaiting-response :value nil))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-cold-gate-arm ()
  "A session parked on its cold gate decodes to its empty arm."
  (should (equal (agent-repl-wire--decode-oneof
                  "RosterRow" 'status '((coldGate))
                  agent-repl-wire-roster-row-status-arms)
                 '(:arm :cold-gate :value nil))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-closing-arm ()
  "The closing arm decodes to its keyword: a refused close."
  (should (memq :closing agent-repl-wire-roster-row-status-keywords)))

(ert-deftest agent-repl-test-wire-roster-decodes-the-daemon-impaired-arm ()
  "The daemon-impaired arm decodes to its keyword."
  (should (memq :daemon-impaired agent-repl-wire-roster-row-status-keywords)))

(ert-deftest agent-repl-test-wire-roster-decodes-the-waiting-arm ()
  "The waiting arm decodes to its keyword: a cold gate or an interrupt landing."
  (should (memq :waiting agent-repl-wire-roster-row-status-keywords)))

(ert-deftest agent-repl-test-wire-roster-decodes-the-question-arm ()
  "The question arm decodes to its keyword: a question gate (owner ruling,
2026-10-08)."
  (should (assq 'question agent-repl-wire-roster-row-status-arms))
  (should (memq :question agent-repl-wire-roster-row-status-keywords)))

(ert-deftest agent-repl-test-wire-roster-decodes-the-turn-died-arm ()
  "The turn-died arm decodes to its keyword (owner ruling, 2026-10-06)."
  (should (assq 'turnDied agent-repl-wire-roster-row-status-arms))
  (should (memq :turn-died agent-repl-wire-roster-row-status-keywords)))

(ert-deftest agent-repl-test-wire-roster-row-unset-status-is-a-breach ()
  "A row with no lifecycle is a contract breach, not a default dot."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row))
                 '("RosterRow" status "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-row-two-status-arms-is-a-breach ()
  "Setting more than one status arm is the same breach from the other side."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}" "\"thinking\":{}"))
                 '("RosterRow" status "oneof has more than one arm set"))))

(ert-deftest agent-repl-test-wire-roster-row-retired-merge-enqueuing-is-refused ()
  "The retired `merge_enqueuing' arm is refused as an unknown field.
No merge fact is shown before the requesting turn ends (merge-landing.md,
Landed change 1), so tag 19 is reserved."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"mergeEnqueuing\":{}"))
                 '("RosterRow" mergeEnqueuing "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-retired-merge-conflict-is-refused ()
  "The retired `merge_conflict' arm is refused as an unknown field.
A merge never parks (merge-landing.md, Landed change 1), so tag 22 is
reserved."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"mergeConflict\":{}"))
                 '("RosterRow" mergeConflict "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-merge-failed-decodes ()
  "The `merge_failed' arm decodes to `:merge-failed'."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row "\"mergeFailed\":{}"))
                            :status)
                 '(:arm :merge-failed :value nil))))

(ert-deftest agent-repl-test-wire-roster-row-unknown-status-arm-is-refused ()
  "An arm this build does not know is refused loudly, never drawn."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"hibernated\":{}"))
                 '("RosterRow" hibernated "unknown field"))))

;;;; ---- The row's optional elements ----

(ert-deftest agent-repl-test-wire-roster-row-absent-attention-is-nil ()
  "No unseen notification means the optional marker is simply absent."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row "\"ready\":{}"))
                            :attention)
                 nil)))

(ert-deftest agent-repl-test-wire-roster-row-present-attention-is-t ()
  "The attention marker is EMPTY and presence is the fact, so it decodes to t."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (agent-repl-test-wire-roster--row
                              "\"ready\":{}" "\"attention\":{}"))
                            :attention)
                 t)))

(ert-deftest agent-repl-test-wire-roster-name-without-a-prefix-wears-none ()
  "An UNSET prefix is a name that wears no mark, never a placeholder."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-name "{\"text\":\"fix\"}")
                 '(:text "fix" :prefix nil))))

(ert-deftest agent-repl-test-wire-roster-name-prefix-carries-each-priority-level ()
  "Each `WorkspaceNamePriority' arm decodes as its level string."
  (dolist (level '("p05" "p1" "p2" "p3"))
    (should (equal (agent-repl-test-wire-roster--decode
                    #'agent-repl-wire-decode-roster-row-name
                    (format "{\"text\":\"fix\",\"prefix\":{\"priority\":{\"%s\":{}}}}" level))
                   (list :text "fix" :prefix (list :priority level :emoji-ack nil))))))

(ert-deftest agent-repl-test-wire-roster-name-prefix-with-no-mark-is-a-breach ()
  "A set prefix carrying no mark is malformed: the daemon leaves it unset."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-name-prefix "{}")
                 '("WorkspaceNamePrefix" priority "a set prefix carries at least one mark"))))

(ert-deftest agent-repl-test-wire-roster-name-prefix-priority-with-no-level-is-a-breach ()
  "A priority icon names its level."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-name-prefix "{\"priority\":{}}")
                 '("WorkspaceNamePriority" "level" "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-name-prefix-refuses-an-undeclared-level ()
  "A level the contract does not declare is refused, never guessed at."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-name-prefix "{\"priority\":{\"p9\":{}}}")
                 '("WorkspaceNamePriority" p9 "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-refuses-the-retired-priority-badge ()
  "`RosterRow.priority' is reserved: a row carrying it is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}" "\"priority\":{\"label\":\"P1\"}"))
                 '("RosterRow" priority "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-without-a-workspace-is-a-breach ()
  "The row's join key is not optional."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"name\":{\"text\":\"n\"},\"ready\":{},\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},\"current\":{},"
                          "\"when\":{\"noTurnRunning\":{}},\"detail\":{},\"closed\":{}}"))
                 '("RosterRow" workspace "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-row-without-a-name-is-a-breach ()
  "Every row has a display name element."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},\"ready\":{},\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},"
                          "\"current\":{},\"when\":{\"noTurnRunning\":{}},\"detail\":{},\"closed\":{}}"))
                 '("RosterRow" name "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-row-without-closed-is-a-breach ()
  "The receded-styling element is stated by the resolver, always."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},"
                          "\"name\":{\"text\":\"n\"},\"ready\":{},\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},\"current\":{},"
                          "\"when\":{\"noTurnRunning\":{}},\"detail\":{}}"))
                 '("RosterRow" closed "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-row-closed-true-decodes-to-t ()
  "A closed row is switchable but its panes are dismissed."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row
                             (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},"
                                     "\"name\":{\"text\":\"n\"},\"ready\":{},\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},"
                                     "\"current\":{},\"when\":{\"noTurnRunning\":{}},\"detail\":{},"
                                     "\"closed\":{\"closed\":true}}"))
                            :closed)
                 '(:closed t))))

;;;; ---- The when column ----

(ert-deftest agent-repl-test-wire-roster-when-refuses-the-retired-last-selected-arm ()
  "`last_selected' is retired and reserved in `RosterRowWhen': it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"lastSelected\":{\"atMs\":\"1756400000000\"}}")
                 '("RosterRowWhen" lastSelected "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-arms-match-the-bindings ()
  "The when-arm table is exactly the frozen schema's, read from the Go bindings."
  (should (equal (sort (mapcar (lambda (arm) (symbol-name (nth 0 arm)))
                               agent-repl-wire-roster-row-when-arms)
                       #'string<)
                 (sort (agent-repl-test--generated-oneof-arms
                        "frontend/v1/sidebar.pb.go" "RosterRowWhen")
                       #'string<))))

(defconst agent-repl-test-wire-roster--when-arm-samples
  '((syncMerging "{\"startedAtMs\":\"1\"}" (:started-at-ms 1))
    (turnRunning "{\"startedAtMs\":\"1\"}" (:started-at-ms 1))
    (noTurnRunning "{}" (:last-turn-ended-at-ms nil))
    (merged "{\"atMs\":\"1\"}" (:at-ms 1))
    (backlogged "{\"atMs\":\"1\"}" (:at-ms 1 :cache nil)))
  "One payload per when arm and the value it decodes to.")

(ert-deftest agent-repl-test-wire-roster-when-decodes-every-arm-of-its-table ()
  "Every arm of the one when-arm table is accepted by the key allow-list and
decodes to its keyword: the decode and the allow-list read the same table."
  (should (equal (mapcar #'car agent-repl-wire-roster-row-when-arms)
                 (mapcar #'car agent-repl-test-wire-roster--when-arm-samples)))
  (dolist (arm agent-repl-wire-roster-row-when-arms)
    (let ((sample (alist-get (nth 0 arm) agent-repl-test-wire-roster--when-arm-samples)))
      (should (equal (agent-repl-test-wire-roster--decode
                      #'agent-repl-wire-decode-roster-row-when
                      (format "{\"%s\":%s}" (nth 0 arm) (nth 0 sample)))
                     (list :arm (nth 1 arm) :value (nth 1 sample)))))))

;;;; ---- The shared instant decoder ----

(ert-deftest agent-repl-test-wire-roster-decode-instant-reads-at-ms ()
  "The instant decoder answers the plist `(:at-ms)' from a decimal string."
  (should (equal (agent-repl-test-wire-roster--decode
                  (lambda (v) (agent-repl-wire-roster--decode-instant "Some" v))
                  "{\"atMs\":\"1756400000000\"}")
                 '(:at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-decode-instant-refuses-an-extra-key ()
  "An unknown field is a breach naming the MESSAGE the caller passed."
  (should (equal (agent-repl-test-wire-roster--breach
                  (lambda (v) (agent-repl-wire-roster--decode-instant "Some" v))
                  "{\"atMs\":\"1\",\"extra\":1}")
                 '("Some" extra "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-instant-decoders-share-the-helper ()
  "Every roster instant decoder is the shared helper under its own message
name: each one's breach names that message exactly as the helper's does."
  (dolist (pair '((agent-repl-wire-decode-roster-row-last-selected . "RosterRowLastSelected")
                  (agent-repl-wire-decode-roster-row-last-interacted . "RosterRowLastInteracted")
                  (agent-repl-wire-decode-roster-thread-last-interacted . "RosterThreadLastInteracted")
                  (agent-repl-wire-decode-roster-row-last-turn-ended . "RosterRowLastTurnEnded")
                  (agent-repl-wire-decode-roster-row-last-turn-boundary . "RosterRowLastTurnBoundary")
                  (agent-repl-wire-decode-roster-row-last-turn-started . "RosterRowLastTurnStarted")
                  (agent-repl-wire-decode-roster-row-when-merged . "RosterRowWhenMerged")))
    (let ((json "{\"atMs\":\"1\",\"extra\":1}"))
      (should (equal (agent-repl-test-wire-roster--breach (car pair) json)
                     (agent-repl-test-wire-roster--breach
                      (lambda (v) (agent-repl-wire-roster--decode-instant (cdr pair) v))
                      json))))))

;;;; ---- The shared repository-name decoder ----

(ert-deftest agent-repl-test-wire-roster-decode-repository-name-reads-the-name ()
  "The repository-name decoder answers the plist `(:name)'."
  (should (equal (agent-repl-test-wire-roster--decode
                  (lambda (v) (agent-repl-wire-roster--decode-repository-name "Some" v))
                  "{\"name\":\"doom\"}")
                 '(:name "doom"))))

(ert-deftest agent-repl-test-wire-roster-decode-repository-name-refuses-an-extra-key ()
  "An unknown field is a breach naming the MESSAGE the caller passed."
  (should (equal (agent-repl-test-wire-roster--breach
                  (lambda (v) (agent-repl-wire-roster--decode-repository-name "Some" v))
                  "{\"name\":\"doom\",\"extra\":1}")
                 '("Some" extra "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-repository-name-decoders-share-the-helper ()
  "Every roster repository-name decoder is the shared helper under its own
message name: each one's breach names that message exactly as the helper's does."
  (dolist (pair '((agent-repl-wire-decode-roster-row-repository . "RosterRowRepository")))
    (let ((json "{\"name\":\"doom\",\"extra\":1}"))
      (should (equal (agent-repl-test-wire-roster--breach (car pair) json)
                     (agent-repl-test-wire-roster--breach
                      (lambda (v) (agent-repl-wire-roster--decode-repository-name (cdr pair) v))
                      json))))))

;;;; ---- The shared start decoder ----

(ert-deftest agent-repl-test-wire-roster-decode-started-at-reads-started-at-ms ()
  "The start decoder answers the plist `(:started-at-ms)' from a decimal string."
  (should (equal (agent-repl-test-wire-roster--decode
                  (lambda (v) (agent-repl-wire-roster--decode-started-at "Some" v))
                  "{\"startedAtMs\":\"1756400000000\"}")
                 '(:started-at-ms 1756400000000))))

(ert-deftest agent-repl-test-wire-roster-decode-started-at-refuses-an-extra-key ()
  "An unknown field is a breach naming the MESSAGE the caller passed."
  (should (equal (agent-repl-test-wire-roster--breach
                  (lambda (v) (agent-repl-wire-roster--decode-started-at "Some" v))
                  "{\"startedAtMs\":\"1\",\"extra\":1}")
                 '("Some" extra "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-decode-started-at-refuses-a-non-integer ()
  "A start that is no int64 is a breach naming the MESSAGE and the field."
  (should (equal (car (agent-repl-test-wire-roster--breach
                       (lambda (v) (agent-repl-wire-roster--decode-started-at "Some" v))
                       "{\"startedAtMs\":\"soon\"}"))
                 "Some")))

(ert-deftest agent-repl-test-wire-roster-start-decoders-share-the-helper ()
  "Every counting when-arm decoder is the shared helper under its own message
name: each one's breach names that message exactly as the helper's does."
  (dolist (pair '((agent-repl-wire-decode-roster-row-when-sync-merging . "RosterRowWhenSyncMerging")
                  (agent-repl-wire-decode-roster-row-when-turn-running . "RosterRowWhenTurnRunning")))
    (let ((json "{\"startedAtMs\":\"1\",\"extra\":1}"))
      (should (equal (agent-repl-test-wire-roster--breach (car pair) json)
                     (agent-repl-test-wire-roster--breach
                      (lambda (v) (agent-repl-wire-roster--decode-started-at (cdr pair) v))
                      json))))))

(ert-deftest agent-repl-test-wire-roster-when-turn-running-carries-its-start ()
  "Regression: the strict decoder must accept the `turnRunning' arm or it
rejects the whole WatchWorkspaceRoster push and every tab falls back to a
stale blue status."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"turnRunning\":{\"startedAtMs\":\"1756400000000\"}}")
                 '(:arm :turn-running :value (:started-at-ms 1756400000000)))))

(ert-deftest agent-repl-test-wire-roster-when-turn-running-refuses-an-unknown-field ()
  "The running arm carries its start alone."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when-turn-running
                  "{\"startedAtMs\":\"1\",\"atMs\":\"1\"}")
                 '("RosterRowWhenTurnRunning" atMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-sync-merging-carries-its-start ()
  "Regression: the strict decoder must accept the `syncMerging' arm (see
`turnRunning')."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"syncMerging\":{\"startedAtMs\":\"1756400000000\"}}")
                 '(:arm :sync-merging :value (:started-at-ms 1756400000000)))))

(ert-deftest agent-repl-test-wire-roster-when-sync-merging-refuses-an-unknown-field ()
  "The sync merging arm carries its start alone."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when-sync-merging
                  "{\"startedAtMs\":\"1\",\"atMs\":\"1\"}")
                 '("RosterRowWhenSyncMerging" atMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-no-turn-running-decodes ()
  "The `noTurnRunning' arm must decode too (see `turnRunning')."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"noTurnRunning\":{}}")
                 '(:arm :no-turn-running :value (:last-turn-ended-at-ms nil)))))

(ert-deftest agent-repl-test-wire-roster-when-no-turn-running-carries-the-last-turn-end ()
  "The idle arm carries the durable instant the last turn ended."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"noTurnRunning\":{\"lastTurnEndedAtMs\":\"1756400000000\"}}")
                 '(:arm :no-turn-running :value (:last-turn-ended-at-ms 1756400000000)))))

(ert-deftest agent-repl-test-wire-roster-when-no-turn-running-refuses-an-unknown-field ()
  "The idle arm carries the last turn end alone."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when-no-turn-running
                  "{\"atMs\":\"1\"}")
                 '("RosterRowWhenNoTurnRunning" atMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-unset-is-a-breach ()
  "The when-column's oneof is never unset."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when "{}")
                 '("RosterRowWhen" shown "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-when-retired-turn-ended-and-created-are-refused ()
  "The retired `turnEnded' and `created' arms (fields 5 and 4) are unknown fields now."
  (dolist (arm '(turnEnded created))
    (should (equal (agent-repl-test-wire-roster--breach
                    #'agent-repl-wire-decode-roster-row-when
                    (format "{\"%s\":{\"atMs\":\"1\"}}" arm))
                   (list "RosterRowWhen" arm "unknown field")))))

(ert-deftest agent-repl-test-wire-roster-when-backlogged-carries-its-instant ()
  "A backlogged row whose cache lapse the daemon does not know decodes with no
cache."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"backlogged\":{\"atMs\":\"1756400000000\"}}")
                 '(:arm :backlogged :value (:at-ms 1756400000000 :cache nil)))))

(ert-deftest agent-repl-test-wire-roster-when-backlogged-carries-its-cache-lapse ()
  "Regression watch: a backlogged row's cache lapse (2026-10-13) must decode, or
the strict decoder rejects the whole WatchWorkspaceRoster push and the tab
bar goes dark."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"backlogged\":{\"atMs\":\"1\",\"cache\":{\"lapsesAtMs\":\"2\"}}}")
                 '(:arm :backlogged :value (:at-ms 1 :cache (:lapses-at-ms 2))))))

(ert-deftest agent-repl-test-wire-roster-when-backlogged-refuses-an-extra-key ()
  "An unknown field on a backlogged row is a breach naming its message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when-backlogged
                  "{\"atMs\":\"1\",\"extra\":1}")
                 '("RosterRowWhenBacklogged" extra "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-backlogged-cache-refuses-an-extra-key ()
  "An unknown field on a backlogged row's cache lapse is a breach naming its
message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when-backlogged-cache
                  "{\"lapsesAtMs\":\"1\",\"extra\":1}")
                 '("RosterRowWhenBackloggedCache" extra "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-retired-active-is-refused ()
  "The retired `active' arm (field 3, reserved) is an unknown field now."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"active\":{\"atMs\":\"1756400000000\"}}")
                 '("RosterRowWhen" active "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-when-merged-accepts-a-numeric-instant ()
  "protojson accepts a number for int64, and the merged instant is one."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"merged\":{\"atMs\":1756400000000}}")
                 '(:arm :merged :value (:at-ms 1756400000000)))))

(ert-deftest agent-repl-test-wire-roster-when-two-arms-is-a-breach ()
  "The daemon chooses ONE value for the column; two is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-when
                  "{\"noTurnRunning\":{},\"merged\":{\"atMs\":\"2\"}}")
                 '("RosterRowWhen" shown "oneof has more than one arm set"))))

(ert-deftest agent-repl-test-wire-roster-row-without-when-is-a-breach ()
  "The when element itself is a required message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},"
                          "\"name\":{\"text\":\"n\"},\"ready\":{},\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},\"current\":{},"
                          "\"detail\":{},\"closed\":{}}"))
                 '("RosterRow" when "required message field is absent"))))

;;;; ---- The detail panel ----

(ert-deftest agent-repl-test-wire-roster-detail-absent-lines-are-nil ()
  "Each detail line is PRESENT OR ABSENT BY MESSAGE PRESENCE."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-detail "{}")
                 '(:branch nil :parent-branch nil :summary nil :commits nil :children nil))))

(ert-deftest agent-repl-test-wire-roster-detail-present-lines-decode ()
  "A present line decodes to its own plist, an absent sibling to nil."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-detail
                  "{\"branch\":{\"name\":\"proto/wire\"},\"summary\":{\"text\":\"codec\"}}")
                 '(:branch (:name "proto/wire")
                   :parent-branch nil
                   :summary (:text "codec")
                   :commits nil
                   :children nil))))

(ert-deftest agent-repl-test-wire-roster-detail-commits-decode ()
  "A present commit count decodes to its plist."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row-detail
                             "{\"commits\":{\"count\":7}}")
                            :commits)
                 '(:count 7))))

(ert-deftest agent-repl-test-wire-roster-detail-commits-zero-is-present ()
  "A zero count, which protojson omits, decodes as a present count of 0."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row-detail
                             "{\"commits\":{}}")
                            :commits)
                 '(:count 0))))

(ert-deftest agent-repl-test-wire-roster-detail-commits-refuses-a-negative-count ()
  "A negative count breaches the unsigned field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-detail-commits "{\"count\":-1}")
                 '("RosterRowDetailCommits" count "expected a non-negative integer"))))

(ert-deftest agent-repl-test-wire-roster-detail-present-empty-line-is-not-absent ()
  "A line present but empty decodes to its plist, not to nil."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row-detail
                             "{\"branch\":{}}")
                            :branch)
                 '(:name ""))))

;; RosterRowDetail.children (proto field 5): every workspace whose
;; recorded parent is the row's.

(ert-deftest agent-repl-test-wire-roster-detail-children-decode-in-order ()
  "Present children decode in wire order, each with its ref and name."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-row-detail
                             (concat "{\"children\":["
                                     "{\"workspace\":{\"id\":\"c1\",\"dir\":\"/w/c1\"},\"name\":\"one\"},"
                                     "{\"workspace\":{\"id\":\"c2\",\"dir\":\"/w/c2\"},\"name\":\"two\"}]}"))
                            :children)
                 '((:workspace (:id "c1" :dir "/w/c1") :name "one" :receded nil)
                   (:workspace (:id "c2" :dir "/w/c2") :name "two" :receded nil)))))

(ert-deftest agent-repl-test-wire-roster-detail-child-receded-is-present ()
  "A child carrying the empty `receded' marker decodes it as PRESENT."
  (should (eq (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-row-detail-child
                      "{\"workspace\":{\"id\":\"c1\",\"dir\":\"/w/c1\"},\"name\":\"one\",\"receded\":{}}")
                         :receded)
              t)))

(ert-deftest agent-repl-test-wire-roster-detail-empty-children-array-is-nil ()
  "An explicit empty children array decodes to nil, as an omitted one does."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-row-detail
                          "{\"children\":[]}")
                         :children)))

(ert-deftest agent-repl-test-wire-roster-detail-children-not-an-array-is-a-breach ()
  "A children field that is not an array is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-detail "{\"children\":\"c1\"}")
                 '("RosterRowDetail" children "expected an array"))))

(ert-deftest agent-repl-test-wire-roster-detail-child-without-workspace-is-a-breach ()
  "A child's workspace ref is required."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-detail-child "{\"name\":\"one\"}")
                 '("RosterRowDetailChild" workspace "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-detail-child-refuses-an-unknown-field ()
  "An unmodeled child field is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-detail-child
                  "{\"workspace\":{\"id\":\"c1\"},\"status\":{}}")
                 '("RosterRowDetailChild" status "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-detail-child-receded-refuses-a-payload ()
  "The receded marker is EMPTY BY DESIGN; a payload is refused."
  (should (car (agent-repl-test-wire-roster--breach
                #'agent-repl-wire-decode-roster-row-detail-child-receded "{\"why\":1}"))))

(ert-deftest agent-repl-test-wire-roster-detail-refuses-an-unknown-line ()
  "An unmodeled detail line is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-detail "{\"ahead\":{\"n\":1}}")
                 '("RosterRowDetail" ahead "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-without-detail-is-a-breach ()
  "The detail panel element is required even when all three lines are absent."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},"
                          "\"name\":{\"text\":\"n\"},\"ready\":{},\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},\"current\":{},"
                          "\"when\":{\"noTurnRunning\":{}},\"closed\":{}}"))
                 '("RosterRow" detail "required message field is absent"))))

;;;; ---- The lists' rows ----

(defconst agent-repl-test-wire-roster--identity-row
  "{\"workspace\":{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"}}}"
  "A `RosterRow' JSON as the workspaces tree carries one on the wire: identity alone.")

(defun agent-repl-test-wire-roster--open-row (tab &rest children)
  "Return a `RosterOpenRow' JSON with TAB (a JSON member) and CHILDREN.
The row is uncovered: no fold covers it, and it carries its identity alone."
  (format "{\"row\":%s,\"tab\":{%s},\"foldCover\":{\"uncovered\":{}},\"children\":[%s]}"
          agent-repl-test-wire-roster--identity-row tab
          (mapconcat #'identity children ",")))

(ert-deftest agent-repl-test-wire-roster-a-row-carries-no-family ()
  "The shared row holds no family: each list nests its own row type."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (agent-repl-test-wire-roster--row "\"ready\":{}" "\"children\":[]"))
                 '("RosterRow" children "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-its-numbered-tab ()
  "An open row carries its row, its tab and its family."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-open-row
                  (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}"))))
    (should (equal (list (plist-get decoded :row)
                         (plist-get decoded :tab)
                         (plist-get decoded :children))
                   '((:workspace (:workspace (:id "ws-1" :dir "/w/1")))
                     (:tab (:arm :numbered :value (:number 3))) nil)))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-a-folded-tab ()
  "A folded tab decodes onto its own arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row
                             (agent-repl-test-wire-roster--open-row "\"folded\":{}"))
                            :tab)
                 '(:tab (:arm :folded :value nil)))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-an-uncovered-fold-cover ()
  "A row no fold covers decodes onto the uncovered arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row
                             (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}"))
                            :fold-cover)
                 '(:cover (:arm :uncovered :value nil)))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-a-surfaced-fold-cover ()
  "A row a fold covers and draws anyway decodes onto the surfaced arm."
  (let ((open (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}")))
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-open-row
                               (replace-regexp-in-string "\"uncovered\"" "\"surfaced\"" open t t))
                              :fold-cover)
                   '(:cover (:arm :surfaced :value nil))))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-a-hidden-fold-cover ()
  "A row a fold covers and hides decodes onto the hidden arm."
  (let ((open (agent-repl-test-wire-roster--open-row "\"folded\":{}")))
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-open-row
                               (replace-regexp-in-string "\"uncovered\"" "\"hidden\"" open t t))
                              :fold-cover)
                   '(:cover (:arm :hidden :value nil))))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-its-recency-gutter ()
  "A row the recency walk reaches decodes its chord and presses."
  (let ((open (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}")))
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-open-row
                               (concat (substring open 0 -1) ",\"recencyGutter\":{\"newer\":{\"presses\":2}}}"))
                              :recency-gutter)
                   '(:reach (:arm :newer :value (:presses 2)))))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-its-fold-indicator ()
  "A row whose collapsed children fold hides workspaces carries how many."
  (let ((open (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}")))
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-open-row
                               (concat (substring open 0 -1) ",\"foldHides\":{\"workspaces\":2}}"))
                              :fold-hides)
                   '(:workspaces 2)))))

(ert-deftest agent-repl-test-wire-roster-open-row-without-a-fold-indicator-decodes-none ()
  "A row whose fold hides nothing carries no indicator."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-open-row
                          (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}"))
                         :fold-hides)))

(ert-deftest agent-repl-test-wire-roster-open-row-without-a-gutter-decodes-none ()
  "A row the walk does not reach soon carries no gutter."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-open-row
                          (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}"))
                         :recency-gutter)))

(ert-deftest agent-repl-test-wire-roster-a-gutter-on-no-arm-is-a-breach ()
  "A gutter naming no chord is a breach, never a silent absence."
  (let ((open (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}")))
    (should (equal (car (agent-repl-test-wire-roster--breach
                         #'agent-repl-wire-decode-roster-open-row
                         (concat (substring open 0 -1) ",\"recencyGutter\":{}}")))
                   "RosterOpenRowRecencyGutter"))))

(ert-deftest agent-repl-test-wire-roster-an-open-row-without-a-fold-cover-is-a-breach ()
  "Every open row states its fold cover; an absent one is a breach."
  (let ((open (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}")))
    (should (equal (agent-repl-test-wire-roster--breach
                    #'agent-repl-wire-decode-roster-open-row
                    (replace-regexp-in-string ",\"foldCover\":{\"uncovered\":{}}" "" open t t))
                   '("RosterOpenRow" foldCover "required message field is absent")))))

(ert-deftest agent-repl-test-wire-roster-a-fold-cover-on-no-arm-is-a-breach ()
  "A fold cover naming no arm is a breach, never a silent absence."
  (let ((open (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}")))
    (should (equal (car (agent-repl-test-wire-roster--breach
                         #'agent-repl-wire-decode-roster-open-row
                         (replace-regexp-in-string "{\"uncovered\":{}}" "{}" open t t)))
                   "RosterOpenRowFoldCover"))))

(ert-deftest agent-repl-test-wire-roster-an-open-row-without-a-tab-is-a-breach ()
  "Every open row has a tab; an unset tab is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row
                  (agent-repl-test-wire-roster--open-row ""))
                 '("RosterOpenRowTab" tab "oneof is unset"))))

(defun agent-repl-test-wire-roster--block (repo name &rest rows)
  "Return a `RosterOpenRowRepositoryBlock' JSON of REPO headed NAME holding ROWS."
  (format "{\"repository\":{\"id\":\"%s\",\"dir\":\"/r/%s\"},\"divider\":{\"name\":\"%s\"},\"rows\":[%s]}"
          repo repo name (mapconcat #'identity rows ",")))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-its-repository-blocks ()
  "An open row's other-repository children decode as one block per repository."
  (let* ((child (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":2}"))
         (decoded (agent-repl-test-wire-roster--decode
                   #'agent-repl-wire-decode-roster-open-row
                   (format "{\"row\":%s,\"tab\":{\"numbered\":{\"number\":1}},\"foldCover\":{\"uncovered\":{}},\"repositoryBlocks\":[%s]}"
                           agent-repl-test-wire-roster--identity-row
                           (agent-repl-test-wire-roster--block "repo-2" "beta" child))))
         (block (car (plist-get decoded :repository-blocks))))
    (should (equal (list (plist-get (plist-get block :repository) :id)
                         (plist-get (plist-get block :divider) :name)
                         (length (plist-get block :rows)))
                   '("repo-2" "beta" 1)))))

(ert-deftest agent-repl-test-wire-roster-open-row-without-blocks-decodes-none ()
  "An open row whose children are all of its own repository carries no block."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-open-row
                          (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":1}"))
                         :repository-blocks)))

(ert-deftest agent-repl-test-wire-roster-the-retired-divider-field-is-a-breach ()
  "An open row naming the retired `repositoryDivider' is refused as unknown."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row
                  (format "{\"row\":%s,\"tab\":{\"numbered\":{\"number\":2}},\"repositoryDivider\":{\"name\":\"beta\"}}"
                          (agent-repl-test-wire-roster--row "\"ready\":{}")))
                 '("RosterOpenRow" repositoryDivider "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-block-with-an-unknown-field-is-a-breach ()
  "The block's keys are checked like every other message's."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-repository-block
                  "{\"repository\":{\"id\":\"r\",\"dir\":\"/r\"},\"divider\":{\"name\":\"beta\"},\"rows\":[],\"color\":\"red\"}")
                 '("RosterOpenRowRepositoryBlock" color "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-divider-decodes-its-main-workspace ()
  "A divider naming its repository's main workspace decodes the ref."
  (should (equal (plist-get (plist-get (agent-repl-test-wire-roster--decode
                                        #'agent-repl-wire-decode-roster-open-row-repository-divider
                                        "{\"name\":\"beta\",\"mainWorkspace\":{\"id\":\"ws-m\",\"dir\":\"/r/beta\"}}")
                                       :main-workspace)
                            :id)
                 "ws-m")))

(ert-deftest agent-repl-test-wire-roster-a-divider-without-a-main-workspace-decodes-none ()
  "A divider naming no main workspace decodes nil for it."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-open-row-repository-divider
                          "{\"name\":\"beta\"}")
                         :main-workspace)))

(ert-deftest agent-repl-test-wire-roster-a-divider-with-an-unknown-field-is-a-breach ()
  "The divider's keys are checked like every other message's."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-repository-divider
                  "{\"name\":\"beta\",\"color\":\"red\"}")
                 '("RosterOpenRowRepositoryDivider" color "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-its-children-fold ()
  "An open row with children carries its children's fold on the arm it names."
  (dolist (case '(("{\"collapsed\":{}}" (:fold (:arm :collapsed :value nil)))
                  ("{\"expanded\":{}}" (:fold (:arm :expanded :value nil)))))
    (let ((decoded (agent-repl-test-wire-roster--decode
                    #'agent-repl-wire-decode-roster-open-row
                    (format "{\"row\":%s,\"tab\":{\"numbered\":{\"number\":1}},\"foldCover\":{\"uncovered\":{}},\"childrenFold\":%s}"
                            agent-repl-test-wire-roster--identity-row (car case)))))
      (should (equal (plist-get decoded :children-fold) (cadr case))))))

(ert-deftest agent-repl-test-wire-roster-open-row-without-children-decodes-no-children-fold ()
  "A childless open row carries no children fold."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-open-row
                          (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":1}"))
                         :children-fold)))

(ert-deftest agent-repl-test-wire-roster-an-expanded-children-fold-refuses-the-retired-collapse ()
  "No collapse is refused any more: the retired `collapsible' arm is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-children-fold "{\"expanded\":{\"collapsible\":{}}}")
                 '("RosterOpenRowChildrenExpanded" collapsible "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-an-unset-children-fold-is-a-breach ()
  "A children fold with no arm is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-children-fold "{}")
                 '("RosterOpenRowChildrenFold" fold "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-open-row-children-decode-recursively ()
  "An open family decodes as open rows, to any depth, in render order."
  (let* ((grandchild (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":3}"))
         (child (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":2}" grandchild))
         (decoded (agent-repl-test-wire-roster--decode
                   #'agent-repl-wire-decode-roster-open-row
                   (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":1}" child))))
    (should (equal (plist-get (car (plist-get (car (plist-get decoded :children)) :children)) :tab)
                   '(:tab (:arm :numbered :value (:number 3)))))))

(ert-deftest agent-repl-test-wire-roster-backlog-row-decodes-its-row ()
  "A backlogged row carries its row's identity."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-backlog-row
                  (format "{\"row\":%s}" agent-repl-test-wire-roster--identity-row))
                 '(:row (:workspace (:workspace (:id "ws-1" :dir "/w/1")))
                   :key-number nil))))

(ert-deftest agent-repl-test-wire-roster-backlog-row-nests-nothing ()
  "A backlogged row stands alone: a family on it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-backlog-row
                  (format "{\"row\":%s,\"children\":[]}" agent-repl-test-wire-roster--identity-row))
                 '("RosterBacklogRow" children "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-and-closed-rows-nest-nothing ()
  "A merged or a closed row stands alone: a family on it is an unknown field."
  (dolist (spec '((agent-repl-wire-decode-roster-merged-row "RosterMergedRow")
                  (agent-repl-wire-decode-roster-closed-row "RosterClosedRow")))
    (should (equal (agent-repl-test-wire-roster--breach
                    (car spec)
                    (format "{\"row\":%s,\"children\":[]}" (agent-repl-test-wire-roster--row "\"merged\":{}")))
                   (list (cadr spec) 'children "unknown field")))))

(ert-deftest agent-repl-test-wire-roster-every-list-decodes-its-rows-in-order ()
  "Each list's rows decode in the resolver's order through the one list decoder."
  (dolist (spec (list (list #'agent-repl-wire-decode-roster-backlog-rows
                            (format "{\"row\":%s}" agent-repl-test-wire-roster--identity-row))
                      (list #'agent-repl-wire-decode-roster-merged-rows
                            (format "{\"row\":%s}" (agent-repl-test-wire-roster--row "\"ready\":{}")))
                      (list #'agent-repl-wire-decode-roster-closed-rows
                            (format "{\"row\":%s}" (agent-repl-test-wire-roster--row "\"ready\":{}")))))
    (let ((rows (plist-get (agent-repl-test-wire-roster--decode
                            (car spec) (format "{\"rows\":[%s,%s]}" (cadr spec) (cadr spec)))
                           :rows)))
      (should (= (length rows) 2)))
    (should (equal (agent-repl-test-wire-roster--decode (car spec) "{\"rows\":[]}") '(:rows nil)))))

(ert-deftest agent-repl-test-wire-roster-every-list-shares-one-decoder ()
  "Every list's rows decode through `agent-repl-wire--decode-row-list'.
A hand-rolled list decoder would skip the shared helper and fail here."
  (dolist (decoder '(agent-repl-wire-decode-roster-backlog-rows
                     agent-repl-wire-decode-roster-merged-rows agent-repl-wire-decode-roster-closed-rows))
    (let ((calls 0))
      (cl-letf* ((shared (symbol-function 'agent-repl-wire--decode-row-list))
                 ((symbol-function 'agent-repl-wire--decode-row-list)
                  (lambda (&rest args) (cl-incf calls) (apply shared args))))
        (agent-repl-test-wire-roster--decode decoder "{\"rows\":[]}"))
      (should (= calls 1)))))

;;;; ---- Spaces ----

(defconst agent-repl-test-wire-roster--repository-kind
  "\"repository\":{\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/src\"}},\"divergence\":{\"pending\":{}}}"
  "A repository space kind's JSON member: repository r1 at /src, divergence pending.")

(defun agent-repl-test-wire-roster--space (members)
  "Return a `RosterOpenRowSpace' JSON named doom carrying MEMBERS, JSON members."
  (format "{\"name\":{\"text\":\"doom\"}%s}" members))

(defun agent-repl-test-wire-roster--lead (space &optional tab)
  "Return a `RosterOpenRow' JSON leading SPACE, a space JSON or nil.
TAB is the tab's JSON member, untabbed by default."
  (format "{\"row\":%s,\"tab\":{%s},\"foldCover\":{\"uncovered\":{}}%s}"
          agent-repl-test-wire-roster--identity-row (or tab "\"untabbed\":{}")
          (if space (concat ",\"space\":" space) "")))

(ert-deftest agent-repl-test-wire-roster-space-decodes-a-repository ()
  "A repository's space decodes its name, its key and its divergence."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-open-row-space
                  (agent-repl-test-wire-roster--space
                   (concat "," agent-repl-test-wire-roster--repository-kind)))
                 '(:name (:text "doom")
                   :kind (:arm :repository
                          :value (:key (:repository (:id "r1" :dir "/src"))
                                  :divergence (:state (:arm :pending :value nil))))))))

(ert-deftest agent-repl-test-wire-roster-space-decodes-a-subsection ()
  "A subsection's space decodes its key."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row-space
                             (agent-repl-test-wire-roster--space
                              ",\"subsection\":{\"key\":{\"subsectionId\":\"s1\"}}"))
                            :kind)
                 '(:arm :subsection :value (:key (:subsection-id "s1"))))))

(ert-deftest agent-repl-test-wire-roster-space-decodes-the-one-shots ()
  "The one-shots space decodes its key."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row-space
                             (agent-repl-test-wire-roster--space
                              ",\"oneShots\":{\"key\":{\"subsectionId\":\"o1\"}}"))
                            :kind)
                 '(:arm :one-shots :value (:key (:subsection-id "o1"))))))

(ert-deftest agent-repl-test-wire-roster-space-decodes-the-merge-queue ()
  "The merge queue's space is its empty arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row-space
                             (agent-repl-test-wire-roster--space ",\"mergeQueue\":{}"))
                            :kind)
                 '(:arm :merge-queue :value nil))))

(ert-deftest agent-repl-test-wire-roster-space-without-a-kind-is-a-breach ()
  "A space states its kind; an unset one is malformed."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space
                  (agent-repl-test-wire-roster--space ""))
                 '("RosterOpenRowSpace" kind "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-space-with-two-kinds-is-a-breach ()
  "A space is of exactly one kind."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space
                  (agent-repl-test-wire-roster--space ",\"mergeQueue\":{},\"oneShots\":{\"key\":{}}"))
                 '("RosterOpenRowSpace" kind "oneof has more than one arm set"))))

(ert-deftest agent-repl-test-wire-roster-space-of-an-unknown-kind-is-refused ()
  "A kind this editor does not hold is refused as an unknown field, never guessed."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space
                  (agent-repl-test-wire-roster--space ",\"folder\":{}"))
                 '("RosterOpenRowSpace" folder "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-space-without-a-name-is-a-breach ()
  "Every space carries its name."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space "{\"mergeQueue\":{}}")
                 '("RosterOpenRowSpace" name "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-space-with-an-empty-name-is-a-breach ()
  "A space's name is never empty."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space "{\"name\":{},\"mergeQueue\":{}}")
                 '("RosterOpenRowSpaceName" text "required string is empty"))))

(ert-deftest agent-repl-test-wire-roster-space-name-refuses-an-unknown-field ()
  "An unknown key on a space's name is refused at the name."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-name "{\"text\":\"doom\",\"icon\":\"x\"}")
                 '("RosterOpenRowSpaceName" icon "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-repository-space-without-a-key-is-a-breach ()
  "A repository's space carries its key."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-repository "{\"divergence\":{\"pending\":{}}}")
                 '("RosterOpenRowSpaceRepository" key "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-repository-space-without-a-divergence-is-a-breach ()
  "A repository's space always carries its divergence, pending until measured."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-repository
                  "{\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/src\"}}}")
                 '("RosterOpenRowSpaceRepository" divergence "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-repository-space-refuses-an-unknown-field ()
  "An unknown key on a repository's space is refused there."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-repository
                  "{\"key\":{\"repository\":{}},\"divergence\":{\"pending\":{}},\"header\":{}}")
                 '("RosterOpenRowSpaceRepository" header "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-subsection-space-without-a-key-is-a-breach ()
  "A subsection's space carries its key."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-subsection "{}")
                 '("RosterOpenRowSpaceSubsection" key "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-one-shots-space-without-a-key-is-a-breach ()
  "The one-shots space carries its key."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-one-shots "{}")
                 '("RosterOpenRowSpaceOneShots" key "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-merge-queue-space-accepts-its-header ()
  "The merge queue's header fields are accepted, and the arm decodes to nil."
  (should-not (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-open-row-space-merge-queue
               "{\"key\":{},\"paused\":{\"hard\":true},\"headWord\":{\"text\":\"testing\"},\"escalation\":{\"release\":{}}}")))

(ert-deftest agent-repl-test-wire-roster-merge-queue-space-refuses-an-unknown-field ()
  "A field the merge queue's header does not declare is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-space-merge-queue "{\"header\":{}}")
                 '("RosterOpenRowSpaceMergeQueue" header "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-detail-accepts-merge-stages ()
  "A head's merge stages ride on its detail panel and are not decoded."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-detail
                  "{\"mergeStages\":[{\"label\":{\"text\":\"tests\"}}]}")
                 '(:branch nil :parent-branch nil :summary nil :commits nil :children nil))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-the-space-it-leads ()
  "A lead's open row carries its space."
  (should (equal (plist-get (plist-get (agent-repl-test-wire-roster--decode
                                        #'agent-repl-wire-decode-roster-open-row
                                        (agent-repl-test-wire-roster--lead
                                         (agent-repl-test-wire-roster--space ",\"mergeQueue\":{}")))
                                       :space)
                            :name)
                 '(:text "doom"))))

(ert-deftest agent-repl-test-wire-roster-open-row-leading-no-space-decodes-none ()
  "An ordinary open row leads no space."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-open-row
                          (agent-repl-test-wire-roster--open-row "\"numbered\":{\"number\":1}"))
                         :space)))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-an-untabbed-tab ()
  "A header whose lead takes no tab decodes onto the untabbed arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row
                             (agent-repl-test-wire-roster--open-row "\"untabbed\":{}"))
                            :tab)
                 '(:tab (:arm :untabbed :value nil)))))

(ert-deftest agent-repl-test-wire-roster-an-untabbed-tab-refuses-a-field ()
  "The untabbed arm is empty: any field on it is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-tab "{\"untabbed\":{\"number\":1}}")
                 '("RosterOpenRowTabUntabbed" number "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-open-row-decodes-an-unnumbered-tab ()
  "A drawn row outside the space the keys are narrowed to decodes onto the unnumbered arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-open-row
                             (agent-repl-test-wire-roster--open-row "\"unnumbered\":{}"))
                            :tab)
                 '(:tab (:arm :unnumbered :value nil)))))

(ert-deftest agent-repl-test-wire-roster-an-unnumbered-tab-refuses-a-field ()
  "The unnumbered arm is empty: any field on it is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-tab "{\"unnumbered\":{\"number\":1}}")
                 '("RosterOpenRowTabUnnumbered" number "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-tab-both-numbered-and-unnumbered-is-refused ()
  "A tab is one arm: numbered and unnumbered at once is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-tab
                  "{\"numbered\":{\"number\":1},\"unnumbered\":{}}")
                 '("RosterOpenRowTab" tab "oneof has more than one arm set"))))

(ert-deftest agent-repl-test-wire-roster-a-tab-on-an-unknown-arm-is-refused ()
  "A tab arm this editor does not hold is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row-tab "{\"pinned\":{}}")
                 '("RosterOpenRowTab" pinned "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-repository-view-decodes-its-spaces ()
  "The repository view's spaces are its repositories' leads, in order."
  (let ((view (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-repository-view
               (format "{\"spaces\":[%s],\"openCount\":{\"workspaces\":1}}"
                       (agent-repl-test-wire-roster--lead
                        (agent-repl-test-wire-roster--space
                         (concat "," agent-repl-test-wire-roster--repository-kind)))))))
    (should (equal (mapcar (lambda (lead) (plist-get (plist-get (plist-get lead :space) :kind) :arm))
                           (plist-get view :spaces))
                   '(:repository)))))

(ert-deftest agent-repl-test-wire-roster-repository-view-refuses-a-top-level-row-leading-no-space ()
  "Every top-level row leads its repository's space; an ordinary one is a breach."
  (let ((breach (agent-repl-test-wire-roster--breach
                 #'agent-repl-wire-decode-roster-repository-view
                 (format "{\"spaces\":[%s],\"openCount\":{}}"
                         (agent-repl-test-wire-roster--lead nil)))))
    (should (equal (list (nth 0 breach) (nth 1 breach)) '("RosterRepositoryView" spaces)))))

(ert-deftest agent-repl-test-wire-roster-repository-view-refuses-a-top-level-subsection ()
  "A subsection's lead stands beneath a repository's, never at the top."
  (let ((breach (agent-repl-test-wire-roster--breach
                 #'agent-repl-wire-decode-roster-repository-view
                 (format "{\"spaces\":[%s],\"openCount\":{}}"
                         (agent-repl-test-wire-roster--lead
                          (agent-repl-test-wire-roster--space
                           ",\"subsection\":{\"key\":{\"subsectionId\":\"s1\"}}"))))))
    (should (equal (list (nth 0 breach) (nth 1 breach)) '("RosterRepositoryView" spaces)))))

(ert-deftest agent-repl-test-wire-roster-repository-view-refuses-the-retired-sections ()
  "The retired `sections' field is refused as unknown."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repository-view
                  "{\"sections\":[],\"openCount\":{}}")
                 '("RosterRepositoryView" sections "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-repo-divergence-decodes-a-count ()
  "A counted divergence carries the branch, its upstream and both counts."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-repo-divergence
                  "{\"counted\":{\"branch\":\"master\",\"upstream\":\"origin/master\",\"ahead\":2,\"behind\":7}}")
                 '(:state (:arm :counted
                           :value (:branch "master" :upstream "origin/master" :ahead 2 :behind 7))))))

(ert-deftest agent-repl-test-wire-roster-repo-divergence-decodes-no-upstream ()
  "A branch tracking nothing decodes its branch under `:no-upstream'."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-repo-divergence
                  "{\"noUpstream\":{\"branch\":\"main\"}}")
                 '(:state (:arm :no-upstream :value (:branch "main"))))))

(ert-deftest agent-repl-test-wire-roster-repo-divergence-decodes-a-failure ()
  "A failed measurement decodes its reason."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-repo-divergence
                  "{\"failed\":{\"reason\":\"fetching origin failed\"}}")
                 '(:state (:arm :failed :value (:reason "fetching origin failed"))))))

(ert-deftest agent-repl-test-wire-roster-repo-divergence-unset-is-a-breach ()
  "The measurement's arm is never unset."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repo-divergence "{}")
                 '("RosterRepoDivergence" state "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-repo-divergence-refuses-an-unknown-field ()
  "An unknown key on a divergence is refused at the divergence."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repo-divergence
                  "{\"pending\":{},\"stale\":true}")
                 '("RosterRepoDivergence" stale "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-section-header-without-a-label-is-a-breach ()
  "A header always has one author for its heading text."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-section-header "{}")
                 '("RosterSectionHeader" label "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-has-no-key ()
  "The recently-merged section's fold identity is fixed; it carries no key."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merged-section
                  (concat "{\"header\":{\"label\":{\"text\":\"Recently Merged\"},\"count\":{\"workspaces\":3}},"
                          "\"groups\":[],\"mergedRevision\":{\"revision\":\"7\"},\"collapsed\":{}}"))
                 '(:header (:label (:text "Recently Merged") :count (:workspaces 3)) :groups nil
                   :merged-revision (:revision 7)
                   :key-targets nil
                   :fold (:arm :collapsed :value nil)))))

(ert-deftest agent-repl-test-wire-roster-merged-section-header-decodes-its-count ()
  "The Recently Merged header counts every merged workspace: its rows are paged."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merged-section-header
                  "{\"label\":{\"text\":\"Recently Merged\"},\"count\":{\"workspaces\":657}}")
                 '(:label (:text "Recently Merged") :count (:workspaces 657)))))

(ert-deftest agent-repl-test-wire-roster-merged-section-header-without-a-count-is-a-breach ()
  "The Recently Merged header's count is always set."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section-header
                  "{\"label\":{\"text\":\"Recently Merged\"}}")
                 '("RosterSectionHeader" count "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-without-its-merged-revision-is-a-breach ()
  "The merged set's token is always set: a page agrees with the summary by it."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  (concat "{\"header\":{\"label\":{},\"count\":{}},"
                          "\"groups\":[],\"collapsed\":{}}"))
                 '("RosterMergedSection" mergedRevision "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-merged-revision-decodes-its-revision ()
  "A merged set's token decodes from protojson's decimal string."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merged-revision "{\"revision\":\"42\"}")
                 '(:revision 42))))

(ert-deftest agent-repl-test-wire-roster-merged-revision-refuses-an-unknown-field ()
  "A merged set's token carries its revision and nothing else."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-revision
                  "{\"revision\":\"42\",\"at\":1}")
                 '("RosterMergedRevision" at "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-refuses-a-key ()
  "A key on the merged section is an unknown field, refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  (concat "{\"key\":{},\"header\":{\"label\":{\"text\":\"m\"}},"
                          "\"groups\":[]}"))
                 '("RosterMergedSection" key "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-label-refuses-an-unknown-field ()
  "An unknown key on a label is refused at the label."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-label "{\"text\":\"a\",\"icon\":\"x\"}")
                 '("RosterLabel" icon "unknown field"))))

;;;; ---- The roster ----

(defconst agent-repl-test-wire-roster--roster-json
  (concat "{\"repository\":{\"spaces\":[{"
          "\"row\":{\"workspace\":{\"workspace\":{\"id\":\"lead-1\",\"dir\":\"/src\"}}},"
          "\"tab\":{\"untabbed\":{}},\"foldCover\":{\"uncovered\":{}},"
          "\"space\":{\"name\":{\"text\":\"doom\"},\"repository\":{"
          "\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/src\"}},\"divergence\":{\"pending\":{}}}}}],"
          "\"openCount\":{\"workspaces\":2}},"
          "\"open\":{\"label\":{\"text\":\"Open\"},\"collapsed\":{}},"
          "\"backlog\":{\"header\":{\"label\":{\"text\":\"Backlog\"},\"count\":{\"workspaces\":0}},"
          "\"backlogRows\":{\"rows\":[]},\"expanded\":{}},"
          "\"appSwitcher\":{\"title\":{\"text\":\"Workspaces\"},\"shown\":{\"workspaces\":{}},\"options\":[]},\"sectionMenu\":{\"shown\":{\"open\":{}},\"options\":[]},\"threads\":{\"newThread\":{\"label\":\"New thread\"},\"rows\":[]},"
          "\"current\":{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"}}}")
  "A whole workspaces stream: the repositories' spaces, the open and backlogs, and current.")

(ert-deftest agent-repl-test-wire-roster-decodes-the-whole-roster ()
  "The workspaces tree decodes as one picture."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-workspace-roster
                  agent-repl-test-wire-roster--roster-json)
                 '(:repository (:spaces ((:row (:workspace (:workspace (:id "lead-1" :dir "/src")))
                                          :tab (:tab (:arm :untabbed :value nil))
                                          :children nil
                                          :repository-blocks nil
                                          :children-fold nil
                                          :fold-cover (:cover (:arm :uncovered :value nil))
                                          :recency-gutter nil
                                          :fold-hides nil
                                          :space (:name (:text "doom")
                                                  :kind (:arm :repository
                                                         :value (:key (:repository (:id "r1" :dir "/src"))
                                                                 :divergence (:state (:arm :pending :value nil)))))))
                               :open-count (:workspaces 2 :unfolded 0))
                   :open (:label (:text "Open") :fold (:arm :collapsed :value nil))
                   :backlog (:header (:label (:text "Backlog") :count (:workspaces 0))
                            :backlog-rows (:rows nil)
                            :fold (:arm :expanded :value nil))
                   :current (:workspace (:id "ws-1" :dir "/w/1")
                             :selection-id "" :switch-started-at-ms nil
                             :departure-landing nil)
                   :version nil
                   :app-switcher (:title "Workspaces" :shown :workspaces :options nil)
                   :section-menu (:shown :open :options nil)
                   :threads (:new-thread "New thread" :rows nil)
                   :cold-gates nil))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-current-selections-stamp ()
  "The current workspace's select id and switch instant decode beside its ref."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-current-workspace
                  "{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"},\"selectionId\":\"sel-1\",\"switchStartedAtMs\":\"1700000000123\"}")
                 '(:workspace (:id "ws-1" :dir "/w/1")
                   :selection-id "sel-1" :switch-started-at-ms 1700000000123
                   :departure-landing nil))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-current-selections-departure-landing ()
  "The current workspace's departure landing decodes to its ref."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-current-workspace
                             "{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"},\"departureLanding\":{\"id\":\"ws-2\",\"dir\":\"/w/2\"}}")
                            :departure-landing)
                 '(:id "ws-2" :dir "/w/2"))))

(defun agent-repl-test-wire-roster--with-cold-gates (gates)
  "The whole roster JSON carrying GATES, a JSON array's text, as its cold gates."
  (concat (substring agent-repl-test-wire-roster--roster-json 0 -1)
          ",\"coldGates\":" gates "}"))

(ert-deftest agent-repl-test-wire-roster-decodes-the-cold-gates ()
  "Each cold gate decodes to its workspace and row; the card is the webhost's."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-workspace-roster
                             (agent-repl-test-wire-roster--with-cold-gates
                              "[{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"},\"row\":{\"value\":\"cold-gate:ws-1\"},\"gate\":{\"standing\":{}}}]"))
                            :cold-gates)
                 '((:workspace (:id "ws-1" :dir "/w/1") :row (:value "cold-gate:ws-1"))))))

(ert-deftest agent-repl-test-wire-roster-a-cold-gate-without-its-card-is-a-breach ()
  "A cold gate carries its card; one without is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (agent-repl-test-wire-roster--with-cold-gates
                   "[{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"},\"row\":{\"value\":\"cold-gate:ws-1\"}}]"))
                 '("RosterColdGate" gate "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-cold-gate-whose-card-is-no-message-is-a-breach ()
  "A cold gate's card is a message; anything else is a breach."
  (should (equal (car (agent-repl-test-wire-roster--breach
                       #'agent-repl-wire-decode-workspace-roster
                       (agent-repl-test-wire-roster--with-cold-gates
                        "[{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"},\"row\":{\"value\":\"cold-gate:ws-1\"},\"gate\":7}]")))
                 "RosterColdGate.gate")))

(ert-deftest agent-repl-test-wire-roster-a-cold-gate-refuses-an-unknown-field ()
  "A cold gate carries its workspace, row and card, and nothing else."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (agent-repl-test-wire-roster--with-cold-gates
                   "[{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/1\"},\"row\":{\"value\":\"cold-gate:ws-1\"},\"gate\":{},\"tint\":1}]"))
                 '("RosterColdGate" tint "unknown field"))))

(defun agent-repl-test-wire-roster--with-member (member)
  "The whole workspaces stream JSON carrying MEMBER, a JSON member's text."
  (concat (substring agent-repl-test-wire-roster--roster-json 0 -1) "," member "}"))

(ert-deftest agent-repl-test-wire-roster-refuses-the-retired-revision ()
  "Tag 11 is retired: the revision orders the push (`RosterPush.revision')."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (agent-repl-test-wire-roster--with-member "\"revision\":\"9\""))
                 '("WorkspaceRoster" revision "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-refuses-the-retired-closed-list ()
  "Tag 14 is retired: the closed rows are a stream of their own."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (agent-repl-test-wire-roster--with-member "\"closed\":{\"rows\":[]}"))
                 '("WorkspaceRoster" closed "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-refuses-the-retired-recently-merged ()
  "Tag 3 is retired: the Recently Merged summary is a stream of its own."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (agent-repl-test-wire-roster--with-member "\"recentlyMerged\":{}"))
                 '("WorkspaceRoster" recentlyMerged "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-refuses-the-retired-merge-queue ()
  "Tag 19 is retired: the merge queue is a stream of its own."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (agent-repl-test-wire-roster--with-member "\"mergeQueue\":{}"))
                 '("WorkspaceRoster" mergeQueue "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-version ()
  "The roster's version decodes to its text."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-workspace-roster
                             (concat (substring agent-repl-test-wire-roster--roster-json 0 -1)
                                     ",\"version\":{\"text\":\"0.129.0\"}}"))
                            :version)
                 '(:text "0.129.0"))))

(ert-deftest agent-repl-test-wire-roster-a-version-refuses-an-unknown-field ()
  "The version carries its text and nothing else."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (concat (substring agent-repl-test-wire-roster--roster-json 0 -1)
                          ",\"version\":{\"text\":\"0.129.0\",\"build\":\"x\"}}"))
                 '("RosterVersion" build "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-roster-refuses-a-tab-bar ()
  "There is no tab bar message: the Open section's rows are the tab bar."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (concat (substring agent-repl-test-wire-roster--roster-json 0 -1) ",\"tabBar\":{}}"))
                 '("WorkspaceRoster" tabBar "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-absent-current-is-nil ()
  "UNSET current means there is no selected workspace."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-workspace-roster
                             (concat "{\"repository\":{\"spaces\":[],\"openCount\":{}},"
                                     "\"open\":{\"label\":{},\"expanded\":{}},"
                                     "\"backlog\":{\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{},\"expanded\":{}},"
                                     "\"appSwitcher\":{\"title\":{\"text\":\"Workspaces\"},\"shown\":{\"workspaces\":{}},\"options\":[]},\"sectionMenu\":{\"shown\":{\"open\":{}},\"options\":[]},\"threads\":{\"newThread\":{\"label\":\"New thread\"},\"rows\":[]}}"))
                            :current)
                 nil)))

(ert-deftest agent-repl-test-wire-roster-without-the-repository-view-is-a-breach ()
  "BOTH groupings arrive fully resolved; an absent one is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (concat "{\"open\":{\"label\":{},\"expanded\":{}},"
                          "\"backlog\":{\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{},\"expanded\":{}},"
                          "\"appSwitcher\":{\"title\":{\"text\":\"Workspaces\"},\"shown\":{\"workspaces\":{}},\"options\":[]},\"sectionMenu\":{\"shown\":{\"open\":{}},\"options\":[]},\"threads\":{\"newThread\":{\"label\":\"New thread\"},\"rows\":[]}}"))
                 '("WorkspaceRoster" repository "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-without-the-backlog-is-a-breach ()
  "The backlog is on every roster, empty when nothing is backlogged."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (concat "{\"repository\":{\"spaces\":[],\"openCount\":{}},\"open\":{\"label\":{},\"expanded\":{}},"
                          "\"appSwitcher\":{\"title\":{\"text\":\"Workspaces\"},\"shown\":{\"workspaces\":{}},\"options\":[]},\"sectionMenu\":{\"shown\":{\"open\":{}},\"options\":[]},\"threads\":{\"newThread\":{\"label\":\"New thread\"},\"rows\":[]}}"))
                 '("WorkspaceRoster" backlog "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-decodes-a-collapsed-backlog ()
  "The backlog decodes its header, rows and fold."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-backlog-section
                  (concat "{\"header\":{\"label\":{\"text\":\"Backlog\"},\"count\":{\"workspaces\":1}},"
                          "\"backlogRows\":{\"rows\":[]},\"collapsed\":{}}"))
                 '(:header (:label (:text "Backlog") :count (:workspaces 1))
                   :backlog-rows (:rows nil)
                   :fold (:arm :collapsed :value nil)))))

(ert-deftest agent-repl-test-wire-roster-a-backlog-without-a-fold-is-a-breach ()
  "The backlog's fold is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-backlog-section
                  "{\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{}}")
                 '("RosterBacklogSection" fold "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-a-backlog-refuses-a-key ()
  "The backlog has no key of its own; one is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-backlog-section
                  "{\"key\":{},\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{},\"expanded\":{}}")
                 '("RosterBacklogSection" key "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-refuses-an-unknown-field ()
  "An unknown key on the roster is refused at the roster."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (concat "{\"repository\":{\"spaces\":[],\"openCount\":{}},\"open\":{\"label\":{},\"expanded\":{}},"
                          "\"backlog\":{\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{},\"expanded\":{}},"
                          "\"appSwitcher\":{\"title\":{\"text\":\"Workspaces\"},\"shown\":{\"workspaces\":{}},\"options\":[]},\"sectionMenu\":{\"shown\":{\"open\":{}},\"options\":[]},\"threads\":{\"newThread\":{\"label\":\"New thread\"},\"rows\":[]},"
                          "\"hibernating\":{}}"))
                 '("WorkspaceRoster" hibernating "unknown field"))))

;;;; ---- The view state: folds and the grouping shown ----

(defconst agent-repl-test-wire-roster--backlog-json
  "\"backlog\":{\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{},\"expanded\":{}}"
  "An empty backlog, expanded, as a JSON member.")

(ert-deftest agent-repl-test-wire-roster-decodes-the-merged-band-fold ()
  "The merged band's fold is the daemon's view state, decoded as its arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merged-section
                             "{\"header\":{\"label\":{},\"count\":{}},\"groups\":[],\"mergedRevision\":{},\"expanded\":{}}")
                            :fold)
                 '(:arm :expanded :value nil))))

(ert-deftest agent-repl-test-wire-roster-a-merged-band-without-a-fold-is-a-breach ()
  "The merged band's fold is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  "{\"header\":{\"label\":{},\"count\":{}},\"groups\":[],\"mergedRevision\":{}}")
                 '("RosterMergedSection" fold "oneof is unset"))))

;;;; ---- The Recently Merged band's repository groups ----

(defconst agent-repl-test-wire-roster--merged-group-json
  (concat "{\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/r1\"}},"
          "\"header\":{\"label\":{\"text\":\"alpha\"}},"
          "\"summary\":{\"count\":{\"merges\":3},\"latest\":{\"mergedAtMs\":\"900\"}}%s}")
  "A `RosterMergedRepoGroup', with a %s hole for further members.")

(ert-deftest agent-repl-test-wire-roster-decodes-a-merged-group ()
  "A group carries its repository key, its label header and its summary."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merged-repo-group
                  (format agent-repl-test-wire-roster--merged-group-json ""))
                 '(:key (:repository (:id "r1" :dir "/r1"))
                   :header (:label (:text "alpha"))
                   :summary (:count (:merges 3) :latest (:merged-at-ms 900) :recent nil)))))

(ert-deftest agent-repl-test-wire-roster-a-merged-group-refuses-the-retired-merged-rows ()
  "Tag 6 is retired: a merged workspace is in no stream, so a group carries no rows."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group
                  (format agent-repl-test-wire-roster--merged-group-json ",\"mergedRows\":{\"rows\":[]}"))
                 '("RosterMergedRepoGroup" mergedRows "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-group-without-its-summary-is-a-breach ()
  "A group's summary is always set."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group
                  "{\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/r1\"}},\"header\":{\"label\":{\"text\":\"alpha\"}}}")
                 '("RosterMergedRepoGroup" summary "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-summary-decodes-its-recent-merges-in-order ()
  "The last day's merges decode most recent first, each with its commits."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merged-repo-group-summary
                             (concat "{\"count\":{\"merges\":2},\"latest\":{\"mergedAtMs\":\"900\"},"
                                     "\"recent\":[{\"mergedAtMs\":\"900\",\"commits\":4},"
                                     "{\"mergedAtMs\":\"800\",\"commits\":0}]}"))
                            :recent)
                 '((:merged-at-ms 900 :commits 4) (:merged-at-ms 800 :commits 0)))))

(ert-deftest agent-repl-test-wire-roster-an-uncounted-recent-merge-decodes-no-commits ()
  "A merge the daemon has no count for decodes nil commits, never zero."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merged-repo-group-recent-merge
                  "{\"mergedAtMs\":\"900\"}")
                 '(:merged-at-ms 900 :commits nil))))

(ert-deftest agent-repl-test-wire-roster-a-merged-summary-without-its-count-is-a-breach ()
  "A summary's count is always set."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group-summary
                  "{\"latest\":{\"mergedAtMs\":\"900\"}}")
                 '("RosterMergedRepoGroupSummary" count "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-summary-without-its-latest-is-a-breach ()
  "A summary's latest merge is always set."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group-summary
                  "{\"count\":{\"merges\":1}}")
                 '("RosterMergedRepoGroupSummary" latest "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-summary-refuses-an-unknown-field ()
  "A summary carries its count, latest and recent merges, and nothing else."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group-summary
                  "{\"count\":{\"merges\":1},\"latest\":{\"mergedAtMs\":\"9\"},\"today\":1}")
                 '("RosterMergedRepoGroupSummary" today "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-group-refuses-the-retired-queued-arm ()
  "Tag 7, the group's queue, is retired to the Merge Queue section: it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group
                  (format agent-repl-test-wire-roster--merged-group-json ",\"queued\":{\"queue\":{}}"))
                 '("RosterMergedRepoGroup" queued "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-group-refuses-the-retired-idle-arm ()
  "Tag 8, the idle arm, is retired with the queue: it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group
                  (format agent-repl-test-wire-roster--merged-group-json ",\"idle\":{}"))
                 '("RosterMergedRepoGroup" idle "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merged-group-header-refuses-a-fold ()
  "A group's header has no fold of its own: a fold on it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-repo-group-header
                  "{\"label\":{\"text\":\"alpha\"},\"collapsed\":{}}")
                 '("RosterMergedRepoGroupHeader" collapsed "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-decodes-its-groups-in-order ()
  "The band's groups decode in wire order, each through the group decoder."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merged-section
                  (concat "{\"header\":{\"label\":{},\"count\":{}},\"mergedRevision\":{},\"groups\":["
                          (format agent-repl-test-wire-roster--merged-group-json "") ","
                          (replace-regexp-in-string
                           "alpha" "beta"
                           (format agent-repl-test-wire-roster--merged-group-json ""))
                          "],\"expanded\":{}}"))))
    (should (equal (mapcar (lambda (g) (plist-get (plist-get (plist-get g :header) :label) :text))
                           (plist-get decoded :groups))
                   '("alpha" "beta")))))

;;;; ---- The Merge Queue section ----

(ert-deftest agent-repl-test-wire-roster-merge-queue-section-without-its-fold-is-a-breach ()
  "The Merge Queue section's fold is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-section
                  "{\"header\":{\"label\":{}},\"groups\":[]}")
                 '("RosterMergeQueueSection" fold "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-merge-queue-section-header-refuses-a-count ()
  "The Merge Queue section's header counts nothing; a count on it is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-section
                  "{\"header\":{\"label\":{},\"count\":{\"workspaces\":1}},\"groups\":[],\"expanded\":{}}")
                 '("RosterSectionHeader" count "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-group-without-its-queue-is-a-breach ()
  "A Merge Queue group always carries its queue."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-repo-group
                  "{\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/r1\"}},\"header\":{\"label\":{\"text\":\"alpha\"}}}")
                 '("RosterMergeQueueRepoGroup" queue "required message field is absent"))))

;;;; ---- The push: the roster's four streams ----

(defconst agent-repl-test-wire-roster--merge-queue-json
  "{\"header\":{\"label\":{\"text\":\"Merge Queue\"}},\"groups\":[],\"expanded\":{}}"
  "An empty merge queue stream's snapshot.")

(defconst agent-repl-test-wire-roster--recently-merged-json
  (concat "{\"header\":{\"label\":{\"text\":\"Recently Merged\"},\"count\":{\"workspaces\":0}},"
          "\"groups\":[],\"mergedRevision\":{\"revision\":\"3\"},\"collapsed\":{}}")
  "An empty Recently Merged stream's snapshot, its merged set at revision 3.")

(defconst agent-repl-test-wire-roster--closed-json
  (concat "{\"rows\":[{\"row\":" (agent-repl-test-wire-roster--row "\"ready\":{}") "}]}")
  "A closed stream's snapshot holding one row.")

(defun agent-repl-test-wire-roster--push (&rest absent)
  "Return a whole `RosterPush' JSON at revision 12 carrying every stream but ABSENT.
ABSENT are wire keys: `workspaces', `mergeQueue', `recentlyMerged', `closed'.
The push is the subscription's whole roster: its basis is `whole' and it
carries no row, since its tree lists none."
  (concat "{\"revision\":\"12\",\"whole\":{}"
          (mapconcat
           (lambda (member)
             (if (memq (car member) absent) ""
               (format ",\"%s\":%s" (car member) (cdr member))))
           (list (cons 'workspaces agent-repl-test-wire-roster--roster-json)
                 (cons 'mergeQueue agent-repl-test-wire-roster--merge-queue-json)
                 (cons 'recentlyMerged agent-repl-test-wire-roster--recently-merged-json)
                 (cons 'closed agent-repl-test-wire-roster--closed-json))
           "")
          "}"))

(ert-deftest agent-repl-test-wire-roster-a-push-decodes-every-stream ()
  "A push carrying every stream decodes each through its own snapshot decoder."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-push
                  (agent-repl-test-wire-roster--push))
                 (list :revision 12
                       :workspaces (agent-repl-test-wire-roster--decode
                                    #'agent-repl-wire-decode-workspace-roster
                                    agent-repl-test-wire-roster--roster-json)
                       :merge-queue (agent-repl-test-wire-roster--decode
                                     #'agent-repl-wire-decode-roster-merge-queue-section
                                     agent-repl-test-wire-roster--merge-queue-json)
                       :recently-merged (agent-repl-test-wire-roster--decode
                                         #'agent-repl-wire-decode-roster-merged-section
                                         agent-repl-test-wire-roster--recently-merged-json)
                       :closed (agent-repl-test-wire-roster--decode
                                #'agent-repl-wire-decode-roster-closed-rows
                                agent-repl-test-wire-roster--closed-json)
                       :basis '(:arm :whole :value nil)
                       :rows nil))))

(ert-deftest agent-repl-test-wire-roster-a-push-decodes-a-change-and-its-rows ()
  "A change names its base revision, and its rows decode as whole rows in order."
  (let ((push (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-push
               (format "{\"revision\":\"13\",\"change\":{\"baseRevision\":\"12\"},\"rows\":[%s,%s]}"
                       (agent-repl-test-wire-roster--row "\"ready\":{}")
                       (agent-repl-test-wire-roster--row "\"done\":{}")))))
    (should (equal (list (plist-get push :basis)
                         (mapcar #'agent-repl-roster-row-status (plist-get push :rows))
                         (plist-get push :workspaces))
                   '((:arm :change :value (:base-revision 12)) (:ready :done) nil)))))

(ert-deftest agent-repl-test-wire-roster-a-push-with-no-basis-is-a-breach ()
  "Whole or change is stated by every push: an unset basis is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-push "{\"revision\":\"5\"}")
                 '("RosterPush" basis "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-a-push-with-both-bases-is-a-breach ()
  "A push is whole or a change, never both."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-push
                  "{\"revision\":\"5\",\"whole\":{},\"change\":{\"baseRevision\":\"4\"}}")
                 '("RosterPush" basis "oneof has more than one arm set"))))

(ert-deftest agent-repl-test-wire-roster-a-change-without-a-base-revision-names-revision-zero ()
  "protojson omits a zero uint64, so an absent base revision is revision 0."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-push
                             "{\"revision\":\"5\",\"change\":{}}")
                            :basis)
                 '(:arm :change :value (:base-revision 0)))))

(ert-deftest agent-repl-test-wire-roster-a-tree-row-with-content-is-a-breach ()
  "A row inside the workspaces tree carries its identity alone."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-row
                  (format "{\"row\":%s,\"tab\":{\"folded\":{}},\"foldCover\":{\"uncovered\":{}}}"
                          (agent-repl-test-wire-roster--row "\"ready\":{}")))
                 '("RosterRow" name "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-change-row-without-content-is-a-breach ()
  "A row in a push's `rows' is a whole row: an identity alone is a breach."
  (should (car (agent-repl-test-wire-roster--breach
                #'agent-repl-wire-decode-roster-push
                (format "{\"revision\":\"5\",\"change\":{\"baseRevision\":\"4\"},\"rows\":[%s]}"
                        agent-repl-test-wire-roster--identity-row)))))

(defun agent-repl-test-wire-roster--absent-stream (wire key)
  "Decode a push without stream WIRE and answer its KEY and revision.
The answer is `(PRESENT-KEYS VALUE REVISION)': the stream keys still
carried, KEY's decoded value, and the push revision."
  (let ((push (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-push
               (agent-repl-test-wire-roster--push wire))))
    (list (seq-filter (lambda (k) (plist-get push k))
                      '(:workspaces :merge-queue :recently-merged :closed))
          (plist-get push key)
          (plist-get push :revision))))

(ert-deftest agent-repl-test-wire-roster-a-push-without-workspaces-decodes-it-unset ()
  "An absent workspaces stream decodes nil (unchanged), the others carried."
  (should (equal (agent-repl-test-wire-roster--absent-stream 'workspaces :workspaces)
                 '((:merge-queue :recently-merged :closed) nil 12))))

(ert-deftest agent-repl-test-wire-roster-a-push-without-the-merge-queue-decodes-it-unset ()
  "An absent merge queue stream decodes nil (unchanged), the others carried."
  (should (equal (agent-repl-test-wire-roster--absent-stream 'mergeQueue :merge-queue)
                 '((:workspaces :recently-merged :closed) nil 12))))

(ert-deftest agent-repl-test-wire-roster-a-push-without-recently-merged-decodes-it-unset ()
  "An absent Recently Merged stream decodes nil (unchanged), the others carried."
  (should (equal (agent-repl-test-wire-roster--absent-stream 'recentlyMerged :recently-merged)
                 '((:workspaces :merge-queue :closed) nil 12))))

(ert-deftest agent-repl-test-wire-roster-a-push-without-the-closed-stream-decodes-it-unset ()
  "An absent closed stream decodes nil (unchanged), the others carried."
  (should (equal (agent-repl-test-wire-roster--absent-stream 'closed :closed)
                 '((:workspaces :merge-queue :recently-merged) nil 12))))

(ert-deftest agent-repl-test-wire-roster-a-push-of-no-stream-decodes-its-revision-alone ()
  "A push may carry no stream: every one is unchanged, the revision stands."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-push
                  "{\"revision\":\"5\",\"change\":{\"baseRevision\":\"4\"}}")
                 '(:revision 5 :workspaces nil :merge-queue nil :recently-merged nil :closed nil
                   :basis (:arm :change :value (:base-revision 4)) :rows nil))))

(ert-deftest agent-repl-test-wire-roster-a-push-refuses-an-unknown-field ()
  "A push carries its revision and its four streams, and nothing else."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-push "{\"revision\":\"5\",\"threads\":{}}")
                 '("RosterPush" threads "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-push-with-a-malformed-stream-is-a-breach ()
  "A carried stream is decoded whole: a breach inside it refuses the push."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-push
                  "{\"revision\":\"5\",\"whole\":{},\"closed\":{\"rows\":[],\"extra\":1}}")
                 '("RosterClosedRows" extra "unknown field"))))

;;;; ---- The rpc ----

(ert-deftest agent-repl-test-wire-roster-request-is-empty ()
  "The roster is global, so the request has nothing to address."
  (should (equal (agent-repl-test-wire-roster--quiet
                   (json-serialize
                    (agent-repl-wire-encode-watch-workspace-roster-request nil)))
                 "{}")))

(ert-deftest agent-repl-test-wire-roster-response-wraps-the-streams ()
  "The streams arm wraps `frontend.v1.RosterPush' itself."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-watch-workspace-roster-response
                  (format "{\"streams\":%s}" (agent-repl-test-wire-roster--push)))
                 (list :arm :streams
                       :value (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-push
                               (agent-repl-test-wire-roster--push))))))

(ert-deftest agent-repl-test-wire-roster-response-refuses-the-retired-roster-arm ()
  "Tag 1, the whole roster re-pushed, is retired: it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-watch-workspace-roster-response
                  (format "{\"roster\":%s}" agent-repl-test-wire-roster--roster-json))
                 '("WatchWorkspaceRosterResponse" roster "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-response-ending-decodes-to-its-arm ()
  "The planned ending decodes to the `:ending' arm, carrying nothing."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-watch-workspace-roster-response
                  "{\"ending\":{}}")
                 '(:arm :ending :value nil))))

(ert-deftest agent-repl-test-wire-roster-response-push-arms-pinned ()
  "The response's push arms are exactly what the frozen schema declares."
  (should (equal (sort (agent-repl-test--generated-oneof-arms
                        "agentrepl/v1/endpoint_watch_workspace_roster.pb.go"
                        "WatchWorkspaceRosterResponse")
                       #'string<)
                 (sort (list "streams" "ending") #'string<))))

(ert-deftest agent-repl-test-wire-roster-response-without-an-arm-is-a-breach ()
  "A roster push carrying neither arm is a breach, not an empty sidebar."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-watch-workspace-roster-response "{}")
                 '("WatchWorkspaceRosterResponse" push "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-response-refuses-an-unknown-field ()
  "An unknown key on the response is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-watch-workspace-roster-response
                  "{\"epoch\":1}")
                 '("WatchWorkspaceRosterResponse" epoch "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-row-with-an-undeclared-status-arm-is-a-wire-error ()
  "A status arm the schema does not declare is refused loudly, never defaulted to a dot."
  ;; Arrange / Act.
  (let ((breach (agent-repl-test-wire-roster--breach
                 #'agent-repl-wire-decode-roster-row
                 "{\"workspace\":null,\"quantumFlux\":null}")))
    ;; Assert.
    (should (equal (cdr (cdr breach)) '("unknown field")))
    (should (eq (car (cdr breach)) 'quantumFlux))))

(ert-deftest agent-repl-test-wire-roster-the-refusal-of-an-undeclared-arm-names-the-message ()
  "The refusal names the message the undeclared arm arrived on."
  ;; Arrange / Act.
  (let ((breach (agent-repl-test-wire-roster--breach
                 #'agent-repl-wire-decode-roster-row
                 "{\"workspace\":null,\"quantumFlux\":null}")))
    ;; Assert.
    (should (equal (car breach) "RosterRow"))))

;;;; ---- Oneof-only messages share one decoder ----

(defun agent-repl-test-wire-roster--oneof-message-callers (decoders)
  "Return the message names DECODERS hand `agent-repl-wire--decode-oneof-message'.
Each decoder is run on a message carrying an unknown key, which the
shared helper refuses, so no valid sample is needed."
  (let ((seen nil)
        (helper (symbol-function 'agent-repl-wire--decode-oneof-message)))
    (cl-letf (((symbol-function 'agent-repl-wire--decode-oneof-message)
               (lambda (name &rest args) (push name seen) (apply helper name args))))
      (dolist (decoder decoders)
        (agent-repl-test-wire-roster--breach decoder "{\"extra\":1}")))
    (nreverse seen)))

(ert-deftest agent-repl-test-wire-roster-every-oneof-only-message-decodes-through-the-shared-helper ()
  "Each roster message whose only fields are a oneof\'s arms reads ONE table
for its keys and its decode, through the shared helper."
  (should (equal (agent-repl-test-wire-roster--oneof-message-callers
                  '(agent-repl-wire-decode-roster-row-visibility
                    agent-repl-wire-decode-roster-row-click
                    agent-repl-wire-decode-roster-row-availability
                    agent-repl-wire-decode-roster-thread-outline-breadcrumb
                    agent-repl-wire-decode-roster-thread-outline-place))
                 '("RosterRowVisibility" "RosterRowClick" "RosterRowAvailability"
                   "RosterThreadOutlineBreadcrumb" "RosterThreadOutlinePlace"))))

(provide 'test-wire-roster)



;;;; ---- RosterRow.click ----

(ert-deftest agent-repl-test-wire-roster-click-decodes-select ()
  "The click of an open workspace's row selects it."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-click "{\"select\":{}}")
                 '(:arm :select :value t))))

(ert-deftest agent-repl-test-wire-roster-click-decodes-show ()
  "The click of a backlogged workspace's row shows it again."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-click "{\"show\":{}}")
                 '(:arm :show :value t))))

(ert-deftest agent-repl-test-wire-roster-click-decodes-a-reopen-with-nothing-to-revert ()
  "The click of a workspace closed without merging reopens it."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-click "{\"reopen\":{}}")
                 '(:arm :reopen :value (:revert nil)))))

(ert-deftest agent-repl-test-wire-roster-click-decodes-a-reopen-offering-the-revert ()
  "The click of a merged workspace's row may reopen it to revert its merge."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-click "{\"reopen\":{\"revert\":{}}}")
                 '(:arm :reopen :value (:revert t)))))

(ert-deftest agent-repl-test-wire-roster-click-unset-is-a-breach ()
  "An unset click oneof is a contract breach, never a default."
  (should (agent-repl-test-wire-roster--breach
           #'agent-repl-wire-decode-roster-row-click "{}")))

(ert-deftest agent-repl-test-wire-roster-click-of-an-unknown-arm-is-a-breach ()
  "A click arm this build does not know is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-click "{\"teleport\":{}}")
                 '("RosterRowClick" teleport "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-row-without-a-click-is-a-breach ()
  "Every row states what a click on it does."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},"
                          "\"name\":{\"text\":\"n\"},\"ready\":{},\"availability\":{\"available\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},\"current\":{},"
                          "\"when\":{\"noTurnRunning\":{}},\"detail\":{},\"closed\":{}}"))
                 '("RosterRow" click "required message field is absent"))))

;;;; ---- RosterRow.availability ----

(ert-deftest agent-repl-test-wire-roster-availability-decodes-pending ()
  "The daemon is still bringing the session up."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-availability "{\"pending\":{}}")
                 '(:arm :pending :value nil))))

(ert-deftest agent-repl-test-wire-roster-availability-decodes-available ()
  "The shim link has connected."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-availability "{\"available\":{}}")
                 '(:arm :available :value nil))))

(ert-deftest agent-repl-test-wire-roster-availability-decodes-unavailable ()
  "The bring-up ended without a session."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-row-availability "{\"unavailable\":{}}")
                 '(:arm :unavailable :value nil))))

(ert-deftest agent-repl-test-wire-roster-availability-unset-is-a-breach ()
  "An unset availability oneof is a contract breach, never a default."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row-availability "{}")
                 '("RosterRowAvailability" availability "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-row-without-availability-is-a-breach ()
  "Every row states whether its workspace may be opened yet."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-row
                  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w\"}},"
                          "\"name\":{\"text\":\"n\"},\"ready\":{},\"current\":{},"
                          "\"when\":{\"noTurnRunning\":{}},\"detail\":{},\"closed\":{},\"lastUpdated\":{\"atMs\":\"1\"},\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}},\"click\":{\"select\":{}}}"))
                 '("RosterRow" availability "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-section-header-decodes-its-count ()
  "A section header carries how many workspaces the section holds."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-section-header
                  "{\"label\":{\"text\":\"doom\"},\"count\":{\"workspaces\":14}}")
                 '(:label (:text "doom") :count (:workspaces 14)))))

(ert-deftest agent-repl-test-wire-roster-section-header-without-a-count-is-a-breach ()
  "The count is always set, so its absence is a contract breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-section-header
                  "{\"label\":{\"text\":\"doom\"}}")
                 '("RosterSectionHeader" count "required message field is absent"))))

;;;; ---- The repository view ----

(ert-deftest agent-repl-test-wire-roster-repository-view-decodes-its-open-count ()
  "The repository view carries the open section's count beside its spaces."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-repository-view
                  "{\"spaces\":[],\"openCount\":{\"workspaces\":2}}")
                 '(:spaces nil :open-count (:workspaces 2 :unfolded 0)))))

(ert-deftest agent-repl-test-wire-roster-repository-view-refuses-an-unknown-field ()
  "An unknown key on the repository view is refused under its name."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repository-view
                  "{\"spaces\":[],\"openCount\":{},\"extra\":{}}")
                 '("RosterRepositoryView" extra "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-repository-view-without-its-open-count-is-a-breach ()
  "The repository view carries the open section's count."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repository-view "{\"spaces\":[]}")
                 '("RosterRepositoryView" openCount "required message field is absent"))))

;;;; ---- The open-workspaces section ----

(ert-deftest agent-repl-test-wire-roster-without-the-open-section-is-a-breach ()
  "The open section is on every roster."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (replace-regexp-in-string
                   "\"open\":{\"label\":{\"text\":\"Open\"},\"collapsed\":{}}," ""
                   agent-repl-test-wire-roster--roster-json t t))
                 '("WorkspaceRoster" open "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-decodes-an-expanded-open-section ()
  "The open section decodes its label and its fold."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-open-section
                  "{\"label\":{\"text\":\"Open\"},\"expanded\":{}}")
                 '(:label (:text "Open") :fold (:arm :expanded :value nil)))))

(ert-deftest agent-repl-test-wire-roster-an-open-section-without-a-fold-is-a-breach ()
  "The open section's fold is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-section
                  "{\"label\":{\"text\":\"Open\"}}")
                 '("RosterOpenSection" fold "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-an-open-section-refuses-an-unknown-field ()
  "An unknown key on the open section is refused at the section."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-section
                  "{\"label\":{},\"expanded\":{},\"header\":{}}")
                 '("RosterOpenSection" header "unknown field"))))

(defconst agent-repl-test-wire-roster--subject
  "{\"workspace\":{\"id\":\"w1\",\"dir\":\"/src\"},\"name\":\"one\",\"reveal\":{\"value\":\"b1\"}}"
  "A merge queue subject's JSON: w1, named one, revealing b1.")

(defun agent-repl-test-wire-roster--merged-section-with (members)
  "Return a Recently Merged section JSON carrying MEMBERS, JSON members or \"\"."
  (concat "{\"header\":{\"label\":{\"text\":\"Recently Merged\"},\"count\":{\"workspaces\":0}},"
          "\"groups\":[],\"mergedRevision\":{\"revision\":\"1\"},\"expanded\":{}" members "}"))

(ert-deftest agent-repl-test-wire-roster-merge-queue-section-decodes-a-groups-queue ()
  "A Merge Queue group carries its repository's key and label, and its queue's head, waiting and pause."
  (let* ((group (car (plist-get
                      (agent-repl-test-wire-roster--decode
                       #'agent-repl-wire-decode-roster-merge-queue-section
                       (concat
                        "{\"header\":{\"label\":{\"text\":\"Merge Queue\"}},\"expanded\":{}"
                        (format ",\"groups\":[{\"key\":{\"repository\":{\"id\":\"r1\",\"dir\":\"/src\"}},\"header\":{\"label\":{\"text\":\"doom\"}},\"queue\":{\"head\":{\"subject\":%s,\"stages\":[{\"label\":\"queue\",\"round\":1,\"live\":{\"startedAtMs\":\"5\"}}],\"merging\":{},\"clock\":{\"active\":{\"activeSinceMs\":\"5\"}}},\"waiting\":[{\"subject\":%s,\"clock\":{\"waitingSinceMs\":\"9\"}}],\"paused\":{\"pausedAtMs\":\"7\",\"by\":{\"workspace\":{\"name\":\"doom\"}},\"hard\":true}}}]"
                                agent-repl-test-wire-roster--subject agent-repl-test-wire-roster--subject)
                        "}"))
                      :groups)))
         (queue (plist-get group :queue))
         (head (plist-get queue :head)))
    (should (equal (list (plist-get (plist-get group :key) :repository)
                         (plist-get (plist-get group :header) :label)
                         (plist-get (plist-get head :subject) :name)
                         (plist-get (plist-get (plist-get head :subject) :reveal) :value)
                         (plist-get (car (plist-get head :stages)) :label)
                         (plist-get (plist-get (car (plist-get head :stages)) :state) :value)
                         (plist-get head :standing)
                         (plist-get (car (plist-get queue :waiting)) :clock)
                         (plist-get queue :paused))
                   '((:id "r1" :dir "/src") (:text "doom") "one" "b1" "queue" (:started-at-ms 5)
                     (:arm :merging :value nil) (:waiting-since-ms 9 :waited-before-ms 0)
                     (:paused-at-ms 7 :by (:arm :workspace :value "doom") :hard t))))))

(ert-deftest agent-repl-test-wire-roster-merge-queue-waiting-refuses-the-retired-racing-field ()
  "Tag 4, a merge racing behind the head, is retired: a waiting merge
carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-waiting
                  (format "{\"subject\":%s,\"clock\":{\"waitingSinceMs\":\"9\"},\"racing\":{\"sinceMs\":\"12\"}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueWaiting" racing "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merge-queue-waiting-refuses-the-retired-front-mark ()
  "Tag 3, the waiting merge's front mark, is retired: the sidebar draws no
\"front\", so a waiting merge carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-waiting
                  (format "{\"subject\":%s,\"clock\":{\"waitingSinceMs\":\"9\"},\"placedAtFront\":true}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueWaiting" placedAtFront "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-with-the-retired-merged-label-is-a-breach ()
  "Tag 7, the merged groups' heading, is retired: a section carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  (agent-repl-test-wire-roster--merged-section-with
                   ",\"mergedLabel\":{\"text\":\"Recently Deployed\"}"))
                 '("RosterMergedSection" mergedLabel "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-with-the-retired-queues-is-a-breach ()
  "Tag 6, the section-wide queue list, is retired: a section carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  (agent-repl-test-wire-roster--merged-section-with ",\"queues\":[]"))
                 '("RosterMergedSection" queues "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-with-the-retired-queue-label-is-a-breach ()
  "Tag 9, the queues' heading, is retired: a section carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  (agent-repl-test-wire-roster--merged-section-with
                   ",\"queueLabel\":{\"text\":\"Deploy Queue\"}"))
                 '("RosterMergedSection" queueLabel "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-refuses-the-retired-paused-marker ()
  "The section-wide paused marker is retired; it is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-section
                  (agent-repl-test-wire-roster--merged-section-with ",\"mergeQueuePaused\":{}"))
                 '("RosterMergedSection" mergeQueuePaused "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-pause-recorded-before-its-record-decodes-unrecorded ()
  "A pause with no instant and no pauser decodes both as nil."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merge-queue-paused "{}")
                 '(:paused-at-ms nil :by nil :hard nil))))

(ert-deftest agent-repl-test-wire-roster-the-users-pause-decodes-its-pauser ()
  "The user's pause decodes its pauser as the user arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merge-queue-paused
                             "{\"pausedAtMs\":\"3\",\"by\":{\"user\":{}}}")
                            :by)
                 '(:arm :user :value t))))

(ert-deftest agent-repl-test-wire-roster-the-hosts-pause-decodes-its-cause ()
  "The host's pause decodes its pauser as the host arm carrying its cause."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merge-queue-paused
                             "{\"by\":{\"host\":{\"cause\":\"too many open files\"}}}")
                            :by)
                 '(:arm :host :value "too many open files"))))

(ert-deftest agent-repl-test-wire-roster-the-deploy-checks-hold-decodes-its-pauser ()
  "A queue its deploy check holds decodes its pauser as the deploy check arm."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merge-queue-paused
                             "{\"pausedAtMs\":\"3\",\"by\":{\"deployCheck\":{}}}")
                            :by)
                 '(:arm :deploy-check :value t))))

(ert-deftest agent-repl-test-wire-roster-a-pauser-with-no-arm-is-a-breach ()
  "A pauser names who paused the queue; an unset one is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-pauser "{}")
                 '("RosterMergeQueuePauser" asker "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-an-empty-merge-queue-decodes-to-nothing ()
  "A queue with no head and nothing waiting decodes to no head, none waiting,
not paused, no repair slot held or awaited, nothing in a GitHub merge
queue, nothing off the queue, no deploy mediation."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-repo-merge-queue "{}")
                 '(:head nil :waiting nil :paused nil :fixing-tests nil :resolving-conflicts nil
                         :awaiting-fixing-tests nil :github nil
                         :off-queue nil :mediation nil))))

(ert-deftest agent-repl-test-wire-roster-a-merge-off-its-queue-decodes-its-cause-and-controls ()
  "A merge off its queue decodes its subject, its cause and the merge
workspace its requeue and discard controls name."
  (let ((off (car (plist-get
                   (agent-repl-test-wire-roster--decode
                    #'agent-repl-wire-decode-roster-repo-merge-queue
                    (format "{\"offQueue\":[{\"subject\":%s,\"cause\":{\"text\":\"evicted\"},\"requeue\":{\"merge\":{\"id\":\"m1\",\"dir\":\"/m\"}},\"discard\":{\"merge\":{\"id\":\"m1\",\"dir\":\"/m\"}}}]}"
                            agent-repl-test-wire-roster--subject))
                   :off-queue))))
    (should (equal (list (plist-get (plist-get off :subject) :name)
                         (plist-get (plist-get off :cause) :text)
                         (plist-get (plist-get (plist-get off :requeue) :merge) :id)
                         (plist-get (plist-get (plist-get off :discard) :merge) :id))
                   '("one" "evicted" "m1" "m1")))))

(ert-deftest agent-repl-test-wire-roster-a-deploy-mediation-decodes-its-standing ()
  "The deploy check a queue waits on decodes its standing and the workspace
a click on its label selects."
  (should (equal (plist-get
                  (agent-repl-test-wire-roster--decode
                   #'agent-repl-wire-decode-roster-repo-merge-queue
                   "{\"mediation\":{\"checking\":{\"target\":{\"workspace\":{\"id\":\"intake\",\"dir\":\"/wt/intake\"}}}}}")
                  :mediation)
                 '(:standing :checking :target (:id "intake" :dir "/wt/intake")))))

(ert-deftest agent-repl-test-wire-roster-a-fixing-deploy-mediation-selects-its-remediation ()
  "A check whose fix is at work decodes `:fixing', selecting the remediation."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merge-queue-mediation
                  "{\"fixing\":{\"target\":{\"workspace\":{\"id\":\"remedy\",\"dir\":\"/wt/remedy\"}}}}")))
    (should (equal (list (plist-get decoded :standing) (plist-get (plist-get decoded :target) :id))
                   '(:fixing "remedy")))))

(ert-deftest agent-repl-test-wire-roster-a-testing-deploy-mediation-selects-its-workspace ()
  "A check whose fix is being tested decodes `:testing', selecting the workspace standing by."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merge-queue-mediation
                  "{\"testing\":{\"target\":{\"workspace\":{\"id\":\"remedy\",\"dir\":\"/wt/remedy\"}}}}")))
    (should (equal (list (plist-get decoded :standing) (plist-get (plist-get decoded :target) :id))
                   '(:testing "remedy")))))

(ert-deftest agent-repl-test-wire-roster-an-escalated-deploy-mediation-selects-its-escalation ()
  "An escalated check decodes `:escalated', selecting its escalation."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merge-queue-mediation
                  "{\"escalated\":{\"target\":{\"workspace\":{\"id\":\"escalation\",\"dir\":\"/wt/escalation\"}}}}")))
    (should (equal (list (plist-get decoded :standing) (plist-get (plist-get decoded :target) :id))
                   '(:escalated "escalation")))))

(ert-deftest agent-repl-test-wire-roster-an-escalation-being-made-decodes-no-target ()
  "An escalated check whose escalation is still being made decodes no target."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merge-queue-mediation
                  "{\"escalated\":{}}")))
    (should (equal (list (plist-get decoded :standing) (plist-get decoded :target))
                   '(:escalated nil)))))

(ert-deftest agent-repl-test-wire-roster-a-waiting-deploy-mediation-decodes-waiting ()
  "A check whose deploy still rolls out decodes `:waiting', with no target
for a chain's first deploy."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-merge-queue-mediation
                  "{\"waiting\":{}}")))
    (should (equal (list (plist-get decoded :standing) (plist-get decoded :target))
                   '(:waiting nil)))))

(ert-deftest agent-repl-test-wire-roster-a-checking-deploy-mediation-without-a-target-is-a-breach ()
  "A check being assessed always names the intake its label selects."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-mediation "{\"checking\":{}}")
                 '("RosterMergeQueueMediationChecking" target "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-deploy-mediation-without-a-standing-is-a-breach ()
  "A deploy mediation always says where it stands."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-mediation "{}")
                 '("RosterMergeQueueMediation" standing "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-a-deploy-mediation-refuses-the-retired-subject ()
  "Tag 1, the mediator workspace, is retired: a mediation carrying it is an
unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-mediation
                  (format "{\"subject\":%s,\"checking\":{}}" agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueMediation" subject "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-off-its-queue-without-its-requeue-is-a-breach ()
  "A merge off its queue always carries its requeue control."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-off-queue
                  (format "{\"subject\":%s,\"cause\":{\"text\":\"evicted\"},\"discard\":{\"merge\":{\"id\":\"m1\",\"dir\":\"/m\"}}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueOffQueue" requeue "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-head-refuses-the-retired-failed-arm ()
  "The failed head is retired; its arm is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-head
                  (format "{\"subject\":%s,\"failed\":{\"summary\":\"the tests failed\"}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueHead" failed "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-waiting-merge-queue-head-decodes-its-standing ()
  "A waiting head's standing decodes as the empty waiting arm."
  (should (equal (plist-get
                  (agent-repl-test-wire-roster--decode
                   #'agent-repl-wire-decode-roster-merge-queue-head
                   (format "{\"subject\":%s,\"waiting\":{},\"clock\":{\"waiting\":{\"waitingSinceMs\":\"3\"}}}"
                           agent-repl-test-wire-roster--subject))
                  :standing)
                 '(:arm :waiting :value t))))

(ert-deftest agent-repl-test-wire-roster-a-waiting-merge-queue-head-refuses-the-retired-queued-at ()
  "Tag 1 of the head's waiting standing, when it was put in line, is
retired: the head's clock says how long it has waited."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-head
                  (format "{\"subject\":%s,\"waiting\":{\"queuedAtMs\":\"3\"},\"clock\":{\"waiting\":{\"waitingSinceMs\":\"3\"}}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueHeadWaiting" queuedAtMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-head-decodes-its-clock-in-either-stretch ()
  "A head carries its clock, active or waiting."
  (should (equal (mapcar (lambda (clock)
                           (plist-get
                            (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merge-queue-head
                             (format "{\"subject\":%s,\"merging\":{},\"clock\":%s}"
                                     agent-repl-test-wire-roster--subject clock))
                            :clock))
                         '("{\"active\":{\"activeSinceMs\":\"7\"}}"
                           "{\"waiting\":{\"waitingSinceMs\":\"7\",\"waitedBeforeMs\":\"2400000\"}}"))
                 '((:arm :active :value (:active-since-ms 7))
                   (:arm :waiting :value (:waiting-since-ms 7 :waited-before-ms 2400000))))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-head-without-a-clock-is-a-breach ()
  "A head's clock is a required message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-head
                  (format "{\"subject\":%s,\"merging\":{}}" agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueHead" clock "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-head-clock-in-no-stretch-is-a-breach ()
  "A head's clock is always in one stretch."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-head-clock "{}")
                 '("RosterMergeQueueHeadClock" stretch "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-head-refuses-the-retired-head-since ()
  "Tag 6, when the merge reached the head, is retired: the head's clock
counts its stretch."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-head
                  (format "{\"subject\":%s,\"headSinceMs\":\"7\",\"merging\":{},\"clock\":{\"active\":{}}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueHead" headSinceMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-waiting-merge-refuses-the-retired-queued-at ()
  "Tag 2 of a waiting merge, when it was put in line, is retired: its
clock says how long it has waited."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-waiting
                  (format "{\"subject\":%s,\"queuedAtMs\":\"9\",\"clock\":{}}" agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueWaiting" queuedAtMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-decodes-each-repair-and-its-line ()
  "A queue carries the one merge fixing tests, every merge resolving
conflicts, and the merges awaiting the fixing-tests slot, each with when it
its clock: an active one at a repair, a waiting one while it awaits one."
  (let ((queue (agent-repl-test-wire-roster--decode
                #'agent-repl-wire-decode-roster-repo-merge-queue
                (format (concat "{\"fixingTests\":{\"subject\":%s,\"clock\":{\"activeSinceMs\":\"1\"}},"
                                "\"resolvingConflicts\":[{\"subject\":%s,\"clock\":{\"activeSinceMs\":\"2\"}},{\"subject\":%s,\"clock\":{\"activeSinceMs\":\"3\"}}],"
                                "\"awaitingFixingTests\":[{\"subject\":%s,\"clock\":{\"waitingSinceMs\":\"4\",\"waitedBeforeMs\":\"5\"}}]}")
                        agent-repl-test-wire-roster--subject agent-repl-test-wire-roster--subject
                        agent-repl-test-wire-roster--subject agent-repl-test-wire-roster--subject))))
    (should (equal (list (plist-get (plist-get queue :fixing-tests) :clock)
                         (mapcar (lambda (m) (plist-get m :clock)) (plist-get queue :resolving-conflicts))
                         (mapcar (lambda (m) (plist-get m :clock)) (plist-get queue :awaiting-fixing-tests)))
                   '((:active-since-ms 1) ((:active-since-ms 2) (:active-since-ms 3))
                     ((:waiting-since-ms 4 :waited-before-ms 5)))))))

(ert-deftest agent-repl-test-wire-roster-a-repair-line-refuses-a-clock-of-the-other-kind ()
  "A merge fixing its tests carries an active clock: a waiting clock's
fields there are unknown."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repo-merge-queue
                  (format "{\"fixingTests\":{\"subject\":%s,\"clock\":{\"waitingSinceMs\":\"1\"}}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueActiveClock" waitingSinceMs "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-refuses-the-retired-awaiting-resolving-list ()
  "Tag 10, the merges awaiting the resolving-conflicts slot, is retired:
a queue carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repo-merge-queue "{\"awaitingResolvingConflicts\":[]}")
                 '("RosterRepoMergeQueue" awaitingResolvingConflicts "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-refuses-the-retired-remediating-list ()
  "Tag 5, the uncapped list of merges out of line, is retired: a queue
carrying it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repo-merge-queue "{\"remediating\":[]}")
                 '("RosterRepoMergeQueue" remediating "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-repair-slot-holder-names-its-message-in-a-breach ()
  "A repair-slot holder with an unknown field is refused under its own
message name."
  (should (equal (agent-repl-test-wire-roster--breach
                  (lambda (v) (agent-repl-wire-decode-roster-merge-queue-repair
                               "RosterMergeQueueFixingTests" v #'agent-repl-wire-decode-roster-merge-queue-active-clock))
                  (format "{\"subject\":%s,\"clock\":{\"activeSinceMs\":\"1\"},\"reason\":{}}" agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueFixingTests" reason "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-decodes-its-github-standings ()
  "A queue carries the workspaces standing in a GitHub merge queue, each at
its place and since it joined."
  (should (equal (mapcar (lambda (m) (list (plist-get (plist-get m :place) :place)
                                           (plist-get (plist-get m :place) :total)
                                           (plist-get m :queued-at-ms)))
                         (plist-get
                          (agent-repl-test-wire-roster--decode
                           #'agent-repl-wire-decode-roster-repo-merge-queue
                           (format "{\"github\":[{\"subject\":%s,\"place\":{\"place\":3,\"total\":5},\"queuedAtMs\":\"9\"}]}"
                                   agent-repl-test-wire-roster--subject))
                          :github))
                 '((3 5 9)))))

(ert-deftest agent-repl-test-wire-roster-a-github-standing-without-place-is-a-breach ()
  "A GitHub merge queue standing's place is a required message."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-github-entry
                  (format "{\"subject\":%s,\"queuedAtMs\":\"9\"}" agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueGithubEntry" place "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-every-merge-queue-stage-state-decodes ()
  "A stage decodes each of its three states with its span."
  (should (equal (mapcar (lambda (json)
                           (plist-get (agent-repl-test-wire-roster--decode
                                       #'agent-repl-wire-decode-roster-merge-queue-stage json)
                                      :state))
                         '("{\"label\":\"tests\",\"round\":1,\"live\":{\"startedAtMs\":\"1\"}}"
                           "{\"label\":\"tests\",\"round\":1,\"succeeded\":{\"startedAtMs\":\"1\",\"endedAtMs\":\"2\"}}"
                           "{\"label\":\"tests\",\"round\":1,\"failed\":{\"startedAtMs\":\"1\",\"endedAtMs\":\"2\"}}"))
                 '((:arm :live :value (:started-at-ms 1))
                   (:arm :succeeded :value (:started-at-ms 1 :ended-at-ms 2))
                   (:arm :failed :value (:started-at-ms 1 :ended-at-ms 2))))))

(ert-deftest agent-repl-test-wire-roster-a-held-merge-queue-stage-decodes ()
  "A held stage decodes with its start and when it was held."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merge-queue-stage
                             "{\"label\":\"tests\",\"round\":1,\"held\":{\"startedAtMs\":\"1\",\"heldSinceMs\":\"3\"}}")
                            :state)
                 '(:arm :held :value (:started-at-ms 1 :held-since-ms 3)))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-head-without-standing-is-a-breach ()
  "Where the head stands is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-head
                  (format "{\"subject\":%s,\"clock\":{\"active\":{\"activeSinceMs\":\"1\"}}}"
                          agent-repl-test-wire-roster--subject))
                 '("RosterMergeQueueHead" standing "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-subject-refuses-the-retired-mode-and-merge ()
  "Tags 4 and 5, how a merge ran and the merge an async request stood as,
are retired with the async merge: a subject carrying either is refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merge-queue-subject
                  "{\"workspace\":{\"id\":\"w1\"},\"name\":\"one\",\"mode\":{\"sync\":{}}}")
                 '("RosterMergeQueueSubject" mode "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-a-merge-queue-refuses-an-unknown-field ()
  "An unknown key on a merge queue is refused at the queue."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-repo-merge-queue "{\"rows\":[]}")
                 '("RosterRepoMergeQueue" rows "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-an-open-count-decodes-its-unfolded-rows ()
  "An open count carries how many of its rows no fold hides."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-open-count
                  "{\"workspaces\":5,\"unfolded\":3}")
                 '(:workspaces 5 :unfolded 3))))

(ert-deftest agent-repl-test-wire-roster-a-fold-indicator-hiding-none-is-a-breach ()
  "A fold that hides nothing carries no indicator, so one of 0 is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-fold-hides "{}")
                 '("RosterFoldHides" workspaces "a fold indicator hides at least one workspace"))))

(ert-deftest agent-repl-test-wire-roster-a-fold-indicator-refuses-an-unknown-field ()
  "An unknown key on the fold indicator is refused at the indicator."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-fold-hides "{\"workspaces\":1,\"rows\":2}")
                 '("RosterFoldHides" rows "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-an-open-count-refuses-an-unknown-field ()
  "An unknown key on the open count is refused at the count."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-open-count "{\"workspaces\":1,\"rows\":2}")
                 '("RosterOpenCount" rows "unknown field"))))

;;;; ---- The sidebar's apps ----

(ert-deftest agent-repl-test-wire-roster-decodes-the-app-switcher ()
  "The switcher decodes its title, the app shown, and each option."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-app-switcher
                  (concat "{\"title\":{\"text\":\"Chats\"},\"shown\":{\"chat\":{}},\"options\":["
                          "{\"label\":{\"text\":\"Workspaces\"},\"app\":{\"workspaces\":{}}},"
                          "{\"label\":{\"text\":\"Chats\"},\"app\":{\"chat\":{}},\"shown\":{}}]}"))
                 '(:title "Chats" :shown :chat
                   :options ((:label "Workspaces" :app :workspaces :shown nil)
                             (:label "Chats" :app :chat :shown t))))))

;;;; ---- The section heading's menu ----

(ert-deftest agent-repl-test-wire-roster-shown-section-decodes-open ()
  "The `open' arm is the Open section shown."
  (should (eq (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-shown-section "{\"open\":{}}")
              :open)))

(ert-deftest agent-repl-test-wire-roster-shown-section-decodes-recently-merged ()
  "The `recentlyMerged' arm is Recently Merged shown."
  (should (eq (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-shown-section "{\"recentlyMerged\":{}}")
              :recently-merged)))

(ert-deftest agent-repl-test-wire-roster-shown-section-decodes-backlog ()
  "The `backlog' arm is the Backlog shown."
  (should (eq (agent-repl-test-wire-roster--decode
               #'agent-repl-wire-decode-roster-shown-section "{\"backlog\":{}}")
              :backlog)))

(ert-deftest agent-repl-test-wire-roster-shown-section-unset-is-a-breach ()
  "THE ARM IS THE SECTION: an unset shown section is malformed."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-shown-section "{}")
                 '("RosterShownSection" section "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-shown-section-unknown-arm-is-a-breach ()
  "An arm the contract does not name is refused as an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-shown-section "{\"closed\":{}}")
                 '("RosterShownSection" closed "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-shown-section-arm-with-content-is-a-breach ()
  "A shown arm is DELIBERATELY EMPTY: a field on it is an unknown field."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-shown-section "{\"backlog\":{\"count\":1}}")
                 '("RosterShownSectionBacklog" count "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-section-menu ()
  "The menu decodes its shown section and each option, the check mark on the shown one."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-section-menu
                  (concat "{\"shown\":{\"backlog\":{}},\"options\":["
                          "{\"label\":{\"text\":\"Open\"},\"section\":{\"open\":{}}},"
                          "{\"label\":{\"text\":\"Recently Merged\"},\"section\":{\"recentlyMerged\":{}}},"
                          "{\"label\":{\"text\":\"Backlog\"},\"section\":{\"backlog\":{}},\"shown\":{}}]}"))
                 '(:shown :backlog
                   :options ((:label "Open" :section :open :shown nil)
                             (:label "Recently Merged" :section :recently-merged :shown nil)
                             (:label "Backlog" :section :backlog :shown t))))))

(ert-deftest agent-repl-test-wire-roster-section-menu-without-shown-is-a-breach ()
  "The menu always names the section shown."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-section-menu "{\"options\":[]}")
                 '("RosterSectionMenu" shown "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-section-menu-refuses-a-title ()
  "The menu carries no title (the heading is the shown section's header)."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-section-menu
                  "{\"title\":{\"text\":\"Open\"},\"shown\":{\"open\":{}},\"options\":[]}")
                 '("RosterSectionMenu" title "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-section-menu-option-without-a-section-is-a-breach ()
  "Every option carries the section token a pick hands back."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-section-menu-option
                  "{\"label\":{\"text\":\"Open\"}}")
                 '("RosterSectionMenuOption" section "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-section-menu-option-with-a-malformed-section-is-a-breach ()
  "An option's section is the same oneof as the shown one, unset refused."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-section-menu-option
                  "{\"label\":{\"text\":\"Open\"},\"section\":{}}")
                 '("RosterShownSection" section "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-roster-without-the-section-menu-is-a-breach ()
  "The section menu is on every roster."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (concat "{\"repository\":{\"spaces\":[],\"openCount\":{}},\"open\":{\"label\":{},\"expanded\":{}},"
                          "\"backlog\":{\"header\":{\"label\":{},\"count\":{}},\"backlogRows\":{},\"expanded\":{}},"
                          "\"appSwitcher\":{\"title\":{\"text\":\"Workspaces\"},\"shown\":{\"workspaces\":{}},\"options\":[]},"
                          "\"threads\":{\"newThread\":{\"label\":\"New thread\"},\"rows\":[]}}"))
                 '("WorkspaceRoster" sectionMenu "required message field is absent"))))

;;;; ---- The shown section's numbers ----

(ert-deftest agent-repl-test-wire-roster-backlog-row-decodes-its-key-number ()
  "A backlogged row numbered while the Backlog is shown decodes its number."
  (should (eql (plist-get (agent-repl-test-wire-roster--decode
                           #'agent-repl-wire-decode-roster-backlog-row
                           (format "{\"row\":%s,\"keyNumber\":{\"number\":3}}"
                                   agent-repl-test-wire-roster--identity-row))
                          :key-number)
               3)))

(ert-deftest agent-repl-test-wire-roster-backlog-row-without-a-key-number-is-none ()
  "A backlogged row while another section is shown has no number."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-backlog-row
                          (format "{\"row\":%s}" agent-repl-test-wire-roster--identity-row))
                         :key-number)))

(ert-deftest agent-repl-test-wire-roster-backlog-key-number-refuses-an-unknown-field ()
  "A key number is its number alone."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-backlog-row
                  (format "{\"row\":%s,\"keyNumber\":{\"number\":3,\"slot\":1}}"
                          agent-repl-test-wire-roster--identity-row))
                 '("RosterBacklogRowKeyNumber" slot "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-merged-row-decodes-its-key-number ()
  "A merged row on a page decodes its place in the canonical order."
  (should (eql (plist-get (agent-repl-test-wire-roster--decode
                           #'agent-repl-wire-decode-roster-merged-row
                           (format "{\"row\":%s,\"keyNumber\":{\"number\":2}}"
                                   (agent-repl-test-wire-roster--row "\"merged\":{}")))
                          :key-number)
               2)))

(ert-deftest agent-repl-test-wire-roster-merged-row-without-a-key-number-is-none ()
  "A merged row while another section is shown has no number."
  (should-not (plist-get (agent-repl-test-wire-roster--decode
                          #'agent-repl-wire-decode-roster-merged-row
                          (format "{\"row\":%s}" (agent-repl-test-wire-roster--row "\"merged\":{}")))
                         :key-number)))

(ert-deftest agent-repl-test-wire-roster-merged-key-number-negative-is-a-breach ()
  "A key number is unsigned."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-row
                  (format "{\"row\":%s,\"keyNumber\":{\"number\":-1}}"
                          (agent-repl-test-wire-roster--row "\"merged\":{}")))
                 '("RosterMergedRowKeyNumber" number "expected a non-negative integer"))))

(ert-deftest agent-repl-test-wire-roster-merged-section-decodes-its-key-targets ()
  "While Recently Merged is shown the section states each number's workspace."
  (should (equal (plist-get (agent-repl-test-wire-roster--decode
                             #'agent-repl-wire-decode-roster-merged-section
                             (concat "{\"header\":{\"label\":{\"text\":\"Recently Merged\"},\"count\":{\"workspaces\":2}},"
                                     "\"groups\":[],\"mergedRevision\":{\"revision\":\"7\"},"
                                     "\"keyTargets\":[{\"number\":1,\"workspace\":{\"id\":\"m1\",\"dir\":\"/m/1\"}},"
                                     "{\"number\":2,\"workspace\":{\"id\":\"m2\",\"dir\":\"/m/2\"}}],"
                                     "\"expanded\":{}}"))
                            :key-targets)
                 '((:number 1 :workspace (:id "m1" :dir "/m/1"))
                   (:number 2 :workspace (:id "m2" :dir "/m/2"))))))

(ert-deftest agent-repl-test-wire-roster-merged-key-target-without-a-workspace-is-a-breach ()
  "A target always names the workspace its number selects."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-key-target "{\"number\":1}")
                 '("RosterMergedKeyTarget" workspace "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-merged-key-target-refuses-an-unknown-field ()
  "A target is its number and its workspace alone."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-merged-key-target
                  "{\"number\":1,\"workspace\":{\"id\":\"m1\",\"dir\":\"/m/1\"},\"row\":{}}")
                 '("RosterMergedKeyTarget" row "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-decodes-the-thread-section ()
  "The thread section decodes its button and each thread, newest first."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-thread-section
                  (concat "{\"newThread\":{\"label\":\"New thread\"},\"rows\":["
                          "{\"thread\":{\"id\":\"t2\",\"dir\":\"/z/b\"},\"name\":{\"text\":\"b\"},"
                          "\"summary\":{\"text\":\"light\"},\"current\":{},\"standing\":{\"open\":{}},"
                          "\"visibility\":{\"selected\":{}}},"
                          "{\"thread\":{\"id\":\"t1\",\"dir\":\"/z/a\"},\"name\":{\"text\":\"a\"},"
                          "\"standing\":{\"archived\":{}},\"visibility\":{\"notVisible\":{}}}]}"))
                 '(:new-thread "New thread"
                   :rows ((:thread (:id "t2" :dir "/z/b") :name "b" :summary "light" :current t
                           :standing (:arm :open :value nil) :outline nil :visibility :selected
                           :last-interacted nil)
                          (:thread (:id "t1" :dir "/z/a") :name "a" :summary nil :current nil
                           :standing (:arm :archived :value nil) :outline nil :visibility :not-visible
                           :last-interacted nil))))))

(ert-deftest agent-repl-test-wire-roster-decodes-a-threads-outline ()
  "A thread's outline decodes its breadcrumb and each row's place and counts."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-thread-outline
                  (concat "{\"breadcrumb\":{\"whole\":{\"crumbs\":[{\"node\":{\"id\":\"n1\"},\"label\":{\"text\":\"why?\",\"question\":\"why?\"}}]}},"
                          "\"rows\":[{\"node\":{\"id\":\"n2\"},\"label\":{\"text\":\"and?\",\"question\":\"and?\"},\"turns\":3,"
                          "\"place\":{\"onPath\":{}}},"
                          "{\"node\":{\"id\":\"n5\"},\"label\":{\"text\":\"deep\",\"question\":\"deep\"},\"depth\":3,\"turns\":1,"
                          "\"folded\":{\"runs\":4},\"place\":{\"shown\":{}}}]}"))
                 '(:breadcrumb (:arm :whole :value ((:node "n1" :label (:text "why?" :question "why?"))))
                   :rows ((:node "n2" :label (:text "and?" :question "and?") :depth 0 :turns 3 :folded nil :place :on-path)
                          (:node "n5" :label (:text "deep" :question "deep") :depth 3 :turns 1 :folded 4 :place :shown))))))

(ert-deftest agent-repl-test-wire-roster-an-outline-label-decodes-its-abbreviation-and-question ()
  "An outline label carries the text a row draws and the question whole."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-thread-outline-label
                  "{\"text\":\"Why fusion stops at iron\",\"question\":\"Why does fusion stop at iron?\"}")
                 '(:text "Why fusion stops at iron" :question "Why does fusion stop at iron?"))))

(ert-deftest agent-repl-test-wire-roster-an-outline-label-with-an-unknown-field-is-a-breach ()
  "An outline label names only its text and its question."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-thread-outline-label
                  "{\"text\":\"a\",\"tooltip\":\"b\"}")
                 '("RosterThreadOutlineLabel" tooltip "unknown field"))))

(ert-deftest agent-repl-test-wire-roster-decodes-an-elided-breadcrumb ()
  "An elided breadcrumb names its oldest and newest runs and counts the rest."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-thread-outline-breadcrumb
                  (concat "{\"elided\":{\"first\":{\"node\":{\"id\":\"n1\"},\"label\":{\"text\":\"a\"}},"
                          "\"omitted\":5,\"last\":{\"node\":{\"id\":\"n9\"},\"label\":{\"text\":\"z\"}}}}"))
                 '(:arm :elided :value (:first (:node "n1" :label (:text "a" :question "")) :omitted 5 :last (:node "n9" :label (:text "z" :question "")))))))

(ert-deftest agent-repl-test-wire-roster-an-outline-row-with-no-place-is-a-breach ()
  "Where a run stands against the shown path is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-thread-outline-row
                  "{\"node\":{\"id\":\"n2\"},\"label\":{\"text\":\"and?\"},\"turns\":1}")
                 '("RosterThreadOutlineRow" place "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-thread-row-without-a-standing-is-a-breach ()
  "Whether a thread is open or archived is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-roster-thread-row
                  "{\"thread\":{\"id\":\"t1\",\"dir\":\"/z/a\"},\"name\":{\"text\":\"a\"}}")
                 '("RosterThreadRow" standing "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-standing-with-no-arm-is-a-breach ()
  "A thread's standing is never unset."
  (should (equal (agent-repl-test-wire-roster--breach #'agent-repl-wire-decode-roster-thread-standing "{}")
                 '("RosterThreadStanding" standing "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-an-app-with-no-arm-is-a-breach ()
  "Which app is shown is never unset on the wire."
  (should (equal (agent-repl-test-wire-roster--breach #'agent-repl-wire-decode-sidebar-app "{}")
                 '("SidebarApp" app "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-without-the-threads-is-a-breach ()
  "The thread section is always set, empty when there are no threads."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-workspace-roster
                  (replace-regexp-in-string
                   "\"threads\":{[^}]*},\"rows\":\\[\\]}," ""
                   agent-repl-test-wire-roster--roster-json t t))
                 '("WorkspaceRoster" threads "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-a-sized-backlog-decodes-without-its-height ()
  "Emacs lists the height arms, so a sized section decodes, and draws nothing from them."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-roster-backlog-section
                  (concat "{\"header\":{\"label\":{\"text\":\"Backlog\"},\"count\":{\"workspaces\":1}},"
                          "\"backlogRows\":{\"rows\":[]},\"collapsed\":{},\"sized\":{\"lines\":4}}"))
                 '(:header (:label (:text "Backlog") :count (:workspaces 1))
                   :backlog-rows (:rows nil)
                   :fold (:arm :collapsed :value nil)))))

(ert-deftest agent-repl-test-wire-roster-a-fitted-merge-queue-section-decodes-without-its-height ()
  "The Merge Queue section lists the fitted arm too."
  (should (equal (plist-get
                  (agent-repl-test-wire-roster--decode
                   #'agent-repl-wire-decode-roster-merge-queue-section
                   "{\"header\":{\"label\":{}},\"groups\":[],\"collapsed\":{},\"fitted\":{}}")
                  :fold)
                 '(:arm :collapsed :value nil))))

(ert-deftest agent-repl-test-wire-roster-a-sized-merged-section-decodes-without-its-height ()
  "The Recently Merged section lists the sized arm too."
  (should (equal (plist-get
                  (agent-repl-test-wire-roster--decode
                   #'agent-repl-wire-decode-roster-merged-section
                   "{\"header\":{\"label\":{},\"count\":{\"workspaces\":0}},\"groups\":[],\"mergedRevision\":{\"revision\":\"1\"},\"collapsed\":{},\"sized\":{\"lines\":3}}")
                  :fold)
                 '(:arm :collapsed :value nil))))

;;;; ---- ListMergedWorkspaces ----

(defun agent-repl-test-wire-roster--encode-merged (request)
  "Encode the ListMergedWorkspacesRequest REQUEST as its JSON text, quietly."
  (agent-repl-test-wire-roster--quiet
    (json-serialize (agent-repl-wire-encode-list-merged-workspaces-request request))))

(ert-deftest agent-repl-test-wire-roster-merged-request-of-every-repository-names-no-repository ()
  "Every repository's first page: no repository, the order, page 0 omitted."
  (should (equal (agent-repl-test-wire-roster--encode-merged
                  '(:repository nil :order (:arm :most-recently-merged :value nil) :page 0))
                 "{\"order\":{\"mostRecentlyMerged\":{}}}")))

(ert-deftest agent-repl-test-wire-roster-merged-request-carries-its-repository-and-page ()
  "One repository's later page carries the ref and the page number."
  (should (equal (agent-repl-test-wire-roster--encode-merged
                  '(:repository (:id "r1" :dir "/r1")
                    :order (:arm :most-recently-created :value nil) :page 3))
                 "{\"repository\":{\"id\":\"r1\",\"dir\":\"/r1\"},\"order\":{\"mostRecentlyCreated\":{}},\"page\":3}")))

(ert-deftest agent-repl-test-wire-roster-merged-request-without-an-order-is-refused ()
  "An order that sets no arm is malformed and never sent."
  (should-error (agent-repl-test-wire-roster--encode-merged '(:repository nil :page 0))
                :type 'agent-repl-wire-error))

(ert-deftest agent-repl-test-wire-roster-merged-request-with-an-unknown-order-is-refused ()
  "An order arm the contract does not name is refused before sending."
  (should-error (agent-repl-test-wire-roster--encode-merged
                 '(:order (:arm :alphabetical :value nil) :page 0))
                :type 'agent-repl-wire-error))

(ert-deftest agent-repl-test-wire-roster-merged-request-with-a-negative-page-is-refused ()
  "A page is a non-negative integer; anything else is refused before sending."
  (should-error (agent-repl-test-wire-roster--encode-merged
                 '(:order (:arm :most-recently-merged :value nil) :page -1))
                :type 'agent-repl-wire-error))

(defconst agent-repl-test-wire-roster--merged-row-json
  (concat "{\"row\":" (agent-repl-test-wire-roster--row "\"merged\":{}") "}")
  "One `RosterMergedRow' JSON.")

(ert-deftest agent-repl-test-wire-roster-merged-response-decodes-the-last-page ()
  "The last page decodes its set's token and its rows."
  (let ((decoded (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-list-merged-workspaces-response
                  (concat "{\"success\":{\"revision\":{\"revision\":\"7\"},"
                          "\"last\":{\"rows\":{\"rows\":[" agent-repl-test-wire-roster--merged-row-json "]}}}}"))))
    (should (equal (list (plist-get decoded :arm)
                         (plist-get (plist-get decoded :value) :revision)
                         (plist-get (plist-get (plist-get decoded :value) :extent) :arm)
                         (length (plist-get (plist-get (plist-get (plist-get (plist-get decoded :value) :extent) :value) :rows) :rows)))
                   '(:success (:revision 7) :last 1)))))

(ert-deftest agent-repl-test-wire-roster-merged-response-decodes-an-empty-last-page ()
  "A page past the end is a last page with no rows: an answer, not a failure."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-list-merged-workspaces-response
                  "{\"success\":{\"revision\":{\"revision\":\"7\"},\"last\":{\"rows\":{}}}}")
                 '(:arm :success :value (:revision (:revision 7)
                                         :extent (:arm :last :value (:rows (:rows nil))))))))

(ert-deftest agent-repl-test-wire-roster-merged-response-decodes-a-page-with-more ()
  "A full page states how many follow it."
  (let ((extent (plist-get (plist-get (agent-repl-test-wire-roster--decode
                                       #'agent-repl-wire-decode-list-merged-workspaces-response
                                       (concat "{\"success\":{\"revision\":{\"revision\":\"7\"},"
                                               "\"more\":{\"rows\":{\"rows\":[" agent-repl-test-wire-roster--merged-row-json "]},"
                                               "\"omitted\":42}}}"))
                                      :value)
                           :extent)))
    (should (equal (list (plist-get extent :arm) (plist-get (plist-get extent :value) :omitted))
                   '(:more 42)))))

(ert-deftest agent-repl-test-wire-roster-merged-response-without-an-extent-is-a-breach ()
  "The extent is the completeness and is never unset."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-list-merged-workspaces-response
                  "{\"success\":{\"revision\":{\"revision\":\"7\"}}}")
                 '("ListMergedWorkspacesSuccess" extent "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-merged-response-without-a-revision-is-a-breach ()
  "Every page names its merged set."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-list-merged-workspaces-response
                  "{\"success\":{\"last\":{\"rows\":{}}}}")
                 '("ListMergedWorkspacesSuccess" revision "required message field is absent"))))

(ert-deftest agent-repl-test-wire-roster-merged-response-decodes-an-unknown-repository ()
  "The unknown-repository cause carries the ref the request named."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-list-merged-workspaces-response
                  "{\"error\":{\"unknownRepository\":{\"repository\":{\"id\":\"r9\",\"dir\":\"/r9\"}}}}")
                 '(:arm :error :value (:cause (:arm :unknown-repository
                                               :value (:repository (:id "r9" :dir "/r9"))))))))

(ert-deftest agent-repl-test-wire-roster-merged-response-decodes-not-ready ()
  "The not-ready cause is an empty arm: no merged set is resolved yet."
  (should (equal (agent-repl-test-wire-roster--decode
                  #'agent-repl-wire-decode-list-merged-workspaces-response
                  "{\"error\":{\"notReady\":{}}}")
                 '(:arm :error :value (:cause (:arm :not-ready :value nil))))))

(ert-deftest agent-repl-test-wire-roster-merged-response-without-a-result-is-a-breach ()
  "An answer with neither success nor error is a breach."
  (should (equal (agent-repl-test-wire-roster--breach
                  #'agent-repl-wire-decode-list-merged-workspaces-response "{}")
                 '("ListMergedWorkspacesResponse" result "oneof is unset"))))

(ert-deftest agent-repl-test-wire-roster-merged-response-arms-pinned ()
  "The result, extent and cause arms are exactly what the frozen schema declares."
  (should (equal (mapcar (lambda (message)
                           (sort (agent-repl-test--generated-oneof-arms
                                  "agentrepl/v1/endpoint_list_merged_workspaces.pb.go" message)
                                 #'string<))
                         '("ListMergedWorkspacesResponse" "ListMergedWorkspacesSuccess"
                           "ListMergedWorkspacesError" "ListMergedWorkspacesOrder"))
                 '(("error" "success") ("last" "more") ("notReady" "unknownRepository")
                   ("mostRecentlyCreated" "mostRecentlyMerged")))))


(ert-deftest agent-repl-test-wire-roster-submitting-and-awaiting-response-are-empty ()
  "The two wait arms carry nothing: the daemon applies the vendor-wait hold."
  (dolist (case '((submitting :submitting) (awaitingResponse :awaiting-response)))
    (should (equal (plist-get (agent-repl-test-wire-roster--decode
                               #'agent-repl-wire-decode-roster-row
                               (agent-repl-test-wire-roster--row
                                (format "\"%s\":{}" (nth 0 case))))
                              :status)
                   (list :arm (nth 1 case) :value nil)))))

(ert-deftest agent-repl-test-wire-roster-wait-arms-refuse-the-retired-within-grace ()
  "A wait arm carrying the retired `within_grace' field is a breach."
  (dolist (case '(("RosterRowStatusSubmitting"
                   agent-repl-wire-decode-roster-row-status-submitting)
                  ("RosterRowStatusAwaitingResponse"
                   agent-repl-wire-decode-roster-row-status-awaiting-response)))
    (should (equal (agent-repl-test-wire-roster--breach
                    (nth 1 case) "{\"withinGrace\":true}")
                   (list (nth 0 case) 'withinGrace "unknown field")))))

;;; test-wire-roster.el ends here
