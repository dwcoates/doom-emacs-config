;;; test-wire-host.el --- ERT tests for Zettel wire-host.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-wire-host.el -f ert-run-tests-batch-and-exit
;;
;; Fixtures are hand-written from the .proto files in Go's protojson shape.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Local harness ----

(defmacro zettel-workspace-test-wire-host--quiet (&rest body)
  "Run BODY with the logging ladder stubbed out."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'zettel-workspace--emit-error) (lambda (&rest _) nil))
             ((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
     ,@body))

(defun zettel-workspace-test-wire-host--parse (json)
  "Parse JSON exactly as the codec's callers do."
  (json-parse-string json :object-type 'alist :array-type 'list
                     :null-object :null :false-object :false))

(defun zettel-workspace-test-wire-host--decode (decoder json)
  "Decode JSON with DECODER, quietly."
  (zettel-workspace-test-wire-host--quiet
    (funcall decoder (zettel-workspace-test-wire-host--parse json))))

(defun zettel-workspace-test-wire-host--breach (decoder json)
  "Return the `zettel-workspace-wire-error' data decoding JSON with DECODER raises."
  (zettel-workspace-test-wire-host--quiet
    (condition-case err
        (progn (funcall decoder (zettel-workspace-test-wire-host--parse json)) nil)
      (zettel-workspace-wire-error (cdr err)))))

(defconst zettel-workspace-test-wire-host--live-json
  (concat "{\"existing\":{\"id\":{\"value\":\"sess-1\"},"
          "\"live\":{\"generation\":{\"value\":\"gen-3\"},"
          "\"shimAttached\":true,"
          "\"claude\":{\"sessionId\":\"vendor-9\",\"configDir\":\"/home/me/.claude\"},"
          "\"backfill\":{\"done\":{}},"
          "\"open\":{},"
          "\"faults\":[{\"detail\":\"sidecar lag\",\"openedAtMs\":\"1756400000000\","
          "\"linkSevered\":{}}]}},"
          "\"naming\":{\"slug\":\"fix-flaky\",\"title\":\"Fix the flaky reconnect\"},\"composerEntries\":{}}")
  "A fully populated HostWorkspace on the live standing.")

;;;; ---- RegisterWorkspace ----

(ert-deftest zettel-workspace-test-wire-host-register-request-carries-the-path ()
  "RegisterWorkspace sends a PATH; the daemon mints the identity from it."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-register-workspace-request
                     '(:dir "~/w/fix"))))
                 "{\"dir\":\"~/w/fix\"}")))

(ert-deftest zettel-workspace-test-wire-host-register-success-carries-the-minted-ref ()
  "The success arm carries the daemon-minted WorkspaceRef, whole."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspace-response
                  "{\"success\":{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}}")
                 '(:arm :success :value (:workspace (:id "ws-7" :dir "/w/fix"))))))

(ert-deftest zettel-workspace-test-wire-host-register-error-arm-carries-its-cause ()
  "The error arm carries the refusal the daemon named."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspace-response
                  "{\"error\":{\"notAWorktree\":{}}}")
                 '(:arm :error
                   :value (:cause (:arm :not-a-worktree :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-register-unset-result-is-a-breach ()
  "A response with no outcome arm is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspace-response "{}")
                 '("RegisterWorkspaceResponse" result "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-register-two-results-is-a-breach ()
  "A response setting both outcome arms is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspace-response
                  "{\"success\":{\"workspace\":{\"id\":\"a\"}},\"error\":{}}")
                 '("RegisterWorkspaceResponse" result "oneof has more than one arm set"))))

(ert-deftest zettel-workspace-test-wire-host-register-success-without-workspace-is-a-breach ()
  "The success arm's workspace is not optional."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspace-response
                  "{\"success\":{}}")
                 '("RegisterWorkspaceSuccess" workspace
                   "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-register-refuses-an-unknown-field ()
  "An unknown key on the response is refused at the response's own level."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspace-response
                  "{\"pending\":{}}")
                 '("RegisterWorkspaceResponse" pending "unknown field"))))

;;;; ---- RegisterWorkspaces ----

(ert-deftest zettel-workspace-test-wire-host-register-workspaces-request-carries-every-path ()
  "RegisterWorkspaces sends every re-announced PATH, in order, in one call."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-register-workspaces-request
                     '(:dirs ("/w/a" "/w/b")))))
                 "{\"dirs\":[\"/w/a\",\"/w/b\"]}")))

(ert-deftest zettel-workspace-test-wire-host-register-workspaces-decodes-each-outcome-arm ()
  "Each dir\='s outcome decodes to its own arm, in request order."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspaces-response
                  (concat "{\"outcomes\":["
                          "{\"dir\":\"/w/a\",\"registered\":{\"workspace\":{\"id\":\"ws-a\",\"dir\":\"/w/a\"}}},"
                          "{\"dir\":\"/w/b\",\"refused\":{\"notAWorktree\":{}}},"
                          "{\"dir\":\"/w/c\",\"failed\":{\"cause\":\"git broke\"}}]}"))
                 '(:outcomes
                   ((:dir "/w/a" :outcome (:arm :registered :value (:workspace (:id "ws-a" :dir "/w/a"))))
                    (:dir "/w/b" :outcome (:arm :refused :value (:cause (:arm :not-a-worktree :value nil))))
                    (:dir "/w/c" :outcome (:arm :failed :value (:cause "git broke"))))))))

(ert-deftest zettel-workspace-test-wire-host-register-workspaces-unset-outcome-is-a-breach ()
  "An outcome with no arm set is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspaces-response
                  "{\"outcomes\":[{\"dir\":\"/w/a\"}]}")
                 '("RegisterWorkspacesOutcome" outcome "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-register-workspaces-outcome-without-dir-is-a-breach ()
  "An outcome that does not echo its dir is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspaces-response
                  "{\"outcomes\":[{\"failed\":{}}]}")
                 '("RegisterWorkspacesOutcome" dir "required string is empty"))))

;;;; ---- SelectWorkspace ----

(ert-deftest zettel-workspace-test-wire-host-select-request-echoes-the-ref ()
  "SelectWorkspace echoes the daemon-minted ref, never a path it built."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix")))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-carries-keep-selection-history ()
  "A recency-walk step spells `keepSelectionHistory' true."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :keep-selection-history t))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"keepSelectionHistory\":true}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-omits-a-false-keep-selection-history ()
  "A choice leaves `keepSelectionHistory' at proto3's omitted false."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :keep-selection-history nil))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-carries-the-switch-instant ()
  "A select a keystroke began spells its Unix-ms instant."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :switch-started-at-ms 1700000000123))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"switchStartedAtMs\":1700000000123}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-carries-narrow-keys ()
  "A shift-click's select spells `narrowKeys' as the empty message."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :narrow-keys t))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"narrowKeys\":{}}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-omits-narrow-keys-when-unasked ()
  "A plain select leaves `narrowKeys' unset."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :narrow-keys nil))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-refuses-a-non-integer-instant ()
  "A switch instant that is not an integer errors before send."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-select-workspace-request
                               '(:workspace (:id "ws-7" :dir "/w/fix") :switch-started-at-ms "soon"))
                              nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("SelectWorkspaceRequest" switchStartedAtMs "not an integer"))))

(ert-deftest zettel-workspace-test-wire-host-select-request-carries-a-no-perspective-rollback ()
  "A rollback names the unshown workspace and the empty no-perspective cause."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-1" :dir "/w/one")
                       :rollback (:unshown (:id "ws-2" :dir "/w/two") :cause (:arm :no-perspective))))))
                 "{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/one\"},\"rollback\":{\"unshown\":{\"id\":\"ws-2\",\"dir\":\"/w/two\"},\"cause\":{\"noPerspective\":{}}}}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-carries-a-switch-failed-rollback ()
  "A rollback whose switch signalled carries the error's text."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-select-workspace-request
                     '(:workspace (:id "ws-1" :dir "/w/one")
                       :rollback (:unshown (:id "ws-2" :dir "/w/two")
                                  :cause (:arm :switch-failed :value (:error "boom")))))))
                 "{\"workspace\":{\"id\":\"ws-1\",\"dir\":\"/w/one\"},\"rollback\":{\"unshown\":{\"id\":\"ws-2\",\"dir\":\"/w/two\"},\"cause\":{\"switchFailed\":{\"error\":\"boom\"}}}}")))

(ert-deftest zettel-workspace-test-wire-host-select-request-refuses-an-unknown-rollback-cause ()
  "A rollback cause the codec does not know errors before send."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-select-workspace-request
                               '(:workspace (:id "ws-1" :dir "/w/one")
                                 :rollback (:unshown (:id "ws-2" :dir "/w/two") :cause (:arm :gone))))
                              nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("SelectionRollbackCause" cause "unknown arm :gone"))))

(ert-deftest zettel-workspace-test-wire-host-select-request-without-a-ref-is-refused ()
  "An incomplete request errors before send, never on the wire."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-select-workspace-request nil) nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("SelectWorkspaceRequest" workspace
                   "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-select-success-carries-its-roster-revision ()
  "Selection succeeded, in the roster revision the answer names."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-response
                  "{\"success\":{\"rosterRevision\":\"42\"}}")
                 '(:arm :success :value (:roster-revision 42)))))

(ert-deftest zettel-workspace-test-wire-host-select-success-without-a-revision-is-revision-zero ()
  "proto3 omits a zero revision on the wire; it decodes as zero."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-response "{\"success\":{}}")
                 '(:arm :success :value (:roster-revision 0)))))

(ert-deftest zettel-workspace-test-wire-host-select-success-refuses-an-unknown-field ()
  "A field the decoder does not hold is a breach, as for every message."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-select-workspace-response
                  "{\"success\":{\"later\":1}}")
                 '("SelectWorkspaceSuccess" later "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-select-error-arm-decodes ()
  "The error arm decodes to its keyword with the cause the daemon named."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-response
                  "{\"error\":{\"unknownWorkspace\":{}}}")
                 '(:arm :error
                   :value (:cause (:arm :unknown-workspace :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-select-unset-result-is-a-breach ()
  "A SelectWorkspace response with no arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-select-workspace-response "{}")
                 '("SelectWorkspaceResponse" result "oneof is unset"))))

;;;; ---- ReportUserInteraction ----

(ert-deftest zettel-workspace-test-wire-host-user-interaction-request-carries-each-kind ()
  "Each interaction kind is its own empty arm, beside the echoed ref."
  (dolist (case '((:feed-scrolled "feedScrolled")
                  (:composer-typed "composerTyped")
                  (:feed-navigated "feedNavigated")
                  (:left-with-draft "leftWithDraft")))
    (should (equal (zettel-workspace-test-wire-host--quiet
                     (json-serialize
                      (zettel-workspace-wire-encode-report-user-interaction-request
                       (list :workspace '(:id "ws-7" :dir "/w/fix") :interaction (car case)))))
                   (format "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"interaction\":{\"%s\":{}}}"
                           (cadr case))))))

(ert-deftest zettel-workspace-test-wire-host-user-interaction-request-refuses-an-unknown-kind ()
  "A kind the contract does not name errors before send, never on the wire."
  (should (equal (car (zettel-workspace-test-wire-host--quiet
                       (condition-case err
                           (progn (zettel-workspace-wire-encode-report-user-interaction-request
                                   '(:workspace (:id "ws-7" :dir "/w/fix") :interaction :stared))
                                  nil)
                         (zettel-workspace-wire-error (cdr err)))))
                 "UserInteraction")))

(ert-deftest zettel-workspace-test-wire-host-user-interaction-request-without-a-kind-is-refused ()
  "An incomplete request errors before send, never on the wire."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-report-user-interaction-request
                               '(:workspace (:id "ws-7" :dir "/w/fix")))
                              nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("ReportUserInteractionRequest" interaction "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-user-interaction-success-is-empty ()
  "Recorded; the roster stream carries the row's viewed marker and recency."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-user-interaction-response "{\"success\":{}}")
                 '(:arm :success :value nil))))

(ert-deftest zettel-workspace-test-wire-host-user-interaction-unset-result-is-a-breach ()
  "A ReportUserInteraction response with no arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-user-interaction-response "{}")
                 '("ReportUserInteractionResponse" result "oneof is unset"))))

;;;; ---- ReportPageState ----

(ert-deftest zettel-workspace-test-wire-host-page-state-request-carries-each-report ()
  "Each report arm carries the ref, its arm and its reason arm."
  (dolist (case '(((:arm :loaded :value :shown) . "\"loaded\":{\"reason\":{\"shown\":{}}}")
                  ((:arm :held :value :load-requested) . "\"held\":{\"reason\":{\"loadRequested\":{}}}")
                  ((:arm :held :value :held-before-reasons) . "\"held\":{\"reason\":{\"heldBeforeReasons\":{}}}")
                  ((:arm :unloaded :value :deallocated) . "\"unloaded\":{\"reason\":{\"deallocated\":{}}}")
                  ((:arm :not-held :value nil) . "\"notHeld\":{}")))
    (should (equal (zettel-workspace-test-wire-host--quiet
                     (json-serialize
                      (zettel-workspace-wire-encode-report-page-state-request
                       (list :workspace '(:id "ws-7" :dir "/w/fix") :report (car case) :editor "emacs-1"))))
                   (concat "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}," (cdr case)
                           ",\"editor\":{\"value\":\"emacs-1\"}}")))))

(ert-deftest zettel-workspace-test-wire-host-page-state-request-refuses-an-unknown-reason ()
  "A reason the contract does not declare errors before send, never on the wire."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-report-page-state-request
                               '(:workspace (:id "ws-7" :dir "/w/fix")
                                 :report (:arm :loaded :value :whim) :editor "emacs-1"))
                              nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("ReportPageStateLoadReason" reason "unknown reason"))))

(ert-deftest zettel-workspace-test-wire-host-page-state-request-refuses-a-report-naming-no-editor ()
  "A report that names no editor errors before send: the daemon keeps each
editor's page apart, so a report with no editor sets nothing of this one."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-report-page-state-request
                               '(:workspace (:id "ws-7" :dir "/w/fix")
                                 :report (:arm :not-held :value nil)))
                              nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("ReportPageStateRequest" editor "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-page-state-response-decodes-success ()
  "The success arm is the outcome."
  (should (eq (plist-get (zettel-workspace-test-wire-host--decode
                          #'zettel-workspace-wire-decode-report-page-state-response "{\"success\":{}}")
                         :arm)
              :success)))

;;;; ---- The workspace-subject verbs' one shape ----

(ert-deftest zettel-workspace-test-wire-host-subject-response-names-its-messages-by-the-rpc ()
  "A breach names the rpc's own message, so the shared codec reads as the verb's."
  (should (equal (seq-take (zettel-workspace-test-wire-host--breach
                            (lambda (v) (zettel-workspace-wire--decode-subject-response "SomeVerb" v))
                            "{\"error\":{\"workspaceRefMismatch\":{\"registryDir\":5}}}")
                           2)
                 '("SomeVerbWorkspaceRefMismatch" registryDir))))

(ert-deftest zettel-workspace-test-wire-host-subject-response-refuses-an-unknown-cause ()
  "A refusal arm the shape does not know is an unknown field, never dropped."
  (should (equal (car (zettel-workspace-test-wire-host--breach
                       (lambda (v) (zettel-workspace-wire--decode-subject-response "SomeVerb" v))
                       "{\"error\":{\"mystery\":{}}}"))
                 "SomeVerbError")))

(ert-deftest zettel-workspace-test-wire-host-every-subject-verb-shares-the-one-codec ()
  "ReportUserInteraction and ReportPageUnloading decode every answer identically.
A hand-rolled copy of either would drift from the shared shape and fail here."
  (dolist (json '("{\"success\":{}}"
                  "{\"error\":{\"unknownWorkspace\":{}}}"
                  "{\"error\":{\"workspaceRefMismatch\":{\"registryDir\":\"/w\"}}}"
                  "{\"error\":{\"transferringAway\":{\"address\":\"a\"}}}"
                  "{\"error\":{\"notYetAdopted\":{}}}"))
    (should (equal (zettel-workspace-test-wire-host--decode
                    #'zettel-workspace-wire-decode-report-user-interaction-response json)
                   (zettel-workspace-test-wire-host--decode
                    #'zettel-workspace-wire-decode-report-page-unloading-response json)))))

;;;; ---- ReportPageUnloading ----

(ert-deftest zettel-workspace-test-wire-host-page-unloading-request-echoes-the-ref ()
  "ReportPageUnloading echoes the daemon-minted ref, never a path it built."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-report-page-unloading-request
                     '(:workspace (:id "ws-7" :dir "/w/fix")))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}")))

(ert-deftest zettel-workspace-test-wire-host-page-unloading-request-without-a-ref-is-refused ()
  "An incomplete request errors before send, never on the wire."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-report-page-unloading-request nil) nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("ReportPageUnloadingRequest" workspace
                   "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-page-unloading-success-is-empty ()
  "Recorded: the page may be unloaded."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-page-unloading-response "{\"success\":{}}")
                 '(:arm :success :value nil))))

(ert-deftest zettel-workspace-test-wire-host-page-unloading-error-arms-decode ()
  "Every refusal arm decodes to its keyword with the facts it carries."
  (dolist (case '(("{\"error\":{\"unknownWorkspace\":{}}}"
                   (:arm :unknown-workspace :value nil))
                  ("{\"error\":{\"workspaceRefMismatch\":{\"registryDir\":\"/w/real\"}}}"
                   (:arm :workspace-ref-mismatch :value (:registry-dir "/w/real")))
                  ("{\"error\":{\"transferringAway\":{\"address\":\"127.0.0.1:9\"}}}"
                   (:arm :transferring-away :value (:address "127.0.0.1:9")))
                  ("{\"error\":{\"notYetAdopted\":{}}}"
                   (:arm :not-yet-adopted :value (:address nil)))))
    (should (equal (zettel-workspace-test-wire-host--decode
                    #'zettel-workspace-wire-decode-report-page-unloading-response (car case))
                   (list :arm :error :value (list :cause (cadr case)))))))

(ert-deftest zettel-workspace-test-wire-host-page-unloading-unset-result-is-a-breach ()
  "A ReportPageUnloading response with no arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-page-unloading-response "{}")
                 '("ReportPageUnloadingResponse" result "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-page-unloading-unset-cause-is-a-breach ()
  "A ReportPageUnloading error with no cause is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-page-unloading-response "{\"error\":{}}")
                 '("ReportPageUnloadingError" cause "oneof is unset"))))

;;;; ---- AdoptHostWorkspace ----

(ert-deftest zettel-workspace-test-wire-host-adopt-request-echoes-the-ref ()
  "The adopt verb identifies the participant; the request carries only the ref."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-adopt-host-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix")))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}")))

(ert-deftest zettel-workspace-test-wire-host-adopt-success-is-empty ()
  "Adoption is COMPLETE: re-subscribe the workspace's streams here now."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-response
                  "{\"success\":{}}")
                 '(:arm :success :value nil))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-arm-decodes ()
  "The adopt error arm decodes to its keyword with its cause."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-response
                  "{\"error\":{\"noTransferAnnounced\":{}}}")
                 '(:arm :error
                   :value (:cause (:arm :no-transfer-announced :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-adopt-unset-result-is-a-breach ()
  "An adopt response with no arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-adopt-host-workspace-response "{}")
                 '("AdoptHostWorkspaceResponse" result "oneof is unset"))))

;;;; ---- WatchHostWorkspace: the request and the push oneof ----

(ert-deftest zettel-workspace-test-wire-host-watch-request-echoes-the-ref ()
  "One subscription per open workspace, addressed by the minted ref."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-watch-host-workspace-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :editor "emacs-1"))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"editor\":{\"value\":\"emacs-1\"}}")))

(ert-deftest zettel-workspace-test-wire-host-watch-request-refuses-a-subscribe-naming-no-editor ()
  "A host stream that names no editor errors before send: the daemon scopes
this editor's page reports to this editor's own host streams."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-watch-host-workspace-request
                               '(:workspace (:id "ws-7" :dir "/w/fix")))
                              nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("WatchHostWorkspaceRequest" editor "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-push-decodes-every-arm ()
  "Every declared push arm decodes to its own keyword."
  (dolist (case (list (list (concat "{\"host\":" zettel-workspace-test-wire-host--live-json "}")
                            :host)
                      (list "{\"transferred\":{}}" :transferred)
                      (list "{\"reloadWebapp\":{}}" :reload-webapp)
                      (list "{\"openInEditor\":{\"path\":\"/w/a.el\"}}" :open-in-editor)
                      (list "{\"openCommitLog\":{\"repositoryDir\":\"/r\",\"branch\":\"master\",\"commit\":\"abc\"}}"
                            :open-commit-log)
                      (list "{\"runInTerminal\":{\"command\":\"ls\"}}" :run-in-terminal)
                      (list "{\"selection\":{\"none\":{}}}" :selection)
                      (list "{\"mentions\":{\"commands\":[\"merge-queue\"]}}" :mentions)
                      (list "{\"composerSelections\":{\"commands\":[\"compact\"]}}" :composer-selections)
                      (list "{\"mentionTargets\":{}}" :mention-targets)
                      (list "{\"finalResponseClicked\":{}}" :final-response-clicked)
                      (list "{\"loadPageRequested\":{}}" :load-page-requested)
                      (list "{\"composeEntry\":{\"label\":\"3.1\"}}" :compose-entry)
                      (list "{\"chatTextHighlighted\":{}}" :chat-text-highlighted)
                      (list "{\"responseTextHighlighted\":{}}" :response-text-highlighted)
                      (list "{\"responseQuestion\":{\"asked\":{}}}" :response-question)))
    (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                               #'zettel-workspace-wire-decode-watch-host-workspace-response
                               (nth 0 case))
                              :arm)
                   (nth 1 case)))))

(ert-deftest zettel-workspace-test-wire-host-transferred-decodes-to-nil ()
  "`HostWorkspaceTransferred' carries nothing."
  (should (null (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-host-workspace-transferred "{}"))))

(ert-deftest zettel-workspace-test-wire-host-transferred-ignores-the-retired-reload-page ()
  "A daemon from before its retirement still sends `reloadPage'; it is ignored."
  (should (null (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-host-workspace-transferred "{\"reloadPage\":true}"))))

(ert-deftest zettel-workspace-test-wire-host-transferred-refuses-an-unknown-key ()
  "Any other key is a contract breach."
  (should-error (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-host-workspace-transferred "{\"other\":1}")))

(ert-deftest zettel-workspace-test-wire-host-mentions-decode-both-lists ()
  "The mentions push decodes its commands and workspaces, newest first, as sent."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             "{\"mentions\":{\"commands\":[\"b\",\"a\"],\"workspaces\":[\"alpha\"]}}")
                            :value)
                 '(:commands ("b" "a") :workspaces ("alpha")))))

(ert-deftest zettel-workspace-test-wire-host-mentions-absent-lists-are-empty ()
  "An empty record decodes to two empty lists, protojson's omitted fields."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             "{\"mentions\":{}}")
                            :value)
                 '(:commands nil :workspaces nil))))

(ert-deftest zettel-workspace-test-wire-host-mentions-a-non-string-name-is-a-breach ()
  "A mentioned name that is not a string is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-mentions "{\"commands\":[3]}")
                 '("HostWorkspaceMentions" commands "expected a string"))))

(ert-deftest zettel-workspace-test-wire-host-mentions-an-unknown-field-is-a-breach ()
  "A field the record does not declare is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-mentions "{\"skills\":[]}")
                 '("HostWorkspaceMentions" skills "unknown field"))))

;;;; ---- The composer selections push ----

(ert-deftest zettel-workspace-test-wire-host-composer-selections-decode-every-list ()
  "The composer selections push decodes each kind's names, newest first, as sent."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             (concat "{\"composerSelections\":{\"commands\":[\"compact\",\"autocompact\"],"
                                     "\"workspaces\":[\"alpha\"],\"channels\":[\"eng\"]}}"))
                            :value)
                 '(:commands ("compact" "autocompact") :workspaces ("alpha") :channels ("eng")))))

(ert-deftest zettel-workspace-test-wire-host-composer-selections-absent-lists-are-empty ()
  "An empty record decodes to three empty lists, protojson's omitted fields."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             "{\"composerSelections\":{}}")
                            :value)
                 '(:commands nil :workspaces nil :channels nil))))

(ert-deftest zettel-workspace-test-wire-host-composer-selections-a-non-string-name-is-a-breach ()
  "A taken name that is not a string is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-composer-selections "{\"channels\":[3]}")
                 '("HostComposerSelections" channels "expected a string"))))

(ert-deftest zettel-workspace-test-wire-host-composer-selections-an-unknown-field-is-a-breach ()
  "A field the record does not declare is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-composer-selections "{\"skills\":[]}")
                 '("HostComposerSelections" skills "unknown field"))))

;;;; ---- The mention targets push ----

(ert-deftest zettel-workspace-test-wire-host-mention-targets-decode-each-target ()
  "The mention targets push decodes each target's name, workspace, standing and
repository, in order."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             (concat "{\"mentionTargets\":{\"targets\":["
                                     "{\"name\":{\"text\":\"beta\"},\"workspace\":{\"id\":\"b\",\"dir\":\"/w/b\"},"
                                     "\"open\":{},\"repository\":{\"name\":\"doom\"}},"
                                     "{\"name\":{\"text\":\"alpha\"},\"workspace\":{\"id\":\"a\",\"dir\":\"/w/a\"},\"finished\":{}}]}}"))
                            :value)
                 '((:name "beta" :workspace (:id "b" :dir "/w/b") :standing (:arm :open :value nil) :repository "doom")
                   (:name "alpha" :workspace (:id "a" :dir "/w/a") :standing (:arm :finished :value nil) :repository nil)))))

(ert-deftest zettel-workspace-test-wire-host-mention-targets-absent-list-is-empty ()
  "A set with no targets decodes to the empty list, protojson's omitted field."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             "{\"mentionTargets\":{}}")
                            :value)
                 nil)))

(ert-deftest zettel-workspace-test-wire-host-mention-targets-a-name-served-twice-is-a-breach ()
  "A name the daemon serves twice is a contract breach: it serves distinct names
only."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-targets
                  (concat "{\"targets\":["
                          "{\"name\":{\"text\":\"a\"},\"workspace\":{\"id\":\"1\",\"dir\":\"/w/1\"},\"open\":{}},"
                          "{\"name\":{\"text\":\"a\"},\"workspace\":{\"id\":\"2\",\"dir\":\"/w/2\"},\"open\":{}}]}"))
                 '("WorkspaceMentionTargets" targets "the name \"a\" is served twice"))))

(ert-deftest zettel-workspace-test-wire-host-mention-target-without-a-name-is-a-breach ()
  "A target naming nothing is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-target
                  "{\"workspace\":{\"id\":\"1\",\"dir\":\"/w/1\"}}")
                 '("WorkspaceMentionTarget" name "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-mention-target-without-a-workspace-is-a-breach ()
  "A target naming no workspace is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-target
                  "{\"name\":{\"text\":\"a\"}}")
                 '("WorkspaceMentionTarget" workspace "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-mention-target-without-a-standing-is-a-breach ()
  "A target stating neither open nor closed is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-target
                  "{\"name\":{\"text\":\"a\"},\"workspace\":{\"id\":\"1\",\"dir\":\"/w/1\"}}")
                 '("WorkspaceMentionTarget" standing "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-mention-target-both-standings-is-a-breach ()
  "A target stating both open and finished is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-target
                  "{\"name\":{\"text\":\"a\"},\"workspace\":{\"id\":\"1\",\"dir\":\"/w/1\"},\"open\":{},\"finished\":{}}")
                 '("WorkspaceMentionTarget" standing "oneof has more than one arm set"))))

(ert-deftest zettel-workspace-test-wire-host-mention-target-renamed-closed-standing-is-a-breach ()
  "A target's `closed' standing is `finished' now: the old key is an unknown field."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-target
                  "{\"name\":{\"text\":\"a\"},\"workspace\":{\"id\":\"1\",\"dir\":\"/w/1\"},\"closed\":{}}")
                 '("WorkspaceMentionTarget" closed "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-mention-target-an-unknown-field-is-a-breach ()
  "A field the target does not declare is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-mention-target
                  "{\"name\":{\"text\":\"a\"},\"workspace\":{\"id\":\"1\",\"dir\":\"/w/1\"},\"standing\":{}}")
                 '("WorkspaceMentionTarget" standing "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-push-unset-is-a-breach ()
  "A push carrying no arm is a contract breach, not an empty update."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-host-workspace-response "{}")
                 '("WatchHostWorkspaceResponse" push "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-push-two-arms-is-a-breach ()
  "Two push arms set is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"transferred\":{},\"reloadWebapp\":{}}")
                 '("WatchHostWorkspaceResponse" push "oneof has more than one arm set"))))

(ert-deftest zettel-workspace-test-wire-host-push-unknown-arm-is-refused ()
  "An arm this build does not carry is refused as an unknown field."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"restartWebview\":{}}")
                 '("WatchHostWorkspaceResponse" restartWebview "unknown field"))))

;;;; ---- HostWorkspaceReloadWebapp ----

(ert-deftest zettel-workspace-test-wire-host-push-decodes-the-transfer-withdrawn-arm ()
  "A withdrawn transfer decodes to its own keyword."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-watch-host-workspace-response
                             "{\"transferWithdrawn\":{}}")
                            :arm)
                 :transfer-withdrawn)))

(ert-deftest zettel-workspace-test-wire-host-reload-webapp-carries-the-build ()
  "A deploy's reload decodes the build it brings."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace-reload-webapp
                  "{\"webappBuild\":\"Web2\"}")
                 '(:webapp-build "Web2"))))

(ert-deftest zettel-workspace-test-wire-host-reload-webapp-absent-build-is-nil ()
  "UNSET build means a reload of the workspace's page alone: nil."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace-reload-webapp "{}")
                 '(:webapp-build nil))))

(ert-deftest zettel-workspace-test-wire-host-reload-webapp-refuses-an-unknown-field ()
  "An unknown key on the reload is refused."
  (should (equal (car (zettel-workspace-test-wire-host--breach
                       #'zettel-workspace-wire-decode-host-workspace-reload-webapp
                       "{\"address\":\"x\"}"))
                 "HostWorkspaceReloadWebapp")))

;;;; ---- HostOpenInEditor ----

(ert-deftest zettel-workspace-test-wire-host-open-in-editor-carries-the-line ()
  "A relayed click with a line decodes both halves."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-open-in-editor
                  "{\"path\":\"/w/a.el\",\"line\":41}")
                 '(:path "/w/a.el" :line 41))))

(ert-deftest zettel-workspace-test-wire-host-open-in-editor-absent-line-is-nil ()
  "UNSET line means the file's top, or a directory — nil, not 0."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-open-in-editor
                             "{\"path\":\"/w/src\"}")
                            :line)
                 nil)))

(ert-deftest zettel-workspace-test-wire-host-open-in-editor-refuses-an-unknown-field ()
  "An unknown key on the relayed click is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-open-in-editor
                  "{\"path\":\"/w/a.el\",\"column\":3}")
                 '("HostOpenInEditor" column "unknown field"))))

;;;; ---- OpenInEditorCommitLog ----

(ert-deftest zettel-workspace-test-wire-host-open-commit-log-carries-every-field ()
  "A relayed commit click decodes its repository dir, branch and commit."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-open-in-editor-commit-log
                  "{\"repositoryDir\":\"/r\",\"branch\":\"master\",\"commit\":\"abc\"}")
                 '(:repository-dir "/r" :branch "master" :commit "abc"))))

(ert-deftest zettel-workspace-test-wire-host-open-commit-log-refuses-an-unknown-field ()
  "An unknown key on the relayed commit click is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-open-in-editor-commit-log
                  "{\"repositoryDir\":\"/r\",\"branch\":\"master\",\"commit\":\"abc\",\"line\":3}")
                 '("OpenInEditorCommitLog" line "unknown field"))))

;;;; ---- OpenInEditorTerminalCommand ----

(ert-deftest zettel-workspace-test-wire-host-terminal-command-carries-its-command ()
  "A relayed run click decodes its command."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-open-in-editor-terminal-command
                  "{\"command\":\"ls -la\"}")
                 '(:command "ls -la"))))

(ert-deftest zettel-workspace-test-wire-host-terminal-command-refuses-an-unknown-field ()
  "An unknown key on the relayed run click is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-open-in-editor-terminal-command
                  "{\"command\":\"ls\",\"cwd\":\"/w\"}")
                 '("OpenInEditorTerminalCommand" cwd "unknown field"))))

;;;; ---- DaemonEvaluate and AnswerEditorEvaluation ----

(ert-deftest zettel-workspace-test-wire-host-evaluate-decodes-workspace-token-and-text ()
  "An evaluation push decodes the workspace it names, its token and its text."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"evaluate\":{\"workspace\":" zettel-workspace-test-wire-host--ref-json
                          ",\"token\":{\"value\":\"eval-1-3\"},\"text\":\"(+ 1 2)\"}}"))
                 '(:arm :evaluate
                   :value (:workspace (:id "w1" :dir "/t/w1") :token (:value "eval-1-3") :text "(+ 1 2)")))))

(ert-deftest zettel-workspace-test-wire-host-evaluate-without-token-is-a-breach ()
  "An evaluation that could never be answered is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-evaluate
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json ",\"text\":\"1\"}"))
                 '("DaemonEvaluate" token "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-evaluate-without-a-workspace-is-a-breach ()
  "An evaluation naming no workspace could be run nowhere: a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-evaluate
                  "{\"token\":{\"value\":\"t\"},\"text\":\"1\"}")
                 '("DaemonEvaluate" workspace "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-evaluate-refuses-an-unknown-field ()
  "An unknown key on the evaluation push is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-evaluate
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json
                          ",\"token\":{\"value\":\"t\"},\"deadline\":1}"))
                 '("DaemonEvaluate" deadline "unknown field"))))

(defun zettel-workspace-test-wire-host--answer-json (outcome)
  "Encode an AnswerEditorEvaluationRequest carrying OUTCOME, as JSON."
  (zettel-workspace-test-wire-host--quiet
    (json-serialize
     (zettel-workspace-wire-encode-answer-editor-evaluation-request
      (list :workspace '(:id "ws-7" :dir "/w/fix")
            :token '(:value "t-1")
            :outcome outcome)))))

(ert-deftest zettel-workspace-test-wire-host-answer-encodes-a-readable-value ()
  "A readable value spells its print and `readable'."
  (should (equal (zettel-workspace-test-wire-host--answer-json
                  '(:outcome (:arm :value :value (:printed "3" :readable t)) :messages nil))
                 (concat "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},"
                         "\"token\":{\"value\":\"t-1\"},"
                         "\"outcome\":{\"value\":{\"printed\":\"3\",\"readable\":true}}}"))))

(ert-deftest zettel-workspace-test-wire-host-answer-omits-readable-for-an-unreadable-value ()
  "An unreadable value omits `readable', its proto3 default."
  (should (string-match-p
           "\"value\":{\"printed\":\"#<buffer x>\"}"
           (zettel-workspace-test-wire-host--answer-json
            '(:outcome (:arm :value :value (:printed "#<buffer x>" :readable nil)))))))

(ert-deftest zettel-workspace-test-wire-host-answer-encodes-a-read-error ()
  "A read error spells the reader's message."
  (should (string-match-p
           "\"outcome\":{\"readError\":{\"message\":\"End of file during parsing\"}}"
           (zettel-workspace-test-wire-host--answer-json
            '(:outcome (:arm :read-error :value (:message "End of file during parsing")))))))

(ert-deftest zettel-workspace-test-wire-host-answer-encodes-an-eval-error ()
  "An evaluation error spells its symbol, its data and its message."
  (should (string-match-p
           (regexp-quote "\"evalError\":{\"errorSymbol\":\"void-variable\",\"dataPrinted\":\"(x)\",\"message\":\"Wrong type argument: x\"}")
           (zettel-workspace-test-wire-host--answer-json
            '(:outcome (:arm :eval-error
                        :value (:error-symbol "void-variable" :data-printed "(x)"
                                :message "Wrong type argument: x")))))))

(ert-deftest zettel-workspace-test-wire-host-answer-encodes-the-messages ()
  "The `*Messages*' lines ride as `messages', oldest first."
  (should (string-match-p
           (regexp-quote "\"messages\":[\"one\",\"two\"]")
           (zettel-workspace-test-wire-host--answer-json
            '(:outcome (:arm :value :value (:printed "nil" :readable t))
              :messages ("one" "two"))))))

(ert-deftest zettel-workspace-test-wire-host-answer-without-outcome-arm-is-refused ()
  "An outcome naming no arm never leaves Emacs."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-editor-evaluation-outcome '(:messages ("x")))
                 '("EditorEvaluationOutcome" outcome "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-answer-requires-every-field ()
  "The workspace, the token and the outcome are each REQUIRED."
  (dolist (case '((:token . workspace) (:workspace . token) (:workspace . outcome)))
    (let ((value (list :workspace '(:id "w" :dir "/w") :token '(:value "t")
                       :outcome '(:outcome (:arm :value :value (:printed "1" :readable t))))))
      (setq value (plist-put value (intern (concat ":" (symbol-name (cdr case)))) nil))
      (should (equal (zettel-workspace-test-wire-host--encode-breach
                      #'zettel-workspace-wire-encode-answer-editor-evaluation-request value)
                     (list "AnswerEditorEvaluationRequest" (cdr case)
                           "required message field is absent"))))))

(ert-deftest zettel-workspace-test-wire-host-answer-decodes-success ()
  "The success arm is empty."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-answer-editor-evaluation-response "{\"success\":{}}")
                 '(:arm :success :value nil))))

(ert-deftest zettel-workspace-test-wire-host-answer-decodes-unknown-token ()
  "The refusal names its cause: the token names no pushed evaluation."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-answer-editor-evaluation-response
                  "{\"error\":{\"unknownToken\":{}}}")
                 '(:arm :error :value (:cause (:arm :unknown-token :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-evaluation-arms-pinned ()
  "The evaluation messages' oneofs are exactly the arms this codec handles."
  (dolist (case '(("zettel/v1/editor_evaluation.pb.go" "EditorEvaluationOutcome"
                   ("evalError" "readError" "value"))
                  ("zettel/v1/endpoint_answer_editor_evaluation.pb.go" "AnswerEditorEvaluationError"
                   ("unknownToken"))
                  ("zettel/v1/endpoint_answer_editor_evaluation.pb.go" "AnswerEditorEvaluationResponse"
                   ("error" "success"))))
    (should (equal (sort (zettel-workspace-test--generated-oneof-arms (nth 0 case) (nth 1 case)) #'string<)
                   (nth 2 case)))))

;;;; ---- The selection push ----

(ert-deftest zettel-workspace-test-wire-host-selection-none-decodes-to-its-kind ()
  "Nothing selected decodes to the `:none' kind."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"selection\":{\"none\":{}}}")
                 '(:arm :selection :value (:kind :none)))))

(ert-deftest zettel-workspace-test-wire-host-selection-response-decodes-to-its-kind ()
  "A selected final response decodes to the `:response' kind."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace-selection
                  "{\"response\":{}}")
                 '(:kind :response))))

(ert-deftest zettel-workspace-test-wire-host-selection-prompt-decodes-to-its-kind ()
  "A selected prompt decodes to the `:prompt' kind."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace-selection
                  "{\"prompt\":{}}")
                 '(:kind :prompt))))

(ert-deftest zettel-workspace-test-wire-host-selection-bubble-decodes-to-its-kind ()
  "Any other selected bubble decodes to the `:bubble' kind."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace-selection
                  "{\"bubble\":{}}")
                 '(:kind :bubble))))

(ert-deftest zettel-workspace-test-wire-host-selection-refuses-the-retired-text ()
  "The retired `markdown' text riding an arm is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-selection
                  "{\"response\":{\"markdown\":{\"text\":\"the answer\"}}}")
                 '("HostWorkspaceSelectionResponse" markdown "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-selection-unset-is-a-breach ()
  "A selection push naming no kind is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-selection "{}")
                 '("HostWorkspaceSelection" selection "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-selection-refuses-a-row ()
  "The kind arms are empty: a row riding one is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-selection
                  "{\"response\":{\"row\":{\"value\":\"r1\"}}}")
                 '("HostWorkspaceSelectionResponse" row "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-selection-arms-pinned ()
  "The selection push's arms are exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_watch_host_workspace.pb.go"
                        "HostWorkspaceSelection")
                       #'string<)
                 '("bubble" "none" "prompt" "response"))))

;;;; ---- The final-response click push ----

(ert-deftest zettel-workspace-test-wire-host-final-response-clicked-decodes-empty ()
  "The click push is empty: presence is the fact, and the stream names the
workspace."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"finalResponseClicked\":{}}")
                 '(:arm :final-response-clicked :value nil))))

(ert-deftest zettel-workspace-test-wire-host-final-response-clicked-refuses-a-field ()
  "A field on the empty click message is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-final-response-clicked
                  "{\"row\":\"r\"}")
                 '("HostWorkspaceFinalResponseClicked" row "unknown field"))))

;;;; ---- The chat highlight push ----

(ert-deftest zettel-workspace-test-wire-host-chat-text-highlighted-refuses-a-field ()
  "A field on the empty highlight message is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-chat-text-highlighted
                  "{\"node\":\"n\"}")
                 '("HostWorkspaceChatTextHighlighted" node "unknown field"))))

;;;; ---- The response highlight push ----

(ert-deftest zettel-workspace-test-wire-host-response-text-highlighted-refuses-a-field ()
  "A field on the empty response highlight message is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-response-text-highlighted
                  "{\"row\":\"r\"}")
                 '("HostWorkspaceResponseTextHighlighted" row "unknown field"))))

;;;; ---- The rail's row click push ----

(ert-deftest zettel-workspace-test-wire-host-select-requested-decodes-its-workspace ()
  "The daemon stream's rail click names the workspace it was made on."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"selectRequested\":{\"workspace\":" zettel-workspace-test-wire-host--ref-json "}}"))
                 '(:arm :select-requested :value (:workspace (:id "w1" :dir "/t/w1"))))))

(ert-deftest zettel-workspace-test-wire-host-select-requested-without-a-workspace-is-a-breach ()
  "A rail click naming no workspace switches nowhere: a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-workspace-select-requested "{}")
                 '("DaemonWorkspaceSelectRequested" workspace "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-select-requested-refuses-an-unknown-field ()
  "An unknown key on the click message is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-workspace-select-requested
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json ",\"row\":\"r\"}"))
                 '("DaemonWorkspaceSelectRequested" row "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-select-requested-decodes-a-shift-clicks-narrow-keys ()
  "A shift-click's `narrowKeys' decodes as `:narrow-keys t' beside the workspace."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-daemon-workspace-select-requested
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json ",\"narrowKeys\":{}}"))
                 '(:workspace (:id "w1" :dir "/t/w1") :narrow-keys t))))

(ert-deftest zettel-workspace-test-wire-host-select-requested-without-narrow-keys-decodes-none ()
  "A plain click carries no `:narrow-keys'."
  (should-not (plist-member (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-daemon-workspace-select-requested
                             (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json "}"))
                            :narrow-keys)))

(ert-deftest zettel-workspace-test-wire-host-select-requested-refuses-a-non-object-narrow-keys ()
  "`narrowKeys' is a message: a non-object value is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-workspace-select-requested
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json ",\"narrowKeys\":true}"))
                 '("NarrowKeysToSelection" - "expected a JSON object"))))

(ert-deftest zettel-workspace-test-wire-host-select-requested-refuses-a-field-on-narrow-keys ()
  "`NarrowKeysToSelection' is empty: any field on it is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-workspace-select-requested
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json
                          ",\"narrowKeys\":{\"space\":\"s\"}}"))
                 '("NarrowKeysToSelection" space "unknown field"))))

;;;; ---- The made project push ----

(ert-deftest zettel-workspace-test-wire-host-project-created-decodes-its-workspace ()
  "The daemon stream's made project names its main worktree's workspace."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"projectCreated\":{\"workspace\":" zettel-workspace-test-wire-host--ref-json "}}"))
                 '(:arm :project-created :value (:workspace (:id "w1" :dir "/t/w1"))))))

(ert-deftest zettel-workspace-test-wire-host-project-created-without-a-workspace-is-a-breach ()
  "A made project naming no workspace lands nowhere: a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-project-created "{}")
                 '("DaemonProjectCreated" workspace "required message field is absent"))))

;;;; ---- The load button push ----

(ert-deftest zettel-workspace-test-wire-host-load-page-requested-decodes-empty ()
  "The load button's push is empty: presence is the fact, and the stream names the
workspace."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"loadPageRequested\":{}}")
                 '(:arm :load-page-requested :value nil))))

(ert-deftest zettel-workspace-test-wire-host-load-page-requested-refuses-a-field ()
  "A field on the empty load message is refused, not ignored."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-load-page-requested
                  "{\"workspace\":\"w\"}")
                 '("HostWorkspaceLoadPageRequested" workspace "unknown field"))))

;;;; ---- The branch click push ----

(ert-deftest zettel-workspace-test-wire-host-compose-entry-decodes-its-label ()
  "The branch click decodes to the node's label."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace-compose-entry
                  "{\"label\":\"3.1\"}")
                 '(:label "3.1"))))

(ert-deftest zettel-workspace-test-wire-host-compose-entry-refuses-a-bad-message ()
  "An empty label, or a field the branch click does not declare, is refused."
  (dolist (case '(("{}" ("HostWorkspaceComposeEntry" label "required string is empty"))
                  ("{\"label\":\"3.1\",\"extra\":1}" ("HostWorkspaceComposeEntry" extra "unknown field"))))
    (should (equal (zettel-workspace-test-wire-host--breach
                    #'zettel-workspace-wire-decode-host-workspace-compose-entry (car case))
                   (cadr case)))))

;;;; ---- The daemon stream's workspace events share one decoder ----

(ert-deftest zettel-workspace-test-wire-host-a-workspace-event-decodes-its-workspace ()
  "The shared decoder answers the workspace a workspace event names."
  (should (equal (zettel-workspace-test-wire-host--decode
                  (lambda (v) (zettel-workspace-wire--decode-workspace-event "SomeEvent" v))
                  (concat "{\"workspace\":" zettel-workspace-test-wire-host--ref-json "}"))
                 '(:workspace (:id "w1" :dir "/t/w1")))))

(ert-deftest zettel-workspace-test-wire-host-every-workspace-event-decoder-is-the-shared-one ()
  "Each workspace event decoder is the shared one under its message's name:
a breach names the event's own message."
  (dolist (case '((zettel-workspace-wire-decode-daemon-workspace-notification-clicked . "DaemonWorkspaceNotificationClicked")
                  (zettel-workspace-wire-decode-daemon-workspace-select-requested . "DaemonWorkspaceSelectRequested")
                  (zettel-workspace-wire-decode-daemon-project-created . "DaemonProjectCreated")))
    (should (equal (car (zettel-workspace-test-wire-host--breach (car case) "{\"extra\":1}"))
                   (cdr case)))))

;;;; ---- The notification click push ----

(ert-deftest zettel-workspace-test-wire-host-notification-clicked-decodes-its-workspace ()
  "The daemon stream's banner click names the workspace the banner was posted for."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"notificationClicked\":{\"workspace\":" zettel-workspace-test-wire-host--ref-json "}}"))
                 '(:arm :notification-clicked :value (:workspace (:id "w1" :dir "/t/w1"))))))

(ert-deftest zettel-workspace-test-wire-host-notification-clicked-without-a-workspace-is-a-breach ()
  "A banner click naming no workspace switches nowhere: a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-workspace-notification-clicked "{}")
                 '("DaemonWorkspaceNotificationClicked" workspace "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-the-host-stream-refuses-the-moved-click-arms ()
  "The banner click, the rail click and the evaluation left the host stream:
each is refused there as an unknown field."
  (dolist (arm '(notificationClicked selectRequested evaluate))
    (should (equal (zettel-workspace-test-wire-host--breach
                    #'zettel-workspace-wire-decode-watch-host-workspace-response
                    (format "{\"%s\":{}}" arm))
                   (list "WatchHostWorkspaceResponse" arm "unknown field")))))

(ert-deftest zettel-workspace-test-wire-host-retired-link-followed-arm-is-refused ()
  "The retired `linkFollowed' push is refused as an unknown field: the daemon
records a followed link as the user\='s interaction itself."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"linkFollowed\":{}}")
                 '("WatchHostWorkspaceResponse" linkFollowed "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-retired-notification-arm-is-refused ()
  "The retired `notification' push is refused as an unknown field."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-host-workspace-response
                  "{\"notification\":{\"text\":\"x\"}}")
                 '("WatchHostWorkspaceResponse" notification "unknown field"))))

;;;; ---- HostWorkspace: the session axis ----

(ert-deftest zettel-workspace-test-wire-host-workspace-decodes-the-none-session ()
  "Registered, but no session was ever created for it."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace
                             "{\"none\":{},\"naming\":{},\"composerEntries\":{}}")
                            :session)
                 '(:arm :none :value nil))))

(ert-deftest zettel-workspace-test-wire-host-workspace-decodes-the-live-standing ()
  "A fully populated live workspace decodes whole, tree preserved."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-workspace
                  zettel-workspace-test-wire-host--live-json)
                 '(:session
                   (:arm :existing
                    :value (:id (:value "sess-1")
                            :standing
                            (:arm :live
                             :value (:generation (:value "gen-3")
                                     :shim-attached t
                                     :vendor-info (:arm :claude
                                                   :value (:session-id "vendor-9"
                                                           :config-dir "/home/me/.claude"))
                                     :backfill (:arm :done :value nil)
                                     :composer (:arm :open :value nil)
                                     :faults ((:detail "sidecar lag"
                                               :opened-at-ms 1756400000000
                                               :kind (:arm :link-severed
                                                      :value nil)))))))
                   :naming (:slug "fix-flaky" :title "Fix the flaky reconnect")
                   :held-prompt-edit nil
                   :gate nil
                   :ask nil
                   :composer-entries (:unanswered nil)
                   :initial-prompt nil))))

(ert-deftest zettel-workspace-test-wire-host-workspace-decodes-the-terminal-standing ()
  "A terminal session states whether reopening can rehydrate it."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-session-existing
                  "{\"id\":{\"value\":\"s\"},\"terminal\":{\"rehydratable\":true}}")
                 '(:id (:value "s")
                   :standing (:arm :terminal :value (:rehydratable t))))))

(ert-deftest zettel-workspace-test-wire-host-workspace-unset-session-is-a-breach ()
  "A workspace with no session arm is a breach, not a default."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace "{\"naming\":{},\"composerEntries\":{}}")
                 '("HostWorkspace" session "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-workspace-without-naming-is-a-breach ()
  "`naming' is a REQUIRED message: a buffer needs a name in every standing."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace "{\"none\":{}}")
                 '("HostWorkspace" naming "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-workspace-without-composer-entries-is-a-breach ()
  "`composer_entries' is always set: its absence is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace "{\"none\":{},\"naming\":{}}")
                 '("HostWorkspace" composerEntries "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-composer-entries-decode-the-unanswered-labels ()
  "The composer's labels that answer nothing decode in order."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-composer-entries "{\"unanswered\":[\"9.9\",\"8.8\"]}")
                 '(:unanswered ("9.9" "8.8")))))

(ert-deftest zettel-workspace-test-wire-host-composer-entries-with-none-unanswered-are-empty ()
  "An absent `unanswered' is none."
  (should (equal (zettel-workspace-test-wire-host--decode #'zettel-workspace-wire-decode-host-composer-entries "{}")
                 '(:unanswered nil))))

(ert-deftest zettel-workspace-test-wire-host-composer-entries-refuse-a-non-string-label ()
  "A label that is not a string is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-composer-entries "{\"unanswered\":[3]}")
                 '("HostComposerEntries" unanswered "an element is not a string"))))

(ert-deftest zettel-workspace-test-wire-host-naming-undecided-halves-are-nil ()
  "Both naming fields are OPTIONAL and unset until derived."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace
                             "{\"none\":{},\"naming\":{},\"composerEntries\":{}}")
                            :naming)
                 '(:slug nil :title nil))))

(ert-deftest zettel-workspace-test-wire-host-naming-present-empty-slug-is-empty ()
  "A PRESENT empty slug is \"\", distinct from an absent one."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace-naming
                             "{\"slug\":\"\"}")
                            :slug)
                 "")))

(ert-deftest zettel-workspace-test-wire-host-workspace-decodes-the-standing-held-prompt-edit ()
  "A standing held-prompt edit decodes whole: its turn, its content, its id."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace
                             "{\"none\":{},\"naming\":{},\"composerEntries\":{},\"heldPromptEdit\":{\"turn\":{\"value\":\"t-1\"},\"said\":{\"content\":{\"blocks\":[{\"text\":{\"text\":\"fix it\"}}]}},\"edit\":\"3\"}}")
                            :held-prompt-edit)
                 '(:turn (:value "t-1")
                   :said (:content (:blocks ((:arm :text :value (:text "fix it")))))
                   :edit 3))))

(ert-deftest zettel-workspace-test-wire-host-workspace-without-an-edit-carries-none ()
  "An absent held_prompt_edit is the fact that no edit stands."
  (should (null (plist-get (zettel-workspace-test-wire-host--decode
                            #'zettel-workspace-wire-decode-host-workspace
                            "{\"none\":{},\"naming\":{},\"composerEntries\":{}}")
                           :held-prompt-edit))))

;;;; ---- The initial prompt ----

(ert-deftest zettel-workspace-test-wire-host-workspace-decodes-the-initial-prompt ()
  "The prompt the workspace was created with decodes as a UserSaid."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace
                             "{\"none\":{},\"naming\":{},\"composerEntries\":{},\"initialPrompt\":{\"content\":{\"blocks\":[{\"text\":{\"text\":\"fix the feed\"}}]}}}")
                            :initial-prompt)
                 '(:content (:blocks ((:arm :text :value (:text "fix the feed"))))))))

(ert-deftest zettel-workspace-test-wire-host-workspace-without-an-initial-prompt-carries-none ()
  "An absent initial_prompt is the fact that the workspace was created without one."
  (should (null (plist-get (zettel-workspace-test-wire-host--decode
                            #'zettel-workspace-wire-decode-host-workspace
                            "{\"none\":{},\"naming\":{},\"composerEntries\":{}}")
                           :initial-prompt))))

;;;; ---- The standing ask ----

(defun zettel-workspace-test-wire-host--ask (ask-json)
  "Decode a no-session HostWorkspace carrying ASK-JSON as its ask."
  (plist-get (zettel-workspace-test-wire-host--decode
              #'zettel-workspace-wire-decode-host-workspace
              (concat "{\"none\":{},\"naming\":{},\"composerEntries\":{},\"ask\":" ask-json "}"))
             :ask))

(ert-deftest zettel-workspace-test-wire-host-workspace-without-an-ask-carries-none ()
  "An absent ask is the fact that no card stands."
  (should-not (plist-get (zettel-workspace-test-wire-host--decode
                          #'zettel-workspace-wire-decode-host-workspace
                          "{\"none\":{},\"naming\":{},\"composerEntries\":{}}")
                         :ask)))

(ert-deftest zettel-workspace-test-wire-host-ask-decodes-a-single-select-question ()
  "A question ask carries its row, its shown question and its options in order."
  (should (equal (zettel-workspace-test-wire-host--ask
                  (concat "{\"row\":{\"value\":\"row-q\"},\"question\":{"
                          "\"questionText\":\"Which auth?\","
                          "\"singleSelect\":{\"options\":[{\"label\":\"OAuth\"},{\"label\":\"API key\"}]}}}"))
                 '(:row (:value "row-q")
                   :kind (:arm :question
                          :value (:question-text "Which auth?"
                                  :selection (:arm :single-select
                                              :value (:options ((:label "OAuth")
                                                                (:label "API key"))))))))))

(ert-deftest zettel-workspace-test-wire-host-ask-decodes-a-multi-select-question ()
  "A multi-select question decodes as its own arm."
  (should (equal (plist-get
                  (plist-get (plist-get (zettel-workspace-test-wire-host--ask
                                         (concat "{\"row\":{\"value\":\"row-q\"},\"question\":{"
                                                 "\"questionText\":\"Which suites?\","
                                                 "\"multiSelect\":{\"options\":[{\"label\":\"daemon\"}]}}}"))
                                        :kind)
                             :value)
                  :selection)
                 '(:arm :multi-select :value (:options ((:label "daemon")))))))

(ert-deftest zettel-workspace-test-wire-host-ask-decodes-a-permission-standing-offer ()
  "A permission's standing offer is presence: t when present, nil when absent."
  (should (equal (zettel-workspace-test-wire-host--ask
                  "{\"row\":{\"value\":\"row-p\"},\"permission\":{\"standingOffered\":{}}}")
                 '(:row (:value "row-p")
                   :kind (:arm :permission :value (:standing-offered t)))))
  (should (equal (plist-get (zettel-workspace-test-wire-host--ask
                             "{\"row\":{\"value\":\"row-p\"},\"permission\":{}}")
                            :kind)
                 '(:arm :permission :value (:standing-offered nil)))))

(ert-deftest zettel-workspace-test-wire-host-an-ask-without-a-kind-is-a-breach ()
  "An unset kind names no card: refused."
  (should (zettel-workspace-test-wire-host--breach
           #'zettel-workspace-wire-decode-host-ask "{\"row\":{\"value\":\"r\"}}")))

(ert-deftest zettel-workspace-test-wire-host-an-ask-without-a-row-is-a-breach ()
  "The row is required: an ask with nothing to answer by is refused."
  (should (zettel-workspace-test-wire-host--breach
           #'zettel-workspace-wire-decode-host-ask "{\"permission\":{}}")))

(ert-deftest zettel-workspace-test-wire-host-a-question-without-a-selection-is-a-breach ()
  "A shown question with no selection arm is refused."
  (should (zettel-workspace-test-wire-host--breach
           #'zettel-workspace-wire-decode-host-ask-question "{\"questionText\":\"q?\"}")))

(ert-deftest zettel-workspace-test-wire-host-a-standing-offer-carrying-a-field-is-a-breach ()
  "The standing offer is empty: a field riding it is refused."
  (should (zettel-workspace-test-wire-host--breach
           #'zettel-workspace-wire-decode-host-ask-permission "{\"standingOffered\":{\"x\":1}}")))

;;;; ---- The standing gate ----

(ert-deftest zettel-workspace-test-wire-host-workspace-decodes-a-standing-cold-gate ()
  "A standing cold gate decodes as its arm."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace
                             "{\"none\":{},\"naming\":{},\"composerEntries\":{},\"gate\":{\"coldGate\":{}}}")
                            :gate)
                 '(:arm :cold-gate :value nil))))

(ert-deftest zettel-workspace-test-wire-host-workspace-without-a-gate-carries-none ()
  "An absent gate is the fact that no gate stands."
  (should (null (plist-get (zettel-workspace-test-wire-host--decode
                            #'zettel-workspace-wire-decode-host-workspace
                            "{\"none\":{},\"naming\":{},\"composerEntries\":{}}")
                           :gate))))

(ert-deftest zettel-workspace-test-wire-host-an-unassigned-gate-is-still-a-gate ()
  "Set-but-unassigned is a gate this build does not name: present, no arm."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-workspace
                             "{\"none\":{},\"naming\":{},\"composerEntries\":{},\"gate\":{}}")
                            :gate)
                 '(:arm nil :value nil))))

(ert-deftest zettel-workspace-test-wire-host-a-cold-gate-carrying-a-field-is-a-breach ()
  "The cold-gate arm is empty: a field riding it is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-gate
                  "{\"coldGate\":{\"tokens\":1}}")
                 '("HostGateColdGate" tokens "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-gate-arms-pinned ()
  "The gate's arms are exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_watch_host_workspace.pb.go"
                        "HostGate")
                       #'string<)
                 (sort (mapcar (lambda (arm) (symbol-name (car arm)))
                               zettel-workspace-wire-host-gate-arms)
                       #'string<))))

(ert-deftest zettel-workspace-test-wire-host-held-prompt-edit-without-a-turn-is-a-breach ()
  "The edit's turn is REQUIRED: a commit and a cancel echo it."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-held-prompt-edit
                  "{\"said\":{\"content\":{}},\"edit\":\"1\"}")
                 '("HostHeldPromptEdit" turn "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-held-prompt-edit-without-content-is-a-breach ()
  "The edit's content is REQUIRED: it is what the composer is filled with."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-held-prompt-edit
                  "{\"turn\":{\"value\":\"t\"},\"edit\":\"1\"}")
                 '("HostHeldPromptEdit" said "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-held-prompt-edit-refuses-an-unknown-field ()
  "An unknown key on HostHeldPromptEdit is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-held-prompt-edit
                  "{\"turn\":{\"value\":\"t\"},\"said\":{\"content\":{}},\"owner\":\"x\"}")
                 '("HostHeldPromptEdit" owner "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-workspace-refuses-an-unknown-field ()
  "An unknown key on HostWorkspace is refused at that level."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace
                  "{\"none\":{},\"naming\":{},\"composerEntries\":{},\"hibernated\":{}}")
                 '("HostWorkspace" hibernated "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-existing-without-an-id-is-a-breach ()
  "The session identity is hoisted over the standing and is required."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-existing "{\"terminal\":{}}")
                 '("HostSessionExisting" id "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-existing-without-a-standing-is-a-breach ()
  "A session that exists always has a standing."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-existing
                  "{\"id\":{\"value\":\"s\"}}")
                 '("HostSessionExisting" standing "oneof is unset"))))

;;;; ---- HostSessionLive ----

(defconst zettel-workspace-test-wire-host--minimal-live
  "{\"generation\":{\"value\":\"g\"},\"backfill\":{\"none\":{}},%s}"
  "A live session with only its required parts, plus a %s slot for a gate.")

(defun zettel-workspace-test-wire-host--live (extra)
  "Return a minimal HostSessionLive JSON carrying EXTRA."
  (format zettel-workspace-test-wire-host--minimal-live extra))

(defun zettel-workspace-test-wire-host--composer-of (arm-json)
  "Decode a minimal HostSessionLive carrying ARM-JSON and return its gate."
  (plist-get (zettel-workspace-test-wire-host--decode
              #'zettel-workspace-wire-decode-host-session-live
              (zettel-workspace-test-wire-host--live arm-json))
             :composer))

(ert-deftest zettel-workspace-test-wire-host-live-composer-open-arm ()
  "The `open' gate decodes to `:open'."
  (should (equal (zettel-workspace-test-wire-host--composer-of "\"open\":{}")
                 '(:arm :open :value nil))))

(ert-deftest zettel-workspace-test-wire-host-live-composer-merging-arm ()
  "The `merging' gate decodes to `:merging'."
  (should (equal (zettel-workspace-test-wire-host--composer-of "\"merging\":{}")
                 '(:arm :merging :value nil))))

(ert-deftest zettel-workspace-test-wire-host-live-composer-draining-arm ()
  "The `draining' gate decodes to `:draining'."
  (should (equal (zettel-workspace-test-wire-host--composer-of "\"draining\":{}")
                 '(:arm :draining :value nil))))

(ert-deftest zettel-workspace-test-wire-host-live-composer-restarting-arm ()
  "The `restarting' gate decodes to `:restarting'."
  (should (equal (zettel-workspace-test-wire-host--composer-of "\"restarting\":{}")
                 '(:arm :restarting :value nil))))

(ert-deftest zettel-workspace-test-wire-host-live-retired-merge-parked-is-refused ()
  "The retired `merge_parked' gate is refused as an unknown field.
A merge never parks (merge-landing.md, Landed change 1): tag 10 is
reserved, so a peer still sending it holds a schema this build does not."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-live
                  (zettel-workspace-test-wire-host--live "\"mergeParked\":{}"))
                 '("HostSessionLive" mergeParked "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-live-oneof-arms-match-the-bindings ()
  "The decoder's arm set is exactly what the frozen schema declares.
Read from the checked-in Go bindings, which carry HostSessionLive's
composer and vendor_info arms together."
  (let ((declared (sort (zettel-workspace-test--generated-oneof-arms
                         "zettel/v1/endpoint_watch_host_workspace.pb.go"
                         "HostSessionLive")
                        #'string<))
        (spelled (sort (list "open" "merging" "draining" "restarting" "claude")
                       #'string<)))
    (should (equal spelled declared))))

(ert-deftest zettel-workspace-test-wire-host-live-unset-composer-is-a-breach ()
  "A live session with no gate arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-live
                  "{\"generation\":{\"value\":\"g\"},\"backfill\":{\"none\":{}}}")
                 '("HostSessionLive" composer "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-live-two-composer-arms-is-a-breach ()
  "Two gates set is the same breach as none."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-live
                  (zettel-workspace-test-wire-host--live "\"open\":{},\"merging\":{}"))
                 '("HostSessionLive" composer "oneof has more than one arm set"))))

(ert-deftest zettel-workspace-test-wire-host-live-unset-vendor-info-is-legal ()
  "The vendor oneof stays UNSET while no vendor conversation exists yet."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-session-live
                             (zettel-workspace-test-wire-host--live "\"open\":{}"))
                            :vendor-info)
                 nil)))

(ert-deftest zettel-workspace-test-wire-host-live-vendor-claude-names-the-account ()
  "The claude arm names the conversation and the account it runs against."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-session-live
                             (zettel-workspace-test-wire-host--live
                              (concat "\"open\":{},\"claude\":{\"sessionId\":\"v\","
                                      "\"configDir\":\"/c\"}")))
                            :vendor-info)
                 '(:arm :claude :value (:session-id "v" :config-dir "/c")))))

(ert-deftest zettel-workspace-test-wire-host-live-without-a-generation-is-a-breach ()
  "The controller generation is required: fault windows scope to it."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-live
                  "{\"backfill\":{\"none\":{}},\"open\":{}}")
                 '("HostSessionLive" generation "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-live-without-backfill-is-a-breach ()
  "The never-blue signal is required on a live session."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-live
                  "{\"generation\":{\"value\":\"g\"},\"open\":{}}")
                 '("HostSessionLive" backfill "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-live-omitted-shim-attached-is-false ()
  "protojson omits the default, so an absent shimAttached is false."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-session-live
                             (zettel-workspace-test-wire-host--live "\"open\":{}"))
                            :shim-attached)
                 nil)))

(ert-deftest zettel-workspace-test-wire-host-live-empty-faults-is-the-empty-list ()
  "No standing faults decodes to the empty list, never to a breach."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-session-live
                             (zettel-workspace-test-wire-host--live "\"open\":{},\"faults\":[]"))
                            :faults)
                 nil)))

(ert-deftest zettel-workspace-test-wire-host-live-faults-decode-each-window ()
  "Each standing fault decodes its account and the instant it opened."
  (should (equal (plist-get (zettel-workspace-test-wire-host--decode
                             #'zettel-workspace-wire-decode-host-session-live
                             (zettel-workspace-test-wire-host--live
                              (concat "\"open\":{},\"faults\":["
                                      "{\"detail\":\"a\",\"openedAtMs\":\"7\",\"bounceDied\":{}},"
                                      "{\"detail\":\"b\",\"openedAtMs\":9,\"bounceUnknown\":{}}]")))
                            :faults)
                 '((:detail "a" :opened-at-ms 7
                    :kind (:arm :bounce-died :value nil))
                   (:detail "b" :opened-at-ms 9
                    :kind (:arm :bounce-unknown :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-live-refuses-an-unknown-field ()
  "An unknown key on the live standing is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-session-live
                  (zettel-workspace-test-wire-host--live "\"open\":{},\"hibernated\":true"))
                 '("HostSessionLive" hibernated "unknown field"))))

;;;; ---- HostBackfill ----

(ert-deftest zettel-workspace-test-wire-host-backfill-decodes-every-arm ()
  "Every backfill state arm decodes to its keyword."
  (dolist (case '(("{\"none\":{}}" (:arm :none :value nil))
                  ("{\"pending\":{}}" (:arm :pending :value nil))
                  ("{\"done\":{}}" (:arm :done :value nil))
                  ("{\"failed\":{\"detail\":\"parse error\"}}"
                   (:arm :failed :value (:detail "parse error")))))
    (should (equal (zettel-workspace-test-wire-host--decode
                    #'zettel-workspace-wire-decode-host-backfill (nth 0 case))
                   (nth 1 case)))))

(ert-deftest zettel-workspace-test-wire-host-backfill-unset-is-a-breach ()
  "A backfill message with no state arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-backfill "{}")
                 '("HostBackfill" state "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-backfill-unknown-arm-is-refused ()
  "An unmodeled backfill state is refused as an unknown field."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-backfill "{\"partial\":{}}")
                 '("HostBackfill" partial "unknown field"))))

;;;; ---- WatchDaemon ----

(defun zettel-workspace-test-wire-host--encode-breach (encoder value)
  "Return the `zettel-workspace-wire-error' data encoding VALUE with ENCODER
raises."
  (zettel-workspace-test-wire-host--quiet
    (condition-case err
        (progn (funcall encoder value) nil)
      (zettel-workspace-wire-error (cdr err)))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-request-names-emacs-its-build-focus-and-instance ()
  "Emacs connects as the `emacs' client, stating its elisp build, focus and
instance."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize (zettel-workspace-wire-encode-watch-daemon-request
                                    '(:client (:arm :emacs :value (:elisp-build "abc123"
                                                                   :focus (:arm :focused)
                                                                   :instance "emacs-7"))))))
                 "{\"emacs\":{\"elispBuild\":\"abc123\",\"focus\":{\"focused\":{}},\"instance\":{\"value\":\"emacs-7\"}}}")))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-emacs-states-its-process ()
  "A stated pid rides as the `process' the daemon measures."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize (zettel-workspace-wire-encode-watch-daemon-emacs
                                    '(:elisp-build "abc123" :focus (:arm :focused)
                                      :instance "emacs-7" :pid 4242))))
                 "{\"elispBuild\":\"abc123\",\"focus\":{\"focused\":{}},\"instance\":{\"value\":\"emacs-7\"},\"process\":{\"pid\":4242}}")))

(ert-deftest zettel-workspace-test-wire-host-editor-process-not-positive-is-refused ()
  "A pid that is not a positive integer is refused before anything is sent."
  (dolist (pid '(0 -1 "4242" nil))
    (should (equal (zettel-workspace-test-wire-host--encode-breach #'zettel-workspace-wire-encode-editor-process pid)
                   '("EditorProcess" pid "not a positive integer")))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-emacs-without-focus-is-refused ()
  "The focus is REQUIRED: the daemon decides banners on it from the first instant."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-watch-daemon-emacs '(:elisp-build "abc123" :instance "e"))
                 '("WatchDaemonEmacs" focus "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-emacs-without-instance-is-refused ()
  "The instance is REQUIRED: the daemon tells a restart from a reconnect by it."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-watch-daemon-emacs '(:elisp-build "abc123" :focus (:arm :focused)))
                 '("WatchDaemonEmacs" instance "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-editor-instance-empty-is-refused ()
  "An empty instance is refused before anything is sent."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-editor-instance "")
                 '("EditorInstance" value "required string is empty"))))

;;;; ---- EditorFocus and ReportEditorFocus ----

(ert-deftest zettel-workspace-test-wire-host-editor-focus-encodes-each-arm ()
  "Each focus arm encodes to its empty message."
  (dolist (case '((t . "{\"focus\":{\"focused\":{}}}")
                  (nil . "{\"focus\":{\"unfocused\":{}}}")))
    (should (equal (zettel-workspace-test-wire-host--quiet
                     (json-serialize
                      (zettel-workspace-wire-encode-report-editor-focus-request
                       (list :focus (zettel-workspace-wire-editor-focus (car case))))))
                   (cdr case)))))

(ert-deftest zettel-workspace-test-wire-host-editor-focus-unset-is-refused ()
  "A focus naming no arm never leaves Emacs."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-editor-focus nil)
                 '("EditorFocus" focus "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-without-focus-is-refused ()
  "The report's focus is REQUIRED."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-report-editor-focus-request nil)
                 '("ReportEditorFocusRequest" focus "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-decodes-no-gain ()
  "A report that was no gain answers the no_gain claim arm."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-editor-focus-response
                  "{\"success\":{\"noGain\":{}}}")
                 '(:arm :success :value (:claim (:arm :no-gain :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-decodes-nothing-held ()
  "A gain with no banner held answers the nothing_held claim arm."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-editor-focus-response
                  "{\"success\":{\"nothingHeld\":{}}}")
                 '(:arm :success :value (:claim (:arm :nothing-held :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-decodes-banner ()
  "A gain that claimed a banner names its workspace ref."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-editor-focus-response
                  "{\"success\":{\"banner\":{\"workspace\":{\"id\":\"ws1\",\"dir\":\"/work/ws1\"}}}}")
                 '(:arm :success :value
                   (:claim (:arm :banner :value (:workspace (:id "ws1" :dir "/work/ws1"))))))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-banner-without-workspace-is-refused ()
  "A claimed banner naming no workspace is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-editor-focus-response
                  "{\"success\":{\"banner\":{}}}")
                 '("ReportEditorFocusBannerClaimed" workspace "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-success-without-claim-is-refused ()
  "A success naming no claim arm is a contract breach, never a silent no-gain."
  (should (equal (car (zettel-workspace-test-wire-host--breach
                       #'zettel-workspace-wire-decode-report-editor-focus-response
                       "{\"success\":{}}"))
                 "ReportEditorFocusSuccess")))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-decodes-no-emacs-stream ()
  "The refusal names its cause: no Emacs stream stands."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-editor-focus-response
                  "{\"error\":{\"noEmacsStream\":{}}}")
                 '(:arm :error :value (:cause (:arm :no-emacs-stream :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-unknown-cause-is-refused ()
  "An unmodeled refusal cause is refused rather than silently dropped."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-editor-focus-response
                  "{\"error\":{\"busy\":{}}}")
                 '("ReportEditorFocusError" busy "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-report-editor-focus-claim-arms-match-the-bindings ()
  "The claim decoder's arm set is exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_report_editor_focus.pb.go"
                        "ReportEditorFocusSuccess")
                       #'string<)
                 (list "banner" "noGain" "nothingHeld"))))

(ert-deftest zettel-workspace-test-wire-host-editor-focus-arms-match-the-bindings ()
  "The focus encoder's arm set is exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/editor_focus.pb.go" "EditorFocus")
                       #'string<)
                 (list "focused" "unfocused"))))

;;;; ---- ReportRecencyReach ----

(ert-deftest zettel-workspace-test-wire-host-report-recency-reach-encodes-each-direction ()
  "Each reach names its workspace and its chord's presses."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-report-recency-reach-request
                     '(:reaches ((:workspace (:id "a" :dir "/w/a") :direction (:arm :older :value (:presses 1)))
                                 (:workspace (:id "b" :dir "/w/b") :direction (:arm :newer :value (:presses 3))))))))
                 (concat "{\"reaches\":[{\"workspace\":{\"id\":\"a\",\"dir\":\"/w/a\"},\"older\":{\"presses\":1}},"
                         "{\"workspace\":{\"id\":\"b\",\"dir\":\"/w/b\"},\"newer\":{\"presses\":3}}]}"))))

(ert-deftest zettel-workspace-test-wire-host-report-recency-reach-encodes-no-reach ()
  "A report reaching nothing states an empty list, replacing the daemon's reach."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize (zettel-workspace-wire-encode-report-recency-reach-request '(:reaches nil))))
                 "{\"reaches\":[]}")))

(ert-deftest zettel-workspace-test-wire-host-recency-reach-without-workspace-is-refused ()
  "A reach naming no workspace never leaves Emacs."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-recency-reach '(:direction (:arm :older :value (:presses 1))))
                 '("RecencyReach" workspace "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-recency-reach-without-direction-is-refused ()
  "A reach naming no chord never leaves Emacs."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-recency-reach '(:workspace (:id "a" :dir "/w/a")))
                 '("RecencyReach" direction "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-recency-reach-of-zero-presses-is-refused ()
  "A reach is at least one press."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-recency-reach
                  '(:workspace (:id "a" :dir "/w/a") :direction (:arm :newer :value (:presses 0))))
                 '("RecencyReachNewer" presses "expected a positive integer"))))

(ert-deftest zettel-workspace-test-wire-host-report-recency-reach-decodes-success ()
  "A taken report answers the empty success."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-recency-reach-response "{\"success\":{}}")
                 '(:arm :success :value nil))))

(ert-deftest zettel-workspace-test-wire-host-report-recency-reach-decodes-no-emacs-stream ()
  "The refusal names its cause: no Emacs stream stands."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-recency-reach-response "{\"error\":{\"noEmacsStream\":{}}}")
                 '(:arm :error :value (:cause (:arm :no-emacs-stream :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-report-recency-reach-unknown-cause-is-refused ()
  "An unmodeled refusal cause is refused rather than silently dropped."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-recency-reach-response "{\"error\":{\"busy\":{}}}")
                 '("ReportRecencyReachError" busy "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-recency-reach-direction-arms-match-the-bindings ()
  "The direction encoder's arm set is exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_report_recency_reach.pb.go" "RecencyReach")
                       #'string<)
                 (list "newer" "older"))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-request-without-a-client-is-refused ()
  "The client arm is REQUIRED: a request naming none never leaves Emacs."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-watch-daemon-request nil)
                 '("WatchDaemonRequest" client "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-request-refuses-the-webview-arm ()
  "Emacs never connects as a webview, so the codec has no spelling for it."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-watch-daemon-request
                  '(:client (:arm :webview :value nil)))
                 '("WatchDaemonRequest" client "unknown oneof arm"))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-emacs-empty-build-is-refused ()
  "An EMPTY elisp build is refused before anything is sent."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-watch-daemon-emacs '(:elisp-build "" :focus (:arm :focused)))
                 '("WatchDaemonEmacs" elispBuild "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-emacs-unset-build-is-refused ()
  "An UNSET elisp build is refused before anything is sent."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-watch-daemon-emacs nil)
                 '("WatchDaemonEmacs" elispBuild "required field is unset"))))

(ert-deftest zettel-workspace-test-wire-host-watch-daemon-request-arms-pinned ()
  "The request's client arms are the frozen schema's; Emacs spells `emacs' alone."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_watch_daemon.pb.go" "WatchDaemonRequest")
                       #'string<)
                 '("emacs" "webview"))))

(ert-deftest zettel-workspace-test-wire-host-daemon-push-arms-pinned ()
  "The daemon stream's push arms are exactly what the frozen schema declares.
`newsDigest' is a webview stream's alone: the daemon never sends it to an
Emacs stream, so Emacs's decoder does not accept it and would report one
as a contract breach.  `elispCurrent' is an Emacs stream's verdict, its
first frame.  The retired `startup' arm is gone: the editor's opens are
OpenTabs streams."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_watch_daemon.pb.go" "WatchDaemonResponse")
                       #'string<)
                 (sort (list "shutdownAnnounced" "drainScheduled" "drainCancelled"
                             "mutationProgress" "reloadElisp" "elispCurrent" "ending" "faultsStanding"
                             "persistentWifi" "newsDigest" "reloadWebhost" "newThreadRequested"
                             "addRepositoryRequested" "notificationClicked" "selectRequested" "evaluate" "projectCreated")
                       #'string<))))

;;;; ---- OpenTabs ----

(defconst zettel-workspace-test-wire-host--ref-json "{\"id\":\"w1\",\"dir\":\"/t/w1\"}"
  "One workspace ref.")

(ert-deftest zettel-workspace-test-wire-host-open-tabs-encodes-each-page-arm ()
  "Each workspace of the request carries its ref and its page arm."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (zettel-workspace-wire-encode-open-tabs-request
                    '(:workspaces ((:workspace (:id "w1" :dir "/t/w1") :page (:arm :loading :value nil))
                                   (:workspace (:id "w2" :dir "/t/w2") :page (:arm :none :value nil))))))
                 '((workspaces . [((workspace (id . "w1") (dir . "/t/w1")) (loading))
                                  ((workspace (id . "w2") (dir . "/t/w2")) (none))])))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-refuses-an-empty-request ()
  "A request naming no workspace is refused before it is sent."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-open-tabs-request '(:workspaces nil))
                 '("OpenTabsRequest" workspaces "expected a non-empty list"))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-refuses-a-workspace-with-no-page-arm ()
  "A workspace whose page arm is unset is refused before it is sent."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-open-tabs-request
                  '(:workspaces ((:workspace (:id "w1" :dir "/t/w1")))))
                 '("OpenTabsWorkspace" page "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-decodes-each-step ()
  "Every step arm decodes to its keyword and payload."
  (dolist (case
           '(("startingSession" "{}" :starting-session nil)
             ("waking" "{}" :waking nil)
             ("resuming" "{}" :resuming nil)
             ("vendorRetrying" "{\"attempt\":2}" :vendor-retrying (:attempt 2))
             ("vendorRejected" "{\"cause\":\"bad key\"}" :vendor-rejected (:cause "bad key"))
             ("vendorFailed" "{}" :vendor-failed nil)
             ("coldGate" "{}" :cold-gate nil)
             ("offline" "{}" :offline nil)
             ("served" "{}" :served nil)
             ("pageConnected" "{}" :page-connected nil)
             ("pageDrawn" "{}" :page-drawn nil)
             ("conversationRead" "{}" :conversation-read nil)
             ("resumingCutTurn" "{}" :resuming-cut-turn nil)))
    (let ((frame (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-open-tabs-response
                  (format "{\"step\":{\"workspace\":%s,\"atMs\":\"5\",\"%s\":%s}}"
                          zettel-workspace-test-wire-host--ref-json (nth 0 case) (nth 1 case)))))
      (should (equal frame (list :arm :step
                                 :value (list :workspace '(:id "w1" :dir "/t/w1") :at-ms 5
                                              :step (list :arm (nth 2 case) :value (nth 3 case)))))))))

(defconst zettel-workspace-test-wire-host--row-json
  (concat "{\"workspace\":{\"workspace\":{\"id\":\"w1\",\"dir\":\"/t/w1\"}},"
          "\"name\":{\"text\":\"one\"},"
          "\"current\":{},\"when\":{\"noTurnRunning\":{}},\"detail\":{},\"finished\":{},"
          "\"availability\":{\"available\":{}},\"click\":{\"select\":{}},\"lastUpdated\":{\"atMs\":\"1\"},\"ready\":{},"
          "\"visibility\":{\"unselectedVisible\":{}},\"page\":{\"loaded\":{}}}")
  "A minimal valid RosterRow for workspace w1.")

(defun zettel-workspace-test-wire-host--opened (arm value)
  "Decode an `opened' frame for w1 whose outcome is ARM carrying VALUE (JSON)."
  (plist-get (plist-get (zettel-workspace-test-wire-host--decode
                         #'zettel-workspace-wire-decode-open-tabs-response
                         (format "{\"opened\":{\"workspace\":%s,\"atMs\":\"5\",\"%s\":%s}}"
                                 zettel-workspace-test-wire-host--ref-json arm value))
                        :value)
             :outcome))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-ready-carries-its-row ()
  "A ready answer decodes the workspace's roster row."
  (let ((outcome (zettel-workspace-test-wire-host--opened
                  "ready" (format "{\"row\":%s}" zettel-workspace-test-wire-host--row-json))))
    (should (equal (list (plist-get outcome :arm)
                         (plist-get (plist-get (plist-get (plist-get (plist-get (plist-get outcome :value) :listing)
                                                                     :value)
                                                          :workspace)
                                               :workspace)
                                    :id))
                   '(:ready "w1")))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-ready-lists-a-thread ()
  "A ready answer for a chat thread decodes its thread listing."
  (should (equal (plist-get (plist-get (zettel-workspace-test-wire-host--opened "ready" "{\"thread\":{}}")
                                       :value)
                            :listing)
                 '(:arm :thread :value nil))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-ready-carries-its-roster-revision ()
  "A ready answer decodes the revision its row was taken from."
  (should (equal (plist-get (plist-get (zettel-workspace-test-wire-host--opened
                                        "ready" (format "{\"row\":%s,\"rosterRevision\":\"7\"}"
                                                        zettel-workspace-test-wire-host--row-json))
                                       :value)
                            :roster-revision)
                 7)))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-ready-without-a-listing-is-a-breach ()
  "A ready answer listing the workspace neither as a row nor as a thread is a
breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-open-tabs-opened-ready "{}")
                 '("OpenTabsOpenedReady" listing "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-failed-carries-its-reason-and-row ()
  "A failed answer decodes its reason and the workspace's roster row."
  (let ((value (plist-get (zettel-workspace-test-wire-host--opened
                           "failed" (format "{\"reason\":\"spawn refused\",\"row\":%s}"
                                            zettel-workspace-test-wire-host--row-json))
                          :value)))
    (should (equal (list (plist-get value :reason)
                         (plist-get (plist-get (plist-get (plist-get (plist-get value :listing) :value)
                                                         :workspace)
                                              :workspace)
                                   :id))
                   '("spawn refused" "w1")))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-decodes-each-other-outcome ()
  "The hidden and refused outcomes decode to their keyword and payload."
  (dolist (case
           '(("hidden" "{}" :hidden nil)
             ("refused" "{\"unknownWorkspace\":{}}" :refused (:cause (:arm :unknown-workspace :value nil)))
             ("refused" "{\"workspaceRefMismatch\":{\"registryDir\":\"/r\"}}"
              :refused (:cause (:arm :workspace-ref-mismatch :value (:registry-dir "/r"))))
             ("refused" "{\"transferringAway\":{\"address\":\"127.0.0.1:9\"}}"
              :refused (:cause (:arm :transferring-away :value (:address "127.0.0.1:9"))))
             ("refused" "{\"notYetAdopted\":{}}" :refused (:cause (:arm :not-yet-adopted :value (:address nil))))))
    (should (equal (zettel-workspace-test-wire-host--opened (nth 0 case) (nth 1 case))
                   (list :arm (nth 2 case) :value (nth 3 case))))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-decodes-the-finish ()
  "The finish decodes its counts and its failed workspaces."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-open-tabs-response
                  (format "{\"finished\":{\"ready\":1,\"total\":2,\"failed\":[{\"workspace\":%s,\"name\":\"one\"}]}}"
                          zettel-workspace-test-wire-host--ref-json))
                 '(:arm :finished
                   :value (:ready 1 :total 2 :failed ((:workspace (:id "w1" :dir "/t/w1") :name "one")))))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-an-unset-frame-is-a-breach ()
  "A frame naming no arm is a contract breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-open-tabs-response "{}")
                 '("OpenTabsResponse" frame "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-step-arms-pinned ()
  "The step arms are exactly the frozen schema's."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_open_tabs.pb.go" "OpenTabsStep")
                       #'string<)
                 (sort (mapcar (lambda (arm) (symbol-name (car arm)))
                               zettel-workspace-wire-open-tabs-step-arms)
                       #'string<))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-outcome-arms-pinned ()
  "The opened outcome arms are exactly the frozen schema's."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_open_tabs.pb.go" "OpenTabsOpened")
                       #'string<)
                 (sort (mapcar (lambda (arm) (symbol-name (car arm)))
                               zettel-workspace-wire-open-tabs-opened-arms)
                       #'string<))))

(ert-deftest zettel-workspace-test-wire-host-open-tabs-refusal-arms-pinned ()
  "The refusal cause arms are exactly the frozen schema's."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_open_tabs.pb.go" "OpenTabsOpenedRefused")
                       #'string<)
                 (sort (mapcar (lambda (arm) (symbol-name (car arm)))
                               zettel-workspace-wire-open-tabs-refused-arms)
                       #'string<))))

(defconst zettel-workspace-test-wire-host--standing-fault-json
  (concat "{\"faultId\":\"f-1\",\"line\":\"deploy failed: build webapp: tsc\","
          "\"fault\":{\"detail\":\"the deploy failed\",\"deployFailed\":{\"build\":"
          "{\"step\":\"webapp\",\"detail\":\"tsc\",\"log\":\"/s/build.log\"}}},"
          "\"openedAtMs\":\"1756400000000\"}")
  "One standing loud fault: a failed deploy's build.")

(ert-deftest zettel-workspace-test-wire-host-faults-standing-decodes-each-fault ()
  "The standing loud faults decode to their id, line, typed fault and instant."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"faultsStanding\":{\"faults\":["
                          zettel-workspace-test-wire-host--standing-fault-json "]}}"))
                 '(:arm :faults-standing
                   :value (:faults
                           ((:fault-id "f-1"
                             :line "deploy failed: build webapp: tsc"
                             :fault (:detail "the deploy failed"
                                     :kind (:arm :deploy-failed
                                            :value (:step (:arm :build
                                                           :value (:step "webapp" :detail "tsc"
                                                                   :log "/s/build.log")))))
                             :opened-at-ms 1756400000000)))))))

(ert-deftest zettel-workspace-test-wire-host-persistent-wifi-push-decodes-the-standing ()
  "The persistent-wifi push decodes through the standing's one codec."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"persistentWifi\":{\"notJoined\":{},\"on\":{}}}")
                 '(:arm :persistent-wifi
                   :value (:wifi (:arm :not-joined :value nil) :mode (:arm :on :value nil)
                           :lid nil :quiet nil :service-unreachable nil :ac-hold nil)))))

(ert-deftest zettel-workspace-test-wire-host-persistent-wifi-push-decodes-the-unreachable-service ()
  "The persistent-wifi push of an unreachable service decodes its detail."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"persistentWifi\":{\"serviceUnreachable\":{\"detail\":\"not answered\"}}}")
                 '(:arm :persistent-wifi
                   :value (:wifi nil :mode nil :lid nil :quiet nil
                           :service-unreachable (:detail "not answered") :ac-hold nil)))))

(ert-deftest zettel-workspace-test-wire-host-persistent-wifi-push-decodes-the-ac-hold ()
  "The persistent-wifi push of a mode AC power holds on decodes the hold."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"persistentWifi\":{\"joined\":{},\"on\":{},\"lidOpen\":{},\"acHold\":{\"storedOn\":true}}}")
                 '(:arm :persistent-wifi
                   :value (:wifi (:arm :joined :value (:network-name nil))
                           :mode (:arm :on :value nil)
                           :lid (:arm :lid-open :value nil) :quiet nil
                           :service-unreachable nil :ac-hold (:stored-on t))))))

(ert-deftest zettel-workspace-test-wire-host-reload-webhost-push-decodes-its-build ()
  "The web view host's reload push decodes to the build it names."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"reloadWebhost\":{\"build\":\"Web2\"}}")
                 '(:arm :reload-webhost :value (:build "Web2")))))

(ert-deftest zettel-workspace-test-wire-host-reload-webhost-without-a-build-is-refused ()
  "A host reload naming no build is a breach, never a reload to attempt."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-reload-webhost "{}")
                 '("DaemonReloadWebhost" build "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-new-thread-requested-push-decodes ()
  "The sidebar's new-thread button reaches Emacs as its own empty push arm."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response "{\"newThreadRequested\":{}}")
                 '(:arm :new-thread-requested :value nil))))

(ert-deftest zettel-workspace-test-wire-host-add-repository-requested-push-decodes ()
  "The sidebar's \"Add existing\" button reaches Emacs as its own empty push arm."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response "{\"addRepositoryRequested\":{}}")
                 '(:arm :add-repository-requested :value nil))))

(ert-deftest zettel-workspace-test-wire-host-add-repository-requested-refuses-a-field ()
  "The push is deliberately empty: a field on it is a contract breach."
  (should-error (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-watch-daemon-response
                 "{\"addRepositoryRequested\":{\"dir\":\"/x\"}}")))

(ert-deftest zettel-workspace-test-wire-host-faults-standing-empty-is-none-standing ()
  "An empty standing set decodes to no faults: the last one closed."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response "{\"faultsStanding\":{}}")
                 '(:arm :faults-standing :value (:faults nil)))))

(ert-deftest zettel-workspace-test-wire-host-standing-fault-without-an-id-is-refused ()
  "A standing fault without an id is a breach: the id is what a client surfaces a
fault once by."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-standing-fault
                  "{\"line\":\"x\",\"fault\":{}}")
                 '("DaemonStandingFault" faultId "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-standing-fault-without-a-line-is-refused ()
  "A standing fault without a line is a breach: the line is the one sentence a
client shows."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-standing-fault
                  "{\"faultId\":\"f-1\",\"fault\":{}}")
                 '("DaemonStandingFault" line "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-standing-fault-without-its-fault-is-refused ()
  "A standing fault without its fault is a breach: the typed fault is required."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-standing-fault
                  "{\"faultId\":\"f-1\",\"line\":\"x\"}")
                 '("DaemonStandingFault" fault "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-standing-fault-with-an-unknown-field-is-refused ()
  "A standing fault with an unknown field is a breach: a field the message does not
declare is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-daemon-standing-fault
                  "{\"faultId\":\"f-1\",\"line\":\"x\",\"fault\":{},\"extra\":1}")
                 '("DaemonStandingFault" extra "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-daemon-ending-decodes-to-its-arm ()
  "The daemon stream's planned ending decodes to the `:ending' arm."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response "{\"ending\":{}}")
                 '(:arm :ending :value nil))))

(ert-deftest zettel-workspace-test-wire-host-host-push-arms-pinned ()
  "The host stream's push arms are exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_watch_host_workspace.pb.go"
                        "WatchHostWorkspaceResponse")
                       #'string<)
                 (sort (list "host" "transferred" "reloadWebapp"
                             "openInEditor" "openCommitLog" "runInTerminal" "ending" "selection"
                             "finalResponseClicked" "loadPageRequested" "composeEntry"
                             "chatTextHighlighted" "transferWithdrawn" "responseTextHighlighted"
                             "responseQuestion" "mentions" "mentionTargets" "composerSelections")
                       #'string<))))

(ert-deftest zettel-workspace-test-wire-host-host-ending-decodes-to-its-arm ()
  "The host stream's planned ending decodes to the `:ending' arm."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-host-workspace-response "{\"ending\":{}}")
                 '(:arm :ending :value nil))))

(ert-deftest zettel-workspace-test-wire-host-reload-elisp-decodes-its-root-and-build ()
  "A deploy's reload push carries the root to load from and the build it is."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"reloadElisp\":{\"moduleRoot\":\"/r/zettel/\",\"build\":\"b1\"}}")
                 '(:arm :reload-elisp
                   :value (:module-root "/r/zettel/" :build "b1")))))

(ert-deftest zettel-workspace-test-wire-host-reload-elisp-without-a-root-is-a-breach ()
  "The root is REQUIRED: without it Emacs cannot check the reload is its own."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"reloadElisp\":{\"build\":\"b1\"}}")
                 '("DaemonReloadElisp" moduleRoot "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-reload-elisp-without-a-build-is-a-breach ()
  "The build is REQUIRED: it is what Emacs reports from then on."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"reloadElisp\":{\"moduleRoot\":\"/r/\"}}")
                 '("DaemonReloadElisp" build "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-reload-elisp-unknown-field-is-refused ()
  "A field the reload does not declare is refused, never guessed at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"reloadElisp\":{\"moduleRoot\":\"/r/\",\"build\":\"b\",\"partial\":true}}")
                 '("DaemonReloadElisp" partial "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-elisp-current-decodes-its-build ()
  "The stream's current verdict carries the checkout's build it matched."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"elispCurrent\":{\"build\":\"b1\"}}")
                 '(:arm :elisp-current :value (:build "b1")))))

(ert-deftest zettel-workspace-test-wire-host-elisp-current-without-a-build-is-a-breach ()
  "The build is REQUIRED: a verdict naming no build accepts nothing."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"elispCurrent\":{}}")
                 '("DaemonElispCurrent" build "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-elisp-current-unknown-field-is-refused ()
  "A field the verdict does not declare is refused, never guessed at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"elispCurrent\":{\"build\":\"b\",\"partial\":true}}")
                 '("DaemonElispCurrent" partial "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-shutdown-announced-carries-the-successor ()
  "A handover announcement carries the address Emacs dual-attaches to."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"shutdownAnnounced\":{\"address\":\"127.0.0.1:5051\","
                          "\"cause\":{\"selfMergeRollout\":{}},"
                          "\"expectedOutageMs\":\"4000\","
                          "\"mintedAtMs\":\"1756400000000\"}}"))
                 '(:arm :shutdown-announced
                   :value (:address "127.0.0.1:5051"
                           :cause (:arm :self-merge-rollout :value nil)
                           :expected-outage-ms 4000
                           :minted-at-ms 1756400000000)))))

(ert-deftest zettel-workspace-test-wire-host-shutdown-announced-without-address-is-a-bounce ()
  "UNSET address is a PLAIN BOUNCE: nil, never an empty-string sentinel."
  (should (equal (plist-get (plist-get
                             (zettel-workspace-test-wire-host--decode
                              #'zettel-workspace-wire-decode-watch-daemon-response
                              (concat "{\"shutdownAnnounced\":{"
                                      "\"cause\":{\"selfMergeRollout\":{}},"
                                      "\"expectedOutageMs\":\"4000\","
                                      "\"mintedAtMs\":\"1\"}}"))
                             :value)
                            :address)
                 nil)))

(ert-deftest zettel-workspace-test-wire-host-shutdown-cause-scheduled-drain-nests-its-reason ()
  "A scheduled drain's cause carries the typed drain reason."
  (should (equal (plist-get (plist-get
                             (zettel-workspace-test-wire-host--decode
                              #'zettel-workspace-wire-decode-watch-daemon-response
                              (concat "{\"shutdownAnnounced\":{\"cause\":{"
                                      "\"scheduledDrain\":{\"reason\":{\"deploy\":{}}}},"
                                      "\"expectedOutageMs\":\"1\",\"mintedAtMs\":\"1\"}}"))
                             :value)
                            :cause)
                 '(:arm :scheduled-drain
                   :value (:reason (:arm :deploy :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-shutdown-cause-immediate-nests-its-reason ()
  "An immediate operator shutdown carries the operator's note."
  (should (equal (plist-get (plist-get
                             (zettel-workspace-test-wire-host--decode
                              #'zettel-workspace-wire-decode-watch-daemon-response
                              (concat "{\"shutdownAnnounced\":{\"cause\":{"
                                      "\"immediate\":{\"reason\":{\"operator\":"
                                      "{\"note\":\"hotfix\"}}}},"
                                      "\"expectedOutageMs\":\"1\",\"mintedAtMs\":\"1\"}}"))
                             :value)
                            :cause)
                 '(:arm :immediate
                   :value (:reason (:arm :operator :value (:note "hotfix")))))))

(ert-deftest zettel-workspace-test-wire-host-shutdown-without-a-cause-is-a-breach ()
  "The cause is not optional: an unexplained retirement is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"shutdownAnnounced\":{\"expectedOutageMs\":\"1\","
                          "\"mintedAtMs\":\"1\"}}"))
                 '("DaemonShutdownAnnounced" cause "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-shutdown-cause-unset-is-a-breach ()
  "A cause message with no arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"shutdownAnnounced\":{\"cause\":{},"
                          "\"expectedOutageMs\":\"1\",\"mintedAtMs\":\"1\"}}"))
                 '("DaemonShutdownCause" kind "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-drain-scheduled-carries-its-instant ()
  "The standing drain schedule ships its deadline instant and its reason."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"drainScheduled\":{\"atMs\":\"1756400000000\","
                          "\"reason\":{\"maintenance\":{}}}}"))
                 '(:arm :drain-scheduled
                   :value (:at-ms 1756400000000
                           :reason (:arm :maintenance :value nil))))))

(ert-deftest zettel-workspace-test-wire-host-drain-scheduled-without-a-reason-is-a-breach ()
  "Every client's banner names the reason, so it is required."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"drainScheduled\":{\"atMs\":\"1\"}}")
                 '("DaemonDrainScheduled" reason "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-drain-cancelled-is-presence-alone ()
  "Presence is the fact: the schedule was cancelled."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"drainCancelled\":{}}")
                 '(:arm :drain-cancelled :value nil))))

(ert-deftest zettel-workspace-test-wire-host-daemon-push-unset-is-a-breach ()
  "A daemon push carrying no arm is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response "{}")
                 '("WatchDaemonResponse" push "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-daemon-push-unknown-arm-is-refused ()
  "An unmodeled daemon push arm is refused as an unknown field."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  "{\"configReloaded\":{}}")
                 '("WatchDaemonResponse" configReloaded "unknown field"))))

;;;; ---- <Rpc>Error cause arms (landing 4) --------------------------------
;;
;; One test per arm the proto declares, plus the unset and unknown refusals
;; and the pin against the checked-in Go bindings — the PROTO is the arm
;; list, and the pin is what makes a landed arm the codec has not been taught
;; fail loudly instead of decoding as an unknown key.

(ert-deftest zettel-workspace-test-wire-host-register-error-not-a-worktree-arm ()
  "RegisterWorkspaceError's `not_a_worktree' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspace-error
                  "{\"notAWorktree\":{}}")
                 '(:cause (:arm :not-a-worktree :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-register-error-inside-temporary-directory-arm ()
  "RegisterWorkspaceError's `inside_temporary_directory' arm decodes with the
dir and the temporary root it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspace-error
                  "{\"insideTemporaryDirectory\":{\"dir\":\"/private/tmp/scratch\",\"temporaryRoot\":\"/private/tmp\"}}")
                 '(:cause (:arm :inside-temporary-directory :value (:dir "/private/tmp/scratch" :temporary-root "/private/tmp"))))))

(ert-deftest zettel-workspace-test-wire-host-register-error-unset-cause-is-a-breach ()
  "RegisterWorkspaceError with no arm set says nothing actionable, so it is a
breach."
  (should (equal (zettel-workspace-test-wire-host--breach #'zettel-workspace-wire-decode-register-workspace-error "{}")
                 '("RegisterWorkspaceError" cause "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-register-error-unknown-arm-is-a-breach ()
  "An arm RegisterWorkspaceError does not declare here is refused, never
guessed at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-register-workspace-error "{\"noSuchArm\":{}}")
                 '("RegisterWorkspaceError" noSuchArm "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-register-error-arms-pinned ()
  "RegisterWorkspaceError's arm set is exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_register_workspace.pb.go" "RegisterWorkspaceError")
                       #'string<)
                 (sort (list "notAWorktree" "insideTemporaryDirectory" "parentNotOpen" "transferringAway")
                       #'string<))))

(ert-deftest zettel-workspace-test-wire-host-register-error-transferring-away-arm ()
  "RegisterWorkspaceError's `transferring_away' arm decodes the successor's
address the workspace registers at."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspace-error
                  "{\"transferringAway\":{\"address\":\"127.0.0.1:7001\"}}")
                 '(:cause (:arm :transferring-away :value (:address "127.0.0.1:7001"))))))

(ert-deftest zettel-workspace-test-wire-host-register-error-parent-not-open-arm ()
  "RegisterWorkspaceError's `parent_not_open' arm decodes its parent and state."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-register-workspace-error
                  "{\"parentNotOpen\":{\"parent\":{\"id\":\"p\",\"dir\":\"/w/p\"},\"finished\":{}}}")
                 '(:cause (:arm :parent-not-open
                           :value (:parent (:id "p" :dir "/w/p") :state (:arm :finished :value nil)))))))

(ert-deftest zettel-workspace-test-wire-host-select-error-unknown-workspace-arm ()
  "SelectWorkspaceError's `unknown_workspace' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-error
                  "{\"unknownWorkspace\":{}}")
                 '(:cause (:arm :unknown-workspace :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-select-error-workspace-ref-mismatch-arm ()
  "SelectWorkspaceError's `workspace_ref_mismatch' arm decodes with everything
it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-error
                  "{\"workspaceRefMismatch\":{\"registryDir\":\"/w/registry\"}}")
                 '(:cause (:arm :workspace-ref-mismatch :value (:registry-dir "/w/registry"))))))

(ert-deftest zettel-workspace-test-wire-host-select-error-transferring-away-arm ()
  "SelectWorkspaceError's `transferring_away' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-error
                  "{\"transferringAway\":{\"address\":\"127.0.0.1:9999\"}}")
                 '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9999"))))))

(ert-deftest zettel-workspace-test-wire-host-select-error-not-yet-adopted-arm ()
  "SelectWorkspaceError's `not_yet_adopted' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-error
                  "{\"notYetAdopted\":{}}")
                 '(:cause (:arm :not-yet-adopted :value (:address nil))))))

(ert-deftest zettel-workspace-test-wire-host-select-error-standing-down-arm ()
  "SelectWorkspaceError's `standing_down' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-select-workspace-error
                  "{\"standingDown\":{}}")
                 '(:cause (:arm :standing-down :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-select-error-unset-cause-is-a-breach ()
  "SelectWorkspaceError with no arm set says nothing actionable, so it is a
breach."
  (should (equal (zettel-workspace-test-wire-host--breach #'zettel-workspace-wire-decode-select-workspace-error "{}")
                 '("SelectWorkspaceError" cause "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-select-error-unknown-arm-is-a-breach ()
  "An arm SelectWorkspaceError does not declare here is refused, never guessed
at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-select-workspace-error "{\"noSuchArm\":{}}")
                 '("SelectWorkspaceError" noSuchArm "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-select-error-arms-pinned ()
  "SelectWorkspaceError's arm set is exactly what the frozen schema declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_select_workspace.pb.go" "SelectWorkspaceError")
                       #'string<)
                 (sort (list "unknownWorkspace" "workspaceRefMismatch" "transferringAway" "notYetAdopted" "standingDown")
                       #'string<))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-unknown-workspace-arm ()
  "AdoptHostWorkspaceError's `unknown_workspace' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"unknownWorkspace\":{}}")
                 '(:cause (:arm :unknown-workspace :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-workspace-ref-mismatch-arm ()
  "AdoptHostWorkspaceError's `workspace_ref_mismatch' arm decodes with
everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"workspaceRefMismatch\":{\"registryDir\":\"/w/registry\"}}")
                 '(:cause (:arm :workspace-ref-mismatch :value (:registry-dir "/w/registry"))))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-transferring-away-arm ()
  "AdoptHostWorkspaceError's `transferring_away' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"transferringAway\":{\"address\":\"127.0.0.1:9999\"}}")
                 '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9999"))))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-not-yet-adopted-arm ()
  "AdoptHostWorkspaceError's `not_yet_adopted' arm decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"notYetAdopted\":{}}")
                 '(:cause (:arm :not-yet-adopted :value (:address nil))))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-no-transfer-announced-arm ()
  "AdoptHostWorkspaceError's `no_transfer_announced' arm decodes with
everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"noTransferAnnounced\":{}}")
                 '(:cause (:arm :no-transfer-announced :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-participant-not-expected-arm ()
  "AdoptHostWorkspaceError's `participant_not_expected' arm decodes with
everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"participantNotExpected\":{}}")
                 '(:cause (:arm :participant-not-expected :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-transfer-deferred-arm ()
  "AdoptHostWorkspaceError's `transfer_deferred' arm decodes with
everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error
                  "{\"transferDeferred\":{}}")
                 '(:cause (:arm :transfer-deferred :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-unset-cause-is-a-breach ()
  "AdoptHostWorkspaceError with no arm set says nothing actionable, so it is a
breach."
  (should (equal (zettel-workspace-test-wire-host--breach #'zettel-workspace-wire-decode-adopt-host-workspace-error "{}")
                 '("AdoptHostWorkspaceError" cause "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-unknown-arm-is-a-breach ()
  "An arm AdoptHostWorkspaceError does not declare here is refused, never
guessed at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-adopt-host-workspace-error "{\"noSuchArm\":{}}")
                 '("AdoptHostWorkspaceError" noSuchArm "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-adopt-error-arms-pinned ()
  "AdoptHostWorkspaceError's arm set is exactly what the frozen schema
declares."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_adopt_host_workspace.pb.go" "AdoptHostWorkspaceError")
                       #'string<)
                 (sort (list "unknownWorkspace" "workspaceRefMismatch" "transferringAway" "notYetAdopted" "noTransferAnnounced" "participantNotExpected" "transferDeferred")
                       #'string<))))

;;;; ---- HostFault kinds (landing 4) --------------------------------------
;;
;; The eight session-controller fault classes, shared verbatim with
;; SessionHealth's SessionFault: the stream reporting a fault never changes
;; its class.

(ert-deftest zettel-workspace-test-wire-host-fault-shim-start-failed-kind ()
  "HostFault's `shim_start_failed' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"shimStartFailed\":{\"exitCode\":3,\"stderrTail\":\"panic\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :shim-start-failed :value (:exit-code 3 :stderr-tail "panic"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-shim-died-kind ()
  "HostFault's `shim_died' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"shimDied\":{\"exitCode\":9}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :shim-died :value (:exit-code 9))))))

(ert-deftest zettel-workspace-test-wire-host-fault-link-severed-kind ()
  "HostFault's `link_severed' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"linkSevered\":{}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :link-severed :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-fault-resume-failed-kind ()
  "HostFault's `resume_failed' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"resumeFailed\":{\"cause\":\"no transcript\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :resume-failed :value (:cause "no transcript"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-bounce-died-kind ()
  "HostFault's `bounce_died' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"bounceDied\":{}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :bounce-died :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-fault-bounce-unknown-kind ()
  "HostFault's `bounce_unknown' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"bounceUnknown\":{}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :bounce-unknown :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-fault-classifier-failed-kind ()
  "HostFault's `classifier_failed' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"classifierFailed\":{\"detail\":\"regex blew up\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :classifier-failed :value (:detail "regex blew up"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-shim-reported-kind ()
  "HostFault's `shim_reported' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"shimReported\":{\"component\":\"stdout\",\"kind\":\"parse\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :shim-reported :value (:component "stdout" :kind "parse"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-conversation-abandoned-kind ()
  "HostFault's `conversation_abandoned' kind decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"conversationAbandoned\":{\"vendorSessionId\":\"vs-9\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :conversation-abandoned :value (:vendor-session-id "vs-9"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-session-absent-kind ()
  "HostFault's `session_absent' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"sessionAbsent\":{}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :session-absent :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-fault-watch-open-refused-kind ()
  "HostFault's `watch_open_refused' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"watchOpenRefused\":{\"operation\":\"WatchTranscript\",\"handle\":\"h-3\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :watch-open-refused :value (:operation "WatchTranscript" :handle "h-3"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-daemon-state-unreadable-kind ()
  "HostFault's `daemon_state_unreadable' kind decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"daemonStateUnreadable\":{\"cause\":\"store closed\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :daemon-state-unreadable :value (:cause "store closed"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-adoption-window-expired-kind ()
  "HostFault's `adoption_window_expired' kind decodes with everything it
carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"adoptionWindowExpired\":{\"adoptionWindow\":\"30s\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :adoption-window-expired :value (:adoption-window "30s"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-final-answer-unresolved-kind ()
  "HostFault's `final_answer_unresolved' kind decodes with everything it
carries: the turn, the unit, and the `why' that IS this kind's substatus."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"finalAnswerUnresolved\":{\"turn\":\"turn-7\",\"unit\":\"msg_01:0\",\"why\":\"stalled\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :final-answer-unresolved
                          :value (:turn "turn-7" :unit "msg_01:0" :why "stalled"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-vendor-start-retrying-kind ()
  "HostFault's `vendor_start_retrying' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"vendorStartRetrying\":{\"failedAttempts\":3,\"cause\":\"timed out\",\"failingSinceMs\":\"1000\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :vendor-start-retrying
                          :value (:failed-attempts 3 :cause "timed out" :failing-since-ms 1000))))))

(ert-deftest zettel-workspace-test-wire-host-fault-vendor-start-rejected-kind ()
  "HostFault's `vendor_start_rejected' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"vendorStartRejected\":{\"cause\":\"auth rejected\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :vendor-start-rejected :value (:cause "auth rejected"))))))

(ert-deftest zettel-workspace-test-wire-host-fault-vendor-start-failed-kind ()
  "HostFault's `vendor_start_failed' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"vendorStartFailed\":{\"failedAttempts\":90,\"lastCause\":\"overloaded\",\"failingSinceMs\":\"2000\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :vendor-start-failed
                          :value (:failed-attempts 90 :last-cause "overloaded" :failing-since-ms 2000))))))

(ert-deftest zettel-workspace-test-wire-host-fault-keepalive-undelivered-kind ()
  "HostFault's `keepalive_undelivered' kind decodes with everything it carries."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"d\",\"openedAtMs\":\"5\",\"keepaliveUndelivered\":{\"cause\":\"submit failed\",\"dueAtMs\":\"2000\"}}")
                 '(:detail "d" :opened-at-ms 5
                   :kind (:arm :keepalive-undelivered
                          :value (:cause "submit failed" :due-at-ms 2000))))))

(ert-deftest zettel-workspace-test-wire-host-fault-unset-kind-is-a-breach ()
  "A fault with no kind is a breach: `detail' supplements the class, never
replaces it."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-fault
                  "{\"detail\":\"prose\",\"openedAtMs\":\"5\"}")
                 '("HostFault" kind "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-fault-unknown-kind-is-a-breach ()
  "A HostFault kind this codec does not know is refused, never dropped."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-fault "{\"shimDead\":{}}")
                 '("HostFault" shimDead "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-fault-kind-arms-pinned ()
  "HostFault's kind oneof has exactly the eighteen arms decoded here."
  (should (equal (sort (zettel-workspace-test--generated-oneof-arms
                        "zettel/v1/endpoint_watch_host_workspace.pb.go"
                        "HostFault")
                       #'string<)
                 (sort (list "shimStartFailed" "shimDied" "linkSevered" "resumeFailed" "bounceDied" "bounceUnknown" "classifierFailed" "shimReported" "conversationAbandoned" "sessionAbsent" "watchOpenRefused" "daemonStateUnreadable" "adoptionWindowExpired" "finalAnswerUnresolved" "vendorStartRetrying" "vendorStartRejected" "vendorStartFailed" "keepaliveUndelivered")
                       #'string<))))


;;;; ---- Workspace-mutation progress on WatchDaemon --------------------

(defun zettel-workspace-test-wire-host--create-stage-push (stage-json)
  "Return a WatchDaemonResponse JSON carrying create entered_stage STAGE-JSON."
  (concat "{\"mutationProgress\":{\"opId\":\"op-1\",\"create\":{"
          "\"enteredStage\":" stage-json "}}}"))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-stage ()
  "A create stage push decodes to the op id and the stage keyword."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (zettel-workspace-test-wire-host--create-stage-push "{\"derivingName\":{}}"))
                 '(:arm :mutation-progress
                   :value (:op-id "op-1"
                           :event (:arm :create
                                   :value (:arm :entered-stage :value :deriving-name)))))))

(ert-deftest zettel-workspace-test-wire-host-create-stage-deriving-name ()
  "The deriving_name arm decodes to `:deriving-name'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-create-stage "{\"derivingName\":{}}")
              :deriving-name)))

(ert-deftest zettel-workspace-test-wire-host-create-stage-creating-worktree ()
  "The creating_worktree arm decodes to `:creating-worktree'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-create-stage "{\"creatingWorktree\":{}}")
              :creating-worktree)))

(ert-deftest zettel-workspace-test-wire-host-create-stage-starting-session ()
  "The starting_session arm decodes to `:starting-session'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-create-stage "{\"startingSession\":{}}")
              :starting-session)))

(ert-deftest zettel-workspace-test-wire-host-create-stage-unset-is-a-breach ()
  "An entered_stage with no arm set is refused, not read as some stage."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-create-stage "{}")
                 '("WorkspaceCreateStage" stage "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-create-progress-retired-stage-field-is-a-breach ()
  "A push on the retired field-1 `stage' enum is refused, never misread."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-create-progress
                  "{\"stage\":\"WORKSPACE_CREATE_STAGE_DERIVING_NAME\"}")
                 '("WorkspaceCreateProgress" stage "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-succeeded ()
  "A succeeded push decodes to the minted ref and the workspace name."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"mutationProgress\":{\"opId\":\"op-2\",\"create\":{"
                          "\"succeeded\":{\"workspace\":{\"id\":\"w\",\"dir\":\"/d\"},"
                          "\"name\":\"minted\"}}}}"))
                 '(:arm :mutation-progress
                   :value (:op-id "op-2"
                           :event (:arm :create
                                   :value (:arm :succeeded
                                           :value (:workspace (:id "w" :dir "/d")
                                                   :name "minted"))))))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-waiting-for-network ()
  "A create held for the network decodes to its pending ref, as a step."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-workspace-create-progress
                  "{\"waitingForNetwork\":{\"create\":{\"id\":\"create-1\"}}}")
                 '(:arm :waiting-for-network :value (:create (:id "create-1"))))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-waiting-for-requester-turn ()
  "A create held for its requester's first turn decodes to its pending ref, as a
step."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-workspace-create-progress
                  "{\"waitingForRequesterTurn\":{\"create\":{\"id\":\"create-1\"}}}")
                 '(:arm :waiting-for-requester-turn :value (:create (:id "create-1"))))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-failed-internal ()
  "A failed push with an internal error decodes to the internal sentence."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (concat "{\"mutationProgress\":{\"opId\":\"op-3\",\"create\":{"
                          "\"failed\":{\"internal\":\"materialize worktree: boom\"}}}}"))
                 '(:arm :mutation-progress
                   :value (:op-id "op-3"
                           :event (:arm :create
                                   :value (:arm :failed
                                           :value (:arm :internal
                                                   :value "materialize worktree: boom"))))))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-kill-ends ()
  "An accepted kill's end decodes: succeeded, or failed with its sentence."
  (dolist (case '(("{\"succeeded\":{}}" (:arm :succeeded :value nil))
                  ("{\"failed\":{\"internal\":\"could not stop\"}}"
                   (:arm :failed :value (:internal "could not stop")))))
    (should (equal (zettel-workspace-test-wire-host--decode
                    #'zettel-workspace-wire-decode-watch-daemon-response
                    (concat "{\"mutationProgress\":{\"opId\":\"op-k\",\"kill\":"
                            (car case) "}}"))
                   (list :arm :mutation-progress
                         :value (list :op-id "op-k"
                                      :event (list :arm :kill :value (cadr case))))))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-nuke-is-retired ()
  "The retired nuke event is refused, never decoded: the nuke left the contract."
  (should-error (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-watch-daemon-response
                 "{\"mutationProgress\":{\"opId\":\"op-n\",\"nuke\":{\"succeeded\":{}}}}")))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-failed-refusal ()
  "A failed push with a typed refusal decodes to the CreateWorkspaceError arm."
  (let* ((decoded (zettel-workspace-test-wire-host--decode
                   #'zettel-workspace-wire-decode-watch-daemon-response
                   (concat "{\"mutationProgress\":{\"opId\":\"op-4\",\"create\":{"
                           "\"failed\":{\"refusal\":{\"namingFailed\":{\"model\":\"haiku\","
                           "\"cause\":\"timeout\",\"attempts\":2,\"answer\":\"\"}}}}}}")))
         (step (plist-get (plist-get (plist-get decoded :value) :event) :value))
         (cause (plist-get step :value))
         (error-val (plist-get cause :value)))
    (should (eq (plist-get step :arm) :failed))
    (should (eq (plist-get cause :arm) :refusal))
    (should (eq (plist-get (plist-get error-val :cause) :arm) :naming-failed))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-unknown-stage-is-a-breach ()
  "An unknown create-stage arm is refused as an unknown field, not guessed at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (zettel-workspace-test-wire-host--create-stage-push "{\"teleporting\":{}}"))
                 '("WorkspaceCreateStage" teleporting "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-unknown-stage-is-logged ()
  "An unknown create-stage arm is recorded at ERROR before it is refused."
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into logged)))
      (condition-case nil
          (zettel-workspace-wire-decode-workspace-create-stage
           (zettel-workspace-test-wire-host--parse "{\"teleporting\":{}}"))
        (zettel-workspace-wire-error nil)))
    (should (equal logged
                   '("elisp.wire.contract-breach message=WorkspaceCreateStage field=teleporting reason=unknown field")))))


(defun zettel-workspace-test-wire-host--open-stage-push (op-id stage-json)
  "Return a WatchDaemonResponse JSON carrying OP-ID's open entered_stage
STAGE-JSON."
  (concat "{\"mutationProgress\":{\"opId\":\"" op-id "\",\"open\":{"
          "\"enteredStage\":" stage-json "}}}"))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-open-stage ()
  "An open stage push decodes to the op id and the stage keyword."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (zettel-workspace-test-wire-host--open-stage-push
                   "op-6" "{\"startingSession\":{}}"))
                 '(:arm :mutation-progress
                   :value (:op-id "op-6"
                           :event (:arm :open
                                   :value (:stage :starting-session)))))))

(ert-deftest zettel-workspace-test-wire-host-open-stage-checking-worktree ()
  "The checking_worktree arm decodes to `:checking-worktree'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-open-stage "{\"checkingWorktree\":{}}")
              :checking-worktree)))

(ert-deftest zettel-workspace-test-wire-host-open-stage-restoring-worktree ()
  "The restoring_worktree arm decodes to `:restoring-worktree'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-open-stage "{\"restoringWorktree\":{}}")
              :restoring-worktree)))

(ert-deftest zettel-workspace-test-wire-host-open-stage-starting-session ()
  "The starting_session arm decodes to `:starting-session'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-open-stage "{\"startingSession\":{}}")
              :starting-session)))

(ert-deftest zettel-workspace-test-wire-host-open-stage-reviving-is-retired ()
  "The retired reviving arm is refused, never decoded."
  (should-error (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-workspace-open-stage "{\"reviving\":{}}")))

(ert-deftest zettel-workspace-test-wire-host-open-stage-clearing-finished ()
  "The conditional clearing_finished arm decodes to `:clearing-finished'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-open-stage "{\"clearingFinished\":{}}")
              :clearing-finished)))

(ert-deftest zettel-workspace-test-wire-host-open-stage-clearing-closed-is-retired ()
  "The renamed clearing_closed arm is refused, never decoded."
  (should-error (zettel-workspace-test-wire-host--decode
                 #'zettel-workspace-wire-decode-workspace-open-stage "{\"clearingClosed\":{}}")))

(ert-deftest zettel-workspace-test-wire-host-open-stage-checking-build ()
  "The checking_build arm decodes to `:checking-build'."
  (should (eq (zettel-workspace-test-wire-host--decode
               #'zettel-workspace-wire-decode-workspace-open-stage "{\"checkingBuild\":{}}")
              :checking-build)))

(ert-deftest zettel-workspace-test-wire-host-open-stage-unset-is-a-breach ()
  "An open entered_stage with no arm set is refused, not read as some stage."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-open-stage "{}")
                 '("WorkspaceOpenStage" stage "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-open-progress-absent-stage-is-a-breach ()
  "An open progress push with no entered_stage is refused, not read as some stage."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-open-progress "{}")
                 '("WorkspaceOpenProgress" enteredStage "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-open-progress-retired-stage-field-is-a-breach ()
  "A push on the retired field-1 open `stage' enum is refused, never misread."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-workspace-open-progress
                  "{\"stage\":\"WORKSPACE_OPEN_STAGE_STARTING_SESSION\"}")
                 '("WorkspaceOpenProgress" stage "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-unknown-open-stage-is-a-breach ()
  "An unknown open-stage arm is refused as an unknown field, not guessed at."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-watch-daemon-response
                  (zettel-workspace-test-wire-host--open-stage-push "op-8" "{\"teleporting\":{}}"))
                 '("WorkspaceOpenStage" teleporting "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-mutation-progress-unknown-open-stage-is-logged ()
  "An unknown open-stage arm is recorded at ERROR before it is refused."
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into logged)))
      (condition-case nil
          (zettel-workspace-wire-decode-workspace-open-stage
           (zettel-workspace-test-wire-host--parse "{\"teleporting\":{}}"))
        (zettel-workspace-wire-error nil)))
    (should (equal logged
                   '("elisp.wire.contract-breach message=WorkspaceOpenStage field=teleporting reason=unknown field")))))


;;;; ---- ReportComposerSelection ----

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-encodes-each-kind ()
  "Each kind of selection encodes as its own arm carrying the name."
  (dolist (case '((:command "{\"selection\":{\"command\":{\"name\":\"compact\"}}}")
                  (:workspace "{\"selection\":{\"workspace\":{\"name\":\"compact\"}}}")
                  (:channel "{\"selection\":{\"channel\":{\"name\":\"compact\"}}}")))
    (should (equal (zettel-workspace-test-wire-host--quiet
                     (json-serialize (zettel-workspace-wire-encode-report-composer-selection-request
                                      (list :selection (list :arm (car case) :value '(:name "compact"))))))
                   (cadr case)))))

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-refuses-an-empty-name ()
  "A selection naming nothing is refused before it is sent."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-report-composer-selection-request
                  '(:selection (:arm :command :value (:name ""))))
                 '("ComposerSelectionCommand" name "required string is empty"))))

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-refuses-an-unknown-kind ()
  "A selection of a kind the message does not declare is refused."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-report-composer-selection-request
                  '(:selection (:arm :skill :value (:name "x"))))
                 '("ComposerSelection" kind "unknown oneof arm"))))

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-refuses-no-selection ()
  "A request with no selection is refused."
  (should (equal (zettel-workspace-test-wire-host--encode-breach
                  #'zettel-workspace-wire-encode-report-composer-selection-request '())
                 '("ReportComposerSelectionRequest" selection "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-success-decodes ()
  "Success carries nothing: the order arrives on the host stream."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-composer-selection-response
                  "{\"success\":{}}")
                 '(:arm :success :value nil))))

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-not-recorded-decodes ()
  "The error arm decodes its cause with the daemon's detail."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-report-composer-selection-response
                  "{\"error\":{\"notRecorded\":{\"detail\":\"disk full\"}}}")
                 '(:arm :error :value (:cause (:arm :not-recorded :value (:detail "disk full")))))))

(ert-deftest zettel-workspace-test-wire-host-report-composer-selection-unset-cause-is-a-breach ()
  "An error naming no cause is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-report-composer-selection-response
                  "{\"error\":{}}")
                 '("ReportComposerSelectionError" cause "oneof is unset"))))

;;;; ---- Oneof-only messages share one decoder ----

(defun zettel-workspace-test-wire-host--oneof-message-callers (decoders)
  "Return the message names DECODERS hand
`zettel-workspace-wire--decode-oneof-message'.
Each decoder is run on a message carrying an unknown key, which the
shared helper refuses, so no valid sample is needed."
  (let ((seen nil)
        (helper (symbol-function 'zettel-workspace-wire--decode-oneof-message)))
    (cl-letf (((symbol-function 'zettel-workspace-wire--decode-oneof-message)
               (lambda (name &rest args) (push name seen) (apply helper name args))))
      (dolist (decoder decoders)
        (zettel-workspace-test-wire-host--breach decoder "{\"extra\":1}")))
    (nreverse seen)))

(ert-deftest zettel-workspace-test-wire-host-every-oneof-only-message-decodes-through-the-shared-helper ()
  "Each host message whose only fields are a oneof\'s arms reads ONE table
for its keys and its decode, through the shared helper."
  (should (equal (zettel-workspace-test-wire-host--oneof-message-callers
                  '(zettel-workspace-wire-decode-host-gate
                    zettel-workspace-wire-decode-open-tabs-opened-refused
                    zettel-workspace-wire-decode-open-tabs-response
                    zettel-workspace-wire-decode-watch-daemon-response))
                 '("HostGate" "OpenTabsOpenedRefused" "OpenTabsResponse" "WatchDaemonResponse"))))

;;;; ---- ReportPageState: the page view's process ----

(ert-deftest zettel-workspace-test-wire-host-page-state-loaded-carries-its-web-process ()
  "A loaded report with a pid carries it as the arm's webProcess."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-report-page-state-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :report (:arm :loaded :value :shown :pid 4242) :editor "emacs-1"))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"loaded\":{\"reason\":{\"shown\":{}},\"webProcess\":{\"pid\":4242}},\"editor\":{\"value\":\"emacs-1\"}}")))

(ert-deftest zettel-workspace-test-wire-host-page-state-held-carries-its-web-process ()
  "A held report with a pid carries it as the arm's webProcess."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-report-page-state-request
                     '(:workspace (:id "ws-7" :dir "/w/fix") :report (:arm :held :value :slot :pid 7) :editor "emacs-1"))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"},\"held\":{\"reason\":{\"slot\":{}},\"webProcess\":{\"pid\":7}},\"editor\":{\"value\":\"emacs-1\"}}")))

(ert-deftest zettel-workspace-test-wire-host-page-web-process-refuses-a-pid-that-is-none ()
  "A pid that is not a positive integer is a breach before send."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-page-web-process 0) nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("PageWebProcess" pid "expected a positive integer, got 0"))))

(provide 'test-wire-host)

;;; test-wire-host.el ends here

;;;; ---- ListSlashCommands ----

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-request-echoes-the-ref ()
  "ListSlashCommands carries only the daemon-minted ref."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-list-slash-commands-request
                     '(:workspace (:id "ws-7" :dir "/w/fix")))))
                 "{\"workspace\":{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}}")))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-request-without-a-ref-is-refused ()
  "An incomplete request errors before send, never on the wire."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (condition-case err
                       (progn (zettel-workspace-wire-encode-list-slash-commands-request nil) nil)
                     (zettel-workspace-wire-error (cdr err))))
                 '("ListSlashCommandsRequest" workspace
                   "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-stated-decodes ()
  "A stated catalog decodes every entry, its optional facts nil when absent."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  (concat "{\"success\":{\"stated\":{\"catalog\":{\"commands\":["
                          "{\"name\":\"merge-queue\",\"description\":\"Land work\","
                          "\"argumentHint\":\"<own>\","
                          "\"skillFile\":\"/skills/merge-queue/SKILL.md\"},"
                          "{\"name\":\"usage\",\"aliases\":[\"cost\"]}]}}}}"))
                 '(:arm :success
                   :value (:arm :stated
                           :value (:catalog
                                   (:commands
                                    ((:name "merge-queue" :description "Land work"
                                      :argument-hint "<own>" :aliases nil
                                      :skill-file "/skills/merge-queue/SKILL.md")
                                     (:name "usage" :description nil
                                      :argument-hint nil :aliases ("cost")
                                      :skill-file nil)))))))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-non-string-skill-file-is-a-breach ()
  "A skill file that is not a string is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"stated\":{\"catalog\":{\"commands\":[{\"name\":\"a\",\"skillFile\":7}]}}}}")
                 '("SessionCommandCatalogEntry" skillFile "expected a string"))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-empty-catalog-decodes ()
  "An empty stated catalog is a catalog with no commands."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"stated\":{\"catalog\":{}}}}")
                 '(:arm :success :value (:arm :stated :value (:catalog (:commands nil)))))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-unstated-decodes ()
  "Unstated is an answer inside success."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"unstated\":{}}}")
                 '(:arm :success :value (:arm :unstated :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-error-arm-decodes ()
  "The error arm decodes to its keyword with the cause the daemon named."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"error\":{\"transferringAway\":{\"address\":\"127.0.0.1:9\"}}}")
                 '(:arm :error
                   :value (:cause (:arm :transferring-away
                                   :value (:address "127.0.0.1:9")))))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-unset-success-is-a-breach ()
  "A success naming neither stated nor unstated is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{}}")
                 '("ListSlashCommandsSuccess" catalog "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-stated-without-catalog-is-a-breach ()
  "A stated arm carrying no catalog is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"stated\":{}}}")
                 '("ListSlashCommandsStated" catalog "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-nameless-entry-is-a-breach ()
  "A command entry with no name is a breach: nothing completes to a bare slash."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"stated\":{\"catalog\":{\"commands\":[{\"description\":\"x\"}]}}}}")
                 '("SessionCommandCatalogEntry" name "a command name is never empty"))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-unknown-entry-field-is-a-breach ()
  "An entry field this codec does not hold is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"stated\":{\"catalog\":{\"commands\":[{\"name\":\"a\",\"kind\":\"skill\"}]}}}}")
                 '("SessionCommandCatalogEntry" kind "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-list-slash-commands-non-string-alias-is-a-breach ()
  "An alias that is not a string is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slash-commands-response
                  "{\"success\":{\"stated\":{\"catalog\":{\"commands\":[{\"name\":\"a\",\"aliases\":[7]}]}}}}")
                 '("SessionCommandCatalogEntry" aliases "expected a string"))))

;;;; ---- ListSlackChannels ----

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-request-is-empty ()
  "ListSlackChannels names nothing: the channels are the user's."
  (should (equal (zettel-workspace-test-wire-host--quiet
                   (json-serialize (or (zettel-workspace-wire-encode-list-slack-channels-request) '())))
                 "{}")))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-listed-decodes ()
  "A listed answer decodes every channel, its purpose nil when absent."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  (concat "{\"success\":{\"listed\":{\"channels\":["
                          "{\"id\":\"C1\",\"name\":\"general\",\"publicChannel\":{},"
                          "\"purpose\":\"Announcements\"},"
                          "{\"id\":\"C2\",\"name\":\"team\",\"privateChannel\":{}}]}}}"))
                 '(:arm :success
                   :value (:arm :listed
                           :value (:channels
                                   ((:id "C1" :name "general"
                                     :visibility (:arm :public-channel :value nil)
                                     :purpose "Announcements")
                                    (:id "C2" :name "team"
                                     :visibility (:arm :private-channel :value nil)
                                     :purpose nil))))))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-empty-list-decodes ()
  "A listed answer with no channels is a list of none."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{\"listed\":{}}}")
                 '(:arm :success :value (:arm :listed :value (:channels nil))))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-pending-decodes ()
  "Pending is an answer inside success."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{\"pending\":{}}}")
                 '(:arm :success :value (:arm :pending :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-off-decodes ()
  "Off is an answer inside success."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{\"off\":{}}}")
                 '(:arm :success :value (:arm :off :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-read-failed-decodes ()
  "The error arm decodes its cause with the daemon's detail."
  (should (equal (zettel-workspace-test-wire-host--decode
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"error\":{\"readFailed\":{\"detail\":\"gns exited 1\"}}}")
                 '(:arm :error
                   :value (:cause (:arm :read-failed :value (:detail "gns exited 1")))))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-unset-listing-is-a-breach ()
  "A success naming neither listed nor pending is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{}}")
                 '("ListSlackChannelsSuccess" listing "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-unset-visibility-is-a-breach ()
  "A channel that is neither public nor private is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{\"listed\":{\"channels\":[{\"id\":\"C1\",\"name\":\"a\"}]}}}")
                 '("SlackChannel" visibility "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-nameless-channel-is-a-breach ()
  "A channel with no name is a breach: nothing completes to a bare hash."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{\"listed\":{\"channels\":[{\"id\":\"C1\",\"publicChannel\":{}}]}}}")
                 '("SlackChannel" name "a channel name is never empty"))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-unknown-channel-field-is-a-breach ()
  "A channel field this codec does not hold is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"success\":{\"listed\":{\"channels\":[{\"id\":\"C1\",\"name\":\"a\",\"publicChannel\":{},\"topic\":\"x\"}]}}}")
                 '("SlackChannel" topic "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-list-slack-channels-unset-cause-is-a-breach ()
  "An error naming no cause is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-list-slack-channels-response
                  "{\"error\":{}}")
                 '("ListSlackChannelsError" cause "oneof is unset"))))

;;;; ---- The response question push ----

(ert-deftest zettel-workspace-test-wire-host-response-question-decodes-each-change ()
  "Each transition of the question decodes to its own arm."
  (dolist (case '(("asked" :asked) ("moved" :moved) ("withdrawn" :withdrawn) ("taken" :taken)))
    (should (equal (zettel-workspace-test-wire-host--decode
                    #'zettel-workspace-wire-decode-host-workspace-response-question
                    (format "{\"%s\":{}}" (nth 0 case)))
                   (list :arm (nth 1 case) :value nil)))))

(ert-deftest zettel-workspace-test-wire-host-response-question-unset-is-a-breach ()
  "A question change naming no transition is a breach."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-response-question "{}")
                 '("HostWorkspaceResponseQuestion" change "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-host-response-question-unknown-field-is-refused ()
  "A question change with a field the message does not declare is refused."
  (should (equal (zettel-workspace-test-wire-host--breach
                  #'zettel-workspace-wire-decode-host-workspace-response-question
                  "{\"asked\":{},\"extra\":1}")
                 '("HostWorkspaceResponseQuestion" extra "unknown field"))))

(ert-deftest zettel-workspace-test-wire-host-response-question-arm-with-a-field-is-refused ()
  "An empty transition arm carrying a field is a breach."
  (should (car (zettel-workspace-test-wire-host--breach
                #'zettel-workspace-wire-decode-host-workspace-response-question
                "{\"taken\":{\"x\":1}}"))))
