;;; test-wire-common.el --- ERT tests for Zettel wire-common.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-wire-common.el -f ert-run-tests-batch-and-exit
;;
;; The JSON fixtures are written BY HAND from the .proto files in Go's
;; protojson shape (lowerCamel keys, int64 as a decimal string, omitted
;; defaults, `{}' for a set-but-empty message), so a fixture that stops
;; matching the daemon is a fixture bug the reader can see, never a
;; generator's opinion echoed back at itself.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Local harness ----

(defmacro zettel-workspace-test-wire-common--quiet (&rest body)
  "Run BODY with the logging ladder stubbed out.
`zettel-workspace--error' is the pure ERROR rung the codec RECORDS a breach
through; the typed `zettel-workspace-wire-error' these tests assert comes from
the codec's own `signal' afterwards.  Stubbed here only so a breach case
does not write to the durable sink."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'zettel-workspace--emit-error) (lambda (&rest _) nil))
             ((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
     ,@body))

(defun zettel-workspace-test-wire-common--parse (json)
  "Parse JSON exactly as the codec's callers do."
  (json-parse-string json :object-type 'alist :array-type 'list
                     :null-object :null :false-object :false))

(defun zettel-workspace-test-wire-common--breach (thunk)
  "Return the `zettel-workspace-wire-error' data THUNK signals, or nil."
  (zettel-workspace-test-wire-common--quiet
    (condition-case err
        (progn (funcall thunk) nil)
      (zettel-workspace-wire-error (cdr err)))))

(defun zettel-workspace-test-wire-common--decode (decoder json)
  "Decode JSON with DECODER, quietly."
  (zettel-workspace-test-wire-common--quiet
    (funcall decoder (zettel-workspace-test-wire-common--parse json))))

(defun zettel-workspace-test-wire-common--reparse (alist)
  "Serialize ALIST and parse it back, the way the daemon would see it."
  (zettel-workspace-test-wire-common--parse (json-serialize alist)))

;;;; ---- Required strings ----

(ert-deftest zettel-workspace-test-wire-common-require-string-answers-or-refuses ()
  "A required string is answered as is; unset and empty are breaches naming the
field."
  (dolist (case '(("x" nil)
                  (nil ("M" f "required field is unset"))
                  (7 ("M" f "required field is unset"))
                  ("" ("M" f "required string is empty"))))
    (should (equal (zettel-workspace-test-wire-common--breach
                    (lambda () (zettel-workspace-wire--require-string "M" 'f (car case))))
                   (cadr case)))
    (unless (cadr case)
      (should (equal (zettel-workspace-wire--require-string "M" 'f (car case)) (car case))))))

(ert-deftest zettel-workspace-test-wire-common-decode-required-string-refuses-absent-and-empty ()
  "A required string field decodes as is; absent or empty is refused as empty."
  (dolist (case '(("{\"f\":\"x\"}" nil)
                  ("{}" ("M" f "required string is empty"))
                  ("{\"f\":\"\"}" ("M" f "required string is empty"))
                  ("{\"f\":1}" ("M" f "expected a string"))))
    (should (equal (zettel-workspace-test-wire-common--breach
                    (lambda () (zettel-workspace-wire--decode-required-string
                                "M" 'f (zettel-workspace-test-wire-common--parse (car case)))))
                   (cadr case))))
  (should (equal (zettel-workspace-test-wire-common--decode
                  (lambda (v) (zettel-workspace-wire--decode-required-string "M" 'f v))
                  "{\"f\":\"x\"}")
                 "x")))

;;;; ---- Required message fields ----

(ert-deftest zettel-workspace-test-wire-common-require-fields-passes-a-complete-value ()
  "Every required key present passes, a key present with nil included."
  (should (null (zettel-workspace-test-wire-common--breach
                 (lambda () (zettel-workspace-wire--require-fields "M" '(:a 1 :b nil) '(:a :b)))))))

(ert-deftest zettel-workspace-test-wire-common-require-fields-refuses-the-first-missing-key ()
  "The first missing key is refused, named on the wire without its colon."
  (dolist (case '(((:b 1) ("M" a "required message field is absent"))
                  ((:a 1) ("M" b "required message field is absent"))
                  (() ("M" a "required message field is absent"))))
    (should (equal (zettel-workspace-test-wire-common--breach
                    (lambda () (zettel-workspace-wire--require-fields "M" (car case) '(:a :b))))
                   (cadr case)))))

;;;; ---- Repeated strings ----

(defun zettel-workspace-test-wire-common--repeated-string (json)
  "Decode JSON's `names' field of a message `M' as a repeated string."
  (zettel-workspace-test-wire-common--decode
   (lambda (object) (zettel-workspace-wire--decode-repeated-string "M" 'names object))
   json))

(ert-deftest zettel-workspace-test-wire-common-repeated-string-decodes-every-element ()
  "A repeated string decodes to its elements, in order."
  (should (equal (zettel-workspace-test-wire-common--repeated-string "{\"names\":[\"b\",\"a\"]}")
                 '("b" "a"))))

(ert-deftest zettel-workspace-test-wire-common-repeated-string-absent-is-empty ()
  "An absent repeated string is the empty list, protojson's omitted default."
  (should (equal (zettel-workspace-test-wire-common--repeated-string "{}") nil)))

(ert-deftest zettel-workspace-test-wire-common-repeated-string-refuses-a-non-string-element ()
  "An element that is not a string is a breach naming the message and field."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-test-wire-common--repeated-string "{\"names\":[\"a\",1]}")))
                 '("M" names "expected a string"))))

(ert-deftest zettel-workspace-test-wire-common-repeated-string-refuses-a-non-array ()
  "A field that is not an array is a breach naming the message and field."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-test-wire-common--repeated-string "{\"names\":\"a\"}")))
                 '("M" names "expected an array"))))

(ert-deftest zettel-workspace-test-wire-common-every-repeated-string-in-wire-host-is-the-helpers ()
  "Every repeated string field wire-host.el decodes goes through the one helper."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace-wire--decode-repeated-string)
               (lambda (message field _object) (push (list message field) calls) nil)))
      ;; Act
      (zettel-workspace-test-wire-common--quiet
        (zettel-workspace-wire-decode-session-command-catalog-entry
         (zettel-workspace-test-wire-common--parse "{\"name\":\"usage\",\"aliases\":[\"cost\"]}"))
        (zettel-workspace-wire-decode-host-workspace-mentions
         (zettel-workspace-test-wire-common--parse "{\"commands\":[\"a\"],\"workspaces\":[\"b\"]}"))))
    ;; Assert
    (should (equal (reverse calls)
                   '(("SessionCommandCatalogEntry" aliases)
                     ("HostWorkspaceMentions" commands)
                     ("HostWorkspaceMentions" workspaces))))))

;;;; ---- WorkspaceRef ----

(ert-deftest zettel-workspace-test-wire-common-inside-temporary-directory-decodes-both-fields ()
  "The shared `inside_temporary_directory' arm decodes its dir and root."
  (should (equal (zettel-workspace-test-wire-common--decode
                  (lambda (v) (zettel-workspace-wire-decode-inside-temporary-directory "X" v))
                  "{\"dir\":\"/private/tmp/s\",\"temporaryRoot\":\"/private/tmp\"}")
                 '(:dir "/private/tmp/s" :temporary-root "/private/tmp"))))

(ert-deftest zettel-workspace-test-wire-common-inside-temporary-directory-refuses-an-unknown-field ()
  "A field the arm does not declare is a breach, never ignored."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-inside-temporary-directory
                     "X" (zettel-workspace-test-wire-common--parse "{\"other\":\"x\"}"))))
                 '("X" other "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-not-yet-adopted-decodes-the-serving-address ()
  "The shared `not_yet_adopted' arm decodes the daemon that serves the workspace."
  (should (equal (zettel-workspace-test-wire-common--decode
                  (lambda (v) (zettel-workspace-wire-decode-not-yet-adopted "X" v))
                  "{\"address\":\"127.0.0.1:6666\"}")
                 '(:address "127.0.0.1:6666"))))

(ert-deftest zettel-workspace-test-wire-common-not-yet-adopted-decodes-no-address-as-nil ()
  "An arm naming no serving daemon decodes its address as nil, never \"\"."
  (should (equal (zettel-workspace-test-wire-common--decode
                  (lambda (v) (zettel-workspace-wire-decode-not-yet-adopted "X" v))
                  "{}")
                 '(:address nil))))

(ert-deftest zettel-workspace-test-wire-common-not-yet-adopted-refuses-an-unknown-field ()
  "A field the arm does not declare is a breach, never ignored."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-not-yet-adopted
                     "X" (zettel-workspace-test-wire-common--parse "{\"other\":\"x\"}"))))
                 '("X" other "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-workspace-ref-decodes-both-halves ()
  "A WorkspaceRef decodes its opaque id and its display dir."
  (let ((decoded (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-workspace-ref
                  "{\"id\":\"ws-7\",\"dir\":\"/w/fix\"}")))
    (should (equal decoded '(:id "ws-7" :dir "/w/fix")))))

(ert-deftest zettel-workspace-test-wire-common-workspace-ref-omitted-dir-is-the-default ()
  "protojson omits a default-valued scalar, so an absent dir decodes to \"\"."
  (let ((decoded (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-workspace-ref "{\"id\":\"ws-7\"}")))
    (should (equal (plist-get decoded :dir) ""))))

(ert-deftest zettel-workspace-test-wire-common-workspace-ref-refuses-an-unknown-field ()
  "An unknown field on WorkspaceRef is a schema the consumer does not hold."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-workspace-ref
                     (zettel-workspace-test-wire-common--parse
                      "{\"id\":\"ws-7\",\"path\":\"/w/fix\"}"))))
                 '("WorkspaceRef" path "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-workspace-ref-encodes-verbatim ()
  "The ref is an echo token: both halves travel back unchanged."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-workspace-ref '(:id "ws-7" :dir "/w/fix")))
                 '((id . "ws-7") (dir . "/w/fix")))))

(ert-deftest zettel-workspace-test-wire-common-workspace-ref-round-trips ()
  "Encoding a ref and decoding the serialized form returns the same plist."
  (let* ((ref '(:id "ws-7" :dir "/w/fix"))
         (json (zettel-workspace-test-wire-common--quiet
                 (json-serialize (zettel-workspace-wire-encode-workspace-ref ref)))))
    (should (equal (zettel-workspace-test-wire-common--decode
                    #'zettel-workspace-wire-decode-workspace-ref json)
                   ref))))

(ert-deftest zettel-workspace-test-wire-common-workspace-ref-refuses-a-non-string-id ()
  "A non-string id is refused rather than coerced."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-workspace-ref
                     (zettel-workspace-test-wire-common--parse "{\"id\":7}"))))
                 '("WorkspaceRef" id "expected a string"))))

;;;; ---- RepositoryRef ----

(ert-deftest zettel-workspace-test-wire-common-repository-ref-decodes-both-halves ()
  "A RepositoryRef decodes with the same minting logic as a WorkspaceRef."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-repository-ref
                  "{\"id\":\"repo-1\",\"dir\":\"/src/doom\"}")
                 '(:id "repo-1" :dir "/src/doom"))))

(ert-deftest zettel-workspace-test-wire-common-repository-ref-refuses-an-unknown-field ()
  "An unknown field on RepositoryRef is refused at that message."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-repository-ref
                     (zettel-workspace-test-wire-common--parse "{\"name\":\"doom\"}"))))
                 '("RepositoryRef" name "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-repository-ref-round-trips ()
  "A RepositoryRef survives encode, serialize, parse and decode."
  (let* ((ref '(:id "repo-1" :dir "/src/doom"))
         (json (zettel-workspace-test-wire-common--quiet
                 (json-serialize (zettel-workspace-wire-encode-repository-ref ref)))))
    (should (equal (zettel-workspace-test-wire-common--decode
                    #'zettel-workspace-wire-decode-repository-ref json)
                   ref))))

;;;; ---- TurnId ----

(ert-deftest zettel-workspace-test-wire-common-turn-id-decodes-its-opaque-token ()
  "A TurnId decodes to its opaque value, never parsed further."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-turn-id "{\"value\":\"turn-42\"}")
                 '(:value "turn-42"))))

(ert-deftest zettel-workspace-test-wire-common-turn-id-refuses-an-unknown-field ()
  "An unknown field on TurnId is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-turn-id
                     (zettel-workspace-test-wire-common--parse "{\"id\":\"turn-42\"}"))))
                 '("TurnId" id "unknown field"))))

;;;; ---- FeedId ----

(ert-deftest zettel-workspace-test-wire-common-feed-id-decodes-its-opaque-token ()
  "A FeedId decodes to its opaque value, echoed and never parsed."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-feed-id "{\"value\":\"feed-9\"}")
                 '(:value "feed-9"))))

(ert-deftest zettel-workspace-test-wire-common-feed-id-refuses-an-unknown-field ()
  "An unknown field on FeedId is a schema the consumer does not hold."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-feed-id
                     (zettel-workspace-test-wire-common--parse "{\"id\":\"feed-9\"}"))))
                 '("FeedId" id "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-feed-id-encodes-verbatim ()
  "The id is an echo token: its opaque value travels back unchanged."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-feed-id '(:value "feed-9")))
                 '((value . "feed-9")))))

(ert-deftest zettel-workspace-test-wire-common-feed-id-round-trips ()
  "A FeedId survives encode, serialize, parse and decode unchanged."
  (let* ((feedid '(:value "feed-9"))
         (json (zettel-workspace-test-wire-common--quiet
                 (json-serialize (zettel-workspace-wire-encode-feed-id feedid)))))
    (should (equal (zettel-workspace-test-wire-common--decode
                    #'zettel-workspace-wire-decode-feed-id json)
                   feedid))))

(ert-deftest zettel-workspace-test-wire-common-feed-id-refuses-a-non-string-value ()
  "A non-string echo value is refused rather than sent for the daemon to reject."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-feed-id '(:value 9))))
                 '("FeedId" value "expected a string"))))

;;;; ---- Shared scalar primitives ----

(ert-deftest zettel-workspace-test-wire-common-int64-accepts-the-emitted-string ()
  "protojson EMITS int64 as a decimal string; the decoder takes it."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"atMs\":\"1756400000000\"}")))
    (should (equal (zettel-workspace-wire--decode-int64 "M" 'atMs object) 1756400000000))))

(ert-deftest zettel-workspace-test-wire-common-int64-accepts-a-number ()
  "protojson ACCEPTS a number for int64, and so does this decoder."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"atMs\":1756400000000}")))
    (should (equal (zettel-workspace-wire--decode-int64 "M" 'atMs object) 1756400000000))))

(ert-deftest zettel-workspace-test-wire-common-int64-absent-is-the-proto3-default ()
  "An omitted non-optional int64 is 0, the default protojson elides."
  (should (equal (zettel-workspace-wire--decode-int64 "M" 'atMs nil) 0)))

(ert-deftest zettel-workspace-test-wire-common-int64-refuses-a-non-decimal-string ()
  "A string that is not a decimal integer is a breach, not a zero."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-int64
                     "M" 'atMs (zettel-workspace-test-wire-common--parse "{\"atMs\":\"soon\"}"))))
                 '("M" atMs "expected an integer"))))

(ert-deftest zettel-workspace-test-wire-common-int64-accepts-a-negative-string ()
  "A negative instant is still an int64 and decodes as one."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"atMs\":\"-5\"}")))
    (should (equal (zettel-workspace-wire--decode-int64 "M" 'atMs object) -5))))

(ert-deftest zettel-workspace-test-wire-common-uint32-absent-is-zero ()
  "An absent non-optional uint32 is the proto3 default protojson omits."
  (should (equal (zettel-workspace-wire--decode-uint32 "M" 'liveWork nil) 0)))

(ert-deftest zettel-workspace-test-wire-common-uint32-present-is-a-number ()
  "protojson carries uint32 as a number, which decodes verbatim."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"liveWork\":3}")))
    (should (equal (zettel-workspace-wire--decode-uint32 "M" 'liveWork object) 3))))

(ert-deftest zettel-workspace-test-wire-common-uint32-refuses-a-negative ()
  "A negative value cannot be a uint32 and is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-uint32
                     "M" 'liveWork (zettel-workspace-test-wire-common--parse "{\"liveWork\":-1}"))))
                 '("M" liveWork "expected a non-negative integer"))))

(ert-deftest zettel-workspace-test-wire-common-uint32-refuses-a-non-integer ()
  "A non-integer in a uint32 field is a contract breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-uint32
                     "M" 'liveWork (zettel-workspace-test-wire-common--parse "{\"liveWork\":\"lots\"}"))))
                 '("M" liveWork "expected an integer"))))

(ert-deftest zettel-workspace-test-wire-common-optional-uint32-absent-is-nil ()
  "An absent optional uint32 is nil — presence, never a sentinel."
  (should (equal (zettel-workspace-wire--decode-optional-uint32 "M" 'line nil) nil)))

(ert-deftest zettel-workspace-test-wire-common-optional-uint32-present-is-a-number ()
  "protojson carries uint32 as a number, which decodes verbatim."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"line\":41}")))
    (should (equal (zettel-workspace-wire--decode-optional-uint32 "M" 'line object) 41))))

(ert-deftest zettel-workspace-test-wire-common-optional-uint32-refuses-a-negative ()
  "A negative value cannot be a uint32 and is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-optional-uint32
                     "M" 'line (zettel-workspace-test-wire-common--parse "{\"line\":-1}"))))
                 '("M" line "expected a non-negative integer"))))

(ert-deftest zettel-workspace-test-wire-common-roster-revision-success-reads-its-revision ()
  "The success carries the roster revision it names, as a number."
  (should (equal (zettel-workspace-wire--decode-roster-revision-success "M" '((rosterRevision . "42")))
                 '(:roster-revision 42))))

(ert-deftest zettel-workspace-test-wire-common-roster-revision-success-omitted-is-zero ()
  "proto3 omits a zero revision on the wire; it decodes as zero."
  (should (equal (zettel-workspace-wire--decode-roster-revision-success "M" nil)
                 '(:roster-revision 0))))

(ert-deftest zettel-workspace-test-wire-common-roster-revision-success-refuses-an-unknown-field ()
  "A field beside the revision is a contract breach."
  (should-error (zettel-workspace-wire--decode-roster-revision-success "M" '((other . 1)))
                :type 'zettel-workspace-wire-error))

(ert-deftest zettel-workspace-test-wire-common-optional-uint64-absent-is-nil ()
  "An absent optional uint64 is nil — presence, never a sentinel."
  (should (equal (zettel-workspace-wire--decode-optional-uint64 "M" 'tokens nil) nil)))

(ert-deftest zettel-workspace-test-wire-common-optional-uint64-present-is-a-number ()
  "protojson carries uint64 as a decimal string, which decodes to a number."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"tokens\":\"42000\"}")))
    (should (equal (zettel-workspace-wire--decode-optional-uint64 "M" 'tokens object) 42000))))

(ert-deftest zettel-workspace-test-wire-common-optional-uint64-refuses-a-negative ()
  "A negative value cannot be a uint64 and is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-optional-uint64
                     "M" 'tokens (zettel-workspace-test-wire-common--parse "{\"tokens\":\"-1\"}"))))
                 '("M" tokens "expected a non-negative integer"))))

(ert-deftest zettel-workspace-test-wire-common-optional-unsigned-widths-share-one-body ()
  "Every optional unsigned width decodes through the one shared body."
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace-wire--decode-optional-unsigned)
               (lambda (message field _object) (push (list message field) calls) 7)))
      (zettel-workspace-wire--decode-optional-uint32 "M" 'a nil)
      (zettel-workspace-wire--decode-optional-uint64 "M" 'b nil))
    (should (equal (nreverse calls) '(("M" a) ("M" b))))))

(ert-deftest zettel-workspace-test-wire-common-optional-int64-absent-is-nil ()
  "An absent optional int64 is nil — presence, never a sentinel."
  (should (equal (zettel-workspace-wire--decode-optional-int64 "M" 'sentAtMs nil) nil)))

(ert-deftest zettel-workspace-test-wire-common-optional-int64-present-is-a-number ()
  "protojson carries int64 as a decimal string, which decodes to a number."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"sentAtMs\":\"1700000000000\"}")))
    (should (equal (zettel-workspace-wire--decode-optional-int64 "M" 'sentAtMs object) 1700000000000))))

(ert-deftest zettel-workspace-test-wire-common-optional-int64-refuses-a-non-integer ()
  "A value that is not an integer is a contract breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-optional-int64
                     "M" 'sentAtMs (zettel-workspace-test-wire-common--parse "{\"sentAtMs\":\"soon\"}"))))
                 '("M" sentAtMs "expected an integer"))))

(ert-deftest zettel-workspace-test-wire-common-bool-absent-is-false ()
  "An omitted bool is false: protojson never emits the default."
  (should (equal (zettel-workspace-wire--decode-bool "M" 'shimAttached nil) nil)))

(ert-deftest zettel-workspace-test-wire-common-bool-false-object-is-false ()
  "An explicit false parses to `:false' and decodes to nil."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"shimAttached\":false}")))
    (should (equal (zettel-workspace-wire--decode-bool "M" 'shimAttached object) nil))))

(ert-deftest zettel-workspace-test-wire-common-bool-true-is-t ()
  "An explicit true decodes to t."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"shimAttached\":true}")))
    (should (equal (zettel-workspace-wire--decode-bool "M" 'shimAttached object) t))))

(ert-deftest zettel-workspace-test-wire-common-bool-refuses-a-string ()
  "A string where a bool belongs is a breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-bool
                     "M" 'shimAttached
                     (zettel-workspace-test-wire-common--parse "{\"shimAttached\":\"yes\"}"))))
                 '("M" shimAttached "expected a boolean"))))

(ert-deftest zettel-workspace-test-wire-common-optional-string-absent-is-nil ()
  "An absent optional string is nil, distinct from a present empty one."
  (should (equal (zettel-workspace-wire--decode-optional-string "M" 'slug nil) nil)))

(ert-deftest zettel-workspace-test-wire-common-optional-string-present-empty-is-empty ()
  "A PRESENT empty optional string decodes to \"\", not to nil."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"slug\":\"\"}")))
    (should (equal (zettel-workspace-wire--decode-optional-string "M" 'slug object) ""))))

(ert-deftest zettel-workspace-test-wire-common-object-refuses-a-scalar ()
  "A scalar where a message belongs is refused before any field is read."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire--object "M" "nope")))
                 '("M" - "expected a JSON object"))))

(ert-deftest zettel-workspace-test-wire-common-required-message-absence-is-a-breach ()
  "An absent non-optional message field raises loudly, per the invariant."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-message "M" 'naming nil #'ignore)))
                 '("M" naming "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-common-repeated-absent-is-the-empty-list ()
  "An omitted repeated field is the empty list, never a breach."
  (should (equal (zettel-workspace-wire--decode-repeated "M" 'faults nil #'ignore) nil)))

(ert-deftest zettel-workspace-test-wire-common-repeated-populated-decodes-each-element ()
  "Each element of a populated repeated field goes through the decoder."
  (let ((object (zettel-workspace-test-wire-common--parse
                 "{\"rows\":[{\"value\":\"a\"},{\"value\":\"b\"}]}")))
    (should (equal (zettel-workspace-wire--decode-repeated
                    "M" 'rows object #'zettel-workspace-wire-decode-turn-id)
                   '((:value "a") (:value "b"))))))

;;;; ---- The oneof primitive ----

(defconst zettel-workspace-test-wire-common--oneof-arms
  '((deploy :deploy zettel-workspace-wire-decode-drain-reason-deploy)
    (operator :operator zettel-workspace-wire-decode-drain-reason-operator))
  "A two-arm table for the oneof primitive's own tests.")

(ert-deftest zettel-workspace-test-wire-common-oneof-decodes-the-one-set-arm ()
  "Exactly one set arm decodes to `(:arm KEYWORD :value V)'."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"operator\":{\"note\":\"rollout\"}}")))
    (should (equal (zettel-workspace-test-wire-common--quiet
                     (zettel-workspace-wire--decode-oneof
                      "M" 'kind object zettel-workspace-test-wire-common--oneof-arms))
                   '(:arm :operator :value (:note "rollout"))))))

(ert-deftest zettel-workspace-test-wire-common-oneof-unset-is-a-breach-by-default ()
  "An unset oneof is an error by default: a state with no arm is no state."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-oneof
                     "M" 'kind nil zettel-workspace-test-wire-common--oneof-arms)))
                 '("M" kind "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-oneof-unset-is-nil-where-legal ()
  "Where the proto says unset is legal, an unset oneof decodes to nil."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire--decode-oneof
                    "M" 'kind nil zettel-workspace-test-wire-common--oneof-arms t))
                 nil)))

(ert-deftest zettel-workspace-test-wire-common-oneof-two-arms-is-a-breach ()
  "Two arms set is the same breach as none, seen from the other side."
  (let ((object (zettel-workspace-test-wire-common--parse
                 "{\"deploy\":{},\"operator\":{\"note\":\"n\"}}")))
    (should (equal (zettel-workspace-test-wire-common--breach
                    (lambda ()
                      (zettel-workspace-wire--decode-oneof
                       "M" 'kind object zettel-workspace-test-wire-common--oneof-arms)))
                   '("M" kind "oneof has more than one arm set")))))

;;;; ---- PromptOrigin ----

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-encodes-the-enum-name ()
  "The kebab keyword encodes to the enum's protojson string name."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-prompt-origin :user-sent))
                 "PROMPT_ORIGIN_USER_SENT")))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-encodes-every-value ()
  "Every keyword in the vocabulary encodes to a PROMPT_ORIGIN_ name."
  (dolist (case zettel-workspace-wire-prompt-origins)
    (should (equal (zettel-workspace-test-wire-common--quiet
                     (zettel-workspace-wire-encode-prompt-origin (car case)))
                   (cdr case)))))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-refuses-unspecified ()
  "UNSPECIFIED has no keyword, so `:unspecified' is refused before send."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire-encode-prompt-origin :unspecified)))
                 '("PromptOrigin" origin "unknown prompt origin"))))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-refuses-an-unknown-keyword ()
  "A keyword outside the closed vocabulary is refused, never guessed at."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire-encode-prompt-origin :invented)))
                 '("PromptOrigin" origin "unknown prompt origin"))))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-refuses-a-shim-only-origin ()
  "A shim-only origin has no keyword, so `:vendor-started' is refused before send."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire-encode-prompt-origin :vendor-started)))
                 '("PromptOrigin" origin "unknown prompt origin"))))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-remote-control-is-shim-only ()
  "A prompt typed on claude.ai is the shim's to record, so no client sends it."
  (should (member "PROMPT_ORIGIN_REMOTE_CONTROL" zettel-workspace-wire-shim-only-prompt-origins)))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-table-matches-the-bindings ()
  "The keyword table covers the declared enum exactly, minus UNSPECIFIED
and the shim-only values. Read from the checked-in Go bindings, so a value
landed in the proto without a keyword here fails this test instead of
failing a send."
  (let ((declared (sort (seq-difference
                         (delete "PROMPT_ORIGIN_UNSPECIFIED"
                                 (zettel-workspace-test--generated-enum-names
                                  "conversation/v1/prompt_origin.pb.go" "PROMPT_ORIGIN_"))
                         zettel-workspace-wire-shim-only-prompt-origins)
                        #'string<))
        (spelled (sort (mapcar #'cdr zettel-workspace-wire-prompt-origins) #'string<)))
    (should (equal spelled declared))))

(ert-deftest zettel-workspace-test-wire-common-prompt-origin-shim-only-values-are-declared ()
  "Every shim-only value is one the checked-in Go bindings still declare, so
a value the proto retires cannot linger on the list."
  (should-not (seq-difference zettel-workspace-wire-shim-only-prompt-origins
                              (zettel-workspace-test--generated-enum-names
                               "conversation/v1/prompt_origin.pb.go" "PROMPT_ORIGIN_"))))

;;;; ---- The user message Emacs produces ----

(ert-deftest zettel-workspace-test-wire-common-text-block-encodes-its-text ()
  "A TextBlock carries the text verbatim and declares no format."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-text-block '(:text "ship it")))
                 '((text . "ship it")))))

(ert-deftest zettel-workspace-test-wire-common-image-block-encodes-the-path-arm ()
  "A pasted image travels as ImageBlock{path} plus its media type."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-image-block
                    '(:location (:arm :path :value (:path "/tmp/a.png"))
                      :media-type "image/png")))
                 '((path . ((path . "/tmp/a.png"))) (mediaType . "image/png")))))

(ert-deftest zettel-workspace-test-wire-common-image-block-encodes-the-url-arm ()
  "WHICH kind of reference an image is travels by arm, not by sniffing."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-image-block
                    '(:location (:arm :url :value (:url "https://x/a.png"))
                      :media-type "image/png")))
                 '((url . ((url . "https://x/a.png"))) (mediaType . "image/png")))))

(ert-deftest zettel-workspace-test-wire-common-image-block-refuses-an-unset-location ()
  "An ImageBlock with no location arm is an incomplete request."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-image-block '(:media-type "image/png"))))
                 '("ImageBlock" location "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-user-content-block-refuses-unsupported ()
  "`unsupported' is not a fallback, so Emacs cannot name it as an arm."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-user-content-block
                     '(:arm :unsupported :value nil))))
                 '("UserContentBlock" block "unknown oneof arm"))))

(ert-deftest zettel-workspace-test-wire-common-user-content-empty-blocks-is-an-array ()
  "An empty repeated field serializes as `[]', never as an omitted key."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (json-serialize (zettel-workspace-wire-encode-user-content '(:blocks nil))))
                 "{\"blocks\":[]}")))

(ert-deftest zettel-workspace-test-wire-common-user-said-refuses-absent-content ()
  "What a person said IS the message, so absent content is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire-encode-user-said nil)))
                 '("UserSaid" content "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-common-user-said-serializes-in-composed-order ()
  "Blocks serialize in the order the person composed them."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-user-said
                     '(:content
                       (:blocks ((:arm :text :value (:text "look at this"))
                                 (:arm :image
                                  :value (:location (:arm :path
                                                     :value (:path "/tmp/a.png"))
                                          :media-type "image/png"))))))))
                 (concat "{\"content\":{\"blocks\":["
                         "{\"text\":{\"text\":\"look at this\"}},"
                         "{\"image\":{\"path\":{\"path\":\"/tmp/a.png\"},"
                         "\"mediaType\":\"image/png\"}}]}}"))))

;;;; ---- DrainReason ----

(ert-deftest zettel-workspace-test-wire-common-drain-reason-decodes-every-arm ()
  "Every declared DrainReason arm decodes to its keyword."
  (dolist (case '(("{\"deploy\":{}}" (:arm :deploy :value nil))
                  ("{\"maintenance\":{}}" (:arm :maintenance :value nil))
                  ("{\"operator\":{\"note\":\"paging\"}}"
                   (:arm :operator :value (:note "paging")))))
    (should (equal (zettel-workspace-test-wire-common--decode
                    #'zettel-workspace-wire-decode-drain-reason (nth 0 case))
                   (nth 1 case)))))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-unset-is-a-breach ()
  "A DrainReason with no arm is not a reason at all."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-drain-reason
                     (zettel-workspace-test-wire-common--parse "{}"))))
                 '("DrainReason" kind "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-two-arms-is-a-breach ()
  "Two DrainReason arms set is refused loudly."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-drain-reason
                     (zettel-workspace-test-wire-common--parse
                      "{\"deploy\":{},\"maintenance\":{}}"))))
                 '("DrainReason" kind "oneof has more than one arm set"))))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-refuses-an-unknown-arm ()
  "An arm this build does not know is refused as an unknown field."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-drain-reason
                     (zettel-workspace-test-wire-common--parse "{\"rehearsal\":{}}"))))
                 '("DrainReason" rehearsal "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-encodes-an-empty-arm ()
  "An empty arm encodes as `{}': the arm being set is the whole assertion."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (json-serialize
                    (zettel-workspace-wire-encode-drain-reason '(:arm :deploy :value nil))))
                 "{\"deploy\":{}}")))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-refuses-a-blank-note ()
  "The operator note is REQUIRED non-blank and is refused at the request."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-drain-reason
                     '(:arm :operator :value (:note "   ")))))
                 '("DrainReasonOperator" note "operator note is blank"))))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-refuses-an-unknown-arm-on-encode ()
  "An unknown arm keyword never reaches the wire."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-drain-reason '(:arm :rehearsal :value nil))))
                 '("DrainReason" kind "unknown oneof arm"))))

(ert-deftest zettel-workspace-test-wire-common-drain-reason-round-trips-every-arm ()
  "Each arm survives encode, serialize, parse and decode unchanged."
  (dolist (value '((:arm :deploy :value nil)
                   (:arm :maintenance :value nil)
                   (:arm :operator :value (:note "paging"))))
    (let ((json (zettel-workspace-test-wire-common--quiet
                  (json-serialize (zettel-workspace-wire-encode-drain-reason value)))))
      (should (equal (zettel-workspace-test-wire-common--decode
                      #'zettel-workspace-wire-decode-drain-reason json)
                     value)))))

;;;; ---- WorkspacePriority ----

(ert-deftest zettel-workspace-test-wire-common-workspace-priority-encodes-every-level ()
  "Every priority level encodes to its own empty arm."
  (dolist (case '((:p05 "{\"p05\":{}}")
                  (:p1 "{\"p1\":{}}")
                  (:p2 "{\"p2\":{}}")
                  (:p3 "{\"p3\":{}}")))
    (should (equal (zettel-workspace-test-wire-common--quiet
                     (json-serialize
                      (zettel-workspace-wire-encode-workspace-priority
                       (list :arm (nth 0 case) :value nil))))
                   (nth 1 case)))))

(ert-deftest zettel-workspace-test-wire-common-workspace-priority-refuses-an-unset-level ()
  "A priority with no level is not a priority."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire-encode-workspace-priority nil)))
                 '("WorkspacePriority" level "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-workspace-priority-refuses-an-unknown-level ()
  "A level outside the declared vocabulary is refused before send."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-workspace-priority
                     '(:arm :p4 :value nil))))
                 '("WorkspacePriority" level "unknown oneof arm"))))

(ert-deftest zettel-workspace-test-wire-common-empty-arm-refuses-a-payload ()
  "An empty message given a payload is a caller bug, refused at the encode."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-encode-workspace-priority
                     '(:arm :p1 :value (:level 1)))))
                 '("WorkspacePriorityP1" - "expected an empty message"))))


;;;; ---- Shared SessionFault arm messages (landing 4) ---------------------
;;
;; The base decoders live here because TWO parents carry them — SessionFault
;; on the SessionHealth response and HostFault on the host stream — and
;; validation lives once per message.

(ert-deftest zettel-workspace-test-wire-common-int32-absent-is-the-proto3-default ()
  "An omitted int32 is 0, which protojson omits rather than spells."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-shim-died "{}")
                 '(:exit-code 0))))

(ert-deftest zettel-workspace-test-wire-common-int32-accepts-a-decimal-string ()
  "int32 is accepted in protojson's int64 string spelling as readily as a number."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-shim-died
                  "{\"exitCode\":\"-1\"}")
                 '(:exit-code -1))))

(ert-deftest zettel-workspace-test-wire-common-int32-refuses-a-non-integer ()
  "A non-integer at an int32 position is a contract breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-session-fault-shim-died
                     (zettel-workspace-test-wire-common--parse "{\"exitCode\":\"nine\"}"))))
                 '("SessionFaultShimDied" exitCode "expected an integer"))))

(ert-deftest zettel-workspace-test-wire-common-fault-string-absent-is-the-proto3-default ()
  "An omitted string inside a fault arm is the empty string, not a breach."
  (should (equal (plist-get
                  (zettel-workspace-test-wire-common--decode
                   #'zettel-workspace-wire-decode-session-fault-shim-start-failed "{}")
                  :stderr-tail)
                 "")))

(ert-deftest zettel-workspace-test-wire-common-session-fault-shim-start-failed-decodes ()
  "The shim-start-failed class carries the exit code and the stderr tail."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-shim-start-failed
                  "{\"exitCode\":3,\"stderrTail\":\"panic\"}")
                 '(:exit-code 3 :stderr-tail "panic"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-vendor-start-retrying-decodes ()
  "The retrying class carries the attempt count, the cause and the window anchor."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-vendor-start-retrying
                  "{\"failedAttempts\":2,\"cause\":\"timed out\",\"failingSinceMs\":\"1000\"}")
                 '(:failed-attempts 2 :cause "timed out" :failing-since-ms 1000))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-vendor-start-retrying-absent-fields-are-defaults ()
  "An all-default retrying class decodes to zeros and the empty cause."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-vendor-start-retrying "{}")
                 '(:failed-attempts 0 :cause "" :failing-since-ms 0))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-vendor-start-retrying-refuses-unknown-field ()
  "An unknown key inside the retrying class is refused, never dropped."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-session-fault-vendor-start-retrying
                     (zettel-workspace-test-wire-common--parse "{\"why\":\"x\"}"))))
                 '("SessionFaultVendorStartRetrying" why "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-vendor-start-rejected-decodes ()
  "The rejected class carries the vendor's cause."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-vendor-start-rejected
                  "{\"cause\":\"model missing\"}")
                 '(:cause "model missing"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-vendor-start-failed-decodes ()
  "The failed class carries the attempts, the last cause and the window anchor."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-vendor-start-failed
                  "{\"failedAttempts\":90,\"lastCause\":\"overloaded\",\"failingSinceMs\":\"2000\"}")
                 '(:failed-attempts 90 :last-cause "overloaded" :failing-since-ms 2000))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-keepalive-undelivered-decodes ()
  "The undelivered keep-alive carries its cause and when it was due."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-keepalive-undelivered
                  "{\"cause\":\"submit failed\",\"dueAtMs\":\"2000\"}")
                 '(:cause "submit failed" :due-at-ms 2000))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-keepalive-undelivered-untimed-decodes-to-zero ()
  "An undelivered keep-alive the keeper could not time states no due instant."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-keepalive-undelivered
                  "{\"cause\":\"could not read the workspace\"}")
                 '(:cause "could not read the workspace" :due-at-ms 0))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-shim-reported-decodes ()
  "A relayed shim-side fault names the component and the shim's own kind."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-shim-reported
                  "{\"component\":\"stdout\",\"kind\":\"parse\"}")
                 '(:component "stdout" :kind "parse"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-refuses-an-unknown-field ()
  "An unknown key inside a fault arm is refused, never dropped."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-session-fault-resume-failed
                     (zettel-workspace-test-wire-common--parse "{\"why\":\"x\"}"))))
                 '("SessionFaultResumeFailed" why "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-empty-arm-decodes-to-nil ()
  "An empty fault class decodes to nil: the arm is the whole assertion."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-link-severed "{}")
                 nil)))

(ert-deftest zettel-workspace-test-wire-common-session-fault-conversation-abandoned-decodes ()
  "The abandoned-conversation class names the vendor session id left behind."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-conversation-abandoned
                  "{\"vendorSessionId\":\"vs-9\"}")
                 '(:vendor-session-id "vs-9"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-session-absent-decodes ()
  "The session-absent class is empty: the arm is the whole fact."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-session-absent "{}")
                 nil)))

(ert-deftest zettel-workspace-test-wire-common-session-fault-watch-open-refused-decodes ()
  "The refused-open class names the operation and the handle it named."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-watch-open-refused
                  "{\"operation\":\"WatchTranscript\",\"handle\":\"h-3\"}")
                 '(:operation "WatchTranscript" :handle "h-3"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-daemon-state-unreadable-decodes ()
  "The unreadable-state class carries the state client's own account."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-daemon-state-unreadable
                  "{\"cause\":\"store closed\"}")
                 '(:cause "store closed"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-adoption-window-expired-decodes ()
  "The expired-window class carries the window as the controller rendered it."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-adoption-window-expired
                  "{\"adoptionWindow\":\"30s\"}")
                 '(:adoption-window "30s"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-final-answer-unresolved-decodes ()
  "The unresolved-final-answer class carries the turn, the unit and the `why'
that tells its three cases apart."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-session-fault-final-answer-unresolved
                  "{\"turn\":\"turn-7\",\"unit\":\"msg_01:0\",\"why\":\"no_answer_named\"}")
                 '(:turn "turn-7" :unit "msg_01:0" :why "no_answer_named"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-final-answer-unresolved-refuses-a-field ()
  "A field the unresolved-final-answer class does not declare is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-session-fault-final-answer-unresolved
                     (zettel-workspace-test-wire-common--parse "{\"turn\":\"t\",\"unit\":\"u\",\"why\":\"w\",\"row\":\"r\"}"))))
                 '("SessionFaultFinalAnswerUnresolved" row "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-session-fault-session-absent-refuses-a-field ()
  "A field inside the empty session-absent class is refused, never dropped."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-session-fault-session-absent
                     (zettel-workspace-test-wire-common--parse "{\"why\":\"x\"}"))))
                 '("SessionFaultSessionAbsent" why "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-double-present-is-a-number ()
  "protojson carries a double as a JSON number, decoded as a float."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"scale\":1.5}")))
    (should (equal (zettel-workspace-wire--decode-double "M" 'scale object) 1.5))))

(ert-deftest zettel-workspace-test-wire-common-double-accepts-a-decimal-string ()
  "protojson also accepts the decimal-string spelling of a double."
  (let ((object (zettel-workspace-test-wire-common--parse "{\"scale\":\"1.5\"}")))
    (should (equal (zettel-workspace-wire--decode-double "M" 'scale object) 1.5))))

(ert-deftest zettel-workspace-test-wire-common-double-absent-is-zero ()
  "An absent non-optional double is the proto3 default protojson omits."
  (should (equal (zettel-workspace-wire--decode-double "M" 'scale nil) 0.0)))

(ert-deftest zettel-workspace-test-wire-common-double-refuses-a-non-number ()
  "A non-numeric spelling in a double field is a contract breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-double
                     "M" 'scale (zettel-workspace-test-wire-common--parse "{\"scale\":\"NaN\"}"))))
                 '("M" scale "expected a double"))))

(ert-deftest zettel-workspace-test-wire-common-optional-double-absent-is-nil ()
  "An absent optional double is nil: presence is the fact, never a 0.0."
  (should-not (zettel-workspace-wire--decode-optional-double "M" 'fill nil)))

(ert-deftest zettel-workspace-test-wire-common-optional-double-present-is-a-float ()
  "A present optional double decodes as a float, number or decimal string."
  (should (equal (zettel-workspace-wire--decode-optional-double
                  "M" 'fill (zettel-workspace-test-wire-common--parse "{\"fill\":0.25}"))
                 0.25))
  (should (equal (zettel-workspace-wire--decode-optional-double
                  "M" 'fill (zettel-workspace-test-wire-common--parse "{\"fill\":\"0.25\"}"))
                 0.25)))

(ert-deftest zettel-workspace-test-wire-common-optional-double-refuses-a-non-number ()
  "A non-numeric spelling in an optional double field is a contract breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-optional-double
                     "M" 'fill (zettel-workspace-test-wire-common--parse "{\"fill\":\"NaN\"}"))))
                 '("M" fill "expected a double"))))

;;;; ---- TurnId encode, uint64, and UserSaid decode (a held-prompt edit) ----

(ert-deftest zettel-workspace-test-wire-common-turn-id-encodes-its-echo-token ()
  "A TurnId encodes its opaque value verbatim."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire-encode-turn-id '(:value "turn-42")))
                 '((value . "turn-42")))))

(ert-deftest zettel-workspace-test-wire-common-turn-id-encode-refuses-a-non-string ()
  "A TurnId with no string value is refused before the wire."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda () (zettel-workspace-wire-encode-turn-id '(:value 7))))
                 '("TurnId" value "expected a string"))))

(ert-deftest zettel-workspace-test-wire-common-uint64-reads-the-decimal-string ()
  "protojson emits a uint64 as a decimal string."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire--decode-uint64
                    "M" 'edit (zettel-workspace-test-wire-common--parse "{\"edit\":\"12\"}")))
                 12)))

(ert-deftest zettel-workspace-test-wire-common-uint64-absent-is-zero ()
  "An absent uint64 is the proto3 default."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire--decode-uint64 "M" 'edit nil))
                 0)))

(ert-deftest zettel-workspace-test-wire-common-uint64-refuses-a-negative ()
  "A negative value is a breach for an unsigned field."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-uint64
                     "M" 'edit (zettel-workspace-test-wire-common--parse "{\"edit\":\"-1\"}"))))
                 '("M" edit "expected a non-negative integer"))))

(ert-deftest zettel-workspace-test-wire-common-user-said-decodes-text-and-a-path-image ()
  "A UserSaid decodes its blocks in order, words and a path image."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-user-said
                  "{\"content\":{\"blocks\":[{\"text\":{\"text\":\"hi\"}},{\"image\":{\"path\":{\"path\":\"/i.png\"},\"mediaType\":\"image/png\"}}]}}")
                 '(:content (:blocks ((:arm :text :value (:text "hi"))
                                      (:arm :image
                                       :value (:location (:arm :path :value (:path "/i.png"))
                                               :media-type "image/png"))))))))

(ert-deftest zettel-workspace-test-wire-common-user-said-decodes-a-url-image ()
  "An image by URL decodes under its own arm."
  (should (equal (plist-get
                  (car (plist-get (plist-get (zettel-workspace-test-wire-common--decode
                                              #'zettel-workspace-wire-decode-user-said
                                              "{\"content\":{\"blocks\":[{\"image\":{\"url\":{\"url\":\"https://x/i.png\"}}}]}}")
                                             :content)
                                  :blocks))
                  :value)
                 '(:location (:arm :url :value (:url "https://x/i.png")) :media-type ""))))

(ert-deftest zettel-workspace-test-wire-common-user-said-decodes-an-unsupported-block ()
  "An unsupported block keeps its kind and its raw payload."
  (should (equal (car (plist-get (plist-get (zettel-workspace-test-wire-common--decode
                                             #'zettel-workspace-wire-decode-user-said
                                             "{\"content\":{\"blocks\":[{\"unsupported\":{\"kind\":\"doc\"}}]}}")
                                            :content)
                                 :blocks))
                 '(:arm :unsupported :value (:kind "doc" :raw nil)))))

(ert-deftest zettel-workspace-test-wire-common-user-said-decodes-a-quote-block ()
  "A quote of the bubble a prompt replied to keeps its text and row."
  (should (equal (car (plist-get (plist-get (zettel-workspace-test-wire-common--decode
                                             #'zettel-workspace-wire-decode-user-said
                                             "{\"content\":{\"blocks\":[{\"quote\":{\"text\":\"> hi\",\"quotedRow\":\"r1\"}}]}}")
                                            :content)
                                 :blocks))
                 '(:arm :quote :value (:text "> hi" :quoted-row "r1")))))

(ert-deftest zettel-workspace-test-wire-common-a-quote-block-refuses-an-unknown-field ()
  "A quote carries its text and row, and nothing else."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-user-said
                     (zettel-workspace-test-wire-common--parse
                      "{\"content\":{\"blocks\":[{\"quote\":{\"text\":\"> hi\",\"tint\":1}}]}}"))))
                 '("UserQuoteBlock" tint "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-user-said-without-content-is-a-breach ()
  "`content' is REQUIRED on a UserSaid."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-user-said (zettel-workspace-test-wire-common--parse "{}"))))
                 '("UserSaid" content "required message field is absent"))))

(ert-deftest zettel-workspace-test-wire-common-user-content-block-unset-is-a-breach ()
  "A UserContentBlock with no arm set is a breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-user-content-block (zettel-workspace-test-wire-common--parse "{}"))))
                 '("UserContentBlock" block "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-image-block-refuses-an-unknown-field ()
  "An unknown field on an ImageBlock is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-image-block
                     (zettel-workspace-test-wire-common--parse "{\"path\":{\"path\":\"/i\"},\"bytes\":\"x\"}"))))
                 '("ImageBlock" bytes "unknown field"))))

;;;; ---- conversation.v1.LockHolderFailure ----

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-decodes-a-spawn-failure ()
  "A spawn failure carries the operating system's account."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-lock-holder-failure
                  "{\"binary\":\"/b/shim-lock\",\"spawnFailed\":{\"osError\":\"spawn ENOENT\"}}")
                 '(:binary "/b/shim-lock" :how (:arm :spawn-failed :value (:os-error "spawn ENOENT"))))))

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-decodes-an-exit ()
  "An exit carries its code and the holder's stderr."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-lock-holder-failure
                  "{\"binary\":\"/b/shim-lock\",\"exited\":{\"code\":1,\"stderr\":\"EACCES\"}}")
                 '(:binary "/b/shim-lock" :how (:arm :exited :value (:code 1 :stderr "EACCES"))))))

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-decodes-a-signal ()
  "A signal death carries the signal's name."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-lock-holder-failure
                  "{\"binary\":\"/b/shim-lock\",\"signaled\":{\"signal\":\"SIGSEGV\"}}")
                 '(:binary "/b/shim-lock" :how (:arm :signaled :value (:signal "SIGSEGV" :stderr ""))))))

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-decodes-a-wrong-line ()
  "A wrong answer carries the line the holder wrote."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-lock-holder-failure
                  "{\"binary\":\"/b/shim-lock\",\"misanswered\":{\"line\":\"ok\"}}")
                 '(:binary "/b/shim-lock" :how (:arm :misanswered :value (:line "ok"))))))

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-decodes-silence ()
  "Silence carries the bound the shim waited."
  (should (equal (zettel-workspace-test-wire-common--decode
                  #'zettel-workspace-wire-decode-lock-holder-failure
                  "{\"binary\":\"/b/shim-lock\",\"silent\":{\"timeoutMs\":5000}}")
                 '(:binary "/b/shim-lock" :how (:arm :silent :value (:timeout-ms 5000))))))

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-refuses-an-unset-how ()
  "A failure that says nothing of how the holder failed is a breach."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-lock-holder-failure
                     (zettel-workspace-test-wire-common--parse "{\"binary\":\"/b/shim-lock\"}"))))
                 '("LockHolderFailure" "how" "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-lock-holder-failure-refuses-a-field ()
  "A field LockHolderFailure does not declare is refused."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-lock-holder-failure
                     (zettel-workspace-test-wire-common--parse "{\"binary\":\"b\",\"osError\":\"x\"}"))))
                 '("LockHolderFailure" osError "unknown field"))))

;;;; ---- DaemonStreamEnding ----

(ert-deftest zettel-workspace-test-wire-common-daemon-stream-ending-decodes-to-nil ()
  "The planned ending is an empty message: its presence is the whole fact."
  (should (null (zettel-workspace-test-wire-common--decode
                 #'zettel-workspace-wire-decode-daemon-stream-ending "{}"))))

(ert-deftest zettel-workspace-test-wire-common-daemon-stream-ending-refuses-a-field ()
  "A field on the ending is a schema this consumer does not hold."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire-decode-daemon-stream-ending
                     (zettel-workspace-test-wire-common--parse "{\"address\":\"x\"}"))))
                 '("DaemonStreamEnding" address "unknown field"))))

;;;; ---- One record per top-level codec call ----

(defmacro zettel-workspace-test-wire-common--capturing-logs (records &rest body)
  "Run BODY collecting each debug line's formatted text into RECORDS, in order.
RECORDS names a variable the caller has bound."
  (declare (indent 1))
  `(progn
     (setq ,records nil)
     (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-into ,records))
               ((symbol-function 'zettel-workspace--emit-error) (lambda (&rest _) nil)))
       ,@body)
     (setq ,records (nreverse ,records))))

(defun zettel-workspace-test-wire-common--nested-codec (value)
  "Decode VALUE as a two-message tree: Inner inside Outer."
  (zettel-workspace-wire--decoded
   "Outer" (list :inner (zettel-workspace-wire--decoded "Inner" value))))

(ert-deftest zettel-workspace-test-wire-call-decode-writes-one-record-for-the-tree ()
  "A decoded tree of two messages writes one record naming the outermost."
  ;; Arrange / Act
  (let (records)
    (zettel-workspace-test-wire-common--capturing-logs records
      (zettel-workspace-wire-call 'decode #'zettel-workspace-test-wire-common--nested-codec 1))
    ;; Assert
    (should (equal records
                   '("elisp.wire.decoded message=Outer messages=2 codec=zettel-workspace-test-wire-common--nested-codec")))))

(ert-deftest zettel-workspace-test-wire-call-returns-the-codec-result ()
  "The call answers exactly what the codec answered."
  ;; Arrange / Act
  (let ((result (zettel-workspace-test-wire-common--quiet
                  (zettel-workspace-wire-call 'decode #'zettel-workspace-test-wire-common--nested-codec 1))))
    ;; Assert
    (should (equal result '(:inner 1)))))

(ert-deftest zettel-workspace-test-wire-call-encode-writes-an-encoded-record ()
  "An encode is recorded under `elisp.wire.encoded'."
  ;; Arrange / Act
  (let (records)
    (zettel-workspace-test-wire-common--capturing-logs records
      (zettel-workspace-wire-call 'encode #'zettel-workspace-wire-encode-turn-id '(:value "t-1")))
    ;; Assert
    (should (equal records
                   '("elisp.wire.encoded message=TurnId messages=1 codec=zettel-workspace-wire-encode-turn-id")))))

(ert-deftest zettel-workspace-test-wire-codec-outside-a-call-writes-no-record ()
  "A message decoded outside a top-level call is not recorded on its own."
  ;; Arrange / Act
  (let (records)
    (zettel-workspace-test-wire-common--capturing-logs records
      (zettel-workspace-test-wire-common--nested-codec 1))
    ;; Assert
    (should-not records)))

(ert-deftest zettel-workspace-test-wire-call-nested-in-a-call-is-counted-into-it ()
  "A top-level call made inside another is one more message of the outer tree."
  ;; Arrange / Act
  (let (records)
    (zettel-workspace-test-wire-common--capturing-logs records
      (zettel-workspace-wire-call
       'decode
       (lambda (value)
         (zettel-workspace-wire--decoded
          "Wrapper"
          (zettel-workspace-wire-call 'decode #'zettel-workspace-test-wire-common--nested-codec value)))
       1))
    ;; Assert
    (should (= (length records) 1))
    (should (string-match-p "message=Wrapper messages=3" (car records)))))

(ert-deftest zettel-workspace-test-wire-call-breach-writes-no-success-record ()
  "A codec that breaches the contract signals and records no decode."
  ;; Arrange
  (let (records breach)
    (zettel-workspace-test-wire-common--capturing-logs records
      ;; Act
      (setq breach (zettel-workspace-test-wire-common--breach
                    (lambda ()
                      (zettel-workspace-wire-call 'decode #'zettel-workspace-wire-decode-turn-id
                                            '((value . 7)))))))
    ;; Assert
    (should breach)
    (should-not records)))

(ert-deftest zettel-workspace-test-wire-call-breach-still-records-the-error ()
  "A breach inside a top-level call keeps its ERROR record."
  ;; Arrange
  (let ((errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into errors))
              ((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
      ;; Act
      (ignore-errors
        (zettel-workspace-wire-call 'decode #'zettel-workspace-wire-decode-turn-id '((value . 7)))))
    ;; Assert
    (should (= (length errors) 1))
    (should (string-match-p "elisp.wire.contract-breach message=TurnId" (car errors)))))

(ert-deftest zettel-workspace-test-wire-call-rejects-an-unknown-direction ()
  "A direction other than decode or encode is a caller bug and signals."
  ;; Arrange / Act / Assert
  (should-error (zettel-workspace-test-wire-common--quiet
                  (zettel-workspace-wire-call 'transcode #'identity 1))))

(ert-deftest zettel-workspace-test-wire-common-a-parent-not-open-state-names-its-own-message-in-a-breach ()
  "Each state arm is its own empty message (`WorkspaceParentNotOpenBacklogged',
`...Finished', `...Finishing'), so a payload on one is refused under that name."
  (dolist (case '(("backlogged" . "WorkspaceParentNotOpenBacklogged")
                  ("finished" . "WorkspaceParentNotOpenFinished")
                  ("finishing" . "WorkspaceParentNotOpenFinishing")))
    (should (equal (zettel-workspace-test-wire-common--breach
                    (lambda ()
                      (zettel-workspace-wire-decode-workspace-parent-not-open
                       (zettel-workspace-test-wire-common--parse
                        (format "{\"parent\":{\"id\":\"p\",\"dir\":\"/w/p\"},\"%s\":{\"extra\":1}}"
                                (car case))))))
                   (list (cdr case) 'extra "unknown field")))))

(ert-deftest zettel-workspace-test-wire-common-a-parent-not-open-refuses-the-renamed-closed-states ()
  "The `closed' and `closing' states are `finished' and `finishing' now:
either old key is an unknown field."
  (dolist (old '("closed" "closing"))
    (should (equal (zettel-workspace-test-wire-common--breach
                    (lambda ()
                      (zettel-workspace-wire-decode-workspace-parent-not-open
                       (zettel-workspace-test-wire-common--parse
                        (format "{\"parent\":{\"id\":\"p\",\"dir\":\"/w/p\"},\"%s\":{}}" old)))))
                   (list "WorkspaceParentNotOpen" (intern old) "unknown field")))))

;;;; ---- A message whose only fields are one oneof's arms ----

(ert-deftest zettel-workspace-test-wire-common-oneof-message-decodes-the-set-arm ()
  "The arms table is the key list, and the one set arm decodes."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire--decode-oneof-message
                    "M" 'kind (zettel-workspace-test-wire-common--parse "{\"operator\":{\"note\":\"rollout\"}}")
                    zettel-workspace-test-wire-common--oneof-arms))
                 '(:arm :operator :value (:note "rollout")))))

(ert-deftest zettel-workspace-test-wire-common-oneof-message-refuses-a-key-no-arm-names ()
  "A key the arms table does not hold is refused as an unknown field."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-oneof-message
                     "M" 'kind (zettel-workspace-test-wire-common--parse "{\"other\":{}}")
                     zettel-workspace-test-wire-common--oneof-arms)))
                 '("M" other "unknown field"))))

(ert-deftest zettel-workspace-test-wire-common-oneof-message-unset-is-a-breach-by-default ()
  "An empty message is an unset oneof, a breach unless unset is legal."
  (should (equal (zettel-workspace-test-wire-common--breach
                  (lambda ()
                    (zettel-workspace-wire--decode-oneof-message
                     "M" 'kind (zettel-workspace-test-wire-common--parse "{}")
                     zettel-workspace-test-wire-common--oneof-arms)))
                 '("M" kind "oneof is unset"))))

(ert-deftest zettel-workspace-test-wire-common-oneof-message-unset-is-nil-where-legal ()
  "Where unset is legal, an empty message decodes to nil."
  (should (equal (zettel-workspace-test-wire-common--quiet
                   (zettel-workspace-wire--decode-oneof-message
                    "M" 'kind (zettel-workspace-test-wire-common--parse "{}")
                    zettel-workspace-test-wire-common--oneof-arms t))
                 nil)))

(provide 'test-wire-common)

;;; test-wire-common.el ends here
