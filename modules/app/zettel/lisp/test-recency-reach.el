;;; test-recency-reach.el --- Tests for the recency walk's reach -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for recency-reach.el: which tabs the recency walk reaches soonest,
;; and reporting that reach to the daemon for the sidebar's gutters.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- The reach ----

(ert-deftest zettel-workspace-test-recency-reach-assigns-each-tab-its-nearer-chord ()
  "A tab goes to whichever chord lands on it in fewer presses."
  ;; Arrange: the ring from the most recent: c is current.
  (let ((ring '("c" "b" "a" "z" "y")))
    ;; Act / Assert: `s-[' meets b a z y; `s-]' meets y z a b.
    (should (equal (zettel-workspace--recency-reach ring ring "c")
                   '(("b" :older 1) ("a" :older 2) ("y" :newer 1) ("z" :newer 2))))))

(ert-deftest zettel-workspace-test-recency-reach-gives-a-tie-to-older ()
  "A tab equally far both ways is reached `s-['."
  (let ((ring '("c" "b" "a" "z")))
    (should (equal (zettel-workspace--recency-reach ring ring "c")
                   '(("b" :older 1) ("a" :older 2) ("z" :newer 1))))))

(ert-deftest zettel-workspace-test-recency-reach-keeps-the-two-nearest-each-way ()
  "Each chord marks at most two tabs, the nearest."
  ;; Arrange: six other tabs, three nearer each way, so one each way is left.
  (let* ((ring (cons "current" (mapcar (lambda (i) (format "t%02d" i)) (number-sequence 1 6))))
         ;; Act.
         (reach (zettel-workspace--recency-reach ring ring "current")))
    ;; Assert.
    (should (equal (mapcar #'car reach)
                   '("t01" "t02" "t06" "t05")))
    (should (equal (mapcar #'caddr reach) '(1 2 1 2)))))

(ert-deftest zettel-workspace-test-recency-reach-counts-only-drawn-tabs ()
  "A folded tab is passed over, so it neither takes a press nor wears a gutter."
  (should (equal (zettel-workspace--recency-reach '("c" "folded" "b" "a") '("c" "b" "a") "c")
                 '(("b" :older 1) ("a" :newer 1)))))

(ert-deftest zettel-workspace-test-recency-reach-from-an-undrawn-current ()
  "A folded current workspace has no gutter and steps from its own place."
  (should (equal (zettel-workspace--recency-reach '("folded" "b" "a") '("b" "a") "folded")
                 '(("b" :older 1) ("a" :newer 1)))))

(ert-deftest zettel-workspace-test-recency-reach-counts-an-unreported-stop-and-reports-only-drawn-tabs ()
  "A workspace a fold hides takes a press but wears no gutter, since the sidebar
draws no row for it."
  (should (equal (zettel-workspace--recency-reach '("c" "folded" "b" "a") '("c" "folded" "b" "a") "c" '("c" "b" "a"))
                 '(("b" :older 2) ("a" :newer 1)))))

(ert-deftest zettel-workspace-test-recency-reach-now-counts-every-stop-of-the-ring ()
  "The reach the gutters show counts every workspace the walk lands on, a tabless
one included."
  (cl-letf (((symbol-function 'zettel-workspace-host-pending-selection) #'ignore)
            ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "c"))
            ((symbol-function 'zettel-workspace--recency-ring) (lambda (_current) '("c" "folded" "b" "a")))
            ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () '("a" "b" "c")))
            ((symbol-function 'zettel-workspace-roster-open-entry-named) #'zettel-workspace-test-recency-reach--open-entry))
    (should (equal (zettel-workspace--recency-reach-now) '(("b" :older 2) ("a" :newer 1))))))

(ert-deftest zettel-workspace-test-recency-reach-now-leaves-out-a-drawn-backlogged-tab ()
  "A backlogged tab is drawn while the Backlog is unfolded, and is not reported.
It stays a stop of the ring, so the presses count it."
  (cl-letf (((symbol-function 'zettel-workspace-host-pending-selection) #'ignore)
            ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "c"))
            ((symbol-function 'zettel-workspace--recency-ring) (lambda (_current) '("c" "backlogged" "b" "a")))
            ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () '("a" "b" "c" "backlogged")))
            ((symbol-function 'zettel-workspace-roster-open-entry-named)
             (lambda (name)
               (unless (equal name "backlogged")
                 (zettel-workspace-test-recency-reach--open-entry name)))))
    (should (equal (zettel-workspace--recency-reach-now) '(("b" :older 2) ("a" :newer 1))))))

(ert-deftest zettel-workspace-test-recency-reach-of-a-lone-tab-is-empty ()
  "With no other tab nothing is reached."
  (should-not (zettel-workspace--recency-reach '("c") '("c") "c")))

(ert-deftest zettel-workspace-test-recency-reach-counts-with-the-ring-walk ()
  "The presses are counted by the chords' own stepping, never a second copy of it."
  (should (string-match-p "zettel-workspace--ring-walk"
                          (format "%S" (symbol-function 'zettel-workspace--recency-reach)))))

(ert-deftest zettel-workspace-test-recency-reach-now-is-empty-while-no-open-tab-is-drawn ()
  "With no drawn tab of the Open section nothing is reported, never the ring.
2026-12-23: on the link-up of a startup, before any tab was drawn, the whole ring
was reported and a workspace the roster did not list open signaled."
  ;; Arrange
  (cl-letf (((symbol-function 'zettel-workspace-host-pending-selection) #'ignore)
            ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "c"))
            ((symbol-function 'zettel-workspace--recency-ring) (lambda (_current) '("c" "b" "a")))
            ((symbol-function 'zettel-workspace--drawn-tab-names) #'ignore))
    ;; Act / Assert
    (should-not (zettel-workspace--recency-reach-now))))

(ert-deftest zettel-workspace-test-recency-reach-now-starts-from-the-pending-request ()
  "The reach starts where the next press does: an unanswered request first."
  (cl-letf (((symbol-function 'zettel-workspace-host-pending-selection) (lambda () "b"))
            ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "c"))
            ((symbol-function 'zettel-workspace--recency-ring) (lambda (current) (list current "c" "a")))
            ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () '("a" "b" "c")))
            ((symbol-function 'zettel-workspace-roster-open-entry-named) #'zettel-workspace-test-recency-reach--open-entry))
    (should (equal (zettel-workspace--recency-reach-now) '(("c" :older 1) ("a" :newer 1))))))

(ert-deftest zettel-workspace-test-recency-reach-now-with-no-workspace-is-empty ()
  "Standing on no workspace reaches nothing."
  (cl-letf (((symbol-function 'zettel-workspace-host-pending-selection) #'ignore)
            ((symbol-function 'zettel-workspace--ws-current-name) #'ignore))
    (should-not (zettel-workspace--recency-reach-now))))

;;;; ---- The request ----

(defun zettel-workspace-test-recency-reach--open-entry (name)
  "Return a roster open entry for NAME whose ref names NAME's directory."
  (list :name name :ref (list :id name :dir (concat "/w/" name))))

(ert-deftest zettel-workspace-test-recency-reach-request-names-each-ref ()
  "Each reach is sent with its workspace's daemon ref."
  (cl-letf (((symbol-function 'zettel-workspace-roster-open-entry-named) #'zettel-workspace-test-recency-reach--open-entry))
    (should (equal (zettel-workspace--recency-reach-request '(("a" :older 1) ("b" :newer 2)))
                   '(:reaches ((:workspace (:id "a" :dir "/w/a") :direction (:arm :older :value (:presses 1)))
                               (:workspace (:id "b" :dir "/w/b") :direction (:arm :newer :value (:presses 2)))))))))

(ert-deftest zettel-workspace-test-recency-reach-request-refuses-a-tab-the-roster-does-not-list ()
  "A reached tab with no open roster entry is a broken invariant: recorded at error
and signalled."
  (let ((records nil))
    (cl-letf (((symbol-function 'zettel-workspace-roster-open-entry-named) #'ignore)
              ((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-leveled-into records 'error)))
      (should-error (zettel-workspace--recency-reach-request '(("a" :older 1))))
      (should (seq-some (lambda (r) (string-match-p "recency-reach.unregistered ws=a arm=:older presses=1" (cdr r)))
                        records)))))

(ert-deftest zettel-workspace-test-recency-reach-request-reads-the-ref-off-the-roster-not-the-host ()
  "A killed workspace the roster still lists is sent with the roster's ref.
Killing forgets the host entry before the roster's next push drops the row;
on 2026-11-25 the reach computed in that window signalled."
  (cl-letf (((symbol-function 'zettel-workspace-host-ref) #'ignore)
            ((symbol-function 'zettel-workspace-roster-open-entry-named)
             (lambda (name)
               (and (equal name "a") (list :name "a" :ref '(:id "id-a" :dir "/w/a"))))))
    (should (equal (zettel-workspace--recency-reach-request '(("a" :older 1)))
                   '(:reaches ((:workspace (:id "id-a" :dir "/w/a")
                                :direction (:arm :older :value (:presses 1)))))))))

(ert-deftest zettel-workspace-test-recency-reach-request-encodes ()
  "The request a reach builds is one the wire codec takes."
  (cl-letf (((symbol-function 'zettel-workspace-roster-open-entry-named) #'zettel-workspace-test-recency-reach--open-entry))
    (should (equal (json-serialize
                    (zettel-workspace-wire-encode-report-recency-reach-request
                     (zettel-workspace--recency-reach-request '(("a" :older 1)))))
                   "{\"reaches\":[{\"workspace\":{\"id\":\"a\",\"dir\":\"/w/a\"},\"older\":{\"presses\":1}}]}"))))

;;;; ---- Reporting it ----

(defmacro zettel-workspace-test-recency-reach--with-reporter (reach conn &rest body)
  "Run BODY with the reporter fresh, the walk reaching REACH, and CONN newest.
Every `ReportRecencyReach' call is recorded into `calls' as (CONN . REQUEST)
with its callbacks in `answers', and every log record into `records' as
\(LEVEL . LINE)."
  (declare (indent 2))
  `(let ((zettel-workspace--recency-reach-serial (zettel-workspace-serial-create))
         (zettel-workspace--recency-reach-reported 'none)
         (zettel-workspace--recency-reach-timer nil)
         (reach-now ,reach)
         (calls nil)
         (answers nil)
         (records nil))
     (cl-letf (((symbol-function 'zettel-workspace-link-newest) (lambda () ,conn))
               ((symbol-function 'zettel-workspace--recency-reach-now) (lambda () reach-now))
               ((symbol-function 'zettel-workspace-roster-open-entry-named) #'zettel-workspace-test-recency-reach--open-entry)
               ((symbol-function 'zettel-workspace-rpc-report-recency-reach)
                (lambda (c request &rest keys)
                  (push (cons c request) calls)
                  (push keys answers)))
               ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-leveled-into records 'debug))
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-leveled-into records 'info))
               ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-leveled-into records 'error)))
       ,@body)))

(defun zettel-workspace-test-recency-reach--recorded-p (records level pattern)
  "Non-nil when RECORDS holds a LEVEL line matching PATTERN."
  (seq-some (lambda (r) (and (eq (car r) level) (string-match-p pattern (cdr r)))) records))

(defconst zettel-workspace-test-recency-reach--success '(:arm :success :value nil)
  "The answer of a report the daemon took.")

(ert-deftest zettel-workspace-test-recency-reach-report-sends-the-reach ()
  "A report sends the current reach to the newest daemon."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (should (equal (mapcar #'car calls) '(conn)))
    (should (equal (length (plist-get (cdar calls) :reaches)) 1))))

(ert-deftest zettel-workspace-test-recency-reach-report-with-no-link-sends-nothing ()
  "With no daemon there is no stream to belong to."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) nil
    (zettel-workspace--recency-reach-report)
    (should-not calls)
    (should (zettel-workspace-test-recency-reach--recorded-p records 'debug "report skipped reason=no-link"))))

(ert-deftest zettel-workspace-test-recency-reach-report-of-an-unchanged-reach-sends-nothing ()
  "A reach the daemon already took is not sent again."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (funcall (plist-get (car answers) :on-response) zettel-workspace-test-recency-reach--success)
    (zettel-workspace--recency-reach-report)
    (should (= (length calls) 1))
    (should (zettel-workspace-test-recency-reach--recorded-p records 'debug "report unchanged reaches=1"))))

(ert-deftest zettel-workspace-test-recency-reach-report-of-a-changed-reach-sends-it ()
  "A reach that moved since the daemon took the last is sent."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (funcall (plist-get (car answers) :on-response) zettel-workspace-test-recency-reach--success)
    (setq reach-now '(("b" :newer 1)))
    (zettel-workspace--recency-reach-report)
    (should (= (length calls) 2))))

(ert-deftest zettel-workspace-test-recency-reach-report-in-flight-owes-the-next ()
  "A report while one is in flight is owed, and sent once that one is answered."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (setq reach-now '(("b" :newer 1)))
    (zettel-workspace--recency-reach-report)
    (should (= (length calls) 1))
    (funcall (plist-get (car answers) :on-response) zettel-workspace-test-recency-reach--success)
    (should (= (length calls) 2))
    (should (equal (plist-get (plist-get (car (plist-get (cdar calls) :reaches)) :workspace) :id) "b"))))

(ert-deftest zettel-workspace-test-recency-reach-refusal-is-recorded-at-info-and-not-taken ()
  "A refusal for want of a stream is an ordinary reconnect, and the reach is sent
again."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (funcall (plist-get (car answers) :on-response)
             '(:arm :error :value (:cause (:arm :no-emacs-stream :value nil))))
    (should (zettel-workspace-test-recency-reach--recorded-p records 'info "report refused reaches=1"))
    (should (eq zettel-workspace--recency-reach-reported 'none))))

(ert-deftest zettel-workspace-test-recency-reach-transport-failure-is-an-error ()
  "A report that never reached an answer is recorded at error and not taken."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (funcall (plist-get (car answers) :on-failure) "connection refused")
    (should (zettel-workspace-test-recency-reach--recorded-p records 'error "report failed reaches=1 detail=\"connection refused\""))
    (should (eq zettel-workspace--recency-reach-reported 'none))))

(ert-deftest zettel-workspace-test-recency-reach-unknown-arm-is-an-error ()
  "An answer naming no known outcome is recorded at error."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (funcall (plist-get (car answers) :on-response) '(:arm :elsewhere :value nil))
    (should (zettel-workspace-test-recency-reach--recorded-p records 'error "report unknown-arm reaches=1 arm=:elsewhere"))))

(ert-deftest zettel-workspace-test-recency-reach-link-edge-reports-again ()
  "A new stream holds none of the reach, so a link edge sends it though unchanged."
  (zettel-workspace-test-recency-reach--with-reporter '(("a" :older 1)) 'conn
    (zettel-workspace--recency-reach-report)
    (funcall (plist-get (car answers) :on-response) zettel-workspace-test-recency-reach--success)
    (zettel-workspace--recency-reach-on-link 'conn)
    (should (= (length calls) 2))))

(ert-deftest zettel-workspace-test-recency-reach-change-coalesces-into-one-timer ()
  "Several changes in one command loop arm one recompute."
  (zettel-workspace-test-recency-reach--with-reporter nil 'conn
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) (timer-create))))
      (zettel-workspace--recency-reach-changed)
      (let ((first zettel-workspace--recency-reach-timer))
        (zettel-workspace--recency-reach-changed)
        (should (eq zettel-workspace--recency-reach-timer first))))))

(ert-deftest zettel-workspace-test-recency-reach-is-recomputed-on-each-change ()
  "Every roster push, perspective activation and link edge reaches the reporter."
  (should (memq #'zettel-workspace--recency-reach-changed zettel-workspace-roster-update-functions))
  (should (memq #'zettel-workspace--recency-reach-on-link zettel-workspace-link-up-functions))
  (should (memq #'zettel-workspace--recency-reach-on-link zettel-workspace-link-handover-functions))
  (should (memq #'zettel-workspace--recency-reach-on-link zettel-workspace-link-promote-functions)))

(provide 'test-recency-reach)

;;; test-recency-reach.el ends here
