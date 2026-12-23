;;; test-connect.el --- ERT tests for Zettel connect.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-connect.el -f ert-run-tests-batch-and-exit
;;
;; NO SOCKET IS EVER OPENED HERE.  `zettel-workspace-connect--open-socket' is
;; connect.el's ONE external boundary and is registered in
;; `zettel-workspace--external-boundary-functions', so the harness's guard already
;; fails any test that reaches it unstubbed.  Every test below stubs it with
;; `zettel-workspace-test-connect--dial-stub', which hands back a real but
;; CONNECTION-LESS `make-pipe-process' object — process-live-p,
;; delete-process and the sentinel all behave as production expects, while
;; nothing is dialed — and records the request bytes, the filter and the
;; sentinel so a test can drive the exchange byte by byte and
;; deterministically, with no sleeps and no scheduler dependence.
;;
;; The real loopback round trip belongs to the integration suite, not here.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-connect--spawned nil
  "List of dial records, newest first, captured by the dial stub.
Each is a plist `(:name :host :port :request :filter :sentinel :process)'.")

(defvar zettel-workspace-test-connect--logs nil
  "List of `(LEVEL . TEXT)' entries, newest first, captured from the ladder.")

(defvar zettel-workspace-test-connect--script nil
  "Canned response bytes the dial stub replays inline, or nil to stay silent.
When non-nil the stub feeds this string to the filter and then runs the
sentinel BEFORE returning, which is what makes the synchronous entry
points testable without waiting on anything.")

(defun zettel-workspace-test-connect--record-log (level site values)
  "Push a `(LEVEL . TEXT)' entry rendered from SITE and VALUES onto the log
capture."
  (push (cons level (zettel-workspace-log-site-render site values))
        zettel-workspace-test-connect--logs))

(defun zettel-workspace-test-connect--logs-matching (level regexp)
  "Return every captured LEVEL entry whose text matches REGEXP."
  (seq-filter (lambda (entry)
                (and (eq (car entry) level)
                     (string-match-p regexp (cdr entry))))
              zettel-workspace-test-connect--logs))

(defun zettel-workspace-test-connect--dial-stub (name host port request filter sentinel log-scope)
  "Stand in for `zettel-workspace-connect--open-socket' without dialing anything.
Creates a pipe process (a real process object bound to no connection),
records the exchange, and — when `zettel-workspace-test-connect--script' is set
— replays those response bytes and closes inline."
  ;; The pipe process carries INERT callbacks: the production filter and
  ;; sentinel are kept in the record and driven by the test directly, so the
  ;; whole exchange is synchronous.  Attaching the real ones would let Emacs
  ;; re-run the sentinel asynchronously after the test's `cl-letf' unwound,
  ;; firing the production `zettel-workspace--error' from outside the test.
  (let* ((process (make-pipe-process :name (concat "test-" name)
                                     :noquery t
                                     :coding 'no-conversion
                                     :filter #'ignore
                                     :sentinel #'ignore))
         (record (list :name name :host host :port port :request request
                       :log-scope log-scope
                       :filter filter :sentinel sentinel :process process)))
    (push record zettel-workspace-test-connect--spawned)
    (when zettel-workspace-test-connect--script
      (funcall filter process zettel-workspace-test-connect--script)
      (delete-process process)
      (funcall sentinel process "connection broken by remote peer\n"))
    process))

(defun zettel-workspace-test-connect--last-spawn ()
  "Return the most recent dial record."
  (car zettel-workspace-test-connect--spawned))

(defun zettel-workspace-test-connect--feed (record chunk)
  "Hand CHUNK to RECORD's process filter, as the socket's bytes would."
  (funcall (plist-get record :filter) (plist-get record :process) chunk))

(defun zettel-workspace-test-connect--exit (record &optional event)
  "End RECORD's process and run its sentinel with EVENT.
EVENT defaults to the peer hanging up, which is what a `Connection: close'
answer ends with; a test that means a connect refusal or a mid-body drop
passes the event string the real socket would carry."
  (let ((process (plist-get record :process)))
    (when (process-live-p process)
      (delete-process process))
    (funcall (plist-get record :sentinel)
             process (or event "connection broken by remote peer\n"))))

(defun zettel-workspace-test-connect--cleanup ()
  "Delete every process the dial stub created during a test."
  (dolist (record zettel-workspace-test-connect--spawned)
    (let ((process (plist-get record :process)))
      (when (process-live-p process)
        (delete-process process))))
  (setq zettel-workspace-test-connect--spawned nil))

(defmacro zettel-workspace-test-connect--with-transport (&rest body)
  "Run BODY with the spawn boundary stubbed and the logging ladder captured.
The ladder is captured rather than exercised because a test asserting a
transport branch must not also depend on the log sink, and because
`zettel-workspace--error' signals in production — a branch under test would
abort before its own assertions ran."
  (declare (indent 0))
  `(let ((zettel-workspace-test-connect--spawned nil)
         (zettel-workspace-test-connect--logs nil)
         (zettel-workspace-test-connect--script nil))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace-connect--open-socket)
                    #'zettel-workspace-test-connect--dial-stub)
                   ((symbol-function 'zettel-workspace--emit-log)
                    (lambda (_ws fmt &rest args)
                      (zettel-workspace-test-connect--record-log 'debug fmt args)))
                   ((symbol-function 'zettel-workspace--emit-info)
                    (lambda (_ws fmt &rest args)
                      (zettel-workspace-test-connect--record-log 'info fmt args)))
                   ((symbol-function 'zettel-workspace--emit-warn)
                    (lambda (_ws fmt &rest args)
                      (zettel-workspace-test-connect--record-log 'warn fmt args)))
                   ((symbol-function 'zettel-workspace--emit-error)
                    (lambda (_ws fmt &rest args)
                      (zettel-workspace-test-connect--record-log 'error fmt args))))
           ,@body)
       (zettel-workspace-test-connect--cleanup))))

(defun zettel-workspace-test-connect--http (status body &optional extra-headers)
  "Return response bytes: STATUS line, EXTRA-HEADERS, then BODY.
No `Content-Length' and no `Transfer-Encoding', so the body is delimited
by the close — the framing a Connect stream's flushed answer uses, and
the one that lets a test hand over bytes chunk by chunk."
  (concat (format "HTTP/1.1 %d %s\r\n" status (if (= status 200) "OK" "Error"))
          "Content-Type: application/json\r\n"
          (or extra-headers "")
          "\r\n"
          body))

(defun zettel-workspace-test-connect--conn ()
  "Return a connection object for a fixed loopback address."
  (zettel-workspace-connect-open "127.0.0.1:41234"))

(defvar zettel-workspace-test-connect--timers nil
  "Timers armed under `--with-bound-timers', oldest first: `(DELAY . FN)'.")

(defmacro zettel-workspace-test-connect--with-bound-timers (&rest body)
  "Run BODY with `run-at-time' queueing its timers and the settable clock.
A queued timer runs only through `zettel-workspace-test-connect--fire', which
steps `zettel-workspace-test--clock' as the loop would have, so a unary bound is
driven turn by turn with no wait.  A unary's own bound reads no clock; the
sync wait's backstop does."
  (declare (indent 0))
  `(let ((zettel-workspace-test-connect--timers nil))
     (zettel-workspace-test--with-clock 1000.0
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (delay _repeat fn &rest _)
                    (setq zettel-workspace-test-connect--timers
                          (append zettel-workspace-test-connect--timers (list (cons delay fn))))
                    nil)))
         ,@body))))

(defun zettel-workspace-test-connect--fire (&optional late)
  "Run the oldest queued timer LATE seconds after it fell due; answer its delay.
LATE stands for time the loop could not run: a host sleep or a held filter."
  (let ((timer (pop zettel-workspace-test-connect--timers)))
    (should timer)
    (setq zettel-workspace-test--clock
          (+ zettel-workspace-test--clock (car timer) (or late 0)))
    (funcall (cdr timer))
    (car timer)))

(defun zettel-workspace-test-connect--run-out (&optional late)
  "Run queued timers, each LATE seconds late, until none is left; answer their
delays."
  (let (delays)
    (while zettel-workspace-test-connect--timers
      (push (zettel-workspace-test-connect--fire late) delays))
    (nreverse delays)))

;;;; ---- Tests: envelope encoding ----

(ert-deftest zettel-workspace-test-connect-envelope-encode-frames-flag-length-and-payload ()
  "A message envelope is the flag byte, a 4-byte big-endian length, the payload."
  ;; Arrange
  (let ((payload "{\"a\":1}"))
    ;; Act
    (let ((envelope (zettel-workspace-connect-envelope-encode 0 payload)))
      ;; Assert
      (should (equal (append (substring envelope 0 5) nil) '(0 0 0 0 7)))
      (should (equal (substring envelope 5) payload)))))

(ert-deftest zettel-workspace-test-connect-envelope-encode-length-counts-utf-8-bytes ()
  "A multibyte payload's length field counts encoded BYTES, not characters."
  ;; Arrange
  (let ((payload "{\"n\":\"é\"}"))
    ;; Act
    (let ((envelope (zettel-workspace-connect-envelope-encode 0 payload)))
      ;; Assert
      (should (= (zettel-workspace-connect--envelope-length envelope)
                 (string-bytes payload)))
      (should (> (zettel-workspace-connect--envelope-length envelope)
                 (length payload))))))

(ert-deftest zettel-workspace-test-connect-envelope-encode-writes-the-end-stream-flag ()
  "The terminal frame's flag byte carries bit 0x02."
  ;; Arrange / Act
  (let ((envelope (zettel-workspace-connect-envelope-encode #x02 "{}")))
    ;; Assert
    (should (zettel-workspace-connect-envelope-end-frame-p (aref envelope 0)))))

(ert-deftest zettel-workspace-test-connect-envelope-message-flag-is-not-an-end-frame ()
  "A flag byte of 0 does not mark the terminal frame."
  ;; Arrange / Act / Assert
  (should-not (zettel-workspace-connect-envelope-end-frame-p 0)))

;;;; ---- Tests: envelope parsing ----

(ert-deftest zettel-workspace-test-connect-envelope-feed-yields-a-whole-frame ()
  "One complete envelope in one chunk yields one frame."
  ;; Arrange
  (let ((parser (zettel-workspace-connect-envelope-parser-create))
        (bytes (zettel-workspace-connect-envelope-encode 0 "{\"x\":1}")))
    ;; Act
    (let ((frames (zettel-workspace-connect-envelope-feed parser bytes)))
      ;; Assert
      (should (equal frames '((0 . "{\"x\":1}")))))))

(ert-deftest zettel-workspace-test-connect-envelope-feed-reassembles-a-split-frame ()
  "A frame split across two chunks is delivered whole on the second chunk."
  ;; Arrange
  (let* ((parser (zettel-workspace-connect-envelope-parser-create))
         (bytes (zettel-workspace-connect-envelope-encode 0 "{\"x\":1}"))
         (cut 8))
    ;; Act
    (let ((first (zettel-workspace-connect-envelope-feed parser (substring bytes 0 cut)))
          (second (zettel-workspace-connect-envelope-feed parser (substring bytes cut))))
      ;; Assert
      (should (null first))
      (should (equal second '((0 . "{\"x\":1}")))))))

(ert-deftest zettel-workspace-test-connect-envelope-feed-reassembles-a-split-length-prefix ()
  "A chunk cutting through the 4-byte length prefix holds nothing back wrongly."
  ;; Arrange
  (let* ((parser (zettel-workspace-connect-envelope-parser-create))
         (bytes (zettel-workspace-connect-envelope-encode 0 "{\"x\":1}")))
    ;; Act
    (let ((first (zettel-workspace-connect-envelope-feed parser (substring bytes 0 3)))
          (second (zettel-workspace-connect-envelope-feed parser (substring bytes 3))))
      ;; Assert
      (should (null first))
      (should (equal second '((0 . "{\"x\":1}")))))))

(ert-deftest zettel-workspace-test-connect-envelope-feed-splits-merged-frames ()
  "Several envelopes arriving in one chunk come back as separate frames in order."
  ;; Arrange
  (let ((parser (zettel-workspace-connect-envelope-parser-create))
        (bytes (concat (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")
                       (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}")
                       (zettel-workspace-connect-envelope-encode #x02 "{}"))))
    ;; Act
    (let ((frames (zettel-workspace-connect-envelope-feed parser bytes)))
      ;; Assert
      (should (equal frames '((0 . "{\"n\":1}") (0 . "{\"n\":2}") (2 . "{}")))))))

(ert-deftest zettel-workspace-test-connect-envelope-feed-retains-a-trailing-partial-frame ()
  "A whole frame followed by a partial one yields the whole frame only."
  ;; Arrange
  (let* ((parser (zettel-workspace-connect-envelope-parser-create))
         (whole (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
         (partial (substring (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}") 0 6)))
    ;; Act
    (let ((frames (zettel-workspace-connect-envelope-feed parser (concat whole partial))))
      ;; Assert
      (should (equal frames '((0 . "{\"n\":1}"))))
      (should (= (length (zettel-workspace-connect-envelope-parser-buffer parser))
                 (length partial))))))

(ert-deftest zettel-workspace-test-connect-envelope-feed-decodes-utf-8-payloads ()
  "A multibyte payload survives the byte-length framing intact."
  ;; Arrange
  (let ((parser (zettel-workspace-connect-envelope-parser-create))
        (payload "{\"n\":\"héllo\"}"))
    ;; Act
    (let ((frames (zettel-workspace-connect-envelope-feed
                   parser (zettel-workspace-connect-envelope-encode 0 payload))))
      ;; Assert
      (should (equal frames (list (cons 0 payload)))))))

;;;; ---- Tests: the HTTP response reader ----

(ert-deftest zettel-workspace-test-connect-reader-parses-status-and-returns-the-body ()
  "A header block and body in one chunk yield the status and the body bytes."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed
                 reader (zettel-workspace-test-connect--http 200 "{\"ok\":true}"))))
      ;; Assert
      (should (= (zettel-workspace-connect--reader-status reader) 200))
      (should (equal body "{\"ok\":true}")))))

(ert-deftest zettel-workspace-test-connect-reader-holds-the-body-until-headers-complete ()
  "A header block split across chunks yields no body until the blank line lands."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((first (zettel-workspace-connect--reader-feed reader "HTTP/1.1 200 OK\r\nContent-"))
          (second (zettel-workspace-connect--reader-feed reader "Type: application/json\r\n\r\nBODY")))
      ;; Assert
      (should (equal first ""))
      (should (= (zettel-workspace-connect--reader-status reader) 200))
      (should (equal second "BODY")))))

(ert-deftest zettel-workspace-test-connect-reader-parses-a-non-200-status ()
  "A Connect failure's HTTP status is read exactly as the success path's is."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (zettel-workspace-connect--reader-feed reader (zettel-workspace-test-connect--http 503 "{}"))
    ;; Assert
    (should (= (zettel-workspace-connect--reader-status reader) 503))))

(ert-deftest zettel-workspace-test-connect-reader-accepts-a-bare-lf-header-terminator ()
  "A header block terminated by LF LF rather than CRLF CRLF still parses."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed reader "HTTP/1.1 200 OK\nX: y\n\nBODY")))
      ;; Assert
      (should (= (zettel-workspace-connect--reader-status reader) 200))
      (should (equal body "BODY")))))

(ert-deftest zettel-workspace-test-connect-reader-passes-post-header-chunks-through ()
  "Once the header block is consumed, later chunks are body bytes verbatim."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    (zettel-workspace-connect--reader-feed reader (zettel-workspace-test-connect--http 200 ""))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed reader "\x00\x01raw")))
      ;; Assert
      (should (equal body "\x00\x01raw")))))

(ert-deftest zettel-workspace-test-connect-reader-reports-no-status-for-an-unparsable-block ()
  "A header block with no recognizable status line leaves the status unknown."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (zettel-workspace-connect--reader-feed reader "not an http answer at all\r\n\r\n")
    ;; Assert
    (should (null (zettel-workspace-connect--reader-status reader)))))

(ert-deftest zettel-workspace-test-connect-reader-completes-a-content-length-body ()
  "A `Content-Length\' body is whole the moment that many bytes have arrived."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed
                 reader "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}")))
      ;; Assert
      (should (equal body "{}"))
      (should (zettel-workspace-connect--reader-complete-p reader)))))

(ert-deftest zettel-workspace-test-connect-reader-holds-a-short-content-length-body-open ()
  "A `Content-Length\' body that is still arriving is not yet complete."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (zettel-workspace-connect--reader-feed
     reader "HTTP/1.1 200 OK\r\nContent-Length: 8\r\n\r\n{}")
    ;; Assert
    (should-not (zettel-workspace-connect--reader-complete-p reader))
    (should (zettel-workspace-connect--reader-truncated-p reader))))

(ert-deftest zettel-workspace-test-connect-reader-stops-at-the-declared-length ()
  "Bytes past a `Content-Length\' belong to no body and are not returned."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed
                 reader "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}trailing")))
      ;; Assert
      (should (equal body "{}")))))

(ert-deftest zettel-workspace-test-connect-reader-completes-an-empty-content-length-body ()
  "A `Content-Length: 0\' answer is whole with no body bytes at all."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed
                 reader "HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n")))
      ;; Assert
      (should (equal body ""))
      (should (zettel-workspace-connect--reader-complete-p reader)))))

(ert-deftest zettel-workspace-test-connect-reader-dechunks-a-chunked-body ()
  "A `Transfer-Encoding: chunked\' body comes back with its framing removed."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed
                 reader (concat "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                                "4\r\n{\"ok\r\n" "4\r\n\":1}\r\n" "0\r\n\r\n"))))
      ;; Assert
      (should (equal body "{\"ok\":1}"))
      (should (zettel-workspace-connect--reader-complete-p reader)))))

(ert-deftest zettel-workspace-test-connect-reader-holds-a-partial-chunk ()
  "A chunk still arriving is held back until all of it has landed."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    (zettel-workspace-connect--reader-feed
     reader "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n")
    ;; Act
    (let ((first (zettel-workspace-connect--reader-feed reader "8\r\n{\"ok"))
          (second (zettel-workspace-connect--reader-feed reader "\":1}\r\n")))
      ;; Assert
      (should (equal first ""))
      (should (equal second "{\"ok\":1}")))))

(ert-deftest zettel-workspace-test-connect-reader-ignores-a-chunk-extension ()
  "A chunk header\'s extension after `;\' is not part of its length."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    (zettel-workspace-connect--reader-feed
     reader "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n")
    ;; Act
    (let ((body (zettel-workspace-connect--reader-feed reader "2;x=y\r\n{}\r\n")))
      ;; Assert
      (should (equal body "{}")))))

(ert-deftest zettel-workspace-test-connect-reader-records-an-unreadable-chunk-header ()
  "A chunk header that is not a hexadecimal length is a breach, never a guess."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    (zettel-workspace-connect--reader-feed
     reader "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n")
    ;; Act
    (zettel-workspace-connect--reader-feed reader "zz\r\nnope\r\n")
    ;; Assert
    (should (string-match-p "unreadable chunk header"
                            (zettel-workspace-connect--reader-breach reader)))))

(ert-deftest zettel-workspace-test-connect-reader-chunked-outranks-a-content-length ()
  "A server sending both headers is chunking, per RFC 9112."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (zettel-workspace-connect--reader-feed
     reader (concat "HTTP/1.1 200 OK\r\nContent-Length: 99\r\n"
                    "Transfer-Encoding: chunked\r\n\r\n"))
    ;; Assert
    (should (eq (zettel-workspace-connect--reader-framing reader) :chunked))))

(ert-deftest zettel-workspace-test-connect-reader-close-delimited-body-is-never-truncated ()
  "A body the close delimits ends when the close does, so it is never short."
  ;; Arrange
  (let ((reader (zettel-workspace-connect--reader-create)))
    ;; Act
    (zettel-workspace-connect--reader-feed reader (zettel-workspace-test-connect--http 200 "BODY"))
    ;; Assert
    (should (eq (zettel-workspace-connect--reader-framing reader) :until-close))
    (should-not (zettel-workspace-connect--reader-truncated-p reader))))

;;;; ---- Tests: daemon.addr discovery ----

(defmacro zettel-workspace-test-connect--with-addr-file (contents &rest body)
  "Run BODY with the state dir's `daemon.addr' holding CONTENTS.
A CONTENTS of nil means the file is absent — the legal no-daemon state."
  (declare (indent 1))
  `(let ((file (zettel-workspace-connect-daemon-addr-file)))
     (make-directory (file-name-directory file) t)
     (unwind-protect
         (progn
           (if ,contents
               (with-temp-file file (insert ,contents))
             (when (file-exists-p file) (delete-file file)))
           ,@body)
       (when (file-exists-p file) (delete-file file)))))

(ert-deftest zettel-workspace-test-connect-daemon-addr-file-lives-under-the-state-dir ()
  "The address file is `daemon.addr' under Zettel's one state root."
  ;; Arrange / Act
  (let ((file (zettel-workspace-connect-daemon-addr-file)))
    ;; Assert
    (should (equal (file-name-nondirectory file) "daemon.addr"))
    (should (equal (file-name-as-directory (file-name-directory file))
                   (zettel-workspace--global-state-dir)))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-returns-the-address ()
  "A well-formed address file yields its `HOST:PORT' string."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "127.0.0.1:41234\n"
      ;; Act / Assert
      (should (equal (zettel-workspace-connect-read-daemon-addr) "127.0.0.1:41234")))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-answers-nil-when-absent ()
  "An absent address file is the legal no-daemon state, not a failure."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file nil
      ;; Act / Assert
      (should (null (zettel-workspace-connect-read-daemon-addr))))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-tolerates-no-trailing-newline ()
  "The address is trimmed, so a file written without its newline still parses."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "127.0.0.1:9"
      ;; Act / Assert
      (should (equal (zettel-workspace-connect-read-daemon-addr) "127.0.0.1:9")))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-signals-on-malformed-content ()
  "Malformed address content is a loud misconfiguration, never a silent nil."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "not-an-address\n"
      ;; Act / Assert
      (should-error (zettel-workspace-connect-read-daemon-addr)
                    :type 'zettel-workspace-connect-error))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-logs-error-on-malformed-content ()
  "The malformed-address branch reaches the ERROR rung before it signals."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "127.0.0.1\n"
      ;; Act
      (ignore-errors (zettel-workspace-connect-read-daemon-addr))
      ;; Assert
      (should (zettel-workspace-test-connect--logs-matching
               'error "elisp\\.connect\\.daemon-addr-malformed")))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-takes-the-first-line-past-a-pid-line ()
  "The address is the first line; a `pid=<n>' line after it is not the address."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "127.0.0.1:41234\npid=4242\n"
      ;; Act / Assert
      (should (equal (zettel-workspace-connect-read-daemon-addr) "127.0.0.1:41234")))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-pid-parses-the-pid-line ()
  "A `pid=<n>' second line yields the advertised pid as an integer."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "127.0.0.1:41234\npid=4242\n"
      ;; Act / Assert
      (should (equal (zettel-workspace-connect-read-daemon-addr-pid) 4242)))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-pid-answers-nil-for-a-legacy-file ()
  "A legacy bare-address file names no pid and reads as pid-unknown."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file "127.0.0.1:41234\n"
      ;; Act / Assert
      (should (null (zettel-workspace-connect-read-daemon-addr-pid))))))

(ert-deftest zettel-workspace-test-connect-read-daemon-addr-pid-answers-nil-when-absent ()
  "An absent address file advertises no pid, never an error."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-addr-file nil
      ;; Act / Assert
      (should (null (zettel-workspace-connect-read-daemon-addr-pid))))))

;;;; ---- Tests: address splitting ----

(ert-deftest zettel-workspace-test-connect-split-address-separates-host-and-port ()
  "A `HOST:PORT' string splits into the host and the port integer."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace-connect--split-address "127.0.0.1:41234")
                 (cons "127.0.0.1" 41234))))

(ert-deftest zettel-workspace-test-connect-split-address-unwraps-an-ipv6-literal ()
  "A bracketed IPv6 literal loses its brackets, which is what the socket wants."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace-connect--split-address "[::1]:9")
                 (cons "::1" 9))))

(ert-deftest zettel-workspace-test-connect-split-address-signals-on-a-portless-address ()
  "An address with no port signals rather than dialing something else."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    ;; Act / Assert
    (should-error (zettel-workspace-connect--split-address "127.0.0.1")
                  :type 'zettel-workspace-connect-error)))

;;;; ---- Tests: request composition ----

(ert-deftest zettel-workspace-test-connect-request-targets-the-connect-method-path ()
  "The request line targets the service path plus the bare method name."
  ;; Arrange / Act
  (let ((request (zettel-workspace-connect--request-bytes
                  "127.0.0.1:41234" "RegisterWorkspace" "application/json" "{}")))
    ;; Assert
    (should (string-prefix-p
             "POST /zettel.v1.Zettel/RegisterWorkspace HTTP/1.1\r\n" request))))

(ert-deftest zettel-workspace-test-connect-request-names-the-daemon-as-its-host ()
  "The `Host' header is the address dialed, as HTTP/1.1 requires."
  ;; Arrange / Act
  (let ((request (zettel-workspace-connect--request-bytes
                  "127.0.0.1:41234" "DaemonHealth" "application/json" "{}")))
    ;; Assert
    (should (string-match-p "\r\nHost: 127\\.0\\.0\\.1:41234\r\n" request))))

(ert-deftest zettel-workspace-test-connect-request-sends-the-connect-protocol-version ()
  "Every Connect request carries `Connect-Protocol-Version: 1'."
  ;; Arrange / Act
  (let ((request (zettel-workspace-connect--request-bytes
                  "127.0.0.1:1" "DaemonHealth" "application/json" "{}")))
    ;; Assert
    (should (string-match-p "\r\nConnect-Protocol-Version: 1\r\n" request))))

(ert-deftest zettel-workspace-test-connect-request-carries-the-requested-content-type ()
  "The content type is the caller's, so unary and streaming differ only there."
  ;; Arrange / Act
  (let ((unary (zettel-workspace-connect--request-bytes
                "127.0.0.1:1" "DaemonHealth" "application/json" "{}"))
        (stream (zettel-workspace-connect--request-bytes
                 "127.0.0.1:1" "WatchDaemon" "application/connect+json" "{}")))
    ;; Assert
    (should (string-match-p "\r\nContent-Type: application/json\r\n" unary))
    (should (string-match-p "\r\nContent-Type: application/connect\\+json\r\n" stream))))

(ert-deftest zettel-workspace-test-connect-request-asks-the-daemon-to-close ()
  "`Connection: close' is asked for, so every answer ends in an end-of-file."
  ;; Arrange / Act
  (let ((request (zettel-workspace-connect--request-bytes
                  "127.0.0.1:1" "DaemonHealth" "application/json" "{}")))
    ;; Assert
    (should (string-match-p "\r\nConnection: close\r\n" request))))

(ert-deftest zettel-workspace-test-connect-request-body-follows-the-blank-line ()
  "The body rides the request verbatim, after the header block\'s blank line."
  ;; Arrange / Act
  (let* ((request (zettel-workspace-connect--request-bytes
                   "127.0.0.1:1" "SubmitPrompt" "application/json" "{\"a\":1}"))
         (split (string-search "\r\n\r\n" request)))
    ;; Assert
    (should (equal (substring request (+ split 4)) "{\"a\":1}"))))

(ert-deftest zettel-workspace-test-connect-request-content-length-counts-bytes ()
  "`Content-Length' counts the body\'s BYTES, never its characters."
  ;; Arrange
  (let ((body (encode-coding-string "{\"n\":\"é\"}" 'utf-8 t)))
    ;; Act
    (let ((request (zettel-workspace-connect--request-bytes
                    "127.0.0.1:1" "SubmitPrompt" "application/json" body)))
      ;; Assert
      (should (string-match "\r\nContent-Length: \\([0-9]+\\)\r\n" request))
      (should (= (string-to-number (match-string 1 request)) (length body))))))


(ert-deftest zettel-workspace-test-connect-request-carries-a-given-request-id ()
  "A given request id rides in `X-Zettel-Request-Id'."
  ;; Arrange / Act
  (let ((request (zettel-workspace-connect--request-bytes
                  "127.0.0.1:1" "AdoptHostWorkspace" "application/json" "{}" "emacs-7-3")))
    ;; Assert
    (should (string-match-p "\r\nX-Zettel-Request-Id: emacs-7-3\r\n" request))))

(ert-deftest zettel-workspace-test-connect-request-without-a-request-id-sends-no-header ()
  "No request id sends no `X-Zettel-Request-Id' header at all."
  ;; Arrange / Act
  (let ((request (zettel-workspace-connect--request-bytes
                  "127.0.0.1:1" "WatchDaemon" "application/connect+json" "{}")))
    ;; Assert
    (should-not (string-match-p "X-Zettel-Request-Id" request))))

(ert-deftest zettel-workspace-test-connect-mint-request-id-names-the-process-and-counts ()
  "Each minted id names this Emacs and differs from the one before it."
  ;; Arrange
  (let ((zettel-workspace-connect--request-count 41))
    ;; Act
    (let ((first (zettel-workspace-connect--mint-request-id))
          (second (zettel-workspace-connect--mint-request-id)))
      ;; Assert
      (should (equal first (format "emacs-%d-42" (emacs-pid))))
      (should (equal second (format "emacs-%d-43" (emacs-pid)))))))


;;;; ---- Tests: connection lifecycle ----

(ert-deftest zettel-workspace-test-connect-open-records-the-address ()
  "Opening a connection records the address it will dial."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (let ((conn (zettel-workspace-test-connect--conn)))
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address conn) "127.0.0.1:41234"))
      (should (zettel-workspace-connect-connection-alive-p conn)))))

(ert-deftest zettel-workspace-test-connect-open-signals-on-a-malformed-address ()
  "An address that is not `HOST:PORT' is refused before anything is spawned."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    ;; Act / Assert
    (should-error (zettel-workspace-connect-open "localhost") :type 'zettel-workspace-connect-error)))

(ert-deftest zettel-workspace-test-connect-unary-on-a-closed-connection-signals ()
  "A call on a closed connection fails immediately rather than dialing."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-connect-close conn)
      ;; Act / Assert
      (should-error (zettel-workspace-connect-unary conn "DaemonHealth" "{}")
                    :type 'zettel-workspace-connect-error)
      (should (null zettel-workspace-test-connect--spawned)))))

;;;; ---- Tests: unary ----

(ert-deftest zettel-workspace-test-connect-unary-parses-a-200-body ()
  "HTTP 200 hands the parsed protojson alist to ON-RESPONSE."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (answer :none))
      (zettel-workspace-connect-unary conn "RegisterWorkspace" "{\"dir\":\"/w\"}"
                                :on-response (lambda (alist) (setq answer alist))
                                :on-failure (lambda (d) (setq answer (list :failed d))))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record (zettel-workspace-test-connect--http 200 "{\"success\":{\"workspace\":{\"id\":\"w1\"}}}"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (equal answer '((success . ((workspace . ((id . "w1")))))))))))

(defun zettel-workspace-test-connect--answer-with-a-signalling-handler ()
  "Answer a unary exchange whose ON-RESPONSE signals; return what ON-FAILURE got."
  (let ((conn (zettel-workspace-test-connect--conn))
        (failure :none))
    (zettel-workspace-connect-unary conn "SelectWorkspace" "{}"
                              :on-response (lambda (_alist) (error "no tab to land on"))
                              :on-failure (lambda (d) (setq failure d)))
    (let ((record (zettel-workspace-test-connect--last-spawn)))
      (zettel-workspace-test-connect--feed
       record (zettel-workspace-test-connect--http 200 "{\"success\":{}}"))
      (zettel-workspace-test-connect--exit record))
    failure))

(ert-deftest zettel-workspace-test-connect-unary-contains-an-on-response-exception ()
  "An ON-RESPONSE that signals does not escape the exchange and runs no ON-FAILURE."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (let ((failure (zettel-workspace-test-connect--answer-with-a-signalling-handler)))
      ;; Assert
      (should (eq failure :none)))))

(ert-deftest zettel-workspace-test-connect-unary-logs-an-on-response-exception ()
  "A contained ON-RESPONSE exception is recorded at ERROR with its method and
error."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (zettel-workspace-test-connect--answer-with-a-signalling-handler)
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching
             'error "elisp\\.connect\\.response-handler-error method=\"SelectWorkspace\" error=(error \"no tab to land on\")"))))

(defun zettel-workspace-test-connect--timed-keys (open)
  "Answer the stall-culprit keys timed while OPEN dials an exchange that is
answered and ended.
OPEN is called with a connection and opens one exchange on it."
  (let ((zettel-workspace-stall-culprit--current nil)
        (zettel-workspace-stall-culprit--window nil)
        (zettel-workspace-stall-culprit--allocations nil))
    (funcall open (zettel-workspace-test-connect--conn))
    (let ((record (zettel-workspace-test-connect--last-spawn)))
      (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 "{}"))
      (zettel-workspace-test-connect--exit record))
    (sort (mapcar #'car zettel-workspace-stall-culprit--window)
          (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))))

(ert-deftest zettel-workspace-test-connect-unary-handlers-are-timed-under-their-method ()
  "A unary exchange's filter and sentinel are stall-culprit units named by its rpc."
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (let ((keys (zettel-workspace-test-connect--timed-keys
                 (lambda (conn) (zettel-workspace-connect-unary conn "RegisterWorkspace" "{}"
                                                          :on-response #'ignore :on-failure #'ignore)))))
      ;; Assert
      (should (equal keys '((process-filter . "RegisterWorkspace")
                            (process-sentinel . "RegisterWorkspace")))))))

(ert-deftest zettel-workspace-test-connect-stream-handlers-are-timed-under-their-method ()
  "A stream's filter and sentinel are stall-culprit units named by its rpc."
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (let ((keys (zettel-workspace-test-connect--timed-keys
                 (lambda (conn) (zettel-workspace-connect-stream conn "WatchHostWorkspace" "{}" #'ignore #'ignore)))))
      ;; Assert
      (should (equal keys '((process-filter . "WatchHostWorkspace")
                            (process-sentinel . "WatchHostWorkspace")))))))

(ert-deftest zettel-workspace-test-connect-unary-reports-a-connect-error-body ()
  "A non-200 answer's Connect error `code' and `message' reach ON-FAILURE."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "SelectWorkspace" "{}"
                                :on-response (lambda (_a) (setq failure :unexpected-success))
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record (zettel-workspace-test-connect--http
                 404 "{\"code\":\"not_found\",\"message\":\"no such workspace\"}"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (eq (plist-get failure :kind) :http))
      (should (equal (plist-get failure :code) "not_found"))
      (should (equal (plist-get failure :message) "no such workspace"))
      (should (= (plist-get failure :status) 404)))))

(ert-deftest zettel-workspace-test-connect-unary-reports-a-non-json-error-body ()
  "A non-200 whose body is not a Connect error still fails loudly with its status."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 502 "bad gateway"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (eq (plist-get failure :kind) :http))
      (should (= (plist-get failure :status) 502))
      (should (string-match-p "bad gateway" (plist-get failure :message))))))

(ert-deftest zettel-workspace-test-connect-unary-reports-an-unparsable-200-body ()
  "A 200 whose body is not JSON is a malformed answer, never a silent success."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-response (lambda (_a) (setq failure :unexpected-success))
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 "not json"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (eq (plist-get failure :kind) :malformed)))))

(ert-deftest zettel-workspace-test-connect-unary-reports-a-transport-failure ()
  "A close with no HTTP status at all is a transport failure."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should (eq (plist-get failure :kind) :transport))
      (should (string-match-p "no HTTP response" (plist-get failure :message))))))

(ert-deftest zettel-workspace-test-connect-unary-timeout-states-nothing-arrived ()
  "A timeout with no answer bytes states no status and nothing received."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "AdoptHostWorkspace" "{}")
        ;; Act
        (zettel-workspace-test-connect--run-out)
        ;; Assert
        (should (zettel-workspace-test-connect--logs-matching
                 'warn "unary-timeout method=\"AdoptHostWorkspace\" .* status=nil received=0"))))))

(ert-deftest zettel-workspace-test-connect-unary-timeout-names-the-request-id-it-sent ()
  "A timeout names the request id the call sent, so the daemon's record of
the same call can be found."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn))
            (zettel-workspace-connect--request-count 8))
        (zettel-workspace-connect-unary conn "AdoptHostWorkspace" "{}")
        (let ((id (format "emacs-%d-9" (emacs-pid))))
          ;; Act
          (zettel-workspace-test-connect--run-out)
          ;; Assert
          (should (string-match-p (concat "\r\nX-Zettel-Request-Id: " id "\r\n")
                                  (plist-get (zettel-workspace-test-connect--last-spawn) :request)))
          (should (zettel-workspace-test-connect--logs-matching
                   'warn (concat "unary-timeout .* request-id=\"" id "\""))))))))

(ert-deftest zettel-workspace-test-connect-unary-failure-names-the-request-id-it-sent ()
  "A failed call names the request id the call sent."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (zettel-workspace-connect--request-count 20))
      (zettel-workspace-connect-unary conn "AdoptHostWorkspace" "{}" :on-failure #'ignore)
      ;; Act
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should (zettel-workspace-test-connect--logs-matching
               'warn (format "unary-failure .* request-id=\"emacs-%d-21\"" (emacs-pid)))))))

(ert-deftest zettel-workspace-test-connect-unary-timeout-states-a-partial-answer ()
  "A timeout after the status line states the status and the body bytes."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "AdoptHostWorkspace" "{}")
        (zettel-workspace-test-connect--feed
         (zettel-workspace-test-connect--last-spawn)
         "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 10\r\n\r\n{\"a\"")
        ;; Act
        (zettel-workspace-test-connect--run-out)
        ;; Assert
        (should (zettel-workspace-test-connect--logs-matching
                 'warn "unary-timeout method=\"AdoptHostWorkspace\" .* status=200 received=4"))))))

(ert-deftest zettel-workspace-test-connect-unary-timeout-fails-the-call-as-timed-out ()
  "A bound that runs out fails the call once, as `:timeout', naming the bound."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn))
            (failures nil))
        (zettel-workspace-connect-unary conn "ListMergedWorkspaces" "{}"
                                  :on-failure (lambda (d) (push d failures)))
        ;; Act
        (zettel-workspace-test-connect--run-out)
        (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn))
        ;; Assert
        (should (= (length failures) 1))
        (should (eq (plist-get (car failures) :kind) :timeout))
        (should (equal (plist-get (car failures) :message)
                       "ListMergedWorkspaces timed out after 10s"))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-arms-in-steps-of-at-most-one-step ()
  "The default bound is armed as turns of
`zettel-workspace-connect-unary-timeout-step'."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}")
        ;; Act
        (let ((delays (zettel-workspace-test-connect--run-out)))
          ;; Assert
          (should (equal delays (make-list 10 zettel-workspace-connect-unary-timeout-step)))
          (should (= (apply #'+ delays) zettel-workspace-connect-unary-timeout-seconds)))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-shorter-than-a-step-arms-once ()
  "A bound shorter than one step is armed once, for the whole bound."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}" :timeout 0.3)
        ;; Act
        (let ((delays (zettel-workspace-test-connect--run-out)))
          ;; Assert
          (should (equal delays '(0.3)))
          (should (zettel-workspace-test-connect--logs-matching 'warn "unary-timeout method=\"DaemonHealth\"")))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-ends-in-a-fractional-step ()
  "A bound that is not a whole number of steps ends in the step left over."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}" :timeout 2.5)
        ;; Act
        (let ((delays (zettel-workspace-test-connect--run-out)))
          ;; Assert
          (should (equal delays '(1.0 1.0 0.5))))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-does-not-count-time-the-loop-could-not-run ()
  "A turn that runs late (a host sleep) counts only its own wait toward the bound.
2026-11-28: a ListMergedWorkspaces call was timed out the instant the host
woke from a 585s sleep, though the editor had waited on it for less than
its bound."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "ListMergedWorkspaces" "{}")
        ;; Act
        (zettel-workspace-test-connect--fire 585.0)
        ;; Assert
        (should-not (zettel-workspace-test-connect--logs-matching 'warn "unary-timeout"))
        (should (process-live-p (plist-get (zettel-workspace-test-connect--last-spawn) :process)))
        (should (equal (mapcar #'car zettel-workspace-test-connect--timers)
                       (list zettel-workspace-connect-unary-timeout-step)))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-times-out-after-its-turns-however-late ()
  "A bound whose every turn ran late still runs out after its turns, never hangs."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "ListMergedWorkspaces" "{}")
        ;; Act
        (let ((delays (zettel-workspace-test-connect--run-out 30.0)))
          ;; Assert
          (should (= (length delays) 10))
          (should (zettel-workspace-test-connect--logs-matching 'warn "unary-timeout method=\"ListMergedWorkspaces\"")))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-reads-an-answer-that-already-arrived ()
  "The last turn reads the socket before it decides, so an answer that
arrived while the loop was held is answered, never timed out.
2026-11-28: a ReportPageState call was timed out by a timer that ran
ahead of the socket's read after a 9s stall of the loop."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn))
            (response :unset)
            (failure nil)
            (drained nil))
        (zettel-workspace-connect-unary conn "ReportPageState" "{}" :timeout 0.3
                                  :on-response (lambda (a) (setq response a))
                                  :on-failure (lambda (d) (setq failure d)))
        (cl-letf (((symbol-function 'zettel-workspace-connect--drain)
                   (lambda (process)
                     (setq drained process)
                     (let ((record (zettel-workspace-test-connect--last-spawn)))
                       (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 "{\"success\":{}}"))
                       (zettel-workspace-test-connect--exit record)))))
          ;; Act
          (zettel-workspace-test-connect--run-out 9.0))
        ;; Assert
        (should (eq drained (plist-get (zettel-workspace-test-connect--last-spawn) :process)))
        (should (equal response '((success . nil))))
        (should-not failure)
        (should-not (zettel-workspace-test-connect--logs-matching 'warn "unary-timeout"))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-reads-the-socket-only-at-its-last-turn ()
  "Turns before the last leave the socket to the loop and read nothing themselves."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn))
            (drains 0))
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}" :timeout 2.0)
        (cl-letf (((symbol-function 'zettel-workspace-connect--drain)
                   (lambda (_process) (setq drains (1+ drains)))))
          ;; Act
          (zettel-workspace-test-connect--run-out))
        ;; Assert
        (should (= drains 1))))))

(ert-deftest zettel-workspace-test-connect-unary-bound-stops-once-the-call-settles ()
  "A call answered mid-bound arms no further turn and never times out."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}" :on-response #'ignore)
        (zettel-workspace-test-connect--fire)
        (let ((record (zettel-workspace-test-connect--last-spawn)))
          (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 "{}"))
          (zettel-workspace-test-connect--exit record))
        ;; Act
        (let ((delays (zettel-workspace-test-connect--run-out)))
          ;; Assert: the one turn armed before the answer runs and arms none.
          (should (equal delays (list zettel-workspace-connect-unary-timeout-step)))
          (should-not (zettel-workspace-test-connect--logs-matching 'warn "unary-timeout")))))))

(ert-deftest zettel-workspace-test-connect-unary-untimed-arms-no-timer ()
  "A `:none' timeout arms no timer: the call waits for its answer."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (timers 0))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (setq timers (1+ timers)) nil)))
        ;; Act
        (zettel-workspace-connect-unary conn "RestartWorkspace" "{}" :timeout :none))
      ;; Assert
      (should (= timers 0)))))

(ert-deftest zettel-workspace-test-connect-unary-default-arms-its-timer ()
  "With no timeout given, the call arms the default bound's first turn."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn)))
        ;; Act
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}")
        ;; Assert
        (should (equal (mapcar #'car zettel-workspace-test-connect--timers)
                       (list (min zettel-workspace-connect-unary-timeout-step
                                  zettel-workspace-connect-unary-timeout-seconds))))))))

(ert-deftest zettel-workspace-test-connect-unary-untimed-still-fails-on-a-drop ()
  "An untimed call whose connection drops fails as a transport failure."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "RestartWorkspace" "{}" :timeout :none
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should (eq (plist-get failure :kind) :transport)))))

(ert-deftest zettel-workspace-test-connect-unary-names-a-refused-connection ()
  "A connection that never landed fails naming the socket\'s own reason.
`curl' put `Failed to connect\' on its stderr; the sentinel event carries
the same fact now, and it must reach the caller rather than being
flattened into a generic silence."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act — no bytes ever arrive; the connect itself failed
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn)
                                     "failed with code 61\n")
      ;; Assert
      (should (eq (plist-get failure :kind) :transport))
      (should (string-match-p "failed with code 61" (plist-get failure :message))))))

(defun zettel-workspace-test-connect--refuse-dial (record)
  "Deliver RECORD's death as a dial the kernel refused: no process ever stood."
  (let ((process (plist-get record :process)))
    (when (process-live-p process) (delete-process process))
    (funcall (plist-get record :sentinel)
             nil "make client process failed: Connection refused")))

(ert-deftest zettel-workspace-test-connect-unary-refused-dial-is-unreached ()
  "A dial the kernel refused says no daemon listens there."
  (zettel-workspace-test-connect--with-transport
    ;; Arrange
    (let ((failure nil))
      (zettel-workspace-connect-unary (zettel-workspace-test-connect--conn) "DaemonHealth" "{}"
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (zettel-workspace-test-connect--refuse-dial (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should (zettel-workspace-connect-failure-unreached-p failure))
      (should (eq (plist-get failure :kind) :transport)))))

(ert-deftest zettel-workspace-test-connect-unary-dropped-socket-is-not-unreached ()
  "A socket that connected and then ended unanswered reached a daemon."
  (zettel-workspace-test-connect--with-transport
    ;; Arrange
    (let ((failure nil))
      (zettel-workspace-connect-unary (zettel-workspace-test-connect--conn) "DaemonHealth" "{}"
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should-not (zettel-workspace-connect-failure-unreached-p failure))
      (should-not (plist-member failure :unreached)))))

(ert-deftest zettel-workspace-test-connect-stream-refused-dial-is-unreached ()
  "A stream whose dial the kernel refused closes as unreached."
  (zettel-workspace-test-connect--with-transport
    ;; Arrange
    (let ((outcome nil))
      (zettel-workspace-connect-stream (zettel-workspace-test-connect--conn) "WatchDaemon" "{}"
                                 #'ignore (lambda (o) (setq outcome o)))
      ;; Act
      (zettel-workspace-test-connect--refuse-dial (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should (eq (car outcome) :error))
      (should (zettel-workspace-connect-failure-unreached-p (cadr outcome))))))

(ert-deftest zettel-workspace-test-connect-unary-reports-a-drop-mid-body ()
  "A peer that hangs up inside a declared body fails as a DROP, not as JSON.
Parsing what arrived would turn a severed connection into an unrelated
complaint about the payload, and a truncation that happened to parse into
a silent partial answer."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-response (lambda (_a) (setq failure :unexpected-success))
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record (concat "HTTP/1.1 200 OK\r\nContent-Length: 40\r\n\r\n{\"success\":"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (eq (plist-get failure :kind) :transport))
      (should (string-match-p "dropped before the body completed"
                              (plist-get failure :message))))))

(ert-deftest zettel-workspace-test-connect-unary-parses-a-body-arriving-in-chunks ()
  "A 200 whose body is spread over several reads is reassembled before parsing."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (answer :none))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-response (lambda (alist) (setq answer alist))
                                :on-failure (lambda (d) (setq answer (list :failed d))))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed record "HTTP/1.1 200 OK\r\nContent-Length: 19\r\n\r\n")
        (zettel-workspace-test-connect--feed record "{\"success\":")
        (zettel-workspace-test-connect--feed record "{\"n\":1}}")
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (equal answer '((success . ((n . 1)))))))))

(ert-deftest zettel-workspace-test-connect-unary-answers-a-whole-framed-body-without-a-close ()
  "A `Content-Length\' body is answered the moment it is whole.
Waiting on the peer\'s close for a body the framing already declared
complete would put a round trip of latency on every editor command."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (answer :none))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-response (lambda (alist) (setq answer alist)))
      ;; Act — no `--exit'; only the bytes
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}")
        ;; Assert — the socket is gone, and only the sentinel is still owed
        (should-not (process-live-p (plist-get record :process)))
        (zettel-workspace-test-connect--exit record)
        (should (equal answer nil))))))

(ert-deftest zettel-workspace-test-connect-unary-reports-an-unreadable-chunk-header ()
  "A chunked answer whose framing will not parse fails loudly as transport.
Decoding past it would invent a body out of the framing bytes."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (failure nil))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-response (lambda (_a) (setq failure :unexpected-success))
                                :on-failure (lambda (d) (setq failure d)))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record (concat "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                        "zz\r\nnope\r\n"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (eq (plist-get failure :kind) :transport))
      (should (string-match-p "unreadable chunk header" (plist-get failure :message))))))

(ert-deftest zettel-workspace-test-connect-unary-answers-exactly-once ()
  "A second sentinel run after settling does not re-answer the caller."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn))
          (answers 0))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}"
                                :on-response (lambda (_a) (cl-incf answers))
                                :on-failure (lambda (_d) (cl-incf answers)))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 "{}"))
        (zettel-workspace-test-connect--exit record)
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (= answers 1)))))

(ert-deftest zettel-workspace-test-connect-unary-sends-the-json-as-its-request-body ()
  "The caller\'s JSON is what goes on the wire, byte for byte."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn)))
      ;; Act
      (zettel-workspace-connect-unary conn "RegisterWorkspace" "{\"dir\":\"/w\"}")
      ;; Assert
      (let* ((request (plist-get (zettel-workspace-test-connect--last-spawn) :request))
             (split (string-search "\r\n\r\n" request)))
        (should (equal (substring request (+ split 4)) "{\"dir\":\"/w\"}"))))))

(ert-deftest zettel-workspace-test-connect-unary-dials-the-connection-address ()
  "The socket is opened on the host and port the connection was opened with."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn)))
      ;; Act
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}")
      ;; Assert
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (should (equal (plist-get record :host) "127.0.0.1"))
        (should (equal (plist-get record :port) 41234))))))

(ert-deftest zettel-workspace-test-connect-unary-captures-the-request-log-workspace ()
  "A unary exchange carries its caller workspace into the socket callbacks."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (cl-letf (((symbol-function 'zettel-workspace--capture-log-scope)
               (lambda (_scope) "request-ws")))
      (let ((conn (zettel-workspace-test-connect--conn)))
        ;; Act
        (zettel-workspace-connect-unary conn "DaemonHealth" "{}")
        ;; Assert
        (should (equal (plist-get (zettel-workspace-test-connect--last-spawn)
                                  :log-scope)
                       "request-ws"))))))

(ert-deftest zettel-workspace-test-connect-unary-leaves-no-socket-behind ()
  "The exchange\'s socket does not outlive the call that opened it."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-connect-unary conn "DaemonHealth" "{}")
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        ;; Act
        (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 "{}"))
        (zettel-workspace-test-connect--exit record)
        ;; Assert
        (should-not (process-live-p (plist-get record :process)))))))

(ert-deftest zettel-workspace-test-connect-unary-sync-returns-the-parsed-response ()
  "The blocking form answers the parsed alist of a 200."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--script
           (zettel-workspace-test-connect--http 200 "{\"success\":{}}"))
          (conn (zettel-workspace-test-connect--conn)))
      ;; Act
      (let ((response (zettel-workspace-connect-unary-sync conn "DaemonHealth" "{}")))
        ;; Assert
        (should (equal response '((success . nil))))))))

(ert-deftest zettel-workspace-test-connect-unary-sync-signals-the-failure-detail ()
  "The blocking form raises the failure plist rather than returning it."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--script
           (zettel-workspace-test-connect--http 503 "{\"code\":\"unavailable\",\"message\":\"down\"}"))
          (conn (zettel-workspace-test-connect--conn)))
      ;; Act
      (let ((data (should-error (zettel-workspace-connect-unary-sync conn "DaemonHealth" "{}")
                                :type 'zettel-workspace-connect-error)))
        ;; Assert
        (should (equal (plist-get (cadr data) :code) "unavailable"))))))

(ert-deftest zettel-workspace-test-connect-unary-sync-backstop-counts-each-turn-at-most-one-step ()
  "The sync wait's backstop counts a late turn as one step, so a host sleep
across the wait leaves the call's own bound to decide it."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (zettel-workspace-test-connect--with-bound-timers
      (let ((conn (zettel-workspace-test-connect--conn))
            (turns 0))
        (cl-letf (((symbol-function 'accept-process-output)
                   (lambda (&rest _)
                     (setq turns (1+ turns)
                           zettel-workspace-test--clock (+ zettel-workspace-test--clock 1000.0))
                     nil)))
          ;; Act
          (should-error (zettel-workspace-connect-unary-sync conn "DaemonHealth" "{}" 0.2)
                        :type 'zettel-workspace-connect-error))
        ;; Assert: a backstop of 2 x 0.2 + 1 = 1.4s is two turns of one step.
        (should (= turns 2))
        (should (zettel-workspace-test-connect--logs-matching 'error "unary-sync-abandoned method=\"DaemonHealth\""))))))

;;;; ---- Tests: streaming ----

(defun zettel-workspace-test-connect--open-stream (conn pushes closes)
  "Open a test stream on CONN recording pushes into PUSHES and closes into CLOSES.
PUSHES and CLOSES are symbols of special variables the callbacks push onto."
  (zettel-workspace-connect-stream
   conn "WatchDaemon" "{}"
   (lambda (alist) (push alist (symbol-value pushes)))
   (lambda (outcome) (push outcome (symbol-value closes)))))

(defvar zettel-workspace-test-connect--pushes nil "Pushes captured by a stream test.")
(defvar zettel-workspace-test-connect--closes nil "Close outcomes captured by a stream test.")

(defmacro zettel-workspace-test-connect--with-stream (&rest body)
  "Run BODY with CONN, STREAM and RECORD bound to a freshly opened test stream.
The stream's headers are already consumed with a 200, so BODY starts where
frames begin."
  (declare (indent 0))
  `(zettel-workspace-test-connect--with-transport
     (let* ((zettel-workspace-test-connect--pushes nil)
            (zettel-workspace-test-connect--closes nil)
            (conn (zettel-workspace-test-connect--conn))
            (stream (zettel-workspace-test-connect--open-stream
                     conn 'zettel-workspace-test-connect--pushes 'zettel-workspace-test-connect--closes))
            (record (zettel-workspace-test-connect--last-spawn)))
       (ignore stream)
       (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 ""))
       ,@body)))

(ert-deftest zettel-workspace-test-connect-stream-request-body-is-one-envelope ()
  "A streaming request body is exactly one message envelope."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-connect-stream conn "WatchDaemon" "{}" #'ignore #'ignore)
      ;; Act
      (let* ((request (plist-get (zettel-workspace-test-connect--last-spawn) :request))
             (staged (substring request (+ (string-search "\r\n\r\n" request) 4))))
        ;; Assert
        (should (equal (append (substring staged 0 5) nil) '(0 0 0 0 2)))
        (should (equal (substring staged 5) "{}"))))))

(ert-deftest zettel-workspace-test-connect-stream-delivers-each-push ()
  "Every message frame reaches ON-PUSH parsed, in arrival order."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed
     record (concat (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")
                    (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}")))
    ;; Assert
    (should (equal (nreverse zettel-workspace-test-connect--pushes)
                   '(((n . 1)) ((n . 2)))))))

(ert-deftest zettel-workspace-test-connect-stream-clean-end-frame-closes-as-ended ()
  "A terminal envelope carrying `{}' closes the stream as `(:ended)'."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (equal zettel-workspace-test-connect--closes '((:ended))))))

(ert-deftest zettel-workspace-test-connect-stream-error-end-frame-closes-as-error ()
  "A terminal envelope carrying an error closes the stream as `(:error DETAIL)'."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed
     record (zettel-workspace-connect-envelope-encode
             #x02 "{\"error\":{\"code\":\"internal\",\"message\":\"boom\"}}"))
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (let ((outcome (car zettel-workspace-test-connect--closes)))
      (should (eq (car outcome) :error))
      (should (equal (plist-get (cadr outcome) :code) "internal"))
      (should (equal (plist-get (cadr outcome) :message) "boom")))))

(ert-deftest zettel-workspace-test-connect-stream-death-without-an-end-frame-is-an-error ()
  "A producer that closes without a terminal envelope is a transport failure."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (let ((outcome (car zettel-workspace-test-connect--closes)))
      (should (eq (car outcome) :error))
      (should (eq (plist-get (cadr outcome) :kind) :no-end-frame)))))

(ert-deftest zettel-workspace-test-connect-stream-death-without-an-end-frame-logs-error ()
  "The missing-end-frame branch reaches the ERROR rung."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect\\.stream-error"))))

(defun zettel-workspace-test-connect--refuse (record arm)
  "Close RECORD's stream as a daemon's refused open naming ARM."
  (zettel-workspace-test-connect--feed
   record (zettel-workspace-connect-envelope-encode
           #x02 (format "{\"error\":{\"code\":\"failed_precondition\",\"message\":\"WatchHostWorkspace closed the stream: %s: workspace is elsewhere\"}}" arm)))
  (zettel-workspace-test-connect--exit record))

(ert-deftest zettel-workspace-test-connect-stream-refused-transferring-away-logs-no-error ()
  "A `transferring_away' refusal is a handover, recorded at INFO, never ERROR."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--refuse record "transferring_away")
    ;; Assert
    (should (null (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect")))
    (should (zettel-workspace-test-connect--logs-matching 'info "elisp\\.connect\\.stream-refused-handover"))))

(ert-deftest zettel-workspace-test-connect-stream-refused-not-yet-adopted-logs-no-error ()
  "A `not_yet_adopted' refusal is a handover, recorded at INFO, never ERROR."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--refuse record "not_yet_adopted")
    ;; Assert
    (should (null (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect")))
    (should (zettel-workspace-test-connect--logs-matching 'info "elisp\\.connect\\.stream-refused-handover"))))

(ert-deftest zettel-workspace-test-connect-stream-refused-other-arm-logs-error ()
  "A refusal naming any other arm stays a stream error at ERROR."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--refuse record "closing")
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect\\.stream-error"))))

(ert-deftest zettel-workspace-test-connect-stream-refused-still-closes-as-error ()
  "The transport hands a handover refusal to ON-CLOSE as `(:error DETAIL)'."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--refuse record "transferring_away")
    ;; Assert
    (should (eq (car (car zettel-workspace-test-connect--closes)) :error))))

(ert-deftest zettel-workspace-test-connect-stream-refused-names-its-daemon ()
  "A refused stream whose end frame names a daemon in its metadata carries it
on the failure as `:address'."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed
     record (zettel-workspace-connect-envelope-encode
             #x02 (concat "{\"error\":{\"code\":\"failed_precondition\",\"message\":"
                          "\"WatchHostWorkspace closed the stream: not_yet_adopted: not yet\"},"
                          "\"metadata\":{\"Zettel-Refusal-Address\":[\"127.0.0.1:8888\"]}}")))
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (equal (zettel-workspace-connect-refusal-address (cadr (car zettel-workspace-test-connect--closes)))
                   "127.0.0.1:8888"))))

(ert-deftest zettel-workspace-test-connect-stream-refused-naming-no-daemon-has-no-address ()
  "A refused stream whose end frame carries no metadata names no daemon."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--refuse record "not_yet_adopted")
    ;; Assert
    (should (null (zettel-workspace-connect-refusal-address (cadr (car zettel-workspace-test-connect--closes)))))))

(ert-deftest zettel-workspace-test-connect-stream-refusal-address-with-two-values-is-malformed ()
  "A refusal address held twice is a producer breach: the end frame reads as
malformed, never as one of the two."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed
     record (zettel-workspace-connect-envelope-encode
             #x02 (concat "{\"error\":{\"code\":\"failed_precondition\",\"message\":\"m\"},"
                          "\"metadata\":{\"Zettel-Refusal-Address\":[\"a:1\",\"b:2\"]}}")))
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (eq (plist-get (cadr (car zettel-workspace-test-connect--closes)) :kind) :malformed))))

(ert-deftest zettel-workspace-test-connect-refused-arm ()
  "The arm is read off a refused open's message, and nothing else names one."
  ;; Arrange
  (let ((cases '(("WatchHostWorkspace closed the stream: transferring_away: handed on" . "transferring_away")
                 ("WatchHostWorkspace closed the stream: not_yet_adopted: not yet" . "not_yet_adopted")
                 ("boom" . nil))))
    (dolist (case cases)
      ;; Act
      (let ((got (zettel-workspace-connect-refused-arm (list :message (car case)))))
        ;; Assert
        (should (equal got (cdr case)))))))

(ert-deftest zettel-workspace-test-connect-refused-arm-without-a-message ()
  "A detail with no message names no arm."
  ;; Arrange / Act / Assert
  (should (null (zettel-workspace-connect-refused-arm (list :kind :no-end-frame)))))

(ert-deftest zettel-workspace-test-connect-stream-cancel-closes-as-cancelled ()
  "A client cancel is `(:cancelled)' — the graceful close, never a failure."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-connect-stream-cancel stream)
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (equal zettel-workspace-test-connect--closes '((:cancelled))))))

(ert-deftest zettel-workspace-test-connect-stream-cancel-logs-no-error ()
  "Cancelling records no ERROR: a client-side close is not a failure."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-connect-stream-cancel stream)
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (null (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect")))))

(ert-deftest zettel-workspace-test-connect-stream-closes-exactly-once ()
  "An end frame followed by the process exit runs ON-CLOSE a single time."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
    (zettel-workspace-test-connect--exit record)
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (= (length zettel-workspace-test-connect--closes) 1))))

(ert-deftest zettel-workspace-test-connect-stream-end-frame-closes-before-the-exit ()
  "ON-CLOSE runs from the END FRAME, not from the process exit.
The producer has already said how the stream ended; making a consumer
wait on a socket teardown for that fact is what left a real stream hanging."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
    ;; Assert — no `--exit' has run yet
    (should (equal zettel-workspace-test-connect--closes '((:ended))))))

(ert-deftest zettel-workspace-test-connect-stream-end-frame-kills-the-process ()
  "The end frame is followed by closing the socket: nothing is left open."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
    ;; Assert
    (should-not (process-live-p (plist-get record :process)))))

(ert-deftest zettel-workspace-test-connect-stream-error-end-frame-closes-before-the-exit ()
  "An end frame CARRYING an error closes on the frame too, not on the exit."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed
     record (zettel-workspace-connect-envelope-encode
             #x02 "{\"error\":{\"code\":\"unavailable\",\"message\":\"going away\"}}"))
    ;; Assert
    (should (eq (car (car zettel-workspace-test-connect--closes)) :error))))

(ert-deftest zettel-workspace-test-connect-stream-frame-after-the-end-is-not-delivered ()
  "The end frame is the end: a later message frame is never a push."
  ;; Arrange
  (zettel-workspace-test-connect--with-stream
    ;; Act
    (zettel-workspace-test-connect--feed
     record (concat (zettel-workspace-connect-envelope-encode #x02 "{}")
                    (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
    ;; Assert
    (should (null zettel-workspace-test-connect--pushes))))

(ert-deftest zettel-workspace-test-connect-stream-frame-after-the-end-is-logged ()
  "A producer contradicting its own end frame is named at WARNING."
  ;; Arrange
  (zettel-workspace-test-connect--with-stream
    ;; Act
    (zettel-workspace-test-connect--feed
     record (concat (zettel-workspace-connect-envelope-encode #x02 "{}")
                    (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching
             'warn "elisp\\.connect\\.frame-after-end"))))

;;;; ---- Tests: ordered, non-re-entrant frame delivery ----

(defmacro zettel-workspace-test-connect--with-reentrant-stream (on-first &rest body)
  "Run BODY over a stream whose first push runs ON-FIRST from inside its handler.
ON-FIRST is a form run, with RECORD and STREAM bound, while the push `n=1' is
being
handled, the way a handler that runs the event loop lets the socket='s
filter run again.  EVENTS holds `(:start N)' and `(:end N)' per push, in the
order they happened; CLOSES holds each close outcome."
  (declare (indent 1))
  `(zettel-workspace-test-connect--with-transport
     (let* ((events nil)
            (closes nil)
            (conn (zettel-workspace-test-connect--conn))
            (record nil)
            (stream nil))
       (setq stream (zettel-workspace-connect-stream
                     conn "WatchWorkspaceRoster" "{}"
                     (lambda (alist)
                       (let ((n (alist-get 'n alist)))
                         (push (list :start n) events)
                         (when (= n 1) ,on-first)
                         (push (list :end n) events)))
                     (lambda (outcome) (push outcome closes))))
       (setq record (zettel-workspace-test-connect--last-spawn))
       (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 ""))
       ,@body)))

(ert-deftest zettel-workspace-test-connect-stream-push-read-mid-handler-waits-for-it ()
  "A push read while the one before it is handled is handed over only after it.
The roster gap (2026-12-15): push 163 was applied from inside push 162\='s
handler, before 162 recorded its revision."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (equal (nreverse events) '((:start 1) (:end 1) (:start 2) (:end 2))))))

(ert-deftest zettel-workspace-test-connect-stream-frames-queued-mid-handler-keep-arrival-order ()
  "Several frames read across re-entries are delivered in the order they arrived."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
        (zettel-workspace-test-connect--feed
         record (concat (zettel-workspace-connect-envelope-encode 0 "{\"n\":3}")
                        (zettel-workspace-connect-envelope-encode 0 "{\"n\":4}"))))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (equal (mapcar #'cadr (seq-filter (lambda (e) (eq (car e) :start)) (nreverse events)))
                   '(1 2 3 4)))))

(ert-deftest zettel-workspace-test-connect-stream-end-frame-read-mid-handler-closes-after-it ()
  "An end frame read while a push is handled closes the stream only after that
push."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
        (push (list :closes-mid-handler (length closes)) events))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (member '(:closes-mid-handler 0) events))
    (should (equal closes '((:ended))))))

(ert-deftest zettel-workspace-test-connect-stream-socket-ended-mid-handler-closes-by-the-queued-end-frame ()
  "A socket that ends while a push is handled does not overtake the end frame
read before it.
2026-12-23: a daemon\='s announced exit, read under the first roster push, was
recorded as a stream closed without an end frame."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
        (zettel-workspace-test-connect--exit record))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (equal closes '((:ended))))
    (should-not (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect\\.stream-error"))))

(ert-deftest zettel-workspace-test-connect-stream-socket-ended-mid-handler-still-delivers-the-queued-pushes ()
  "Pushes read before the socket ended are delivered, never dropped as frames
after the end."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
        (zettel-workspace-test-connect--exit record))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (member '(:end 2) events))
    (should-not (zettel-workspace-test-connect--logs-matching 'warn "elisp\\.connect\\.frame-after-end"))))

(ert-deftest zettel-workspace-test-connect-stream-socket-ended-mid-handler-without-an-end-frame-is-an-error ()
  "A socket that ended with no end frame among the queued frames is still the
producer dropping the stream."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (zettel-workspace-test-connect--exit record)
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (equal (mapcar (lambda (outcome) (plist-get (cadr outcome) :kind)) closes) '(:no-end-frame)))
    (should (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect\\.stream-error"))))

(ert-deftest zettel-workspace-test-connect-stream-socket-ended-mid-handler-closes-after-a-throw ()
  "A handler that leaves by a throw loses neither the frames waiting behind it
nor the socket\='s close."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed
         record (concat (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}")
                        (zettel-workspace-connect-envelope-encode #x02 "{}")))
        (zettel-workspace-test-connect--exit record)
        (throw 'zettel-workspace-test-connect--out nil))
    ;; Act
    (catch 'zettel-workspace-test-connect--out
      (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
    ;; Assert
    (should (member '(:end 2) events))
    (should (equal closes '((:ended))))))

(ert-deftest zettel-workspace-test-connect-stream-cancel-mid-handler-closes-at-once ()
  "The client\='s own cancel closes the stream there, waiting on no frame."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-connect-stream-cancel stream)
        (zettel-workspace-test-connect--exit record)
        (push (list :closes-mid-handler (length closes)) events))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (member '(:closes-mid-handler 1) events))
    (should (equal closes '((:cancelled))))))

(ert-deftest zettel-workspace-test-connect-stream-close-waiting-on-frames-is-logged ()
  "A close that waits for queued frames is recorded with how many wait."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
        (zettel-workspace-test-connect--exit record))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching
             'debug "elisp\\.connect\\.close-after-frames method=\"WatchWorkspaceRoster\" pending=1"))))

(ert-deftest zettel-workspace-test-connect-stream-queued-frames-are-logged ()
  "Frames queued behind a running handler are recorded with how many wait."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching
             'debug "elisp\\.connect\\.frames-queued method=\"WatchWorkspaceRoster\" frames=1 pending=1"))))

(ert-deftest zettel-workspace-test-connect-stream-delivers-again-after-a-handler-exits-non-locally ()
  "A handler that leaves by a throw does not leave the stream marked delivering."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (throw 'zettel-workspace-test-connect--out nil)
    (catch 'zettel-workspace-test-connect--out
      (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
    ;; Assert
    (should (member '(:end 2) events))))

(ert-deftest zettel-workspace-test-connect-stream-frame-after-a-cancel-is-not-delivered ()
  "A frame read after the client cancelled mid-handler is never a push."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
        (zettel-workspace-connect-stream-cancel stream))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should-not (member '(:start 2) events))))

(ert-deftest zettel-workspace-test-connect-stream-frame-after-a-cancel-is-logged-below-warning ()
  "A frame after the client\='s own cancel is recorded at DEBUG, never as a
producer contradicting its end frame."
  ;; Arrange
  (zettel-workspace-test-connect--with-reentrant-stream
      (progn
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
        (zettel-workspace-connect-stream-cancel stream))
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching
             'debug "elisp\\.connect\\.frame-after-cancel method=\"WatchWorkspaceRoster\""))
    (should-not (zettel-workspace-test-connect--logs-matching 'warn "elisp\\.connect\\.frame-after-end"))))

(ert-deftest zettel-workspace-test-connect-stream-end-frame-then-exit-closes-once ()
  "The sentinel finds the stream already closed and reports nothing again."
  ;; Arrange
  (zettel-workspace-test-connect--with-stream
    ;; Act
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (= (length zettel-workspace-test-connect--closes) 1))))

(ert-deftest zettel-workspace-test-connect-stream-drop-mid-stream-is-an-error ()
  "A peer that hangs up mid-stream closes as an error, never as a clean end.
A standing subscription that vanished has not ENDED; the consumer must be
told the difference so it can reconnect."
  ;; Arrange
  (zettel-workspace-test-connect--with-stream
    ;; Act — one whole push, then the connection goes
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
    (zettel-workspace-test-connect--exit record "connection broken by remote peer\n")
    ;; Assert
    (let ((outcome (car zettel-workspace-test-connect--closes)))
      (should (eq (car outcome) :error))
      (should (eq (plist-get (cadr outcome) :kind) :no-end-frame)))))

(ert-deftest zettel-workspace-test-connect-stream-refused-connection-closes-as-error ()
  "A stream whose connection never landed closes naming the socket\'s reason."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((zettel-workspace-test-connect--closes nil)
           (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-stream
       conn 'zettel-workspace-test-connect--pushes 'zettel-workspace-test-connect--closes)
      ;; Act
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn)
                                     "failed with code 61\n")
      ;; Assert
      (let ((outcome (car zettel-workspace-test-connect--closes)))
        (should (eq (car outcome) :error))
        (should (eq (plist-get (cadr outcome) :kind) :transport))
        (should (string-match-p "failed with code 61"
                                (plist-get (cadr outcome) :message)))))))

(ert-deftest zettel-workspace-test-connect-stream-reassembles-a-chunked-frame ()
  "A frame split across HTTP chunk boundaries is delivered once, whole."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((zettel-workspace-test-connect--pushes nil)
           (zettel-workspace-test-connect--closes nil)
           (conn (zettel-workspace-test-connect--conn))
           (envelope (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
      (zettel-workspace-test-connect--open-stream
       conn 'zettel-workspace-test-connect--pushes 'zettel-workspace-test-connect--closes)
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n")
        ;; Act — the envelope arrives as two HTTP chunks
        (zettel-workspace-test-connect--feed
         record (format "%x\r\n%s\r\n" 6 (substring envelope 0 6)))
        (zettel-workspace-test-connect--feed
         record (format "%x\r\n%s\r\n" (- (length envelope) 6) (substring envelope 6))))
      ;; Assert
      (should (equal zettel-workspace-test-connect--pushes '(((n . 1))))))))

(ert-deftest zettel-workspace-test-connect-stream-contains-an-on-push-exception ()
  "An ON-PUSH that signals is contained: the stream stays open for the next push."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((conn (zettel-workspace-test-connect--conn))
           (seen nil)
           (closes nil)
           (stream (zettel-workspace-connect-stream
                    conn "WatchDaemon" "{}"
                    (lambda (alist)
                      (push alist seen)
                      (when (= 1 (alist-get 'n alist)) (error "handler exploded")))
                    (lambda (outcome) (push outcome closes))))
           (record (zettel-workspace-test-connect--last-spawn)))
      (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 ""))
      ;; Act
      (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
      (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
      ;; Assert
      (should (equal (nreverse seen) '(((n . 1)) ((n . 2)))))
      (should (null closes))
      (should-not (zettel-workspace-connect-stream-closed-p stream)))))

(ert-deftest zettel-workspace-test-connect-stream-logs-an-on-push-exception ()
  "A contained ON-PUSH exception is recorded at ERROR with its payload."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-connect-stream conn "WatchDaemon" "{}"
                                 (lambda (_alist) (error "handler exploded"))
                                 #'ignore)
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 ""))
        ;; Act
        (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
        ;; Assert
        (should (zettel-workspace-test-connect--logs-matching
                 'error "elisp\\.connect\\.push-handler-error"))))))

(ert-deftest zettel-workspace-test-connect-stream-drops-an-unparsable-push ()
  "A push whose JSON will not parse is logged and dropped; the stream continues."
  ;; Arrange / Act
  (zettel-workspace-test-connect--with-stream
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "not json"))
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode 0 "{\"n\":2}"))
    ;; Assert
    (should (equal zettel-workspace-test-connect--pushes '(((n . 2)))))
    (should (zettel-workspace-test-connect--logs-matching 'error "elisp\\.connect\\.push-unparsable"))
    (should (null zettel-workspace-test-connect--closes))))

(ert-deftest zettel-workspace-test-connect-stream-non-200-closes-as-error ()
  "A stream refused with a non-200 closes as an error carrying the Connect code."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((zettel-workspace-test-connect--closes nil)
           (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-stream
       conn 'zettel-workspace-test-connect--pushes 'zettel-workspace-test-connect--closes)
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record (zettel-workspace-test-connect--http
                 403 "{\"code\":\"permission_denied\",\"message\":\"nope\"}"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (let ((outcome (car zettel-workspace-test-connect--closes)))
        (should (eq (car outcome) :error))
        (should (equal (plist-get (cadr outcome) :code) "permission_denied"))))))

(ert-deftest zettel-workspace-test-connect-stream-is-tracked-on-its-connection ()
  "An open stream is registered on its connection and dropped when it closes."
  ;; Arrange
  (zettel-workspace-test-connect--with-stream
    ;; Act / Assert
    (should (equal (zettel-workspace-connect-connection-streams conn) (list stream)))
    (zettel-workspace-test-connect--feed record (zettel-workspace-connect-envelope-encode #x02 "{}"))
    (zettel-workspace-test-connect--exit record)
    (should (null (zettel-workspace-connect-connection-streams conn)))))

(ert-deftest zettel-workspace-test-connect-close-cancels-standing-streams ()
  "Closing a connection cancels every stream standing on it."
  ;; Arrange
  (zettel-workspace-test-connect--with-stream
    ;; Act
    (zettel-workspace-connect-close conn)
    (zettel-workspace-test-connect--exit record)
    ;; Assert
    (should (equal zettel-workspace-test-connect--closes '((:cancelled))))
    (should-not (zettel-workspace-connect-connection-alive-p conn))))


;;;; ---- Tests: stream acceptance (ON-OPEN) ----

(defvar zettel-workspace-test-connect--opens 0
  "How many times a stream test's ON-OPEN was called.")

(defvar zettel-workspace-test-connect--order nil
  "Callback order captured by an acceptance test, oldest first.")

(defun zettel-workspace-test-connect--open-accepting-stream (conn)
  "Open a stream on CONN counting ON-OPEN calls and recording callback order."
  (zettel-workspace-connect-stream
   conn "WatchDaemon" "{}"
   (lambda (_alist) (setq zettel-workspace-test-connect--order
                          (append zettel-workspace-test-connect--order '(:push))))
   (lambda (_outcome) (setq zettel-workspace-test-connect--order
                            (append zettel-workspace-test-connect--order '(:close))))
   (lambda ()
     (setq zettel-workspace-test-connect--opens (1+ zettel-workspace-test-connect--opens)
           zettel-workspace-test-connect--order
           (append zettel-workspace-test-connect--order '(:open))))))

(ert-deftest zettel-workspace-test-connect-stream-on-open-fires-on-a-200 ()
  "ACCEPTANCE IS THE HEADER BLOCK: a 200 status calls ON-OPEN."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--opens 0)
          (zettel-workspace-test-connect--order nil)
          (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-accepting-stream conn)
      ;; Act
      (zettel-workspace-test-connect--feed (zettel-workspace-test-connect--last-spawn)
                                     (zettel-workspace-test-connect--http 200 ""))
      ;; Assert
      (should (= zettel-workspace-test-connect--opens 1)))))

(ert-deftest zettel-workspace-test-connect-stream-on-open-fires-exactly-once ()
  "Further body chunks are not further acceptances."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--opens 0)
          (zettel-workspace-test-connect--order nil)
          (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-accepting-stream conn)
      (zettel-workspace-test-connect--feed (zettel-workspace-test-connect--last-spawn)
                                     (zettel-workspace-test-connect--http 200 ""))
      ;; Act
      (zettel-workspace-test-connect--feed
       (zettel-workspace-test-connect--last-spawn)
       (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}"))
      ;; Assert
      (should (= zettel-workspace-test-connect--opens 1)))))

(ert-deftest zettel-workspace-test-connect-stream-on-open-precedes-the-first-push ()
  "A subscriber is told it is subscribed BEFORE it is told anything else."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--opens 0)
          (zettel-workspace-test-connect--order nil)
          (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-accepting-stream conn)
      ;; Act — headers and the first frame in ONE chunk, the tightest race
      (zettel-workspace-test-connect--feed
       (zettel-workspace-test-connect--last-spawn)
       (concat (zettel-workspace-test-connect--http 200 "")
               (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
      ;; Assert
      (should (equal zettel-workspace-test-connect--order '(:open :push))))))

(ert-deftest zettel-workspace-test-connect-stream-on-open-does-not-fire-on-a-non-200 ()
  "A refused stream was never accepted, so nothing may claim it was."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--opens 0)
          (zettel-workspace-test-connect--order nil)
          (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-accepting-stream conn)
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed
         record (zettel-workspace-test-connect--http
                 503 "{\"code\":\"unavailable\",\"message\":\"down\"}"))
        (zettel-workspace-test-connect--exit record))
      ;; Assert
      (should (= zettel-workspace-test-connect--opens 0)))))

(ert-deftest zettel-workspace-test-connect-stream-on-open-does-not-fire-on-death-before-headers ()
  "A socket that dies before any header block never accepted anything."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((zettel-workspace-test-connect--opens 0)
          (zettel-workspace-test-connect--order nil)
          (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-test-connect--open-accepting-stream conn)
      ;; Act
      (zettel-workspace-test-connect--exit (zettel-workspace-test-connect--last-spawn))
      ;; Assert
      (should (= zettel-workspace-test-connect--opens 0)))))

(ert-deftest zettel-workspace-test-connect-stream-contains-an-on-open-exception ()
  "A subscriber whose acceptance reaction signals must not kill the stream."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((zettel-workspace-test-connect--pushes nil)
           (zettel-workspace-test-connect--closes nil)
           (conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-connect-stream
       conn "WatchDaemon" "{}"
       (lambda (alist) (push alist zettel-workspace-test-connect--pushes))
       (lambda (outcome) (push outcome zettel-workspace-test-connect--closes))
       (lambda () (error "acceptance reaction blew up")))
      ;; Act
      (let ((record (zettel-workspace-test-connect--last-spawn)))
        (zettel-workspace-test-connect--feed record (zettel-workspace-test-connect--http 200 ""))
        (zettel-workspace-test-connect--feed
         record (zettel-workspace-connect-envelope-encode 0 "{\"n\":1}")))
      ;; Assert
      (should (equal zettel-workspace-test-connect--pushes '(((n . 1))))))))

(ert-deftest zettel-workspace-test-connect-stream-logs-an-on-open-exception ()
  "The contained acceptance exception is on the record at ERROR."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let ((conn (zettel-workspace-test-connect--conn)))
      (zettel-workspace-connect-stream
       conn "WatchDaemon" "{}" #'ignore #'ignore
       (lambda () (error "acceptance reaction blew up")))
      ;; Act
      (zettel-workspace-test-connect--feed (zettel-workspace-test-connect--last-spawn)
                                     (zettel-workspace-test-connect--http 200 ""))
      ;; Assert
      (should (zettel-workspace-test-connect--logs-matching
               'error "elisp\\.connect\\.open-handler-error")))))

(ert-deftest zettel-workspace-test-connect-stream-without-an-on-open-still-accepts ()
  "ON-OPEN is optional; a caller that does not want it is not an error."
  ;; Arrange
  (zettel-workspace-test-connect--with-transport
    (let* ((zettel-workspace-test-connect--pushes nil)
           (zettel-workspace-test-connect--closes nil)
           (conn (zettel-workspace-test-connect--conn))
           (stream (zettel-workspace-test-connect--open-stream
                    conn 'zettel-workspace-test-connect--pushes
                    'zettel-workspace-test-connect--closes)))
      ;; Act
      (zettel-workspace-test-connect--feed (zettel-workspace-test-connect--last-spawn)
                                     (zettel-workspace-test-connect--http 200 ""))
      ;; Assert
      (should (zettel-workspace-connect-stream-opened-p stream)))))

;;;; ---- Terminal sentinels cannot re-enter themselves ----

(ert-deftest zettel-workspace-test-connect-detach-sentinel-installs-ignore ()
  "A terminal branch detaches its process, so nothing can be delivered again."
  ;; Arrange
  (let ((installed 'unset))
    (cl-letf (((symbol-function 'processp) (lambda (_p) t))
              ((symbol-function 'set-process-sentinel)
               (lambda (_p s) (setq installed s))))
      ;; Act
      (zettel-workspace-connect--detach-sentinel 'fake-proc)
      ;; Assert
      (should (eq installed #'ignore)))))

(ert-deftest zettel-workspace-test-connect-detach-sentinel-tolerates-a-non-process ()
  "A nil or non-process argument is not an error."
  ;; Arrange / Act / Assert
  (should-not (zettel-workspace-connect--detach-sentinel nil)))

(ert-deftest zettel-workspace-test-connect-terminal-sentinel-runs-once-under-re-delivery ()
  "A terminal branch that tears down runs ONCE even when the teardown
re-delivers its process's status.  This is the sampled hang, driven
directly: the teardown kills a buffer, the kill deletes a process, and the
deletion re-runs whatever sentinel is installed at that moment."
  ;; Arrange
  (let* ((installed nil)
         (runs 0)
         (branch nil))
    (setq branch (lambda (proc)
                   (cl-incf runs)
                   (zettel-workspace-connect--detach-sentinel proc)
                   (when (< runs 100)      ; a runaway is bounded, not hung
                     ;; The teardown's kill re-delivers the terminal status.
                     (funcall installed proc))))
    (setq installed branch)
    (cl-letf (((symbol-function 'processp) (lambda (_p) t))
              ((symbol-function 'set-process-sentinel)
               (lambda (_p s) (setq installed s))))
      ;; Act
      (funcall branch 'fake-proc)
      ;; Assert
      (should (= runs 1)))))

;;;; ---- Dial failure records ----

(defconst zettel-workspace-test-connect--dial-error
  (list 'file-error "make client process failed" "Connection refused"
        :name "zettel-workspace-connect-AdoptHostWorkspace"
        :host "127.0.0.1" :service 64995
        :filter (lambda (_proc _chunk) 'the-filter-closure-body))
  "The error `make-network-process' signals for a refused dial: its data
carries the call's whole argument plist, the filter closure included.")

(ert-deftest zettel-workspace-test-connect-dial-failed-record-names-host-port-and-message ()
  "A refused dial is recorded at ERROR with its host, port and message."
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (zettel-workspace-connect--record-dial-failed
     "ws" "zettel-workspace-connect-AdoptHostWorkspace" "127.0.0.1" 64995
     zettel-workspace-test-connect--dial-error)
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching
             'error "dial-failed .*host=\"127.0.0.1\" port=64995 error=\".*Connection refused\""))))

(ert-deftest zettel-workspace-test-connect-dial-failed-record-carries-no-closure ()
  "The record never prints the filter or sentinel the error data carries."
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (zettel-workspace-connect--record-dial-failed
     "ws" "zettel-workspace-connect-AdoptHostWorkspace" "127.0.0.1" 64995
     zettel-workspace-test-connect--dial-error)
    ;; Assert
    (should-not (zettel-workspace-test-connect--logs-matching 'error "the-filter-closure-body\\|:filter"))))

(ert-deftest zettel-workspace-test-connect-dial-failed-record-answers-the-message ()
  "The sentinel's event is the error's message."
  (zettel-workspace-test-connect--with-transport
    ;; Act / Assert
    (should (equal (zettel-workspace-connect--record-dial-failed
                    "ws" "n" "127.0.0.1" 64995 zettel-workspace-test-connect--dial-error)
                   "make client process failed: Connection refused"))))

(ert-deftest zettel-workspace-test-connect-error-text-names-the-error-with-no-strings ()
  "An error with no message strings is named by its symbol."
  ;; Act / Assert
  (should (equal (zettel-workspace-connect--error-text (list 'quit)) "quit")))

(ert-deftest zettel-workspace-test-connect-send-failed-record-carries-no-closure ()
  "A request write that signals is recorded by its message alone."
  (zettel-workspace-test-connect--with-transport
    ;; Act
    (zettel-workspace-connect--record-send-failed
     "ws" "n" (list 'error "Process not running" :filter (lambda () 'the-filter-closure-body)))
    ;; Assert
    (should (zettel-workspace-test-connect--logs-matching 'error "request-send-failed .*Process not running"))
    (should-not (zettel-workspace-test-connect--logs-matching 'error "the-filter-closure-body"))))

;;;; ---- A connection at an address ----

(ert-deftest zettel-workspace-test-connect-connection-at-p-answers-the-connections-own-address ()
  "A connection stands at the address it was opened on."
  ;; Arrange
  (let ((conn (zettel-workspace-connect-connection-create :address "127.0.0.1:9001")))
    ;; Act / Assert
    (should (eq (zettel-workspace-connect-connection-at-p conn "127.0.0.1:9001") t))))

(ert-deftest zettel-workspace-test-connect-connection-at-p-refuses-another-address ()
  "A connection does not stand at any other address."
  ;; Arrange
  (let ((conn (zettel-workspace-connect-connection-create :address "127.0.0.1:9001")))
    ;; Act / Assert
    (should-not (zettel-workspace-connect-connection-at-p conn "127.0.0.1:9100"))))

(ert-deftest zettel-workspace-test-connect-connection-at-p-answers-nil-for-no-connection ()
  "No connection stands at any address."
  ;; Act / Assert
  (should-not (zettel-workspace-connect-connection-at-p nil "127.0.0.1:9001")))

(provide 'test-connect)

;;; test-connect.el ends here
