;;; connect.el --- Connect-over-HTTP/1.1 transport for Zettel -*- lexical-binding: t; -*-

;;; Commentary:

;; The elisp side of the Connect protocol (connectrpc.com), spoken against
;; the Zettel daemon's single loopback listener.  This file owns the
;; TRANSPORT and nothing else: it moves JSON strings, it does not know a
;; single field name of `zettel.v1'.  The codec (wire-*.el) turns plists
;; into JSON strings and back; `rpc.el' pairs a codec call with a transport
;; call.
;;
;; THE PROTOCOL, as implemented here (verified against a real Connect
;; server):
;;
;;   UNARY.  POST http://<addr>/zettel.v1.Zettel/<Method> with
;;   `Content-Type: application/json' and `Connect-Protocol-Version: 1';
;;   the body is the protojson request.  HTTP 200 carries the protojson
;;   response.  ANY non-200 carries a Connect error object
;;   `{"code": "...", "message": "..."}' as its body.
;;
;;   SERVER-STREAMING.  Same path, `Content-Type: application/connect+json'.
;;   The request body is exactly ONE envelope; the response body is a
;;   sequence of envelopes.  An envelope is a 1-byte flag, a 4-byte
;;   big-endian payload length, then that many payload bytes.  Flag bit
;;   0x02 marks the terminal EndStreamResponse, whose payload is `{}' for a
;;   clean end or `{"error": {"code": ..., "message": ...}}' for a failure.
;;   Bit 0x01 (compression) is never negotiated and never expected.
;;
;; THE SOCKET, NOT A CHILD PROCESS.  Every exchange here rides a native
;; `make-network-process' to the daemon's loopback listener.  It used to
;; spawn a `curl' child per call, which cost ~14ms of process setup on
;; every daemon round trip — user-visible latency in the editor, and the
;; floor under every Emacs integration suite.  A loopback socket costs
;; about a millisecond, pulls one more external binary out of the
;; dependency set, and puts the HTTP/1.1 response framing under this
;; file's own tests rather than under curl's behavior.
;;
;; HTTP RESPONSE READING.  ONE reader state machine
;; (`zettel-workspace-connect--reader') consumes the response header block, then
;; decodes the body under whichever framing the server chose — a
;; `Content-Length', `Transfer-Encoding: chunked', or a body delimited by
;; the close.  curl used to do that decoding on the transport's behalf; it
;; is production code now, and the test harness's own control plane shares
;; it rather than carrying a second copy that can drift.  The same reader
;; serves unary and streaming, so there is one status path rather than
;; two, and a stream knows its status the moment the headers land.
;;
;; Every request asks for `Connection: close', so an answer is always
;; terminated by an end-of-file the sentinel sees, whatever framing the
;; server picked.
;;
;; CLOSING, EXACTLY ONCE, IN ONE OF THREE WAYS.  A terminal envelope runs
;; ON-CLOSE from the FILTER, the instant the producer said how the stream
;; ended, and closes the socket afterwards — a consumer is never made to
;; wait on a socket teardown for a fact it has already been sent.  A
;; client cancel deletes the socket and the sentinel reports
;; `(:cancelled)'.  A death with no terminal envelope is reported by the
;; sentinel as an error.  CLOSED-P makes the three mutually exclusive and
;; each of them singular, and a frame arriving after the end frame is
;; logged at WARNING, never delivered.
;;
;; STANDING-STREAM ACCEPTANCE.  The daemon flushes its response headers on
;; accept, so the HTTP 200 header block IS the acceptance of a
;; subscription — before any frame, and long before a first push that a
;; standing stream may never send at all.  `zettel-workspace-connect-stream'
;; exposes that instant as its optional ON-OPEN, and daemon-link, host and
;; roster key "subscribed" on it rather than on a spawn or a first frame.
;;
;; EVERY socket in this file is opened through the single boundary wrapper
;; `zettel-workspace-connect--open-socket', registered in
;; `zettel-workspace--external-boundary-functions' (core.el) so batch tests are
;; guarded against reaching a real listener.  The request bytes it is
;; handed are built by the pure `zettel-workspace-connect--request-bytes'.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--capture-log-scope "core" (scope))
(declare-function zettel-workspace-stall-culprit-wrap "stall-culprit" (source method fn))
(declare-function zettel-workspace--global-state-file "core" (relative))
(declare-function zettel-workspace--now "core" ())
(declare-function zettel-workspace--log-excerpt "core" (text &optional chars))

;;;; ---- Errors and customization ----

(define-error 'zettel-workspace-connect-error
  "zettel Connect transport failure")

(defcustom zettel-workspace-connect-unary-timeout-seconds 10
  "Seconds a unary Connect call may run before it is failed as timed out.
Applies to `zettel-workspace-connect-unary' and
`zettel-workspace-connect-unary-sync'
whenever the caller does not pass its own timeout.  Streams are standing
and are never timed out here."
  :type 'number
  :group 'zettel-workspace)

(defconst zettel-workspace-connect-unary-timeout-step 1.0
  "The most seconds one turn of a unary bound's wait counts toward it.
A bound is a span the daemon had to answer in while the editor could read
the answer, so it is counted in turns of the editor's loop, each counting
its own wait however late it ran, and never more than this.  The wall
clock keeps running while
the host sleeps and while one filter or collection holds the loop, and
neither is time the editor could read an answer in (2026-11-28: three calls
were timed out across a 9s collection and two host sleeps, one of them
answered before the collection began).")

(defconst zettel-workspace-connect--service-path "/zettel.v1.Zettel/"
  "Path prefix of every `zettel.v1.Zettel' rpc.
The Connect URL of a method is this prefix plus the bare method name.")

(defconst zettel-workspace-connect--unary-content-type "application/json"
  "Request `Content-Type' of a unary Connect call (protojson body).")

(defconst zettel-workspace-connect--stream-content-type "application/connect+json"
  "Request `Content-Type' of a Connect server-streaming call (envelopes).")

(defconst zettel-workspace-connect--end-stream-flag #x02
  "Connect envelope flag bit marking the terminal EndStreamResponse frame.")

;;;; ---- daemon.addr discovery ----

(defconst zettel-workspace-connect--daemon-addr-basename "daemon.addr"
  "Basename of the daemon's address file under the state dir.")

(defconst zettel-workspace-connect--address-regexp
  "\\`\\([0-9]+\\(?:\\.[0-9]+\\)\\{3\\}\\|\\[[0-9A-Fa-f:]+\\]\\):\\([0-9]+\\)\\'"
  "Regexp a `daemon.addr' payload must match.
The daemon writes the literal `127.0.0.1:<port>'; a bracketed IPv6
literal is accepted so a future loopback spelling is not a parse crash.")

(defconst zettel-workspace-connect--pid-line-regexp
  "\\`pid=\\([0-9]+\\)\\'"
  "Regexp of the `daemon.addr' line that names the advertiser's pid.
The daemon writes the address on the first line and `pid=<n>' on the
second; a legacy file carries only the address and names no pid.")

(defun zettel-workspace-connect--first-line (raw)
  "Return the trimmed first line of RAW `daemon.addr' content.
The address lives on the first line; a `pid=<n>' line may follow it, and
a legacy file is exactly its first line."
  (string-trim (car (split-string raw "\n"))))

(defun zettel-workspace-connect-daemon-addr-file ()
  "Return the absolute path of the daemon's address file.
Lives at `daemon.addr' under Zettel's canonical state dir
\(home.el), which is the one
state root shared by the daemon, Emacs, the skills and the tests."
  (zettel-workspace--global-state-file zettel-workspace-connect--daemon-addr-basename))

(defun zettel-workspace-connect-read-daemon-addr ()
  "Return the daemon's `HOST:PORT' address string, or nil when no daemon.
An ABSENT file is the legal no-daemon state and answers nil.  MALFORMED
content is a loud misconfiguration, never a silent fallback: it is logged
at ERROR and signals `zettel-workspace-connect-error'."
  (let ((file (zettel-workspace-connect-daemon-addr-file)))
    (if (not (file-readable-p file))
        (progn
          (zettel-workspace--log '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.daemon-addr-absent file={file}" :file (prin1-to-string file))
          nil)
      (let ((raw (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string))))
        (let ((address (zettel-workspace-connect--first-line raw)))
          (if (string-match-p zettel-workspace-connect--address-regexp address)
              (progn
                (zettel-workspace--log '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.daemon-addr-read file={file} address={address}"
                                 :file (prin1-to-string file) :address (prin1-to-string address))
                address)
            (zettel-workspace--error '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.daemon-addr-malformed file={file} content={content}"
                               :file (prin1-to-string file) :content (prin1-to-string raw))
            (signal 'zettel-workspace-connect-error
                    (list (zettel-workspace-connect--failure
                           :malformed-addr
                           (format "malformed daemon.addr content: %S" raw))))))))))

(defun zettel-workspace-connect-read-daemon-addr-pid ()
  "Return the pid the daemon advertised in `daemon.addr', or nil for none.
The daemon writes `pid=<n>' on the second line; a LEGACY file that
carries only a bare address advertises no pid and answers nil.  A nil
answer is `pid-unknown', which a reader must treat as such rather than
guess an advertiser -- see `zettel-workspace-daemon--begin'."
  (let ((file (zettel-workspace-connect-daemon-addr-file)))
    (when (file-readable-p file)
      (let ((raw (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string))))
        (catch 'pid
          (dolist (line (split-string raw "\n"))
            (let ((trimmed (string-trim line)))
              (when (string-match zettel-workspace-connect--pid-line-regexp trimmed)
                (throw 'pid (string-to-number (match-string 1 trimmed))))))
          nil)))))

;;;; ---- Failure detail ----

(defconst zettel-workspace-connect-refusal-address-key "Zettel-Refusal-Address"
  "The end-stream metadata key a refused stream names its daemon under.
The daemon\='s `server.RefusalAddressKey': a stream refused
`transferring_away' names the successor, one refused `not_yet_adopted'
the daemon serving the workspace meanwhile.  A unary rpc carries the
same address in its arm\='s `address' field.")

(cl-defun zettel-workspace-connect--failure (kind message &key code status address)
  "Return the failure plist handed to ON-FAILURE / ON-CLOSE `(:error D)'.
KIND is the transport-level classification keyword: `:http' (the daemon
answered with a non-200 and a Connect error body), `:transport' (the
socket could not carry the exchange through), `:timeout', `:malformed'
\(a 200 whose body is not the JSON it must be), `:malformed-addr', or
`:no-end-frame'
\(the producer closed a stream without its terminal envelope).  MESSAGE is
the human-facing text.  CODE is the Connect error code string when the
daemon supplied one; STATUS is the HTTP status when one was read.
ADDRESS is the daemon a refused stream names
\(`zettel-workspace-connect-refusal-address-key'), or nil."
  (list :kind kind :code code :status status :message message :address address))

(defun zettel-workspace-connect--undelivered-failure (method address proc event)
  "Return the `:transport' failure of METHOD at ADDRESS that got no HTTP answer.
PROC is the socket's process and EVENT its sentinel event.  A nil PROC is
a dial that never connected: the kernel refused it, so NO DAEMON LISTENS
at ADDRESS, and the failure says so with `:unreached t'
\=(`zettel-workspace-connect-failure-unreached-p').  A socket that connected and
then ended unanswered carries no such mark: a daemon was there.  THE ONE
SPELLING for both the unary and the streaming sentinel."
  (let ((detail (zettel-workspace-connect--failure
                 :transport
                 (zettel-workspace-connect--transport-message method address event))))
    (if proc detail (append detail (list :unreached t)))))

(defun zettel-workspace-connect-failure-unreached-p (detail)
  "Return non-nil when failure plist DETAIL is a dial no daemon answered.
The kernel refused the connect, so nothing listens at the address: a
caller retrying onto that daemon has nobody left to retry onto."
  (and (plist-get detail :unreached) t))

(defun zettel-workspace-connect-failure-message (detail)
  "Return the human-facing text of failure plist DETAIL."
  (plist-get detail :message))

;;;; ---- JSON ----

(defun zettel-workspace-connect--parse-json (string)
  "Parse STRING as protojson using the transport's fixed options.
Returns an alist keyed by symbols spelled exactly as on the wire.  The
options are fixed repository-wide (fanout spec §2) so every consumer sees
one representation.  Signals `json-parse-error' on invalid input; callers
classify."
  (json-parse-string string
                     :object-type 'alist
                     :array-type 'list
                     :null-object :null
                     :false-object :false))

(defun zettel-workspace-connect--connect-error-detail (status body)
  "Return a failure plist for a non-200 answer with BODY at HTTP STATUS.
A Connect error body is `{\"code\": ..., \"message\": ...}'.  A body that
does not parse still yields a failure — the status alone is the fact, and
the raw body rides along as the message so nothing is swallowed."
  (condition-case nil
      (let* ((parsed (zettel-workspace-connect--parse-json body))
             (code (alist-get 'code parsed))
             (message (alist-get 'message parsed)))
        (if (stringp code)
            (zettel-workspace-connect--failure
             :http (or (and (stringp message) message) code)
             :code code :status status)
          (zettel-workspace-connect--failure
           :http (format "HTTP %s: %s" status (string-trim body))
           :status status)))
    (error
     (zettel-workspace-connect--failure
      :http (format "HTTP %s: %s" status (string-trim body))
      :status status))))

;;;; ---- Envelope codec (pure) ----

(cl-defstruct (zettel-workspace-connect-envelope-parser
               (:constructor zettel-workspace-connect-envelope-parser-create)
               (:copier nil))
  "Incremental Connect envelope parser.
BUFFER holds the bytes received so far that do not yet form a whole
envelope; a frame split across any number of process-filter chunks is
reassembled here."
  (buffer "" :type string))

(defun zettel-workspace-connect-envelope-encode (flags payload)
  "Return the Connect envelope carrying PAYLOAD under FLAGS as a unibyte string.
FLAGS is the 1-byte flag field (0 for a message, `#x02' for the terminal
frame).  PAYLOAD is the JSON text; it is UTF-8 encoded and its BYTE length
is what the 4-byte big-endian length field carries."
  (let* ((bytes (encode-coding-string payload 'utf-8 t))
         (len (length bytes)))
    (concat (unibyte-string (logand flags #xff)
                            (logand (ash len -24) #xff)
                            (logand (ash len -16) #xff)
                            (logand (ash len -8) #xff)
                            (logand len #xff))
            bytes)))

(defun zettel-workspace-connect--envelope-length (buffer)
  "Return the big-endian payload length encoded at bytes 1..4 of BUFFER."
  (logior (ash (aref buffer 1) 24)
          (ash (aref buffer 2) 16)
          (ash (aref buffer 3) 8)
          (aref buffer 4)))

(defun zettel-workspace-connect-envelope-feed (parser bytes)
  "Feed BYTES into PARSER and return every WHOLE frame it now yields.
Each frame is a cons `(FLAGS . PAYLOAD-STRING)', PAYLOAD-STRING decoded
from UTF-8.  Partial trailing input stays in PARSER for the next call, so
frames split across chunks and several frames merged into one chunk are
both handled.  Frames come back in arrival order."
  (setf (zettel-workspace-connect-envelope-parser-buffer parser)
        (concat (zettel-workspace-connect-envelope-parser-buffer parser) bytes))
  (let ((frames nil)
        (done nil))
    (while (not done)
      (let ((buffer (zettel-workspace-connect-envelope-parser-buffer parser)))
        (if (< (length buffer) 5)
            (setq done t)
          (let ((len (zettel-workspace-connect--envelope-length buffer)))
            (if (< (length buffer) (+ 5 len))
                (setq done t)
              (push (cons (aref buffer 0)
                          (decode-coding-string (substring buffer 5 (+ 5 len)) 'utf-8))
                    frames)
              (setf (zettel-workspace-connect-envelope-parser-buffer parser)
                    (substring buffer (+ 5 len))))))))
    (nreverse frames)))

(defun zettel-workspace-connect-envelope-end-frame-p (flags)
  "Return non-nil when FLAGS marks the terminal EndStreamResponse frame."
  (/= 0 (logand flags zettel-workspace-connect--end-stream-flag)))

;;;; ---- HTTP response reader (pure) ----

(cl-defstruct (zettel-workspace-connect--reader
               (:constructor zettel-workspace-connect--reader-create)
               (:copier nil))
  "State machine consuming one HTTP/1.1 response off the wire.
PHASE is `:headers' until the blank line separating the header block from
the body has been seen, `:body' while the body is arriving, and `:done'
once the body is whole.  PENDING holds the bytes received that do not yet
form anything deliverable.  STATUS is the parsed HTTP status integer, nil
while it is still unknown.

FRAMING is how the server said the body ends — `:length' (a
`Content-Length'), `:chunked' (a `Transfer-Encoding: chunked'), or
`:until-close' (neither, so the close IS the end).  REMAINING counts the
`:length' bytes still owed.  COMPLETE-P is set the moment the body is
whole, which is what lets a caller answer without waiting on the socket
teardown.  BREACH holds the text of a framing violation — a chunk header
that is not a hexadecimal length — so the exchange fails loudly with its
own reason instead of decoding garbage."
  (phase :headers)
  (pending "")
  (status nil)
  (framing nil)
  (remaining nil)
  (complete-p nil)
  (breach nil))

(defun zettel-workspace-connect--parse-status-line (block)
  "Return the HTTP status integer of header BLOCK, or nil when unparsable."
  (when (string-match "\\`HTTP/[0-9.]+ +\\([0-9]\\{3\\}\\)" block)
    (string-to-number (match-string 1 block))))

(defun zettel-workspace-connect--reader-read-head (reader block)
  "Record the status line and the body framing named by header BLOCK.
`Transfer-Encoding: chunked' outranks a `Content-Length', per RFC 9112 —
a server that sends both is chunking.  Neither header means the body is
delimited by the close, which is what a `Connection: close' answer with
no length looks like."
  (setf (zettel-workspace-connect--reader-status reader)
        (zettel-workspace-connect--parse-status-line block))
  (cond
   ((string-match-p "^[Tt]ransfer-[Ee]ncoding:[ \t]*chunked" block)
    (setf (zettel-workspace-connect--reader-framing reader) :chunked))
   ((string-match "^[Cc]ontent-[Ll]ength:[ \t]*\\([0-9]+\\)" block)
    (setf (zettel-workspace-connect--reader-framing reader) :length
          (zettel-workspace-connect--reader-remaining reader)
          (string-to-number (match-string 1 block)))
    (when (zerop (zettel-workspace-connect--reader-remaining reader))
      (setf (zettel-workspace-connect--reader-complete-p reader) t
            (zettel-workspace-connect--reader-phase reader) :done)))
   (t (setf (zettel-workspace-connect--reader-framing reader) :until-close))))

(defun zettel-workspace-connect--reader-dechunk (reader)
  "Consume every whole chunk in READER's pending bytes and return their payload.
A partial chunk stays pending for the next feed.  The terminal `0' chunk
ends the body; its trailers, which this protocol never sends, are
discarded with it.  A chunk header that is not a hexadecimal length is
recorded as a BREACH rather than guessed at."
  (let ((out "")
        (done nil))
    (while (not done)
      (let* ((pending (zettel-workspace-connect--reader-pending reader))
             (eol (string-search "\r\n" pending)))
        (if (null eol)
            (setq done t)
          (let* ((header (substring pending 0 eol))
                 (semicolon (string-search ";" header))
                 (size-text (if semicolon (substring header 0 semicolon) header)))
            (cond
             ((not (string-match-p "\\`[0-9A-Fa-f]+\\'" size-text))
              (setf (zettel-workspace-connect--reader-breach reader)
                    (format "unreadable chunk header %S" size-text)
                    (zettel-workspace-connect--reader-phase reader) :done
                    (zettel-workspace-connect--reader-pending reader) "")
              (setq done t))
             ((zerop (string-to-number size-text 16))
              (setf (zettel-workspace-connect--reader-pending reader) ""
                    (zettel-workspace-connect--reader-complete-p reader) t
                    (zettel-workspace-connect--reader-phase reader) :done)
              (setq done t))
             (t
              (let ((size (string-to-number size-text 16)))
                (if (< (length pending) (+ eol 2 size 2))
                    (setq done t)
                  (setq out (concat out (substring pending (+ eol 2) (+ eol 2 size))))
                  (setf (zettel-workspace-connect--reader-pending reader)
                        (substring pending (+ eol 2 size 2)))))))))))
    out))

(defun zettel-workspace-connect--reader-decode (reader)
  "Return the body bytes READER's framing lets it release from PENDING now."
  (pcase (zettel-workspace-connect--reader-framing reader)
    (:chunked (zettel-workspace-connect--reader-dechunk reader))
    (:length
     (let* ((pending (zettel-workspace-connect--reader-pending reader))
            (take (min (length pending) (zettel-workspace-connect--reader-remaining reader)))
            (out (substring pending 0 take)))
       (setf (zettel-workspace-connect--reader-pending reader) (substring pending take)
             (zettel-workspace-connect--reader-remaining reader)
             (- (zettel-workspace-connect--reader-remaining reader) take))
       (when (zerop (zettel-workspace-connect--reader-remaining reader))
         (setf (zettel-workspace-connect--reader-complete-p reader) t
               (zettel-workspace-connect--reader-phase reader) :done))
       out))
    (_
     (let ((out (zettel-workspace-connect--reader-pending reader)))
       (setf (zettel-workspace-connect--reader-pending reader) "")
       out))))

(defun zettel-workspace-connect--reader-truncated-p (reader)
  "Return non-nil when READER's body was cut short by an end-of-file.
Only a body whose framing DECLARED its length can be found short: a body
delimited by the close ends exactly when the close arrives."
  (and (memq (zettel-workspace-connect--reader-framing reader) '(:length :chunked))
       (not (zettel-workspace-connect--reader-complete-p reader))))

(defun zettel-workspace-connect--reader-feed (reader chunk)
  "Feed CHUNK into READER and return the BODY bytes it newly exposes.
While the header block is still arriving this returns the empty string and
records nothing but progress; the call that completes the block reads the
status line and the framing, and returns whatever body bytes the framing
lets it release from the same chunk.  Bytes arriving after a whole body
are not part of it and are dropped."
  (pcase (zettel-workspace-connect--reader-phase reader)
    (:done "")
    (:body
     (setf (zettel-workspace-connect--reader-pending reader)
           (concat (zettel-workspace-connect--reader-pending reader) chunk))
     (zettel-workspace-connect--reader-decode reader))
    (_
     (let ((pending (concat (zettel-workspace-connect--reader-pending reader) chunk)))
       (setf (zettel-workspace-connect--reader-pending reader) pending)
       (let ((separator (cond ((string-match "\r\n\r\n" pending) (match-end 0))
                              ((string-match "\n\n" pending) (match-end 0)))))
         (if (not separator)
             ""
           (let ((block (substring pending 0 separator)))
             (setf (zettel-workspace-connect--reader-pending reader)
                   (substring pending separator)
                   (zettel-workspace-connect--reader-phase reader) :body)
             (zettel-workspace-connect--reader-read-head reader block)
             (if (eq (zettel-workspace-connect--reader-phase reader) :done)
                 ""
               (zettel-workspace-connect--reader-decode reader)))))))))

;;;; ---- The request (pure) and the ONE socket boundary ----

(defun zettel-workspace-connect--method-path (method)
  "Return the request-target path of METHOD on the daemon."
  (concat zettel-workspace-connect--service-path method))

(defun zettel-workspace-connect--split-address (address)
  "Return the cons `(HOST . PORT)' of the `HOST:PORT' string ADDRESS.
A bracketed IPv6 literal loses its brackets, which is the spelling
`make-network-process' wants.  ADDRESS has already been validated by
`zettel-workspace-connect-open'; an unsplittable one signals rather than
dialing something else."
  (cond
   ((and (stringp address) (string-match "\\`\\[\\([^]]+\\)\\]:\\([0-9]+\\)\\'" address))
    (cons (match-string 1 address) (string-to-number (match-string 2 address))))
   ((and (stringp address) (string-match "\\`\\(.+\\):\\([0-9]+\\)\\'" address))
    (cons (match-string 1 address) (string-to-number (match-string 2 address))))
   (t
    (zettel-workspace--error '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.unsplittable-address address={address}" :address (prin1-to-string address))
    (signal 'zettel-workspace-connect-error
            (list (zettel-workspace-connect--failure
                   :malformed-addr
                   (format "unsplittable daemon address: %S" address)))))))

(defun zettel-workspace-connect--request-bytes (address method content-type body &optional request-id)
  "Return the whole HTTP/1.1 POST of BODY to METHOD at ADDRESS as unibyte bytes.
CONTENT-TYPE selects unary protojson or the streaming envelope framing.
BODY is ALREADY ENCODED — UTF-8 for a unary protojson body, the framed
envelope for a stream — and its byte length is what `Content-Length'
carries, so no request size or byte value can be mangled.  REQUEST-ID,
when given, rides in `X-Zettel-Request-Id', which the daemon's records
of the call carry.  Pure: it composes bytes and touches nothing.

`Connection: close' is asked for on every exchange so an answer always
ends in an end-of-file the sentinel sees, whichever body framing the
server picks."
  (concat
   (encode-coding-string
    (concat "POST " (zettel-workspace-connect--method-path method) " HTTP/1.1\r\n"
            "Host: " address "\r\n"
            "Content-Type: " content-type "\r\n"
            "Connect-Protocol-Version: 1\r\n"
            (if request-id (concat "X-Zettel-Request-Id: " request-id "\r\n") "")
            "Content-Length: " (number-to-string (length body)) "\r\n"
            "Connection: close\r\n"
            "\r\n")
    'utf-8 t)
   body))

(defvar zettel-workspace-connect--request-count 0
  "How many request ids `zettel-workspace-connect--mint-request-id' has minted.")

(defun zettel-workspace-connect--mint-request-id ()
  "Return a request id no other call from any Emacs has carried.
The id names the Emacs process and counts its calls, so a call's records on
both sides of the socket can be matched: on the 2026-11-14 handover seven
`AdoptHostWorkspace' calls timed out with nothing received while the daemon
recorded answering adoptions, and no record said which call it answered."
  (format "emacs-%d-%d" (emacs-pid)
          (setq zettel-workspace-connect--request-count (1+ zettel-workspace-connect--request-count))))

(defun zettel-workspace-connect--transport-message (method address event)
  "Return the text of a socket that ended METHOD without an HTTP answer.
EVENT is the process sentinel's own event string — `failed with code 61
\(Connection refused)' for a connection that never landed, `connection
broken by remote peer' for a peer that hung up before answering.  It is
the socket's counterpart of curl's stderr and rides along verbatim, so a
refused daemon still names its own reason rather than being flattened
into a generic silence."
  (let ((detail (string-trim (or event ""))))
    (if (string-empty-p detail)
        (format "%s: no HTTP response from %s" method address)
      (format "%s: no HTTP response from %s (%s)" method address detail))))

(defun zettel-workspace-connect--close-socket (process)
  "Delete PROCESS when it is still live, tolerating one already gone."
  (when (process-live-p process)
    (delete-process process)))

(defun zettel-workspace-connect--error-text (err)
  "Return the human text of socket error ERR: its leading strings, joined.
`make-network-process' signals with data like (\"make client process
failed\" \"Connection refused\" :name ... :filter CLOSURE ...), and
`error-message-string' prints all of it, closures included.  The leading
strings are the whole message; the error\='s symbol stands in when there
are none."
  (let ((strings (let (acc)
                   (catch 'done
                     (dolist (part (cdr-safe err))
                       (if (stringp part) (push part acc) (throw 'done nil))))
                   (nreverse acc))))
    (if strings
        (mapconcat #'identity strings ": ")
      (format "%s" (car-safe err)))))

(defun zettel-workspace-connect--record-dial-failed (log-scope name host port err)
  "Record at ERROR that dialing HOST:PORT for exchange NAME signalled ERR.
Answers ERR\='s message, which the exchange\='s sentinel is handed as its
event.  THE RECORD CARRIES THE MESSAGE ONLY, NEVER ERR ITSELF:
`make-network-process' signals with its whole argument plist as data, the
connection\='s filter and sentinel closures included, so printing ERR
wrote ~7KB of byte-code into every record (2026-11-15: a dial loop filled
a 5x64MB rotation in ten minutes).  LOG-SCOPE is the exchange\='s own."
  (let ((message (zettel-workspace-connect--error-text err)))
    (zettel-workspace--error log-scope "elisp.connect.dial-failed name={name} host={host} port={port} error={error}"
                       :name (prin1-to-string name) :host (prin1-to-string host) :port (prin1-to-string port) :error (prin1-to-string message))
    message))

(defun zettel-workspace-connect--record-send-failed (log-scope name err)
  "Record at ERROR that writing exchange NAME\='s request signalled ERR.
Answers ERR\='s message; the record carries it alone, for the reason
`zettel-workspace-connect--record-dial-failed' gives.  LOG-SCOPE is the
exchange\='s own."
  (let ((message (zettel-workspace-connect--error-text err)))
    (zettel-workspace--error log-scope "elisp.connect.request-send-failed name={name} error={error}"
                       :name (prin1-to-string name) :error (prin1-to-string message))
    message))

(defun zettel-workspace-connect--open-socket (name host port request filter sentinel log-scope)
  "Open a socket to HOST:PORT as process NAME and send REQUEST on it.
FILTER receives raw response bytes and SENTINEL every status change.
Returns the process, or nil when the connect never happened at all.

This IS the one external-boundary wrapper of connect.el: every Connect
exchange, unary or streaming, dials here and nowhere else.  Registered in
`zettel-workspace--external-boundary-functions' (core.el) so the batch
harness's guard fails any test that reaches a real listener.

THE CONNECT IS BLOCKING, AND THAT IS THE POINT.  The peer is the daemon's
own loopback listener: connecting to it costs a fraction of a
millisecond, and it either lands or is refused on the spot -- there is no
network in between to stall on.  What a non-blocking connect costs
instead is not latency but RE-ENTRANCY, and that is a correctness
problem, not a tuning one.  A `:nowait' dial has to wait for the
connection somewhere before it can write, and every way of waiting --
`accept-process-output', or the 20ms retry Emacs itself does when the
write gets EAGAIN -- runs the event loop.  These dials happen INSIDE
PROCESS FILTERS: daemon-link attaches a successor from the `WatchDaemon'
filter.  Running the event loop from inside a filter cost the handover
its `transferred' pushes outright -- the outgoing daemon pushed them, the
sockets were open, and Emacs never delivered a byte of them, so no
workspace was ever adopted and the successor was never promoted.

THE REQUEST IS WRITTEN IN CALLER ORDER, before this returns, so two
exchanges started one after the other reach the daemon in that order --
which is what a prompt queue replaying its held prompts oldest first
depends on.

A connect the kernel refuses, and a write that cannot be issued, are NOT
swallowed: each is logged at ERROR here and handed to SENTINEL as the
death it is.

THEY ARE HANDED OVER ASYNCHRONOUSLY, THOUGH, and deliberately.  A caller
told its exchange had already failed before this function returned would
be answered before the stream it is opening exists to be closed, and out
of the middle of its own constructor.  A death is delivered on the next
turn of the event loop instead, exactly where every other death arrives
from."
  (let ((process nil)
        (refusal nil))
    (condition-case err
        (setq process
              (make-network-process ;; ALLOW-EXTERNAL-BOUNDARY
               :name name
               :host host
               :service port
               :coding 'binary
               :noquery t
               :filter filter
               :sentinel #'ignore))
      (error
       (setq refusal (zettel-workspace-connect--record-dial-failed log-scope name host port err))))
    (when process
      (condition-case err
          (process-send-string process request)
        (error
         (setq refusal (zettel-workspace-connect--record-send-failed log-scope name err))
         (zettel-workspace-connect--close-socket process))))
    (if (process-live-p process)
        (set-process-sentinel process sentinel)
      (let ((event (or refusal (format "%s" (and process (process-status process))))))
        (run-at-time 0 nil (lambda () (funcall sentinel process event)))))
    process))

(defun zettel-workspace-connect--detach-sentinel (process)
  "Detach PROCESS's sentinel so a teardown cannot re-deliver into it.

CALLED FIRST BY EVERY TERMINAL SENTINEL BRANCH HERE, and that ordering is
the whole point.  A terminal branch that tears its exchange down can move
the very process whose sentinel is running RIGHT NOW, and `status_notify'
then runs that sentinel again: the branch sees a dead process a second
time, tears down a second time, and recurses — an unbounded stack with no
Lisp error and no log record, because the recursion happens before the
branch reaches any logging.  That is the `SPC .' hang.

Detaching before the teardown makes the re-entry UNREPRESENTABLE rather
than merely unlikely: the re-delivered status reaches `ignore'.  It is
also correct on its own terms — a terminal branch has, by definition,
nothing left to hear from its process."
  (when (processp process)
    (set-process-sentinel process #'ignore)))


;;;; ---- Connection ----

(cl-defstruct (zettel-workspace-connect-connection
               (:constructor zettel-workspace-connect-connection-create)
               (:copier nil))
  "A logical connection to one daemon listener.
Connect is stateless per exchange, so this object owns no socket: it owns
the ADDRESS every exchange dials, the open STREAMS started on it (so a
link teardown can cancel them all), and the ALIVE-P flag that refuses new
work after teardown."
  (address nil :type string)
  (streams nil :type list)
  (alive-p t))

(defun zettel-workspace-connect-connection-at-p (conn address)
  "Return non-nil when CONN is a connection to the daemon at ADDRESS.
A nil CONN is at no address.  THE ONE SPELLING of \"does this connection
stand at that address\", so no caller hand-rolls the nil guard."
  (and conn (equal address (zettel-workspace-connect-connection-address conn)) t))

(defun zettel-workspace-connect-open (address)
  "Return a connection object for the daemon listening at ADDRESS.
ADDRESS is the `HOST:PORT' string read from `daemon.addr'.  Opens no
socket: Connect exchanges each dial their own, and this object is the
address plus the bookkeeping of the streams standing on it."
  (unless (and (stringp address)
               (string-match-p zettel-workspace-connect--address-regexp address))
    (zettel-workspace--error '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.open-invalid-address address={address}" :address (prin1-to-string address))
    (signal 'zettel-workspace-connect-error
            (list (zettel-workspace-connect--failure
                   :malformed-addr (format "invalid daemon address: %S" address)))))
  (zettel-workspace--info '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.open address={address}" :address (prin1-to-string address))
  (zettel-workspace-connect-connection-create :address address))

(defun zettel-workspace-connect-close (conn)
  "Mark CONN dead and cancel every stream still standing on it.
Each cancelled stream's ON-CLOSE runs with `(:cancelled)' — a client-side
close is never an error."
  (zettel-workspace--info '(:zettel-workspace-central "the daemon address and connection lifecycle span workspaces") "elisp.connect.close address={address} streams={streams}"
                    :address (prin1-to-string (zettel-workspace-connect-connection-address conn))
                    :streams (length (zettel-workspace-connect-connection-streams conn)))
  (setf (zettel-workspace-connect-connection-alive-p conn) nil)
  (dolist (stream (copy-sequence (zettel-workspace-connect-connection-streams conn)))
    (zettel-workspace-connect-stream-cancel stream))
  (setf (zettel-workspace-connect-connection-streams conn) nil))

(defun zettel-workspace-connect--check-alive (conn method log-scope)
  "Signal `zettel-workspace-connect-error' when CONN is closed, naming METHOD."
  (unless (zettel-workspace-connect-connection-alive-p conn)
    (zettel-workspace--error log-scope "elisp.connect.call-on-closed-connection method={method} address={address}"
                       :method (prin1-to-string method) :address (prin1-to-string (zettel-workspace-connect-connection-address conn)))
    (signal 'zettel-workspace-connect-error
            (list (zettel-workspace-connect--failure
                   :transport
                   (format "connection to %s is closed"
                           (zettel-workspace-connect-connection-address conn)))))))

;;;; ---- Unary ----

(defun zettel-workspace-connect--drain (process)
  "Read whatever PROCESS\='s socket already holds, running no timer.
An answer that reached the socket while the loop was held is read here, so
a bound deciding the call is never decided ahead of an answer that already
arrived: Emacs runs due timers before it reads process output, so a timer
due across a stall would otherwise run first.  An integer JUST-THIS-ONE
reads PROCESS alone and runs no timer, so no other exchange is serviced
from inside the bound\='s timer."
  (accept-process-output process 0 nil 1))

(defun zettel-workspace-connect--hand-over-response (log-scope method on-response value)
  "Hand the parsed answer VALUE of METHOD to ON-RESPONSE, containing any error.
The unary counterpart of a stream's push handover
(`zettel-workspace-connect--dispatch-push'): an ON-RESPONSE that itself signals
is
caught HERE and recorded at ERROR under LOG-SCOPE with the answer in
context.  The exchange has already settled as a response, so ON-FAILURE is
never run for it -- exactly one of the two runs -- and the signal does not
escape into the process sentinel, where Emacs would only echo it."
  (condition-case err
      (funcall on-response value)
    (error
     (zettel-workspace--error log-scope "elisp.connect.response-handler-error method={method} error={error} response={response}"
                        :method (prin1-to-string method) :error (prin1-to-string err)
                        :response (zettel-workspace--log-excerpt (prin1-to-string value))))))

(cl-defun zettel-workspace-connect-unary (conn method json-string
                                         &key on-response on-failure timeout)
  "POST JSON-STRING to METHOD on CONN and answer asynchronously.
METHOD is the bare rpc name, e.g. \"RegisterWorkspace\".  ON-RESPONSE
receives the parsed response alist on HTTP 200.  ON-FAILURE receives a
failure plist (see `zettel-workspace-connect--failure') for a Connect error, a
transport failure, a timeout, or a 200 whose body will not parse.  Exactly
one of the two runs, exactly once.  TIMEOUT defaults to
`zettel-workspace-connect-unary-timeout-seconds'; the keyword `:none' arms no
timer at all, for a call whose answer legitimately waits on work of unbounded
length -- a dropped connection still ends it, through the sentinel, so a dead
daemon is a transport failure and never a call left hanging.  Nothing is
ever retried here; retry policy belongs to the caller that knows whether
the call is idempotent.  Returns the socket process."
  (let ((log-scope
         (zettel-workspace--capture-log-scope
          '(:zettel-workspace-context "an unscoped transport exchange is process-wide"))))
    (zettel-workspace-connect--check-alive conn method log-scope)
    (let* ((address (zettel-workspace-connect-connection-address conn))
         (host-port (zettel-workspace-connect--split-address address))
         (request-id (zettel-workspace-connect--mint-request-id))
         (request (zettel-workspace-connect--request-bytes
                   address method zettel-workspace-connect--unary-content-type
                   (encode-coding-string json-string 'utf-8 t)
                   request-id))
         (reader (zettel-workspace-connect--reader-create))
         (body "")
         (settled nil)
         (timed-out nil)
         (timer nil)
         (process nil))
    (cl-labels
        ((settle (kind value)
           (unless settled
             (setq settled t)
             (when timer (cancel-timer timer) (setq timer nil))
             (pcase kind
               (:response
                (zettel-workspace--log log-scope "elisp.connect.unary-response method={method} address={address} request-id={request_id}"
                                 :method (prin1-to-string method) :address (prin1-to-string address) :request_id (prin1-to-string request-id))
                (when on-response
                  (zettel-workspace-connect--hand-over-response log-scope method on-response value)))
               (:failure
                (zettel-workspace--warn log-scope "elisp.connect.unary-failure method={method} address={address} detail={detail} request-id={request_id}"
                                  :method (prin1-to-string method) :address (prin1-to-string address) :detail (prin1-to-string value) :request_id (prin1-to-string request-id))
                (when on-failure (funcall on-failure value)))))))
      (zettel-workspace--log log-scope "elisp.connect.unary-send method={method} address={address} bytes={bytes} request-id={request_id}"
                       :method (prin1-to-string method) :address (prin1-to-string address) :bytes (string-bytes json-string) :request_id (prin1-to-string request-id))
      (setq process
            (zettel-workspace-connect--open-socket
             (format "zettel-workspace-connect-%s" method)
             (car host-port) (cdr host-port) request
             (zettel-workspace-stall-culprit-wrap
              'process-filter method
              (lambda (proc chunk)
               (setq body (concat body (zettel-workspace-connect--reader-feed reader chunk)))
               ;; A WHOLE BODY IS THE ANSWER.  The framing said how long the
               ;; body is, so the exchange need not wait on the peer's close
               ;; to hand it over; a framing breach ends it here just as
               ;; promptly, and the sentinel below names it.
               (when (or (zettel-workspace-connect--reader-breach reader)
                         (zettel-workspace-connect--reader-complete-p reader))
                 (zettel-workspace-connect--close-socket proc))))
             (zettel-workspace-stall-culprit-wrap
              'process-sentinel method
              (lambda (proc event)
               (unless (process-live-p proc)
                 (zettel-workspace-connect--detach-sentinel proc)
                 (let ((status (zettel-workspace-connect--reader-status reader))
                       (breach (zettel-workspace-connect--reader-breach reader)))
                   (cond
                    (timed-out
                     (settle :failure
                             (zettel-workspace-connect--failure
                              :timeout
                              (format "%s timed out after %ss" method
                                      (or timeout zettel-workspace-connect-unary-timeout-seconds)))))
                    (breach
                     (settle :failure
                             (zettel-workspace-connect--failure
                              :transport (format "%s: %s" method breach)
                              :status status)))
                    ((null status)
                     (settle :failure
                             (zettel-workspace-connect--undelivered-failure
                              method address proc event)))
                    ;; A DECLARED LENGTH THE PEER DID NOT DELIVER IS A DROP,
                    ;; not a body.  Parsing what arrived would turn a severed
                    ;; connection into an unrelated `malformed' complaint
                    ;; about JSON, and a truncation that happened to parse
                    ;; into a silent partial answer.
                    ((zettel-workspace-connect--reader-truncated-p reader)
                     (settle :failure
                             (zettel-workspace-connect--failure
                              :transport
                              (format "%s: connection dropped before the body completed (%s)"
                                      method (string-trim (or event "")))
                              :status status)))
                    ((= status 200)
                     (let ((parsed (condition-case err
                                       (list :ok (zettel-workspace-connect--parse-json body))
                                     (error (list :bad err)))))
                       (if (eq (car parsed) :ok)
                           (settle :response (cadr parsed))
                         (settle :failure
                                 (zettel-workspace-connect--failure
                                  :malformed
                                  (format "%s: unparsable 200 body (%S)" method (cadr parsed))
                                  :status status)))))
                    (t
                     (settle :failure
                             (zettel-workspace-connect--connect-error-detail status body))))))))
             log-scope))
      ;; A REFUSED CONNECT CAN ANSWER BEFORE THE DIAL RETURNS -- the kernel
      ;; refuses on the spot and the sentinel runs from inside the write.  An
      ;; exchange already settled must not arm a timer nothing will cancel.
      (when (eq timeout :none)
        (zettel-workspace--log log-scope "elisp.connect.unary-untimed method={method} address={address}"
                         :method (prin1-to-string method) :address (prin1-to-string address)))
      ;; THE BOUND COUNTS ONLY TURNS THE LOOP RAN.  Each run of the timer
      ;; counts its own wait, however late it ran, and arms the next while
      ;; any of the bound is left; the last first reads what the socket
      ;; already holds.  So time the loop could not run never times a call
      ;; out, and an answer that arrived during it is read, not lost.  The
      ;; last turn waits exactly what is left, so the count ends at zero.
      (unless (or settled (eq timeout :none))
        (cl-labels
            ((arm (left)
               (let ((wait (min left zettel-workspace-connect-unary-timeout-step)))
                 (setq timer
                       (run-at-time
                        wait nil
                        (lambda ()
                          (setq timer nil)
                          (when (process-live-p process)
                            (if (> (- left wait) 0)
                                (arm (- left wait))
                              (zettel-workspace-connect--drain process)
                              (expire))))))))
             (expire ()
               (when (process-live-p process)
                 (setq timed-out t)
                 ;; WHAT HAD ARRIVED SAYS WHICH SIDE LOST THE
                 ;; ANSWER: no status is a reply that never
                 ;; reached this socket, a status with a short
                 ;; body is one cut mid-way (2026-11-13: 14
                 ;; handover adoptions timed out though the
                 ;; daemon had answered them).
                 (zettel-workspace--warn log-scope "elisp.connect.unary-timeout method={method} address={address} status={status} received={received} request-id={request_id}"
                                   :method (prin1-to-string method) :address (prin1-to-string address)
                                   :status (prin1-to-string (zettel-workspace-connect--reader-status reader))
                                   :received (string-bytes body)
                                   :request_id (prin1-to-string request-id))
                 (delete-process process))))
          (arm (or timeout zettel-workspace-connect-unary-timeout-seconds))))
      process))))

(defun zettel-workspace-connect-unary-sync (conn method json-string &optional timeout)
  "Call METHOD on CONN with JSON-STRING and block for the answer.
Returns the parsed response alist, or signals `zettel-workspace-connect-error'
with the failure plist as its data.  Waits on process output rather than
sleeping, so timers (including the call's own timeout) keep running.

The wait samples at 2ms.  `accept-process-output' returns the instant any
process delivers, so the interval is only the floor under an answer that
arrives while nothing else is talking; at the 50ms it used to be, a
loopback round trip that takes about a millisecond still cost a whole
slot, and every synchronous call in the editor paid it."
  (let ((outcome nil)
        (log-scope
         (zettel-workspace--capture-log-scope
          '(:zettel-workspace-context "an unscoped transport exchange is process-wide"))))
    (zettel-workspace-connect-unary
     conn method json-string
     :timeout timeout
     :on-response (lambda (alist) (setq outcome (cons :response alist)))
     :on-failure (lambda (detail) (setq outcome (cons :failure detail))))
    ;; THE BACKSTOP COUNTS AS THE CALL'S OWN BOUND DOES: each turn of the
    ;; wait counts what it waited, but at most one step
    ;; (`zettel-workspace-connect-unary-timeout-step'), so a host sleep across the
    ;; wait leaves the call's own timer, not this, to decide it.
    (let ((left (+ (* 2 (or timeout zettel-workspace-connect-unary-timeout-seconds)) 1))
          (last (zettel-workspace--now)))
      (while (and (null outcome) (> left 0))
        (accept-process-output nil 0.002)
        (let ((now (zettel-workspace--now)))
          (setq left (- left (min (- now last) zettel-workspace-connect-unary-timeout-step))
                last now))))
    (cond
     ((null outcome)
      (zettel-workspace--error log-scope "elisp.connect.unary-sync-abandoned method={method}" :method (prin1-to-string method))
      (signal 'zettel-workspace-connect-error
              (list (zettel-workspace-connect--failure
                     :timeout (format "%s: no answer before the sync deadline" method)))))
     ((eq (car outcome) :response) (cdr outcome))
     (t (signal 'zettel-workspace-connect-error (list (cdr outcome)))))))

;;;; ---- Server streaming ----

(cl-defstruct (zettel-workspace-connect-stream
               (:constructor zettel-workspace-connect-stream-create)
               (:copier nil))
  "One standing server-streaming Connect call.
PROCESS is the socket, METHOD the bare rpc name, CONN the connection, and
LOG-SCOPE the concrete workspace or reasoned central marker captured when the
stream opened.  CANCELLED-P records a client-side cancel so the exit is
reported as `(:cancelled)' and not as a failure.  CLOSE-REASON holds the
outcome decided by a terminal envelope, so the sentinel reports what the
producer said rather than re-deriving it.  CLOSED-P makes ON-CLOSE run
exactly once, and OPENED-P makes ON-OPEN run exactly once.  PENDING holds
the frames read but not yet handled, oldest first, and DELIVERING-P marks a
delivery running (`zettel-workspace-connect--deliver-frames').  EXIT is the
close owed to a socket that ended under a running delivery, a function of no
arguments run once PENDING is empty (`zettel-workspace-connect--socket-ended')."
  (process nil)
  (method nil :type string)
  (conn nil)
  (log-scope nil)
  (on-push nil)
  (on-close nil)
  (on-open nil)
  (opened-p nil)
  (cancelled-p nil)
  (close-reason nil)
  (closed-p nil)
  (pending nil)
  (delivering-p nil)
  (exit nil))

(defun zettel-workspace-connect--end-frame-reason (method payload)
  "Return the ON-CLOSE outcome carried by terminal PAYLOAD of METHOD.
`{}' is `(:ended)'; an `error' object is `(:error DETAIL)'.  A payload
that will not parse is itself a transport failure — a producer that ends a
stream unintelligibly has not ended it cleanly.  The daemon a refused
stream names rides the frame\='s `metadata' object
\(`zettel-workspace-connect-refusal-address-key') and lands on DETAIL\='s
`:address'."
  (condition-case err
      (let* ((parsed (if (string-empty-p (string-trim payload))
                         nil
                       (zettel-workspace-connect--parse-json payload)))
             (error-object (alist-get 'error parsed)))
        (if (null error-object)
            (list :ended)
          (list :error
                (zettel-workspace-connect--failure
                 :http (or (alist-get 'message error-object)
                           (alist-get 'code error-object)
                           "stream ended with an error")
                 :code (alist-get 'code error-object)
                 :address (zettel-workspace-connect--metadata-value
                           (alist-get 'metadata parsed)
                           zettel-workspace-connect-refusal-address-key)))))
    (error
     (list :error
           (zettel-workspace-connect--failure
            :malformed
            (format "%s: unparsable end frame (%S)" method err))))))

(defun zettel-workspace-connect--dispatch-push (stream payload)
  "Parse PAYLOAD and hand it to STREAM's ON-PUSH, containing any error.
A push whose JSON will not parse is a transport-level breach: logged at
ERROR with the raw payload and dropped.  An ON-PUSH that itself signals is
caught HERE, at the filter boundary: the exception is logged at ERROR with
the payload in context and THE STREAM STAYS OPEN, because one bad reaction
must not tear down a standing subscription."
  (let ((method (zettel-workspace-connect-stream-method stream))
        (log-scope (zettel-workspace-connect-stream-log-scope stream)))
    (condition-case err
        (let ((parsed (zettel-workspace-connect--parse-json payload)))
          (condition-case push-err
              (funcall (zettel-workspace-connect-stream-on-push stream) parsed)
            (error
             (zettel-workspace--error log-scope "elisp.connect.push-handler-error method={method} error={error} payload={payload}"
                                :method (prin1-to-string method) :error (prin1-to-string push-err) :payload (prin1-to-string payload)))))
      (error
       (zettel-workspace--error log-scope "elisp.connect.push-unparsable method={method} error={error} payload={payload}"
                          :method (prin1-to-string method) :error (prin1-to-string err) :payload (prin1-to-string payload))))))

(defun zettel-workspace-connect--deliver-frames (stream frames)
  "Hand FRAMES, read off STREAM's socket in order, to STREAM one at a time.
EVERY FRAME IS HANDLED ONLY AFTER THE ONE BEFORE IT RETURNED.  A handler
that runs the event loop (`accept-process-output' under a synchronous
call, or anything that waits on one) runs this stream's own filter again
from inside itself, and a frame handled there would overtake the frame
still being handled: a roster push applied before the push it is based on
had recorded its revision (2026-12-15: revision 163 met a roster still
holding 161 while 162 was mid-apply).  So a delivery that finds one
already running only queues its FRAMES on PENDING, and the running one
hands them over, in order, once its own frame returns.  The order of
delivery is the order of arrival, whatever the handlers do.

THE SOCKET'S OWN END COMES AFTER EVERY FRAME READ BEFORE IT: a socket that
ended under this delivery left its close on EXIT, run here once PENDING is
empty, a handler that left by a throw included."
  (setf (zettel-workspace-connect-stream-pending stream)
        (append (zettel-workspace-connect-stream-pending stream) frames))
  (if (zettel-workspace-connect-stream-delivering-p stream)
      (when frames
        (zettel-workspace--log (zettel-workspace-connect-stream-log-scope stream)
                         "elisp.connect.frames-queued method={method} frames={frames} pending={pending}"
                         :method (prin1-to-string (zettel-workspace-connect-stream-method stream))
                         :frames (length frames)
                         :pending (length (zettel-workspace-connect-stream-pending stream))))
    (setf (zettel-workspace-connect-stream-delivering-p stream) t)
    (unwind-protect
        (while (zettel-workspace-connect-stream-pending stream)
          (zettel-workspace-connect--handle-frame
           stream (pop (zettel-workspace-connect-stream-pending stream))))
      (setf (zettel-workspace-connect-stream-delivering-p stream) nil)
      (when-let ((exit (zettel-workspace-connect-stream-exit stream)))
        (if (zettel-workspace-connect-stream-pending stream)
            ;; A handler left by a throw with frames still waiting, and a
            ;; dead socket reads nothing that would deliver them later.
            (zettel-workspace-connect--deliver-frames stream nil)
          (setf (zettel-workspace-connect-stream-exit stream) nil)
          (funcall exit))))))

(defun zettel-workspace-connect--socket-ended (stream close)
  "Run CLOSE, which closes STREAM for its socket's end, after its frames.
A handler that runs the event loop lets the sentinel run while frames read
before the socket ended still wait on PENDING, the end frame among them.
Closing there reported a stream that ended cleanly as one with no end frame,
and then dropped its frames as frames after the end (2026-12-23: a daemon's
announced exit read under the first roster push).  So CLOSE waits on EXIT
for the running delivery (`zettel-workspace-connect--deliver-frames').  A
cancelled stream delivers nothing more, so its CLOSE waits on nothing."
  (if (or (zettel-workspace-connect-stream-cancelled-p stream)
          (not (zettel-workspace-connect-stream-delivering-p stream)))
      (funcall close)
    (zettel-workspace--log (zettel-workspace-connect-stream-log-scope stream)
                     "elisp.connect.close-after-frames method={method} pending={pending}"
                     :method (prin1-to-string (zettel-workspace-connect-stream-method stream))
                     :pending (length (zettel-workspace-connect-stream-pending stream)))
    (setf (zettel-workspace-connect-stream-exit stream) close)))

(defun zettel-workspace-connect--handle-frame (stream frame)
  "Handle FRAME, one `(FLAGS . PAYLOAD)' envelope read off STREAM.
An end frame closes STREAM, a message frame is a push, and a frame read
after STREAM ended is never delivered: after the client\='s own cancel it is
a frame nobody asked for any more (DEBUG), and after its end frame it is
the producer contradicting itself (WARNING)."
  (let ((method (zettel-workspace-connect-stream-method stream))
        (log-scope (zettel-workspace-connect-stream-log-scope stream)))
    (cond
     ;; A CANCEL STOPS DELIVERY AT ONCE, before its socket's sentinel has
     ;; closed the stream: the client asked for nothing more.
     ((zettel-workspace-connect-stream-cancelled-p stream)
      (zettel-workspace--log log-scope "elisp.connect.frame-after-cancel method={method} flags={flags}"
                       :method (prin1-to-string method) :flags (prin1-to-string (car frame))))
     ;; THE END FRAME IS THE END.  Anything after it is the producer
     ;; contradicting itself, never a push to deliver.
     ((zettel-workspace-connect-stream-closed-p stream)
      (zettel-workspace--warn log-scope "elisp.connect.frame-after-end method={method} flags={flags}"
                        :method (prin1-to-string method) :flags (prin1-to-string (car frame))))
     ((zettel-workspace-connect-envelope-end-frame-p (car frame))
      ;; ON-CLOSE runs HERE, from the frame that ended the stream, and not
      ;; from the sentinel: the producer has already said what happened, so
      ;; a consumer must not wait on a socket teardown to be told.  The
      ;; socket is closed straight after; the sentinel then finds the stream
      ;; closed and reports nothing again.
      (let ((reason (zettel-workspace-connect--end-frame-reason method (cdr frame))))
        (setf (zettel-workspace-connect-stream-close-reason stream) reason)
        (zettel-workspace-connect--close-stream stream reason)
        (zettel-workspace-connect--close-socket (zettel-workspace-connect-stream-process stream))))
     (t
      (zettel-workspace-connect--dispatch-push stream (cdr frame))))))

(defun zettel-workspace-connect--dispatch-open (stream)
  "Run STREAM's ON-OPEN once, the instant its HTTP 200 headers landed.
ACCEPTANCE IS THE HEADER BLOCK.  The daemon flushes response headers on
accept, so a 200 status is proof the subscription stands — before any
frame, and long before the first push a standing stream may never send.
A non-200 status and a death before any header block never reach here, so
a caller that keys its subscribed record on this is never told a refused
stream was accepted.  An ON-OPEN that itself signals is contained here, like
every other consumer callback at this boundary: it is logged at ERROR and
the stream stays open."
  (unless (zettel-workspace-connect-stream-opened-p stream)
    (setf (zettel-workspace-connect-stream-opened-p stream) t)
    (let ((method (zettel-workspace-connect-stream-method stream))
          (log-scope (zettel-workspace-connect-stream-log-scope stream)))
      (zettel-workspace--info log-scope "elisp.connect.stream-accepted method={method}" :method (prin1-to-string method))
      (when (zettel-workspace-connect-stream-on-open stream)
        (condition-case err
            (funcall (zettel-workspace-connect-stream-on-open stream))
          (error
           (zettel-workspace--error log-scope "elisp.connect.open-handler-error method={method} error={error}"
                              :method (prin1-to-string method) :error (prin1-to-string err))))))))

(defconst zettel-workspace-connect--handover-refusals '("transferring_away" "not_yet_adopted")
  "The refusal arms of a handover, which a stream's owner walks as a handover.")

(defun zettel-workspace-connect--metadata-value (metadata key)
  "Return KEY\='s value in an end frame\='s METADATA object, or nil.
METADATA maps a header name to a list of values (connect-go\='s
`http.Header'); a key it does not hold, or holds with no value, answers
nil.  A key held with SEVERAL values is a producer breach: the daemon sets
each refusal key once, so it signals rather than picking one, and the end
frame is read as malformed (`zettel-workspace-connect--end-frame-reason')."
  (let ((values (alist-get (intern key) metadata)))
    (pcase values
      ('nil nil)
      (`(,value) (and (stringp value) (not (string-empty-p value)) value))
      (_ (error "End frame metadata %s holds %S, want one value" key values)))))

(defun zettel-workspace-connect-refusal-address (detail)
  "Return the daemon address a refused stream\='s DETAIL names, or nil."
  (plist-get detail :address))

(defun zettel-workspace-connect-refused-arm (detail)
  "Return the arm a daemon's refused stream open named in DETAIL, or nil.
A Watch* rpc has no `<Rpc>Error' message: its refusal IS the closed
transport, whose message names the arm (the daemon's `TransportClosed':
\"<rpc> closed the stream: <arm>: <reason>\")."
  (let ((message (plist-get detail :message)))
    (and (stringp message)
         (string-match "closed the stream: \\([a-z_]+\\): " message)
         (match-string 1 message))))

(defun zettel-workspace-connect--close-stream (stream outcome)
  "Run STREAM's ON-CLOSE with OUTCOME once, and forget the stream.
OUTCOME is `(:cancelled)', `(:ended)', or `(:error DETAIL)'."
  (unless (zettel-workspace-connect-stream-closed-p stream)
    (setf (zettel-workspace-connect-stream-closed-p stream) t)
    (let ((conn (zettel-workspace-connect-stream-conn stream))
          (method (zettel-workspace-connect-stream-method stream))
          (log-scope (zettel-workspace-connect-stream-log-scope stream)))
      (when conn
        (setf (zettel-workspace-connect-connection-streams conn)
              (delq stream (zettel-workspace-connect-connection-streams conn))))
      (pcase (car outcome)
        (:cancelled (zettel-workspace--info log-scope "elisp.connect.stream-cancelled method={method}" :method (prin1-to-string method)))
        (:ended (zettel-workspace--info log-scope "elisp.connect.stream-ended method={method}" :method (prin1-to-string method)))
        (:error
         (let ((arm (zettel-workspace-connect-refused-arm (cadr outcome))))
           ;; A HANDOVER REFUSAL IS THE CONTRACT'S ANSWER, NOT A FAILURE: the
           ;; stream's owner walks it onto the daemon that serves the
           ;; workspace, and judges it there.  At ERROR here, every Emacs that
           ;; started during a rollout wrote one per workspace (2026-10-26:
           ;; 45 at one start).
           (if (member arm zettel-workspace-connect--handover-refusals)
               (zettel-workspace--info log-scope "elisp.connect.stream-refused-handover method={method} arm={arm} detail={detail}"
                                 :method (prin1-to-string method) :arm arm :detail (prin1-to-string (cadr outcome)))
             (zettel-workspace--error log-scope "elisp.connect.stream-error method={method} detail={detail}"
                                :method (prin1-to-string method) :detail (prin1-to-string (cadr outcome)))))))
      (when (zettel-workspace-connect-stream-on-close stream)
        (condition-case err
            (funcall (zettel-workspace-connect-stream-on-close stream) outcome)
          (error
           (zettel-workspace--error log-scope "elisp.connect.close-handler-error method={method} error={error} outcome={outcome}"
                              :method (prin1-to-string method) :error (prin1-to-string err) :outcome (prin1-to-string outcome))))))))

(defun zettel-workspace-connect-stream (conn method json-string on-push on-close
                                      &optional on-open)
  "Open server-streaming METHOD on CONN with request JSON-STRING.
ON-OPEN, when given, is called with no arguments exactly once, the moment
the response header block parses as HTTP 200 — the instant the stream was
ACCEPTED, before any frame.  It never runs for a non-200 status and never
for a transport death that happened before any headers arrived.
ON-PUSH receives each pushed message as a parsed alist.  ON-CLOSE receives
`(:cancelled)' when the client cancelled, `(:ended)' when the producer
sent a clean terminal envelope, or `(:error DETAIL)' when the terminal
envelope carried an error, the HTTP exchange failed, or the producer died
without a terminal envelope at all.  A standing stream's `(:ended)' is a
failure to ITS caller; the transport reports what happened and judges
nothing.  Returns the stream object."
  (let ((log-scope
         (zettel-workspace--capture-log-scope
          '(:zettel-workspace-context "an unscoped transport exchange is process-wide"))))
    (zettel-workspace-connect--check-alive conn method log-scope)
    (let* ((address (zettel-workspace-connect-connection-address conn))
         (host-port (zettel-workspace-connect--split-address address))
         (request (zettel-workspace-connect--request-bytes
                   address method zettel-workspace-connect--stream-content-type
                   (zettel-workspace-connect-envelope-encode 0 json-string)))
         (reader (zettel-workspace-connect--reader-create))
         (parser (zettel-workspace-connect-envelope-parser-create))
         (error-body "")
         (stream (zettel-workspace-connect-stream-create
                  :method method :conn conn :on-push on-push :on-close on-close
                  :on-open on-open :log-scope log-scope)))
    (zettel-workspace--info log-scope "elisp.connect.stream-open method={method} address={address}" :method (prin1-to-string method) :address (prin1-to-string address))
    ;; REGISTERED BEFORE IT IS DIALED.  A refused connect answers from inside
    ;; the dial, so a stream registered afterwards would be pushed onto the
    ;; connection by a call whose own close had already taken it off.
    (push stream (zettel-workspace-connect-connection-streams conn))
    (setf (zettel-workspace-connect-stream-process stream)
          (zettel-workspace-connect--open-socket
           (format "zettel-workspace-connect-stream-%s" method)
           (car host-port) (cdr host-port) request
           (zettel-workspace-stall-culprit-wrap
            'process-filter method
            (lambda (proc chunk)
             (let ((bytes (zettel-workspace-connect--reader-feed reader chunk))
                   (status (zettel-workspace-connect--reader-status reader)))
               (cond
                ;; A FRAMING BREACH IS NOT A STREAM.  Decoding past an
                ;; unreadable chunk header would invent frames; the socket
                ;; goes and the sentinel names the breach.
                ((zettel-workspace-connect--reader-breach reader)
                 (zettel-workspace-connect--close-socket proc))
                ((null status) nil)
                ((/= status 200)
                 (setq error-body (concat error-body bytes))
                 (when (zettel-workspace-connect--reader-complete-p reader)
                   (zettel-workspace-connect--close-socket proc)))
                (t
                 (zettel-workspace-connect--dispatch-open stream)
                 (zettel-workspace-connect--deliver-frames
                  stream (zettel-workspace-connect-envelope-feed parser bytes))
                 ;; A body the framing declared WHOLE ends the response even
                 ;; when no end frame came with it; the sentinel below calls
                 ;; that what it is.
                 (when (zettel-workspace-connect--reader-complete-p reader)
                   (zettel-workspace-connect--close-socket proc)))))))
           (zettel-workspace-stall-culprit-wrap
            'process-sentinel method
            (lambda (proc event)
             (unless (process-live-p proc)
               (zettel-workspace-connect--detach-sentinel proc)
               (zettel-workspace-connect--socket-ended
                stream
                (lambda ()
                  (let ((status (zettel-workspace-connect--reader-status reader))
                        (breach (zettel-workspace-connect--reader-breach reader))
                        (reason (zettel-workspace-connect-stream-close-reason stream)))
                    (zettel-workspace-connect--close-stream
                     stream
                     (cond
                      (reason reason)
                      ((zettel-workspace-connect-stream-cancelled-p stream) (list :cancelled))
                      (breach
                       (list :error
                             (zettel-workspace-connect--failure
                              :transport (format "%s: %s" method breach)
                              :status status)))
                      ((null status)
                       (list :error
                             (zettel-workspace-connect--undelivered-failure
                              method address proc event)))
                      ((/= status 200)
                       (list :error
                             (zettel-workspace-connect--connect-error-detail status error-body)))
                      (t
                       (list :error
                             (zettel-workspace-connect--failure
                              :no-end-frame
                              (format "%s: producer closed without an end frame" method))))))))))))
           log-scope))
    stream)))

(defun zettel-workspace-connect-stream-cancel (stream)
  "Cancel STREAM.  Cancelling IS the graceful close of a Connect stream.
Closes the socket; the sentinel then runs ON-CLOSE with `(:cancelled)'.
Never an error, and idempotent — a stream already closed is left alone."
  (unless (zettel-workspace-connect-stream-closed-p stream)
    (setf (zettel-workspace-connect-stream-cancelled-p stream) t)
    (zettel-workspace--log (zettel-workspace-connect-stream-log-scope stream)
                     "elisp.connect.stream-cancel method={method}"
                     :method (prin1-to-string (zettel-workspace-connect-stream-method stream)))
    (let ((proc (zettel-workspace-connect-stream-process stream)))
      (if (process-live-p proc)
          (delete-process proc)
        (zettel-workspace-connect--close-stream stream (list :cancelled))))))

(provide 'connect)

;;; connect.el ends here
