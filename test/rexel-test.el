;;; rexel-test.el --- Tests for rexel -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of what needs no server: the stream parsing, the handling of
;; server addresses, and the connection logic with WebSockets stubbed
;; and timers run by hand.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rexel)

;; The commands check for ghostel's native module, which these tests run
;; without.
(fset 'ghostel-ensure-module #'ignore)

(defun rexel-test--record (tag payload)
  "Return a snapshot record with TAG and PAYLOAD, CRC left zero."
  (concat (unibyte-string (logand tag #xff) (ash tag -8)
                          (logand (length payload) #xff)
                          (logand (ash (length payload) -8) #xff)
                          (logand (ash (length payload) -16) #xff)
                          (logand (ash (length payload) -24) #xff)
                          0 0 0 0)
          payload))

(defconst rexel-test--snapshot
  (concat "GHOSTSNP\1\0"
          (rexel-test--record 1 (make-string 300 ?x))
          (rexel-test--record 5 "")
          (rexel-test--record 6 ""))
  "A fake snapshot: envelope, one 300-byte record, READY, FINISH.")

(ert-deftest rexel-test-snapshot-walk ()
  (let ((len (length rexel-test--snapshot)))
    (should (equal (list t len) (rexel--snapshot-walk rexel-test--snapshot 10)))
    (should (equal (list t len) (rexel--snapshot-walk
                                 (concat rexel-test--snapshot "live bytes") 10)))
    ;; Stops at the start of the incomplete 300-byte record.
    (should (equal '(nil 10 310) (rexel--snapshot-walk
                                  (substring rexel-test--snapshot 0 100) 10)))
    ;; Its header is cut off.
    (should (equal '(nil 10 10) (rexel--snapshot-walk
                                 (substring rexel-test--snapshot 0 15) 10)))
    ;; FINISH header seen but a byte short of complete.
    (should (equal (list nil (- len 10) 10)
                   (rexel--snapshot-walk (substring rexel-test--snapshot 0 -1) 10)))
    (should-error (rexel--snapshot-walk
                   (concat (make-string 10 ?e) (rexel-test--record 1 "")
                           (unibyte-string 1 0 0 0 0 #x20 0 0 0 0))
                   20))))

(ert-deftest rexel-test-snapshot-in-chunks ()
  (with-temp-buffer
    (let ((stream (concat rexel-test--snapshot "live"))
          restored live)
      (setq rexel--data-state 'snapshot rexel--stream (rexel--make-stream))
      (cl-letf (((symbol-function 'ghostel--restore-snapshot)
                 (lambda (_term s) (setq restored s)))
                ((symbol-function 'ghostel--apply-palette) #'ignore)
                ((symbol-function 'ghostel--apply-bold-config) #'ignore)
                ((symbol-function 'ghostel--set-size-with-cell-dims) #'ignore)
                ((symbol-function 'ghostel--invalidate) #'ignore)
                ((symbol-function 'rexel--sync-size) #'ignore)
                ((symbol-function 'rexel--on-live-bytes)
                 (lambda (b) (setq live b))))
        (dolist (range '((0 . 5) (5 . 50) (50 . 320) (320 . 335) (335 . nil)))
          (rexel--on-snapshot-bytes (substring stream (car range) (cdr range))))
        (should (equal rexel-test--snapshot restored))
        (should (equal "live" live))
        (should (eq 'live rexel--data-state))))))

(ert-deftest rexel-test-snapshot-rejects-other-streams ()
  (with-temp-buffer
    (setq rexel--data-state 'snapshot rexel--stream (rexel--make-stream))
    (rexel--on-snapshot-bytes "not a snapshot at all")
    (should (eq 'closed rexel--data-state))
    (should-not rexel--stream)))

(ert-deftest rexel-test-snapshot-ends-on-oversized-record ()
  (with-temp-buffer
    (setq rexel--data-state 'snapshot rexel--stream (rexel--make-stream))
    (rexel--on-snapshot-bytes (substring rexel-test--snapshot 0 100))
    (should (rexel--stream-snapshot rexel--stream))
    (rexel--on-snapshot-bytes
     (concat (substring rexel-test--snapshot 100 320)
             (unibyte-string 1 0 0 0 0 #x20 0 0 0 0)))
    (should (eq 'closed rexel--data-state))
    (should-not rexel--stream)))

(ert-deftest rexel-test-snapshot-restore-failure-ends-stream ()
  (with-temp-buffer
    (setq rexel--data-state 'snapshot rexel--stream (rexel--make-stream))
    (cl-letf (((symbol-function 'ghostel--restore-snapshot)
               (lambda (&rest _) (error "Bad CRC"))))
      (rexel--on-snapshot-bytes rexel-test--snapshot))
    (should (eq 'closed rexel--data-state))))

(defconst rexel-test--marker "\e_rex1;42;")

(ert-deftest rexel-test-split-stream-plain ()
  (should (equal '(("hello") . "")
                 (rexel--split-stream "hello" rexel-test--marker))))

(ert-deftest rexel-test-split-stream-message ()
  (should (equal '(("a" (message . "{\"type\":\"resize\"}") "b") . "")
                 (rexel--split-stream
                  (concat "a" rexel-test--marker "{\"type\":\"resize\"}\e\\b")
                  rexel-test--marker))))

(ert-deftest rexel-test-split-stream-wrong-nonce-passes-through ()
  (should (equal '(("\e_rex1;7;{}\e\\") . "")
                 (rexel--split-stream "\e_rex1;7;{}\e\\" rexel-test--marker))))

(ert-deftest rexel-test-split-stream-holds-partial-marker ()
  (should (equal '(("out") . "\e_re")
                 (rexel--split-stream "out\e_re" rexel-test--marker)))
  (should (equal '(("out") . "\e")
                 (rexel--split-stream "out\e" rexel-test--marker)))
  ;; A kitty APC is not a prefix of the marker beyond ESC _.
  (should (equal '(("\e_Gf=100") . "")
                 (rexel--split-stream "\e_Gf=100" rexel-test--marker))))

(ert-deftest rexel-test-split-stream-holds-unterminated-message ()
  (pcase-let ((`(,items . ,pending)
               (rexel--split-stream (concat "x" rexel-test--marker "{\"ty")
                                    rexel-test--marker)))
    (should (equal '("x") items))
    (should (equal (concat rexel-test--marker "{\"ty") pending))
    ;; Completing it on the next chunk yields the message.
    (should (equal '((message . "{\"type\":\"theme\"}") "y")
                   (car (rexel--split-stream (concat pending "pe\":\"theme\"}\e\\y")
                                             rexel-test--marker))))))

(ert-deftest rexel-test-split-stream-passes-overlong-message ()
  (let ((data (concat rexel-test--marker (make-string rexel--max-message-bytes ?j))))
    (should (equal (cons (list data) "")
                   (rexel--split-stream data rexel-test--marker)))
    ;; At the limit it is still held back.
    (setq data (substring data 0 rexel--max-message-bytes))
    (should (equal (cons nil data)
                   (rexel--split-stream data rexel-test--marker)))))

(ert-deftest rexel-test-old-stream-is-ignored ()
  (with-temp-buffer
    (let ((stream (rexel--make-stream)))
      (setq rexel--data-state 'snapshot rexel--stream stream)
      (rexel--on-data (current-buffer) (rexel--make-stream) "not a snapshot at all")
      (rexel--on-data-close (current-buffer) (rexel--make-stream))
      (should (eq 'snapshot rexel--data-state))
      (should (eq stream rexel--stream)))))

(ert-deftest rexel-test-welcome-reads-nonce ()
  (with-temp-buffer
    (setq rexel--data-state 'welcome rexel--stream (rexel--make-stream))
    (rexel--on-welcome (concat (unibyte-string #x81) (make-string 16 ?t)
                               (unibyte-string 0 0 0 1 0 0 0)
                               (unibyte-string 2 1 0 0 0 0 0 0)))
    (should (eq rexel--data-state 'snapshot))
    (should (equal "\e_rex1;258;" (rexel--stream-marker rexel--stream)))))

(defun rexel-test--welcome (token)
  "Return a WELCOME carrying TOKEN and channel nonce 258."
  (concat (unibyte-string #x81) token (unibyte-string 0 0 0 1 0 0 0)
          (unibyte-string 2 1 0 0 0 0 0 0)))

(ert-deftest rexel-test-dropped-stream-resumes ()
  (rexel-test--with-fake-conn _sent
    (let ((ws (rexel-test--ws)) hello)
      (unwind-protect
          (cl-letf (((symbol-function 'rexel--ws-open)
                     (lambda (_endpoint _path _protocol on-open &rest _)
                       (funcall on-open ws) ws))
                    ((symbol-function 'websocket-send)
                     (lambda (_ws frame) (setq hello (websocket-frame-payload frame))))
                    ((symbol-function 'rexel--on-live-bytes) #'ignore))
            (setq rexel--data-state 'welcome rexel--stream (rexel--make-stream))
            (let ((s rexel--stream))
              (rexel--on-welcome (rexel-test--welcome (make-string 16 ?t)))
              (setq rexel--data-state 'live)
              (rexel--on-data (current-buffer) s (make-string 300 ?x))
              (rexel--on-data-close (current-buffer) s)
              (should (eq rexel--data-state 'welcome))
              (should (equal hello (concat (unibyte-string 2) (make-string 16 ?t)
                                           (unibyte-string 44 1 0 0 0 0 0 0))))
              (rexel--on-data (current-buffer) s (rexel-test--welcome (make-string 16 ?u)))
              (should (eq rexel--data-state 'live))
              (should (equal (make-string 16 ?u) (rexel--stream-token s)))
              (should (= 300 (rexel--stream-received s)))
              ;; A connection that drops before its WELCOME ends the stream.
              (rexel--on-data-close (current-buffer) s)
              (rexel--on-data-close (current-buffer) s)
              (should (eq rexel--data-state 'closed))))
        (rexel-test--ws-delete ws)))))

(ert-deftest rexel-test-stream-drops-what-a-closed-connection-left ()
  ;; One read brings the WELCOME of a resume and output.  The connection
  ;; drops while the WELCOME is handled, and the stream resumes on a new
  ;; one before websocket.el hands over the output.
  (rexel-test--with-fake-conn _sent
    (let (wss closers live)
      (unwind-protect
          (cl-letf (((symbol-function 'rexel--open-data-ws)
                     (lambda (_protocol _hello on-message on-close &rest _)
                       (let ((ws (rexel-test--ws)))
                         (setf (websocket-on-message ws) on-message)
                         (push ws wss)
                         (push on-close closers)
                         ws)))
                    ((symbol-function 'rexel--on-live-bytes)
                     (lambda (bytes) (push bytes live)))
                    ((symbol-function 'rexel--fetch-status) #'ignore)
                    ((symbol-function 'rexel--sync-theme) #'ignore)
                    ((symbol-function 'rexel--sync-size)
                     (lambda (&rest _)
                       (let ((ws (car (last wss))))
                         (when (process-live-p (websocket-conn ws))
                           (delete-process (websocket-conn ws))
                           (setf (websocket-ready-state ws) 'closed)
                           (funcall (car (last closers)) ws))))))
            (setq rexel--data-state 'live rexel--stream (rexel--make-stream))
            (setf (rexel--stream-token rexel--stream) (make-string 16 ?t))
            (rexel--resume-stream)
            (rexel--ws-filter
             (websocket-conn (car wss))
             (concat (rexel-test--frame 2 (rexel-test--welcome (make-string 16 ?u)))
                     (rexel-test--frame 2 "output")))
            (should (= 2 (length wss)))
            (should (eq rexel--data-state 'welcome))
            (should (eq (car wss) (rexel--stream-ws rexel--stream)))
            (should-not live)
            (should (= 0 (rexel--stream-received rexel--stream))))
        (mapc #'rexel-test--ws-delete wss)))))

(defvar rexel-test--native-received 0
  "What the stand-in for `ghostel-stream-received' returns.")

(defmacro rexel-test--with-native-streams (calls &rest body)
  "Run BODY in a block buffer whose streams ghostel would read.
ghostel's stream functions are stand-ins whose calls collect in CALLS as
\(FUNCTION . ARGUMENTS), newest first.  The server is at a Unix socket,
and `rexel--open-ws-stream' is recorded too."
  (declare (indent 1))
  `(rexel-test--with-fake-conn _sent
     (let ((,calls nil)
           (rexel-test--native-received 0)
           (rexel--native-stream-error nil)
           (inhibit-message t))
       (setf (rexel--conn-endpoint rexel--conn) "/run/rex.sock")
       (cl-letf (((symbol-function 'ghostel-open-stream)
                  (lambda (&rest args) (push (cons 'open args) ,calls)))
                 ((symbol-function 'ghostel-stream-accept)
                  (lambda (&optional marker) (push (list 'accept marker) ,calls)))
                 ((symbol-function 'ghostel-stream-received)
                  (lambda () rexel-test--native-received))
                 ((symbol-function 'ghostel-stream-probe)
                  (lambda () (push (list 'probe) ,calls)))
                 ((symbol-function 'ghostel-close-stream)
                  (lambda () (push (list 'close) ,calls)))
                 ((symbol-function 'rexel--open-ws-stream)
                  (lambda (hello) (push (list 'ws hello) ,calls)))
                 ((symbol-function 'rexel--fetch-status)
                  (lambda (&optional prune) (push (list 'status prune) ,calls)))
                 ((symbol-function 'rexel--sync-theme) #'ignore)
                 ((symbol-function 'rexel--sync-size) #'ignore))
         (setq rexel--data-state 'welcome rexel--stream (rexel--make-stream))
         ,@body))))

(defun rexel-test--native-event (calls event &optional data)
  "Hand EVENT with DATA to the handler of the newest stream opened in CALLS."
  (funcall (nth 5 (assq 'open calls)) event data))

(defun rexel-test--native-accepts (calls)
  "Return the markers the streams in CALLS were accepted with, oldest first."
  (nreverse (mapcar #'cadr (seq-filter (lambda (call) (eq (car call) 'accept))
                                       calls))))

(ert-deftest rexel-test-native-stream-dials-the-endpoint ()
  (rexel-test--with-native-streams calls
    (rexel--open-stream "hello")
    (pcase-let ((`(open ,endpoint ,resource ,protocol ,hello ,_handler . ,keys)
                 (car calls)))
      (should (equal endpoint "/run/rex.sock"))
      (should (equal resource "/api/data"))
      (should (equal protocol "rex.data.terminal.v1"))
      (should (equal hello "hello"))
      (should (equal (plist-get keys :host) "rex"))
      (should (= (plist-get keys :timeout) rexel--connect-timeout))
      (should (= (plist-get keys :keepalive) rexel--keepalive-interval))
      (should (plist-get keys :snapshot))
      (should-not (plist-get keys :resume)))
    (should (rexel--stream-native rexel--stream))
    ;; A URL names the host itself, and may have a path.
    (setf (rexel--conn-endpoint rexel--conn) "http://[::1]:7297/rex"
          rexel--stream (rexel--make-stream))
    (rexel--open-stream "hello")
    (pcase-let ((`(open ,endpoint ,resource ,_ ,_ ,_ . ,keys) (car calls)))
      (should (equal endpoint '(tcp "::1" 7297)))
      (should (equal resource "/rex/api/data"))
      (should-not (plist-get keys :host)))
    ;; A server on a tailnet.
    (setf (rexel--conn-endpoint rexel--conn) "https://Studio.tail1234.ts.net"
          rexel--stream (rexel--make-stream))
    (rexel--open-stream "hello")
    (pcase-let ((`(open ,endpoint ,resource ,_ ,_ ,_ . ,keys) (car calls)))
      (should (equal endpoint '(tls "studio.tail1234.ts.net" 443)))
      (should (equal resource "/api/data"))
      (should-not (plist-get keys :host)))))

(ert-deftest rexel-test-native-stream-goes-through-the-ssh-forward ()
  (rexel-test--with-native-streams calls
    (let ((ssh (rexel--make-ssh)) forward stale)
      (cl-letf (((symbol-function 'rexel--ssh-address)
                 (lambda (_endpoint) forward))
                ((symbol-function 'rexel--ssh-get) (lambda (_endpoint) ssh))
                ((symbol-function 'rexel--ssh-stale)
                 (lambda (through) (push through stale))))
        (setf (rexel--conn-endpoint rexel--conn) "ssh://host")
        ;; Without a forward the WebSocket of Emacs reports that.
        (rexel--open-stream "hello")
        (should (equal (car calls) '(ws "hello")))
        ;; Each connection is a command.
        (setq forward '("ssh" "host" "rex"))
        (rexel--open-stream "again")
        (should (equal (car calls) '(ws "again")))
        (should-not rexel--native-stream-error)
        (setq forward "/tmp/forward.sock"
              rexel--stream (rexel--make-stream))
        (rexel--open-stream "hello")
        (should (equal (nth 1 (car calls)) "/tmp/forward.sock"))
        (should (equal (plist-get (nthcdr 6 (car calls)) :host) "rex"))
        ;; A server that stopped, and a peer that went silent.
        (rexel-test--native-event calls 'closed '(eof))
        (should (equal stale (list ssh)))
        (setq rexel--data-state 'welcome
              rexel--stream (rexel--make-stream :native t))
        (rexel-test--native-event calls 'closed '(error "ConnectionResetByPeer"))
        (should (equal stale (list ssh ssh)))
        (setq stale (list ssh))
        (setq rexel--data-state 'live
              rexel--stream (rexel--make-stream :native t))
        (rexel-test--native-event calls 'closed '(timeout))
        (should (equal stale (list ssh ssh)))
        ;; A connection that ends once it streams says nothing about ssh.
        (setq rexel--data-state 'live
              rexel--stream (rexel--make-stream :native t))
        (rexel-test--native-event calls 'closed '(eof))
        (should (= 2 (length stale)))))))

(ert-deftest rexel-test-native-stream-falls-back-to-the-websocket ()
  (rexel-test--with-native-streams calls
    ;; The module's TLS is for a tailnet, and it runs no command.
    (dolist (endpoint '("https://rex.example" "https://ts.net.example:7297"
                        "https://10.0.0.2:7297" "npipe:////./pipe/rex"))
      (setf (rexel--conn-endpoint rexel--conn) endpoint
            rexel--stream (rexel--make-stream))
      (setq calls nil)
      (rexel--open-stream "hello")
      (should (equal calls '((ws "hello"))))
      (should-not (rexel--stream-native rexel--stream))
      (should-not rexel--native-stream-error))
    ;; A module without streams.
    (setf (rexel--conn-endpoint rexel--conn) "/run/rex.sock"
          rexel--stream (rexel--make-stream))
    (cl-letf (((symbol-function 'ghostel-open-stream)
               (lambda (&rest _) (error "No streams"))))
      (rexel--open-stream "again"))
    (should (equal (car calls) '(ws "again")))
    (should-not (rexel--stream-native rexel--stream))
    (should (equal rexel--native-stream-error '(error "No streams")))))

(ert-deftest rexel-test-native-stream-falls-back-when-it-cannot-connect ()
  "Emacs sends the HELLO that the module could not."
  (rexel-test--with-native-streams calls
    (dolist (reason '((connect "AddressFamilyNotSupported")
                      (connect "CertificateIssuerNotFound")
                      (handshake "NotUpgraded")))
      (setq rexel--data-state 'welcome rexel--stream (rexel--make-stream))
      (rexel--open-stream "hello")
      (rexel-test--native-event calls 'closed reason)
      (should (equal (car calls) '(ws "hello")))
      (should-not (rexel--stream-native rexel--stream))
      (should (eq rexel--data-state 'welcome)))
    ;; What Emacs cannot reach either ends the stream.
    (setq rexel--stream (rexel--make-stream))
    (rexel--open-stream "hello")
    (cl-letf (((symbol-function 'rexel--open-ws-stream)
               (lambda (_hello) (error "No such socket"))))
      (rexel-test--native-event calls 'closed '(connect "FileNotFound")))
    (should (eq rexel--data-state 'closed))
    ;; A RESUME is not sent again: its stream is the module's.
    (setq rexel--data-state 'live rexel--stream (rexel--make-stream))
    (rexel--open-stream "hello")
    (setq calls nil)
    (rexel--on-data-close (current-buffer) rexel--stream)
    (rexel-test--native-event calls 'closed '(connect "ConnectionRefused"))
    (should-not (assq 'ws calls))
    (should (eq rexel--data-state 'closed))))

(ert-deftest rexel-test-native-stream-goes-live ()
  (rexel-test--with-native-streams calls
    (cl-letf (((symbol-function 'ghostel-set-size)
               (lambda (size) (push (list 'size size) calls))))
      (rexel--open-stream "hello")
      (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
      (should (eq rexel--data-state 'snapshot))
      (should (equal (car calls) '(accept "\e_rex1;258;")))
      (should (equal (make-string 16 ?t) (rexel--stream-token rexel--stream)))
      (rexel-test--native-event calls 'snapshot)
      (should (eq rexel--data-state 'live))
      (should (equal (car calls) '(status nil)))
      (rexel-test--native-event calls 'message
                                "{\"type\":\"resize\",\"cols\":100,\"rows\":30}")
      (should (equal (car calls) '(size (100 . 30)))))))

(ert-deftest rexel-test-native-stream-resumes ()
  (rexel-test--with-native-streams calls
    (rexel--open-stream "hello")
    (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
    (rexel-test--native-event calls 'snapshot)
    (setq rexel-test--native-received 300)
    (rexel-test--native-event calls 'closed '(eof))
    (should (eq rexel--data-state 'welcome))
    (pcase-let ((`(open ,_ ,_ ,_ ,hello ,_ . ,keys) (car calls)))
      (should (equal hello (concat (unibyte-string 2) (make-string 16 ?t)
                                   (unibyte-string 44 1 0 0 0 0 0 0))))
      (should (plist-get keys :resume)))
    (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?u)))
    (should (eq rexel--data-state 'live))
    (should (equal (make-string 16 ?u) (rexel--stream-token rexel--stream)))
    ;; The stream keeps its marker; what the server dropped meanwhile goes.
    (should (equal (seq-take calls 2) '((status prune) (accept nil))))
    ;; A connection that drops before its WELCOME ends the stream.
    (rexel-test--native-event calls 'closed '(error "ConnectionResetByPeer"))
    (rexel-test--native-event calls 'closed '(connect "ConnectionRefused"))
    (should (eq rexel--data-state 'closed))
    (should-not rexel--stream)))

(ert-deftest rexel-test-native-stream-resumes-its-snapshot ()
  (rexel-test--with-native-streams calls
    (rexel--open-stream "hello")
    (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
    (rexel-test--native-event calls 'closed '(eof))
    (should (plist-get (nthcdr 6 (car calls)) :resume))
    (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?u)))
    (should (eq rexel--data-state 'snapshot))
    (should (equal (rexel-test--native-accepts calls) '("\e_rex1;258;" nil)))
    (should-not (assq 'status calls))
    (rexel-test--native-event calls 'snapshot)
    (should (eq rexel--data-state 'live))))

(ert-deftest rexel-test-native-stream-goes-on-when-a-request-fails ()
  "A resumed stream is accepted before the requests that can signal."
  (rexel-test--with-native-streams calls
    (rexel--open-stream "hello")
    (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
    (rexel-test--native-event calls 'snapshot)
    (rexel-test--native-event calls 'closed '(eof))
    (cl-letf (((symbol-function 'rexel--sync-size)
               (lambda (&rest _) (error "Stalled"))))
      (should-error
       (rexel-test--native-event calls 'open
                                 (rexel-test--welcome (make-string 16 ?u)))))
    (should (equal (rexel-test--native-accepts calls) '("\e_rex1;258;" nil)))
    (should (eq rexel--data-state 'live))))

(ert-deftest rexel-test-native-stream-stays-native-when-resumed ()
  "A stream ghostel read is not resumed where only Emacs can read it."
  (rexel-test--with-native-streams calls
    (let ((forward "/tmp/forward.sock"))
      (cl-letf (((symbol-function 'rexel--ssh-address)
                 ;; The forward is gone once the RESUME is to be sent.
                 (lambda (_endpoint) (prog1 forward (setq forward nil))))
                ((symbol-function 'rexel--ssh-get) #'ignore))
        (rexel--open-stream "hello")
        (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
        (rexel-test--native-event calls 'snapshot)
        (setf (rexel--conn-endpoint rexel--conn) "ssh://host")
        (rexel-test--native-event calls 'closed '(eof))
        (should-not (assq 'ws calls))
        (should (eq rexel--data-state 'closed))))))

(ert-deftest rexel-test-native-stream-ends-when-invalid ()
  (rexel-test--with-native-streams calls
    (let (written)
      (cl-letf (((symbol-function 'ghostel-write-output)
                 (lambda (text &rest _) (push text written))))
        (rexel--open-stream "hello")
        (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
        (rexel-test--native-event calls 'closed '(invalid "bad snapshot"))
        (should (eq rexel--data-state 'closed))
        (should (= 1 (length (seq-filter (lambda (call) (eq (car call) 'open))
                                         calls))))
        (should (string-match-p "bad snapshot" (car written)))))))

(ert-deftest rexel-test-native-stream-refused-resume-restarts ()
  (rexel-test--with-native-streams calls
    (let (written)
      (cl-letf (((symbol-function 'ghostel-write-output)
                 (lambda (text &rest _) (push text written))))
        (rexel--open-stream "hello")
        (rexel-test--native-event calls 'open (rexel-test--welcome (make-string 16 ?t)))
        (rexel-test--native-event calls 'snapshot)
        (rexel-test--native-event calls 'closed '(eof))
        (rexel-test--native-event calls 'open (unibyte-string #x82 3))
        (should (eq rexel--data-state 'closed))
        (should (equal (car calls) '(close)))
        (should (string-match-p "resume refused, reason 3" (car written)))))))

(ert-deftest rexel-test-native-stream-closes-what-it-does-not-accept ()
  ;; ghostel reads nothing of a stream until it is accepted or closed.
  (rexel-test--with-native-streams calls
    (cl-letf (((symbol-function 'ghostel-write-output) #'ignore))
      ;; A HELLO refused, refused once more, and an answer that is neither.
      (dolist (answer (list (unibyte-string #x82 2) (unibyte-string #x82 2) "junk"))
        (setq rexel--data-state 'welcome rexel--stream (rexel--make-stream))
        (rexel--open-stream "hello")
        (rexel-test--native-event calls 'open answer)
        (should (equal (car calls) '(close)))
        (should (eq rexel--data-state 'closed)))
      (should-not (rexel-test--native-accepts calls)))))

(ert-deftest rexel-test-native-stream-is-probed-when-typing ()
  (rexel-test--with-native-streams calls
    (let ((control (rexel-test--ws)))
      (setf (rexel--conn-ws rexel--conn) control)
      (unwind-protect
          (cl-letf (((symbol-function 'websocket-send) #'ignore))
            (rexel--open-stream "hello")
            (rexel--pty-out "a")
            (should-not (assq 'probe calls))
            (rexel--pty-out "b")
            (should (assq 'probe calls)))
        (rexel-test--ws-delete control)))))

(ert-deftest rexel-test-welcome-reject ()
  "A refused RESUME has the block streamed afresh, a repeated refused HELLO not."
  (rexel-test--with-fake-conn _sent
    (let ((conn rexel--conn)
          (buf (current-buffer))
          refreshed)
      (cl-letf (((symbol-function 'rexel--schedule-view-refresh)
                 (lambda (_conn sid) (push sid refreshed)))
                ((symbol-function 'websocket-send) #'ignore))
        (dolist (resume '(nil live))
          (let* ((ws (rexel-test--ws))
                 (stream (rexel--make-stream :ws ws :resume resume)))
            (setf (websocket-on-close ws)
                  (lambda (_ws) (rexel--on-data-close buf stream)))
            (puthash "b" buf (rexel--conn-blocks conn))
            (setq rexel--data-state 'welcome
                  rexel--stream stream
                  rexel--hello-refused t)
            (rexel--on-welcome (unibyte-string #x82 3))
            (should (eq rexel--data-state 'closed))
            (should-not rexel--stream)
            (should-not (process-live-p (websocket-conn ws)))
            (should (equal (and resume '("s")) refreshed))
            (should (eq (null resume)
                        (eq buf (gethash "b" (rexel--conn-blocks conn)))))))))))

(ert-deftest rexel-test-control-welcome-checks-revision ()
  (pcase-dolist (`(,protocol ,revision ,ok)
                 `(("rex.control.v1" ,rexel--api-revision t)
                   ("rex.control.v1" 7 nil)
                   ("rex.control.v1" nil nil)
                   ("other" ,rexel--api-revision nil)))
    (let ((conn (rexel--make-conn :endpoints (list "none")))
          (ready nil)
          (closed nil))
      (push (lambda (_conn) (setq ready t)) (rexel--conn-on-ready conn))
      (cl-letf (((symbol-function 'websocket-close)
                 (lambda (_ws) (setq closed t)))
                ((symbol-function 'rexel--declare-actions) #'ignore))
        (rexel--on-control-message
         conn (json-serialize
               `((type . "welcome") (protocol . ,protocol)
                 ,@(when revision `((api_revision . ,revision)))))))
      (should (eq ready ok))
      (should (eq closed (not ok)))
      (should (eq (and (rexel--conn-client-id conn) t) ok)))))

(ert-deftest rexel-test-hosts-merge ()
  (let* ((rexel-hosts '(("studio" . "/tmp/studio.sock")
                        ("attic" "attic.ts.net" "http://10.0.0.2:7297")
                        ("bad" . "ws://bad.ts.net")
                        (nil . "/tmp/unlabelled.sock")
                        ("broken")))
         (local (make-temp-file "rexel"))
         (endpoint (concat "unix://" (url-hexify-string local))))
    (unwind-protect
        (cl-letf (((symbol-function 'rexel--socket-live-p) #'file-exists-p)
                  ((symbol-function 'rexel--rex-json)
                   (lambda (&rest args)
                     (if (equal (car args) "server")
                         `((endpoint . ,endpoint))
                       '((hosts . [((host . ((label . "Studio") (endpoints . ["studio.ts.net"]))))
                                   ((host . ((label . "far") (endpoints . ["far.ts.net"])))
                                    (from . "home") (held . t))
                                   ((host . ((label . "none") (endpoints . ["ws://none.ts.net"]))))
                                   ((host . ((label . "near")
                                             (endpoints . ["unix:///tmp/near.sock" "near.ts.net"]))))]))))))
          (should (equal `((nil ,local)
                           ("studio" "/tmp/studio.sock")
                           ("attic" "https://attic.ts.net" "https://attic.ts.net:7297"
                            "http://10.0.0.2:7297")
                           ("far" "https://far.ts.net" "https://far.ts.net:7297")
                           ("near" "/tmp/near.sock"
                            "https://near.ts.net" "https://near.ts.net:7297"))
                         (rexel--hosts))))
      (delete-file local))))

(ert-deftest rexel-test-hosts-tcp-listener ()
  "Without Unix sockets, this machine's server is at its TCP listener or its pipe."
  (let ((rexel-hosts nil)
        (listeners [((endpoint . "npipe:////./pipe/rex-S-1")
                     (transport . "named_pipe") (primary . t))
                    ((endpoint . "http://192.168.1.20:7297")
                     (addresses . ["192.168.1.20:7297"]) (transport . "tcp")
                     (admission . "paired_device"))
                    ((endpoint . "http://127.0.0.1:0")
                     (addresses . ["127.0.0.1:7297"]) (transport . "tcp")
                     (admission . "anonymous"))]))
    (cl-letf (((symbol-function 'rexel--unix-sockets-p) #'ignore)
              ((symbol-function 'rexel--rex-json)
               (lambda (&rest args)
                 (if (equal (car args) "server")
                     `((endpoint . "npipe:////./pipe/rex-S-1")
                       (listeners . ,listeners))
                   '((hosts . []))))))
      (should (equal '((nil "http://127.0.0.1:7297")) (rexel--hosts)))
      ;; With Unix sockets only the socket counts.
      (cl-letf (((symbol-function 'rexel--unix-sockets-p) (lambda () t))
                ((symbol-function 'rexel--socket-live-p) #'ignore))
        (should-not (rexel--hosts)))
      (setq listeners (seq-take listeners 2))
      (should (equal '((nil "npipe:////./pipe/rex-S-1")) (rexel--hosts))))))

(ert-deftest rexel-test-normalize-endpoint ()
  (pcase-dolist (`(,address ,endpoint)
                 '(("unix:///tmp/a%20b.sock" "/tmp/a b.sock")
                   ("UNIX:///tmp/rex.sock" "/tmp/rex.sock")
                   ("/tmp/rex.sock" "/tmp/rex.sock")
                   ("studio.ts.net" "https://studio.ts.net")
                   ("studio.ts.net/" "https://studio.ts.net")
                   ("10.0.0.2:7297" "https://10.0.0.2:7297")
                   ("[fd7a::1]:7297" "https://[fd7a::1]:7297")
                   ("http://10.0.0.2:7297//" "http://10.0.0.2:7297")
                   ("HTTPS://Studio.ts.net" "https://Studio.ts.net")
                   ("https://studio.ts.net/rex/" "https://studio.ts.net/rex")
                   ("ws://studio.ts.net" nil)
                   ("https://" nil)
                   ("unix://" nil)
                   ("unix://rel.sock" nil)
                   ("rel.sock/" "https://rel.sock")
                   ("https://studio.ts.net?x=1" nil)
                   (" studio.ts.net" nil)
                   ("https://me@studio.ts.net" nil)
                   ("https://me:secret@studio.ts.net" nil)
                   ("me:secret@studio.ts.net" nil)
                   ("" nil)
                   (nil nil)))
    (should (equal endpoint (rexel--normalize-endpoint address))))
  (should (equal (expand-file-name "~/rex.sock") (rexel--normalize-endpoint "~/rex.sock")))
  (let ((case-fold-search nil))
    (should (equal "https://h" (rexel--normalize-endpoint "HTTPS://h")))
    (should (rexel--network-endpoint-p "https://h")))
  (let ((case-fold-search t))
    (should-not (rexel--network-endpoint-p "HTTPS://h"))))

(ert-deftest rexel-test-endpoints-without-unix-sockets ()
  "Without Unix sockets, as on Windows, socket addresses are left out."
  (cl-letf (((symbol-function 'rexel--unix-sockets-p) #'ignore))
    (should (equal '("ssh://studio" "https://studio.ts.net" "https://studio.ts.net:7297")
                   (rexel--endpoints '("unix:///tmp/rex.sock" "/tmp/rex.sock"
                                       "npipe:////./pipe/rex-S-1"
                                       "ssh://studio" "studio.ts.net"))))))

(ert-deftest rexel-test-endpoints-add-default-port ()
  (pcase-dolist (`(,addresses . ,endpoints)
                 '((("studio.ts.net")
                    "https://studio.ts.net" "https://studio.ts.net:7297")
                   (("studio.ts.net:8443") "https://studio.ts.net:8443")
                   (("https://studio.ts.net")
                    "https://studio.ts.net" "https://studio.ts.net:7297")
                   (("http://10.0.0.2") "http://10.0.0.2" "http://10.0.0.2:7297")
                   (("https://studio.ts.net:443") "https://studio.ts.net:443")
                   (("http://10.0.0.2:7297") "http://10.0.0.2:7297")
                   (("https://studio.ts.net/rex") "https://studio.ts.net/rex")
                   (("[fd7a::1]") "https://[fd7a::1]" "https://[fd7a::1]:7297")
                   (("[fd7a::1]:8443") "https://[fd7a::1]:8443")
                   (("/tmp/rex.sock") "/tmp/rex.sock")
                   (("ws://studio.ts.net"))
                   ;; An endpoint named twice is dialled once.
                   (("studio.ts.net" "https://studio.ts.net:7297" "studio.ts.net/")
                    "https://studio.ts.net" "https://studio.ts.net:7297")))
    (should (equal endpoints (rexel--endpoints addresses)))))

(defmacro rexel-test--with-dials (dialled &rest body)
  "Run BODY with `rexel--ws-open' stubbed to collect in DIALLED.
Each dial pushes (ENDPOINT WS ON-OPEN ON-CLOSE); the endpoint \"dead\"
signals.  `rexel--on-control-close' sets the variable `closed'."
  (declare (indent 1))
  `(let (wss)
     (cl-letf (((symbol-function 'rexel--ws-open)
                (lambda (endpoint _path _protocol on-open _on-message on-close)
                  (when (equal endpoint "dead") (error "Refused"))
                  (let ((ws (rexel-test--ws)))
                    (push ws wss)
                    (push (list endpoint ws on-open on-close) ,dialled)
                    ws)))
               ((symbol-function 'rexel--send-hello) #'ignore)
               ((symbol-function 'rexel--on-control-close)
                (lambda (_conn) (setq closed t))))
       (unwind-protect
           (progn ,@body)
         (mapc #'rexel-test--ws-delete wss)))))

(defun rexel-test--dial-event (dial event)
  "Run the on-open or on-close callback of DIAL, as EVENT says."
  (pcase-let ((`(,_ ,ws ,on-open ,on-close) dial))
    (funcall (if (eq event 'open) on-open on-close) ws)))

(ert-deftest rexel-test-dial-tries-endpoints-in-order ()
  (let ((conn (rexel--make-conn :endpoints (list "dead" "a" "b" "c")))
        dialled closed)
    (rexel-test--with-dials dialled
      (rexel--dial conn)
      (should (equal '("a") (mapcar #'car dialled)))
      ;; The endpoint in use is the one that answered last.
      (should-not (rexel--conn-endpoint conn))
      ;; Closing without a welcome moves on to the next endpoint.
      (rexel-test--dial-event (car dialled) 'close)
      (should (equal '("b" "a") (mapcar #'car dialled)))
      (rexel-test--dial-event (car dialled) 'open)
      (should (equal "b" (rexel--conn-endpoint conn)))
      (should-not closed)
      ;; A close of the replaced connection is ignored.
      (rexel-test--dial-event (cadr dialled) 'close)
      (should (= 2 (length dialled)))
      (should-not closed)
      ;; After a welcome a close ends the round, with \"c\" left untried.
      (cl-letf (((symbol-function 'rexel--reattach) #'ignore)
                ((symbol-function 'rexel--declare-actions) #'ignore))
        (rexel--on-control-message
         conn (format "{\"type\":\"welcome\",\"protocol\":\"rex.control.v1\",\"api_revision\":%d}"
                      rexel--api-revision)))
      (rexel-test--dial-event (car dialled) 'close)
      (should closed)
      (should (= 2 (length dialled))))))

(ert-deftest rexel-test-dial-starts-at-last-answering-endpoint ()
  (let ((conn (rexel--make-conn :endpoints (list "a" "b" "c") :endpoint "b"))
        dialled closed)
    (rexel-test--with-dials dialled
      (rexel--dial conn)
      (should (equal '("b") (mapcar #'car dialled)))
      (should (equal '("a" "c") (rexel--conn-untried conn)))
      (should (equal '("a" "b" "c") (rexel--conn-endpoints conn)))
      (should-not closed))))

(ert-deftest rexel-test-dial-out-of-endpoints ()
  (let ((conn (rexel--make-conn :endpoints (list "a" "dead")))
        dialled closed)
    (rexel-test--with-dials dialled
      (should-error (rexel--dial (rexel--make-conn :endpoints (list "dead"))))
      (rexel--dial conn)
      (rexel-test--dial-event (car dialled) 'close)
      (should closed))))

(ert-deftest rexel-test-refused-welcome-ends-the-round ()
  "A server of another API revision is not tried at its other endpoints."
  (let ((conn (rexel--make-conn :endpoints (list "a" "b")))
        dialled closed)
    (rexel-test--with-dials dialled
      (cl-letf (((symbol-function 'websocket-close)
                 (lambda (_ws) (rexel-test--dial-event (car dialled) 'close))))
        (rexel--dial conn)
        (rexel--on-control-message
         conn "{\"type\":\"welcome\",\"protocol\":\"rex.control.v1\",\"api_revision\":7}")
        (should closed)
        (should (= 1 (length dialled)))))))

(ert-deftest rexel-test-control-close-drops-waiting-callbacks ()
  "A connection that closes unwelcomed reports to those waiting for it."
  (let* ((conn (rexel--make-conn :endpoints (list "none")))
         (rexel--conns (list conn)))
    (cl-letf (((symbol-function 'rexel--dial) #'ignore))
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (push #'ignore (rexel--conn-on-ready conn))
      (rexel--on-control-close conn)
      (should-not (rexel--conn-on-ready conn))
      (should (rexel--conn-timer conn))
      (cancel-timer (rexel--conn-timer conn)))))

(ert-deftest rexel-test-ws-url ()
  (should (equal "ws://rex/api/control" (rexel--ws-url "/tmp/rex.sock" "/api/control")))
  (should (equal "wss://studio.ts.net/api/data"
                 (rexel--ws-url "https://studio.ts.net" "/api/data")))
  (should (equal "ws://10.0.0.2:7297/api/data"
                 (rexel--ws-url "http://10.0.0.2:7297" "/api/data"))))

(ert-deftest rexel-test-shell-starts-in-default-directory ()
  (let ((local (rexel--make-conn :endpoints (list "none")))
        (remote (rexel--make-conn :endpoints (list "none") :host "studio")))
    (let ((default-directory "~/src/"))
      (should (equal `((block . ((flavor . ,rexel--shell-flavor)
                                 (options . ((cwd . ,(expand-file-name "~/src")))))))
                     (rexel--new-shell-layout (rexel--shell-directory local))))
      (should-not (rexel--shell-directory remote)))
    (let ((default-directory "/ssh:studio:/tmp/"))
      (should-not (rexel--shell-directory local))
      ;; A TRAMP directory is one on the server connected to for its prefix.
      (should-not (rexel--shell-directory remote))
      (setf (rexel--conn-tramp remote) "/ssh:studio:")
      (should (equal "/tmp" (rexel--shell-directory remote))))
    (let ((default-directory "/ssh:daniel@studio:/srv/app/"))
      (should-not (rexel--shell-directory remote)))
    ;; The server does not expand a home directory.
    (let ((default-directory "/ssh:studio:~/src/"))
      (should-not (rexel--shell-directory remote)))
    ;; A TRAMP directory on this machine is one of this machine's server.
    (let ((default-directory "/sudo::/etc/"))
      (should (equal "/etc" (rexel--shell-directory local)))
      (should-not (rexel--shell-directory remote)))
    (should (equal `((block . ((flavor . ,rexel--shell-flavor))))
                   (rexel--new-shell-layout)))))

(ert-deftest rexel-test-buffer-name-carries-host ()
  (let ((conn (rexel--make-conn :endpoints (list "none") :host "studio")))
    (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
    (should (equal "*rex:work@studio:2.3*"
                   (rexel--buffer-name conn "s" "2.3")))))

(defun rexel-test--named-by-view (conn)
  "Make this buffer one of CONN that `rexel--apply-view' names."
  (setq rexel--conn conn)
  (setq-local ghostel-buffer-name-function #'rexel--name-buffer))

(ert-deftest rexel-test-apply-view-renames-on-label-change ()
  (let* ((conn (rexel--make-conn :endpoints (list "none")))
         (buf (generate-new-buffer "rexel-test"))
         (view '((label . "work")
                 (windows . [((layers . [((blocks . [((block_id . "block:123456")
                                                      (creator_name . "com.superlogical.terminal"))]))]))]))))
    (with-current-buffer buf
      (setq rexel--session-id "label-test" rexel--block-id "block:123456")
      (rexel-test--named-by-view conn))
    (puthash "block:123456" buf (rexel--conn-blocks conn))
    (unwind-protect
        (progn
          (rexel--apply-view conn "label-test" view)
          (should (equal "*rex:work:1*" (buffer-name buf)))
          (rexel--apply-view conn "label-test" `((label . "play") ,@(cdr view)))
          (should (equal "*rex:play:1*" (buffer-name buf))))
      (kill-buffer buf))))

(defmacro rexel-test--with-fake-conn (sent &rest body)
  "Run BODY with a fake connection whose sent objects collect in SENT."
  (declare (indent 1))
  `(let* ((rexel-test--conn-ws (rexel-test--ws 'closed))
          (rexel--conn (rexel--make-conn
                        :endpoints (list "none") :client-id t
                        :ws rexel-test--conn-ws))
          (,sent nil))
     (unwind-protect
         (cl-letf (((symbol-function 'rexel--send)
                    (lambda (_conn object) (push object ,sent))))
           (with-temp-buffer
             (setq rexel--session-id "s" rexel--block-id "b")
             ,@body))
       (rexel-test--ws-delete rexel-test--conn-ws))))

(defun rexel-test--fit (size)
  "Return a stand-in for `ghostel-fit-window' asking for SIZE, a (COLS . ROWS).
Like ghostel, it asks in the buffer of its window, and nothing without SIZE."
  (lambda (window)
    (when size
      (with-current-buffer (window-buffer window)
        (rexel--resize size)))))

(defun rexel-test--sent-data (object)
  "Return the typed text in the write request OBJECT."
  (alist-get 'data (alist-get 'args (alist-get 'payload object))))

(ert-deftest rexel-test-hello-carries-reconnect-token ()
  (rexel-test--with-fake-conn sent
    (setf (rexel--conn-token rexel--conn) "tok")
    (cl-letf (((symbol-function 'rexel--ws-open)
               (lambda (_endpoint _path _protocol on-open &rest _)
                 (funcall on-open 'ws) 'ws)))
      (rexel--dial rexel--conn))
    (should (equal "tok" (alist-get 'reconnect_token (car sent))))))

(ert-deftest rexel-test-control-close-redials-while-attached ()
  (let* ((conn (rexel--make-conn :endpoints (list "none")))
         (rexel--conns (list conn))
         (dialled nil))
    (cl-letf (((symbol-function 'rexel--dial) (lambda (c) (push c dialled))))
      (rexel--on-control-close conn)
      (should-not rexel--conns)
      (setq rexel--conns (list conn))
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (rexel--on-control-close conn)
      (should (memq conn rexel--conns))
      (should (= 2 (rexel--conn-delay conn)))
      (timer-event-handler (rexel--conn-timer conn))
      (should (equal (list conn) dialled))
      (should-not (rexel--conn-timer conn)))))

(ert-deftest rexel-test-welcome-after-drop-reattaches ()
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work"
            (rexel--conn-delay conn) 4)
      (rexel--on-control-message
       conn (json-serialize
             `((type . "welcome") (protocol . "rex.control.v1")
               (api_revision . ,rexel--api-revision)
               (client . ((id . "client:1") (reconnect_token . "tok") (resumed . t))))))
      (should (equal "tok" (rexel--conn-token conn)))
      (should-not (rexel--conn-delay conn))
      (should (equal '((session_id . "s"))
                     (alist-get 'payload (rexel-test--find "session.attach" sent)))))))

(ert-deftest rexel-test-reattach-does-not-repeat-a-write ()
  "A write in flight when the connection dropped is reported, not sent again."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          messages)
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (rexel--pty-out "a")
      (rexel--pty-out "b")
      (setq sent nil)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel--reattach conn))
      (should (string-match-p "may be lost" (car messages)))
      (should-not rexel--out-inflight)
      (should (equal '("session.attach")
                     (mapcar (lambda (object) (alist-get 'method object)) sent)))
      ;; What was typed after it follows the attach.
      (cl-letf (((symbol-function 'rexel--apply-view) #'ignore)
                ((symbol-function 'rexel--sync-size) #'ignore))
        (rexel-test--respond conn (car sent) '((view))))
      (should (equal "b" (rexel-test--sent-data (car sent)))))))

(defun rexel-test--view (bid)
  "Return a session view with the one terminal block BID."
  `((label . "work")
    (windows . [((layers . [((blocks . [((block_id . ,bid)
                                         (creator_name . ,rexel--terminal-creator))]))]))])))

(defun rexel-test--count (method sent)
  "Return how many of the requests SENT call METHOD."
  (seq-count (lambda (object) (equal method (alist-get 'method object))) sent))

(defmacro rexel-test--with-attached-block (conn &rest body)
  "Run BODY with this buffer as block \"block:123456\" of session \"s\" on CONN.
The terminal and the stream's connection are stubbed."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'ghostel-make-terminal)
              (lambda (buffer &rest _) buffer))
             ((symbol-function 'rexel-block-mode) #'ignore)
             ((symbol-function 'rexel--open-stream) #'ignore)
             ((symbol-function 'rexel--sync-size) #'ignore))
     (setq rexel--block-id "block:123456")
     (setf (alist-get "s" (rexel--conn-sessions ,conn) nil nil #'equal) "work")
     (puthash rexel--block-id (current-buffer) (rexel--conn-blocks ,conn))
     ,@body))

(ert-deftest rexel-test-reattach-restreams-lost-connect ()
  "A block whose `data.connect' went with the connection is streamed again."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (rexel--reattach conn)
        (should (= 0 (rexel-test--count "data.connect" sent)))
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view rexel--block-id))))
        (should (= 1 (rexel-test--count "data.connect" sent)))
        (rexel-test--respond conn (rexel-test--find "data.connect" sent)
                             '((ticket . "AAAA")))
        (should (eq 'welcome rexel--data-state))))))

(ert-deftest rexel-test-late-connect-answer ()
  "The answer to the `data.connect' of a stream closed meanwhile does nothing."
  (dolist (late '((((ticket . "AAAA")) nil) (nil ((code . "not_found")))))
    (rexel-test--with-fake-conn sent
      (let ((conn rexel--conn))
        (rexel-test--with-attached-block conn
          (rexel--open-data-connection conn (current-buffer))
          (rexel--close-stream)
          (apply #'rexel-test--respond conn (car sent) late)
          (should (eq 'closed rexel--data-state))
          ;; Nor does it once the block is streamed again.
          (let ((first (car sent)))
            (rexel--ensure-block-buffer conn "s" rexel--block-id)
            (apply #'rexel-test--respond conn first late)
            (should-not rexel--data-state)
            (rexel-test--respond conn (rexel-test--find "data.connect" sent)
                                 '((ticket . "AAAA")))
            (should (eq 'welcome rexel--data-state))))))))

(ert-deftest rexel-test-reattach-sends-keys-typed-during-outage ()
  "Bytes typed while the connection was down go out once, and the block streams."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (setq rexel--out-pending "a")
        (rexel--reattach conn)
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view rexel--block-id))))
        (should (= 1 (rexel-test--count "data.connect" sent)))
        (should (= 1 (rexel-test--count "com.superlogical.terminal.write" sent)))))))

(defun rexel-test--find (method sent)
  "Return the latest request in SENT that calls METHOD."
  (seq-find (lambda (object) (equal method (alist-get 'method object))) sent))

(defun rexel-test--writes (sent)
  "Return the typed text of the write requests in SENT, oldest first."
  (nreverse
   (delq nil (mapcar (lambda (object)
                       (when (equal "com.superlogical.terminal.write"
                                    (alist-get 'method object))
                         (rexel-test--sent-data object)))
                     sent))))

(ert-deftest rexel-test-restream-keeps-held-back-keys ()
  "Bytes waiting for a write's answer survive the block's new stream."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (rexel--pty-out "a")
        (let ((write (car sent)))
          (rexel--pty-out "b")
          (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
          (rexel-test--respond conn write)
          (should (equal '("a" "b") (rexel-test--writes sent))))))))

(ert-deftest rexel-test-reattach-holds-writes-until-attached ()
  "Bytes typed before the `session.attach' answer follow it."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (setq rexel--data-state 'live)
        (rexel--reattach conn)
        (rexel--pty-out "a")
        (rexel--pty-out "b")
        (should-not (rexel-test--writes sent))
        (rexel-test--respond conn (rexel-test--find "session.attach" sent)
                             `((view . ,(rexel-test--view rexel--block-id))))
        (should (equal '("ab") (rexel-test--writes sent)))))))

(ert-deftest rexel-test-reattach-holds-sizes-until-attached ()
  "A size asked for before the `session.attach' answer follows it, with a take."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (setq rexel--data-state 'live
            rexel--block-id "block:123456")
      (puthash rexel--block-id (current-buffer) (rexel--conn-blocks conn))
      (set-window-buffer (selected-window) (current-buffer))
      (cl-letf (((symbol-function 'ghostel-fit-window) (rexel-test--fit '(100 . 30))))
        (rexel--reattach conn)
        (rexel--resize '(100 . 30))
        (should (equal '("session.attach")
                       (mapcar (lambda (o) (alist-get 'method o)) sent)))
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view rexel--block-id))))
        (should (equal "session.own_block" (alist-get 'method (car sent))))))))

(ert-deftest rexel-test-reattach-clears-size-in-flight ()
  "A size request whose answer the dropped connection lost holds nothing back."
  (rexel-test--with-fake-conn sent
    (setf (alist-get "s" (rexel--conn-sessions rexel--conn) nil nil #'equal) "work")
    (setq rexel--size-inflight rexel--conn)
    (rexel--reattach rexel--conn)
    (should-not rexel--size-inflight)))

(ert-deftest rexel-test-restream-keeps-write-in-flight ()
  "A write sent before the block's new stream still holds back the next."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (setq rexel--out-pending "a")
        (rexel--reattach conn)
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view rexel--block-id))))
        (rexel--pty-out "b")
        (should (equal '("a") (rexel-test--writes sent)))))))

(ert-deftest rexel-test-attach-on-another-connection-drops-typed-bytes ()
  "A buffer taken over from another connection starts with nothing to send."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (other (rexel--make-conn :endpoints (list "other"))))
      (rexel-test--with-attached-block conn
        (setq rexel--out-pending "a"
              rexel--out-inflight other
              rexel--conn other)
        (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
        (should-not rexel--out-pending)
        (should-not rexel--out-inflight)))))

(defmacro rexel-test--with-password-pids (set &rest body)
  "Run BODY with SET collecting what `ghostel-set-password-pid' gets.
Each entry is (BUFFER . PID)."
  (declare (indent 1))
  `(let ((,set nil))
     (cl-letf (((symbol-function 'ghostel-set-password-pid)
                (lambda (pid) (push (cons (current-buffer) pid) ,set))))
       ,@body)))

(defun rexel-test--answer-whoami (conn sent &optional principal err)
  "Answer the newest `server.whoami' in SENT on CONN with PRINCIPAL or ERR.
PRINCIPAL defaults to Emacs itself on a Unix socket."
  (rexel-test--respond
   conn (rexel-test--find "server.whoami" sent)
   (unless err
     `((principal . ,(or principal
                         `((kind . "peer") (transport . "unix")
                           (pid . ,(emacs-pid)))))))
   err))

(ert-deftest rexel-test-password-pid-of-local-block ()
  "A block of a server that sees Emacs itself has its tty read.
The pid goes to the block's buffer, whichever is current, while it is live."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn) (buf (current-buffer)))
      (rexel-test--with-attached-block conn
        (rexel-test--with-password-pids set
          (rexel--attach-block-buffer conn "s" rexel--block-id buf)
          (should-not (rexel-test--find "com.superlogical.terminal.process"
                                        sent))
          (rexel-test--answer-whoami conn sent)
          (let ((request (rexel-test--find "com.superlogical.terminal.process"
                                           sent)))
            (should (equal '((session_id . "s") (block_id . "block:123456"))
                           (alist-get 'payload request)))
            (with-temp-buffer
              (rexel-test--respond conn request
                                   '((child . ((name . "login") (pid . 1)))
                                     (foreground . ((name . "bash") (pid . 2)))))))
          (should (equal `((,buf . 1)) set))
          ;; The foreground process may have a PTY of its own, as under sudo.
          (setq set nil)
          (rexel--attach-block-buffer conn "s" rexel--block-id buf)
          (rexel-test--answer-whoami conn sent)
          (rexel-test--respond
           conn (rexel-test--find "com.superlogical.terminal.process" sent)
           '((foreground . ((name . "login") (pid . 1)))))
          (should-not set)
          (let ((other (generate-new-buffer " other")))
            (rexel--attach-block-buffer conn "s" "block:654321" other)
            (rexel-test--answer-whoami conn sent)
            (kill-buffer other)
            (rexel-test--respond
             conn (rexel-test--find "com.superlogical.terminal.process" sent)
             '((child . ((pid . 2))))))
          (should-not set))))))

(ert-deftest rexel-test-password-pid-not-set ()
  "No pid is set unless the server sees Emacs itself, or for a failed report.
A server elsewhere is not asked."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (rexel-test--with-password-pids set
          (dolist (answer `(;; A relay, such as socat, connected for Emacs.
                            (((kind . "peer") (pid . ,(1+ (emacs-pid)))))
                            (((kind . "tailscale")))
                            (nil ((code . "internal") (message . "failed")))))
            (setq sent nil)
            (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
            (apply #'rexel-test--answer-whoami conn sent answer)
            (should-not (rexel-test--find "com.superlogical.terminal.process"
                                          sent)))
          (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
          (rexel-test--answer-whoami conn sent)
          (rexel-test--respond
           conn (rexel-test--find "com.superlogical.terminal.process" sent)
           nil '((code . "conflict") (message . "not attached")))
          (should-not set)
          (setq sent nil)
          (setf (rexel--conn-host conn) "studio")
          (rexel--attach-block-buffer conn "s" "block:123456" (current-buffer))
          (should-not (rexel-test--find "server.whoami" sent)))))))

(ert-deftest rexel-test-password-pid-cleared-on-control-close ()
  "A block whose control connection closes for good reads no tty."
  (let* ((conn (rexel--make-conn :endpoints (list "none") :client-id t))
         (rexel--conns (list conn)))
    (with-temp-buffer
      (setq rexel--conn conn
            rexel--data-state 'closed)
      (rexel-test--with-password-pids set
        (rexel--on-control-close conn)
        (should-not rexel--conn)
        (should (equal `((,(current-buffer))) set))))))

(ert-deftest rexel-test-reattach-leaves-other-connections-requests ()
  "A reconnect leaves the requests of another connection in flight."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (other (rexel--make-conn :endpoints (list "other") :client-id t
                                   :ws (websocket-inner-create :conn nil :url "o"
                                                               :ready-state 'closed))))
      (rexel-test--with-attached-block conn
        (setf (alist-get "s" (rexel--conn-sessions other) nil nil #'equal) "work")
        (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
        (setq rexel--out-inflight conn
              rexel--size-inflight conn)
        (rexel--reattach other)
        (should-not rexel--data-state)
        (should (eq conn rexel--out-inflight))
        (should (eq conn rexel--size-inflight))))))

(ert-deftest rexel-test-refused-hello-streams-again-once ()
  "A refused first HELLO gets one new ticket, and a second refusal is final."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (refreshed 0)
          (hello-refused (lambda ()
                           (setq rexel--data-state 'welcome
                                 rexel--stream (rexel--make-stream))
                           (rexel--on-welcome (unibyte-string #x82 1)))))
      (rexel-test--with-attached-block conn
        (cl-letf (((symbol-function 'rexel--schedule-view-refresh)
                   (lambda (&rest _) (cl-incf refreshed)))
                  ((symbol-function 'message) #'ignore))
          (funcall hello-refused)
          (should (= 1 refreshed))
          (should (eq 'closed rexel--data-state))
          (puthash rexel--block-id (current-buffer) (rexel--conn-blocks conn))
          (funcall hello-refused)
          (should (= 1 refreshed))
          (should (eq 'closed rexel--data-state))
          ;; A stream that got through earns the retry back.
          (setq rexel--data-state 'welcome
                rexel--stream (rexel--make-stream))
          (rexel--on-welcome (rexel-test--welcome (make-string 16 ?t)))
          (funcall hello-refused)
          (should (= 2 refreshed)))))))

(ert-deftest rexel-test-reattach-leaves-running-streams ()
  "A block with a stream keeps it through a reconnect of the control connection."
  (dolist (state '(welcome snapshot live))
    (rexel-test--with-fake-conn sent
      (let ((conn rexel--conn))
        (rexel-test--with-attached-block conn
          (setq rexel--data-state state)
          (rexel--reattach conn)
          (rexel-test--respond conn (car sent)
                               `((view . ,(rexel-test--view rexel--block-id))))
          (should (= 0 (rexel-test--count "data.connect" sent)))
          (should (eq state rexel--data-state)))))))

(ert-deftest rexel-test-view-refresh-keeps-first-connect ()
  "A view applied during a healthy first `data.connect' asks for no second one."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
        (should (= 1 (rexel-test--count "data.connect" sent)))
        (rexel--apply-view conn "s" (rexel-test--view rexel--block-id))
        (should (= 1 (rexel-test--count "data.connect" sent)))))))

(ert-deftest rexel-test-view-of-detached-session-is-dropped ()
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (applied 0))
      (setf (alist-get "t" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (cl-letf (((symbol-function 'rexel--apply-view)
                 (lambda (&rest _) (cl-incf applied))))
        (rexel--refresh-view conn "t")
        (rexel-test--respond conn (car sent) '((revision . 1)))
        (should (= 1 applied))
        (rexel--refresh-view conn "t")
        (rexel--forget-session conn "t")
        (rexel-test--respond conn (car sent) '((revision . 2)))
        (should (= 1 applied))))))

(ert-deftest rexel-test-sync-layout-view-of-detached-session-is-dropped ()
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (applied 0))
      (setf (alist-get "t" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (cl-letf (((symbol-function 'rexel--read-session)
                 (lambda () (cons conn "t")))
                ((symbol-function 'rexel--apply-view)
                 (lambda (&rest _) (cl-incf applied))))
        (rexel-sync-layout)
        (rexel--forget-session conn "t")
        (rexel-test--respond conn (car sent) '((revision . 1)))
        (should (= 0 applied))))))

;;; Attach display

(defun rexel-test--block (bid &optional label creator)
  "Return a view block BID labelled LABEL, made by CREATOR or a terminal."
  `((block_id . ,bid) (label . ,(or label "shell"))
    (creator_name . ,(or creator rexel--terminal-creator))))

(defun rexel-test--tab (id label layout &rest blocks)
  "Return a view tab ID labelled LABEL with LAYOUT and BLOCKS in its tiled layer."
  `((window_id . ,id) (label . ,label) (focused_block_id . ,(caar blocks))
    (layers . [((kind . "tiled") (layout . ,layout) (blocks . ,(vconcat blocks)))])))

(defconst rexel-test--attach-view
  `((active_window_id . "w1")
    (windows
     . [,(append
          '((focused_block_id . "block:00000b"))
          (rexel-test--tab
           "w1" "main"
           '((split (direction . "horizontal") (ratio . 0.5)
                    (before (block_id . "block:00000a"))
                    (after (block_id . "block:00000b"))))
           (rexel-test--block "block:00000a")
           (rexel-test--block "block:00000b")))
        ,(rexel-test--tab "w2" "" '((block_id . "block:00000c"))
                          (rexel-test--block "block:00000c"))
        ,(rexel-test--tab "w3" "main" '((block_id . "block:00000d"))
                          (rexel-test--block "block:00000d" "web" "browser"))]))
  "A view of three tabs: a split, one block, and one block of no terminal.")

(ert-deftest rexel-test-attach-choices ()
  "Blocks are named by process, focused first; every tab follows."
  (should
   (equal
    (rexel--attach-choices
     rexel-test--attach-view
     '(("block:00000a" (foreground (name . "bash") (cwd . "/home/d/src"))
        (home . "/home/d"))
       ("block:00000b" (foreground (name . "vim") (cwd . "/home/d"))
        (home . "/home/d"))
       ("block:00000c" (foreground (name . "login"))))
     (rexel--view-numbers rexel-test--attach-view nil))
    `(("main: vim in ~" block . "block:00000b")
      ("main: bash in ~/src" block . "block:00000a")
      ("tab 2: shell" block . "block:00000c")
      ("Layout of main <1>" tab . ,(aref (alist-get 'windows rexel-test--attach-view) 0))
      ("Layout of tab 2" tab . ,(aref (alist-get 'windows rexel-test--attach-view) 1))
      ("Layout of main <3>" tab . ,(aref (alist-get 'windows rexel-test--attach-view) 2)))))
  (should (equal (mapcar #'car (rexel--attach-choices
                                rexel-test--attach-view nil
                                (rexel--view-numbers rexel-test--attach-view nil)))
                 '("main: shell <00000b>" "main: shell <00000a>" "tab 2: shell"
                   "Layout of main <1>" "Layout of tab 2" "Layout of main <3>"))))

(ert-deftest rexel-test-block-description ()
  "A program is named after its script, argv0 or name, its directory after home."
  (let ((block (rexel-test--block "block:00000a")))
    (dolist (case '((((script . "/usr/lib/node_modules/x/cli.js") (argv0 . "node")
                      (name . "node") (cwd . "/home/d/src"))
                     "/home/d/" "cli.js in ~/src")
                    (((argv0 . "-zsh") (name . "zsh") (cwd . "/home/d")) "/home/d" "zsh in ~")
                    (((name . "vim") (cwd . "/home/dx")) "/home/d" "vim in /home/dx")
                    (((name . "vim") (cwd . "/etc")) "/" "vim in ~/etc")
                    (((name . "vim")) nil "vim")
                    (((name . "login")) nil "shell")))
      (should (equal (nth 2 case)
                     (rexel--block-description
                      block `((foreground . ,(nth 0 case)) (home . ,(nth 1 case)))))))
    (should (equal "shell" (rexel--block-description block nil)))))

(defmacro rexel-test--with-attach (view sent &rest body)
  "Run BODY with a fake connection attached to session \"s\" of VIEW.
Each terminal block of VIEW has a buffer, two windows show the scratch
buffer, and the requests sent collect in SENT.  Timers do not run until
BODY calls `run-timers'."
  (declare (indent 2))
  `(rexel-test--with-fake-conn ,sent
     (let ((conn rexel--conn)
           (buffers nil)
           (timers nil))
       (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
       (pcase-dolist (`(,bid . ,_) (rexel--view-terminal-blocks ,view))
         (let ((buf (generate-new-buffer bid)))
           (push buf buffers)
           (puthash bid buf (rexel--conn-blocks conn))))
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (_time _repeat function &rest args)
                    (setq timers (append timers (list (cons function args))))
                    (timer-create))))
         (cl-flet ((run-timers ()
                     (while timers
                       (let ((timer (pop timers)))
                         (apply (car timer) (cdr timer))))))
           (save-window-excursion
             (switch-to-buffer "*scratch*")
             (delete-other-windows)
             (split-window)
             (unwind-protect (progn ,@body)
               (mapc #'kill-buffer buffers))))))))

(defun rexel-test--shown ()
  "Return the sorted names of the buffers the windows show."
  (sort (mapcar (lambda (w) (buffer-name (window-buffer w))) (window-list))
        #'string<))

(defun rexel-test--answer-processes (conn sent answers)
  "Answer the process requests in SENT on CONN from ANSWERS, by block ID.
A block without an answer gets a conflict error."
  (dolist (request (reverse sent))
    (let ((answer (assoc (alist-get 'block_id (alist-get 'payload request)) answers)))
      (if answer
          (rexel-test--respond conn request (cdr answer))
        (rexel-test--respond conn request nil '((code . "conflict")))))))

(ert-deftest rexel-test-attach-one-block-asks-nothing ()
  "A session of one block shows it without asking or fetching anything."
  (let ((view `((active_window_id . "w")
                (windows . [,(rexel-test--tab "w" "x" '((block_id . "block:00000a"))
                                              (rexel-test--block "block:00000a"))]))))
    (rexel-test--with-attach view sent
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Asked"))))
        (rexel--show-attached conn "s" view 'ask)
        (run-timers))
      (should-not sent)
      (should (equal '("*scratch*" "block:00000a") (rexel-test--shown))))))

(ert-deftest rexel-test-attach-without-terminal-says-so ()
  "A session without a terminal block shows nothing and says so."
  (let ((view '((revision . 2) (session_id . "s") (label . "work")))
        (shown nil))
    (rexel-test--with-attach view sent
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (setq shown (apply #'format format args)))))
        (rexel--show-attached conn "s" view 'ask))
      (should-not sent)
      (should (equal "rexel: Rex session work has no terminal" shown))
      (should (equal '("*scratch*" "*scratch*") (rexel-test--shown))))))

(ert-deftest rexel-test-attach-asks-after-process-reports ()
  "`ask' prompts from a timer once every report is in, the focused block first."
  (rexel-test--with-attach rexel-test--attach-view sent
    (let (offered default)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table _pred _require _initial _hist def)
                   (setq offered (all-completions "" table)
                         default def)
                   "main: shell")))
        (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
        (should (= 3 (length sent)))
        (rexel-test--answer-processes
         conn sent '(("block:00000b" (foreground (name . "vim")))))
        (should-not offered)
        (run-timers))
      (should (equal '("main: vim" "main: shell") (seq-take offered 2)))
      (should (= 6 (length offered)))
      (should (equal "main: vim" default))
      (should (equal "block:00000a" (buffer-name (window-buffer))))
      (should (equal '("*scratch*" "block:00000a") (rexel-test--shown))))))

(ert-deftest rexel-test-attach-asks-without-missing-reports ()
  "Reports lost with the connection do not keep the prompt away."
  (rexel-test--with-attach rexel-test--attach-view sent
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (setq offered (all-completions "" table))
                   (car offered))))
        (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
        (rexel-test--respond conn (car (last sent)) '((foreground (name . "vim"))))
        (clrhash (rexel--conn-pending conn))
        (run-timers))
      (should (equal '("main: shell" "main: vim" "tab 2: shell")
                     (seq-take offered 3))))))

(ert-deftest rexel-test-attach-detached-asks-nothing ()
  "A session detached before or during the prompt is not shown."
  (rexel-test--with-attach rexel-test--attach-view sent
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "Asked"))))
      (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
      (rexel--forget-session conn "s")
      (rexel-test--answer-processes conn sent nil)
      (run-timers)))
  (rexel-test--with-attach rexel-test--attach-view sent
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (rexel--forget-session conn "s")
                 "main: shell <00000a>")))
      (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
      (rexel-test--answer-processes conn sent nil)
      (run-timers))
    (should (equal '("*scratch*" "*scratch*") (rexel-test--shown)))))

(ert-deftest rexel-test-attach-quit-is-caught ()
  "A quit out of the prompt ends it and shows nothing."
  (rexel-test--with-attach rexel-test--attach-view sent
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (signal 'quit nil))))
      (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
      (rexel-test--answer-processes conn sent nil)
      (run-timers))
    (should (equal '("*scratch*" "*scratch*") (rexel-test--shown)))))

(ert-deftest rexel-test-attach-tab-is-shown-as-it-is-now ()
  "A tab chosen is looked up in a fresh view, and a tab gone is reported."
  (rexel-test--with-attach rexel-test--attach-view sent
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Layout of main <1>"))
              ((symbol-function 'rexel--apply-view) #'ignore))
      (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
      (rexel-test--answer-processes conn sent nil)
      (run-timers)
      (should (equal "session.view" (alist-get 'method (car sent))))
      (should (equal '("*scratch*" "*scratch*") (rexel-test--shown)))
      (rexel-test--respond conn (car sent) rexel-test--attach-view)
      (should (equal '("block:00000a" "block:00000b") (rexel-test--shown)))
      (should (equal "block:00000b" (buffer-name (window-buffer))))
      (delete-other-windows)
      (split-window)
      (rexel--show-attached conn "s" rexel-test--attach-view 'ask)
      (rexel-test--answer-processes conn (seq-take sent 3) nil)
      (run-timers)
      (rexel-test--respond conn (car sent) '((windows . [])))
      (should (= 2 (length (window-list)))))))

(ert-deftest rexel-test-attach-tab-choice ()
  "A tab of one block pops to it; a tab with a split rebuilds the windows."
  (rexel-test--with-attach rexel-test--attach-view sent
    (let ((tabs (alist-get 'windows rexel-test--attach-view)))
      (rexel--show-tab conn "s" rexel-test--attach-view (aref tabs 1))
      (should (equal '("*scratch*" "block:00000c") (rexel-test--shown)))
      (rexel--show-tab conn "s" rexel-test--attach-view (aref tabs 0))
      (should (equal '("block:00000a" "block:00000b") (rexel-test--shown)))
      (should (equal "block:00000b" (buffer-name (window-buffer)))))))

(ert-deftest rexel-test-attach-display-option ()
  "nil and `focused' show the focused block, `layout' the active tab's layout."
  (dolist (display '(nil focused))
    (rexel-test--with-attach rexel-test--attach-view sent
      (rexel--show-attached conn "s" rexel-test--attach-view display)
      (should (equal "block:00000b" (buffer-name (window-buffer))))
      (should (equal '("*scratch*" "block:00000b") (rexel-test--shown)))))
  (rexel-test--with-attach rexel-test--attach-view sent
    (rexel--show-attached conn "s" rexel-test--attach-view 'layout)
    (should-not sent)
    (should (equal '("block:00000a" "block:00000b") (rexel-test--shown)))))

(ert-deftest rexel-test-attach-layout-without-tiles-shows-focused ()
  "`layout' falls back to the focused block when the active tab has no layout."
  (let ((view `((active_window_id . "w")
                (windows . [,(rexel-test--tab "w" "x" nil
                                              (rexel-test--block "block:00000a")
                                              (rexel-test--block "block:00000b"))]))))
    (rexel-test--with-attach view sent
      (rexel--show-attached conn "s" view 'layout)
      (should (equal '("*scratch*" "block:00000a") (rexel-test--shown))))))

(ert-deftest rexel-test-attach-layout-of-no-terminal-shows-another ()
  "`layout' shows the first terminal when the active tab has none."
  (let ((view `((active_window_id . "w1")
                (windows . [,(rexel-test--tab "w1" "x" '((block_id . "block:00000d"))
                                              (rexel-test--block "block:00000d" "web" "browser"))
                            ,(rexel-test--tab "w2" "y" '((block_id . "block:00000a"))
                                              (rexel-test--block "block:00000a"))
                            ,(rexel-test--tab "w3" "z" '((block_id . "block:00000b"))
                                              (rexel-test--block "block:00000b"))]))))
    (rexel-test--with-attach view sent
      (rexel--show-attached conn "s" view 'layout)
      (should (equal '("*scratch*" "block:00000a") (rexel-test--shown))))))

(defun rexel-test--layer (id kind layout &rest blocks)
  "Return a view layer ID of KIND with LAYOUT and BLOCKS.
A KIND of `minimized' is a minimized floating layer."
  `((layer_id . ,id) (kind . ,(if (eq kind 'minimized) "floating" kind))
    ,@(when (eq kind 'minimized) '((state . "minimized")))
    (layout . ,layout) (blocks . ,(vconcat blocks))))

(defconst rexel-test--floating-view
  `((active_window_id . "w1")
    (windows
     . [((window_id . "w1") (label . "main") (focused_block_id . "block:00000f")
         (layers . [,(rexel-test--layer "l1" "tiled" '((block_id . "block:00000a"))
                                        (rexel-test--block "block:00000a"))
                    ,(rexel-test--layer "l2" "floating" '((block_id . "block:00000f"))
                                        (rexel-test--block "block:00000f"))]))
        ((window_id . "w2") (label . "float") (focused_block_id . "block:00000n")
         (layers . [,(rexel-test--layer "l3" "tiled" nil)
                    ,(rexel-test--layer "l4" 'minimized '((block_id . "block:00000m"))
                                        (rexel-test--block "block:00000m"))
                    ,(rexel-test--layer "l5" "floating" '((block_id . "block:00000n"))
                                        (rexel-test--block "block:00000n"))]))]))
  "A view of two tabs: one tiled block under a floating one, and only
floating blocks over an empty layout, one of them minimized.")

(ert-deftest rexel-test-floating-blocks-are-listed-and-marked ()
  "Floating blocks count as terminal blocks, and the picker marks them."
  (should (equal '("block:00000a" "block:00000f" "block:00000m" "block:00000n")
                 (mapcar #'car (rexel--view-terminal-blocks rexel-test--floating-view))))
  (should (equal '("main: shell (floating)" "main: shell" "float: shell (minimized)"
                   "float: shell (floating)" "Layout of main" "Layout of float")
                 (mapcar #'car (rexel--attach-choices
                                rexel-test--floating-view nil
                                (rexel--view-numbers rexel-test--floating-view
                                                     nil))))))

(ert-deftest rexel-test-floating-block-finds-its-tab ()
  "A block in a floating layer belongs to its tab, and the layout leaves it out."
  (let ((tabs (alist-get 'windows rexel-test--floating-view)))
    (should (eq (aref tabs 0) (rexel--block-tab rexel-test--floating-view "block:00000f")))
    (should (eq (aref tabs 1) (rexel--block-tab rexel-test--floating-view "block:00000m")))
    (should-not (rexel--block-tab rexel-test--floating-view "block:00000x"))
    (should (equal "block:00000f" (rexel--tab-block (aref tabs 0))))
    (should (equal "block:00000n" (rexel--tab-block (aref tabs 1))))
    ;; Without a focused block, a shown block comes before a minimized one.
    (should (equal "block:00000n"
                   (rexel--tab-block (assq-delete-all 'focused_block_id
                                                      (copy-alist (aref tabs 1))))))
    (should-not (rexel--tab-block (rexel-test--tab "w" "x" nil)))))

(ert-deftest rexel-test-tab-of-floating-blocks-shows-focused ()
  "A tab without a layout pops to its focused block, or shows it alone.
A tab of one tiled block shows that block, whatever floats above it."
  (rexel-test--with-attach rexel-test--floating-view sent
    (let ((tabs (alist-get 'windows rexel-test--floating-view)))
      (rexel--show-tab conn "s" rexel-test--floating-view (aref tabs 1))
      (should (equal '("*scratch*" "block:00000n") (rexel-test--shown)))
      (rexel--show-tab conn "s" rexel-test--floating-view (aref tabs 0))
      (should (equal '("block:00000a" "block:00000n") (rexel-test--shown)))
      (rexel--layout-windows conn "s" rexel-test--floating-view (aref tabs 1))
      (should (equal '("block:00000n") (rexel-test--shown)))
      (rexel--layout-windows conn "s" rexel-test--floating-view (aref tabs 0))
      (should (equal '("block:00000a") (rexel-test--shown))))))

(ert-deftest rexel-test-reattach-answer-after-detach-is-dropped ()
  "A session detached before its `session.attach' answer stays detached."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (applied 0))
      (setf (alist-get "t" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (cl-letf (((symbol-function 'rexel--apply-view)
                 (lambda (&rest _) (cl-incf applied))))
        (rexel--reattach conn)
        (rexel--forget-session conn "t")
        (should-not (rexel--conn-attaching conn))
        (rexel-test--respond conn (car sent) '((view)))
        (should (= 0 applied))
        (should-not (rexel--conn-sessions conn))
        (should (equal "session.detach" (alist-get 'method (car sent))))))))

(ert-deftest rexel-test-detach-while-lost ()
  "A session detached during a drop is detached on the server after the redial."
  (rexel-test--with-fake-conn sent
    (let* ((conn rexel--conn)
           (request (lambda (sid)
                      (seq-find (lambda (object)
                                  (equal sid (alist-get 'session_id
                                                        (alist-get 'payload object))))
                                sent))))
      (setf (rexel--conn-sessions conn) (list (cons "t" "gone") (cons "u" "kept"))
            (rexel--conn-client-id conn) nil)
      (rexel--detach conn "t")
      (should-not sent)
      (setf (rexel--conn-client-id conn) t)
      (rexel--reattach conn)
      ;; A second drop before the answer loses nothing.
      (setq sent nil)
      (rexel--reattach conn)
      ;; Nothing else is sent to it before the answer.
      (should (equal '("t" "u") (sort (copy-sequence (rexel--conn-attaching conn))
                                      #'string<)))
      (should (equal "session.attach" (alist-get 'method (funcall request "t"))))
      (cl-letf (((symbol-function 'rexel--apply-view)
                 (lambda (&rest _) (error "Applied"))))
        (rexel-test--respond conn (funcall request "t") '((view))))
      (should (equal "session.detach" (alist-get 'method (funcall request "t"))))
      (should-not (rexel--conn-left conn))
      (should (equal "session.attach" (alist-get 'method (funcall request "u"))))
      (should (equal '(("u" . "kept")) (rexel--conn-sessions conn)))
      ;; One that is gone is forgotten.
      (setf (rexel--conn-left conn) (list "v"))
      (rexel--reattach conn)
      (rexel-test--respond conn (funcall request "v") nil
                           '((code . "session_not_found")))
      (should-not (rexel--conn-left conn))
      (should (equal "session.attach" (alist-get 'method (funcall request "v")))))))

(ert-deftest rexel-test-prefix-map-control-keys ()
  "Every key of `rexel-prefix-map' is bound with Control too."
  (dolist (keys '(("d" "C-d") ("c" "C-c") ("x" "C-x") ("u" "C-u") ("3" "C-3")
                  ("=" "C-=") ("$" "C-$") ("<left>" "C-<left>")
                  ("RET" "C-<return>") ("F" "C-S-f") ("A" "C-S-a")))
    (let ((command (lookup-key rexel-prefix-map (kbd (car keys)))))
      (should (commandp command))
      (should (eq command (lookup-key rexel-prefix-map (kbd (cadr keys)))))))
  (should-not (lookup-key rexel-prefix-map [return]))
  ;; A terminal sends C-S-f as C-f, which stays the key of f.
  (should (eq #'rexel-port-forward (lookup-key rexel-prefix-map (kbd "C-f"))))
  (should (eq #'rexel-port-forward-reverse (lookup-key rexel-prefix-map "F")))
  (should (eq #'rexel-attach (lookup-key rexel-prefix-map (kbd "C-a"))))
  (should (eq #'rexel-attach-all (lookup-key rexel-prefix-map "A"))))

(ert-deftest rexel-test-prefix-key-rebinds ()
  "Customizing `rexel-prefix-key' moves the prefix map, also to a key vector."
  (let ((rexel-block-mode-map (make-sparse-keymap))
        (rexel-prefix-key "C-c C-r"))
    (define-key rexel-block-mode-map (kbd "C-c C-r") rexel-prefix-map)
    (funcall (get 'rexel-prefix-key 'custom-set) 'rexel-prefix-key [f5])
    (should (eq rexel-prefix-map (lookup-key rexel-block-mode-map [f5])))
    (should-not (lookup-key rexel-block-mode-map (kbd "C-c C-r")))))

(ert-deftest rexel-test-pty-out-serializes-and-coalesces ()
  (rexel-test--with-fake-conn sent
    (rexel--pty-out "a")
    (rexel--pty-out "b")
    (rexel--pty-out "c")
    ;; Only one write in flight; later bytes wait.
    (should (= 1 (length sent)))
    (should (equal "a" (rexel-test--sent-data (car sent))))
    ;; Its response releases the coalesced rest.
    (funcall (gethash (alist-get 'id (car sent)) (rexel--conn-pending rexel--conn))
             nil nil)
    (should (= 2 (length sent)))
    (should (equal "bc" (rexel-test--sent-data (car sent))))))

(ert-deftest rexel-test-pty-out-send-error-does-not-wedge ()
  (rexel-test--with-fake-conn sent
    (cl-letf (((symbol-function 'rexel--send)
               (lambda (&rest _) (error "Boom"))))
      (rexel--pty-out "\377"))
    (should-not rexel--out-inflight)
    (rexel--pty-out "x")
    (should (equal "x" (rexel-test--sent-data (car sent))))))

(defun rexel-test--respond (conn object &optional result err)
  "Answer the request OBJECT on CONN with RESULT or the error ERR."
  (funcall (gethash (alist-get 'id object) (rexel--conn-pending conn)) result err))

(defun rexel-test--new-cwd (method sent)
  "Return the cwd option of the newest METHOD request in SENT, or `none'."
  (let* ((request (seq-find (lambda (o) (equal method (alist-get 'method o))) sent))
         (layout (alist-get 'layout (alist-get 'payload request))))
    (alist-get 'cwd (alist-get 'options (alist-get 'block layout)) 'none)))

(defconst rexel-test--process-answer
  '((foreground . ((name . "vim") (pid . 3) (cwd . "/tmp")))
    (ancestors . [((name . "zsh") (pid . 2) (cwd . "/srv/app"))
                  ((name . "login") (pid . 1) (cwd . "/"))]))
  "A process report of a zsh in /srv/app running vim in /tmp.")

(ert-deftest rexel-test-split-starts-in-the-shell-directory ()
  "A split asks the server where the block's shell is and starts there."
  (dolist (host '(nil "studio"))
    (rexel-test--with-fake-conn sent
      (setf (rexel--conn-host rexel--conn) host)
      (let ((default-directory "/usr/lib/"))
        (rexel-split 'right))
      (should (= 1 (length sent)))
      (should (equal "com.superlogical.terminal.process"
                     (alist-get 'method (car sent))))
      (should (equal "b" (alist-get 'block_id (alist-get 'payload (car sent)))))
      (rexel-test--respond rexel--conn (car sent) rexel-test--process-answer)
      (should (equal "/srv/app" (rexel-test--new-cwd "session.new_split" sent))))))

(ert-deftest rexel-test-split-without-shell-directory-falls-back ()
  "Without an answer a split starts in `default-directory' on this machine's
server and in the home directory elsewhere; only other errors than a
conflict are shown."
  (dolist (case '((nil "conflict" "/usr/lib" nil)
                  (nil "internal" "/usr/lib" t)
                  ("studio" "conflict" none nil)))
    (rexel-test--with-fake-conn sent
      (setf (rexel--conn-host rexel--conn) (nth 0 case))
      (let ((default-directory "/usr/lib/"))
        (rexel-split 'right))
      (let ((shown nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (&rest args) (setq shown (apply #'format args)))))
          (rexel-test--respond rexel--conn (car sent) nil
                               `((code . ,(nth 1 case)) (message . "m"))))
        (should (eq (nth 3 case) (and shown t))))
      (should (equal (nth 2 case) (rexel-test--new-cwd "session.new_split" sent))))))

(ert-deftest rexel-test-split-waits-for-reattach ()
  "A split while the session is being reattached is refused."
  (rexel-test--with-fake-conn sent
    (setf (rexel--conn-attaching rexel--conn) (list "s"))
    (should-error (rexel-split 'right) :type 'user-error)
    (should-not sent)))

(ert-deftest rexel-test-new-tab-starts-in-the-shell-directory ()
  (rexel-test--with-fake-conn sent
    (setf (rexel--conn-host rexel--conn) "studio")
    (rexel-new-tab "logs")
    (rexel-test--respond rexel--conn (car sent) rexel-test--process-answer)
    (should (equal "/srv/app" (rexel-test--new-cwd "session.new_window" sent)))
    (should (equal "logs" (alist-get 'window_label
                                     (alist-get 'payload (car sent)))))))

(ert-deftest rexel-test-new-session-starts-in-default-directory ()
  "A new session on this machine's server starts in the `default-directory'
of the buffer it was asked from, even when the connection opens later."
  (rexel-test--with-fake-conn sent
    (let ((rexel-session-label-function nil)
          (conn rexel--conn)
          ready)
      (cl-letf (((symbol-function 'rexel--read-host) (lambda () '(nil "sock")))
                ((symbol-function 'rexel--connect)
                 (lambda (_host callback) (setq ready callback))))
        (let ((default-directory "/usr/lib/"))
          (rexel-new-session "work"))
        (with-temp-buffer
          (setq default-directory "/tmp/")
          (funcall ready conn)))
      (let* ((payload (alist-get 'payload (car sent)))
             (window (aref (alist-get 'initial_windows payload) 0))
             (block (alist-get 'block (alist-get 'layout window))))
        (should (equal "work" (alist-get 'label payload)))
        (should (equal "/usr/lib" (alist-get 'cwd (alist-get 'options block))))))))

(ert-deftest rexel-test-pty-out-during-send-waits-for-the-answer ()
  "Bytes typed while a write is being sent follow its answer."
  (rexel-test--with-fake-conn sent
    (let ((buf (current-buffer))
          (nested nil))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (_conn object)
                   (push object sent)
                   (unless nested
                     (setq nested t)
                     (with-current-buffer buf (rexel--pty-out "b"))))))
        (rexel--pty-out "a"))
      (should (= 1 (length sent)))
      (should (equal "a" (rexel-test--sent-data (car sent))))
      (should (equal "b" rexel--out-pending))
      (rexel-test--respond rexel--conn (car sent))
      (should (= 2 (length sent)))
      (should (equal "b" (rexel-test--sent-data (car sent)))))))

(ert-deftest rexel-test-answer-during-send-clears-the-mark ()
  "A write answered while it is being sent leaves no write in flight."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (_conn object)
                   (push object sent)
                   (rexel-test--respond conn object))))
        (rexel--pty-out "a"))
      (should-not rexel--out-inflight))))

(ert-deftest rexel-test-pty-out-during-failed-send-goes-on ()
  "A failed send leaves no write in flight, and bytes typed during it follow."
  (rexel-test--with-fake-conn sent
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (&rest _)
                   (with-current-buffer buf (rexel--pty-out "b"))
                   (error "Boom"))))
        (rexel--pty-out "a"))
      (should-not sent)
      (should-not rexel--out-inflight)
      (rexel--pty-out "c")
      (should (equal "bc" (rexel-test--sent-data (car sent)))))))

(ert-deftest rexel-test-size-requests-serialize-and-take ()
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (setq rexel--size-take t)
    (rexel--resize '(80 . 24))
    (should (equal '("session.own_block")
                   (mapcar (lambda (o) (alist-get 'method o)) sent)))
    ;; Sizes requested meanwhile wait; the latest one follows the take.
    (rexel--resize '(100 . 30))
    (rexel--resize '(120 . 40))
    (should (= 1 (length sent)))
    (rexel-test--respond rexel--conn (car sent))
    (should (equal '((columns . 120) (rows . 40))
                   (alist-get 'args (alist-get 'payload (car sent)))))
    ;; An unchanged size sends nothing more.
    (rexel-test--respond rexel--conn (car sent))
    (rexel--resize '(120 . 40))
    (should (= 2 (length sent)))
    ;; A resize without take sends no own_block.
    (rexel--resize '(90 . 20))
    (should (equal "com.superlogical.terminal.resize"
                   (alist-get 'method (car sent))))
    (should (= 3 (length sent)))))

(ert-deftest rexel-test-resize-during-send-waits-for-the-answer ()
  "A size requested while another is being sent follows its answer."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((buf (current-buffer))
          (nested nil))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (_conn object)
                   (push object sent)
                   (unless nested
                     (setq nested t)
                     (with-current-buffer buf (rexel--resize '(100 . 30)))))))
        (rexel--resize '(80 . 24)))
      (should (= 1 (length sent)))
      (rexel-test--respond rexel--conn (car sent))
      (should (= 2 (length sent)))
      (should (equal '((columns . 100) (rows . 30))
                     (alist-get 'args (alist-get 'payload (car sent))))))))

(ert-deftest rexel-test-size-answer-during-send-clears-the-mark ()
  "A size answered while it is being sent leaves no request in flight."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((conn rexel--conn))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (_conn object)
                   (push object sent)
                   (rexel-test--respond conn object))))
        (rexel--resize '(80 . 24)))
      (should-not rexel--size-inflight))))

(ert-deftest rexel-test-size-failed-send-clears-the-mark ()
  "A size that cannot be sent signals and leaves no request in flight."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (cl-letf (((symbol-function 'rexel--send)
               (lambda (&rest _) (error "Boom"))))
      (should-error (rexel--resize '(80 . 24))))
    (should-not rexel--size-inflight)
    (rexel--resize '(100 . 30))
    (should (= 1 (length sent)))))

(ert-deftest rexel-test-restream-keeps-size-in-flight ()
  "A size request outlives the block's new stream, and sends nothing after it."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (setq rexel--data-state 'live)
        (rexel--resize '(80 . 24))
        (let ((resize (car sent)))
          (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
          (should (eq conn rexel--size-inflight))
          (setq sent nil)
          (rexel-test--respond conn resize)
          (should-not rexel--size-inflight)
          (should-not sent))))))

(ert-deftest rexel-test-restream-during-take-sends-no-size ()
  "A take answered after the block's new stream began sends no resize."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (setq rexel--data-state 'live)
        (setq rexel--size-take t)
        (rexel--resize '(80 . 24))
        (let ((take (car sent)))
          (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
          (setq sent nil)
          (rexel-test--respond conn take)
          (should-not rexel--size-inflight)
          (should-not sent))))))

(ert-deftest rexel-test-resume-takes-and-sizes ()
  "A stream that resumes takes the block and sizes it to its windows."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'welcome
          rexel--stream (rexel--make-stream :resume 'live))
    (set-window-buffer (selected-window) (current-buffer))
    (cl-letf (((symbol-function 'ghostel-fit-window) (rexel-test--fit '(100 . 30))))
      (rexel--on-welcome (rexel-test--welcome (make-string 16 ?t))))
    (should (eq 'live rexel--data-state))
    (should (equal "session.own_block" (alist-get 'method (car sent))))
    (rexel-test--respond rexel--conn (car sent))
    (should (equal '((columns . 100) (rows . 30))
                   (alist-get 'args (alist-get 'payload (car sent)))))))

(ert-deftest rexel-test-theme-requests-serialize ()
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((theme '((background . "#000000"))))
      (cl-letf (((symbol-function 'rexel--theme) (lambda () theme)))
        (rexel--sync-theme)
        (should (equal "com.superlogical.terminal.set_theme"
                       (alist-get 'method (car sent))))
        (should (equal theme (alist-get 'args (alist-get 'payload (car sent)))))
        ;; Colors that change while the request is in flight follow it.
        (setq theme '((background . "#ffffff")))
        (rexel--sync-theme)
        (should (= 1 (length sent)))
        (rexel-test--respond rexel--conn (car sent))
        (should (equal theme (alist-get 'args (alist-get 'payload (car sent)))))
        (rexel-test--respond rexel--conn (car sent))
        (should (= 2 (length sent)))))))

(ert-deftest rexel-test-theme-waits-for-live ()
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'snapshot)
    (rexel--sync-theme)
    (should-not sent)))

(ert-deftest rexel-test-theme-send-error-does-not-signal ()
  (rexel-test--with-fake-conn _sent
    (setq rexel--data-state 'live)
    (cl-letf (((symbol-function 'rexel--send) (lambda (&rest _) (error "Boom"))))
      (rexel--sync-theme))
    (should-not rexel--theme-inflight)))

(ert-deftest rexel-test-reattach-sends-theme-again ()
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (setq rexel--data-state 'live
            rexel--block-id "block:123456"
            rexel--theme-inflight conn)
      (puthash rexel--block-id (current-buffer) (rexel--conn-blocks conn))
      (rexel--reattach conn)
      (rexel-test--respond conn (car sent)
                           `((view . ,(rexel-test--view rexel--block-id))))
      (should (rexel-test--find "com.superlogical.terminal.set_theme" sent)))))

;; Program status

(ert-deftest rexel-test-status-removed ()
  "The records the server removed go, and no others.
Those removed by the terminal's output are left to ghostel."
  (rexel-test--with-fake-conn _sent
    (puthash "b" (current-buffer) (rexel--conn-blocks rexel--conn))
    (cl-flet ((removed (reason &rest ids)
                (rexel--on-block-event
                 rexel--conn
                 `((block_id . "b") (creator_name . ,rexel--terminal-creator)
                   (name . "program_status_removed")
                   (payload . ((ids . ,(vconcat ids)) (reason . ,reason)))))
                (mapcar #'car ghostel-program-status)))
      (dolist (id '("" "build" "test"))
        (ghostel--osc-program-status "working" id nil nil nil nil nil))
      (dolist (reason '("clear" "reset" "prompt"))
        (should (equal '("test" "build" "") (removed reason "" "build"))))
      (should (equal '("test") (removed "foreground" "" "build")))
      (should (equal '("test") (removed "foreground" "gone")))
      (should-not (removed "evicted" "test")))))

(ert-deftest rexel-test-status-replaced-without-notifying ()
  "The server's records replace the buffer's, newest first, and notify nothing.
Reports notify."
  (rexel-test--with-fake-conn sent
    (let ((ghostel-program-status-functions '(ghostel-status-notify))
          (notified nil))
      (cl-letf (((symbol-function 'ghostel--defer)
                 (lambda (&rest args) (push args notified))))
        (setq rexel--data-state 'live)
        (ghostel--osc-program-status "working" "old" nil nil nil nil nil)
        (rexel--fetch-status)
        (should (equal "com.superlogical.terminal.program_status"
                       (alist-get 'method (car sent))))
        (should (equal '((session_id . "s") (block_id . "b"))
                       (alist-get 'payload (car sent))))
        (rexel-test--respond
         rexel--conn (car sent)
         '((records . [((state . "blocked") (kind . "permission") (app . "claude")
                        (effective_app . "claude")
                        (title . "Edit file") (msg . "Allow?")
                        (updated_at . "2026-11-12T15:03:42.100000+01:00"))
                       ((id . "a") (state . "done")
                        (updated_at . "2026-11-12T15:03:42.300000+01:00"))
                       ((id . "c") (state . "working")
                        (updated_at . "2026-11-12T15:03:42.200000+01:00"))])))
        (should (equal '("a" "c" "") (mapcar #'car ghostel-program-status)))
        (should (equal '(:state blocked :kind permission :app "claude"
                         :title "Edit file" :msg "Allow?")
                       (cdr (assoc "" ghostel-program-status))))
        (should (eq 'done (plist-get (cdr (assoc "a" ghostel-program-status))
                                     :state)))
        (should-not (assoc "old" ghostel-program-status))
        (should-not notified)
        (ghostel--osc-program-status "error" "b" nil nil nil nil nil)
        (should notified)))))

(ert-deftest rexel-test-status-pruned-after-redial ()
  "A redial drops the records the server has no more and leaves the others."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (ghostel-status-auto-acknowledge nil))
      (setf (rexel--conn-sessions conn) '(("s" . "work")))
      (setq rexel--data-state 'live)
      (ghostel--osc-program-status "working" "build" nil nil nil nil nil)
      (ghostel--osc-program-status "done" nil nil nil "claude" nil nil)
      (ghostel-status-acknowledge)
      (cl-letf (((symbol-function 'rexel--session-buffers)
                 (let ((buffer (current-buffer))) (lambda (_sid) (list buffer))))
                ((symbol-function 'rexel--apply-view) #'ignore)
                ((symbol-function 'rexel--sync-theme) #'ignore)
                ((symbol-function 'rexel--sync-size) #'ignore))
        (rexel--reattach conn)
        (rexel-test--respond conn (car sent) '((view))))
      (rexel-test--respond
       conn (rexel-test--find "com.superlogical.terminal.program_status" sent)
       '((records . [((state . "done") (app . "claude") (effective_app . "claude"))])))
      (should (equal '(("" :state idle :app "claude")) ghostel-program-status)))))

(ert-deftest rexel-test-status-pruned-after-resume ()
  "A stream that resumes drops the records the server has no more."
  (rexel-test--with-fake-conn sent
    (ghostel--osc-program-status "working" nil nil nil nil nil nil)
    (setq rexel--data-state 'welcome
          rexel--stream (rexel--make-stream :resume 'live))
    (rexel--on-welcome (rexel-test--welcome (make-string 16 ?t)))
    (rexel-test--respond
     rexel--conn (rexel-test--find "com.superlogical.terminal.program_status" sent)
     '((records . [])))
    (should-not ghostel-program-status)))

(ert-deftest rexel-test-status-prune-keeps-reporting ()
  "Without a record to drop, a program that reports its status still does."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (ghostel--osc-program-status "working" "build" nil nil nil nil nil)
    (ghostel--osc-program-status "clear" "build" nil nil nil nil nil)
    (rexel--fetch-status 'prune)
    (rexel-test--respond rexel--conn (car sent) '((records . [])))
    (should (ghostel-status-reporting-p))))

(ert-deftest rexel-test-status-prune-spares-progress ()
  "The record of OSC 9;4 progress, which the server does not list, stays.
A record left by a program that ended does not count as a report."
  (let ((ghostel-status-auto-acknowledge nil))
    (rexel-test--with-fake-conn sent
      (setq rexel--data-state 'live)
      (cl-flet ((prune (records)
                  (rexel--fetch-status 'prune)
                  (rexel-test--respond rexel--conn (car sent)
                                       `((records . ,records)))))
        (ghostel--osc-progress "error" nil)
        (prune [])
        (should (equal '(("" :state error)) ghostel-program-status))
        (ghostel--osc-program-status "done" nil nil nil nil nil nil)
        (ghostel-status--drop-running)
        (prune [((state . "done"))])
        (should (equal '(("" :state done)) ghostel-program-status))
        (should-not (ghostel-status-reporting-p))))))

(ert-deftest rexel-test-status-gone-block-is-quiet ()
  "An answer that the block or the method is gone shows no message."
  (rexel-test--with-fake-conn sent
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest args) (push args messages))))
        (setq rexel--data-state 'live)
        (dolist (code '("not_found" "method_not_found" "session_not_found"))
          (rexel--fetch-status)
          (rexel-test--respond rexel--conn (car sent) nil `((code . ,code))))
        (should-not messages)
        (rexel--fetch-status)
        (rexel-test--respond rexel--conn (car sent) nil
                             '((code . "internal") (message . "no")))
        (should messages)))))

(ert-deftest rexel-test-status-fetched-after-snapshot ()
  "Restoring a snapshot fetches the block's program status."
  (rexel-test--with-fake-conn sent
    (setq ghostel--term 'fake
          rexel--stream (rexel--make-stream :marker "\e_rex1;1;"))
    (setf (rexel--stream-snapshot rexel--stream) (list "snapshot"))
    (cl-letf (((symbol-function 'ghostel-restore-snapshot) #'ignore)
              ((symbol-function 'rexel--sync-theme) #'ignore)
              ((symbol-function 'rexel--sync-size) #'ignore))
      (rexel--restore-snapshot))
    (should (eq 'live rexel--data-state))
    (should (rexel-test--find "com.superlogical.terminal.program_status" sent))))

(ert-deftest rexel-test-theme-names-ghostel-colors ()
  (let ((theme (rexel--theme)))
    (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (alist-get 'background theme)))
    (should (member (alist-get 'scheme theme) '("light" "dark")))
    (should (= 16 (length (alist-get 'palette theme))))
    (should (string-match-p "\\`0=#[0-9a-f]\\{6\\}\\'"
                            (aref (alist-get 'palette theme) 0)))))

(ert-deftest rexel-test-theme-follows-ghostel-theme-colors ()
  "The palette is indexed and a cursor without a color is left out."
  (cl-letf (((symbol-function 'ghostel-theme-colors)
             (lambda () `((foreground . "#eeeeee") (background . "#111111")
                          (cursor . nil) (scheme . dark)
                          (palette . ["#000001" "#000002"])))))
    (should (equal '((foreground . "#eeeeee") (background . "#111111")
                     (scheme . "dark")
                     (palette . ["0=#000001" "1=#000002"]))
                   (rexel--theme))))
  (cl-letf (((symbol-function 'ghostel-theme-colors)
             (lambda () `((foreground . "#eeeeee") (background . "#111111")
                          (cursor . "#ff0000") (scheme . light)
                          (palette . [])))))
    (should (equal '((foreground . "#eeeeee") (background . "#111111")
                     (scheme . "light") (cursor . "#ff0000"))
                   (rexel--theme)))))

(ert-deftest rexel-test-resize-message-sizes-terminal ()
  "The server's `resize' message gives the terminal its size."
  (with-temp-buffer
    (let (sizes)
      (cl-letf (((symbol-function 'ghostel-set-size)
                 (lambda (size) (push size sizes))))
        (rexel--handle-message "{\"type\":\"resize\",\"cols\":100,\"rows\":30}")
        (rexel--handle-message "{\"type\":\"resize\",\"cols\":0,\"rows\":30}")
        (rexel--handle-message "{\"type\":\"resize\"}"))
      (should (equal '((100 . 30)) sizes)))))

(ert-deftest rexel-test-end-stream-notes-reason-once ()
  "An ended stream notes the reason in the terminal, a closed one does not."
  (with-temp-buffer
    (let (written)
      (setq rexel--data-state 'live)
      (cl-letf (((symbol-function 'ghostel-write-output)
                 (lambda (bytes) (push bytes written))))
        (rexel--end-stream (current-buffer) "gone")
        (rexel--end-stream (current-buffer) "gone again"))
      (should (eq 'closed rexel--data-state))
      (should (equal '("\r\n[rexel: gone]\r\n") written)))))

(ert-deftest rexel-test-commands-need-the-native-module ()
  "Without ghostel's native module the commands end before they connect."
  (cl-letf (((symbol-function 'ghostel-ensure-module)
             (lambda () (user-error "No module")))
            ((symbol-function 'rexel--read-host)
             (lambda (&rest _) (ert-fail "asked for a host")))
            ((symbol-function 'rexel--connect)
             (lambda (&rest _) (ert-fail "connected")))
            ((symbol-function 'rexel--connect-directory)
             (lambda (&rest _) (ert-fail "connected"))))
    (should-error (rexel) :type 'user-error)
    (should-error (rexel-attach) :type 'user-error)
    (should-error (rexel-attach-all) :type 'user-error)
    (should-error (rexel-new-session) :type 'user-error)
    (rexel-test--with-fake-conn sent
      (let ((rexel--conns (list rexel--conn)))
        (should-error (rexel-attach-session nil "a") :type 'user-error)
        (should-error (rexel-create-session nil) :type 'user-error)
        (should-error (rexel-create-tab nil "a") :type 'user-error)
        (should-not sent)))))

(ert-deftest rexel-test-size-requests-wait-for-live ()
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'snapshot)
    (setq rexel--size-take t)
    (rexel--resize '(80 . 24))
    (should-not sent)
    (should-not rexel--requested-size)))

(ert-deftest rexel-test-sync-size-takes-with-fitted-size ()
  "A shown block is taken with the size ghostel asks for, if it asks."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (cl-letf (((symbol-function 'ghostel-fit-window) (rexel-test--fit '(80 . 24))))
      (rexel--sync-size))
    (should-not sent)
    (set-window-buffer (selected-window) (current-buffer))
    ;; ghostel asks for no size in copy mode, and when the mode is left.
    (cl-letf (((symbol-function 'ghostel-fit-window) (rexel-test--fit nil)))
      (rexel--sync-size))
    (should-not sent)
    (rexel--resize '(80 . 24))
    (should (equal "session.own_block" (alist-get 'method (car sent))))
    (rexel-test--respond rexel--conn (car sent))
    (should (equal '((columns . 80) (rows . 24))
                   (alist-get 'args (alist-get 'payload (car sent)))))))

(ert-deftest rexel-test-new-size-takes-focused-block ()
  "A size ghostel asks for takes the block only while the block is focused."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((focused nil))
      (cl-letf (((symbol-function 'ghostel-buffer-focused-p)
                 (lambda (_buffer) focused)))
        (rexel--resize '(80 . 24))
        (should (equal "com.superlogical.terminal.resize"
                       (alist-get 'method (car sent))))
        (rexel-test--respond rexel--conn (car sent))
        (setq focused t)
        ;; The size asked for last takes nothing.
        (rexel--resize '(80 . 24))
        (should (= 1 (length sent)))
        (rexel--resize '(100 . 30))
        (should (equal "session.own_block" (alist-get 'method (car sent))))
        (rexel-test--respond rexel--conn (car sent))
        (should (equal '((columns . 100) (rows . 30))
                       (alist-get 'args (alist-get 'payload (car sent)))))))))

(ert-deftest rexel-test-selected-window-takes-in-focused-frame ()
  "Selecting a block's window focuses the block, and takes it with the focus."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((state nil)
          (window (selected-window)))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) state))
                ((symbol-function 'ghostel-fit-window) (rexel-test--fit '(80 . 24))))
        (set-window-buffer window (current-buffer))
        (rexel--window-selected window)
        (should (equal '("session.focus_block")
                       (mapcar (lambda (o) (alist-get 'method o)) sent)))
        (dolist (focus '(t unknown))
          (setq state focus
                sent nil
                rexel--size-inflight nil)
          (rexel--window-selected window)
          (should (equal '("session.own_block" "session.focus_block")
                         (mapcar (lambda (o) (alist-get 'method o)) sent))))))))

(ert-deftest rexel-test-focused-frame-takes-its-selected-block ()
  "A frame that gets the focus takes the block in its selected window, once."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((state nil)
          (timers nil)
          (rexel--focus-timer nil)
          (window (selected-window)))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) state))
                ((symbol-function 'ghostel-fit-window) (rexel-test--fit '(80 . 24)))
                ((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest _)
                   (push function timers) 'timer)))
        (set-window-buffer window (current-buffer))
        (rexel--focus-changed)
        (rexel--focus-changed)
        (should (= 1 (length timers)))
        (should-not sent)
        (funcall (pop timers))
        (should-not sent)
        (setq state t)
        (rexel--focus-changed)
        (funcall (pop timers))
        (should (equal '("session.own_block")
                       (mapcar (lambda (o) (alist-get 'method o)) sent)))
        ;; No block is selected there.
        (setq sent nil
              rexel--size-inflight nil)
        (with-temp-buffer
          (set-window-buffer window (current-buffer))
          (rexel--take-focused))
        (should-not sent)))))

(ert-deftest rexel-test-owner-follows-view ()
  "A block's owner is the one the session's view names."
  (rexel-test--with-fake-conn sent
    (let* ((conn rexel--conn)
           (view (rexel-test--view "block:123456"))
           (block (aref (alist-get 'blocks
                                   (aref (alist-get 'layers
                                                    (aref (alist-get 'windows view) 0))
                                         0))
                        0)))
      (rexel-test--with-attached-block conn
        (rexel--apply-view conn "s" view)
        (should-not rexel--owner)
        (nconc block (list (cons 'owner "client:other")))
        (rexel--apply-view conn "s" view)
        (should (equal "client:other" rexel--owner))))))

(ert-deftest rexel-test-size-tag-names-another-owner ()
  "The mode line tag shows while another client owns a live block."
  (rexel-test--with-fake-conn sent
    (setf (rexel--conn-client-id rexel--conn) "client:me")
    (setq rexel--data-state 'live
          ghostel--term-cols 183
          ghostel--term-rows 138)
    (should-not (rexel--size-tag))
    (setq rexel--owner "client:me")
    (should-not (rexel--size-tag))
    (setq rexel--owner "client:other")
    (should (equal "[Sized by another client 183x138] "
                   (substring-no-properties (rexel--size-tag))))
    (setq rexel--data-state 'closed)
    (should-not (rexel--size-tag))
    ;; A terminal that is gone has no size to name.
    (setq rexel--data-state 'live)
    (let ((ghostel--term-cols nil))
      (should-not (rexel--size-tag)))
    ;; A server that names no client ID tells nothing about the owner.
    (setf (rexel--conn-client-id rexel--conn) t)
    (should-not (rexel--size-tag))
    (should-not sent)))

(ert-deftest rexel-test-size-tag-click-takes-block ()
  "Mouse-1 on the mode line tag takes the block of the clicked window."
  (rexel-test--with-fake-conn sent
    (setq rexel--data-state 'live)
    (let ((window (selected-window)))
      (cl-letf (((symbol-function 'ghostel-fit-window) (rexel-test--fit '(80 . 24))))
        (set-window-buffer window (current-buffer))
        (with-temp-buffer
          (rexel--size-tag-take `(mouse-1 (,window mode-line (0 . 0) 0))))
        (should (equal "session.own_block" (alist-get 'method (car sent))))))))

(ert-deftest rexel-test-ws-filter-buffers-whole-frames ()
  (let* ((ws (websocket-inner-create :conn nil :url "u" :ready-state 'open))
         (proc (make-pipe-process :name "rexel-test" :noquery t))
         ;; Binary frame with a 16-bit length of 300.
         (frame (concat (unibyte-string #x82 126 1 44) (make-string 300 ?x)))
         calls)
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-outer-filter)
                   (lambda (ws out)
                     (push out calls)
                     ;; Like websocket.el: keep input until the frame is whole.
                     (let ((text (concat (websocket-inflight-input ws) out)))
                       (setf (websocket-inflight-input ws)
                             (and (< (length text) (length frame)) text))))))
          (process-put proc :websocket ws)
          (dolist (range '((0 . 10) (10 . 100) (100 . 303) (303 . nil)))
            (rexel--ws-filter proc (substring frame (car range) (cdr range))))
          (should (equal (list (substring frame 10) (substring frame 0 10))
                         calls))
          (should-not (websocket-inflight-input ws))
          (should (<= (- (float-time) 5) (process-get proc :last-read))))
      (delete-process proc))))

(ert-deftest rexel-test-ws-filter-drops-ping-behind-closing-message ()
  (let ((ws (rexel-test--ws))
        (messages 0))
    (setf (websocket-on-message ws)
          (lambda (ws _frame)
            (cl-incf messages)
            (delete-process (websocket-conn ws))))
    (unwind-protect
        (progn
          ;; A binary frame, then a ping.
          (rexel--ws-filter (websocket-conn ws)
                            (unibyte-string #x82 1 ?m #x89 1 ?p))
          (should (= 1 messages)))
      (rexel-test--ws-delete ws))))

(defun rexel-test--frame (opcode payload)
  "Return a server frame of OPCODE with PAYLOAD, a unibyte string."
  (let ((n (length payload)))
    (concat (unibyte-string (logior #x80 opcode))
            (cond ((< n 126) (unibyte-string n))
                  ((< n 65536) (unibyte-string 126 (ash n -8) (logand n 255)))
                  (t (apply #'unibyte-string 127
                            (mapcar (lambda (i) (logand 255 (ash n (* -8 i))))
                                    '(7 6 5 4 3 2 1 0)))))
            payload)))

(defun rexel-test--streamed (wire cut)
  "Feed WIRE to a streaming connection in reads of CUT bytes.
Return (PIECES . PONGS): the payloads the message handler got, and the
payloads of the pongs websocket.el sent."
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         pieces pongs)
    (process-put process :streaming t)
    ;; As a stream's handler does, ask for the payload as it arrives.
    (setf (websocket-on-message ws)
          (lambda (_ws frame)
            (push (websocket-frame-payload frame) pieces)
            (process-put process :streaming t)))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send)
                   (lambda (_ws frame)
                     (push (websocket-frame-payload frame) pongs))))
          (let ((pos 0))
            (while (< pos (length wire))
              (rexel--ws-filter process
                                (substring wire pos (min (length wire) (+ pos cut))))
              (setq pos (+ pos cut))))
          (cons (nreverse pieces) (nreverse pongs)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-passes-payload-as-it-arrives ()
  (let* ((small "abc")
         (medium (make-string 300 ?m))
         (large (make-string 70000 ?L))
         (key (unibyte-string 1 2 3 4))
         (wire (concat (rexel-test--frame 2 small)
                       (rexel-test--frame 2 medium)
                       (rexel-test--frame 9 "ping")
                       (rexel-test--frame 2 "")
                       (rexel-test--frame 2 large)
                       ;; A message in two fragments, a ping between them.
                       (unibyte-string #x02 2 ?f ?r)
                       (rexel-test--frame 9 "between")
                       (unibyte-string #x80 2 ?a ?g)
                       ;; A masked frame.
                       (unibyte-string #x82 (logior #x80 4)) key
                       (websocket-mask key "mask")))
         (payload (concat small medium large "fragmask")))
    ;; Reads of every small size cut each header at every byte.
    (dolist (cut (append (number-sequence 1 12) '(127 4096 65536 100000)))
      (pcase-let ((`(,pieces . ,pongs) (rexel-test--streamed wire cut)))
        (should (equal payload (apply #'concat pieces)))
        ;; The empty message arrives as one, and no piece of another is empty.
        (should (= 1 (seq-count (lambda (piece) (equal piece "")) pieces)))
        (should (equal '("ping" "between") pongs))))
    ;; Frames that arrive whole are passed on whole.
    (let ((pieces (car (rexel-test--streamed wire 100000))))
      (should (equal (list small medium "" large "fr" "ag" "mask") pieces)))))

(ert-deftest rexel-test-ws-stream-does-not-wait-for-the-whole-frame ()
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         (wire (rexel-test--frame 2 (make-string 70000 ?x)))
         (middle (substring wire 5000 60000))
         pieces)
    (process-put process :streaming t)
    (setf (websocket-on-message ws)
          (lambda (_ws frame) (push (websocket-frame-payload frame) pieces)))
    (unwind-protect
        (progn
          ;; The header is 10 bytes.
          (rexel--ws-filter process (substring wire 0 5000))
          (should (equal (list (make-string 4990 ?x)) pieces))
          ;; A read that is all payload is passed on as it is.
          (rexel--ws-filter process middle)
          (should (eq middle (car pieces)))
          (rexel--ws-filter process (substring wire 60000))
          (should (equal '(10010 55000 4990) (mapcar #'length pieces))))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-keeps-order-when-read-again ()
  ;; A handler that waits for room in a socket has Emacs read the
  ;; connection again.
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         (a (make-string 10 ?a))
         (b (make-string 100 ?b))
         (c (make-string 20 ?c))
         (wire (concat (rexel-test--frame 2 a) (rexel-test--frame 2 b)
                       (rexel-test--frame 2 c)))
         ;; The first read ends inside the second frame.
         (cut (+ 2 10 2 50))
         again pieces)
    (process-put process :in-order t)
    (process-put process :streaming t)
    (setf (websocket-on-message ws)
          (lambda (_ws frame)
            (push (websocket-frame-payload frame) pieces)
            (unless again
              (setq again t)
              (rexel--ws-filter process (substring wire cut (+ cut 30)))
              (rexel--ws-filter process (substring wire (+ cut 30))))))
    (unwind-protect
        (progn
          (rexel--ws-filter process (substring wire 0 cut))
          (should (equal (concat a b c) (apply #'concat (reverse pieces))))
          (should-not (websocket-inflight-input ws))
          (should (= 0 (process-get process :payload-left)))
          (should-not (process-get process :queued)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-starts-with-the-reads-held-back ()
  ;; Two reads arrive inside the handler of the WELCOME.  The first is
  ;; held back as part of a frame; the second comes after the handler
  ;; asked for the payload as it arrives.
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         (welcome (make-string 32 ?w))
         (snapshot (make-string 300 ?s))
         (wire (concat (rexel-test--frame 2 welcome)
                       (rexel-test--frame 2 snapshot)))
         (first t)
         running overlapped pieces)
    (process-put process :in-order t)
    (setf (websocket-on-message ws)
          (lambda (_ws frame)
            (when running
              (setq overlapped t))
            (setq running t)
            (push (websocket-frame-payload frame) pieces)
            (let ((welcomed first))
              (setq first nil)
              (when welcomed
                (rexel--ws-filter process (substring wire 134 234)))
              (process-put process :streaming t)
              (when welcomed
                (rexel--ws-filter process (substring wire 234 300))))
            (setq running nil)))
    (unwind-protect
        (progn
          ;; The WELCOME's frame is 34 bytes, the next header 4.
          (rexel--ws-filter process (substring wire 0 134))
          (should (equal '(262 32) (mapcar #'length pieces)))
          (should-not overlapped)
          (should-not (process-get process :queued))
          (rexel--ws-filter process (substring wire 300))
          (should (equal (concat welcome snapshot)
                         (apply #'concat (reverse pieces)))))
      (rexel-test--ws-delete ws))))

(defun rexel-test--stream-order (reads inner &optional streaming)
  "Feed READS to the connection of a stream and return the payloads handled.
The handler of the first message has Emacs read INNER meanwhile, then
asks for the payload as it arrives, as a stream's handler does.  With
STREAMING non-nil the connection does so from the start."
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         (first t)
         running overlapped pieces)
    (process-put process :in-order t)
    (process-put process :streaming streaming)
    (setf (websocket-on-message ws)
          (lambda (_ws frame)
            (when running
              (setq overlapped t))
            (setq running t)
            (push (websocket-frame-payload frame) pieces)
            (when first
              (setq first nil)
              (rexel--ws-filter process inner))
            (process-put process :streaming t)
            (setq running nil)))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send) #'ignore))
          (dolist (read reads)
            (rexel--ws-filter process read))
          (should-not overlapped)
          (should-not (process-get process :queued))
          (nreverse pieces))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-keeps-order-before-it-streams ()
  ;; A resume: the WELCOME arrives with a whole message and the start of
  ;; the next, whose rest Emacs reads inside the WELCOME's handler.
  (let* ((welcome (make-string 32 ?w))
         (a (make-string 50 ?a))
         (b (make-string 200 ?b))
         (wire (concat (rexel-test--frame 2 welcome) (rexel-test--frame 2 a)
                       (rexel-test--frame 2 b)))
         (cut (+ 34 52 100))
         (pieces (rexel-test--stream-order (list (substring wire 0 cut))
                                           (substring wire cut))))
    (should (equal (list welcome a) (seq-take pieces 2)))
    (should (equal b (apply #'concat (nthcdr 2 pieces))))))

(ert-deftest rexel-test-ws-stream-keeps-order-after-a-cut-frame ()
  ;; A ping that a read cuts ends the streaming until the next message.
  ;; Its rest arrives with two whole messages and the start of a third,
  ;; whose rest Emacs reads inside the handler of the first.
  (let* ((a (make-string 50 ?a))
         (b (make-string 60 ?b))
         (c (make-string 200 ?c))
         (wire (concat (rexel-test--frame 9 (make-string 100 ?p))
                       (rexel-test--frame 2 a) (rexel-test--frame 2 b)
                       (rexel-test--frame 2 c)))
         (cut (+ 102 52 62 100))
         (pieces (rexel-test--stream-order
                  (list (substring wire 0 40) (substring wire 40 cut))
                  (substring wire cut) t)))
    (should (equal (list a b) (seq-take pieces 2)))
    (should (equal c (apply #'concat (nthcdr 2 pieces))))))

(ert-deftest rexel-test-stream-asks-for-its-payload-after-the-welcome ()
  (let ((ws (rexel-test--ws))
        handler)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'rexel--open-data-ws)
                     (lambda (_protocol _hello on-message &rest _)
                       (setq handler on-message)
                       ws)))
            (setq rexel--data-state 'welcome rexel--stream (rexel--make-stream))
            (rexel--open-stream "hello"))
          (let ((process (websocket-conn ws))
                (receive (lambda (bytes)
                           (funcall handler ws
                                    (make-websocket-frame
                                     :opcode 'binary :payload bytes
                                     :completep t)))))
            (should (process-get process :in-order))
            (should-not (process-get process :streaming))
            (funcall receive (rexel-test--welcome (make-string 16 ?t)))
            (should (eq rexel--data-state 'snapshot))
            (should (process-get process :streaming))
            ;; The connection of a stream the buffer has replaced stays as
            ;; it is.
            (process-put process :streaming nil)
            (setq rexel--stream (rexel--make-stream))
            (funcall receive "x")
            (should-not (process-get process :streaming))))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-keeps-the-read-after-an-error ()
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         pieces)
    (process-put process :streaming t)
    (setf (websocket-on-message ws)
          (lambda (_ws frame) (push (websocket-frame-payload frame) pieces)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'websocket-send)
                     (lambda (&rest _) (error "No pong"))))
            (should-error
             (rexel--ws-filter process (concat (rexel-test--frame 2 "before")
                                               (rexel-test--frame 9 "ping")
                                               (rexel-test--frame 2 "after")))))
          (should (equal '("before") pieces))
          (rexel--ws-filter process (rexel-test--frame 2 "next"))
          (should (equal '("next" "after" "before") pieces)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-leaves-a-cut-frame-to-websocket ()
  ;; A text frame is not the stream's: cut by a read, it is collected whole.
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         (wire (rexel-test--frame 1 (make-string 300 ?t)))
         texts)
    (process-put process :streaming t)
    (setf (websocket-on-message ws)
          (lambda (_ws frame) (push (websocket-frame-payload frame) texts)))
    (unwind-protect
        (progn
          (rexel--ws-filter process (substring wire 0 100))
          (should-not (process-get process :streaming))
          (should-not texts)
          (rexel--ws-filter process (substring wire 100 200))
          (rexel--ws-filter process (substring wire 200))
          (should (equal (list (make-string 300 ?t)) texts)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-stops-at-close ()
  (let* ((ws (rexel-test--ws))
         (process (websocket-conn ws))
         (messages 0))
    (process-put process :streaming t)
    (setf (websocket-on-message ws) (lambda (&rest _) (cl-incf messages)))
    (unwind-protect
        (progn
          (rexel--ws-filter process (concat (rexel-test--frame 2 "a")
                                            (rexel-test--frame 8 "")
                                            (rexel-test--frame 2 "b")))
          (should (= 1 messages))
          (should-not (process-live-p process)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-ws-stream-reads-what-an-exited-command-left ()
  (let* ((process (make-process :name "rexel-test" :noquery t :coding 'binary
                                :connection-type 'pipe :filter #'rexel--ws-filter
                                :command '("printf" "\\202\\001a\\202\\001b")))
         (ws (websocket-inner-create :conn process :url "u" :ready-state 'open))
         pieces)
    (process-put process :websocket ws)
    (process-put process :streaming t)
    (setf (websocket-on-message ws)
          (lambda (_ws frame) (push (websocket-frame-payload frame) pieces)))
    ;; Emacs is busy until the command has exited.
    (call-process "sleep" nil nil nil "0.2")
    (should-not (process-live-p process))
    (while (accept-process-output process 0.1))
    (should (equal '("b" "a") pieces))))

(defun rexel-test--ws (&optional state silence)
  "Return a WebSocket in STATE, by default `open', on a pipe process.
The process was last read from SILENCE seconds ago, by default now."
  (let* ((process (make-pipe-process :name "rexel-test" :noquery t))
         (ws (websocket-inner-create :conn process :url "u"
                                     :on-close #'ignore
                                     :ready-state (or state 'open))))
    (process-put process :websocket ws)
    (process-put process :last-read (- (float-time) (or silence 0)))
    ws))

(defun rexel-test--ws-delete (ws)
  "Delete the process of WS and its pending probe."
  (let ((process (websocket-conn ws)))
    (when (process-get process :probe)
      (cancel-timer (process-get process :probe)))
    (delete-process process)))

(ert-deftest rexel-test-keepalive-probes-silent-connections ()
  (let* ((silent (rexel-test--ws 'open 100))
         (recent (rexel-test--ws 'open))
         (opening (rexel-test--ws 'connecting 100))
         (all (list silent recent opening))
         (rexel--keepalive-timer nil)
         pinged)
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send)
                   (lambda (ws frame)
                     (push (list ws (websocket-frame-opcode frame)
                                 (websocket-frame-payload frame))
                           pinged))))
          (rexel--keepalive)
          (should (= 1 (length pinged)))
          (should (eq silent (caar pinged)))
          ;; The server closes on a ping without payload.
          (should (equal '(ping "rexel") (cdar pinged)))
          (should (process-get (websocket-conn silent) :probe))
          (should-not (process-get (websocket-conn opening) :probe))
          (should (memq rexel--keepalive-timer timer-list))
          ;; With no connection left the timer stops.
          (mapc #'rexel-test--ws-delete all)
          (rexel--keepalive)
          (should-not rexel--keepalive-timer))
      (mapc #'rexel-test--ws-delete all)
      (when rexel--keepalive-timer
        (cancel-timer rexel--keepalive-timer)))))

(ert-deftest rexel-test-probe-closes-unanswered-connection ()
  (let* ((ws (rexel-test--ws 'open 1))
         (process (websocket-conn ws))
         (pings 0))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send)
                   (lambda (&rest _) (cl-incf pings))))
          (rexel--probe ws)
          ;; One probe at a time.
          (rexel--probe ws)
          (should (= 1 pings))
          ;; Something arrived meanwhile.
          (process-put process :last-read (+ (float-time) 1))
          (timer-event-handler (process-get process :probe))
          (should (process-live-p process))
          (should-not (process-get process :probe))
          (process-put process :last-read (- (float-time) 1))
          (rexel--probe ws)
          (should (= 2 pings))
          ;; An answer Emacs has not read yet counts.
          (cl-letf (((symbol-function 'accept-process-output)
                     (lambda (process &rest _)
                       (process-put process :last-read (+ (float-time) 1)))))
            (timer-event-handler (process-get process :probe)))
          (should (process-live-p process))
          (process-put process :last-read (- (float-time) 1))
          (rexel--probe ws)
          (should (= 3 pings))
          (timer-event-handler (process-get process :probe))
          (should-not (process-live-p process)))
      (rexel-test--ws-delete ws))))

(defun rexel-test--expire (write)
  "Run the timer of WRITE as if it were past its deadline."
  (setf (rexel--write-deadline write) 0)
  (timer-event-handler (rexel--write-timer write)))

(ert-deftest rexel-test-write-stall-ends-innermost-write ()
  "A write held up by one to another socket is not what stalled."
  (let (stalled
        (rexel--writes-overdue nil))
    (rexel--watched-write
     'outer (lambda () (push 'outer stalled))
     (lambda ()
       (let ((outer (car rexel--writes)))
         (rexel--watched-write
          'inner (lambda () (push 'inner stalled))
          (lambda ()
            (rexel-test--expire outer)
            (should-not stalled)
            (should (equal (list outer) rexel--writes-overdue))
            (should (memq (rexel--write-timer outer) timer-list))
            (rexel-test--expire (car rexel--writes))
            (should (equal '(inner) stalled))))
         (should (equal (list outer) rexel--writes-overdue))
         ;; Once the inner write is gone the outer one is the innermost.
         (rexel-test--expire outer)
         (should (equal '(outer inner) stalled)))))
    (should-not rexel--writes-overdue)
    (should-not rexel--writes)
    (should-not (seq-find (lambda (timer)
                            (eq (timer--function timer) #'rexel--write-stalled))
                          timer-list))))

(ert-deftest rexel-test-write-queued-behind-another-is-not-stalled ()
  "A write to a busy socket waits for the earlier write, whose time counts."
  (let (stalled
        (rexel--writes-overdue nil))
    (rexel--watched-write
     'socket (lambda () (push 'earlier stalled))
     (lambda ()
       (let ((earlier (car rexel--writes)))
         (rexel--watched-write
          'other #'ignore
          (lambda ()
            (rexel--watched-write
             'socket (lambda () (push 'queued stalled))
             (lambda ()
               (let ((queued (car rexel--writes)))
                 (rexel-test--expire queued)
                 (should-not stalled)
                 (should-not rexel--writes-overdue)
                 (rexel-test--expire earlier)
                 (should (equal '(earlier) stalled))))
             0))
          0)))
     0)))

(ert-deftest rexel-test-new-writes-do-not-buy-a-stalled-socket-time ()
  "A queued write adds its bytes' time to the earliest write, nothing more."
  (rexel--watched-write
   'socket #'ignore
   (lambda ()
     (let* ((earliest (car rexel--writes))
            (deadline (rexel--write-deadline earliest)))
       (rexel--watched-write 'other #'ignore #'ignore (* 10 rexel--write-rate))
       (should (= deadline (rexel--write-deadline earliest)))
       (rexel--watched-write 'socket #'ignore #'ignore (* 10 rexel--write-rate))
       (should (= (+ deadline 10) (rexel--write-deadline earliest)))
       (rexel--watched-write 'socket #'ignore #'ignore (/ rexel--write-rate 4))
       (should (< (abs (- (+ deadline 10.25) (rexel--write-deadline earliest)))
                  1e-6))))
   0))

(ert-deftest rexel-test-write-in-time-is-left-alone ()
  "A tick before the deadline, moved by bytes or a handler, gives up nothing."
  (let (stalled)
    (rexel--watched-write
     'socket (lambda () (push 'write stalled))
     (lambda ()
       (let ((write (car rexel--writes)))
         (timer-event-handler (rexel--write-timer write))
         (should-not stalled)
         (setf (rexel--write-deadline write) (- (float-time) 1))
         (rexel--watched-write 'socket #'ignore
                               (lambda ()
                                 (timer-event-handler (rexel--write-timer write))
                                 (should-not stalled))
                               (* 10 rexel--write-rate))
         (setf (rexel--write-deadline write) (+ (float-time) 0.1))
         (rexel--unwatched (lambda () (sleep-for 0.15)))
         (timer-event-handler (rexel--write-timer write))
         (should-not stalled)))
     0)))

(ert-deftest rexel-test-prompt-counts-before-the-handler-writes ()
  "A write of the handler itself finds the prompt's time counted."
  (rexel--watched-write
   'socket #'ignore
   (lambda ()
     (let* ((write (car rexel--writes))
            (deadline (rexel--write-deadline write)))
       (rexel--unwatched
        (lambda ()
          (sleep-for 0.03)
          (rexel--watched-write
           'socket #'ignore
           (lambda ()
             (should (<= 0.02 (- (rexel--write-deadline write) deadline))))
           0)
          ;; Counted once: the time before the write does not come back.
          (setq deadline (rexel--write-deadline write))))
       (should (< (- (rexel--write-deadline write) deadline) 0.02))))
   0))

(ert-deftest rexel-test-a-stall-under-a-handler-has-a-bound ()
  "While the handler's own write waits, no further time is counted."
  (rexel--watched-write
   'socket #'ignore
   (lambda ()
     (let ((write (car rexel--writes)))
       (rexel--unwatched
        (lambda ()
          (rexel--watched-write
           'socket #'ignore
           (lambda ()
             (let ((deadline (rexel--write-deadline write)))
               (sleep-for 0.02)
               (rexel--write-stalled (car rexel--writes))
               (should (= deadline (rexel--write-deadline write)))))
           0)))))
   0))

(ert-deftest rexel-test-overdue-set-below-an-outer-handler ()
  "A handler outside a write does not excuse it from holding uploads back."
  (let ((rexel--writes-overdue nil))
    (rexel--unwatched
     (lambda ()
       (rexel--watched-write
        'held #'ignore
        (lambda ()
          (let ((held (car rexel--writes)))
            (rexel--watched-write
             'other #'ignore
             (lambda ()
               (rexel-test--expire held)
               (should (equal (list held) rexel--writes-overdue)))
             0)))
        0)))))

(ert-deftest rexel-test-stall-is-looked-at-every-second ()
  (rexel--watched-write
   nil #'ignore
   (lambda ()
     (should (= 1 (timer--repeat-delay (rexel--write-timer (car rexel--writes))))))))

(ert-deftest rexel-test-overdue-writes-are-held-separately ()
  "One overdue write ending does not release another."
  (let ((rexel--writes-overdue nil))
    (rexel--watched-write
     'first #'ignore
     (lambda ()
       (let ((first (car rexel--writes)))
         (rexel--watched-write
          'second #'ignore
          (lambda ()
            (let ((second (car rexel--writes)))
              (rexel--watched-write
               'third #'ignore
               (lambda ()
                 (rexel-test--expire first)
                 (rexel-test--expire second)
                 (rexel-test--expire first)
                 (should (= 2 (length rexel--writes-overdue))))
               0)))
          0)
         (should (equal (list first) rexel--writes-overdue))))
     0)
    (should-not rexel--writes-overdue)))

(ert-deftest rexel-test-write-timer-goes-with-its-write ()
  "A write that ends, or signals, leaves no timer."
  (should (eq 'done (rexel--watched-write nil #'ignore (lambda () 'done))))
  (should-error (rexel--watched-write nil #'ignore (lambda () (error "Boom"))))
  (should-not rexel--writes)
  (should-not (seq-find (lambda (timer)
                          (eq (timer--function timer) #'rexel--write-stalled))
                        timer-list)))

(ert-deftest rexel-test-write-time-grows-with-its-size ()
  (rexel--watched-write
   nil #'ignore
   (lambda ()
     (should (< -11 (timer-until (rexel--write-timer (car rexel--writes))
                                 (current-time))
                -9))))
  (rexel--watched-write
   nil #'ignore
   (lambda ()
     (should (< -75 (timer-until (rexel--write-timer (car rexel--writes))
                                 (current-time))
                -70)))
   (* 1024 1024)))

(ert-deftest rexel-test-send-tells-the-size-of-its-write ()
  (let ((conn (rexel--make-conn :ws (rexel-test--ws)))
        seconds)
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send-text)
                   (lambda (_ws _text)
                     (setq seconds (- (timer-until
                                       (rexel--write-timer (car rexel--writes))
                                       (current-time)))))))
          ;; Three bytes each.
          (rexel--send conn `((data . ,(make-string 54614 ?日))))
          (should (< 19 seconds 21)))
      (rexel-test--ws-delete (rexel--conn-ws conn)))))

(ert-deftest rexel-test-unwatched-holds-every-write ()
  "No write counts as stalled while a handler runs, and gets its time back."
  (let (stalled
        (rexel--writes-overdue nil))
    (rexel--watched-write
     'outer (lambda () (push 'outer stalled))
     (lambda ()
       (rexel--watched-write
        'inner (lambda () (push 'inner stalled))
        (lambda ()
          (let* ((writes rexel--writes)
                 (deadlines (mapcar #'rexel--write-deadline writes))
                 (rexel--writes-overdue (list (car writes))))
            (rexel--unwatched
             (lambda ()
               (should-not (rexel--write-blocking))
               (should-not rexel--writes-overdue)
               (dolist (write writes)
                 (timer-event-handler (rexel--write-timer write)))
               (should-not rexel--writes-overdue)
               (sleep-for 0.02)))
            (should-not stalled)
            (should (equal writes rexel--writes))
            (should (equal (list (car writes)) rexel--writes-overdue))
            (cl-mapc (lambda (write deadline)
                       (should (> (rexel--write-deadline write) (+ deadline 0.01))))
                     writes deadlines)
            (rexel-test--expire (car writes))
            (should (equal '(inner) stalled)))))))))

(ert-deftest rexel-test-unwatched-gives-time-back-after-an-error ()
  (rexel--watched-write
   nil #'ignore
   (lambda ()
     (let* ((write (car rexel--writes))
            (deadline (rexel--write-deadline write)))
       (should-error (rexel--unwatched (lambda ()
                                         (sleep-for 0.02)
                                         (error "Boom"))))
       (should (> (rexel--write-deadline write) deadline))))))

(ert-deftest rexel-test-big-write-outlives-the-filter-it-runs-in ()
  "A filter on a socket does not cut a write sent from its message handler."
  (let (stalled)
    (rexel--watched-write
     'socket (lambda () (push 'filter stalled))
     (lambda ()
       (let ((filter (car rexel--writes)))
         (rexel--unwatched
          (lambda ()
            (rexel--watched-write
             'socket (lambda () (push 'write stalled))
             (lambda ()
               (should (> (rexel--write-deadline (car rexel--writes))
                          (+ (float-time) 70)))
               (rexel-test--expire filter)
               (should-not stalled)
               (rexel-test--expire (car rexel--writes))
               (should (equal '(write) stalled)))
             (* 1024 1024)))))))))

(ert-deftest rexel-test-pong-queues-behind-a-write ()
  "A filter nested in a write to its socket waits for that write."
  (let (stalled)
    (rexel--watched-write
     'socket (lambda () (push 'write stalled))
     (lambda ()
       (let ((write (car rexel--writes)))
         (rexel--watched-write
          'socket (lambda () (push 'filter stalled))
          (lambda ()
            (should (eq write (rexel--write-blocking)))
            (rexel-test--expire (car rexel--writes))
            (should-not stalled)))))
     0)))

(ert-deftest rexel-test-write-blocking-is-the-earliest-to-the-socket ()
  (rexel--watched-write
   'socket #'ignore
   (lambda ()
     (let ((earliest (car rexel--writes)))
       (rexel--watched-write
        'socket #'ignore
        (lambda ()
          (rexel--watched-write
           'socket #'ignore
           (lambda ()
             (should (eq earliest (rexel--write-blocking))))
           0))
        0)))
   0))

(ert-deftest rexel-test-nested-handlers-count-their-time-once ()
  (rexel--watched-write
   nil #'ignore
   (lambda ()
     (let* ((write (car rexel--writes))
            (deadline (rexel--write-deadline write))
            (began (float-time)))
       (rexel--unwatched
        (lambda ()
          (rexel--unwatched (lambda () (sleep-for 0.02)))
          (rexel--unwatched (lambda () (sleep-for 0.02)))))
       (should (<= 0.03 (- (rexel--write-deadline write) deadline)
                   (+ 0.01 (- (float-time) began))))))))

(ert-deftest rexel-test-write-under-handler-holds-no-uploads-back ()
  "A write waiting for a prompt does not stop the chunks of other sockets."
  (let ((rexel--writes-overdue nil))
    (rexel--watched-write
     'filter #'ignore
     (lambda ()
       (let ((filter (car rexel--writes)))
         (rexel--unwatched
          (lambda ()
            (rexel--watched-write
             'upload #'ignore
             (lambda ()
               (rexel-test--expire filter)
               (should-not rexel--writes-overdue))))))))))

(ert-deftest rexel-test-write-in-handler-queues-behind-outer-write ()
  "A handler's write to a busy socket does not take the blame for it."
  (let (stalled)
    (rexel--watched-write
     'socket (lambda () (push 'earlier stalled))
     (lambda ()
       (let ((earlier (car rexel--writes)))
         (rexel--unwatched
          (lambda ()
            (rexel--watched-write
             'socket (lambda () (push 'queued stalled))
             (lambda ()
               (rexel-test--expire (car rexel--writes))
               (should-not stalled)
               (rexel-test--expire earlier)
               (should (equal '(earlier) stalled)))
             0)))))
     0)))

(ert-deftest rexel-test-ws-open-runs-messages-unwatched ()
  "A message handler does not count as a write of the filter it runs in."
  (let* ((socket (make-temp-name
                  (expand-file-name "rexel-test" temporary-file-directory)))
         (server (make-network-process :name "rexel-test-server" :server t
                                       :family 'local :service socket :noquery t))
         stack)
    (unwind-protect
        (let ((ws (rexel--ws-open socket "/api/data" "p" #'ignore
                                  (lambda (_ws _frame)
                                    (setq stack (car rexel--writes)))
                                  #'ignore)))
          (cl-letf (((symbol-function 'websocket-outer-filter)
                     (lambda (ws _output)
                       (funcall (websocket-on-message ws) ws nil))))
            (rexel--ws-filter (websocket-conn ws) "x"))
          (should (eq 'handler stack))
          (delete-process (websocket-conn ws)))
      (delete-process server)
      (when (file-exists-p socket)
        (delete-file socket)))))

(ert-deftest rexel-test-send-stall-deletes-connection ()
  "A control write that takes too long closes its connection."
  (let* ((ws (rexel-test--ws))
         (conn (rexel--make-conn :ws ws)))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send-text)
                   (lambda (_ws _text)
                     (rexel-test--expire (car rexel--writes)))))
          (rexel--send conn '((type . "hello")))
          (should-not (process-live-p (websocket-conn ws))))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-filter-error-on-live-connection-surfaces ()
  (let ((ws (rexel-test--ws)))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-outer-filter)
                   (lambda (_ws _output) (error "Boom"))))
          (should-error (rexel--ws-filter (websocket-conn ws) "x")))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-probe-skips-a-socket-being-written ()
  "A ping would queue behind the write, which is watched itself."
  (let ((ws (rexel-test--ws))
        pings)
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send)
                   (lambda (&rest _) (cl-incf pings))))
          (setq pings 0)
          (rexel--watched-write (websocket-conn ws) #'ignore
                                (lambda () (rexel--probe ws))
                                0)
          (should (= 0 pings))
          (rexel--probe ws)
          (should (= 1 pings)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-filter-is-no-write ()
  "A filter does not count as a write, so a ping can go out from under one."
  (let ((ws (rexel-test--ws))
        filter ping)
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-outer-filter)
                   (lambda (ws _output)
                     (setq filter (car rexel--writes))
                     (rexel--probe ws)))
                  ((symbol-function 'websocket-send)
                   (lambda (&rest _) (setq ping (car rexel--writes)))))
          (rexel--ws-filter (websocket-conn ws) "x")
          (should-not (rexel--write-size filter))
          (should ping)
          (should (rexel--write-size ping)))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-probe-stall-deletes-connection ()
  "A ping that finds the socket full closes its connection."
  (let ((ws (rexel-test--ws))
        watched)
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send)
                   (lambda (_ws _frame)
                     (setq watched (car rexel--writes))
                     (when watched
                       (rexel-test--expire watched)))))
          (rexel--probe ws)
          (should watched)
          (should-not (process-live-p (websocket-conn ws))))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-pong-stall-deletes-connection ()
  "The pong websocket.el sends from the filter is watched too."
  (let ((ws (rexel-test--ws)))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-outer-filter)
                   (lambda (_ws _output)
                     (rexel-test--expire (car rexel--writes))
                     (error "Output file descriptor is closed"))))
          (rexel--ws-filter (websocket-conn ws) "x")
          (should-not (process-live-p (websocket-conn ws))))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-probe-send-error-closes-connection ()
  (let ((ws (rexel-test--ws)))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send)
                   (lambda (&rest _) (error "Gone"))))
          (rexel--probe ws)
          (should-not (process-live-p (websocket-conn ws))))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-leave-servers-sends-close-frames ()
  "Only an open connection that is not being written to gets the frame."
  (let* ((open (rexel-test--ws))
         (opening (rexel-test--ws 'connecting))
         (busy (rexel-test--ws))
         (all (list open opening busy))
         (rexel--conns (mapcar (lambda (ws) (rexel--make-conn :ws ws)) all))
         sent)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (process string) (push (cons process string) sent))))
          (rexel--watched-write (websocket-conn busy) #'ignore
                                #'rexel--leave-servers 0)
          ;; The server takes an unmasked close frame for a drop.
          (should (equal (list (cons (websocket-conn open)
                                     (unibyte-string #x88 #x82 0 0 0 0 3 233)))
                         sent)))
      (mapc #'rexel-test--ws-delete all))))

(ert-deftest rexel-test-leave-servers-closes-forwards-first ()
  "The tunnel blocks are closed while the connections still take requests."
  (let* ((open (rexel-test--ws))
         (rexel--conns (list (rexel--make-conn :ws open)))
         order)
    (unwind-protect
        (cl-letf (((symbol-function 'rexel--forwards-leave)
                   (lambda () (push 'forwards order)))
                  ((symbol-function 'process-send-string)
                   (lambda (&rest _) (push 'close-frame order))))
          (rexel--leave-servers)
          (should (equal '(forwards close-frame) (reverse order))))
      (rexel-test--ws-delete open))))

(ert-deftest rexel-test-leave-servers-does-not-redial ()
  "Neither the server's close in answer nor a stalled frame redials."
  (let* ((answered (rexel-test--ws))
         (stalled (rexel-test--ws))
         (all (list answered stalled))
         (rexel--conns (mapcar (lambda (ws) (rexel--make-conn :ws ws)) all))
         (rexel--exit-timeout 2)
         closed deadline)
    (dolist (ws all)
      (setf (websocket-on-close ws) (lambda (ws) (push ws closed))))
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (process _string)
                     (when (eq process (websocket-conn stalled))
                       (let ((write (car rexel--writes)))
                         (setq deadline (- (rexel--write-deadline write)
                                           (float-time)))
                         (rexel-test--expire write))
                       (error "Process not running")))))
          (rexel--leave-servers)
          (should (< 1 deadline 3))
          (should-not (process-live-p (websocket-conn stalled)))
          (dolist (ws all)
            (websocket-try-callback 'websocket-on-close 'on-close ws))
          (should-not closed))
      (mapc #'rexel-test--ws-delete all))))

(ert-deftest rexel-test-leave-servers-survives-a-broken-connection ()
  (let* ((open (rexel-test--ws))
         (rexel--conns (list (rexel--make-conn :ws nil)
                             (rexel--make-conn :ws open)))
         (sent 0))
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (&rest _) (cl-incf sent))))
          (rexel--leave-servers)
          (should (= 1 sent)))
      (rexel-test--ws-delete open))))

(ert-deftest rexel-test-pty-out-probes-unanswered-write ()
  (rexel-test--with-fake-conn _sent
    (let ((control (rexel-test--ws))
          (data (rexel-test--ws))
          pinged)
      (setf (rexel--conn-ws rexel--conn) control)
      (setq rexel--stream (rexel--make-stream :ws data))
      (unwind-protect
          (cl-letf (((symbol-function 'websocket-send)
                     (lambda (ws _frame) (push ws pinged))))
            (rexel--pty-out "a")
            (should-not pinged)
            (rexel--pty-out "b")
            (rexel--pty-out "c")
            ;; The control and the data connection, once each.
            (should (= 2 (length pinged)))
            (should (memq control pinged))
            (should (memq data pinged)))
        (rexel-test--ws-delete control)
        (rexel-test--ws-delete data)))))

(ert-deftest rexel-test-ws-open-gives-up-on-silent-unix-socket ()
  "A Unix socket that accepts and never answers counts as closed."
  (let* ((socket (make-temp-name
                  (expand-file-name "rexel-test" temporary-file-directory)))
         (server (make-network-process :name "rexel-test-server" :server t
                                       :family 'local :service socket :noquery t))
         (rexel--connect-timeout 0.05)
         closed)
    (unwind-protect
        (let ((ws (rexel--ws-open socket "/api/data" "p" #'ignore #'ignore
                                  (lambda (_ws) (setq closed t)))))
          (with-timeout (3 nil)
            (while (not closed)
              (accept-process-output nil 0.01)))
          (should closed)
          (should-not (process-live-p (websocket-conn ws))))
      (delete-process server)
      (when (file-exists-p socket)
        (delete-file socket)))))

(ert-deftest rexel-test-ws-open-keeps-an-opened-connection ()
  "The open timeout leaves a connection alone once it opened, or its answer
is waiting to be read."
  (let* ((socket (make-temp-name
                  (expand-file-name "rexel-test" temporary-file-directory)))
         (server (make-network-process :name "rexel-test-server" :server t
                                       :family 'local :service socket :noquery t))
         (rexel--connect-timeout 0.02))
    (unwind-protect
        (let ((opened (rexel--ws-open socket "/api/data" "p"
                                      #'ignore #'ignore #'ignore))
              (waiting (rexel--ws-open socket "/api/data" "p"
                                       #'ignore #'ignore #'ignore)))
          (setf (websocket-ready-state opened) 'open)
          (cl-letf (((symbol-function 'accept-process-output)
                     (lambda (&rest _)
                       (setf (websocket-ready-state waiting) 'open))))
            (sleep-for 0.1))
          (should (process-live-p (websocket-conn opened)))
          (should (process-live-p (websocket-conn waiting)))
          (delete-process (websocket-conn opened))
          (delete-process (websocket-conn waiting)))
      (delete-process server)
      (when (file-exists-p socket)
        (delete-file socket)))))

(ert-deftest rexel-test-shell-process ()
  "The shell is the process under the login wrapper, else the foreground."
  (let ((fg '((name . "sleep") (pid . 3)))
        (bash '((name . "bash") (pid . 2)))
        (login '((name . "login") (pid . 1))))
    (should-not (rexel--shell-process nil nil))
    (should (eq (rexel--shell-process fg nil) fg))
    (should (eq (rexel--shell-process fg (vector login)) fg))
    (should (eq (rexel--shell-process fg (vector bash login)) bash))
    (should (eq (rexel--shell-process fg (vector bash)) bash))
    (should (eq (rexel--shell-process fg (vector '((name . "sudo")) bash login))
                bash))
    ;; The wrapper is reported before the shell it starts, also before
    ;; it execs `login'.
    (should-not (rexel--shell-process login nil))
    (should-not (rexel--shell-process '((name . "rex") (pid . 1)) nil))
    ;; A `rex' run from the shell is a command like any other.
    (should (equal bash (rexel--shell-process '((name . "rex") (pid . 3))
                                              (vector bash login))))))

(defun rexel-test--process-event (fg &rest ancestors)
  "Return the event that FG runs in block \"b\" below ANCESTORS."
  `((block_id . "b") (creator_name . ,rexel--terminal-creator)
    (name . "process_changed")
    (payload . ((foreground . ,fg) (ancestors . ,(vconcat ancestors))))))

(ert-deftest rexel-test-command-running-follows-processes ()
  "A command runs while another process than the shell is in the foreground."
  (rexel-test--with-fake-conn _sent
    (puthash "b" (current-buffer) (rexel--conn-blocks rexel--conn))
    (let ((login '((name . "login") (pid . 1)))
          (bash '((name . "bash") (pid . 2)))
          (sleep '((name . "sleep") (pid . 3))))
      (rexel--on-block-event rexel--conn (rexel-test--process-event login))
      (should-not rexel--shell-pid)
      (rexel--on-block-event rexel--conn (rexel-test--process-event bash login))
      (should (= 2 rexel--shell-pid))
      (should-not ghostel--command-running)
      (rexel--on-block-event rexel--conn
                             (rexel-test--process-event sleep bash login))
      (should ghostel--command-running)
      ;; Without ancestors the shell stays known.
      (rexel--on-block-event rexel--conn (rexel-test--process-event sleep))
      (should (= 2 rexel--shell-pid))
      (rexel--on-block-event rexel--conn (rexel-test--process-event bash login))
      (should-not ghostel--command-running))))

(ert-deftest rexel-test-exec-ends-prompt-marks ()
  "OSC 133 marks hide the reported processes until the shell execs."
  (rexel-test--with-fake-conn _sent
    (puthash "b" (current-buffer) (rexel--conn-blocks rexel--conn))
    (let* ((login '((name . "login") (pid . 1)))
           (shell '((name . "bash") (pid . 2) (path . "/opt/bash") (argv0 . "-bash")))
           (plain '((name . "bash") (pid . 2) (path . "/bin/bash") (argv0 . "bash")))
           (sleep '((name . "sleep") (pid . 3)))
           (report (lambda (&rest processes)
                     (rexel--on-block-event
                      rexel--conn (apply #'rexel-test--process-event processes)))))
      (funcall report shell login)
      (ghostel--osc133-marker "A" nil)
      ;; The shell's own marks say when a command runs.
      (funcall report sleep shell login)
      (should-not ghostel--command-running)
      ;; The command is `exec'; no mark follows it.
      (ghostel--osc133-marker "C" nil)
      (funcall report shell login)
      (should ghostel--command-running)
      (funcall report sleep plain login)
      (should ghostel--command-running)
      (funcall report plain login)
      (should-not ghostel--command-running)
      ;; A shell that marks its prompt takes over again.
      (ghostel--osc133-marker "A" nil)
      (funcall report sleep plain login)
      (should-not ghostel--command-running))))

(ert-deftest rexel-test-exec-noticed-without-ancestors ()
  "An exec shows in a report of the shell alone, under the same pid."
  (rexel-test--with-fake-conn _sent
    (puthash "b" (current-buffer) (rexel--conn-blocks rexel--conn))
    (let ((shell '((name . "bash") (pid . 2) (path . "/opt/bash") (argv0 . "-bash")))
          (plain '((name . "bash") (pid . 2) (path . "/bin/bash") (argv0 . "bash")))
          (other '((name . "zsh") (pid . 5) (path . "/bin/zsh") (argv0 . "zsh")))
          (sleep '((name . "sleep") (pid . 3))))
      (rexel--on-block-event rexel--conn (rexel-test--process-event shell))
      (ghostel--osc133-marker "A" nil)
      (rexel--on-block-event rexel--conn (rexel-test--process-event plain))
      (rexel--on-block-event rexel--conn (rexel-test--process-event sleep plain))
      (should ghostel--command-running)
      ;; Another process as the shell is no exec.
      (rexel--on-block-event rexel--conn (rexel-test--process-event plain))
      (ghostel--osc133-marker "A" nil)
      (rexel--on-block-event rexel--conn (rexel-test--process-event sleep other))
      (should (= 5 rexel--shell-pid))
      (should-not ghostel--command-running))))

(ert-deftest rexel-test-replies-dropped ()
  "Replies made while parsing the stream are dropped, typed bytes are sent."
  (with-temp-buffer
    (setq rexel--conn 'fake
          rexel--stream (rexel--make-stream :marker "\e_rex1;1;")
          rexel--data-state 'live
          ghostel--term 'fake
          ghostel--pty-out-function #'rexel--pty-out)
    (cl-letf (((symbol-function 'ghostel--write-vt)
               (lambda (&rest _) (ghostel--pty-out "\e[?62;22c") 0))
              ((symbol-function 'ghostel--invalidate) #'ignore)
              ((symbol-function 'rexel--flush-out) #'ignore))
      (rexel--on-live-bytes "\e[c")
      (should-not rexel--out-pending)
      (ghostel--pty-out "typed")
      (should (equal "typed" rexel--out-pending)))))

(ert-deftest rexel-test-read-host-starts-server ()
  "The server starts only with no host known and as the option allows."
  (let* ((local '(nil "/tmp/rex.sock"))
         (rexel-program "rex")
         (rexel-server-arguments nil)
         hosts started asked answer
         (read-host
          (lambda (option known)
            (setq hosts known started nil asked nil)
            (let ((rexel-autostart-server option))
              (ignore-errors (rexel--read-host))))))
    (cl-letf (((symbol-function 'rexel--hosts) (lambda () hosts))
              ((symbol-function 'rexel--local-endpoint) (lambda () (cadr local)))
              ((symbol-function 'executable-find) (lambda (_) "/bin/rex"))
              ((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) answer))
              ((symbol-function 'call-process)
               (lambda (_ _ _ _ &rest args)
                 (setq started args hosts (list local))
                 0)))
      (should (equal local (funcall read-host t nil)))
      (should (equal '("server" "start") started))
      (should-not asked)
      (setq answer t)
      (should (equal local (funcall read-host 'ask nil)))
      (should asked)
      (setq answer nil)
      (should-not (funcall read-host 'ask nil))
      (should-not started)
      (should-not (funcall read-host nil nil))
      (should-not (or started asked))
      (should (equal local (funcall read-host t (list local))))
      (should-not (or started asked)))))

(ert-deftest rexel-test-socket-live-p ()
  "Only a socket with a listener counts; a leftover file does not."
  (let* ((dir (make-temp-file "rexel" t))
         (path (expand-file-name "s" dir))
         (leftover (expand-file-name "leftover" dir)))
    (unwind-protect
        (let ((server (make-network-process :name "rexel-test" :family 'local
                                            :service path :server t :noquery t)))
          (should (rexel--socket-live-p path))
          (delete-process server)
          (should-not (rexel--socket-live-p (expand-file-name "missing" dir)))
          (write-region "" nil leftover)
          (should-not (rexel--socket-live-p leftover)))
      (delete-directory dir t))))

(ert-deftest rexel-test-start-server-needs-program ()
  "The command reports a missing program or a failed start."
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (should-error (rexel-start-server) :type 'user-error))
  (cl-letf (((symbol-function 'executable-find) (lambda (_) "/bin/rex"))
            ((symbol-function 'call-process) (lambda (&rest _) 1)))
    (should-error (rexel-start-server) :type 'user-error)))

(ert-deftest rexel-test-start-server-arguments ()
  "The server gets `rexel-server-arguments'."
  (let ((rexel-server-arguments '("--extra-listen" "http://127.0.0.1:7297"))
        args)
    (cl-letf (((symbol-function 'rexel--program) (lambda () "rex"))
              ((symbol-function 'call-process)
               (lambda (_program _in _out _display &rest rest)
                 (setq args rest)
                 0)))
      (rexel-start-server)
      (should (equal '("server" "start" "--extra-listen" "http://127.0.0.1:7297")
                     args)))))

(ert-deftest rexel-test-annotation ()
  "A block is annotated with the state of a stream that is not live."
  (with-temp-buffer
    (setq rexel--data-state 'closed)
    (should (equal "disconnected" (rexel--annotation)))
    (setq rexel--data-state nil)
    (should (equal "connecting" (rexel--annotation)))
    (setq rexel--data-state 'live)
    (should-not (rexel--annotation))))

(ert-deftest rexel-test-tab-label ()
  "A tab has a label unless it is empty or the one the server made of its ID."
  (should (equal "main" (rexel--tab-label '((window_id . "window:01-89abcdef")
                                            (label . "main")))))
  (dolist (label '("Window" "Window " "Window f" "Window 9abcdef"))
    (should (equal label (rexel--tab-label `((window_id . "window:01-89abcdef")
                                             (label . ,label))))))
  (should (equal "Window 1" (rexel--tab-label '((label . "Window 1")))))
  (dolist (label '(nil "" "Window 89abcdef"))
    (should-not (rexel--tab-label `((window_id . "window:01-89abcdef")
                                    (label . ,label))))))

(defmacro rexel-test--with-named-blocks (view names &rest body)
  "Run BODY with NAMES bound to a function naming the buffers of blocks.
The fake connection is attached to session \"s\" of VIEW; the function
takes the views to apply and then the IDs of the blocks."
  (declare (indent 2))
  `(rexel-test--with-attach ,view sent
     (ignore sent)
     (cl-letf (((symbol-function 'rexel--ensure-block-buffer) #'ignore)
               ((symbol-function 'rexel--session-buffers)
                (lambda (_sid) (seq-filter #'buffer-live-p buffers))))
       (dolist (buf buffers)
         (with-current-buffer buf
           (setq rexel--block-id (buffer-name) rexel--session-id "s")
           (rexel-test--named-by-view conn)))
       (cl-flet ((,names (views &rest bids)
                   (dolist (view views)
                     (rexel--apply-view conn "s" `((label . "work") ,@view)))
                   (mapcar (lambda (bid)
                             (buffer-name (gethash bid (rexel--conn-blocks conn))))
                           bids)))
         ,@body))))

(ert-deftest rexel-test-apply-view-names-buffers-after-tabs ()
  "A block buffer is named after its tab's label or number, and its place in it."
  (rexel-test--with-named-blocks rexel-test--attach-view names
    (should (equal '("*rex:work:main*" "*rex:work:main.2*" "*rex:work:2*")
                   (names (list rexel-test--attach-view)
                          "block:00000a" "block:00000b" "block:00000c")))))

(ert-deftest rexel-test-number-ids ()
  "An ID keeps its number; a new one gets the lowest number left."
  (should (equal '(("a" . 1) ("b" . 2) ("c" . 3))
                 (rexel--number-ids '("a" "b" "c") nil)))
  (should (equal '(("b" . 2) ("c" . 3))
                 (rexel--number-ids '("b" "c") '(("a" . 1) ("b" . 2) ("c" . 3)))))
  (should (equal '(("c" . 3) ("d" . 1) ("b" . 2) ("e" . 4))
                 (rexel--number-ids '("c" "d" "b" "e") '(("b" . 2) ("c" . 3))))))

(defun rexel-test--names (&rest views)
  "Return the block names of the last of VIEWS, a session's views in turn."
  (let ((numbers nil)
        (names nil))
    (dolist (view views)
      (setq numbers (rexel--view-numbers view numbers)
            names (rexel--view-block-names view numbers)))
    names))

(ert-deftest rexel-test-view-block-names-keep-tab-numbers ()
  "A tab keeps its number when tabs close or change places."
  (let* ((tabs (mapcar (lambda (n)
                         (rexel-test--tab (format "w%d" n) "" nil
                                          (rexel-test--block (format "b%d" n))))
                       '(1 2 3 4)))
         (view (lambda (&rest ns)
                 `((windows . ,(vconcat (mapcar (lambda (n) (nth (1- n) tabs))
                                                ns)))))))
    (should (equal '(("b1" . "1") ("b2" . "2") ("b3" . "3"))
                   (rexel-test--names (funcall view 1 2 3))))
    (should (equal '(("b3" . "3") ("b2" . "2"))
                   (rexel-test--names (funcall view 1 2 3) (funcall view 3 2))))
    ;; A new tab takes the lowest number left.
    (should (equal '(("b2" . "2") ("b3" . "3") ("b4" . "1"))
                   (rexel-test--names (funcall view 1 2 3) (funcall view 2 3)
                                      (funcall view 2 3 4))))))

(ert-deftest rexel-test-view-block-names-keep-split-numbers ()
  "A block keeps its number in its tab when a block before it closes."
  (let ((view (lambda (&rest bids)
                `((windows . [,(apply #'rexel-test--tab "w1" "" nil
                                      (mapcar #'rexel-test--block bids))])))))
    (should (equal '(("a" . "1") ("b" . "1.2"))
                   (rexel-test--names (funcall view "a" "b"))))
    (should (equal '(("b" . "1.2"))
                   (rexel-test--names (funcall view "a" "b") (funcall view "b"))))
    (should (equal '(("b" . "1.2") ("c" . "1"))
                   (rexel-test--names (funcall view "a" "b") (funcall view "b")
                                      (funcall view "b" "c"))))))

(ert-deftest rexel-test-view-block-names-moved-block ()
  "A block that moves to another tab is numbered there; the others keep theirs."
  (let ((view (lambda (first second)
                `((windows . [,(apply #'rexel-test--tab "w1" "" nil
                                      (mapcar #'rexel-test--block first))
                              ,(apply #'rexel-test--tab "w2" "" nil
                                      (mapcar #'rexel-test--block second))])))))
    (should (equal '(("b" . "1.2") ("a" . "2.2") ("c" . "2"))
                   (rexel-test--names (funcall view '("a" "b") '("c"))
                                      (funcall view '("b") '("a" "c")))))))

(ert-deftest rexel-test-apply-view-keeps-numbers ()
  "A buffer keeps its tab's number through a label and a closed tab."
  (let* ((a (rexel-test--tab "w1" "" nil (rexel-test--block "block:00000a")))
         (b (rexel-test--tab "w2" "" nil (rexel-test--block "block:00000b")))
         (view `((windows . [,a ,b]))))
    (rexel-test--with-named-blocks view names
      (should (equal '("*rex:work:1*" "*rex:work:2*")
                     (names (list view) "block:00000a" "block:00000b")))
      (should (equal '("*rex:work:1*" "*rex:work:x*")
                     (names (list `((windows . [,a ((label . "x") ,@b)])))
                            "block:00000a" "block:00000b")))
      (should (equal '("*rex:work:2*")
                     (names (list `((windows . [,b]))) "block:00000b"))))))

(ert-deftest rexel-test-apply-view-trades-names ()
  "Tabs that swap their labels swap the names of their buffers."
  (let* ((a (rexel-test--tab "w1" "one" nil (rexel-test--block "block:00000a")))
         (b (rexel-test--tab "w2" "two" nil (rexel-test--block "block:00000b")))
         (view `((windows . [,a ,b]))))
    (rexel-test--with-named-blocks view names
      (names (list view))
      (should (equal '("*rex:work:two*" "*rex:work:one*")
                     (names (list `((windows . [((label . "two") ,@a)
                                                ((label . "one") ,@b)])))
                            "block:00000a" "block:00000b"))))))

(ert-deftest rexel-test-forget-session-forgets-numbers ()
  "A session detached from numbers its tabs anew."
  (let ((conn (rexel--make-conn :endpoints (list "none"))))
    (setf (alist-get "s" (rexel--conn-numbers conn) nil nil #'equal)
          '(("w2" . 2)))
    (rexel--forget-session conn "s")
    (should-not (rexel--conn-numbers conn))))

(ert-deftest rexel-test-buffer-name-function ()
  "The function names a buffer at a view and at a title, until a manual rename."
  (let ((view `((windows . [,(rexel-test--tab "w1" "logs" nil
                                              (rexel-test--block "block:00000a"))])))
        (rexel-buffer-name-function
         (lambda (tab)
           (format "%s/%s/%s" (rexel-session-label) tab (or ghostel-title "-")))))
    (rexel-test--with-named-blocks view names
      (should (equal '("work/logs/-") (names (list view) "block:00000a")))
      (with-current-buffer (car buffers)
        (ghostel--set-title "make")
        (should (equal "work/logs/make" (buffer-name)))
        ;; An error leaves the name, as does a result that is no name.
        (let ((debug-on-error nil)
              (inhibit-message t))
          (dolist (function (list (lambda (_tab) (error "No name"))
                                  (lambda (_tab) "")
                                  (lambda (_tab) 'name)))
            (let ((rexel-buffer-name-function function))
              (ghostel-update-buffer-name))
            (should (equal "work/logs/make" (buffer-name)))))
        (rename-buffer "mine"))
      (should (equal '("mine")
                     (names (list `((windows . [((label . "x") ,@(aref (alist-get 'windows view) 0))])))
                            "block:00000a"))))))

(ert-deftest rexel-test-name-buffer-waits-for-view ()
  "A block is named once a view named it, on a connection."
  (let ((conn (rexel--make-conn :endpoints (list "none"))))
    (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
    (with-temp-buffer
      (setq rexel--session-id "s")
      (should-not (rexel--name-buffer nil))
      (setq rexel--block-name "1")
      (should-not (rexel--name-buffer nil))
      (setq rexel--conn conn)
      (should (equal "*rex:work:1*" (rexel--name-buffer nil))))))

(ert-deftest rexel-test-attach-names-the-buffer-by-function ()
  "A block buffer has rexel's name function for ghostel to call."
  (rexel-test--with-fake-conn sent
    (ignore sent)
    (let ((conn rexel--conn))
      (rexel-test--with-attached-block conn
        (rexel--attach-block-buffer conn "s" rexel--block-id (current-buffer))
        (should (eq #'rexel--name-buffer ghostel-buffer-name-function))
        (should (local-variable-p 'ghostel-buffer-name-function))))))

(ert-deftest rexel-test-apply-view-shares-a-name-in-tab-order ()
  "Of two tabs with one label the first names its buffer; the other is <2>."
  (let* ((a (rexel-test--tab "w1" "main" '((block_id . "block:00000a"))
                             (rexel-test--block "block:00000a")))
         (b (rexel-test--tab "w2" "main" '((block_id . "block:00000b"))
                             (rexel-test--block "block:00000b")))
         (view `((windows . [,a ,b]))))
    (rexel-test--with-named-blocks view names
      (should (equal '("*rex:work:main*" "*rex:work:main*<2>")
                     (names (list view) "block:00000a" "block:00000b")))
      (cl-letf (((symbol-function 'rename-buffer)
                 (lambda (&rest _) (error "Renamed again"))))
        (names (list view)))
      ;; The name is the second tab's once the first gives it up.
      (should (equal '("*rex:work:x*" "*rex:work:main*")
                     (names (list `((windows . [((label . "x") ,@a) ,b])))
                            "block:00000a" "block:00000b")))
      (names (list view))
      (should (equal '("*rex:work:main*")
                     (names (list `((windows . [,b]))) "block:00000b"))))))

(ert-deftest rexel-test-new-buffer-is-named-after-its-block ()
  "A buffer made before a view names its tab carries the end of its block ID."
  (rexel-test--with-fake-conn _sent
    (let ((conn rexel--conn)
          (named nil))
      (setf (alist-get "s" (rexel--conn-sessions conn) nil nil #'equal) "work")
      (cl-letf (((symbol-function 'rexel--attach-block-buffer)
                 (lambda (_conn _sid _bid name) (setq named name) nil)))
        (rexel--ensure-block-buffer conn "s" "block:01-123456"))
      (should (equal "*rex:work:123456*" named)))))

(defmacro rexel-test--with-waiting-hook (sent conn during &rest body)
  "Run BODY with DURING called in the mode hook of the first new terminal.
DURING is a function without arguments; a function on `ghostel-mode-hook'
that waits for a process lets Emacs do the same.  CONN is a connection
attached to the sessions \"s1\" and \"s2\", whose requests collect in SENT."
  (declare (indent 3))
  `(rexel-test--with-fake-conn ,sent
     (let* ((,conn rexel--conn)
            (rexel--conn nil)
            (rexel-destroy-empty-sessions nil)
            (during ,during)
            (ghostel-mode-hook
             (list (lambda ()
                     (when during
                       (funcall (prog1 during (setq during nil))))))))
       (setf (rexel--conn-sessions ,conn) (list (cons "s1" "work") (cons "s2" "play"))
             (websocket-ready-state (rexel--conn-ws ,conn)) 'open
             (websocket-on-error (rexel--conn-ws ,conn)) #'ignore
             (websocket-on-message (rexel--conn-ws ,conn))
             (lambda (_ws frame)
               (rexel--on-control-message ,conn (websocket-frame-text frame))))
       (cl-letf (((symbol-function 'ghostel-make-terminal)
                  (lambda (name &rest _)
                    (let ((buf (generate-new-buffer name))
                          (made nil))
                      (unwind-protect
                          (with-current-buffer buf
                            (ghostel-mode)
                            (setq made buf))
                        (unless made (kill-buffer buf)))))))
         (unwind-protect
             (progn ,@body)
           (pcase-dolist (`(,_ . ,timer) (rexel--conn-refresh-timers ,conn))
             (cancel-timer timer))
           (dolist (sid '("s1" "s2"))
             (mapc #'rexel--discard-buffer (rexel--session-buffers sid))))))))

(defun rexel-test--receive (conn message)
  "Have CONN read MESSAGE, an object the server sends."
  (rexel--ws-filter (websocket-conn (rexel--conn-ws conn))
                    (rexel-test--frame
                     1 (encode-coding-string (json-serialize message) 'utf-8))))

(defun rexel-test--receive-view (conn sid revision &rest bids)
  "Ask on CONN for the view of session SID and receive it.
It is REVISION, with the blocks BIDS in one tab."
  (rexel--refresh-view conn sid)
  (rexel-test--receive
   conn `((type . "response")
          (id . ,(number-to-string (rexel--conn-next-id conn)))
          (payload . ((revision . ,revision)
                      ,@(apply #'rexel-test--tab-view
                               (alist-get sid (rexel--conn-sessions conn)
                                          nil nil #'equal)
                               bids))))))

(ert-deftest rexel-test-view-while-a-buffer-is-made ()
  "A view that comes while a block's buffer is made waits for the buffer."
  (dolist (make (list (lambda (conn)
                        (rexel-test--receive-view conn "s1" 1 "block:00000a"))
                      ;; Outside of a message handler.
                      (lambda (conn)
                        (rexel--ensure-block-buffer conn "s1" "block:00000a"))))
    (rexel-test--with-waiting-hook sent conn
        (lambda () (rexel-test--receive-view conn "s1" 2 "block:00000a" "block:00000b"))
      (funcall make conn)
      (accept-process-output nil 0.05)
      (should-not during)
      (should (equal '("*rex:work:1*" "*rex:work:1.2*")
                     (sort (mapcar #'buffer-name (rexel--session-buffers "s1")) #'string<)))
      (should (= 2 (hash-table-count (rexel--conn-blocks conn))
                 (rexel-test--count "data.connect" sent)))
      ;; Messages wait no longer.
      (let ((process (websocket-conn (rexel--conn-ws conn))))
        (should-not (process-get process :handling))
        (should-not (process-get process :in-order))))))

(ert-deftest rexel-test-quit-while-a-buffer-is-made ()
  "A quit in the mode hook drops no other message."
  (rexel-test--with-waiting-hook _sent conn
      (lambda ()
        (rexel-test--receive-view conn "s2" 1 "block:00000b")
        (rexel-test--receive-view conn "s1" 2 "block:00000a" "block:00000c"))
    (push (lambda ()
            (when (string-prefix-p "*rex:play" (buffer-name))
              (signal 'quit nil)))
          ghostel-mode-hook)
    (condition-case nil
        (rexel-test--receive-view conn "s1" 1 "block:00000a")
      (quit (ert-fail "The handler quit")))
    (should-not (rexel--session-buffers "s2"))
    (should (= 2 (length (rexel--session-buffers "s1"))))))

(ert-deftest rexel-test-block-moved-while-its-buffer-is-made ()
  "A block that moves to another session meanwhile has one buffer, there."
  (rexel-test--with-waiting-hook sent conn
      (lambda ()
        (rexel-test--receive
         conn '((type . "event")
                (payload . ((type . "session_event")
                            (payload . ((session_id . "s1")
                                        (event . ((type . "block_closed")
                                                  (payload . ((block_id . "block:00000a")))))))))))
        (rexel-test--receive-view conn "s2" 5 "block:00000a"))
    (rexel-test--receive-view conn "s1" 1 "block:00000a")
    (should-not (rexel--session-buffers "s1"))
    (should (= 1 (length (rexel--session-buffers "s2"))))
    (should (eq (car (rexel--session-buffers "s2"))
                (gethash "block:00000a" (rexel--conn-blocks conn))))))

(ert-deftest rexel-test-session-left-while-a-buffer-is-made ()
  "A detach or a redial while a buffer is made leaves no buffer."
  (let ((other (rexel-test--ws)))
    (unwind-protect
        (dolist (leave (list (lambda (conn) (rexel--forget-session conn "s1"))
                             (lambda (conn) (setf (rexel--conn-ws conn) other))
                             nil))
          (rexel-test--with-waiting-hook sent conn
              (and leave (lambda () (funcall leave conn)))
            ;; Left before, as when a new tab's answer waited for a buffer.
            (unless leave (rexel--forget-session conn "s1"))
            (should-error (rexel--ensure-block-buffer conn "s1" "block:00000a")
                          :type 'user-error)
            (should (= 0 (hash-table-count (rexel--conn-blocks conn))))
            (should-not (get-buffer "*rex:work:00000a*"))
            (should-not (rexel--session-buffers "s1"))
            (should-not sent)))
      (rexel-test--ws-delete other))))

(ert-deftest rexel-test-read-tab-uses-the-choice-function ()
  "The tab prompt goes through `rexel-read-choice-function'."
  (let* ((asked nil)
         (conn (rexel--make-conn :endpoints (list "none")))
         (rexel-read-choice-function
          (lambda (prompt choices conn sid view)
            (setq asked (list prompt (mapcar #'car choices) conn sid
                              (eq view rexel-test--attach-view)))
            (cdr (nth 1 choices)))))
    ;; The tabs have the numbers of the session's buffers.
    (setf (alist-get "s" (rexel--conn-numbers conn) nil nil #'equal)
          '(("w1" . 2) ("w2" . 4)))
    (should (equal "w2" (alist-get 'window_id
                                   (rexel--read-tab conn "s" rexel-test--attach-view))))
    (should (equal `("Rex tab: " ("2: main" "4: " "1: main") ,conn "s" t) asked))))

(ert-deftest rexel-test-show-session-finds-a-tab-by-its-number ()
  "A numeric argument shows the tab with that number, or opens a tab."
  (let ((conn (rexel--make-conn :endpoints (list "none")))
        (shown nil))
    (setf (alist-get "s" (rexel--conn-numbers conn) nil nil #'equal)
          '(("w1" . 2) ("w2" . 4)))
    (cl-letf (((symbol-function 'rexel--with-session)
               (lambda (_conn _sid callback)
                 (funcall callback rexel-test--attach-view)))
              ((symbol-function 'rexel--pop-to-block)
               (lambda (_conn bid &rest _) (push bid shown)))
              ((symbol-function 'rexel--open-tab)
               (lambda (&rest _) (push 'new shown))))
      (rexel--show-session conn "s" 4 nil)
      (rexel--show-session conn "s" 3 nil)
      (should (equal '(new "block:00000c") shown)))))

(ert-deftest rexel-test-block-shown-from-minibuffer-is-taken-after-it ()
  "A block shown from a minibuffer is taken once that exits, if still shown."
  (let ((in-minibuffer t) (taken nil) (timers nil)
        (rexel--shown-in-minibuffer nil)
        (minibuffer-exit-hook nil))
    (cl-letf (((symbol-function 'rexel--in-minibuffer-p) (lambda () in-minibuffer))
              ((symbol-function 'ghostel-fit-window) (rexel-test--fit '(80 . 24)))
              ((symbol-function 'rexel--resize)
               (lambda (_size)
                 (when rexel--size-take (push (current-buffer) taken))))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat function &rest _) (push function timers))))
      (with-temp-buffer
        (let ((shown (current-buffer))
              (previewed (generate-new-buffer "previewed"))
              (other (split-window)))
          (unwind-protect
              (progn
                ;; PREVIEWED stays in another window, where it was not
                ;; shown from the minibuffer.
                (set-window-buffer other previewed)
                (set-window-buffer (selected-window) previewed)
                (rexel--window-shown (selected-window))
                (set-window-buffer (selected-window) shown)
                (rexel--window-shown (selected-window))
                (should-not taken)
                (run-hooks 'minibuffer-exit-hook)
                (should-not minibuffer-exit-hook)
                ;; Back in an outer minibuffer when the timer runs.
                (funcall (pop timers))
                (should-not taken)
                (setq in-minibuffer nil)
                (run-hooks 'minibuffer-exit-hook)
                (funcall (pop timers))
                (should (equal (list shown) taken))
                (should-not rexel--shown-in-minibuffer)
                (rexel--window-shown (selected-window))
                (should (equal (list shown shown) taken)))
            (delete-window other)
            (kill-buffer previewed)))))))

(ert-deftest rexel-test-block-live-in-minibuffer-is-taken-after-it ()
  "A block whose stream goes live during a preview is taken only if still shown."
  (let ((in-minibuffer t) (taken nil)
        (rexel--shown-in-minibuffer nil)
        (minibuffer-exit-hook nil))
    (cl-letf (((symbol-function 'rexel--in-minibuffer-p) (lambda () in-minibuffer))
              ((symbol-function 'ghostel-fit-window) (rexel-test--fit '(80 . 24)))
              ((symbol-function 'rexel--resize)
               (lambda (_size)
                 (when rexel--size-take (push (current-buffer) taken)))))
      (let ((previewed (generate-new-buffer "previewed"))
            (kept (generate-new-buffer "kept"))
            (original (window-buffer))
            (other (split-window)))
        (unwind-protect
            (progn
              (set-window-buffer other kept)
              (set-window-buffer (selected-window) previewed)
              (dolist (buf (list previewed kept))
                (with-current-buffer buf (rexel--sync-size)))
              (should-not taken)
              (set-window-buffer (selected-window) original)
              (setq in-minibuffer nil)
              (rexel--sync-shown)
              (should (equal (list kept) taken)))
          (delete-window other)
          (kill-buffer previewed)
          (kill-buffer kept))))))

(defmacro rexel-test--with-block-buffer (sent buf &rest body)
  "Run BODY with BUF a buffer of block \"block:00000k\" in session \"k\" that has no stream.
The requests of its fake connection collect in SENT."
  (declare (indent 2))
  `(rexel-test--with-fake-conn ,sent
     (let ((,buf (generate-new-buffer "rexel-test-block"))
           (rexel--undo-conn nil))
       (with-current-buffer ,buf
         (setq rexel--session-id "k" rexel--block-id "block:00000k")
         (add-hook 'kill-buffer-query-functions #'rexel--kill-buffer-query nil t)
         (add-hook 'kill-buffer-hook #'rexel--block-buffer-killed nil t))
       (puthash "block:00000k" ,buf (rexel--conn-blocks rexel--conn))
       (setf (alist-get "k" (rexel--conn-sessions rexel--conn) nil nil #'equal)
             "work")
       (unwind-protect (progn ,@body)
         (rexel--discard-buffer ,buf)))))

(ert-deftest rexel-test-kill-buffer-closes-block ()
  "Killing a block buffer closes its block and keeps it from coming back."
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn))
      (kill-buffer buf)
      (should-not (buffer-live-p buf))
      (should (equal '((session_id . "k") (block_id . "block:00000k") (undoable . t))
                     (alist-get 'payload (rexel-test--find "block.close" sent))))
      (should (equal '("block:00000k") (rexel--conn-closing conn)))
      (cl-letf (((symbol-function 'rexel--ensure-block-buffer)
                 (lambda (&rest _) (error "The closed block got a buffer"))))
        (rexel--apply-view conn "k" `((revision . 4)
                                      ,@(rexel-test--view "block:00000k")))
        (rexel-test--respond conn (rexel-test--find "block.close" sent)
                             '((revision . 6)))
        (should-not (rexel--conn-closing conn))
        ;; A view from before the close is too old to apply.
        (rexel--apply-view conn "k" `((revision . 5)
                                      ,@(rexel-test--view "block:00000k")))))))

(ert-deftest rexel-test-close-block-undoable ()
  "A close is undoable with `rexel-undoable-close', and its block held."
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn)
          (rexel-undoable-close nil))
      (kill-buffer buf)
      (should (equal '((session_id . "k") (block_id . "block:00000k"))
                     (alist-get 'payload (rexel-test--find "block.close" sent))))
      (should-not (rexel--conn-held conn))
      (should-not rexel--undo-conn)))
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn))
      (kill-buffer buf)
      (should (equal '(("block:00000k" . "k")) (rexel--conn-held conn)))
      (should (eq conn rexel--undo-conn))
      ;; A refused close holds nothing.
      (cl-letf (((symbol-function 'message) #'ignore))
        (rexel-test--respond conn (rexel-test--find "block.close" sent) nil
                             '((code . "conflict") (message . "busy"))))
      (should-not (rexel--conn-held conn)))))

(ert-deftest rexel-test-held-block-keeps-session ()
  "A session with a held block is not destroyed until the block is let go."
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn))
      (kill-buffer buf)
      (rexel-test--respond conn (car sent) '((revision . 2)))
      (setq sent nil)
      ;; Another block of the session closes while this one is held.
      (rexel--on-event conn (rexel-test--block-closed "k" "block:00000x"))
      (should-not sent)
      (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
      (should-not (rexel--conn-held conn))
      (should (equal "session.list_blocks" (alist-get 'method (car sent))))))
  ;; Forgetting the session or losing the connection lets the blocks go.
  (dolist (forget (list (lambda (conn) (rexel--forget-session conn "k"))
                        (lambda (conn)
                          (let ((rexel--conns (list conn)))
                            (cl-letf (((symbol-function 'message) #'ignore))
                              (rexel--on-control-close conn))
                            (cancel-timer (rexel--conn-timer conn))))))
    (rexel-test--with-block-buffer sent buf
      (let ((conn rexel--conn))
        (kill-buffer buf)
        (funcall forget conn)
        (should-not (rexel--conn-held conn))))))

(ert-deftest rexel-test-exit-destroys-held-sessions ()
  "An exiting Emacs destroys the empty sessions kept for an undo."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (rexel--exit-timeout 0))
      (kill-buffer buf)
      (rexel-test--respond conn (car sent) '((revision . 2)))
      (rexel--destroy-held-sessions)
      (should-not (rexel--conn-held conn))
      (should (equal "session.list_blocks" (alist-get 'method (car sent))))
      (rexel-test--respond conn (car sent) '((blocks . [])))
      (should (equal '((session_id . "k"))
                     (alist-get 'payload (rexel-test--find "session.destroy" sent))))))
  ;; With `rexel-destroy-empty-sessions' nil they stay.
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (rexel-destroy-empty-sessions nil))
      (kill-buffer buf)
      (setq sent nil)
      (rexel--destroy-held-sessions)
      (should-not sent))))

(ert-deftest rexel-test-undo-close ()
  "`rexel-undo-close' reopens on the connection of the last close and shows the block."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--undo-conn conn)
           (made nil)
           (shown nil)
           (messages nil))
      (cl-letf (((symbol-function 'rexel--ensure-block-buffer)
                 (lambda (conn _sid bid)
                   (push bid made)
                   (puthash bid buf (rexel--conn-blocks conn))))
                ((symbol-function 'pop-to-buffer)
                 (lambda (buffer &rest _) (push buffer shown) buffer))
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (with-temp-buffer
          (rexel-undo-close))
        (should (equal "client.undo_close" (alist-get 'method (car sent))))
        (should-not (assq 'payload (car sent)))
        (rexel-test--respond conn (car sent) nil
                             '((code . "not_found") (message . "nothing to undo")))
        (should (equal '("rexel: no closed block to reopen") messages))
        (setf (rexel--conn-held conn) '(("block:00000k" . "k")))
        (rexel-undo-close)
        (rexel-test--respond conn (car sent)
                             '((session_id . "k") (window_id . "window:1")
                               (block_id . "block:00000k")))
        (should-not (rexel--conn-held conn))
        (should (equal "session.view" (alist-get 'method (car sent))))
        (rexel-test--respond conn (car sent) (rexel-test--view "block:00000k"))
        (should (member "block:00000k" made))
        (should (equal (list buf) shown))
        ;; A session not attached is attached first.
        (rexel-undo-close)
        (rexel-test--respond conn (car sent)
                             '((session_id . "other") (block_id . "block:00000o")))
        (should (equal '((session_id . "other")) (alist-get 'payload (car sent))))
        (should (equal "session.attach" (alist-get 'method (car sent))))))))

(ert-deftest rexel-test-undo-close-connection ()
  "The connection of the last close is used, else the current block's."
  (rexel-test--with-fake-conn _sent
    (let* ((closed (rexel--make-conn :endpoints (list "closed") :client-id t))
           (rexel--undo-conn closed)
           (asked nil))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (conn object)
                   (push (cons conn (alist-get 'method object)) asked))))
        (rexel-undo-close)
        (setf (rexel--conn-client-id closed) nil)
        (rexel-undo-close)
        (should (equal `((,rexel--conn . "client.undo_close")
                         (,closed . "client.undo_close"))
                       asked))
        (setq rexel--conn nil)
        (should-error (rexel-undo-close) :type 'user-error)))))

;;; Moving a tab

(defun rexel-test--tab-view (label &rest bids)
  "Return a view labelled LABEL with one tab \"window:1\" of the blocks BIDS."
  `((label . ,label)
    (windows . [((window_id . "window:1")
                 (layers . [((blocks . ,(vconcat
                                         (mapcar (lambda (bid)
                                                   `((block_id . ,bid)
                                                     (creator_name . ,rexel--terminal-creator)))
                                                 bids))))]))])))

(defmacro rexel-test--moving (sent buf transfer &rest body)
  "Start moving BUF's tab from session \"k\" to \"t\" and run BODY.
TRANSFER is bound to the `session.transfer_window' request.  The move
was asked for with `rexel-test--created'."
  (declare (indent 3))
  `(rexel-test--with-block-buffer ,sent ,buf
     (let ((conn rexel--conn))
       (with-current-buffer ,buf (setq rexel--data-state 'live))
       (rexel--move-tab conn "k" "block:00000k" "t" rexel-test--created)
       (should (equal '("session.attach" ((session_id . "t")))
                      (list (alist-get 'method (car ,sent))
                            (alist-get 'payload (car ,sent)))))
       (rexel-test--respond conn (car ,sent) '((view . ((label . "dest")))))
       (should (equal "session.view" (alist-get 'method (car ,sent))))
       (rexel-test--respond conn (car ,sent)
                            (rexel-test--tab-view "work" "block:00000k"))
       (let ((,transfer (car ,sent)))
         (unwind-protect (progn ,@body)
           (pcase-dolist (`(,_ . ,timer) (rexel--conn-refresh-timers conn))
             (cancel-timer timer)))))))

(defvar rexel-test--created nil
  "The CREATED argument `rexel-test--moving' moves with.")

(ert-deftest rexel-test-move-tab ()
  "A moved tab's buffers stay, and stream again from the target session."
  (rexel-test--moving sent buf transfer
    (let ((conn rexel--conn)
          (attached nil))
      (should (equal "session.transfer_window" (alist-get 'method transfer)))
      (should (equal '((session_id . "k") (window_id . "window:1")
                       (to_session_id . "t") (focus . t))
                     (alist-get 'payload transfer)))
      (should (eq 'closed (buffer-local-value 'rexel--data-state buf)))
      (should-not (gethash "block:00000k" (rexel--conn-blocks conn)))
      ;; Events and views of either session leave the buffer alone.
      (cl-letf (((symbol-function 'rexel--attach-block-buffer)
                 (lambda (&rest args) (push args attached))))
        (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
        (rexel--apply-view conn "k" '((label . "work")))
        (rexel--apply-view conn "t" (rexel-test--tab-view "dest" "block:00000k"))
        (should (buffer-live-p buf))
        (should-not attached)
        ;; Keys typed meanwhile wait for the answer.
        (with-current-buffer buf (setq rexel--out-pending "x"))
        (rexel--flush-out buf)
        (should-not (rexel-test--find "com.superlogical.terminal.write" sent))
        (setq sent nil)
        (rexel-test--respond conn transfer '((revision . 3) (to_revision . 4)))
        (should (equal "t" (buffer-local-value 'rexel--session-id buf)))
        (should-not (rexel--conn-moving conn))
        (should (equal '((session_id . "t") (block_id . "block:00000k")
                         (args . ((data . "x"))))
                       (alist-get 'payload (rexel-test--find
                                            "com.superlogical.terminal.write" sent))))
        ;; A view from before the move is too old to apply.
        (should (equal 3 (alist-get "k" (rexel--conn-revisions conn) nil nil #'equal)))
        (should (equal 4 (alist-get "t" (rexel--conn-revisions conn) nil nil #'equal)))
        (should (assoc "t" (rexel--conn-refresh-timers conn)))
        ;; The emptied session is destroyed.
        (should (equal '((session_id . "k"))
                       (alist-get 'payload (rexel-test--find "session.list_blocks" sent))))
        ;; The target's view streams the block into the same buffer.
        (rexel--apply-view conn "t" `((revision . 4)
                                      ,@(rexel-test--tab-view "dest" "block:00000k")))
        (should (equal `((,conn "t" "block:00000k" ,buf)) attached))
        ;; A late `block_closed' of the session it left spares it.
        (puthash "block:00000k" buf (rexel--conn-blocks conn))
        (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
        (should (buffer-live-p buf))))))

(ert-deftest rexel-test-move-tab-refused ()
  "A refused move streams the blocks again from their session.
A session made for the move is destroyed."
  (dolist (rexel-test--created '(nil t))
    (rexel-test--moving sent buf transfer
      (let ((conn rexel--conn)
            (attached nil))
        (cl-letf (((symbol-function 'message) #'ignore))
          (rexel-test--respond conn transfer nil
                               '((code . "conflict") (message . "too many"))))
        (should (equal "k" (buffer-local-value 'rexel--session-id buf)))
        (should-not (rexel--conn-moving conn))
        (should (assoc "k" (rexel--conn-refresh-timers conn)))
        (should-not (rexel-test--find "session.list_blocks" sent))
        (should (equal (and rexel-test--created '((session_id . "t")))
                       (alist-get 'payload (rexel-test--find "session.destroy" sent))))
        (cl-letf (((symbol-function 'rexel--attach-block-buffer)
                   (lambda (&rest args) (push args attached))))
          (rexel--apply-view conn "k" (rexel-test--tab-view "work" "block:00000k")))
        (should (equal `((,conn "k" "block:00000k" ,buf)) attached))))))

(ert-deftest rexel-test-move-tab-attached-target ()
  "A target attached already is not attached again."
  (rexel-test--with-block-buffer sent _buf
    (let ((conn rexel--conn))
      (setf (alist-get "t" (rexel--conn-sessions conn) nil nil #'equal) "dest")
      (rexel--move-tab conn "k" "block:00000k" "t")
      (should (equal '("session.view" ((session_id . "t")))
                     (list (alist-get 'method (car sent))
                           (alist-get 'payload (car sent)))))
      (should-not (rexel-test--find "session.attach" sent)))))

(ert-deftest rexel-test-move-tab-connection-lost ()
  "A move whose answer the connection lost leaves its buffers to the target.
The view of whichever session has the block streams the buffer again."
  (rexel-test--moving sent buf _transfer
    (let ((conn rexel--conn)
          (attached nil))
      (let ((rexel--conns (list conn)))
        (cl-letf (((symbol-function 'message) #'ignore))
          (rexel--on-control-close conn))
        (cancel-timer (rexel--conn-timer conn)))
      (should-not (rexel--conn-moving conn))
      (should (equal "t" (buffer-local-value 'rexel--session-id buf)))
      (should (buffer-live-p buf))
      (setf (rexel--conn-client-id conn) t)
      (cl-letf (((symbol-function 'rexel--attach-block-buffer)
                 (lambda (&rest args) (push args attached))))
        ;; The source's view comes first and has the block: no move happened.
        (rexel--apply-view conn "k" (rexel-test--tab-view "work" "block:00000k")))
      (should (equal `((,conn "k" "block:00000k" ,buf)) attached)))))

(ert-deftest rexel-test-session-choices ()
  "A label several sessions share is told apart by the end of the ID."
  (should (equal '(("a <000001>" . "session:000001") ("b" . "session:000002")
                   ("a <000003>" . "session:000003"))
                 (rexel--session-choices
                  '(((label . "a") (session_id . "session:000001"))
                    ((label . "b") (session_id . "session:000002"))
                    ((label . "a") (session_id . "session:000003")))))))

(ert-deftest rexel-test-move-tab-reads-session ()
  "`rexel-move-tab' offers the other sessions and creates one for a new name."
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn)
          (list '((sessions . [((label . "work") (session_id . "k"))
                               ((label . "dest") (session_id . "t"))
                               ((label . "twin") (session_id . "session:000001"))
                               ((label . "twin") (session_id . "session:000002"))])))
          (rexel-session-label-function #'upcase)
          answer offered moved messages)
      (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq offered (mapcar #'car choices))
                   answer))
                ((symbol-function 'rexel--move-tab)
                 (lambda (_conn sid bid target &optional created)
                   (push (list sid bid target created) moved)))
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (with-current-buffer buf
          (dolist (name '("dest" "twin <000002>" "twin" "work" "" "fresh"))
            (setq answer name)
            (rexel-move-tab)
            (rexel-test--respond conn (car sent) list)))
        (should (equal '("dest" "twin <000001>" "twin <000002>") offered))
        (should (equal '("rexel: no session given"
                         "rexel: the tab is in Rex session work"
                         "rexel: several Rex sessions are labelled twin")
                       messages))
        (should (equal '("session.create" ((label . "FRESH")))
                       (list (alist-get 'method (car sent))
                             (alist-get 'payload (car sent)))))
        (rexel-test--respond conn (car sent) '((session_id . "new")))
        (should (equal '(("k" "block:00000k" "new" t)
                         ("k" "block:00000k" "session:000002" nil)
                         ("k" "block:00000k" "t" nil))
                       moved))
        ;; From Lisp nothing is asked.
        (setq sent nil moved nil)
        (with-current-buffer buf (rexel-move-tab "t"))
        (should-not sent)
        (should (equal '(("k" "block:00000k" "t" nil)) moved))))))

(ert-deftest rexel-test-kill-buffer-refused-close-shows-block-again ()
  "A block the server refuses to close gets a buffer from the next view."
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn)
          (made nil))
      (kill-buffer buf)
      (rexel-test--respond conn (rexel-test--find "block.close" sent) nil
                           '((code . "conflict") (message . "busy")))
      (should-not (rexel--conn-closing conn))
      (cl-letf (((symbol-function 'rexel--ensure-block-buffer)
                 (lambda (_conn _sid bid) (push bid made))))
        (rexel--apply-view conn "k" (rexel-test--view "block:00000k")))
      (should (equal '("block:00000k") made)))))

(ert-deftest rexel-test-kill-buffer-while-reattaching-keeps-block ()
  "The server refuses a close until the session is attached again."
  (rexel-test--with-block-buffer sent buf
    (setf (rexel--conn-attaching rexel--conn) '("k"))
    (with-current-buffer buf (setq ghostel--command-running t))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (error "Asked while reattaching"))))
      (kill-buffer buf))
    (should-not (buffer-live-p buf))
    (should-not sent)))

(ert-deftest rexel-test-control-close-forgets-closing-blocks ()
  (let* ((conn (rexel--make-conn :endpoints (list "none") :closing '("b")))
         (rexel--conns (list conn)))
    (rexel--on-control-close conn)
    (should-not (rexel--conn-closing conn))))

(ert-deftest rexel-test-kill-buffer-asks-for-running-command ()
  "A block running a command is closed only after a confirmation."
  (rexel-test--with-block-buffer sent buf
    (with-current-buffer buf (setq ghostel--command-running t))
    (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
      (kill-buffer buf))
    (should (buffer-live-p buf))
    (should-not sent)
    (cl-letf (((symbol-function 'yes-or-no-p) #'always))
      (kill-buffer buf))
    (should-not (buffer-live-p buf))
    (should (rexel-test--find "block.close" sent)))
  ;; A kill without a query after a declined one still closes the block.
  (rexel-test--with-block-buffer sent buf
    (with-current-buffer buf (setq ghostel--command-running t))
    (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
      (kill-buffer buf))
    (with-current-buffer buf
      (remove-hook 'kill-buffer-query-functions #'rexel--kill-buffer-query t))
    (kill-buffer buf)
    (should (rexel-test--find "block.close" sent))))

(ert-deftest rexel-test-kill-buffer-action ()
  "`keep' leaves the block running, and `ask' does what the answer says."
  (pcase-dolist (`(,action ,answer ,closes)
                 '((keep nil nil) (ask nil nil) (ask t t)))
    (rexel-test--with-block-buffer sent buf
      (with-current-buffer buf (setq ghostel--command-running t))
      (let ((rexel-kill-buffer-action action))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (error "Asked about the command")))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _)
                     (unless (eq action 'ask) (error "Asked with `%s'" action))
                     answer)))
          (kill-buffer buf)))
      (should-not (buffer-live-p buf))
      (should (eq closes (and (rexel-test--find "block.close" sent) t))))))

(ert-deftest rexel-test-kill-without-query-follows-action ()
  "A kill that ran no query closes the block only under `close'."
  (pcase-dolist (`(,action . ,closes) '((close . t) (ask . nil) (keep . nil)))
    (rexel-test--with-block-buffer sent buf
      (let ((rexel-kill-buffer-action action))
        (with-current-buffer buf
          (remove-hook 'kill-buffer-query-functions #'rexel--kill-buffer-query t))
        (kill-buffer buf))
      (should (eq closes (and (rexel-test--find "block.close" sent) t))))))

(defun rexel-test--block-closed (sid bid)
  "Return the event of block BID closing in session SID."
  `((type . "session_event")
    (payload . ((session_id . ,sid)
                (event . ((type . "block_closed")
                          (payload . ((block_id . ,bid)))))))))

(ert-deftest rexel-test-own-kills-close-no-block ()
  "Buffers rexel kills itself, or without a connection, leave their blocks."
  (rexel-test--with-block-buffer sent buf
    (rexel--forget-session rexel--conn "k")
    (should-not (buffer-live-p buf))
    (should-not sent))
  (rexel-test--with-block-buffer sent buf
    (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:00000k"))
    (should-not (buffer-live-p buf))
    (should-not (rexel-test--find "block.close" sent)))
  (rexel-test--with-block-buffer sent buf
    (rexel--apply-view rexel--conn "k" '((label . "work") (windows . [])))
    (should-not (buffer-live-p buf))
    (should-not sent))
  (rexel-test--with-block-buffer sent buf
    (setf (rexel--conn-client-id rexel--conn) nil)
    (with-current-buffer buf (setq ghostel--command-running t))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (error "Asked without a connection"))))
      (kill-buffer buf))
    (should-not (buffer-live-p buf))
    (should-not sent)))

(ert-deftest rexel-test-last-block-closed-destroys-session ()
  "A session is destroyed once the server lists no block of it."
  (pcase-dolist (`(,blocks . ,destroyed)
                 '(([] . t)
                   ([((block_id . "block:00000d") (placement . "detached"))])))
    ;; A block closed from here has no buffer when the event arrives.
    (dolist (killed '(t nil))
      (rexel-test--with-block-buffer sent buf
        (let ((conn rexel--conn))
          (when killed (kill-buffer buf))
          (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
          (should-not (buffer-live-p buf))
          (should (equal "session.list_blocks" (alist-get 'method (car sent))))
          (should (equal '((session_id . "k")) (alist-get 'payload (car sent))))
          (rexel-test--respond conn (car sent) `((blocks . ,blocks)))
          (should (equal (and destroyed '((session_id . "k")))
                         (alist-get 'payload (rexel-test--find "session.destroy"
                                                               sent))))))))
  ;; A session destroyed meanwhile is no error.
  (rexel-test--with-block-buffer sent buf
    (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:00000k"))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest args) (error "Message: %S" args))))
      (rexel-test--respond rexel--conn (car sent) nil
                           '((code . "session_not_found") (message . "gone"))))
    (should-not (rexel-test--find "session.destroy" sent)))
  ;; A session detached meanwhile stays.
  (rexel-test--with-block-buffer sent buf
    (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:00000k"))
    (rexel--forget-session rexel--conn "k")
    (rexel-test--respond rexel--conn (car sent) '((blocks . [])))
    (should-not (rexel-test--find "session.destroy" sent))))

(ert-deftest rexel-test-session-in-use-is-not-destroyed ()
  "An empty session stays while a command's request for it is unanswered."
  (dolist (use (list (lambda (conn) (rexel--with-view conn "k" #'ignore))
                     (lambda (conn) (rexel--open-tab conn "k" nil))
                     (lambda (conn)
                       (let ((rexel--conns (list conn)))
                         (rexel-request nil "session.new_window"
                                        '((session_id . "k")) #'ignore)))))
    (rexel-test--with-block-buffer sent buf
      (let ((conn rexel--conn))
        (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
        (let ((listing (car sent)))
          (funcall use conn)
          (rexel-test--respond conn listing '((blocks . [])))
          (should-not (rexel-test--find "session.destroy" sent))
          (rexel-test--respond conn (car sent) nil
                               '((code . "internal") (message . "no")))
          (should-not (rexel--conn-busy conn))))))
  ;; So it does until the view with the block of a tab made by its ID.
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (made nil))
      (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
      (let ((listing (car sent)))
        (rexel-request nil "session.new_window" '((session_id . "k"))
                       (lambda (result _err) (setq made result)))
        (rexel-test--respond conn (car sent) '((block_ids . ["block:00000n"])))
        (should made)
        (should (equal "session.view" (alist-get 'method (car sent))))
        (rexel-test--respond conn listing '((blocks . [])))
        (should-not (rexel-test--find "session.destroy" sent)))))
  ;; A tab opened meanwhile has a buffer.
  (rexel-test--with-block-buffer sent buf
    (let ((conn rexel--conn)
          (new (generate-new-buffer "rexel-test-new")))
      (unwind-protect
          (progn
            (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
            (with-current-buffer new
              (setq rexel--session-id "k" rexel--block-id "block:00000n"))
            (rexel-test--respond conn (car sent) '((blocks . [])))
            (should-not (rexel-test--find "session.destroy" sent)))
        (kill-buffer new)))))

(ert-deftest rexel-test-session-request-reports-errors ()
  "An error is shown as a message, unless it says the session is gone."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (messages nil)
          (results nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (dolist (code '("session_not_found" "conflict"))
          (rexel--session-request conn "k" "session.destroy"
                                  (lambda (result) (push result results)))
          (rexel-test--respond conn (car sent) nil
                               `((code . ,code) (message . "no")))))
      (rexel--session-request conn "k" "session.destroy"
                              (lambda (result) (push result results)))
      (should (equal '((session_id . "k")) (alist-get 'payload (car sent))))
      (rexel-test--respond conn (car sent) '((revision . 1)))
      (should (equal '(((revision . 1))) results))
      (should (= 1 (length messages)))
      (should (string-match-p "session\\.destroy.*conflict" (car messages))))))

(ert-deftest rexel-test-block-closed-leaves-session ()
  "A session with a block buffer, not attached or being reattached stays.
So does every session with `rexel-destroy-empty-sessions' nil."
  (rexel-test--with-block-buffer sent buf
    (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:00000x"))
    (should (buffer-live-p buf))
    (should-not sent))
  (rexel-test--with-block-buffer sent buf
    (rexel--on-event rexel--conn (rexel-test--block-closed "other" "block:00000x"))
    (should-not sent))
  (rexel-test--with-block-buffer sent buf
    (setf (rexel--conn-attaching rexel--conn) '("k"))
    (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:00000k"))
    (should-not sent))
  (rexel-test--with-block-buffer sent buf
    (let ((rexel-destroy-empty-sessions nil))
      (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:00000k")))
    (should-not (buffer-live-p buf))
    (should-not sent)))

(defmacro rexel-test--with-local-server (sent shown &rest body)
  "Run BODY with a fake connection to this machine's server.
The requests collect in SENT.  A block gets a plain buffer, and SHOWN
collects the (BLOCK-ID ACTION) the buffers are popped to with."
  (declare (indent 2))
  `(rexel-test--with-fake-conn ,sent
     (let ((rexel--conns (list rexel--conn))
           (,shown nil)
           (made nil))
       (cl-letf (((symbol-function 'rexel--ensure-block-buffer)
                  (lambda (conn sid bid)
                    (or (gethash bid (rexel--conn-blocks conn))
                        (let ((buf (generate-new-buffer bid)))
                          (push buf made)
                          (with-current-buffer buf
                            (setq rexel--conn conn rexel--session-id sid
                                  rexel--block-id bid))
                          (puthash bid buf (rexel--conn-blocks conn))))))
                 ((symbol-function 'pop-to-buffer)
                  (lambda (buf &optional action _norecord)
                    (push (list (buffer-local-value 'rexel--block-id buf) action)
                          ,shown)
                    buf)))
         (unwind-protect (progn ,@body)
           (mapc #'kill-buffer made))))))

(defconst rexel-test--home-view
  `((label . "emacs") (active_window_id . "w2")
    (windows . [,(rexel-test--tab "w1" "" '((block_id . "block:00000a"))
                                  (rexel-test--block "block:00000a"))
                ,(append
                  '((focused_block_id . "block:00000b"))
                  (rexel-test--tab "w2" "" '((block_id . "block:00000b"))
                                   (rexel-test--block "block:00000b")))]))
  "A view of two tabs with one shell each, the second active.")

(defun rexel-test--new-tab-label (sent)
  "Return the tab label of the newest `session.new_window' request in SENT."
  (alist-get 'window_label
             (alist-get 'payload (rexel-test--find "session.new_window" sent))))

(ert-deftest rexel-test-rexel-creates-its-session ()
  "Without a session of that label, `rexel' creates one in `default-directory'."
  (rexel-test--with-local-server sent shown
    (let ((conn rexel--conn)
          (default-directory "/usr/lib/"))
      (rexel)
      (should (equal "session.list" (alist-get 'method (car sent))))
      (rexel-test--respond conn (car sent)
                           '((sessions . [((label . "other") (session_id . "o"))])))
      (let* ((payload (alist-get 'payload (car sent)))
             (window (aref (alist-get 'initial_windows payload) 0)))
        (should (equal "session.create" (alist-get 'method (car sent))))
        (should (equal "emacs" (alist-get 'label payload)))
        (should (equal "/usr/lib"
                       (alist-get 'cwd (alist-get 'options
                                                  (alist-get 'block
                                                             (alist-get 'layout window)))))))
      (rexel-test--respond conn (car sent) '((session_id . "home")))
      (should (equal '((session_id . "home")) (alist-get 'payload (car sent))))
      (rexel-test--respond conn (car sent) `((view . ,rexel-test--home-view)))
      (should (equal `(("block:00000b" ,rexel--same-window)) shown)))))

(ert-deftest rexel-test-rexel-attaches-a-session-of-the-server ()
  "A session the server has is attached, and its focused block shown."
  (rexel-test--with-local-server sent shown
    (let ((conn rexel--conn)
          (rexel-default-session "main"))
      (rexel)
      (rexel-test--respond conn (car sent)
                           '((sessions . [((label . "main") (session_id . "home"))])))
      (should (equal "session.attach" (alist-get 'method (car sent))))
      (rexel-test--respond conn (car sent) `((view . ,rexel-test--home-view)))
      (should (equal `(("block:00000b" ,rexel--same-window)) shown))
      (should-not (rexel-test--find "session.create" sent)))))

(ert-deftest rexel-test-rexel-default-session-function ()
  "The function names the session, except with two \\[universal-argument]."
  (let ((rexel-default-session "main")
        opened)
    (cl-letf (((symbol-function 'rexel--open-session)
               (lambda (&rest args) (push args opened))))
      (let ((rexel-default-session-function (lambda () "proj")))
        (rexel)
        (rexel '(4))
        (rexel 2)
        (rexel '(16)))
      (let ((rexel-default-session-function #'ignore))
        (rexel '(4))))
    (should (equal '(("proj" nil) ("proj" (4)) ("proj" 2) ("main" (16))
                     ("main" (4)))
                   (nreverse opened)))))

(ert-deftest rexel-test-rexel-shows-the-block-selected-last ()
  "Of an attached session, the block a window showed last comes back."
  (rexel-test--with-local-server sent shown
    (let ((conn rexel--conn))
      (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal) "emacs")
      (rexel--apply-view conn "home" rexel-test--home-view)
      ;; Both were shown; the one earlier in the buffer list was selected last.
      (dolist (bid '("block:00000a" "block:00000b"))
        (with-current-buffer (gethash bid (rexel--conn-blocks conn))
          (setq buffer-display-time (current-time))))
      (bury-buffer (gethash "block:00000b" (rexel--conn-blocks conn)))
      (rexel)
      (should (equal "session.view" (alist-get 'method (car sent))))
      (rexel-test--respond conn (car sent) rexel-test--home-view)
      (should (equal `(("block:00000a" ,rexel--same-window)) shown)))))

(ert-deftest rexel-test-rexel-prefix-argument ()
  "A number shows that tab; another argument, or no such tab, opens one."
  (pcase-dolist (`(,arg ,block ,opens) '((1 "block:00000a" nil)
                                         (2 "block:00000b" nil)
                                         (3 nil t) (0 nil t) ((4) nil t)))
    (rexel-test--with-local-server sent shown
      (let ((conn rexel--conn)
            (default-directory "/usr/lib/"))
        (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal)
              "emacs")
        (rexel arg)
        (rexel-test--respond conn (car sent) rexel-test--home-view)
        (should (equal block (caar shown)))
        (should (eq opens (and (rexel-test--find "session.new_window" sent) t)))
        (when opens
          (should (equal "/usr/lib"
                         (rexel-test--new-cwd "session.new_window" sent)))
          (rexel-test--respond conn (car sent) '((block_ids . ["block:00000n"])))
          (should (equal `(("block:00000n" ,rexel--same-window)) shown)))))))

(ert-deftest rexel-test-rexel-opens-a-tab-in-an-empty-session ()
  "A session whose blocks all closed gets a tab."
  (rexel-test--with-local-server sent shown
    (let ((conn rexel--conn))
      (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal) "emacs")
      (rexel)
      (rexel-test--respond conn (car sent) '((label . "emacs")))
      (should-not shown)
      (should (rexel-test--find "session.new_window" sent)))))

(ert-deftest rexel-test-open-session-labels-a-new-tab ()
  "The tab label goes to a new tab, also the first of a new session."
  (rexel-test--with-local-server sent shown
    (ignore shown)
    (let ((conn rexel--conn))
      (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal) "emacs")
      (rexel--open-session "emacs" t "logs")
      (rexel-test--respond conn (car sent) rexel-test--home-view)
      (should (equal "logs" (rexel-test--new-tab-label sent)))
      (rexel--open-session "new" t "logs")
      (rexel-test--respond conn (car sent) '((sessions . [])))
      (let ((payload (alist-get 'payload (car sent))))
        (should (equal "new" (alist-get 'label payload)))
        (should (equal "logs" (alist-get 'window_label
                                         (aref (alist-get 'initial_windows payload)
                                               0))))))))

(ert-deftest rexel-test-find-session-asks-among-several ()
  "Several sessions of one label are told apart by the ends of their IDs."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          found asked)
      (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq asked (mapcar #'car collection))
                   (cadr asked))))
        (rexel--find-session conn "work" (lambda (sid) (setq found sid)))
        (rexel-test--respond
         conn (car sent)
         '((sessions . [((label . "work") (session_id . "session:aaaaaa"))
                        ((label . "play") (session_id . "session:cccccc"))
                        ((label . "work") (session_id . "session:bbbbbb"))]))))
      (should (equal '("work <aaaaaa>" "work <bbbbbb>") asked))
      (should (equal "session:bbbbbb" found))
      ;; An attached session is found without asking the server.
      (setq sent nil)
      (setf (alist-get "session:aaaaaa" (rexel--conn-sessions conn) nil nil #'equal)
            "work")
      (rexel--find-session conn "work" (lambda (sid) (setq found sid)))
      (should (equal "session:aaaaaa" found))
      (should-not sent))))

(ert-deftest rexel-test-find-session-without-a-choice-does-nothing ()
  "An empty answer to the question which session is no session to create."
  (rexel-test--with-fake-conn sent
    (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
              ((symbol-function 'completing-read) (lambda (&rest _) "")))
      (rexel--find-session rexel--conn "work"
                           (lambda (_sid) (error "Called without a choice")))
      (rexel-test--respond
       rexel--conn (car sent)
       '((sessions . [((label . "work") (session_id . "session:aaaaaa"))
                      ((label . "work") (session_id . "session:bbbbbb"))]))))))

(ert-deftest rexel-test-connect-directory-on-this-machine ()
  "A ready connection is used; without a server one is started, or left."
  (let* ((conn (rexel--make-conn :endpoints (list "sock") :client-id t))
         (remote (rexel--make-conn :endpoints (list "x") :client-id t :host "studio"))
         (rexel--conns (list remote conn))
         (hosts nil)
         got dialled started)
    (cl-letf (((symbol-function 'rexel--hosts) (lambda () hosts))
              ((symbol-function 'rexel--connect)
               (lambda (host callback) (setq dialled host) (funcall callback 'new)))
              ((symbol-function 'rexel--autostart-server)
               (lambda () (setq started t hosts '(("studio" "x") (nil "sock"))))))
      ;; A TRAMP directory on this machine is one of this machine's server.
      (dolist (default-directory '("/usr/lib/" "/sudo::/etc/" "/ssh:localhost:/tmp/"))
        (setq got nil)
        (rexel--connect-directory (lambda (c) (setq got c)))
        (should (eq conn got))
        (should-not (rexel--conn-tramp conn)))
      (should-not dialled)
      (let ((default-directory "/usr/lib/"))
        (setq rexel--conns (list remote))
        (rexel--connect-directory (lambda (c) (setq got c)) t)
        (should (eq conn got))
        (should-not (or dialled started))
        (rexel--connect-directory (lambda (c) (setq got c)))
        (should started)
        (should (equal '(nil "sock") dialled))
        (should (eq 'new got))
        (setq hosts nil)
        (cl-letf (((symbol-function 'rexel--autostart-server) #'ignore))
          (should-error (rexel--connect-directory #'ignore) :type 'user-error))))))

(defun rexel-test--destroy (attached reports answer &optional confirm)
  "Destroy session \"home\" and return what was asked and requested.
ATTACHED says whether the connection is attached to it.  REPORTS are the
process reports of its two blocks, in the order asked for; nil answers
with an error.  ANSWER is the answer to a question, and CONFIRM is
passed on.  Return (PROMPTS . METHODS), the methods oldest first."
  (let (prompts result)
    (rexel-test--with-fake-conn sent
      (let ((conn rexel--conn))
        (when attached
          (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal)
                "emacs"))
        (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                  ((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (push prompt prompts) answer)))
          (rexel--destroy-session conn "home" "emacs" confirm)
          (rexel-test--respond conn (car sent)
                               (if attached
                                   rexel-test--home-view
                                 `((view . ,rexel-test--home-view))))
          (dolist (request (seq-take sent 2))
            (let ((report (pop reports)))
              (rexel-test--respond conn request report
                                   (and (null report) '((code . "x")))))))
        (setq result (cons prompts
                           (nreverse (mapcar (lambda (o) (alist-get 'method o))
                                             sent))))))
    result))

(defconst rexel-test--idle-report
  '((foreground . ((name . "zsh") (pid . 2))))
  "A process report of a block whose shell is in the foreground.")

(ert-deftest rexel-test-tramp-host ()
  "A TRAMP prefix names a server by `rexel-tramp-hosts', its label or its address."
  (let ((hosts '((nil "/tmp/rex.sock")
                 ("Studio" "https://rex.tail1234.ts.net" "https://10.0.0.2:7297")
                 ("devbox" "/tmp/devbox.sock")))
        (rexel-tramp-hosts nil))
    (should (equal "Studio" (car (rexel--tramp-host "/ssh:studio:" hosts))))
    (should (equal "Studio" (car (rexel--tramp-host "/ssh:daniel@studio:" hosts))))
    (should (equal "Studio" (car (rexel--tramp-host "/ssh:studio#2222:" hosts))))
    (should (equal "Studio" (car (rexel--tramp-host "/ssh:rex.tail1234.ts.net:"
                                                    hosts))))
    (should (equal "Studio" (car (rexel--tramp-host "/ssh:10.0.0.2:" hosts))))
    (should-not (rexel--tramp-host "/ssh:box:" hosts))
    ;; This machine's server, which has no label, is never the one.
    (should-not (rexel--tramp-host "/ssh:nil:" hosts))
    (let ((rexel-tramp-hosts '(("devbox" . "/ssh:box:") ("gone" . "/ssh:studio:"))))
      (should (equal "devbox" (car (rexel--tramp-host "/ssh:box:" hosts))))
      (should (equal "Studio" (car (rexel--tramp-host "/ssh:studio:" hosts)))))
    ;; A prefix with a hop is compared as the prefix of a file under it,
    ;; which keeps the hop before Emacs 29.
    (let ((rexel-tramp-hosts '(("devbox" . "/ssh:jump|ssh:box:"))))
      (should (equal "devbox" (car (rexel--tramp-host
                                    (file-remote-p "/ssh:jump|ssh:box:/tmp/")
                                    hosts)))))))

(ert-deftest rexel-test-connect-directory-on-another-machine ()
  "A TRAMP directory is served by the server of its machine, or by none."
  (let* ((rexel--conns nil)
         (rexel-tramp-hosts nil)
         (studio (rexel--make-conn :endpoints (list "x") :client-id t :host "studio"))
         (asked 0) dialled got)
    (cl-letf (((symbol-function 'rexel--hosts)
               (lambda () (cl-incf asked) '((nil "sock") ("studio" "x"))))
              ((symbol-function 'rexel--connect)
               (lambda (host callback) (setq dialled host) (funcall callback studio)))
              ((symbol-function 'rexel--autostart-server)
               (lambda () (error "Offered to start a server"))))
      (let ((default-directory "/ssh:studio:/srv/app/"))
        (rexel--connect-directory (lambda (c) (setq got c)))
        (should (eq studio got))
        (should (equal '("studio" "x") dialled))
        (should (equal "/ssh:studio:" (rexel--conn-prefix studio)))
        ;; A connection that has the prefix is used without a new search.
        (setq rexel--conns (list studio) dialled nil asked 0)
        (rexel--connect-directory (lambda (c) (setq got c)))
        (should (eq studio got))
        (should-not dialled)
        (should (= 0 asked)))
      ;; A server that cannot be dialled does not run.
      (let ((default-directory "/ssh:studio:/srv/app/")
            (rexel--conns nil))
        (cl-letf (((symbol-function 'rexel--connect)
                   (lambda (&rest _) (user-error "Rex server socket is gone"))))
          (rexel--connect-directory #'ignore t)
          (should-error (rexel--connect-directory #'ignore) :type 'user-error)))
      (let ((default-directory "/telnet:box:/srv/app/"))
        (setq got nil)
        (rexel--connect-directory (lambda (c) (setq got c)) t)
        (should-not got)
        (should-error (rexel--connect-directory #'ignore) :type 'user-error)))))

(ert-deftest rexel-test-remote-block-starts-under-the-prefix ()
  "The buffer of a block on a server with a TRAMP prefix is in a directory there."
  (let ((conn (rexel--make-conn :endpoints (list "x") :host "studio"
                                :tramp "/ssh:studio:"
                                :sessions (list (cons "s" "work"))))
        (rexel-tramp-hosts nil))
    (cl-letf (((symbol-function 'ghostel-make-terminal)
               (lambda (buffer &rest _) buffer))
              ((symbol-function 'rexel-block-mode) #'ignore)
              ((symbol-function 'rexel--open-data-connection) #'ignore)
              ((symbol-function 'rexel--ports-fetch) #'ignore))
      (with-temp-buffer
        (setq default-directory "/usr/lib/")
        (rexel--attach-block-buffer conn "s" "block:00000a" (current-buffer))
        (should (equal "/ssh:studio:/" default-directory))
        (setq default-directory "/ssh:studio:/srv/app/")
        (rexel--attach-block-buffer conn "s" "block:00000a" (current-buffer))
        (should (equal "/ssh:studio:/srv/app/" default-directory)))
      (setf (rexel--conn-tramp conn) nil)
      (with-temp-buffer
        (setq default-directory "/usr/lib/")
        (rexel--attach-block-buffer conn "s" "block:00000b" (current-buffer))
        (should (equal "/usr/lib/" default-directory))))))

(ert-deftest rexel-test-remote-block-follows-its-shell-under-the-prefix ()
  "A block of a server with a TRAMP prefix has its shell's directory under it."
  (rexel-test--with-fake-conn sent
    (ignore sent)
    (let ((conn rexel--conn)
          (shell '((name . "zsh") (pid . 2) (cwd . "/srv/app")))
          (rexel-tramp-hosts nil)
          dirs)
      (setf (rexel--conn-host conn) "studio")
      (puthash "b" (current-buffer) (rexel--conn-blocks conn))
      (cl-letf (((symbol-function 'ghostel-set-directory)
                 (lambda (dir) (push dir dirs))))
        (rexel--on-block-event conn (rexel-test--process-event shell))
        (should-not dirs)
        (setf (rexel--conn-tramp conn) "/ssh:studio:")
        (rexel--on-block-event conn (rexel-test--process-event shell))
        (should (equal '("/ssh:studio:/srv/app") dirs))
        (setf (rexel--conn-host conn) nil)
        (rexel--on-block-event conn (rexel-test--process-event shell))
        (should (equal "/srv/app" (car dirs)))))))

(ert-deftest rexel-test-destroy-session-asks-for-running-commands ()
  "A session goes at once when its blocks are idle, else after a question."
  (let ((process "com.superlogical.terminal.process")
        (idle rexel-test--idle-report)
        (running rexel-test--process-answer))
    (should (equal `(nil "session.view" ,process ,process "session.destroy")
                   (rexel-test--destroy t (list idle idle) nil)))
    (should (equal `(("Rex session emacs runs 1 command; destroy it? ")
                     "session.view" ,process ,process "session.destroy")
                   (rexel-test--destroy t (list idle running) t)))
    (should (equal `(("Rex session emacs runs 2 commands; destroy it? ")
                     "session.view" ,process ,process)
                   (rexel-test--destroy t (list running running) nil)))
    ;; A block that reports nothing may run one.
    (should (equal `(("Rex session emacs runs 1 command; destroy it? ")
                     "session.view" ,process ,process)
                   (rexel-test--destroy t (list idle nil) nil)))
    (should (equal `(("Destroy Rex session emacs? ")
                     "session.view" ,process ,process "session.destroy")
                   (rexel-test--destroy t (list idle idle) t t)))))

(ert-deftest rexel-test-destroy-session-skips-blocks-being-closed ()
  "A block whose close is unanswered is not asked for its processes."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn))
      (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal) "emacs"
            (rexel--conn-closing conn) '("block:00000b"))
      (rexel--destroy-session conn "home" "emacs")
      (rexel-test--respond conn (car sent) rexel-test--home-view)
      (should (equal '((session_id . "home") (block_id . "block:00000a"))
                     (alist-get 'payload (car sent))))
      (should (= 1 (rexel-test--count "com.superlogical.terminal.process" sent)))
      (rexel-test--respond conn (car sent) rexel-test--idle-report)
      (should (equal "session.destroy" (alist-get 'method (car sent)))))))

(ert-deftest rexel-test-destroy-session-attaches-for-the-time ()
  "The server answers about a session only to a connection attached to it."
  (let ((process "com.superlogical.terminal.process")
        (idle rexel-test--idle-report)
        (running rexel-test--process-answer))
    (should (equal `(nil "session.attach" ,process ,process "session.destroy")
                   (rexel-test--destroy nil (list idle idle) nil)))
    (should (equal `(("Rex session emacs runs 1 command; destroy it? ")
                     "session.attach" ,process ,process "session.detach")
                   (rexel-test--destroy nil (list running idle) nil)))))

(ert-deftest rexel-test-session-being-reattached-is-left-alone ()
  "The server refuses requests about a session until it is attached again."
  (rexel-test--with-local-server sent shown
    (ignore shown)
    (let ((conn rexel--conn))
      (setf (alist-get "home" (rexel--conn-sessions conn) nil nil #'equal) "emacs"
            (rexel--conn-attaching conn) '("home"))
      (rexel)
      (rexel--destroy-session conn "home" "emacs")
      (should-not sent))))

(ert-deftest rexel-test-with-processes ()
  "The reports that came are handed on, at the latest when the timer runs."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (timers nil) got)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest _)
                   (push function timers)
                   (timer-create))))
        (rexel--with-processes conn "s" nil (lambda (r) (setq got (list r))))
        (should (equal '(nil) got))
        (rexel--with-processes conn "s" '("a" "b") (lambda (r) (setq got r)))
        (rexel-test--respond conn (car sent) '((home . "/h")))
        (should (equal '(nil) got))
        (funcall (car timers))
        (should (equal '(("b" (home . "/h"))) got))
        ;; A report after that changes nothing.
        (setq got 'unchanged)
        (rexel-test--respond conn (cadr sent) '((home . "/h")))
        (should (eq 'unchanged got))))))

(ert-deftest rexel-test-declined-kills-are-collected ()
  "A command that binds `rexel--kill-declined' learns which sessions keep a block."
  (rexel-test--with-block-buffer sent buf
    (ignore sent)
    (with-current-buffer buf (setq ghostel--command-running t))
    (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
      (let ((rexel--kill-declined nil))
        (kill-buffer buf)
        (should (equal '("k") rexel--kill-declined)))
      (kill-buffer buf)
      (should (eq t rexel--kill-declined))))
  ;; Under `ask', a block kept on the server is collected too.
  (rexel-test--with-block-buffer sent buf
    (ignore sent)
    (let ((rexel-kill-buffer-action 'ask)
          (rexel--kill-declined nil))
      (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
        (kill-buffer buf))
      (should-not (buffer-live-p buf))
      (should (equal '("k") rexel--kill-declined)))))

(ert-deftest rexel-test-no-session-has-no-buffers ()
  "An event without a session ID matches no buffer."
  (should-not (rexel--session-buffers nil)))

;;; For other packages

(ert-deftest rexel-test-block-mode-hook-error ()
  "A block whose mode hook signals is streamed and closes when killed."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (rexel-block-mode-hook (list (lambda () (error "Hook failed"))))
          (debug-on-error nil)
          (inhibit-message t))
      (setf (rexel--conn-sessions conn) (list (cons "s" "work")))
      (cl-letf (((symbol-function 'ghostel-make-terminal)
                 (lambda (buffer &rest _) buffer)))
        (should (eq (current-buffer)
                    (rexel--attach-block-buffer conn "s" "b" (current-buffer))))
        (should (= 1 (rexel-test--count "data.connect" sent)))
        (should (memq #'rexel--kill-buffer-query kill-buffer-query-functions))
        (should (memq #'rexel--block-buffer-killed kill-buffer-hook))))))

(ert-deftest rexel-test-block-mode-hook-error-keeps-view ()
  "A view is applied whole when the mode hook signals in each of its blocks."
  (rexel-test--with-fake-conn _sent
    (let ((conn rexel--conn)
          (rexel-block-mode-hook (list (lambda () (error "Hook failed"))))
          (debug-on-error nil)
          (inhibit-message t)
          (view `((label . "work")
                  (windows . [((layers . [((blocks . [((block_id . "block:hook-a")
                                                       (creator_name . ,rexel--terminal-creator))
                                                      ((block_id . "block:hook-b")
                                                       (creator_name . ,rexel--terminal-creator))]))]))]))))
      (cl-letf (((symbol-function 'ghostel-make-terminal)
                 (lambda (name &rest _) (get-buffer-create name))))
        (unwind-protect
            (progn
              (rexel--apply-view conn "hook" view)
              (should (buffer-live-p (rexel-block-buffer "block:hook-a")))
              (should (buffer-live-p (rexel-block-buffer "block:hook-b")))
              (should (equal '("*rex:work:1*" "*rex:work:1.2*")
                             (sort (mapcar #'buffer-name
                                           (seq-filter
                                            (lambda (buffer)
                                              (equal (rexel-session-id buffer) "hook"))
                                            (rexel-block-buffers)))
                                   #'string<))))
          (mapc #'rexel--discard-buffer (rexel--session-buffers "hook")))))))

(defmacro rexel-test--with-lookup-block (buf conn sid bid &rest body)
  "Run BODY with BUF a buffer of block BID in session SID on CONN."
  (declare (indent 4))
  `(let ((,buf (generate-new-buffer "rexel-test-lookup")))
     (unwind-protect
         (progn
           (with-current-buffer ,buf
             (setq rexel--conn ,conn rexel--session-id ,sid rexel--block-id ,bid))
           ,@body)
       (kill-buffer ,buf))))

(ert-deftest rexel-test-lookup-block ()
  "The lookups name the block, session and server of a block buffer."
  (let ((conn (rexel--make-conn :host "box" :sessions '(("lookup:s" . "work"))))
        killed)
    (rexel-test--with-lookup-block buf conn "lookup:s" "lookup:b"
      (setq killed buf)
      (should (rexel-block-p buf))
      (should (equal "lookup:b" (rexel-block-id buf)))
      (should (equal "lookup:s" (rexel-session-id buf)))
      (should (equal "work" (rexel-session-label buf)))
      (should (equal "box" (rexel-host buf)))
      (with-current-buffer buf
        (should (rexel-block-p))
        (should (equal "lookup:b" (rexel-block-id)))
        (should (equal "lookup:s" (rexel-session-id)))
        (should (equal "work" (rexel-session-label)))
        (should (equal "box" (rexel-host)))))
    (dolist (lookup '(rexel-block-p rexel-block-id rexel-session-id
                      rexel-session-label rexel-host rexel-block-live-p))
      (should-not (funcall lookup killed))
      (with-temp-buffer
        (should-not (funcall lookup))))))

(ert-deftest rexel-test-lookup-without-connection ()
  "A block buffer without a connection is one without a label or a server."
  (rexel-test--with-lookup-block buf nil "lookup:s" "lookup:b"
    (should (rexel-block-p buf))
    (should (equal "lookup:s" (rexel-session-id buf)))
    (should-not (rexel-session-label buf))
    (should-not (rexel-host buf))))

(ert-deftest rexel-test-lookup-unlabelled ()
  "A found server has no label, and neither has a session the connection lacks."
  (rexel-test--with-lookup-block buf (rexel--make-conn) "lookup:s" "lookup:b"
    (should-not (rexel-host buf))
    (should-not (rexel-session-label buf))))

(ert-deftest rexel-test-lookup-live ()
  "A block is live only once its snapshot is restored and until its stream ends."
  (rexel-test--with-lookup-block buf nil "lookup:s" "lookup:b"
    (dolist (state '(nil welcome snapshot closed))
      (with-current-buffer buf (setq rexel--data-state state))
      (should-not (rexel-block-live-p buf)))
    (with-current-buffer buf
      (setq rexel--data-state 'live)
      (should (rexel-block-live-p)))
    (should (rexel-block-live-p buf))))

(ert-deftest rexel-test-lookup-buffers ()
  "Block buffers are found, all of them and by block."
  (rexel-test--with-lookup-block one nil "lookup:s" "lookup:1"
    (rexel-test--with-lookup-block two nil "lookup:s" "lookup:2"
      (rexel-test--with-lookup-block other nil "lookup:t" "lookup:3"
        (with-temp-buffer
          (let ((all (rexel-block-buffers)))
            (should (memq one all))
            (should (memq two all))
            (should (memq other all))
            (should-not (memq (current-buffer) all)))
          (should (eq two (rexel-block-buffer "lookup:2")))
          (should-not (rexel-block-buffer "lookup:none"))
          (should-not (rexel-block-buffer nil)))))))

(ert-deftest rexel-test-status-entry ()
  "A server's status record becomes an entry ghostel can label."
  (should (equal '("" :state blocked :kind question :progress nil
                   :app "claude" :title "Plan" :msg "Proceed?")
                 (rexel-status-entry
                  '((state . "blocked") (kind . "question") (app . "claude")
                    (effective_app . "claude") (title . "Plan")
                    (msg . "Proceed?")))))
  (let ((entry (rexel-status-entry
                '((id . "build") (state . "working") (progress . 40)
                  (effective_app . "claude")))))
    (should (equal '("build" :state working :kind nil :progress 40
                     :app "claude" :title nil :msg nil)
                   entry))
    (should (string-search "40" (ghostel-status-label (list entry))))))

;;; Opening URLs and files

(defun rexel-test--perform (url &optional kind action block)
  "Return the event of a request to open URL from a principal of KIND.
KIND is \"peer\" unless given, ACTION `client.url.open' and BLOCK the
block of `rexel-test--with-block-buffer'."
  `((type . "client_perform_requested")
    (payload . ((call_id . "7")
                (action . ,(or action "client.url.open"))
                (args . ((url . ,url)))
                (origin . "cli")
                (session_id . "k")
                (block_id . ,(or block "block:00000k"))
                (requester . ((principal . ((kind . ,(or kind "peer"))
                                            (display . "uid 501")))))))))

(defun rexel-test--reply (sent)
  "Return what the `client.reply' in SENT says after its call ID.
That is (result . :null), or (error . ERROR)."
  (let ((payload (alist-get 'payload (rexel-test--find "client.reply" sent))))
    (should (equal "7" (alist-get 'call_id payload)))
    (cadr payload)))

(defun rexel-test--refused-p (sent)
  "Return non-nil when the `client.reply' in SENT refuses."
  (equal "refused" (alist-get 'code (cdr (rexel-test--reply sent)))))

(defmacro rexel-test--opening (sent buf browsed answer &rest body)
  "Run BODY as `rexel-test--with-block-buffer' with SENT and BUF.
The (URL . BUFFER) of each `browse-url' collect in BROWSED, and a prompt
calls ANSWER, a function."
  (declare (indent 4))
  `(rexel-test--with-block-buffer ,sent ,buf
     (let ((,browsed nil)
           (rexel--open-asking nil))
       (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                 ((symbol-function 'browse-url)
                  (lambda (url &rest _)
                    (push (cons url (current-buffer)) ,browsed)))
                 ((symbol-function 'yes-or-no-p) ,answer))
         ,@body))))

(ert-deftest rexel-test-open-url ()
  "A link a program asks for opens in its block's buffer, and is answered."
  (rexel-test--opening sent buf browsed (lambda (_) (error "Asked"))
    (let ((rexel-open-urls t)
          (conn rexel--conn))
      (rexel--on-event conn (rexel-test--perform "https://example.com/a?b=1"))
      (should (equal `(("https://example.com/a?b=1" . ,buf)) browsed))
      (should (equal '(result . :null) (rexel-test--reply sent)))
      ;; The caller gave up meanwhile.
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest _) (error "Reported"))))
        (rexel-test--respond conn (car sent) nil '((code . "not_found"))))
      ;; From a block rexel does not show, in no block's buffer.
      (setq browsed nil)
      (rexel--on-event conn (rexel-test--perform "http://localhost:8123/" nil nil
                                                 "block:other"))
      (should (equal "http://localhost:8123/" (caar browsed)))
      (should-not (buffer-live-p (cdar browsed)))
      ;; There a link to localhost of another machine has no forward.
      (setf (rexel--conn-host conn) "far")
      (setq browsed nil sent nil)
      (rexel--on-event conn (rexel-test--perform "http://localhost:8123/" nil nil
                                                 "block:other"))
      (should-not browsed)
      (should (rexel-test--refused-p sent))
      (rexel--on-event conn (rexel-test--perform "https://example.com/" nil nil
                                                 "block:other"))
      (should (equal "https://example.com/" (caar browsed)))
      (let ((rexel-port-forward-links nil))
        (rexel--on-event conn (rexel-test--perform "http://localhost:8123/" nil nil
                                                   "block:other")))
      (should (equal "http://localhost:8123/" (caar browsed))))))

(ert-deftest rexel-test-open-refuses ()
  "Another action, another kind of URL and a nil option are refused unasked."
  (dolist (case '(("client.window.new" "https://example.com/" t "not_supported")
                  (nil "mailto:someone@example.com" t "refused")
                  (nil "javascript:alert(1)" t "refused")
                  (nil "file:relative" t "refused")
                  (nil "file:" t "refused")
                  (nil "file://host/share" t "refused")
                  (nil "https://exa mple.com/" t "refused")
                  (nil "https://bücher.example/" t "refused")
                  (nil nil t "refused")
                  (nil [1 2] t "refused")
                  (nil "https://example.com/" nil "refused")))
    (rexel-test--opening sent _buf browsed (lambda (_) (error "Asked"))
      (let ((rexel-open-urls (nth 2 case)))
        (rexel--on-event rexel--conn
                         (rexel-test--perform (nth 1 case) nil (nth 0 case)))
        (should-not browsed)
        (let ((reply (rexel-test--reply sent)))
          (should (eq 'error (car reply)))
          (should (equal (nth 3 case) (alist-get 'code (cdr reply))))))))
  ;; Arguments that are no object.
  (dolist (args '([1 2] "https://example.com/" nil))
    (rexel-test--opening sent _buf browsed (lambda (_) (error "Asked"))
      (let ((rexel-open-urls t)
            (event (rexel-test--perform "https://example.com/")))
        (setf (alist-get 'args (alist-get 'payload event)) args)
        (rexel--on-event rexel--conn event)
        (should-not browsed)
        (should (rexel-test--refused-p sent))))))

(ert-deftest rexel-test-open-encodes ()
  "A URL is asked about and opened encoded, a scheme in capitals too."
  (let ((asked nil))
    (rexel-test--opening sent _buf browsed
        (lambda (prompt) (setq asked prompt) t)
      (let ((rexel-open-urls 'ask))
        (rexel--on-event
         rexel--conn
         (rexel-test--perform "HTTPS://Example.com/ä b‮gpj.exe\nopen it? "))
        (let ((url "https://example.com/%C3%A4%20b%E2%80%AEgpj.exe%0Aopen%20it?%20"))
          (should (string-search (concat " asks to open " url "; open it? ") asked))
          (should (equal (list url) (mapcar #'car browsed))))))))

(ert-deftest rexel-test-open-asks ()
  "A request is opened once confirmed, and refused when declined."
  (let ((asked nil)
        (short 'unset))
    ;; Confirmed, with a whole word.
    (rexel-test--opening sent _buf browsed
        (lambda (prompt) (setq asked prompt short use-short-answers) t)
      (let ((rexel-open-urls 'ask)
            (use-short-answers t))
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/"))
        (should (equal (concat "A program on this machine asks to open "
                               "https://example.com/; open it? ")
                       asked))
        (should-not short)
        (should browsed)
        (should (equal '(result . :null) (rexel-test--reply sent)))
        (should-not rexel--open-asking)))
    ;; Confirmed after the connection closed: opened, and not answered.
    (rexel-test--opening sent _buf browsed
        (lambda (_) (setf (rexel--conn-client-id rexel--conn) nil) t)
      (let ((rexel-open-urls 'ask))
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/"))
        (should browsed)
        (should-not sent)))
    ;; Declined, and quit.
    (dolist (answer (list #'ignore (lambda (_) (signal 'quit nil))))
      (rexel-test--opening sent _buf browsed answer
        (let ((rexel-open-urls 'ask))
          (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/"))
          (should-not browsed)
          (should (rexel-test--refused-p sent))
          (should-not rexel--open-asking))))
    ;; A prompt that cannot open.
    (rexel-test--opening sent _buf browsed (lambda (_) (error "Minibuffer in use"))
      (let ((rexel-open-urls 'ask))
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/"))
        (should-not browsed)
        (should (equal '((code . "refused") (message . "Minibuffer in use"))
                       (cdr (rexel-test--reply sent))))
        (should-not rexel--open-asking)))
    ;; Another Rex client is asked about even where programs are not.
    (dolist (host '(nil "far"))
      (setq asked nil)
      (rexel-test--opening sent _buf browsed
          (lambda (prompt) (setq asked prompt) nil)
        (let ((rexel-open-urls t))
          (setf (rexel--conn-host rexel--conn) host)
          (rexel--on-event rexel--conn
                           (rexel-test--perform "https://example.com/" "tailscale"))
          (should (string-prefix-p
                   (if host
                       "uid 501, a Rex client of the server far, asks to open "
                     "uid 501, a Rex client of this machine's server, asks to open ")
                   asked))
          (should-not browsed))))))

(ert-deftest rexel-test-open-prompt-keeps-its-start ()
  "A long URL shows without its middle, and a client's name as plain text."
  (let ((asked nil))
    (rexel-test--opening sent _buf browsed
        (lambda (prompt) (setq asked prompt) t)
      (let* ((rexel-open-urls 'ask)
             (url (concat "https://example.com/" (make-string 5000 ?a) "/end"))
             (event (rexel-test--perform url "tailscale")))
        (setf (alist-get 'display
                         (alist-get 'principal
                                    (alist-get 'requester
                                               (alist-get 'payload event))))
              (concat "Eve\n" (make-string 200 ?x)))
        (rexel--on-event rexel--conn event)
        (should (< (length asked) 600))
        (should (string-prefix-p (concat "Eve?" (make-string 56 ?x)
                                         ", a Rex client of this machine's server,"
                                         " asks to open https://example.com/aaa")
                                 asked))
        (should (string-search "aaa...(4624 more characters)...aaa" asked))
        (should (string-suffix-p "a/end; open it? " asked))
        (should (equal (list url) (mapcar #'car browsed)))))))

(ert-deftest rexel-test-open-one-prompt ()
  "A request that arrives while one is asked about is refused."
  (rexel-test--opening sent _buf browsed (lambda (_) t)
    (let ((rexel-open-urls 'ask)
          (prompts nil))
      (cl-letf (((symbol-function 'rexel--prompt-later)
                 (lambda (function) (push function prompts))))
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/1"))
        (should-not sent)
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/2"))
        (should (= 1 (length prompts)))
        (should (rexel-test--refused-p sent))
        (setq sent nil)
        (funcall (car prompts))
        (should (equal '("https://example.com/1") (mapcar #'car browsed)))
        (should (equal '(result . :null) (rexel-test--reply sent)))
        (should-not rexel--open-asking)))))

(ert-deftest rexel-test-open-failure ()
  "An error and a quit while opening reach the caller, the error's text not."
  (rexel-test--opening sent _buf _browsed (lambda (_) (error "Asked"))
    (let ((rexel-open-urls t)
          (messages nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (&rest _) (error "No browser")))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/")))
      (should (equal '((code . "internal") (message . "Emacs could not open it"))
                     (cdr (rexel-test--reply sent))))
      (should (equal '("rexel: cannot open https://example.com/: No browser")
                     messages))
      (setq sent nil)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (&rest _) (signal 'quit nil))))
        (rexel--on-event rexel--conn (rexel-test--perform "https://example.com/")))
      (should (rexel-test--refused-p sent)))))

(ert-deftest rexel-test-open-file ()
  "A file is visited by its path, under a TRAMP prefix, or as a downloaded copy."
  (let ((url "file:///tmp/a%20b/%C3%A4%23%3F.txt")
        (path "/tmp/a b/ä#?.txt"))
    (rexel-test--opening sent buf _browsed (lambda (_) (error "Asked"))
      (let ((rexel-open-urls t)
            (rexel-tramp-hosts '(("box" . "/ssh:box:")))
            (conn rexel--conn)
            (visited nil)
            (downloads nil))
        (cl-letf (((symbol-function 'find-file-noselect)
                   (lambda (file &rest _) (push file visited) (current-buffer)))
                  ((symbol-function 'file-regular-p)
                   (lambda (file) (not (string-suffix-p "/fifo" file))))
                  ((symbol-function 'pop-to-buffer) #'ignore)
                  ((symbol-function 'rexel--download)
                   (lambda (path file callback)
                     (push (list path file (current-buffer) callback) downloads))))
          ;; This machine's server.
          (rexel--on-event conn (rexel-test--perform url))
          (should (equal (list path) visited))
          (should (equal '(result . :null) (rexel-test--reply sent)))
          ;; There a path of another machine is no file, however it is
          ;; spelled, nor is a pipe, nor a name that does not show as it is.
          (dolist (other '("file:///ssh:elsewhere:/etc/hosts"
                           "file:///tmp/%2e%2e/ssh:elsewhere:/etc/hosts"
                           "file:///tmp/../ssh:elsewhere:/etc/hosts"
                           "file:///tmp/fifo"
                           "file:///tmp/a%0Ab"
                           "file:///tmp/a%00"
                           "file:///tmp/%E2%80%AEgpj.exe"))
            (setq visited nil sent nil)
            (rexel--on-event conn (rexel-test--perform other))
            (should-not visited)
            (should (rexel-test--refused-p sent)))
          ;; A server with a TRAMP prefix, also from a block rexel does not show.
          (setf (rexel--conn-host conn) "box")
          (rexel--on-event conn (rexel-test--perform url nil nil "block:other"))
          (should (equal (list (concat "/ssh:box:" path)) visited))
          (should-not downloads)
          ;; There every path is one of the server's machine.
          (setq visited nil)
          (rexel--on-event conn (rexel-test--perform
                                 "file:///tmp/%2e%2e/ssh:elsewhere:/etc/hosts"))
          (should (equal '("/ssh:box:/ssh:elsewhere:/etc/hosts") visited))
          (setq sent nil visited nil)
          (rexel--on-event conn (rexel-test--perform "file:///tmp/fifo"))
          (should-not visited)
          (should (rexel-test--refused-p sent))
          ;; Another server: a copy through the block.
          (setf (rexel--conn-host conn) "far")
          (setq visited nil)
          (rexel--on-event conn (rexel-test--perform url))
          (pcase-let ((`(,from ,to ,buffer ,callback) (car downloads)))
            (unwind-protect
                (progn
                  (should (equal path from))
                  (should (equal "ä#?.txt" (file-name-nondirectory to)))
                  (should (file-in-directory-p to temporary-file-directory))
                  (should (eq buf buffer))
                  (should-not visited)
                  (funcall callback to)
                  (should (equal (list to) visited)))
              (delete-directory (file-name-directory to))))
          ;; A copy stays in its directory whatever the file is called.
          (dolist (name '("~" "~root"))
            (setq downloads nil)
            (rexel--on-event conn (rexel-test--perform (concat "file:///srv/" name)))
            (let ((to (nth 1 (car downloads))))
              (unwind-protect
                  (progn
                    (should (equal name (file-name-nondirectory to)))
                    (should (file-in-directory-p to temporary-file-directory))
                    (should (equal to (expand-file-name to))))
                (delete-directory (file-name-directory to)))))
          ;; No file to name the copy after, and no block to fetch it through.
          (dolist (request (list (rexel-test--perform "file:///tmp/")
                                 (rexel-test--perform "file:///tmp/..")
                                 (rexel-test--perform url nil nil "block:other")))
            (setq sent nil downloads nil)
            (rexel--on-event conn request)
            (should-not downloads)
            (should (rexel-test--refused-p sent))))))))

(ert-deftest rexel-test-open-file-asks-by-name ()
  "The question names the file that is visited, not its URL."
  (dolist (case '((nil nil "/tmp/a b/ä.txt")
                  ("box" "/ssh:box:" "/ssh:box:/tmp/a b/ä.txt")
                  ("far" nil "a copy of /tmp/a b/ä.txt")))
    (let ((asked nil))
      (rexel-test--opening sent _buf _browsed
          (lambda (prompt) (setq asked prompt) nil)
        (let ((rexel-open-urls 'ask)
              (rexel-tramp-hosts (and (nth 1 case)
                                      (list (cons (nth 0 case) (nth 1 case))))))
          (setf (rexel--conn-host rexel--conn) (nth 0 case))
          (rexel--on-event
           rexel--conn
           (rexel-test--perform "file:///tmp/x/%2e%2e/a%20b/%C3%A4.txt"))
          (should (string-suffix-p (format " asks to open %s; open it? " (nth 2 case))
                                   asked))
          (should (rexel-test--refused-p sent)))))))

;;; Client actions

(defun rexel-test--welcome-message (&optional limit)
  "Return a control welcome, with LIMIT as the largest message taken."
  (json-serialize
   `((type . "welcome") (protocol . "rex.control.v1")
     (api_revision . ,rexel--api-revision)
     (limits . ((max_message_bytes . ,(or limit 1048576))))
     (client . ((id . "client:1") (reconnect_token . "tok"))))))

(defun rexel-test--declared (request)
  "Return the names of the actions the `client.keymap' REQUEST declares."
  (mapcar (lambda (action) (alist-get 'name action))
          (alist-get 'actions (alist-get 'payload request))))

(defun rexel-test--call (action &optional args block)
  "Return the event of a call of ACTION with ARGS from BLOCK."
  `((type . "client_perform_requested")
    (payload . ((call_id . "7") (action . ,action) (args . ,args)
                (origin . "cli") (session_id . "k")
                (block_id . ,(or block "block:00000k"))
                (requester . ((client_id . "client:9")
                              (principal . ((kind . "peer")))))))))

(defmacro rexel-test--with-actions (sent buf &rest body)
  "Run BODY as `rexel-test--with-block-buffer' with SENT and BUF.
No action is defined, the fake connection is the only one, and an
action's function runs at once."
  (declare (indent 2))
  `(rexel-test--with-block-buffer ,sent ,buf
     (let ((rexel--actions nil)
           (rexel--conns (list rexel--conn)))
       (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall))
         ,@body))))

(ert-deftest rexel-test-hello-carries-label ()
  (dolist (label '("emacs" nil))
    (rexel-test--with-fake-conn sent
      (let ((rexel-client-label label))
        (rexel--send-hello rexel--conn))
      (let ((client (alist-get 'client (car sent))))
        (should (equal "rexel" (alist-get 'name client)))
        (should (equal label (alist-get 'label client)))
        (should (eq (and label t) (and (assq 'label client) t)))))))

(ert-deftest rexel-test-label-connections ()
  "A changed label goes to the connections that are welcomed."
  (rexel-test--with-fake-conn sent
    (let ((rexel--conns (list rexel--conn (rexel--make-conn))))
      (let ((rexel-client-label "studio"))
        (rexel--label-connections))
      (should (= 1 (length sent)))
      (should (equal '((label . "studio")) (alist-get 'payload (car sent))))
      (let ((rexel-client-label nil))
        (rexel--label-connections))
      (should (equal '((label . "")) (alist-get 'payload (car sent)))))))

(ert-deftest rexel-test-welcome-declares-actions ()
  "A welcome declares the action of rex open and those defined, in order."
  (rexel-test--with-fake-conn sent
    (let ((rexel--actions nil)
          (rexel--conns nil))
      (rexel-define-action "emacs.one" #'ignore :title "One"
                           :description "The first."
                           :args '((type . "object")))
      (rexel-define-action "emacs.two" #'ignore)
      (should-not sent)
      (rexel--on-control-message rexel--conn (rexel-test--welcome-message 4096))
      (should (= 4096 (rexel--conn-max-bytes rexel--conn)))
      (let* ((request (rexel-test--find "client.keymap" sent))
             (payload (alist-get 'payload request))
             (actions (alist-get 'actions payload)))
        (should (equal "none" (alist-get 'server_actions payload)))
        (should (equal '("client.url.open" "emacs.one" "emacs.two")
                       (rexel-test--declared request)))
        (should (equal '((name . "emacs.one") (kind . "client") (title . "One")
                         (description . "The first.") (args . ((type . "object"))))
                       (aref actions 1)))
        (should (equal '((name . "emacs.two") (kind . "client")) (aref actions 2)))
        ;; As a real message it is JSON.
        (should (json-serialize request))))))

(ert-deftest rexel-test-declare-one-in-flight ()
  "Actions defined while a declaration is unanswered go out after its answer."
  (rexel-test--with-fake-conn sent
    (let ((rexel--actions nil)
          (rexel--conns (list rexel--conn))
          (conn rexel--conn)
          (messages nil))
      (rexel-define-action "emacs.one" #'ignore)
      (rexel-define-action "emacs.two" #'ignore)
      (rexel-define-action "emacs.three" #'ignore)
      (should (= 1 (length sent)))
      (should (equal '("client.url.open" "emacs.one")
                     (rexel-test--declared (car sent))))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel-test--respond conn (car sent) nil
                             '((code . "bad_request") (message . "No"))))
      (should (equal '("rexel: client.keymap: No (bad_request)") messages))
      (should (= 2 (length sent)))
      (should (equal '("client.url.open" "emacs.one" "emacs.two" "emacs.three")
                     (rexel-test--declared (car sent))))
      (rexel-test--respond conn (car sent) nil)
      (should (= 2 (length sent)))
      ;; An action defined again keeps its place, and one removed is gone.
      (rexel-define-action "emacs.two" #'ignore :title "Two")
      (should (equal '("client.url.open" "emacs.one" "emacs.two" "emacs.three")
                     (rexel-test--declared (car sent))))
      (rexel-test--respond conn (car sent) nil)
      (rexel-remove-action "emacs.one")
      (should (equal '("client.url.open" "emacs.two" "emacs.three")
                     (rexel-test--declared (car sent))))
      ;; A connection that dropped declares nothing until it is welcomed.
      (cl-letf (((symbol-function 'rexel--forget-conn) #'ignore)
                ((symbol-function 'message) #'ignore))
        (rexel--on-control-close conn))
      (should-not (rexel--conn-declaring conn))
      (rexel-remove-action "emacs.two")
      (should (= 4 (length sent)))
      (rexel--on-control-message conn (rexel-test--welcome-message))
      (should (= 5 (length sent)))
      (should (equal '("client.url.open" "emacs.three")
                     (rexel-test--declared (car sent)))))))

(ert-deftest rexel-test-declaration-not-sent ()
  "A declaration that cannot be sent keeps nothing from the welcome."
  (rexel-test--with-fake-conn _sent
    (let ((conn rexel--conn)
          (rexel--actions nil)
          (rexel--conns nil)
          (ready nil)
          (messages nil))
      (push (lambda (_conn) (setq ready t)) (rexel--conn-on-ready conn))
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (&rest _) (error "Too large")))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel--on-control-message conn (rexel-test--welcome-message)))
      (should ready)
      (should (member "rexel: client.keymap: Too large" messages))
      (should-not (rexel--conn-declaring conn))
      (should (hash-table-empty-p (rexel--conn-pending conn))))))

(ert-deftest rexel-test-declare-after-reattach ()
  "After a redial the sessions are being attached before the declaration goes out."
  (rexel-test--with-fake-conn sent
    (let ((conn rexel--conn)
          (rexel--actions nil)
          (rexel--conns nil)
          (attaching nil))
      (setf (rexel--conn-sessions conn) (list (cons "k" "work"))
            (rexel--conn-delay conn) 1)
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (conn object)
                   (when (equal "client.keymap" (alist-get 'method object))
                     (setq attaching (copy-sequence (rexel--conn-attaching conn))))
                   (push object sent)))
                ((symbol-function 'message) #'ignore))
        (rexel--on-control-message conn (rexel-test--welcome-message)))
      (should (rexel-test--find "client.keymap" sent))
      (should (equal '("k") attaching)))))

(ert-deftest rexel-test-define-action-checks ()
  "An action that cannot be declared is not defined."
  (let ((rexel--actions nil)
        (rexel--conns nil))
    (should-error (rexel-define-action "client.url.open" #'ignore))
    (should-error (rexel-define-action "emacs.bad" #'ignore :args 'no-json))
    (should-not rexel--actions)))

(ert-deftest rexel-test-perform-action ()
  "A call runs the action's function, and its value is the answer."
  (rexel-test--with-actions sent buf
    (let ((conn rexel--conn)
          (seen nil)
          (value '((name . "x") (list . [1 2]))))
      (setf (rexel--conn-host conn) "studio")
      (rexel-define-action "emacs.echo"
                           (lambda (args call) (setq seen (list args call)) value))
      (setq sent nil)
      (rexel--on-event conn (rexel-test--call "emacs.echo" '((text . "hi"))))
      (should (equal '((text . "hi")) (car seen)))
      (should (equal `((host . "studio") (buffer . ,buf) (session_id . "k")
                       (block_id . "block:00000k") (origin . "cli")
                       (requester . ((client_id . "client:9")
                                     (principal . ((kind . "peer"))))))
                     (cadr seen)))
      (should (equal `(result . ,value) (rexel-test--reply sent)))
      ;; The caller gave up meanwhile.
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest _) (error "Reported"))))
        (rexel-test--respond conn (car sent) nil '((code . "not_found"))))
      ;; No value is null, and a block rexel does not show has no buffer.
      (setq value nil sent nil)
      (rexel--on-event conn (rexel-test--call "emacs.echo" nil "block:other"))
      (should-not (car seen))
      (should-not (alist-get 'buffer (cadr seen)))
      (should (equal '(result . :null) (rexel-test--reply sent))))))

(ert-deftest rexel-test-perform-action-fails ()
  "A call that cannot be answered with a value is answered with an error."
  (pcase-dolist (`(,function ,code ,text ,reported)
                 `((,(lambda (&rest _) (user-error "Not now")) "refused" "Not now" nil)
                   (,(lambda (&rest _) (signal 'quit nil)) "refused" "Quit in Emacs" nil)
                   (,(lambda (&rest _) (error "Broke")) "internal" "Broke" t)
                   ;; A value that is no JSON.
                   (,(lambda (&rest _) 'symbol) "internal" nil t)))
    (rexel-test--with-actions sent _buf
      (let ((messages nil))
        (rexel-define-action "emacs.fail" function)
        (setq sent nil)
        (cl-letf (((symbol-function 'rexel--send)
                   (lambda (_conn object)
                     (json-serialize object)
                     (push object sent)))
                  ((symbol-function 'message)
                   (lambda (format &rest args)
                     (push (apply #'format format args) messages))))
          (rexel--on-event rexel--conn (rexel-test--call "emacs.fail")))
        (let ((reply (rexel-test--reply sent)))
          (should (= 1 (length sent)))
          (should (equal code (alist-get 'code (cdr reply))))
          (when text
            (should (equal text (alist-get 'message (cdr reply))))))
        (should (eq reported (and messages t)))
        (when reported
          (should (string-prefix-p "rexel: action emacs.fail: " (car messages)))))))
  ;; An action that is not defined, as one removed since it was declared.
  (rexel-test--with-actions sent _buf
    (rexel--on-event rexel--conn (rexel-test--call "emacs.none"))
    (should (equal "not_supported"
                   (alist-get 'code (cdr (rexel-test--reply sent))))))
  ;; A connection lost while the function ran gets no answer.
  (rexel-test--with-actions sent _buf
    (let ((conn rexel--conn))
      (rexel-define-action "emacs.slow"
                           (lambda (&rest _) (setf (rexel--conn-client-id conn) nil)))
      (setq sent nil)
      (rexel--on-event conn (rexel-test--call "emacs.slow"))
      (should-not sent))))

(ert-deftest rexel-test-send-checks-size ()
  "A message over the server's limit is not sent."
  (let ((conn (rexel--make-conn
               :max-bytes 64
               :ws (websocket-inner-create :conn nil :url "u"
                                           :ready-state 'open)))
        (written nil))
    (cl-letf (((symbol-function 'rexel--watched-write)
               (lambda (_process _on-stall _function size) (push size written))))
      (rexel--send conn '((type . "request") (id . "1")))
      (should (equal '(27) written))
      (should (string-match-p
               "over the Rex server limit of 64"
               (cadr (should-error
                      (rexel--send conn `((data . ,(make-string 64 ?x))))))))
      ;; Counted in bytes.
      (should-error (rexel--send conn `((data . ,(make-string 30 ?ä)))))
      (should (= 1 (length written)))
      ;; Before the welcome the limit is not known.
      (setf (rexel--conn-max-bytes conn) nil)
      (rexel--send conn `((data . ,(make-string 64 ?x))))
      (should (= 2 (length written))))))

(ert-deftest rexel-test-request-send-fails ()
  "A request that cannot be sent signals and waits for no answer."
  (rexel-test--with-fake-conn _sent
    (cl-letf (((symbol-function 'rexel--send)
               (lambda (&rest _) (error "Too large"))))
      (should-error (rexel--request rexel--conn "session.list" nil #'ignore)))
    (should (hash-table-empty-p (rexel--conn-pending rexel--conn)))))

(ert-deftest rexel-test-perform-action-too-large ()
  "An answer the server would not take is answered with an error."
  (rexel-test--with-actions sent _buf
    (rexel-define-action "emacs.big" (lambda (&rest _) (make-string 100 ?x)))
    (setq sent nil)
    (cl-letf (((symbol-function 'rexel--send)
               (lambda (_conn object)
                 (when (> (string-bytes (json-serialize object)) 150)
                   (error "Too large"))
                 (push object sent)))
              ((symbol-function 'message) #'ignore))
      (rexel--on-event rexel--conn (rexel-test--call "emacs.big")))
    (should (= 1 (length sent)))
    (should (equal '((code . "internal") (message . "Too large"))
                   (cdr (rexel-test--reply sent))))))

;;; Requests

(ert-deftest rexel-test-request ()
  "A request goes to the server of a buffer or a label, and is answered once."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (other (rexel--make-conn :host "studio" :client-id t))
           (rexel--conns (list other conn))
           (answers nil)
           (callback (lambda (result err) (push (list result err) answers))))
      (dolist (target (list buf nil))
        (setq sent nil answers nil)
        (rexel-request target "server.status" nil callback)
        (should (equal "server.status" (alist-get 'method (car sent))))
        (should-not (assq 'payload (car sent)))
        (should (= 1 (length (rexel--conn-waiting conn))))
        (rexel-test--respond conn (car sent) '((sessions . 2)))
        (should (equal '((((sessions . 2)) nil)) answers))
        (should-not (rexel--conn-waiting conn)))
      ;; A session the connection is attached to needs nothing more.
      (rexel-request buf "session.zoom_block" '((session_id . "k")) callback)
      (should (equal "session.zoom_block" (alist-get 'method (car sent))))
      (should (equal '((session_id . "k")) (alist-get 'payload (car sent))))
      ;; Without a callback an error is shown.
      (let ((messages nil))
        (rexel-request "studio" "session.list")
        (should (= 1 (length (rexel--conn-waiting other))))
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args)
                     (push (apply #'format format args) messages))))
          (rexel-test--respond other (car sent) nil
                               '((code . "internal") (message . "Broken")))
          (rexel-request "studio" "session.list")
          (rexel-test--respond other (car sent) '((sessions . []))))
        (should (equal '("rexel: session.list: Broken (internal)") messages))))))

(ert-deftest rexel-test-request-not-sent ()
  "A request that is not sent is answered at once."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (answers nil)
           (callback (lambda (result err)
                       (should-not result)
                       (push (alist-get 'code err) answers))))
      ;; A method rexel calls itself.
      (rexel-request buf "session.detach" '((session_id . "k")) callback)
      (should (equal '("bad_request") answers))
      ;; No connection to that server, or none that is welcomed.
      (rexel-request "nowhere" "session.list" nil callback)
      (with-temp-buffer
        (setq rexel--conn nil)
        (rexel-request (current-buffer) "session.list" nil callback))
      (setf (rexel--conn-client-id conn) nil)
      (rexel-request buf "session.list" nil callback)
      (should (equal '("closed" "closed" "closed" "bad_request") answers))
      (should-not sent)
      (should-not (rexel--conn-waiting conn))
      ;; A message that cannot be sent.
      (setf (rexel--conn-client-id conn) t)
      (cl-letf (((symbol-function 'rexel--send)
                 (lambda (&rest _) (error "Too large"))))
        (rexel-request buf "session.list" nil
                       (lambda (_result err) (push err answers))))
      (should (equal '((code . "bad_request") (message . "Too large"))
                     (car answers)))
      (should-not (rexel--conn-waiting conn))
      (should (hash-table-empty-p (rexel--conn-pending conn)))
      ;; The answer to a request of the server is the caller's to send.
      (rexel-request buf "client.reply" '((call_id . "7") (result . :null))
                     callback)
      (should (equal "client.reply" (alist-get 'method (car sent)))))))

(ert-deftest rexel-test-request-answered-once ()
  "A write that is given up closes the connection, which answers the request."
  (dolist (payload '(nil ((session_id . "other"))))
    (rexel-test--with-block-buffer _sent buf
      (let* ((conn rexel--conn)
             (rexel--conns (list conn))
             (answers nil)
             (callback (lambda (_result err)
                         (push (alist-get 'code err) answers))))
        (cl-letf (((symbol-function 'rexel--send)
                   (lambda (&rest _)
                     (rexel--on-control-close conn)
                     (error "Given up")))
                  ((symbol-function 'rexel--reconnect) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (rexel-request buf "session.view" payload callback))
        (should (equal '("closed") answers))
        (should-not (rexel--conn-waiting conn))
        (should-not (rexel--conn-scope conn))
        (should-not (rexel--conn-scope-waiting conn))
        (should (hash-table-empty-p (rexel--conn-pending conn)))))))

(ert-deftest rexel-test-request-callback-error ()
  "An error in a callback keeps no other request from its answer."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (answers nil)
           (messages nil))
      (rexel-request buf "session.view" '((session_id . "other"))
                     (lambda (&rest _) (error "Broke")))
      (rexel-request buf "session.view" '((session_id . "other"))
                     (lambda (_result err) (push (alist-get 'code err) answers)))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel-test--respond conn (car sent) nil '((code . "internal"))))
      (should (equal '("internal") answers))
      (should (equal '("rexel: Broke") messages))
      (should-not (rexel--conn-waiting conn)))))

(ert-deftest rexel-test-request-in-unattached-session ()
  "A request about a session not attached waits for a `session.attach_all'."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (answers nil)
           (callback (lambda (result err) (push (or err result) answers)))
           (payload '((session_id . "other") (label . "x"))))
      (rexel-request buf "session.set_label" payload callback)
      (rexel-request buf "session.view" '((session_id . "other")) callback)
      (should (= 1 (length sent)))
      (should (equal "session.attach_all" (alist-get 'method (car sent))))
      (should (equal '((event_scope . "session"))
                     (alist-get 'payload (car sent))))
      ;; Refused, both hear of it, and the next request asks again.
      (rexel-test--respond conn (car sent) nil '((code . "internal")))
      (should (equal '(((code . "internal")) ((code . "internal"))) answers))
      (should (= 1 (length sent)))
      (should-not (rexel--conn-waiting conn))
      (setq answers nil)
      (rexel-request buf "session.set_label" payload callback)
      (rexel-request buf "session.view" '((session_id . "other")) callback)
      (should (= 2 (rexel-test--count "session.attach_all" sent)))
      (rexel-test--respond conn (car sent) '((sessions . [])))
      (should (equal '("session.view" "session.set_label")
                     (mapcar (lambda (object) (alist-get 'method object))
                             (seq-take sent 2))))
      (should (equal payload (alist-get 'payload (cadr sent))))
      (rexel-test--respond conn (cadr sent) '((revision . 3)))
      (should (equal '(((revision . 3))) answers))
      ;; From then on the connection may name any session.
      (rexel-request buf "session.view" '((session_id . "third")) callback)
      (should (equal "session.view" (alist-get 'method (car sent))))
      (should (= 2 (rexel-test--count "session.attach_all" sent)))
      ;; A session attached again after a redial is refused until then.
      (setf (rexel--conn-scope conn) nil
            (rexel--conn-attaching conn) (list "k"))
      (rexel-request buf "session.view" '((session_id . "k")) callback)
      (should (equal "session.attach_all" (alist-get 'method (car sent)))))))

(ert-deftest rexel-test-request-answered-on-close ()
  "A connection that closes answers the requests it had not answered."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (answers nil)
           (callback (lambda (_result err) (push (alist-get 'code err) answers))))
      (rexel-request buf "session.list" nil (lambda (&rest _) (error "Broke")))
      (rexel-request buf "session.list" nil callback)
      (rexel-request buf "session.view" '((session_id . "other")) callback)
      (should (= 3 (length (rexel--conn-waiting conn))))
      (cl-letf (((symbol-function 'rexel--reconnect) #'ignore)
                ((symbol-function 'message) #'ignore))
        (rexel--on-control-close conn))
      (should (equal '("closed" "closed") answers))
      (should-not (rexel--conn-waiting conn))
      (should-not (rexel--conn-scope conn))
      (should-not (rexel--conn-scope-waiting conn))
      ;; A redialled connection asks for the sessions again.
      (setf (rexel--conn-client-id conn) t)
      (setq sent nil)
      (rexel-request buf "session.view" '((session_id . "other")) callback)
      (should (equal "session.attach_all" (alist-get 'method (car sent)))))))

(ert-deftest rexel-test-request-all-events ()
  "A request for the events lists the sessions and only widens their scope."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (answers nil)
           (ask (lambda (scope)
                  (rexel-request
                   buf "session.attach_all" `((event_scope . ,scope))
                   (lambda (result err) (push (list scope result err) answers)))))
           (scopes (lambda ()
                     (nreverse
                      (cl-loop for object in sent
                               when (equal "session.attach_all"
                                           (alist-get 'method object))
                               collect (alist-get 'event_scope
                                                  (alist-get 'payload object)))))))
      (funcall ask "some")
      (should (equal "bad_request" (alist-get 'code (nth 2 (pop answers)))))
      (should-not sent)
      ;; A wider scope waits for the answer to the narrower one.
      (funcall ask "session")
      (funcall ask "all")
      (funcall ask "session")
      (should (equal '("session") (funcall scopes)))
      (rexel-test--respond conn (car sent) '((sessions . [])))
      (should (equal '("session" "all") (funcall scopes)))
      (should (equal "session" (rexel--conn-scope conn)))
      (should (= 2 (rexel-test--count "session.list" sent)))
      (should-not answers)
      (let ((lists (seq-take sent 2)))
        (dolist (object lists)
          (should (equal "session.list" (alist-get 'method object)))
          (rexel-test--respond conn object '((sessions . 1)))))
      (should (equal '(("session" ((sessions . 1)) nil)
                       ("session" ((sessions . 1)) nil))
                     answers))
      (rexel-test--respond conn (nth 2 sent) '((sessions . [])))
      (should (equal "all" (rexel--conn-scope conn)))
      (rexel-test--respond conn (car sent) '((sessions . 2)))
      (should (equal '("all" ((sessions . 2)) nil) (car answers)))
      ;; Nothing narrows it again.
      (setq answers nil)
      (funcall ask "session")
      (rexel-request buf "session.view" '((session_id . "other")) #'ignore)
      (should (equal '("session" "all") (funcall scopes)))
      ;; A close does, and answers what is waiting.
      (setf (rexel--conn-scope conn) nil)
      (funcall ask "session")
      (funcall ask "all")
      (cl-letf (((symbol-function 'rexel--reconnect) #'ignore)
                ((symbol-function 'message) #'ignore))
        (rexel--on-control-close conn))
      (should (equal '("closed" "closed" "closed")
                     (mapcar (lambda (answer) (alist-get 'code (nth 2 answer)))
                             answers)))
      (should-not (rexel--conn-scope-waiting conn))
      ;; An error is everyone's, and the next request asks again.
      (setf (rexel--conn-client-id conn) t)
      (setq sent nil answers nil)
      (funcall ask "session")
      (funcall ask "all")
      (rexel-test--respond conn (car sent) nil '((code . "internal")))
      (should (equal '("all" "session") (mapcar #'car answers)))
      (should-not (rexel--conn-scope conn))
      (funcall ask "all")
      (should (equal '("session" "all") (funcall scopes))))))

;;; Servers

(ert-deftest rexel-test-hosts-for-packages ()
  "The connected servers are those welcomed, the known ones those listed."
  (let ((rexel--conns (list (rexel--make-conn :host "studio" :client-id t)
                            (rexel--make-conn :host "away")
                            (rexel--make-conn :client-id t))))
    (should (equal '("studio" nil) (rexel-connected-hosts)))
    (cl-letf (((symbol-function 'rexel--hosts)
               (lambda () '((nil "/tmp/rex.sock") ("away" "https://away")))))
      (should (equal '(nil "away") (rexel-known-hosts))))))

(ert-deftest rexel-test-host-conn ()
  "A label finds the ready one of its connections."
  (let* ((lost (rexel--make-conn :host "studio"))
         (ready (rexel--make-conn :host "studio" :client-id t))
         (rexel--conns (list lost ready)))
    (should (eq ready (rexel--host-conn "studio")))
    (setf (rexel--conn-client-id ready) nil)
    (should (eq lost (rexel--host-conn "studio")))
    (should-not (rexel--host-conn nil))))

(ert-deftest rexel-test-connect-host ()
  "A server is connected to by its label, and CALLBACK runs once it is."
  (rexel-test--with-fake-conn _sent
    (let* ((conn rexel--conn)
           (rexel--conns nil)
           (rexel--actions nil)
           (hosts '((nil "/tmp/rex.sock") ("studio" "https://studio")))
           (listed 0)
           (messages nil)
           (dialled nil)
           (called 0)
           (callback (lambda () (cl-incf called))))
      (cl-letf (((symbol-function 'rexel--hosts)
                 (lambda () (cl-incf listed) hosts))
                ((symbol-function 'rexel--dial) (lambda (c) (push c dialled)))
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (should-not (rexel-connect "studio" callback))
        (should (equal '("https://studio") (rexel--conn-endpoints (car dialled))))
        (should (equal "studio" (rexel--conn-host (car dialled))))
        (should (= 0 called))
        ;; A second call waits for the same connection, also for one the
        ;; list has no more, and an error keeps nothing from the others.
        (setq conn (car dialled) hosts nil)
        (setf (rexel--conn-forwarding conn) "ssh://studio")
        (rexel-connect "studio" (lambda () (error "Broke")))
        (rexel-connect "studio" callback)
        (should (= 1 (length dialled)))
        (should (= 1 listed))
        (rexel--on-control-message conn (rexel-test--welcome-message))
        (should (= 2 called))
        (should (member "rexel: Broke" messages))
        ;; Connected, CALLBACK runs at once.
        (cl-letf (((symbol-function 'websocket-openp) #'always))
          (rexel-connect "studio" callback)
          (rexel-connect "studio"))
        (should (= 3 called))
        (should-error (rexel-connect "nowhere") :type 'user-error)
        (should (= 1 (length dialled)))))))

(ert-deftest rexel-test-connect-host-unreachable ()
  "A server that cannot be dialled is told as closed, once the call returned."
  (let* ((rexel--conns nil)
         (states nil)
         (timers nil)
         (rexel-connection-functions
          (list (lambda (host state) (push (list host state) states))))
         (messages nil))
    (cl-letf (((symbol-function 'rexel--hosts)
               (lambda () '(("gone" "/nowhere/rex.sock") ("refused" "http://refused"))))
              ((symbol-function 'rexel--ws-open)
               (lambda (&rest _) (error "Cannot connect")))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat function &rest args)
                 (push (lambda () (apply function args)) timers)))
              ((symbol-function 'message)
               (lambda (&rest args) (push (apply #'format args) messages))))
      (pcase-dolist (`(,host ,message)
                     '(("gone" "rexel: Rex server socket /nowhere/rex.sock does not exist")
                       ("refused" "rexel: Cannot connect")
                       (nil "rexel: No Rex server runs on this machine")))
        (setq states nil timers nil messages nil)
        (should-not (rexel-connect host (lambda () (push 'called states))))
        (should-not states)
        (should (member message messages))
        (mapc #'funcall timers)
        (should (equal (list (list host 'closed)) states))
        (should-not rexel--conns)))))

(ert-deftest rexel-test-disconnect ()
  "Disconnecting leaves the sessions running and forgets the connection."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (ws (rexel-test--ws))
           (process (websocket-conn ws))
           (other (rexel--make-conn :host "studio" :client-id t))
           (rexel--conns (list other conn))
           (rexel--exit-timeout 2)
           (log nil)
           (answers nil)
           (rexel-connection-functions
            (list (lambda (host state) (push (list host state) log)))))
      (setf (rexel--conn-ws conn) ws
            (websocket-on-close ws) (lambda (_ws) (push 'on-close log))
            (websocket-on-message ws) (lambda (_ws _frame) (push 'message log)))
      (rexel-request nil "session.list" nil
                     (lambda (_result err) (push (alist-get 'code err) answers)))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (_process string)
                   (push (list string (buffer-live-p buf)) log)))
                ;; The server sends something more before it closes.
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (push 'wait log)
                   (funcall (websocket-on-message ws) ws nil)
                   (delete-process process)))
                ((symbol-function 'message) #'ignore))
        (should-not (rexel-disconnect nil))
        (should (equal `((,(unibyte-string #x88 #x82 0 0 0 0 3 233) nil)
                         wait (nil closed))
                       (reverse log)))
        (should (equal (list other) rexel--conns))
        (should (equal '("closed") answers))
        ;; The programs run on.
        (dolist (method '("session.destroy" "block.close"))
          (should-not (rexel-test--find method sent)))
        ;; Without a connection nothing happens.
        (setq log nil)
        (rexel-disconnect nil)
        (should-not log)))))

(ert-deftest rexel-test-disconnect-without-answer ()
  "A connection the server does not close, or that is not open, is given up."
  (dolist (state '(open connecting lost))
    (rexel-test--with-fake-conn _sent
      (let* ((conn rexel--conn)
             (ws (rexel-test--ws (if (eq state 'lost) 'open state)))
             (rexel--conns (list conn))
             (rexel--exit-timeout 0.05)
             (log nil)
             (messages nil)
             (rexel-connection-functions
              (list (lambda (_host state) (push state log)))))
        (setf (rexel--conn-ws conn) ws
              (websocket-on-close ws) (lambda (_ws) (rexel--on-dial-close conn))
              (rexel--conn-client-id conn) (eq state 'open)
              (rexel--conn-untried conn) '("http://next")
              (rexel--conn-on-ready conn) (list (lambda (_conn) (push 'ready log)))
              (rexel--conn-sessions conn) (list (cons "s" "work")))
        (set-process-sentinel (websocket-conn ws)
                              (websocket-sentinel "u" nil nil nil nil nil nil))
        (cl-letf (((symbol-function 'process-send-string) #'ignore)
                  ((symbol-function 'rexel--dial)
                   (lambda (&rest _) (push 'dial log)))
                  ((symbol-function 'message)
                   (lambda (&rest args)
                     (push (apply #'format args) messages))))
          (when (eq state 'lost)
            (setf (rexel--conn-untried conn) nil)
            (delete-process (websocket-conn ws))
            (should (equal '(lost) log))
            (setq log nil))
          (let ((timer (rexel--conn-timer conn)))
            (rexel-disconnect nil)
            (should-not (memq timer timer-list))))
        (should-not (process-live-p (websocket-conn ws)))
        (should-not rexel--conns)
        (should (equal '(closed) log))
        (should (equal "rexel: control connection to none closed"
                       (car messages)))))))

(ert-deftest rexel-test-disconnect-destroys-held-sessions ()
  "A session kept only for `rexel-undo-close' is destroyed, as when Emacs exits."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (rexel--exit-timeout 0.05))
      (setf (rexel--conn-ws conn) (rexel-test--ws 'closed))
      (kill-buffer buf)
      (rexel-test--respond conn (car sent) '((revision . 2)))
      (cl-letf (((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (rexel-test--respond conn (car sent) '((blocks . [])))))
                ((symbol-function 'message) #'ignore))
        (rexel-disconnect nil))
      (should (equal '((session_id . "k"))
                     (alist-get 'payload (rexel-test--find "session.destroy" sent))))
      (should-not rexel--conns))))

;;; Connection changes

(ert-deftest rexel-test-connection-functions ()
  "A connection tells when it opens, drops and is given up, each once."
  (rexel-test--with-fake-conn _sent
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (rexel--actions nil)
           (states nil)
           (messages nil)
           (rexel-connection-functions
            (list (lambda (&rest _) (error "Broke"))
                  (lambda (host state)
                    (push (list host state
                                (and (member host (rexel-connected-hosts)) t))
                          states))))
           (take (lambda () (prog1 (nreverse states) (setq states nil)))))
      (setf (rexel--conn-host conn) "studio"
            (rexel--conn-client-id conn) nil)
      (cl-letf (((symbol-function 'rexel--dial) #'ignore)
                ((symbol-function 'rexel--reattach) #'ignore)
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        ;; Before the callbacks waiting for the connection.
        (push (lambda (_conn) (push 'callback states)) (rexel--conn-on-ready conn))
        (rexel--on-control-message conn (rexel-test--welcome-message))
        (should (equal '(("studio" connected t) callback) (funcall take)))
        (should (member "rexel: rexel-connection-functions: Broke" messages))
        ;; Dropped while attached: once, however many redials fail.
        (setf (rexel--conn-sessions conn) (list (cons "s" "work")))
        (rexel--on-control-close conn)
        (should (equal '(("studio" lost nil)) (funcall take)))
        (rexel--on-control-close conn)
        (timer-event-handler (rexel--conn-timer conn))
        (rexel--on-control-close conn)
        (should-not states)
        (rexel--on-control-message conn (rexel-test--welcome-message))
        (should (equal '(("studio" connected t)) (funcall take)))
        ;; Detached while redialling, it is given up.
        (rexel--on-control-close conn)
        (should (equal '(("studio" lost nil)) (funcall take)))
        (setf (rexel--conn-sessions conn) nil)
        (timer-event-handler (rexel--conn-timer conn))
        (should (equal '(("studio" closed nil)) (funcall take)))
        (should-not rexel--conns)
        ;; Closed by a write of the welcome that is given up, it never was
        ;; connected.
        (setq rexel--conns (list conn))
        (setf (rexel--conn-delay conn) nil)
        (cl-letf (((symbol-function 'rexel--declare-actions)
                   #'rexel--on-control-close))
          (rexel--on-control-message conn (rexel-test--welcome-message)))
        (should (equal '(("studio" closed nil)) (funcall take)))
        ;; So is one without a session, and one that never opened.
        (dolist (id '("client:1" nil))
          (setq rexel--conns (list conn))
          (setf (rexel--conn-client-id conn) id
                (rexel--conn-delay conn) nil)
          (rexel--on-control-close conn)
          (should (equal '(("studio" closed nil)) (funcall take))))))))

;;; Detaching

(ert-deftest rexel-test-detach-session ()
  "A session is detached from by its ID, also one without a block buffer."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn)))
      (push (cons "empty" "empty") (rexel--conn-sessions conn))
      ;; Nothing happens for another server or session.
      (should-not (rexel-detach-session "studio" "k"))
      (should-not (rexel-detach-session nil "other"))
      (should-not sent)
      (should-not (rexel-detach-session nil "empty"))
      (should (equal '("session.detach" ((session_id . "empty")))
                     (list (alist-get 'method (car sent))
                           (alist-get 'payload (car sent)))))
      (should (buffer-live-p buf))
      (rexel-detach-session nil "k")
      (should (equal '((session_id . "k")) (alist-get 'payload (car sent))))
      (should-not (buffer-live-p buf))
      (should-not (rexel-attached-p nil "k"))
      ;; The connection stays.
      (should (equal (list conn) rexel--conns)))))

;;; Showing a block

(ert-deftest rexel-test-show-block ()
  "A block is shown from its buffer, or once its session is attached."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list (rexel--make-conn :host "studio") conn))
           (shown nil)
           (messages nil))
      (cl-letf (((symbol-function 'rexel--ensure-block-buffer)
                 (lambda (conn _sid bid)
                   (puthash bid buf (rexel--conn-blocks conn))))
                ((symbol-function 'ghostel-ensure-module) #'ignore)
                ((symbol-function 'pop-to-buffer)
                 (lambda (buffer action) (push (list buffer action) shown) buffer))
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        ;; The value is nil, as an action has to answer with JSON.
        (should-not (rexel-show-block nil "k" "block:00000k"))
        (should (equal `((,buf ,rexel--same-window)) shown))
        (should-not sent)
        ;; In a session not attached.
        (setq shown nil)
        (should-not (rexel-show-block nil "other" "block:00000o"))
        (should-not shown)
        (should (equal "session.attach" (alist-get 'method (car sent))))
        (should (equal '((session_id . "other")) (alist-get 'payload (car sent))))
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view "block:00000o"))))
        (should (equal `((,buf ,rexel--same-window)) shown))
        (should-not messages)
        ;; With an action of the caller's, at once and after attaching.
        (let ((action '(display-buffer-use-some-window
                        (inhibit-same-window . t))))
          (setq shown nil)
          (rexel-show-block nil "k" "block:00000k" action)
          (should (equal `((,buf ,action)) shown))
          (setq shown nil)
          (rexel-show-block nil "fourth" "block:00000f" action)
          (should-not shown)
          (rexel-test--respond conn (car sent)
                               `((view . ,(rexel-test--view "block:00000f"))))
          (should (equal `((,buf ,action)) shown)))
        ;; A block the session no longer has.
        (setq shown nil)
        (rexel-show-block nil "third" "block:gone")
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view "block:00000t"))))
        (should-not shown)
        (should (equal '("rexel: the Rex block is gone") messages))
        ;; A server that is not connected, and one that is not known.
        (should-error (rexel-show-block "studio" "k" "block:00000k")
                      :type 'user-error)
        (should-error (rexel-show-block "nowhere" "k" "block:00000k")
                      :type 'user-error)))))

(ert-deftest rexel-test-attached-p ()
  "A session is attached on its server, also while that is redialled."
  (let ((rexel--conns (list (rexel--make-conn :client-id t)
                            (rexel--make-conn :host "studio"
                                              :sessions '(("a" . "work")))
                            (rexel--make-conn :host "studio" :client-id t))))
    (should (eq t (rexel-attached-p "studio" "a")))
    (should-not (rexel-attached-p "studio" "b"))
    (should-not (rexel-attached-p nil "a"))
    (should-not (rexel-attached-p "nowhere" "a"))))

(ert-deftest rexel-test-attach-session-by-id ()
  "A session is attached to unless it is, and shown as DISPLAY says."
  (rexel-test--with-fake-conn sent
    (let* ((conn rexel--conn)
           (rexel--conns (list (rexel--make-conn :host "studio") conn))
           (rexel-attach-display 'layout)
           (shown nil)
           (messages nil))
      (cl-letf (((symbol-function 'ghostel-ensure-module) #'ignore)
                ((symbol-function 'rexel--ensure-block-buffer) #'ignore)
                ((symbol-function 'rexel--show-attached)
                 (lambda (_conn sid _view display) (push (cons sid display) shown)))
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (should-not (rexel-attach-session nil "a"))
        (should-not (rexel-attached-p nil "a"))
        (should (equal "session.attach" (alist-get 'method (car sent))))
        (rexel-test--respond conn (car sent)
                             `((view . ,(rexel-test--view "block:00000a"))))
        (should (rexel-attached-p nil "a"))
        (should (equal '(("a" . layout)) shown))
        (rexel-attach-session nil "a" 'focused)
        (should (equal "session.view" (alist-get 'method (car sent))))
        (rexel-test--respond conn (car sent) (rexel-test--view "block:00000a"))
        (should (equal '("a" . focused) (car shown)))
        (should-not messages)
        ;; A session being attached again is not asked for.
        (setf (rexel--conn-attaching conn) (list "a"))
        (rexel-attach-session nil "a")
        (should (= 2 (length sent)))
        (should (= 1 (length messages)))
        (should-error (rexel-attach-session "studio" "a") :type 'user-error)))))

(ert-deftest rexel-test-attach-all ()
  "Every session not attached is attached and none shown."
  (rexel-test--with-fake-conn sent
    (let* ((conn rexel--conn)
           (messages nil)
           (list-sessions
            (lambda (&rest ids)
              (rexel-attach-all)
              (should (equal "session.list" (alist-get 'method (car sent))))
              (let ((request (car sent)))
                (setq sent nil)
                (rexel-test--respond
                 conn request
                 `((sessions . ,(vconcat (mapcar (lambda (id) `((session_id . ,id)))
                                                 ids))))))
              (should (seq-every-p (lambda (o)
                                     (equal "session.attach" (alist-get 'method o)))
                                   sent))
              (reverse sent)))
           (sid (lambda (o) (alist-get 'session_id (alist-get 'payload o)))))
      (setf (rexel--conn-sessions conn) '(("a" . "work")))
      (cl-letf (((symbol-function 'ghostel-ensure-module) #'ignore)
                ((symbol-function 'rexel--read-host) #'ignore)
                ((symbol-function 'rexel--connect)
                 (lambda (_host callback) (funcall callback conn)))
                ((symbol-function 'rexel--ensure-block-buffer)
                 (lambda (conn _sid bid)
                   (puthash bid (current-buffer) (rexel--conn-blocks conn))))
                ((symbol-function 'pop-to-buffer)
                 (lambda (&rest _) (ert-fail "showed a buffer")))
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (let ((requests (funcall list-sessions "a" "b" "c")))
          (should (equal '("b" "c") (mapcar sid requests)))
          (rexel-test--respond conn (car requests)
                               `((view . ,(rexel-test--view "block:00000b"))))
          (should-not messages)
          (rexel-test--respond conn (cadr requests)
                               `((view . ,(rexel-test--view "block:00000c")))))
        (should (equal '("rexel: attached 2 sessions") messages))
        (should (equal '("a" "b" "c")
                       (sort (mapcar #'car (rexel--conn-sessions conn)) #'string<)))
        ;; Nothing is left, with sessions and without.
        (setq messages nil)
        (should-not (funcall list-sessions "a" "b" "c"))
        (should-not (funcall list-sessions))
        (should (equal (make-list 2 "rexel: no session left to attach to")
                       messages))
        ;; The message of a session that is gone stays the last one.
        (setq messages nil)
        (let ((requests (funcall list-sessions "d" "e")))
          (rexel-test--respond conn (car requests) nil
                               '((code . "session_not_found") (message . "gone")))
          (rexel-test--respond conn (cadr requests)
                               `((view . ,(rexel-test--view "block:00000e")))))
        (should (= 1 (length messages)))
        (should (string-prefix-p "rexel: session.attach: " (car messages)))))))

(ert-deftest rexel-test-attached-connection-first ()
  "Of two connections to a server the one attached to the session is used."
  (rexel-test--with-fake-conn sent
    (let* ((attached (rexel--make-conn :client-id t :sessions '(("a" . "work"))))
           (rexel--conns (list rexel--conn attached))
           (requests (lambda (conn)
                       (hash-table-count (rexel--conn-pending conn)))))
      (cl-letf (((symbol-function 'ghostel-ensure-module) #'ignore))
        (rexel-attach-session nil "a")
        (rexel-show-block nil "a" "block:00000a")
        (should (= 2 (funcall requests attached)))
        (should (= 0 (funcall requests rexel--conn)))
        (rexel-attach-session nil "b")
        (should (= 1 (funcall requests rexel--conn)))
        ;; The other one does not take over while it is redialled.
        (setf (rexel--conn-client-id attached) nil)
        (should-error (rexel-attach-session nil "a") :type 'user-error)
        (should (= 3 (length sent)))))))

(ert-deftest rexel-test-create-session ()
  "A session is created as `rexel-new-session' does, and not attached to."
  (rexel-test--with-fake-conn sent
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (rexel-environment '("REX_CLIENT=emacs"))
           (rexel-session-label-function nil)
           (default-directory "/usr/lib/")
           (made nil)
           (messages nil)
           (callback (lambda (&rest ids) (push ids made))))
      (cl-letf (((symbol-function 'ghostel-ensure-module) #'ignore)
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (should-not (rexel-create-session nil "work" callback))
        (should (equal `((label . "work")
                         (initial_windows
                          . [((layout . ,(rexel--new-shell-layout "/usr/lib")))]))
                       (alist-get 'payload (car sent))))
        (rexel-test--respond
         conn (car sent)
         '((session_id . "new")
           (initial_windows . [((window_id . "w") (block_ids . ["block:1"]))])))
        (should (equal '(("new" "block:1")) made))
        (should-not (rexel-attached-p nil "new"))
        (should (= 1 (length sent)))
        (let ((rexel-session-label-function #'upcase))
          (rexel-create-session nil "work")
          (should (equal "WORK" (alist-get 'label (alist-get 'payload (car sent)))))
          (rexel-create-session nil)
          (should-not (assq 'label (alist-get 'payload (car sent)))))
        (rexel-test--respond conn (car sent) '((session_id . "other")))
        (should-not messages)
        ;; An error is told, and CALLBACK is not called.
        (rexel-create-session nil nil callback)
        (rexel-test--respond conn (car sent) nil
                             '((code . "internal") (message . "Broke")))
        (should (= 1 (length made)))
        (should (equal '("rexel: session.create: Broke (internal)") messages))
        (should-error (rexel-create-session "studio") :type 'user-error)))))

(ert-deftest rexel-test-create-tab ()
  "A tab is opened in a session by its ID, attached to or not."
  (rexel-test--with-block-buffer sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (default-directory "/usr/lib/")
           (made nil)
           (messages nil)
           (callback (lambda (&rest ids) (push ids made))))
      (cl-letf (((symbol-function 'ghostel-ensure-module) #'ignore)
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format args) messages))))
        (should-not (rexel-create-tab nil "k" "logs" callback))
        (should (equal `((session_id . "k")
                         (layout . ,(rexel--new-shell-layout "/usr/lib"))
                         (window_label . "logs"))
                       (alist-get 'payload (car sent))))
        (rexel-test--respond conn (car sent)
                             '((window_id . "w") (block_ids . ["block:1"])))
        (should (equal '(("k" "block:1")) made))
        ;; In a session not attached.
        (rexel-create-tab nil "other" nil callback)
        (should (equal "session.attach_all" (alist-get 'method (car sent))))
        (rexel-test--respond conn (car sent) '((sessions . [])))
        (should (equal "session.new_window" (alist-get 'method (car sent))))
        (should-not (assq 'window_label (alist-get 'payload (car sent))))
        (rexel-test--respond conn (car sent) nil
                             '((code . "session_not_found") (message . "Gone")))
        (should (= 1 (length made)))
        (should (equal '("rexel: session.new_window: Gone (session_not_found)")
                       messages))
        (should-error (rexel-create-tab "studio" "k") :type 'user-error)))))

;;; Events

(ert-deftest rexel-test-event-functions ()
  "Each event runs the functions before rexel acts on it, without its wrapper."
  (rexel-test--with-block-buffer _sent buf
    (let* ((conn rexel--conn)
           (seen nil)
           (messages nil)
           (rexel-destroy-empty-sessions nil)
           (rexel-event-functions
            (list (lambda (&rest _) (error "Broke"))
                  (lambda (type payload session host)
                    (push (list type payload session host (buffer-live-p buf))
                          seen)))))
      (setf (rexel--conn-host conn) "studio")
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        ;; An event of the server.
        (rexel--on-event conn '((type . "hosts_changed") (payload . ((n . 1)))))
        (should (equal '("hosts_changed" ((n . 1)) nil "studio" t) (car seen)))
        (should (equal '("rexel: rexel-event-functions: Broke") messages))
        ;; A block's event.
        (rexel--on-event
         conn '((type . "session_event")
                (payload . ((session_id . "k")
                            (event . ((type . "block_event")
                                      (payload . ((block_id . "block:00000k")
                                                  (name . "bell")))))))))
        (should (equal '("block_event" ((block_id . "block:00000k") (name . "bell"))
                         "k" "studio" t)
                       (car seen)))
        ;; A closed block still has its buffer, which rexel then kills.
        (rexel--on-event conn (rexel-test--block-closed "k" "block:00000k"))
        (should (equal '("block_closed" ((block_id . "block:00000k")) "k" "studio" t)
                       (car seen)))
        (should-not (buffer-live-p buf))))))

(ert-deftest rexel-test-environment ()
  "A new shell gets the variables of `rexel-environment'."
  (cl-flet ((options (cwd)
              (alist-get 'options (alist-get 'block (rexel--new-shell-layout cwd)))))
    (let ((rexel-environment nil))
      (should-not (options nil))
      (should (equal '((cwd . "/tmp")) (options "/tmp"))))
    (let ((rexel-environment '("REX_CLIENT=emacs" "A=b=c" "EMPTY=" "GONE")))
      (should (equal '((cwd . "/tmp")
                       (env . ((REX_CLIENT . "emacs") (A . "b=c") (EMPTY . "")
                               (GONE . :null))))
                     (options "/tmp")))
      (should (equal '(env) (mapcar #'car (options nil))))
      (should (json-serialize (rexel--new-shell-layout nil))))))

(provide 'rexel-test)
;;; rexel-test.el ends here
