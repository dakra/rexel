;;; rexel-port-forward-test.el --- Tests for rexel-port-forward -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of the port forwards with the server's connections stubbed, on
;; the helpers of rexel-test.el.  The local side is real: a forward
;; listens on a port of 127.0.0.1 and the tests connect to it.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rexel)
(require 'rexel-test)

(defvar rexel-test--opened nil
  "The data connections a test opened, see `rexel-test--with-forwards'.")

(defvar rexel-test--frames nil
  "The frames a test sent on data connections, see `rexel-test--with-forwards'.")

(defmacro rexel-test--with-forwards (sent buf &rest body)
  "Run BODY in BUF, a block buffer of a fake connection to the host \"studio\".
The requests collect in SENT, a (WS ON-OPEN ON-MESSAGE ON-CLOSE) per
data connection in `rexel-test--opened' and the (WS OPCODE PAYLOAD) of
each frame sent on one in `rexel-test--frames', all newest first; a close
frame's payload is its status."
  (declare (indent 2))
  `(let ((rexel--forwards nil)
         (send (symbol-function 'process-send-string))
         (rexel-test--opened nil)
         (rexel-test--frames nil))
     (rexel-test--with-block-buffer ,sent ,buf
       (setf (rexel--conn-host rexel--conn) "studio")
       (unwind-protect
           (cl-letf (((symbol-function 'rexel--ws-open)
                      (lambda (_endpoint _path _protocol &rest callbacks)
                        (let ((ws (rexel-test--ws)))
                          (push (cons ws callbacks) rexel-test--opened)
                          ws)))
                     ((symbol-function 'websocket-send)
                      (lambda (ws frame)
                        (push (list ws (websocket-frame-opcode frame)
                                    (websocket-frame-payload frame))
                              rexel-test--frames)))
                     ;; A relay writes its rexel-test--frames itself.
                     ((symbol-function 'process-send-string)
                      (lambda (process string)
                        (if-let* ((ws (process-get process :websocket)))
                            (while (not (string-empty-p string))
                              (let* ((frame (websocket-read-frame string))
                                     (close (eq (websocket-frame-opcode frame) 'close)))
                                ;; websocket.el reads no status from a
                                ;; close frame, which ends a write.
                                (push (list ws (websocket-frame-opcode frame)
                                            (if close
                                                (substring string -2)
                                              (websocket-frame-payload frame)))
                                      rexel-test--frames)
                                (setq string
                                      (if close
                                          ""
                                        (substring
                                         string (websocket-frame-length frame))))))
                          (funcall send process string)))))
             (with-current-buffer ,buf
               ,@body))
         (dolist (forward rexel--forwards)
           (ignore-errors (delete-process (rexel--forward-listener forward)))
           (dolist (relay (rexel--forward-relays forward))
             (ignore-errors (delete-process (rexel--relay-client relay)))))
         (dolist (open rexel-test--opened)
           (ignore-errors (rexel-test--ws-delete (car open))))))))

(defun rexel-test--until (pred)
  "Read process output and run timers until PRED holds; fail after 3 seconds."
  (let ((end (+ (float-time) 3)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (should (funcall pred))))

(defun rexel-test--client (port)
  "Connect to PORT of this machine and return the process.
What it receives collects under `:got', and `:closed' is set at its end."
  (make-network-process
   :name "rexel-test-client" :host "127.0.0.1" :service port :family 'ipv4
   :coding 'binary :noquery t
   :filter (lambda (process string)
             (process-put process :got (concat (process-get process :got) string)))
   :sentinel (lambda (process _change)
               (unless (process-live-p process)
                 (process-put process :closed t)))))

(defun rexel-test--tunnel (conn sent &optional bid)
  "Answer the newest `session.new_block' in SENT on CONN with the block BID."
  (rexel-test--respond conn (rexel-test--find "session.new_block" sent)
                       `((block_id . ,(or bid "block:tunnel")) (revision . 1))))

(defun rexel-test--relay-welcome (conn sent)
  "Give the newest `data.connect' in SENT on CONN a ticket and welcome its HELLO.
Return the entry of `rexel-test--opened' for the connection this opens."
  (let ((count (length rexel-test--opened)))
    (rexel-test--respond
     conn (rexel-test--find "data.connect" sent)
     `((ticket . ,(base64url-encode-string (make-string 16 7) t))
       (expires_in_ms . 60000)))
    (should (= (1+ count) (length rexel-test--opened)))
    (pcase-let ((`(,ws ,on-open ,on-message ,_) (car rexel-test--opened)))
      (funcall on-open ws)
      (funcall on-message ws
               (make-websocket-frame
                :opcode 'binary :completep t
                :payload (concat (unibyte-string #x81) (make-string 31 0)))))
    (car rexel-test--opened)))

(defun rexel-test--relay-message (open payload)
  "Hand PAYLOAD to the data connection OPEN as a message of its stream."
  (pcase-let ((`(,ws ,_ ,on-message ,_) open))
    (funcall on-message ws (make-websocket-frame :opcode 'binary :completep t
                                                 :payload payload))))

(defun rexel-test--sent-on (ws)
  "Return the (OPCODE PAYLOAD) of the frames sent on WS, oldest first."
  (let (sent)
    (pcase-dolist (`(,to ,opcode ,payload) rexel-test--frames)
      (when (eq to ws)
        (push (list opcode payload) sent)))
    sent))

(defun rexel-test--closed-block (sent)
  "Return the ID of the block the newest `block.close' in SENT closes."
  (alist-get 'block_id (alist-get 'payload (rexel-test--find "block.close" sent))))

(defun rexel-test--ports (&rest ports)
  "Return a complete `ports' reply listing PORTS, each (PORT ADDRESS SCRIPT)."
  `((status . "ok")
    (ports . ,(vconcat
               (mapcar (pcase-lambda (`(,port ,address ,_))
                         `((port . ,port) (address . ,(or address "127.0.0.1"))
                           (protocol . "tcp") (pid . ,port)))
                       ports)))
    (processes . ,(vconcat
                   (mapcar (pcase-lambda (`(,port ,_ ,script))
                             `((pid . ,port) (name . "node")
                               (script . ,(concat "/srv/bin/" (or script "vite")))))
                           ports)))))

(defun rexel-test--free-port ()
  "Return a port of this machine that nothing listens on."
  (let* ((server (make-network-process :name "rexel-test-port" :server t
                                       :host "127.0.0.1" :service t :family 'ipv4
                                       :noquery t))
         (port (process-contact server :service)))
    (delete-process server)
    port))


;;; Ports

(ert-deftest rexel-test-ports-parse ()
  "A port is listed once, under the host its server reaches it at."
  (let ((result '((status . "ok")
                  (ports . [((port . 5173) (address . "::1") (protocol . "tcp") (pid . 7))
                            ((port . 5173) (address . "127.0.0.1") (protocol . "tcp") (pid . 7))
                            ((port . 3000) (address . "::") (protocol . "tcp") (pid . 8))
                            ((port . 8000) (address . "10.0.0.5") (protocol . "tcp"))
                            ((port . 53) (address . "0.0.0.0") (protocol . "udp") (pid . 8))])
                  (processes . [((pid . 7) (name . "node") (argv0 . "node")
                                 (script . "/app/node_modules/.bin/vite"))
                                ((pid . 8) (name . "ruby") (argv0 . "/usr/bin/ruby"))]))))
    (should (equal '((3000 "localhost" "ruby") (5173 "localhost" "vite")
                     (8000 "10.0.0.5" nil))
                   (rexel--ports-parse result)))
    (should (rexel--ports-complete-p result))
    (should-not (rexel--ports-complete-p '((status . "partial") (ports . []))))
    (should-not (rexel--ports-complete-p '((status . "ok") (truncated . t))))))

(ert-deftest rexel-test-ports-note-names-the-new-ones ()
  "Nothing is new in a block's first list, and a partial list forgets no port."
  (with-temp-buffer
    (should-not (rexel--ports-note (rexel-test--ports '(5173))))
    (should (equal '((3000 "localhost" "vite"))
                   (rexel--ports-note (rexel-test--ports '(3000) '(5173)))))
    (should-not (rexel--ports-note '((status . "partial") (ports . []))))
    (should (equal '(3000 5173) (mapcar #'car rexel--ports)))
    (should-not (rexel--ports-note (rexel-test--ports '(3000))))
    (should (equal '(3000) (mapcar #'car rexel--ports)))))

(ert-deftest rexel-test-forward-parse-target ()
  (pcase-dolist (`(,string . ,target)
                 '(("5173" "localhost" 5173 nil)
                   ("db:5432" "db" 5432 nil)
                   ("[::1]:80" "localhost" 80 nil)
                   ("[2001:db8::1]:5432" "2001:db8::1" 5432 nil)
                   ("http://127.0.0.1:3000/app" "localhost" 3000 nil)
                   ("https://db.internal/x" "db.internal" 443 nil)
                   ;; A socket.
                   ("/run/app.sock" nil "/run/app.sock" nil)
                   ("~/app.sock" nil "~/app.sock" nil)
                   ;; Where to listen.
                   ("8080:3000" "localhost" 3000 8080)
                   ("8080:db:5432" "db" 5432 8080)
                   ("8080:[::1]:80" "localhost" 80 8080)
                   ("8080:[2001:db8::1]:5432" "2001:db8::1" 5432 8080)
                   ("8080:/run/app.sock" nil "/run/app.sock" 8080)
                   ("/tmp/d.sock:/var/run/docker.sock"
                    nil "/var/run/docker.sock" "/tmp/d.sock")
                   ("~/app.sock:3000" "localhost" 3000 "~/app.sock")
                   ("/tmp/pg.sock:db:5432" "db" 5432 "/tmp/pg.sock")
                   ("8080:http://127.0.0.1:3000/app" "localhost" 3000 8080)
                   ("/tmp/w.sock:https://db.internal/x"
                    "db.internal" 443 "/tmp/w.sock")))
    (should (equal target (rexel--forward-parse-target string))))
  (dolist (bad '("" "vite" "db:" "0" "70000" "db:99999" "0:3000" "70000:3000"
                 "/a:/b:/c" "8080:" ":3000" "localhost:3000/app"
                 ;; An address without its brackets.
                 "::1:80" "fe80::1:80" "2001:db8::1:5432" "8080:9090:db:1"))
    (should-not (rexel--forward-parse-target bad))))

(ert-deftest rexel-test-forward-socket ()
  "A socket's path is absolute or from ~/, which is this user's only here."
  (should (equal "/run/app.sock" (rexel--forward-socket "/run/app.sock" nil)))
  (should (equal "~/app.sock" (rexel--forward-socket "~/app.sock" nil)))
  (should (equal (expand-file-name "~/app.sock")
                 (rexel--forward-socket "~/app.sock" t)))
  (let ((home (expand-file-name "~/app.sock"))
        (default-directory "/ssh:elsewhere:/tmp/"))
    (should (equal home (rexel--forward-socket "~/app.sock" t)))
    (should (equal "/run/app.sock" (rexel--forward-socket "/run/app.sock" t))))
  (should (equal 8080 (rexel--forward-socket 8080 t)))
  (should-not (rexel--forward-socket nil nil))
  (dolist (local '(nil t))
    (should-error (rexel--forward-socket "run/app.sock" local) :type 'user-error)
    (should-error (rexel--forward-socket "./app.sock" local) :type 'user-error))
  (dolist (remote '("/ssh:elsewhere:/tmp/app.sock" "/tmp/../ssh:elsewhere:/app.sock"))
    (should-error (rexel--forward-socket remote t) :type 'user-error)))


;;; Forwards

(ert-deftest rexel-test-forward-open-makes-a-tunnel-block ()
  "A forward listens at once and asks for a detached dial tunnel."
  (rexel-test--with-forwards sent buf
    (let* ((port (rexel-test--free-port))
           (forward (rexel--forward-open "localhost" port))
           (payload (alist-get 'payload (car sent))))
      (should (= 1 (length sent)))
      (should (equal "session.new_block" (alist-get 'method (car sent))))
      (should (equal "k" (alist-get 'session_id payload)))
      (should (equal "com.superlogical.tunnel.dial" (alist-get 'flavor payload)))
      (should (equal `((host . "localhost") (port . ,port)
                       (client_address . ,(format "127.0.0.1:%d" port)))
                     (alist-get 'options payload)))
      (should (equal (format "rexel %d:localhost:%d" port port)
                     (alist-get 'label payload)))
      (should (= port (rexel--forward-listen-port forward)))
      (should (process-live-p (rexel--forward-listener forward)))
      (should-not (rexel--forward-block forward))
      ;; The target has one forward.
      (should (eq forward (rexel--forward-open "localhost" port)))
      (should (= 1 (length sent)))
      (rexel-test--tunnel rexel--conn sent)
      (should (equal "block:tunnel" (rexel--forward-block forward))))))

(ert-deftest rexel-test-forward-takes-another-port-when-its-own-is-taken ()
  (rexel-test--with-forwards sent buf
    (let* ((holder (make-network-process :name "rexel-test-holder" :server t
                                         :host "127.0.0.1" :service t
                                         :family 'ipv4 :noquery t))
           (port (process-contact holder :service)))
      (unwind-protect
          (let ((forward (rexel--forward-open "localhost" port)))
            (should-not (= port (rexel--forward-listen-port forward)))
            (should (equal port (alist-get 'port (alist-get 'options
                                                             (alist-get 'payload (car sent)))))))
        (delete-process holder)))))

(defun rexel-test--holder (address family port)
  "Return a process listening on PORT of ADDRESS in FAMILY, or nil."
  (ignore-errors
    (make-network-process :name "rexel-test-holder" :server t :noquery t
                          :host address :family family :service port)))

(ert-deftest rexel-test-forward-port-held-on-127.0.0.1-is-taken ()
  (let* ((port (rexel-test--free-port))
         (holder (rexel-test--holder "127.0.0.1" 'ipv4 port)))
    (unwind-protect
        (should-not (rexel--forward-port-free-p port))
      (delete-process holder))
    (should (rexel--forward-port-free-p port))))

(ert-deftest rexel-test-forward-port-held-on-::1-is-taken ()
  "A port a program holds on ::1 alone is not free: localhost reaches it there."
  (let* ((port (rexel-test--free-port))
         (holder (rexel-test--holder "::1" 'ipv6 port)))
    (skip-unless holder)
    (unwind-protect
        (should-not (rexel--forward-port-free-p port))
      (delete-process holder))))

(ert-deftest rexel-test-forward-port-of-a-forward-is-taken-unasked ()
  "The port of a forward counts as taken without a connection to it."
  (rexel-test--with-forwards sent buf
    (let ((forward (rexel--forward-open "localhost" (rexel-test--free-port))))
      (rexel-test--tunnel rexel--conn sent)
      (should-not (rexel--forward-port-free-p (rexel--forward-listen-port forward)))
      (dotimes (_ 5) (accept-process-output nil 0.01))
      (should-not (rexel--forward-relays forward))
      (should-not (rexel-test--find "data.connect" sent)))))

(ert-deftest rexel-test-forward-refused-by-the-server-closes ()
  (rexel-test--with-forwards sent buf
    (let ((forward (rexel--forward-open "localhost" (rexel-test--free-port))))
      (rexel-test--respond rexel--conn (car sent) nil
                           '((code . "conflict") (message . "not attached")))
      (should-not rexel--forwards)
      (should-not (process-live-p (rexel--forward-listener forward)))
      (should-not (rexel-test--find "block.close" sent)))))

(ert-deftest rexel-test-forward-close-closes-its-block ()
  (rexel-test--with-forwards sent buf
    (let ((forward (rexel--forward-open "localhost" (rexel-test--free-port)))
          done)
      (rexel-test--tunnel rexel--conn sent)
      (rexel--forward-close forward (lambda () (setq done t)))
      (should-not rexel--forwards)
      (should-not (process-live-p (rexel--forward-listener forward)))
      (should (equal '((session_id . "k") (block_id . "block:tunnel"))
                     (alist-get 'payload (rexel-test--find "block.close" sent))))
      (should-not done)
      (rexel-test--respond rexel--conn (rexel-test--find "block.close" sent)
                           '((block_id . "block:tunnel")))
      (should done))))

(ert-deftest rexel-test-forward-closed-before-its-block-closes-it-later ()
  "A forward closed while its block is being made closes the block it gets."
  (rexel-test--with-forwards sent buf
    (let ((forward (rexel--forward-open "localhost" (rexel-test--free-port)))
          done)
      (rexel--forward-close forward (lambda () (setq done t)))
      (should-not (rexel-test--find "block.close" sent))
      (should-not done)
      (rexel-test--tunnel rexel--conn sent)
      (should (equal "block:tunnel"
                     (rexel-test--closed-block sent)))
      (should-not done)
      (rexel-test--respond rexel--conn (rexel-test--find "block.close" sent)
                           '((block_id . "block:tunnel")))
      (should done))))

(ert-deftest rexel-test-forward-keeps-the-block-of-its-latest-request ()
  "A block that arrives after a later request for one is closed."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (first (car sent)))
      ;; A redial asks again while the first answer is on its way.
      (rexel--forwards-resume conn "k")
      (should (= 2 (rexel-test--count "session.new_block" sent)))
      (rexel-test--respond conn first '((block_id . "block:first")))
      (should-not (rexel--forward-block forward))
      (should (equal "block:first"
                     (rexel-test--closed-block sent)))
      (rexel-test--tunnel conn sent "block:second")
      (should (equal "block:second" (rexel--forward-block forward)))
      (should (= 1 (rexel-test--count "block.close" sent))))))

(ert-deftest rexel-test-forward-block-closed-on-the-server-closes-forward ()
  (rexel-test--with-forwards sent buf
    (let ((forward (rexel--forward-open "localhost" (rexel-test--free-port))))
      (rexel-test--tunnel rexel--conn sent)
      (rexel--on-event rexel--conn (rexel-test--block-closed "k" "block:tunnel"))
      (should-not rexel--forwards)
      (should-not (process-live-p (rexel--forward-listener forward)))
      (should-not (rexel-test--find "block.close" sent))
      (should (buffer-live-p buf)))))

(ert-deftest rexel-test-killed-buffer-closes-its-forwards ()
  (rexel-test--with-forwards sent buf
    (rexel--forward-open "localhost" (rexel-test--free-port))
    (rexel-test--tunnel rexel--conn sent)
    (let ((rexel--keep-blocks t))
      (kill-buffer buf))
    (should-not rexel--forwards)
    (should (equal "block:tunnel"
                   (rexel-test--closed-block sent)))))

(ert-deftest rexel-test-detach-waits-for-its-forwards-to-close ()
  "The session is detached once the server closed its tunnel blocks."
  (rexel-test--with-forwards sent buf
    (let ((conn rexel--conn))
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (rexel-test--tunnel conn sent)
      (rexel-detach)
      (should-not (buffer-live-p buf))
      (should-not rexel--forwards)
      (should-not (rexel-test--find "session.detach" sent))
      (rexel-test--respond conn (rexel-test--find "block.close" sent)
                           '((block_id . "block:tunnel")))
      (should (equal '((session_id . "k"))
                     (alist-get 'payload (rexel-test--find "session.detach" sent))))))
  ;; So it is with a tunnel block still being made.
  (rexel-test--with-forwards sent buf
    (let ((conn rexel--conn))
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (rexel-detach)
      (should-not (rexel-test--find "session.detach" sent))
      (rexel-test--tunnel conn sent)
      (should-not (rexel-test--find "session.detach" sent))
      (rexel-test--respond conn (rexel-test--find "block.close" sent)
                           '((block_id . "block:tunnel")))
      (should (rexel-test--find "session.detach" sent))))
  ;; Without a forward it is detached at once.
  (rexel-test--with-forwards sent buf
    (rexel-detach)
    (should (equal "session.detach" (alist-get 'method (car sent))))))

(ert-deftest rexel-test-forwards-leave-closes-blocks-and-returns ()
  (rexel-test--with-forwards sent buf
    (let ((rexel--exit-timeout 0.05))
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (rexel-test--tunnel rexel--conn sent)
      (rexel--forwards-leave)
      (should-not rexel--forwards)
      (should (rexel-test--find "block.close" sent)))))

(ert-deftest rexel-test-disconnect-closes-forwards-first ()
  "The close frame waits until the server closed the tunnel blocks."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (rexel--conns (list conn))
           (ws (rexel-test--ws))
           (log nil))
      (setf (rexel--conn-ws conn) ws)
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (rexel-test--tunnel conn sent)
      (cl-letf (((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (if log
                       (delete-process (websocket-conn ws))
                     (push 'answer log)
                     (rexel-test--respond conn (rexel-test--find "block.close" sent)
                                          '((block_id . "block:tunnel"))))))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (push 'close-frame log)))
                ((symbol-function 'message) #'ignore))
        (rexel-disconnect (rexel--conn-host conn)))
      (should (equal '(answer close-frame) (reverse log)))
      (should-not rexel--forwards))))

(ert-deftest rexel-test-forwards-resume-takes-blocks-back ()
  "After a redial a tunnel is taken back, and made again when it is gone."
  (rexel-test--with-forwards sent buf
    (let ((conn rexel--conn)
          (forward (rexel--forward-open "localhost" (rexel-test--free-port))))
      (rexel-test--tunnel conn sent)
      (setq sent nil)
      (rexel--forwards-resume conn "k")
      (should (equal '((session_id . "k") (block_ids . ["block:tunnel"])
                       (mode . "take"))
                     (alist-get 'payload (car sent))))
      (rexel-test--respond conn (car sent) '((blocks . [])))
      (should-not (rexel-test--find "session.new_block" sent))
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (car sent) nil
                           '((code . "not_found") (message . "no such block")))
      (should-not (rexel--forward-block forward))
      ;; The server may still have the block that could not be taken.
      (should (equal "block:tunnel"
                     (rexel-test--closed-block sent)))
      (rexel-test--tunnel conn sent "block:again")
      (should (equal "block:again" (rexel--forward-block forward))))))

(ert-deftest rexel-test-forwards-move ()
  "A moved tab's forwards get their tunnel blocks in its new session.
The old block closes first, which frees a reverse forward's port."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (port (rexel-test--free-port))
           (dial (rexel--forward-open "localhost" (rexel-test--free-port)))
           (_ (rexel-test--tunnel conn sent "block:dial"))
           (reverse (rexel-test--reverse conn sent port 41234)))
      (should (equal "block:tunnel" (rexel--forward-block reverse)))
      (setq sent nil)
      (rexel--forwards-move (list dial reverse) "t")
      (dolist (forward (list dial reverse))
        (should (equal "t" (rexel--forward-session forward)))
        (should-not (rexel--forward-block forward)))
      (should (seq-set-equal-p (list dial reverse) (rexel--session-forwards conn "t")))
      (should-not (rexel-test--find "session.new_block" sent))
      (should (equal '("block:tunnel" "block:dial")
                     (mapcar (lambda (o) (alist-get 'block_id (alist-get 'payload o)))
                             (seq-filter (lambda (o) (equal "block.close"
                                                            (alist-get 'method o)))
                                         sent))))
      (dolist (close (seq-filter (lambda (o) (equal "block.close" (alist-get 'method o)))
                                 sent))
        (should (equal "k" (alist-get 'session_id (alist-get 'payload close))))
        (rexel-test--respond conn close '((revision . 2))))
      (let ((made (seq-filter (lambda (o) (equal "session.new_block" (alist-get 'method o)))
                              sent)))
        (should (= 2 (length made)))
        (dolist (o made)
          (should (equal "t" (alist-get 'session_id (alist-get 'payload o)))))
        ;; The reverse forward asks for the port it had.
        (should (equal 41234
                       (seq-some (lambda (o)
                                   (let ((payload (alist-get 'payload o)))
                                     (and (string-suffix-p ".listen" (alist-get 'flavor payload))
                                          (alist-get 'port (alist-get 'options payload)))))
                                 made)))))))

(ert-deftest rexel-test-reattach-resumes-forwards-and-closes-leftovers ()
  "A redial takes the tunnels back and looks for those left without an owner."
  (rexel-test--with-forwards sent buf
    (let ((conn rexel--conn))
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (rexel-test--tunnel conn sent)
      (setq sent nil)
      (cl-letf (((symbol-function 'rexel--apply-view) #'ignore)
                ((symbol-function 'rexel--sync-theme) #'ignore)
                ((symbol-function 'rexel--sync-size) #'ignore))
        (rexel--reattach conn)
        (rexel-test--respond conn (rexel-test--find "session.attach" sent)
                             '((view . nil))))
      (should (rexel-test--find "session.own_block" sent))
      (should (rexel-test--find "session.list_blocks" sent))
      (should (rexel-test--find "com.superlogical.terminal.ports" sent)))))

(ert-deftest rexel-test-detach-while-lost-closes-the-tunnel ()
  "A tunnel of a session detached during a drop is closed before the detach.
Attached to again meanwhile, the session is not detached from."
  (dolist (again '(nil t))
    (rexel-test--with-forwards sent buf
      (let ((conn rexel--conn))
        (rexel--forward-open "localhost" (rexel-test--free-port))
        (rexel-test--tunnel conn sent)
        (setf (rexel--conn-client-id conn) nil)
        (setq sent nil)
        (rexel-detach)
        (should-not rexel--forwards)
        (should-not sent)
        (setf (rexel--conn-client-id conn) t)
        (rexel--reattach conn)
        (rexel-test--respond conn (rexel-test--find "session.attach" sent) '((view)))
        (rexel-test--respond
         conn (rexel-test--find "session.list_blocks" sent)
         '((blocks . [((block_id . "block:tunnel") (label . "rexel 1:localhost:1")
                       (creator_name . "com.superlogical.tunnel"))])))
        (should-not (rexel-test--find "session.detach" sent))
        (when again
          (setf (rexel--conn-sessions conn) (list (cons "k" "work"))))
        (rexel-test--respond conn (rexel-test--find "block.close" sent)
                             '((block_id . "block:tunnel")))
        (should (eq again (not (rexel-test--find "session.detach" sent))))
        (should-not (rexel--conn-left conn))))))

(ert-deftest rexel-test-reattach-refused-closes-the-sessions-forwards ()
  "A session that cannot be attached again keeps no forward."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (inhibit-message t)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port))))
      (rexel-test--tunnel conn sent)
      (setq sent nil)
      (rexel--reattach conn)
      (rexel-test--respond conn (rexel-test--find "session.attach" sent) nil
                           '((code . "conflict") (message . "busy")))
      (should-not rexel--forwards)
      (should-not (process-live-p (rexel--forward-listener forward))))))

(ert-deftest rexel-test-forward-leftovers-are-closed ()
  "Tunnel blocks of rexel without an owner are closed, others left alone."
  (rexel-test--with-forwards sent buf
    (let ((conn rexel--conn)
          (tunnel "com.superlogical.tunnel"))
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (rexel-test--tunnel conn sent "block:mine")
      (rexel--forward-close-leftovers conn "k")
      (should (equal "session.list_blocks" (alist-get 'method (car sent))))
      (rexel-test--respond
       conn (car sent)
       `((blocks . [((block_id . "block:shell") (label . "rexel shell")
                     (creator_name . "com.superlogical.terminal"))
                    ((block_id . "block:left") (label . "rexel 5173:localhost:5173")
                     (creator_name . ,tunnel))
                    ((block_id . "block:owned") (label . "rexel 80:localhost:80")
                     (creator_name . ,tunnel) (owner . "client:other"))
                    ((block_id . "block:cli") (label . "fwd -L 1:localhost:1")
                     (creator_name . ,tunnel))
                    ((block_id . "block:mine") (label . "rexel 1:localhost:1")
                     (creator_name . ,tunnel))])))
      (should (equal '("block:left")
                     (delq nil
                           (mapcar (lambda (object)
                                     (and (equal "block.close" (alist-get 'method object))
                                          (alist-get 'block_id
                                                     (alist-get 'payload object))))
                                   sent))))
      ;; A resumed client still owns the block of a forward closed during the
      ;; drop.  While a forward is made, the block can be that one's.
      (setf (rexel--conn-client-id conn) "client:me")
      (dolist (making '(t nil))
        (setf (rexel--forward-making (car rexel--forwards)) making)
        (setq sent nil)
        (rexel--forward-close-leftovers conn "k")
        (rexel-test--respond
         conn (car sent)
         `((blocks . [((block_id . "block:own") (label . "rexel 1:localhost:1")
                       (creator_name . ,tunnel) (owner . "client:me"))])))
        (should (equal (unless making '((session_id . "k") (block_id . "block:own")))
                       (alist-get 'payload (rexel-test--find "block.close" sent)))))
      ;; This machine's server has none.
      (setf (rexel--conn-host conn) nil)
      (setq sent nil)
      (rexel--forward-close-leftovers conn "k")
      (should-not sent))))


;;; Relays

(ert-deftest rexel-test-relay-carries-a-connection-both-ways ()
  "A connection to the local port gets a data stream of the tunnel block."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (client (rexel-test--client (rexel--forward-listen-port forward))))
      (process-send-string client "early ")
      (rexel-test--until (lambda () (rexel--forward-relays forward)))
      ;; Nothing is asked for before the tunnel block exists.
      (should-not (rexel-test--find "data.connect" sent))
      (rexel-test--tunnel conn sent)
      (let ((payload (alist-get 'payload (rexel-test--find "data.connect" sent)))
            (case-fold-search nil))
        (should (equal "block:tunnel" (alist-get 'block_id payload)))
        (should (equal "rex.data.bytes.v1" (alist-get 'subprotocol payload)))
        (should (string-match-p "\\`conn:[0-9a-f-]+\\'"
                                (alist-get 'data_ref_id payload))))
      (let* ((open (rexel-test--relay-welcome conn sent))
             (ws (car open)))
        (should (equal (list 'binary (concat "\x01" (make-string 16 7)))
                       (car (rexel-test--sent-on ws))))
        (process-send-string client "request")
        (rexel-test--until
         (lambda ()
           (equal "early request"
                  (mapconcat #'cadr (cdr (rexel-test--sent-on ws)) ""))))
        ;; What the target sends, then its end.
        (rexel-test--relay-message open "re")
        (rexel-test--relay-message open "ply")
        (rexel-test--relay-message open "")
        (should-not (process-get client :got))
        (rexel-test--until (lambda () (process-get client :closed)))
        (should (equal "reply" (process-get client :got)))
        ;; The local connection is gone: its end, and the stream's.
        (rexel-test--until
         (lambda ()
           (equal '((binary "") (close "\x03\xe8"))
                  (last (rexel-test--sent-on ws) 2))))
        (funcall (nth 3 open) ws)
        (should-not (rexel--forward-relays forward))))))

(ert-deftest rexel-test-relay-sends-in-small-messages ()
  "Bytes go to the stream in order, a socket buffer's worth per message."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (client (rexel-test--client (rexel--forward-listen-port forward)))
           (bytes (apply #'unibyte-string
                         (mapcar (lambda (i) (% i 251)) (number-sequence 1 10000)))))
      (rexel-test--tunnel conn sent)
      (rexel-test--until (lambda () (rexel-test--find "data.connect" sent)))
      (let ((ws (car (rexel-test--relay-welcome conn sent))))
        (process-send-string client bytes)
        (rexel-test--until
         (lambda ()
           (equal bytes
                  (mapconcat #'cadr (cdr (rexel-test--sent-on ws)) ""))))
        (should (seq-every-p (lambda (frame)
                               (<= (length (cadr frame)) rexel--upload-chunk-bytes))
                             (cdr (rexel-test--sent-on ws))))))))

(ert-deftest rexel-test-relay-of-a-connection-closed-early-still-delivers ()
  "What a connection sent before it closed reaches the target, then its end."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (client (rexel-test--client (rexel--forward-listen-port forward))))
      (process-send-string client "one shot")
      (rexel-test--until (lambda () (rexel--forward-relays forward)))
      (rexel-test--until
       (lambda () (rexel--relay-out (car (rexel--forward-relays forward)))))
      (delete-process client)
      (rexel-test--until
       (lambda ()
         (memq 'eof (rexel--relay-out (car (rexel--forward-relays forward))))))
      (rexel-test--tunnel conn sent)
      (let ((ws (car (rexel-test--relay-welcome conn sent))))
        (rexel-test--until
         (lambda ()
           (equal '((binary "one shot") (binary "") (close "\x03\xe8"))
                  (cdr (rexel-test--sent-on ws)))))))))

(ert-deftest rexel-test-relay-failures-close-the-local-connection ()
  "A refused ticket, a refused HELLO and a lost stream end the connection."
  (dolist (failure '(ticket hello close))
    (rexel-test--with-forwards sent buf
      (let* ((conn rexel--conn)
             (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
             (client (rexel-test--client (rexel--forward-listen-port forward))))
        (rexel-test--tunnel conn sent)
        (rexel-test--until (lambda () (rexel-test--find "data.connect" sent)))
        (pcase failure
          ('ticket
           (rexel-test--respond conn (rexel-test--find "data.connect" sent) nil
                                '((code . "not_found") (message . "gone"))))
          ('hello
           (rexel-test--respond conn (rexel-test--find "data.connect" sent)
                                '((ticket . "AAAA")))
           (rexel-test--relay-message (car rexel-test--opened) (unibyte-string #x82 3)))
          ('close
           (let ((open (rexel-test--relay-welcome conn sent)))
             (funcall (nth 3 open) (car open)))))
        (rexel-test--until (lambda () (process-get client :closed)))
        (should-not (rexel--forward-relays forward))
        (should (memq forward rexel--forwards))))))

(ert-deftest rexel-test-relay-asks-again-after-a-redial ()
  "A relay whose ticket request went with the connection asks again."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (client (rexel-test--client (rexel--forward-listen-port forward))))
      (rexel-test--tunnel conn sent)
      (rexel-test--until (lambda () (rexel-test--find "data.connect" sent)))
      (clrhash (rexel--conn-pending conn))
      (setq sent nil)
      (rexel--forwards-resume conn "k")
      (should-not (rexel-test--find "data.connect" sent))
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent)
                           '((blocks . [])))
      (should (rexel-test--find "data.connect" sent))
      (should (process-live-p client)))))

(ert-deftest rexel-test-relay-waits-while-no-stream-can-open ()
  "A connection accepted during a redial waits until the tunnel is taken back."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           clients)
      (rexel-test--tunnel conn sent)
      (setq sent nil)
      (cl-flet ((connect ()
                  (let ((count (length (rexel--forward-relays forward))))
                    (push (rexel-test--client (rexel--forward-listen-port forward))
                          clients)
                    (rexel-test--until
                     (lambda () (< count (length (rexel--forward-relays forward))))))))
        ;; The connection is down, then up and attaching, then taking.
        (setf (rexel--conn-client-id conn) nil)
        (connect)
        (setf (rexel--conn-client-id conn) t
              (rexel--conn-attaching conn) (list "k"))
        (connect)
        (setf (rexel--conn-attaching conn) nil)
        (rexel--forwards-resume conn "k")
        (connect)
        (should-not (rexel-test--find "data.connect" sent))
        (rexel-test--respond conn (rexel-test--find "session.own_block" sent)
                             '((blocks . [])))
        (should (= 3 (rexel-test--count "data.connect" sent)))
        (should (seq-every-p #'process-live-p clients))))))

(ert-deftest rexel-test-relay-of-a-closed-forward-is-refused ()
  "A connection accepted as its forward closes is closed, not kept waiting."
  (rexel-test--with-forwards sent buf
    (let* ((forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (client (make-pipe-process :name "rexel-test-late" :noquery t)))
      (process-put client :forward forward)
      (rexel--forward-close forward)
      (should-not (rexel--relay-of client))
      (should-not (process-live-p client))
      (should-not (rexel--forward-relays forward)))))

(ert-deftest rexel-test-relay-count-is-limited ()
  "A forward refuses a connection beyond `rexel--relays-max'."
  (rexel-test--with-forwards sent buf
    (let* ((rexel--relays-max 2)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (clients (mapcar (lambda (_)
                              (rexel-test--client (rexel--forward-listen-port forward)))
                            (list 1 2 3))))
      (rexel-test--until
       (lambda () (= 1 (seq-count (lambda (client) (process-get client :closed))
                                  clients))))
      (should (= 2 (length (rexel--forward-relays forward)))))))

(ert-deftest rexel-test-relay-stops-reading-a-connection-far-ahead ()
  "A connection is not read while its stream is far behind, and is again later."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (rexel--relay-backlog-bytes 10000)
           (forward (rexel--forward-open "localhost" (rexel-test--free-port)))
           (client (rexel-test--client (rexel--forward-listen-port forward)))
           (bytes (make-string 30000 ?x)))
      (rexel-test--tunnel conn sent)
      (rexel-test--until (lambda () (rexel-test--find "data.connect" sent)))
      ;; Before the stream is open nothing can be written.
      (process-send-string client bytes)
      (let ((relay (car (rexel--forward-relays forward))))
        (rexel-test--until
         (lambda () (eq t (process-filter (rexel--relay-client relay)))))
        (should (> (rexel--relay-backlog relay) 10000))
        (let ((ws (car (rexel-test--relay-welcome conn sent))))
          (rexel-test--until
           (lambda ()
             (equal bytes
                    (mapconcat #'cadr (cdr (rexel-test--sent-on ws)) ""))))
          (should (= 0 (rexel--relay-backlog relay)))
          (should (eq #'rexel--relay-filter
                      (process-filter (rexel--relay-client relay)))))))))

;;; Reverse forwards

(defun rexel-test--target (&optional socket)
  "Return a process listening on a free port of this machine.
With SOCKET, it listens on that Unix socket, whose path is under its
`:socket'.  The connections it accepts collect under its `:accepted',
newest first.  What one receives collects under that one's `:got', and
its `:closed' is set at its end."
  (let (server)
    (setq server
          (apply
           #'make-network-process
           :name "rexel-test-target" :server t :coding 'binary :noquery t
           :filter (lambda (process string)
                     (process-put process :got
                                  (concat (process-get process :got) string)))
           :sentinel (lambda (process _change)
                       (if (process-live-p process)
                           (process-put server :accepted
                                        (cons process (process-get server :accepted)))
                         (process-put process :closed t)))
           (if socket
               (list :family 'local :service socket :plist (list :socket socket))
             (list :host "127.0.0.1" :service t :family 'ipv4))))))

(defun rexel-test--target-delete (target)
  "Delete TARGET, a process of `rexel-test--target', and its connections."
  (mapc #'delete-process (process-get target :accepted))
  (delete-process target))

(defmacro rexel-test--reverse (conn sent port &optional listen)
  "Return a reverse forward to PORT of this machine through CONN.
CONN becomes the client \"client:me\".  The requests, which collect in
SENT, are answered so that the server listens on port LISTEN, by default
on PORT."
  `(let ((inhibit-message t)
         (kill-ring nil)
         (listen ,listen)
         (forward (progn (setf (rexel--conn-client-id ,conn) "client:me")
                         (rexel--forward-open "localhost" ,port nil t))))
     (when listen
       (rexel-test--respond ,conn (rexel-test--find "session.new_block" ,sent) nil
                            '((code . "conflict")
                              (message . "address already in use"))))
     (rexel-test--tunnel ,conn ,sent)
     (when listen
       (rexel-test--respond
        ,conn (rexel-test--find "com.superlogical.tunnel.info" ,sent)
        `((flavor . "listen") (connections . 0)
          (address . ,(format "127.0.0.1:%d" listen)))))
     forward))

(defun rexel-test--requested (conn ref &optional client bid)
  "Hand CONN the event of a connection REF that tunnel block BID accepted.
The event names CLIENT, by default \"client:me\", and BID is by default
\"block:tunnel\"."
  (rexel--on-event
   conn
   `((type . "session_event")
     (payload . ((session_id . "k")
                 (event . ((type . "block_event")
                           (payload . ((block_id . ,(or bid "block:tunnel"))
                                       (creator_name . "com.superlogical.tunnel")
                                       (name . "connection_requested")
                                       (payload . ((ref . ,ref)
                                                   (peer . "127.0.0.1:50000")
                                                   (client . ,(or client "client:me")))))))))))))

(ert-deftest rexel-test-reverse-forward-makes-a-listen-tunnel ()
  "A reverse forward asks for a listen tunnel on its target's port number."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (kill-ring nil)
           (port (rexel-test--free-port))
           messages
           (forward (rexel--forward-open "localhost" port nil t))
           (payload (alist-get 'payload (car sent))))
      (should (= 1 (length sent)))
      (should (equal "com.superlogical.tunnel.listen" (alist-get 'flavor payload)))
      (should (equal `((port . ,port) (client_target . ,(format "localhost:%d" port)))
                     (alist-get 'options payload)))
      (should (equal (format "rexel -R %d:localhost:%d" port port)
                     (alist-get 'label payload)))
      (should-not (rexel--forward-listener forward))
      (should-not (rexel--forward-listen-port forward))
      ;; Nothing listens on this machine for it.
      (should (rexel--forward-port-free-p port))
      (should (eq forward (rexel--forward-open "localhost" port nil t)))
      (should (= 1 (length sent)))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel-test--tunnel conn sent))
      (should (equal "block:tunnel" (rexel--forward-block forward)))
      (should (= port (rexel--forward-listen-port forward)))
      (should (equal (list (format "rexel: port %d on studio forwards to port %d here"
                                   port port))
                     messages))
      (should (equal (format "http://localhost:%d/" port) (car kill-ring)))
      (should-not (rexel-test--find "com.superlogical.tunnel.info" sent))
      ;; A forward to the same target is another one.
      (let ((inhibit-message t))
        (should-not (eq forward (rexel--forward-open "localhost" port))))
      (should (= 2 (length rexel--forwards))))))

(ert-deftest rexel-test-reverse-forward-takes-a-port-the-server-picks ()
  "When its port is taken on the server's machine, the server picks one."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (inhibit-message t)
           (kill-ring nil)
           (forward (rexel--forward-open "db.internal" 5432 nil t)))
      (rexel-test--respond conn (car sent) nil
                           '((code . "conflict") (message . "address already in use")))
      (should (memq forward rexel--forwards))
      (should (= 2 (rexel-test--count "session.new_block" sent)))
      (let ((payload (alist-get 'payload (car sent))))
        (should (equal '((port . 0) (client_target . "db.internal:5432"))
                       (alist-get 'options payload)))
        (should (equal "rexel -R 0:db.internal:5432" (alist-get 'label payload))))
      (rexel-test--tunnel conn sent)
      (should (equal '((session_id . "k") (block_id . "block:tunnel"))
                     (alist-get 'payload (car sent))))
      (should-not kill-ring)
      (rexel-test--respond conn (car sent)
                           '((flavor . "listen") (connections . 0)
                             (address . "127.0.0.1:57836")))
      (should (= 57836 (rexel--forward-listen-port forward)))
      (should (equal "http://localhost:57836/" (car kill-ring)))
      (should (equal "port 57836 on studio forwards to db.internal:5432"
                     (rexel--forward-describe forward))))))

(ert-deftest rexel-test-reverse-forward-refused-by-the-server-closes ()
  "A port the server cannot pick either, or cannot name, leaves no forward."
  (rexel-test--with-forwards sent buf
    (let ((conn rexel--conn)
          (inhibit-message t))
      (rexel--forward-open "localhost" 5173 nil t)
      (dotimes (_ 2)
        (rexel-test--respond conn (car sent) nil
                             '((code . "conflict") (message . "not attached"))))
      (should-not rexel--forwards)
      (should (= 2 (length sent)))
      ;; A privileged port is not asked for again.
      (rexel--forward-open "localhost" 80 nil t)
      (rexel-test--respond conn (car sent) nil
                           '((code . "bad_request") (message . "permission denied")))
      (should-not rexel--forwards)
      (should (= 3 (length sent)))
      (rexel--forward-open "localhost" 5173 nil t)
      (rexel-test--respond conn (car sent) nil
                           '((code . "conflict") (message . "address already in use")))
      (rexel-test--tunnel conn sent)
      (rexel-test--respond conn (car sent) nil
                           '((code . "not_found") (message . "no such block")))
      (should-not rexel--forwards)
      (should (equal "block:tunnel" (rexel-test--closed-block sent))))))

(ert-deftest rexel-test-reverse-relay-carries-a-connection-both-ways ()
  "A connection the tunnel accepted gets its stream and one to the target."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (target (rexel-test--target))
           (forward (rexel-test--reverse conn sent (process-contact target :service))))
      (unwind-protect
          (progn
            (rexel-test--requested conn "conn:42")
            (should (equal '((session_id . "k") (block_id . "block:tunnel")
                             (data_ref_id . "conn:42")
                             (subprotocol . "rex.data.bytes.v1"))
                           (alist-get 'payload (car sent))))
            (let* ((open (rexel-test--relay-welcome conn sent))
                   (ws (car open))
                   accepted)
              ;; What the server's side sends.
              (rexel-test--relay-message open "requ")
              (rexel-test--relay-message open "est")
              (rexel-test--until (lambda () (process-get target :accepted)))
              (setq accepted (car (process-get target :accepted)))
              (rexel-test--until
               (lambda () (equal "request" (process-get accepted :got))))
              ;; What the target answers.
              (process-send-string accepted "reply")
              (rexel-test--until
               (lambda () (equal '((binary "reply")) (cdr (rexel-test--sent-on ws)))))
              (should (= 1 (length (rexel--forward-relays forward))))
              ;; The end of the server's side reaches the target, which
              ;; closes: the stream's end.
              (rexel-test--relay-message open "")
              (rexel-test--until (lambda () (process-get accepted :closed)))
              (rexel-test--until
               (lambda ()
                 (equal '((binary "reply") (binary "") (close "\x03\xe8"))
                        (cdr (rexel-test--sent-on ws)))))
              (funcall (nth 3 open) ws)
              (should-not (rexel--forward-relays forward))))
        (rexel-test--target-delete target)))))

(ert-deftest rexel-test-reverse-relay-keeps-bytes-for-a-connection-being-made ()
  "What the stream delivers waits until the connection to the target is open."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (target (rexel-test--target))
           (forward (rexel-test--reverse conn sent (process-contact target :service)))
           (status (symbol-function 'process-status))
           (connecting t))
      (unwind-protect
          (progn
            (rexel-test--requested conn "conn:1")
            (let* ((relay (car (rexel--forward-relays forward)))
                   (client (rexel--relay-client relay))
                   (open (rexel-test--relay-welcome conn sent)))
              (cl-letf (((symbol-function 'process-status)
                         (lambda (process)
                           (if (and connecting (eq process client))
                               'connect
                             (funcall status process)))))
                (rexel-test--relay-message open "early")
                (rexel-test--relay-message open "")
                (dotimes (_ 5) (accept-process-output nil 0.01))
                (should (equal '("early" eof) (rexel--relay-in relay)))
                (setq connecting nil)
                (rexel--relay-sentinel client "open\n")
                (rexel-test--until (lambda () (process-get target :accepted)))
                (rexel-test--until
                 (lambda ()
                   (let ((accepted (car (process-get target :accepted))))
                     (and (equal "early" (process-get accepted :got))
                          (process-get accepted :closed))))))))
        (rexel-test--target-delete target)))))

(ert-deftest rexel-test-reverse-relay-to-a-target-that-refuses-ends-the-stream ()
  "The stream of a connection whose target cannot be reached is ended."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel-test--reverse conn sent (rexel-test--free-port))))
      (rexel-test--requested conn "conn:1")
      (let* ((open (rexel-test--relay-welcome conn sent))
             (ws (car open)))
        (rexel-test--relay-message open "request")
        (rexel-test--until
         (lambda ()
           (equal '((binary "") (close "\x03\xe8")) (cdr (rexel-test--sent-on ws)))))
        (funcall (nth 3 open) ws)
        (should-not (rexel--forward-relays forward))
        (should (memq forward rexel--forwards)))
      ;; So it is when the connection cannot even be started.
      (cl-letf (((symbol-function 'make-network-process)
                 (lambda (&rest _) (error "No such host"))))
        (rexel-test--requested conn "conn:2"))
      (let ((ws (car (rexel-test--relay-welcome conn sent))))
        (rexel-test--until
         (lambda ()
           (equal '((binary "") (close "\x03\xe8")) (cdr (rexel-test--sent-on ws)))))))))

(ert-deftest rexel-test-reverse-relay-ignores-events-of-others ()
  "An event naming another client, block or forward opens nothing."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (target (rexel-test--target))
           (rexel--relays-max 1)
           (forward (rexel-test--reverse conn sent (process-contact target :service))))
      (unwind-protect
          (progn
            (setq sent nil)
            (rexel-test--requested conn "conn:1" "client:other")
            (rexel-test--requested conn "conn:2" nil "block:unknown")
            (should-not sent)
            (should-not (rexel--forward-relays forward))
            (rexel-test--requested conn "conn:3")
            (should (= 1 (length sent)))
            ;; One more than `rexel--relays-max' is not answered.
            (rexel-test--requested conn "conn:4")
            (should (= 1 (length sent)))
            (should (= 1 (length (rexel--forward-relays forward))))
            (rexel-test--until (lambda () (process-get target :accepted)))
            (dotimes (_ 5) (accept-process-output nil 0.01))
            (should (= 1 (length (process-get target :accepted)))))
        (rexel-test--target-delete target)))))

(ert-deftest rexel-test-reverse-forward-closes-with-its-connections ()
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (target (rexel-test--target))
           (forward (rexel-test--reverse conn sent (process-contact target :service))))
      (unwind-protect
          (progn
            (rexel-test--requested conn "conn:1")
            (rexel-test--relay-welcome conn sent)
            (rexel-test--until (lambda () (process-get target :accepted)))
            (rexel--forward-close forward)
            (should-not rexel--forwards)
            (should (equal "block:tunnel" (rexel-test--closed-block sent)))
            (rexel-test--until
             (lambda () (process-get (car (process-get target :accepted)) :closed)))
            ;; A connection the block accepted before it closed.
            (setq sent nil)
            (rexel-test--requested conn "conn:2")
            (should-not sent))
        (rexel-test--target-delete target)))))

(ert-deftest rexel-test-reverse-forward-is-taken-back-after-a-redial ()
  "A reverse forward keeps its port, and says so when it gets another."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (forward (rexel-test--reverse conn sent 5173 40001))
           messages)
      (setq sent nil)
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent)
                           '((blocks . [])))
      (should-not (rexel-test--find "session.new_block" sent))
      ;; A block that is gone is made again, on the port it had.
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent) nil
                           '((code . "not_found") (message . "no such block")))
      (should (equal 40001 (alist-get 'port
                                      (alist-get 'options
                                                 (alist-get 'payload (car sent))))))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel-test--tunnel conn sent "block:again")
        (should-not messages)
        ;; And on another one when that port is taken by then.
        (rexel--forwards-resume conn "k")
        (rexel-test--respond conn (rexel-test--find "session.own_block" sent) nil
                             '((code . "not_found") (message . "no such block")))
        (rexel-test--respond conn (rexel-test--find "session.new_block" sent) nil
                             '((code . "conflict") (message . "address already in use")))
        (rexel-test--tunnel conn sent "block:third")
        (rexel-test--respond conn (rexel-test--find "com.superlogical.tunnel.info" sent)
                             '((flavor . "listen") (connections . 0)
                               (address . "127.0.0.1:40002"))))
      (should (equal '("rexel: port 40002 on studio forwards to port 5173 here")
                     messages))
      (should (equal "block:third" (rexel--forward-block forward))))))

(ert-deftest rexel-test-reverse-forward-asks-for-its-port-again-after-a-redial ()
  "A port whose answer went with the connection is asked for again."
  (rexel-test--with-forwards sent buf
    (let* ((conn rexel--conn)
           (inhibit-message t)
           (kill-ring nil)
           (forward (rexel--forward-open "localhost" 5173 nil t)))
      (rexel-test--respond conn (car sent) nil
                           '((code . "conflict") (message . "address already in use")))
      (rexel-test--tunnel conn sent)
      (should (equal "com.superlogical.tunnel.info" (alist-get 'method (car sent))))
      (clrhash (rexel--conn-pending conn))
      (setq sent nil)
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent)
                           '((blocks . [])))
      (rexel-test--respond conn (rexel-test--find "com.superlogical.tunnel.info" sent)
                           '((flavor . "listen") (connections . 0)
                             (address . "127.0.0.1:40001")))
      (should (= 40001 (rexel--forward-listen-port forward)))
      (should (equal '("http://localhost:40001/") kill-ring)))))

(ert-deftest rexel-test-reverse-relay-of-a-lost-request-ends ()
  "A stream asked for on a dropped connection is asked for again, and refused.
So it is when the block had to be made again, and when its port was not
known yet."
  (dolist (case '(taken remade unnamed))
    (rexel-test--with-forwards sent buf
      (let* ((conn rexel--conn)
             (inhibit-message t)
             (kill-ring nil)
             (target (rexel-test--target))
             (port (process-contact target :service))
             (forward (if (eq case 'unnamed)
                          (progn (setf (rexel--conn-client-id conn) "client:me")
                                 (rexel--forward-open "localhost" port nil t))
                        (rexel-test--reverse conn sent port))))
        (unwind-protect
            (progn
              (when (eq case 'unnamed)
                (rexel-test--respond conn (car sent) nil
                                     '((code . "conflict")
                                       (message . "address already in use")))
                (rexel-test--tunnel conn sent))
              (rexel-test--requested conn "conn:1")
              (clrhash (rexel--conn-pending conn))
              (setq sent nil)
              (rexel--forwards-resume conn "k")
              (if (not (eq case 'remade))
                  (rexel-test--respond conn (rexel-test--find "session.own_block" sent)
                                       '((blocks . [])))
                (rexel-test--respond conn (rexel-test--find "session.own_block" sent) nil
                                     '((code . "not_found") (message . "no such block")))
                (rexel-test--tunnel conn sent "block:again"))
              (let ((payload (alist-get 'payload (rexel-test--find "data.connect" sent))))
                (should (equal "conn:1" (alist-get 'data_ref_id payload)))
                (should (equal (if (eq case 'remade) "block:again" "block:tunnel")
                               (alist-get 'block_id payload))))
              ;; The server closes the stream of a ref it does not have.
              (let ((open (rexel-test--relay-welcome conn sent)))
                (funcall (nth 3 open) (car open)))
              (should-not (rexel--forward-relays forward)))
          (rexel-test--target-delete target))))))

;;; Following the ports

(ert-deftest rexel-test-ports-update-names-or-forwards-new-ports ()
  (pcase-dolist (`(,option ,named ,forwarded) '((message t nil) (t nil t) (nil nil nil)))
    (rexel-test--with-forwards sent buf
      (let ((rexel-port-forward-new-ports option)
            (port (rexel-test--free-port))
            messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args) (push (apply #'format format args) messages))))
          ;; The ports a block has when it is attached to are not new.
          (rexel--ports-update (rexel-test--ports '(80)))
          (should-not messages)
          (should-not rexel--forwards)
          (rexel--ports-update (rexel-test--ports '(80) (list port nil "vite"))))
        (should (eq named (and (seq-some (lambda (m)
                                           (string-match-p
                                            (format "vite listens on port %d" port) m))
                                         messages)
                               t)))
        (should (eq forwarded (and rexel--forwards t)))
        (when forwarded
          (should (= port (rexel--forward-port (car rexel--forwards)))))))))

(ert-deftest rexel-test-ports-update-closes-forwards-of-closed-ports ()
  "A forward follows `rexel-port-forward-when-port-closes' once its port is gone."
  (pcase-dolist (`(,option ,closed ,again) '((remember t t) (close t nil) (keep nil nil)))
    (rexel-test--with-forwards sent buf
      (let* ((rexel-port-forward-when-port-closes option)
             (rexel-port-forward-new-ports nil)
             (port (rexel-test--free-port))
             (inhibit-message t)
             local)
        (rexel--ports-update (rexel-test--ports (list port)))
        (let ((forward (rexel--forward-open "localhost" port)))
          (setq local (rexel--forward-listen-port forward))
          (rexel-test--tunnel rexel--conn sent)
          ;; A list that may leave out ports closes nothing.
          (rexel--ports-update '((status . "partial") (ports . [])))
          (should (memq forward rexel--forwards))
          (rexel--ports-update (rexel-test--ports))
          (should (eq closed (not (memq forward rexel--forwards))))
          (should (eq closed (and (rexel-test--find "block.close" sent) t))))
        (rexel--ports-update (rexel-test--ports (list port)))
        (if (not again)
            (should (eq (not closed) (and rexel--forwards t)))
          (should (= 1 (length rexel--forwards)))
          (should (= local (rexel--forward-listen-port (car rexel--forwards))))
          (should-not rexel--forward-remembered))))))

(ert-deftest rexel-test-ports-update-remembers-each-forward-of-a-port ()
  "The forwards of a port that closed open again where they listened."
  (rexel-test--with-forwards sent buf
    (let* ((rexel-port-forward-when-port-closes 'remember)
           (rexel-port-forward-new-ports nil)
           (inhibit-message t)
           (kill-ring nil)
           (port (rexel-test--free-port))
           (other (rexel-test--free-port)))
      (rexel--ports-update (rexel-test--ports (list port)))
      (rexel-port-forward port)
      (rexel-port-forward port nil other)
      (should (= 2 (length rexel--forwards)))
      (rexel--ports-update (rexel-test--ports))
      (should-not rexel--forwards)
      (rexel--ports-update (rexel-test--ports (list port)))
      (should (equal (sort (list port other) #'<)
                     (sort (mapcar #'rexel--forward-listen-port rexel--forwards)
                           #'<)))
      (should-not rexel--forward-remembered)
      ;; A port forwarded by hand while it was closed has that forward alone.
      (rexel--ports-update (rexel-test--ports))
      (should (cdr (assq port rexel--forward-remembered)))
      (rexel-port-forward port)
      (rexel--ports-update (rexel-test--ports (list port)))
      (should (= 1 (length rexel--forwards)))
      (should-not rexel--forward-remembered))))

(ert-deftest rexel-test-ports-update-leaves-other-forwards ()
  "A forward to a port the server never listed stays, as does one elsewhere."
  (rexel-test--with-forwards sent buf
    (let ((port (rexel-test--free-port))
          (inhibit-message t))
      (rexel--ports-update (rexel-test--ports))
      (rexel--forward-open "localhost" port)
      (rexel--forward-open "db.internal" 5432)
      (rexel--ports-update (rexel-test--ports '(5432)))
      (rexel--ports-update (rexel-test--ports))
      (should (= 2 (length rexel--forwards))))))

(ert-deftest rexel-test-ports-update-leaves-reverse-forwards ()
  "A reverse forward to a port stays when the block stops listening on that port."
  (rexel-test--with-forwards sent buf
    (let* ((port (rexel-test--free-port))
           (inhibit-message t)
           (reverse (rexel-test--reverse rexel--conn sent port)))
      (rexel--ports-update (rexel-test--ports (list port)))
      (rexel--ports-update (rexel-test--ports))
      (should (equal (list reverse) rexel--forwards))
      (should-not rexel--forward-remembered)
      ;; Nor does it count as the forward of the block's port.
      (let ((rexel-port-forward-new-ports t))
        (rexel--ports-update (rexel-test--ports (list port))))
      (should (= 2 (length rexel--forwards)))
      (should (memq reverse rexel--forwards)))))

(ert-deftest rexel-test-ports-of-this-machines-server-are-not-followed ()
  (rexel-test--with-forwards sent buf
    (setf (rexel--conn-host rexel--conn) nil)
    (let ((rexel-port-forward-new-ports t))
      (rexel--ports-update (rexel-test--ports))
      (rexel--ports-update (rexel-test--ports '(5173)))
      (should-not rexel--forwards)
      (should-not sent)
      (should-error (rexel-port-forward 5173) :type 'user-error))))

(ert-deftest rexel-test-forward-setup-asks-for-ports-on-a-ready-connection ()
  "A new block buffer asks for its ports, unless its connection just dropped."
  (rexel-test--with-forwards sent buf
    (rexel--forward-setup)
    (should (equal "com.superlogical.terminal.ports" (alist-get 'method (car sent))))
    (should (eq rexel--forward-handler (car browse-url-handlers)))
    (setq sent nil)
    (setf (rexel--conn-client-id rexel--conn) nil)
    (cl-letf (((symbol-function 'rexel--send)
               (lambda (&rest _) (error "Sent on a closed connection"))))
      (rexel--forward-setup))
    (should (= 1 (seq-count (lambda (entry) (eq entry rexel--forward-handler))
                            browse-url-handlers)))))

(ert-deftest rexel-test-ports-changed-event-updates-the-block ()
  (rexel-test--with-forwards sent buf
    (let ((rexel-port-forward-new-ports nil))
      (rexel--on-event
       rexel--conn
       `((type . "session_event")
         (payload . ((session_id . "k")
                     (event . ((type . "block_event")
                               (payload . ((block_id . "block:00000k")
                                           (creator_name . "com.superlogical.terminal")
                                           (name . "ports_changed")
                                           (payload . ,(rexel-test--ports '(5173)))))))))))
      (should (equal '((5173 "localhost" "vite")) rexel--ports)))))


;;; Links and commands

(ert-deftest rexel-test-link-to-localhost-opens-through-a-forward ()
  (rexel-test--with-forwards sent buf
    (let* ((port (rexel-test--free-port))
           (inhibit-message t)
           opened-urls
           (browse-url-browser-function
            (lambda (url &rest _) (push url opened-urls))))
      (rexel--forward-setup)
      (setq sent nil)
      (browse-url (format "http://localhost:%d/app?q=1#top" port))
      (should (= 1 (length rexel--forwards)))
      (let ((local (rexel--forward-listen-port (car rexel--forwards))))
        (should (equal (list (format "http://localhost:%d/app?q=1#top" local))
                       opened-urls))
        (should (equal "localhost" (rexel--forward-host (car rexel--forwards))))
        (should (= port (rexel--forward-port (car rexel--forwards))))
        ;; An address the listener is not on becomes 127.0.0.1.
        (browse-url (format "http://[::1]:%d/" port))
        (should (equal (format "http://127.0.0.1:%d/" local) (car opened-urls)))
        (should (= 1 (length rexel--forwards))))
      ;; Other links are left alone.
      (browse-url "https://example.com/")
      (should (equal "https://example.com/" (car opened-urls)))
      (should (= 1 (length rexel--forwards)))
      ;; So are all with the option off, and on this machine's server.
      (let ((rexel-port-forward-links nil))
        (browse-url "http://localhost:9/"))
      (setf (rexel--conn-host rexel--conn) nil)
      (browse-url "http://localhost:8/")
      (should (equal '("http://localhost:8/" "http://localhost:9/")
                     (seq-take opened-urls 2)))
      (should (= 1 (length rexel--forwards))))))

(ert-deftest rexel-test-port-forward-command ()
  "The command forwards a block's only port and reads one of several."
  (rexel-test--with-forwards sent buf
    (let ((a (rexel-test--free-port))
          (inhibit-message t)
          (kill-ring nil)
          asked)
      (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq asked (mapcar #'car choices))
                   (seq-find (lambda (choice)
                               (not (string-suffix-p "(forwarded)" choice)))
                             asked)))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (setq asked 'target) "db.internal:5432")))
        ;; One port: no question.
        (rexel-port-forward)
        (should (equal "com.superlogical.terminal.ports" (alist-get 'method (car sent))))
        (rexel-test--respond rexel--conn (car sent) (rexel-test--ports (list a)))
        (should-not asked)
        (should (= a (rexel--forward-port (car rexel--forwards))))
        (should (equal (list a) (mapcar #'car rexel--ports)))
        (should (equal (rexel--forward-url (car rexel--forwards)) (car kill-ring)))
        ;; Several: one is read, and the forwarded one says so.
        (let ((b (rexel-test--free-port)))
          (rexel-port-forward)
          (rexel-test--respond rexel--conn (rexel-test--find "com.superlogical.terminal.ports" sent)
                               (rexel-test--ports (list a) (list b nil "rails")))
          (should (equal (sort (list (format "%d vite (forwarded)" a)
                                     (format "%d rails" b))
                               #'string<)
                         (sort (copy-sequence asked) #'string<)))
          (should (= 2 (length rexel--forwards))))
        ;; None: a target is read.
        (rexel-port-forward)
        (rexel-test--respond rexel--conn (rexel-test--find "com.superlogical.terminal.ports" sent)
                             (rexel-test--ports))
        (should (eq asked 'target))
        (should (equal "db.internal" (rexel--forward-host (car rexel--forwards))))
        (should (= 5432 (rexel--forward-port (car rexel--forwards))))
        ;; From Lisp.
        (rexel-port-forward 8443 "api.internal")
        (should (equal "api.internal" (rexel--forward-host (car rexel--forwards))))))))

(ert-deftest rexel-test-port-forward-command-refusals ()
  "No port chosen and a session being reattached forward nothing."
  (rexel-test--with-forwards sent buf
    (let (messages)
      (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                ((symbol-function 'completing-read) (lambda (&rest _) ""))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (rexel-port-forward)
        (rexel-test--respond rexel--conn (car sent)
                             (rexel-test--ports '(80) '(81))))
      (should (equal '("No port chosen") messages))
      (should-not rexel--forwards)
      (setf (rexel--conn-attaching rexel--conn) (list "k"))
      (should-error (rexel-port-forward 80) :type 'user-error)
      (should-not rexel--forwards))))

(ert-deftest rexel-test-block-on-another-connection-forgets-its-ports ()
  "A buffer streamed again on another connection has no port known or forwarded."
  (rexel-test--with-forwards sent buf
    (let ((other (rexel--make-conn :endpoints (list "y") :host "studio"
                                   :client-id t :ws (rexel--conn-ws rexel--conn)
                                   :sessions (list (cons "k" "work")))))
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (setq rexel--ports '((5173 "localhost" "vite"))
            rexel--forward-remembered '((5173 . 5173)))
      (cl-letf (((symbol-function 'ghostel-make-terminal)
                 (lambda (buffer &rest _) buffer))
                ((symbol-function 'rexel-block-mode) #'ignore)
                ((symbol-function 'rexel--open-data-connection) #'ignore))
        (rexel--attach-block-buffer rexel--conn "k" "block:00000k" buf)
        (should (equal '((5173 . 5173)) rexel--forward-remembered))
        (should (= 1 (length rexel--forwards)))
        (rexel--attach-block-buffer other "k" "block:00000k" buf)
        (should (eq 'unknown rexel--ports))
        (should-not rexel--forward-remembered)
        (should-not rexel--forwards)))))

(ert-deftest rexel-test-port-forward-close-command ()
  (rexel-test--with-forwards sent buf
    (let ((inhibit-message t))
      (should-error (call-interactively #'rexel-port-forward-close) :type 'user-error)
      (rexel--forward-open "localhost" (rexel-test--free-port))
      (call-interactively #'rexel-port-forward-close)
      (should-not rexel--forwards))))

(ert-deftest rexel-test-port-forward-close-command-reads-both-directions ()
  (rexel-test--with-forwards sent buf
    (let* ((port (rexel-test--free-port))
           (forward (let ((inhibit-message t)) (rexel--forward-open "localhost" port)))
           (reverse (rexel-test--reverse rexel--conn sent 3000 40001))
           messages asked)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq asked (mapcar #'car choices))
                   (car asked)))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (call-interactively #'rexel-port-forward-close))
      (should (equal (list "port 40001 on studio forwards to port 3000 here"
                           (format "http://localhost:%d/ forwards to port %d on studio"
                                   (rexel--forward-listen-port forward) port))
                     asked))
      (should (equal '("rexel: closed the reverse forward from port 40001 on studio")
                     messages))
      (should (equal (list forward) rexel--forwards))
      (should-not (memq reverse rexel--forwards)))))

(ert-deftest rexel-test-port-forward-reverse-command ()
  "The command reads a target and shows the forward once the server listens."
  (rexel-test--with-forwards sent buf
    (let ((inhibit-message t)
          (kill-ring nil)
          prompt)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (string &rest _) (setq prompt string) "http://127.0.0.1:3000/app")))
        (call-interactively #'rexel-port-forward-reverse))
      (should (equal "Forward from studio to port, host:port, URL or socket: "
                     prompt))
      (let ((forward (car rexel--forwards)))
        (should (rexel--forward-reverse forward))
        (should (equal '("localhost" . 3000)
                       (cons (rexel--forward-host forward) (rexel--forward-port forward))))
        (should-not kill-ring)
        (rexel-test--tunnel rexel--conn sent)
        (should (equal '("http://localhost:3000/") kill-ring))
        ;; Again: the forward it has is shown.
        (setq kill-ring nil)
        (rexel-port-forward-reverse 3000)
        (should (equal '("http://localhost:3000/") kill-ring))
        (should (equal (list forward) rexel--forwards)))
      ;; This machine's server needs none, and a session being reattached
      ;; takes none.
      (setf (rexel--conn-attaching rexel--conn) (list "k"))
      (should-error (rexel-port-forward-reverse 3001) :type 'user-error)
      (setf (rexel--conn-attaching rexel--conn) nil
            (rexel--conn-host rexel--conn) nil)
      (should-error (rexel-port-forward-reverse 3001) :type 'user-error)
      (should (= 1 (length rexel--forwards))))))

;;; The ssh agent

(defun rexel-test--agent ()
  "Return a process of `rexel-test--target' on a socket, as an ssh agent is."
  (rexel-test--target
   (expand-file-name "agent" (make-temp-file "rexel-test-" t))))

(defun rexel-test--agent-delete (agent)
  "Delete AGENT, a process of `rexel-test--agent', with its socket."
  (rexel-test--target-delete agent)
  (delete-directory (file-name-directory (process-get agent :socket)) t))

(defmacro rexel-test--with-agent (sent socket messages &rest body)
  "Run BODY as `rexel-test--with-forwards', as the client \"client:me\".
SOCKET is the socket of an agent that listens meanwhile, SENT has the
requests and MESSAGES what `message' said, newest first."
  (declare (indent 3))
  `(rexel-test--with-forwards ,sent buf
     (ignore buf)
     (let* ((agent (rexel-test--agent))
            (,socket (process-get agent :socket))
            (,messages nil)
            (kill-ring nil))
       (setf (rexel--conn-client-id rexel--conn) "client:me")
       (unwind-protect
           (cl-letf (((symbol-function 'message)
                      (lambda (format &rest args)
                        (push (apply #'format format args) ,messages))))
             ,@body)
         (rexel-test--agent-delete agent)))))

(ert-deftest rexel-test-agent-forward-makes-a-tunnel ()
  "The command asks for the session's agent tunnel and says when it serves."
  (rexel-test--with-agent sent socket messages
    (let ((process-environment (cons (concat "SSH_AUTH_SOCK=" socket)
                                     process-environment)))
      (rexel-forward-ssh-agent))
    (should (= 1 (length sent)))
    (should (equal `((session_id . "k")
                     (flavor . "com.superlogical.tunnel.listen")
                     (options . ((ssh_agent . t) (client_target . "ssh-agent")))
                     (label . "rexel -R ssh-agent"))
                   (alist-get 'payload (car sent))))
    (should-not messages)
    (rexel-test--tunnel rexel--conn sent)
    (let ((forward (car rexel--forwards)))
      (should (equal "block:tunnel" (rexel--forward-block forward)))
      (should (equal socket (rexel--forward-agent forward)))
      ;; It is the session's, and no buffer's to take along or to close.
      (should-not (rexel--forward-buffer forward))
      (should-not (rexel--buffer-forwards buf)))
    (should (equal '("rexel: this machine's ssh agent serves the session work on studio")
                   messages))
    (should-not kill-ring)
    (should (= 1 (length sent)))
    ;; Asked for again, it is only shown.
    (rexel-forward-ssh-agent socket)
    (should (= 1 (length sent)))
    (should (= 2 (length messages)))
    (should (= 1 (length rexel--forwards)))))

(ert-deftest rexel-test-agent-forward-asked-twice-is-made-once ()
  "The command leaves a forward of the same socket that is still being made."
  (rexel-test--with-agent sent socket messages
    (rexel-forward-ssh-agent socket)
    (rexel-forward-ssh-agent socket)
    (should (= 1 (length sent)))
    (should (= 1 (length rexel--forwards)))
    (should-not messages)))

(ert-deftest rexel-test-agent-forward-command-refusals ()
  "Without an agent's socket, and on this machine's server, nothing is forwarded."
  (rexel-test--with-agent sent socket _messages
    (dolist (value '(nil "" "/nonexistent/agent"))
      (let ((process-environment
             (cons (if value (concat "SSH_AUTH_SOCK=" value) "SSH_AUTH_SOCK")
                   process-environment)))
        (should-error (rexel-forward-ssh-agent) :type 'user-error)))
    (setf (rexel--conn-host rexel--conn) nil)
    (should-error (rexel-forward-ssh-agent socket) :type 'user-error)
    (should-not sent)
    (should-not rexel--forwards)))

(ert-deftest rexel-test-agent-forward-takes-another-socket ()
  "Given another socket, the command closes its forward and makes a new one."
  (rexel-test--with-agent sent socket _messages
    (rexel-forward-ssh-agent socket)
    (rexel-test--tunnel rexel--conn sent)
    (let ((other (make-temp-file "rexel-test-agent")))
      (unwind-protect
          (progn
            (rexel-forward-ssh-agent other)
            (should (equal "block:tunnel" (rexel-test--closed-block sent)))
            ;; The new one does not wait for that answer, which a drop
            ;; would keep from coming.
            (should (= 2 (rexel-test--count "session.new_block" sent)))
            (should (equal (list other)
                           (mapcar #'rexel--forward-agent rexel--forwards))))
        (delete-file other)))))

(defmacro rexel-test--agent-conflict (conn sent &rest infos)
  "Refuse the newest `session.new_block' in SENT on CONN with a conflict.
Then list a dial tunnel and a listen tunnel per element of INFOS, the
answer to its `info', as the session's blocks.  The listen tunnels are
\"block:l0\", \"block:l1\" and so on."
  `(let ((infos (list ,@infos))
         (count -1))
     (rexel-test--respond ,conn (rexel-test--find "session.new_block" ,sent) nil
                          '((code . "conflict") (message . "in use")))
     (rexel-test--respond
      ,conn (rexel-test--find "session.list_blocks" ,sent)
      `((blocks . ,(vconcat
                    '(((block_id . "block:dial")
                       (flavor . "com.superlogical.tunnel.dial")))
                    (mapcar (lambda (_)
                              `((block_id . ,(format "block:l%d" (cl-incf count)))
                                (flavor . "com.superlogical.tunnel.listen")))
                            infos)))))
     (dolist (request (seq-filter
                       (lambda (object)
                         (equal "com.superlogical.tunnel.info"
                                (alist-get 'method object)))
                       ,sent))
       (let ((bid (alist-get 'block_id (alist-get 'payload request))))
         (should (string-match "\\`block:l\\([0-9]+\\)\\'" bid))
         (rexel-test--respond ,conn request
                              (nth (string-to-number (match-string 1 bid)) infos))))))

(ert-deftest rexel-test-agent-forward-replaces-the-sessions ()
  "The agent tunnel a session has is closed, and the forward's made after it."
  (rexel-test--with-agent sent socket messages
    (let ((conn rexel--conn))
      (rexel-forward-ssh-agent socket)
      (rexel-test--agent-conflict conn sent
                                  '((flavor . "listen") (address . "127.0.0.1:8080"))
                                  '((flavor . "listen") (ssh_agent . t)
                                    (address . "/run/rex/agent/f-1")))
      (should (equal "block:l1" (rexel-test--closed-block sent)))
      (should (= 1 (rexel-test--count "block.close" sent)))
      (should (= 1 (rexel-test--count "session.new_block" sent)))
      (rexel-test--respond conn (rexel-test--find "block.close" sent)
                           '((revision . 3)))
      (should (= 2 (rexel-test--count "session.new_block" sent)))
      (should-not messages)
      ;; Refused once more, it gives up.
      (rexel-test--respond conn (rexel-test--find "session.new_block" sent) nil
                           '((code . "conflict") (message . "in use")))
      (should (equal '("rexel: cannot open the ssh agent forward to the session work on studio: in use (conflict)")
                     messages))
      (should-not rexel--forwards)
      (should (= 1 (rexel-test--count "session.list_blocks" sent))))))

(ert-deftest rexel-test-agent-forward-without-a-tunnel-to-replace-asks-again ()
  "After a conflict with a tunnel that is gone by now, the block is asked for again."
  (rexel-test--with-agent sent socket messages
    (rexel-forward-ssh-agent socket)
    (rexel-test--agent-conflict rexel--conn sent)
    (should-not (rexel-test--find "block.close" sent))
    (should (= 2 (rexel-test--count "session.new_block" sent)))
    (rexel-test--tunnel rexel--conn sent)
    (should (equal "block:tunnel" (rexel--forward-block (car rexel--forwards))))
    (should (= 1 (length messages))))
  (rexel-test--with-agent sent socket messages
    (rexel-forward-ssh-agent socket)
    (rexel-test--agent-conflict rexel--conn sent
                                '((flavor . "listen") (address . "127.0.0.1:8080")))
    (should-not (rexel-test--find "block.close" sent))
    (should (= 2 (rexel-test--count "session.new_block" sent)))
    (should-not messages)))

(ert-deftest rexel-test-agent-forward-closed-while-replacing-replaces-nothing ()
  "A forward closed before the session's tunnel is found leaves that one."
  (rexel-test--with-agent sent socket _messages
    (rexel-forward-ssh-agent socket)
    (let ((forward (car rexel--forwards)))
      (rexel-test--respond rexel--conn (car sent) nil
                           '((code . "conflict") (message . "in use")))
      (rexel--forward-close forward)
      (rexel-test--respond
       rexel--conn (rexel-test--find "session.list_blocks" sent)
       '((blocks . [((block_id . "block:l0")
                     (flavor . "com.superlogical.tunnel.listen"))])))
      (rexel-test--respond
       rexel--conn (rexel-test--find "com.superlogical.tunnel.info" sent)
       '((ssh_agent . t)))
      (should-not (rexel-test--find "block.close" sent))
      (should (= 1 (rexel-test--count "session.new_block" sent))))))

(ert-deftest rexel-test-agent-relay-carries-a-connection-both-ways ()
  "A connection to a terminal's agent socket is relayed to the agent's."
  (rexel-test--with-agent sent socket _messages
    (let ((conn rexel--conn)
          forward accepted)
      (rexel-forward-ssh-agent socket)
      (rexel-test--tunnel conn sent)
      (setq forward (car rexel--forwards))
      ;; The stream is opened from whatever buffer is current.
      (with-temp-buffer
        (rexel-test--requested conn "conn:7")
        (should (equal '((session_id . "k") (block_id . "block:tunnel")
                         (data_ref_id . "conn:7")
                         (subprotocol . "rex.data.bytes.v1"))
                       (alist-get 'payload (car sent))))
        (let* ((open (rexel-test--relay-welcome conn sent))
               (ws (car open)))
          (rexel-test--relay-message open "ask")
          (rexel-test--until (lambda () (process-get agent :accepted)))
          (setq accepted (car (process-get agent :accepted)))
          (rexel-test--until (lambda () (equal "ask" (process-get accepted :got))))
          (process-send-string accepted "keys")
          (rexel-test--until
           (lambda () (equal '((binary "keys")) (cdr (rexel-test--sent-on ws)))))
          (rexel-test--relay-message open "")
          (rexel-test--until (lambda () (process-get accepted :closed)))
          (rexel-test--until
           (lambda ()
             (equal '((binary "keys") (binary "") (close "\x03\xe8"))
                    (cdr (rexel-test--sent-on ws)))))
          (funcall (nth 3 open) ws)
          (should-not (rexel--forward-relays forward)))))))

(ert-deftest rexel-test-agent-relay-to-a-dead-agent-ends-the-stream ()
  "A connection for an agent that is gone has its stream opened and ended."
  (rexel-test--with-agent sent socket _messages
    (let ((conn rexel--conn))
      (rexel-forward-ssh-agent socket)
      (rexel-test--tunnel conn sent)
      (rexel-test--target-delete agent)
      (delete-file socket)
      (rexel-test--requested conn "conn:8")
      (let* ((open (rexel-test--relay-welcome conn sent))
             (ws (car open)))
        (rexel-test--until
         (lambda ()
           (equal '((binary "") (close "\x03\xe8"))
                  (cdr (rexel-test--sent-on ws)))))
        ;; The connection that failed is no process any more.
        (funcall (nth 3 open) ws)
        (should-not (seq-some (lambda (process)
                                (string-prefix-p "rexel ssh agent forward"
                                                 (process-name process)))
                              (process-list)))))))

(ert-deftest rexel-test-agent-forward-after-a-redial ()
  "The agent tunnel is taken back, and made again only where the session has none."
  (rexel-test--with-agent sent socket messages
    (let ((conn rexel--conn)
          forward)
      (rexel-forward-ssh-agent socket)
      (rexel-test--tunnel conn sent)
      (setq forward (car rexel--forwards)
            sent nil messages nil)
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent)
                           '((blocks . [])))
      (should (equal '("session.own_block") (mapcar (lambda (object)
                                                      (alist-get 'method object))
                                                    sent)))
      (should-not messages)
      ;; Gone, it is made again.
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent) nil
                           '((code . "not_found") (message . "no such block")))
      (should (equal "block:tunnel" (rexel-test--closed-block sent)))
      (rexel-test--tunnel conn sent "block:again")
      (should (equal "block:again" (rexel--forward-block forward)))
      (should-not messages)
      ;; Another client's, made meanwhile, stays.
      (setq sent nil)
      (rexel--forwards-resume conn "k")
      (rexel-test--respond conn (rexel-test--find "session.own_block" sent) nil
                           '((code . "not_found") (message . "no such block")))
      (rexel-test--respond conn (rexel-test--find "session.new_block" sent) nil
                           '((code . "conflict") (message . "in use")))
      (should-not (rexel-test--find "session.list_blocks" sent))
      (should-not rexel--forwards)
      (should (= 1 (length messages))))))

(ert-deftest rexel-test-agent-forward-ends-with-its-session ()
  "A session without a block buffer has its agent tunnel closed, then is destroyed."
  (rexel-test--with-agent sent socket _messages
    (let ((conn rexel--conn)
          (rexel-destroy-empty-sessions t))
      (rexel-forward-ssh-agent socket)
      (rexel-test--tunnel conn sent)
      ;; With a block buffer the session is in use.
      (rexel--destroy-if-empty conn "k")
      (should-not (rexel-test--find "session.list_blocks" sent))
      (should (= 1 (length rexel--forwards)))
      (remhash "block:00000k" (rexel--conn-blocks conn))
      (with-current-buffer buf (setq rexel--session-id nil))
      ;; Without one the tunnel is closed, and the session goes after it.
      (rexel--destroy-if-empty conn "k")
      (rexel-test--respond conn (car sent)
                           '((blocks . [((block_id . "block:tunnel"))])))
      (should (equal "block:tunnel" (rexel-test--closed-block sent)))
      (should-not rexel--forwards)
      (should-not (rexel-test--find "session.destroy" sent))
      (rexel--on-event conn (rexel-test--block-closed "k" "block:tunnel"))
      (rexel-test--respond conn (car sent) '((blocks . [])))
      (should (rexel-test--find "session.destroy" sent)))))

(ert-deftest rexel-test-agent-forward-being-made-ends-with-its-session ()
  "A tunnel the server lists before its making is answered is closed once it is."
  (rexel-test--with-agent sent socket _messages
    (let ((conn rexel--conn)
          (rexel-destroy-empty-sessions t))
      (rexel-forward-ssh-agent socket)
      (remhash "block:00000k" (rexel--conn-blocks conn))
      (with-current-buffer buf (setq rexel--session-id nil))
      (rexel--destroy-if-empty conn "k")
      (rexel-test--respond conn (rexel-test--find "session.list_blocks" sent)
                           '((blocks . [((block_id . "block:tunnel"))])))
      (should-not rexel--forwards)
      (should-not (rexel-test--find "block.close" sent))
      (should-not (rexel-test--find "session.destroy" sent))
      (rexel-test--tunnel conn sent)
      (should (equal "block:tunnel" (rexel-test--closed-block sent))))))

(ert-deftest rexel-test-agent-forward-interrupted-by-a-redial-replaces ()
  "A forward whose making a drop interrupted still replaces the session's tunnel."
  (rexel-test--with-agent sent socket _messages
    (let ((conn rexel--conn))
      (rexel-forward-ssh-agent socket)
      (clrhash (rexel--conn-pending conn))
      (setq sent nil)
      (rexel--forwards-resume conn "k")
      (should (= 1 (rexel-test--count "session.new_block" sent)))
      (rexel-test--agent-conflict conn sent
                                  '((flavor . "listen") (ssh_agent . t)))
      (should (equal "block:l0" (rexel-test--closed-block sent))))))

(ert-deftest rexel-test-agent-forward-ends-with-a-forgotten-session ()
  "A session destroyed elsewhere, and a connection given up, end the forward."
  (rexel-test--with-agent sent socket _messages
    (rexel-forward-ssh-agent socket)
    (rexel-test--tunnel rexel--conn sent)
    (rexel--on-event rexel--conn '((type . "session_destroyed")
                                   (payload . ((session_id . "k")))))
    (should-not rexel--forwards))
  (rexel-test--with-agent sent socket _messages
    (let ((conn rexel--conn)
          (rexel--conns nil))
      (rexel-forward-ssh-agent socket)
      (rexel-test--tunnel conn sent)
      (setf (rexel--conn-sessions conn) nil)
      (rexel--on-control-close conn)
      (should-not rexel--forwards))))

(ert-deftest rexel-test-agent-forward-is-closed-as-the-others ()
  "`rexel-port-forward-close' closes the agent forward."
  (rexel-test--with-agent sent socket messages
    (rexel-forward-ssh-agent socket)
    (rexel-test--tunnel rexel--conn sent)
    (setq messages nil)
    (call-interactively #'rexel-port-forward-close)
    (should (equal '("rexel: closed the ssh agent forward to the session work on studio")
                   messages))
    (should (equal "block:tunnel" (rexel-test--closed-block sent)))
    (should-not rexel--forwards)))

;;; Unix sockets

(ert-deftest rexel-test-forward-to-a-socket ()
  "A forward to a socket of the server's machine listens on a free port."
  (rexel-test--with-forwards sent buf
    (let ((inhibit-message t)
          (kill-ring nil))
      (rexel-port-forward "/run/app.sock")
      (let* ((forward (car rexel--forwards))
             (local (rexel--forward-listen-port forward))
             (payload (alist-get 'payload (car sent))))
        (should (integerp local))
        (should (equal "com.superlogical.tunnel.dial" (alist-get 'flavor payload)))
        (should (equal `((path . "/run/app.sock")
                         (client_address . ,(format "127.0.0.1:%d" local)))
                       (alist-get 'options payload)))
        (should (equal (format "rexel %d:/run/app.sock" local)
                       (alist-get 'label payload)))
        (should (equal (list (format "http://localhost:%d/" local)) kill-ring))
        (should (equal (format "http://localhost:%d/ forwards to /run/app.sock on studio"
                               local)
                       (rexel--forward-describe forward)))
        ;; The socket has one forward.
        (rexel-port-forward "/run/app.sock")
        (should (equal (list forward) rexel--forwards))
        ;; It is no port that could close.
        (rexel-test--tunnel rexel--conn sent)
        (rexel--ports-update (rexel-test--ports '(3000)))
        (rexel--ports-update (rexel-test--ports))
        (should (equal (list forward) rexel--forwards))
        (should-error (rexel-port-forward "run/app.sock") :type 'user-error)
        (should (= 1 (rexel-test--count "session.new_block" sent)))))))

(ert-deftest rexel-test-forward-listens-on-a-socket ()
  "A forward asked to listen on a socket makes it for this user and removes it."
  (rexel-test--with-forwards sent buf
    (let* ((inhibit-message t)
           (kill-ring nil)
           (dir (make-temp-file "rexel-test-" t))
           (path (expand-file-name "l.sock" dir)))
      (unwind-protect
          (progn
            ;; A socket nothing listens on is replaced.
            (delete-process (make-network-process
                             :name "rexel-test-stale" :server t :family 'local
                             :service path :noquery t))
            (should (file-exists-p path))
            (rexel-port-forward 5432 "db" path)
            (let* ((forward (car rexel--forwards))
                   (payload (alist-get 'payload (car sent))))
              (should (equal path (rexel--forward-listen-port forward)))
              (should (equal "srw-------"
                             (file-attribute-modes (file-attributes path))))
              (should (equal `((host . "db") (port . 5432) (client_address . ,path))
                             (alist-get 'options payload)))
              (should (equal (format "rexel %s:db:5432" path)
                             (alist-get 'label payload)))
              (should (equal (list path) kill-ring))
              (should (equal (format "%s forwards to db:5432 on studio" path)
                             (rexel--forward-describe forward)))
              ;; Its own socket is not asked whether a program listens, by
              ;; whichever name.
              (make-symbolic-link dir (concat dir "-link"))
              (dolist (name (list path (expand-file-name
                                        "l.sock" (concat dir "-link"))))
                (should-error (rexel-port-forward 5433 "db" name)
                              :type 'user-error))
              (accept-process-output nil 0.05)
              (should-not (rexel--forward-relays forward))
              (should (= 1 (length sent)))
              ;; A connection to it gets a stream.
              (rexel-test--tunnel rexel--conn sent)
              (let ((client (make-network-process
                             :name "rexel-test-client" :family 'local
                             :service path :coding 'binary :noquery t)))
                (process-send-string client "ask")
                (rexel-test--until (lambda () (rexel-test--find "data.connect" sent)))
                (delete-process client))
              ;; Asked for again, it is the same forward.
              (rexel-port-forward 5432 "db" path)
              (should (equal (list forward) rexel--forwards))
              ;; A file is left alone, and a directory has to exist.
              (let ((file (expand-file-name "file" dir)))
                (write-region "" nil file nil 'silent)
                (should-error (rexel-port-forward 5433 "db" file) :type 'user-error)
                (should (file-exists-p file)))
              (should-error (rexel-port-forward
                             5433 "db" (expand-file-name "none/l.sock" dir))
                            :type 'user-error)
              (should (equal (list forward) rexel--forwards))
              ;; A link to the target needs a port to open on.
              (let ((other (rexel--forward-open "db" 5432)))
                (should-not (eq other forward))
                (should (integerp (rexel--forward-listen-port other))))
              (rexel--forward-close forward)
              (should-not (file-exists-p path))))
        (delete-file (concat dir "-link"))
        (delete-directory dir t)))))

(ert-deftest rexel-test-forward-leaves-a-socket-it-cannot-ask ()
  "Only a refused connection takes a socket for unused."
  (rexel-test--with-forwards sent buf
    (let* ((dir (make-temp-file "rexel-test-" t))
           (path (expand-file-name "l.sock" dir))
           (connect (symbol-function 'make-network-process)))
      (unwind-protect
          (progn
            (delete-process (make-network-process
                             :name "rexel-test-stale" :server t :family 'local
                             :service path :noquery t))
            ;; As for a path too long to connect to.
            (cl-letf (((symbol-function 'make-network-process)
                       (lambda (&rest args)
                         (if (plist-get args :server)
                             (apply connect args)
                           (error "Service name too long")))))
              (should-error (rexel-port-forward 5432 "db" path)
                            :type 'user-error))
            (should (file-exists-p path))
            (should-not rexel--forwards))
        (delete-directory dir t)))))

(ert-deftest rexel-test-forward-leaves-a-socket-in-use ()
  "A socket a program listens on is left alone, whether or not it lets us in."
  (rexel-test--with-forwards sent buf
    (let* ((target (rexel-test--agent))
           (path (process-get target :socket)))
      (unwind-protect
          (dolist (modes '(#o600 0))
            (set-file-modes path modes)
            (should-error (rexel-port-forward 5432 "db" path) :type 'user-error)
            (should (file-exists-p path))
            (should-not rexel--forwards)
            (should-not sent))
        (set-file-modes path #o600)
        (rexel-test--agent-delete target)))))

(ert-deftest rexel-test-forward-to-a-port-listens-where-asked ()
  "A forward asked for a port listens there, beside one that was not."
  (rexel-test--with-forwards sent buf
    (let* ((inhibit-message t)
           (kill-ring nil)
           (port (rexel-test--free-port))
           (listen (rexel-test--free-port)))
      (rexel-port-forward port nil listen)
      (let ((forward (car rexel--forwards)))
        (should (= listen (rexel--forward-listen-port forward)))
        (should (equal (format "rexel %d:localhost:%d" listen port)
                       (alist-get 'label (alist-get 'payload (car sent)))))
        (rexel-port-forward port nil listen)
        (should (equal (list forward) rexel--forwards))
        ;; Without a port to listen on it is the forward the target has.
        (rexel-port-forward port)
        (should (equal (list forward) rexel--forwards))
        ;; A forward listens where it does, asked or not.
        (let ((other (rexel-test--free-port)))
          (rexel-port-forward other)
          (rexel-port-forward other nil other)
          (should (= 2 (length rexel--forwards)))
          (rexel--forward-close (car rexel--forwards)))
        ;; Another port is another forward.
        (rexel-port-forward port nil (rexel-test--free-port))
        (should (= 2 (length rexel--forwards)))))))

(ert-deftest rexel-test-reverse-forward-listens-on-a-socket ()
  "A reverse forward asked for a socket has the server listen on it."
  (rexel-test--with-forwards sent buf
    (let ((inhibit-message t)
          (kill-ring nil)
          (conn rexel--conn))
      (setf (rexel--conn-client-id conn) "client:me")
      (rexel-port-forward-reverse 3000 nil "~/app.sock")
      (let* ((forward (car rexel--forwards))
             (payload (alist-get 'payload (car sent))))
        (should (equal "com.superlogical.tunnel.listen" (alist-get 'flavor payload)))
        (should (equal '((path . "~/app.sock") (client_target . "localhost:3000"))
                       (alist-get 'options payload)))
        (should (equal "rexel -R ~/app.sock:localhost:3000"
                       (alist-get 'label payload)))
        (should (equal "reverse forward from ~/app.sock on studio"
                       (rexel--forward-name forward)))
        (should-not kill-ring)
        (rexel-test--tunnel conn sent)
        (should (equal "~/app.sock" (rexel--forward-listen-port forward)))
        (should (equal '("~/app.sock") kill-ring))
        (should (equal "~/app.sock on studio forwards to port 3000 here"
                       (rexel--forward-describe forward)))
        (should-not (rexel-test--find "com.superlogical.tunnel.info" sent))
        ;; Asked for again, it is shown.
        (setq kill-ring nil)
        (rexel-port-forward-reverse 3000 nil "~/app.sock")
        (should (equal '("~/app.sock") kill-ring))
        (should (equal (list forward) rexel--forwards))
        ;; A socket in use is not traded for a port.
        (setq sent nil)
        (rexel-port-forward-reverse 3001 nil "/run/taken.sock")
        (rexel-test--respond conn (car sent) nil
                             '((code . "conflict") (message . "address already in use")))
        (should (= 1 (rexel-test--count "session.new_block" sent)))
        (should (equal (list forward) rexel--forwards))
        (should-error (rexel-port-forward-reverse 3001 nil "app.sock")
                      :type 'user-error)))))

(ert-deftest rexel-test-reverse-forward-to-a-socket ()
  "A reverse forward to a socket of this machine listens on a port the server picks."
  (rexel-test--with-forwards sent buf
    (let* ((inhibit-message t)
           (kill-ring nil)
           (conn rexel--conn)
           (target (rexel-test--agent))
           (socket (process-get target :socket)))
      (unwind-protect
          (progn
            (setf (rexel--conn-client-id conn) "client:me")
            (rexel-port-forward-reverse socket)
            (let* ((forward (car rexel--forwards))
                   (payload (alist-get 'payload (car sent))))
              (should (equal `((port . 0) (client_target . ,socket))
                             (alist-get 'options payload)))
              (rexel-test--tunnel conn sent)
              (rexel-test--respond
               conn (rexel-test--find "com.superlogical.tunnel.info" sent)
               '((flavor . "listen") (connections . 0) (address . "127.0.0.1:40005")))
              (should (= 40005 (rexel--forward-listen-port forward)))
              (should (equal '("http://localhost:40005/") kill-ring))
              (should (equal (format "port 40005 on studio forwards to %s here" socket)
                             (rexel--forward-describe forward)))
              ;; A connection the tunnel accepted reaches the socket.
              (rexel-test--requested conn "conn:9")
              (let ((open (rexel-test--relay-welcome conn sent)))
                (rexel-test--relay-message open "ask")
                (rexel-test--until (lambda () (process-get target :accepted)))
                (let ((accepted (car (process-get target :accepted))))
                  (rexel-test--until
                   (lambda () (equal "ask" (process-get accepted :got))))))
              ;; The server can be asked for a port and for a socket too.
              (setq sent nil)
              (rexel-port-forward-reverse socket nil 9000)
              (should (equal `((port . 9000) (client_target . ,socket))
                             (alist-get 'options (alist-get 'payload (car sent)))))
              (should (= 2 (length rexel--forwards)))))
        (rexel-test--agent-delete target)))))

(provide 'rexel-port-forward-test)
;;; rexel-port-forward-test.el ends here
