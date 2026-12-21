;;; rexel-ssh-test.el --- Tests for rexel-ssh -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of the servers reached over ssh, on the helpers of rexel-test.el.
;; ssh is replaced by shell scripts that answer as it would, and a test
;; makes the forwarded socket itself, as ssh does once it has logged in.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rexel)
(require 'rexel-test)

(defvar rexel-test--ssh-runs nil
  "The arguments of each ssh run, newest first.")

(defmacro rexel-test--with-ssh (answer &rest body)
  "Run BODY with every ssh run replaced by a shell script.
ANSWER is called with the arguments of the run and returns the script.
The arguments collect in `rexel-test--ssh-runs'.  BODY has forwards and
a socket directory of its own, and its listeners are closed after it."
  (declare (indent 1))
  `(let ((rexel--ssh-forwards nil)
         (rexel--ssh-directory nil)
         (rexel-test--ssh-runs nil)
         (make (symbol-function 'make-process)))
     (unwind-protect
         (cl-letf (((symbol-function 'make-process)
                    (lambda (&rest props)
                      (let ((command (plist-get props :command)))
                        (when (equal (car command) "ssh")
                          (push (cdr command) rexel-test--ssh-runs)
                          (setq props (plist-put props :command
                                                 (list "sh" "-c"
                                                       (funcall ,answer (cdr command)))))))
                      (apply make props))))
           ,@body)
       (dolist (process (process-list))
         (when (string-prefix-p "rexel-test-forward" (process-name process))
           (delete-process process)))
       (rexel--ssh-close-all))))

(defun rexel-test--until (predicate)
  "Wait up to five seconds for PREDICATE to return non-nil, and return that."
  (let ((end (+ (float-time) 5))
        value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) end))
      (accept-process-output nil 0.02))
    value))

(defun rexel-test--ssh-listen (endpoint)
  "Listen on the socket ssh forwards for ENDPOINT, and close what connects."
  (make-network-process :name "rexel-test-forward" :server t :family 'local
                        :service (rexel--ssh-socket-file endpoint) :noquery t
                        :log (lambda (_server client _message)
                               (delete-process client))))

(defconst rexel-test--status-script
  (concat "echo 'Welcome to devbox'; echo rexel-status; "
          "printf '%s' '{\"endpoint\": \"unix:///run/user/1000/rex/server%20x.sock\"}'")
  "A script that prints the status of a server as the find script does.
It prints a greeting first, as a shell's startup files can.")


;;; Addresses

(ert-deftest rexel-test-ssh-endpoints ()
  (pcase-dolist (`(,address ,endpoint)
                 '(("ssh://devbox" "ssh://devbox")
                   ("SSH://me@devbox:2222/run/rex.sock" "ssh://me@devbox:2222/run/rex.sock")
                   ("ssh://devbox/" "ssh://devbox")
                   ("ssh://mac/Users/me/Library/Application Support/rex/server.sock"
                    "ssh://mac/Users/me/Library/Application Support/rex/server.sock")
                   ("ssh://" nil)
                   ("ssh:// devbox" nil)
                   ("ssh://devbox?x=1" nil)))
    (should (equal endpoint (rexel--normalize-endpoint address))))
  ;; ssh's own port is the only one tried.
  (should (equal '("ssh://devbox") (rexel--endpoints '("ssh://devbox"))))
  (should (equal '("ssh://me@devbox:2222" . "/run/a b.sock")
                 (rexel--ssh-split "ssh://me@devbox:2222/run/a%20b.sock")))
  (should (equal '("ssh://devbox") (rexel--ssh-split "ssh://devbox"))))

(ert-deftest rexel-test-ssh-tramp-addresses ()
  "A TRAMP directory over ssh has an ssh:// address, and one has a prefix."
  (pcase-dolist (`(,file ,endpoint)
                 '(("/ssh:devbox:/srv/" "ssh://devbox")
                   ("/scp:me@devbox#2222:/srv/" "ssh://me@devbox:2222")
                   ("/rsync:me@devbox:" "ssh://me@devbox")
                   ("/sshx:rexel-ssh@orb:~/" "ssh://rexel-ssh@orb")
                   ("/ssh:[::1]#2222:/srv/" "ssh://[::1]:2222")
                   ("/ssh:jump|ssh:devbox:/srv/" nil)
                   ("/telnet:devbox:/srv/" nil)
                   ("/srv/" nil)))
    (should (equal endpoint (rexel--ssh-tramp-endpoint file))))
  (pcase-dolist (`(,endpoint ,prefix)
                 '(("ssh://devbox/run/rex.sock" "/ssh:devbox:")
                   ("ssh://me@devbox:2222" "/ssh:me@devbox#2222:")
                   ("ssh://[::1]:2222" "/ssh:[::1]#2222:")
                   ("https://devbox" nil)
                   ("/tmp/rex.sock" nil)))
    (should (equal prefix (rexel--ssh-endpoint-prefix endpoint)))))

(ert-deftest rexel-test-ssh-tramp-host ()
  "An ssh:// address serves a TRAMP prefix of the same user, host and port."
  (let ((hosts '(("box" "ssh://me@box.example/run/rex.sock")
                 ("orb1" "ssh://one@orb")
                 ("orb2" "ssh://two@orb")))
        (rexel-tramp-hosts nil))
    (should (equal "box" (car (rexel--tramp-host "/ssh:me@box.example:" hosts))))
    (should-not (rexel--tramp-host "/ssh:box.example:" hosts))
    (should-not (rexel--tramp-host "/ssh:me@box.example#2222:" hosts))
    (should (equal "orb1" (car (rexel--tramp-host "/ssh:one@orb:" hosts))))
    (should (equal "orb2" (car (rexel--tramp-host "/scp:two@orb:" hosts))))))

(ert-deftest rexel-test-connect-directory-over-ssh ()
  "A TRAMP directory over ssh without a known server uses its ssh:// address."
  (let ((rexel--conns nil)
        (rexel-tramp-hosts nil)
        (rexel-autostart-server t)
        dialled start)
    (cl-letf (((symbol-function 'rexel--hosts) (lambda () '((nil "sock"))))
              ((symbol-function 'rexel--connect)
               (lambda (host _callback)
                 (setq dialled host start rexel-autostart-server))))
      (let ((default-directory "/ssh:me@devbox#2222:/srv/app/"))
        (rexel--connect-directory #'ignore)
        (should (equal '("devbox" "ssh://me@devbox:2222") dialled))
        (should (eq t start))
        ;; With RUNNING an address known only from the directory is not used.
        (setq dialled nil)
        (rexel--connect-directory #'ignore t)
        (should-not dialled))
      (dolist (default-directory '("/telnet:devbox:/srv/" "/ssh:jump|ssh:devbox:/srv/"))
        (setq dialled nil)
        (should-error (rexel--connect-directory #'ignore) :type 'user-error)
        (should-not dialled)))))

(ert-deftest rexel-test-conn-prefix-of-ssh-address ()
  "The files of a server at an ssh:// address are under its /ssh: prefix."
  (let ((conn (rexel--make-conn :host "devbox"
                                :endpoints (list "https://devbox.ts.net"
                                                 "ssh://me@devbox:2222/run/rex.sock")
                                :endpoint "https://devbox.ts.net"))
        (rexel-tramp-hosts nil))
    ;; Only while the connection goes through ssh.
    (should-not (rexel--conn-prefix conn))
    (setf (rexel--conn-endpoint conn) "ssh://me@devbox:2222/run/rex.sock")
    (should (equal "/ssh:me@devbox#2222:" (rexel--conn-prefix conn)))
    (setf (rexel--conn-tramp conn) "/scp:devbox:")
    (should (equal "/scp:devbox:" (rexel--conn-prefix conn)))
    (let ((rexel-tramp-hosts '(("devbox" . "/ssh:box:"))))
      (should (equal "/ssh:box:" (rexel--conn-prefix conn))))
    (should-not (rexel--conn-prefix (rexel--make-conn :endpoints (list "ssh://devbox"))))))


;;; Forwards

(ert-deftest rexel-test-ssh-forward ()
  "ssh forwards the socket the endpoint names; the forward is ready once it listens."
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let* ((endpoint "ssh://me@devbox:2222/run/rex.sock")
           (socket (rexel--ssh-socket-file endpoint))
           told)
      (rexel--ssh-open endpoint (lambda (failure) (push (list failure) told)))
      (let ((args (car rexel-test--ssh-runs)))
        (should (equal (concat socket ":/run/rex.sock") (cadr (member "-L" args))))
        (should (equal '("ssh://me@devbox:2222") (cdr (member "--" args))))
        (should (member "-N" args))
        (should (member "BatchMode=yes" args))
        (should (member "ControlPath=none" args)))
      (should (equal "700" (format "%o" (file-modes rexel--ssh-directory))))
      (should-not (rexel--ssh-address endpoint))
      ;; A second dial waits for the same ssh.
      (rexel--ssh-open endpoint (lambda (failure) (push (list failure) told)))
      (should (= 1 (length rexel-test--ssh-runs)))
      (rexel-test--ssh-listen endpoint)
      (should (rexel-test--until (lambda () (= 2 (length told)))))
      (should (equal '((nil) (nil)) told))
      (should (equal socket (rexel--ssh-address endpoint)))
      (rexel--ssh-open endpoint (lambda (failure) (push (list failure) told)))
      (should (rexel-test--until (lambda () (= 3 (length told)))))
      (should (= 1 (length rexel-test--ssh-runs)))
      ;; ssh ending forgets the forward.
      (delete-process (rexel--ssh-process (cdr (assoc endpoint rexel--ssh-forwards))))
      (should (rexel-test--until (lambda () (null rexel--ssh-forwards))))
      (should-not (rexel--ssh-address endpoint)))))

(ert-deftest rexel-test-ssh-forward-output-not-read ()
  "Emacs does not read the standard output of a forwarding ssh."
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let ((endpoint "ssh://devbox/run/rex.sock"))
      (rexel--ssh-open endpoint #'ignore)
      (should (eq t (process-filter
                     (rexel--ssh-process (rexel--ssh-get endpoint))))))))

(ert-deftest rexel-test-ssh-forward-fails ()
  "ssh's last line on its standard error says why it does not forward."
  (pcase-dolist (`(,script ,failure)
                 '(("echo 'Warning: x' >&2; echo 'ssh: Could not resolve hostname devbox' >&2; exit 255"
                    "ssh: Could not resolve hostname devbox")
                   ("printf 'ssh: no newline' >&2; exit 255" "ssh: no newline")
                   ("exit 255" "ssh to devbox exited with status 255")))
    (rexel-test--with-ssh (lambda (_args) script)
      (let ((endpoint "ssh://devbox/run/rex.sock")
            told)
        (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
        (should (rexel-test--until (lambda () told)))
        (should (equal (list failure) told))
        (should-not rexel--ssh-forwards)))))

(ert-deftest rexel-test-ssh-timeout ()
  "ssh that does not forward in time is stopped."
  (let ((rexel--ssh-timeout 0.2))
    (rexel-test--with-ssh (lambda (_args) "sleep 30")
      (let ((endpoint "ssh://devbox/run/rex.sock")
            told)
        (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
        (let ((process (rexel--ssh-process (cdr (assoc endpoint rexel--ssh-forwards)))))
          (should (rexel-test--until (lambda () told)))
          (should (equal '("ssh to devbox timed out") told))
          (should-not (process-live-p process))
          (should-not rexel--ssh-forwards))))))

(ert-deftest rexel-test-ssh-finds-the-server ()
  "Without a socket in the endpoint, rex on the host tells it."
  (let ((rexel-autostart-server t))
    (rexel-test--with-ssh
        (lambda (args)
          (if (member "-L" args) "sleep 30" rexel-test--status-script))
      (let ((endpoint "ssh://me@devbox")
            told)
        (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
        (should (rexel-test--until (lambda () (= 2 (length rexel-test--ssh-runs)))))
        (pcase-let ((`(,forward ,find) rexel-test--ssh-runs))
          (should (equal "ssh://me@devbox" (cadr (member "--" find))))
          (should (string-match-p "\\`sh -c '[^']*' sh start\\'" (car (last find))))
          (should (equal (concat (rexel--ssh-socket-file endpoint)
                                 ":/run/user/1000/rex/server x.sock")
                         (cadr (member "-L" forward)))))
        (rexel-test--ssh-listen endpoint)
        (should (rexel-test--until (lambda () told)))
        (should (equal '(nil) told))))))

(ert-deftest rexel-test-ssh-status-not-an-object ()
  "A status that is no JSON object fails the forward."
  (rexel-test--with-ssh (lambda (_args) "echo rexel-status; echo '[1]'")
    (let (told)
      (rexel--ssh-open "ssh://devbox" (lambda (failure) (setq told (list failure))))
      (should (rexel-test--until (lambda () told)))
      (should (equal '("the Rex server on devbox has no Unix socket or named pipe") told))
      (should-not rexel--ssh-forwards))))

(ert-deftest rexel-test-ssh-no-server ()
  "Without a server on the host, the forward fails, asks or starts one."
  (pcase-dolist (`(,start ,answer ,status ,failure)
                 '((nil nil 3 "no Rex server runs on devbox")
                   (ask nil 3 "no Rex server runs on devbox")
                   (ask t 3 nil)
                   (t nil 3 nil)
                   (t nil 4 "no Rex server runs on devbox, and REX_AUTOSTART is off there")
                   (nil nil 127 "rex is not installed on devbox")))
    (let ((rexel-autostart-server start)
          asked told)
      (rexel-test--with-ssh
          (lambda (args)
            (cond ((member "-L" args) "sleep 30")
                  ((and (eq status 3) (string-suffix-p " start" (car (last args))))
                   rexel-test--status-script)
                  ((eq status 127) "exit 127")
                  (t (format "echo rexel-status; exit %d" status))))
        (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                  ((symbol-function 'y-or-n-p)
                   (lambda (prompt) (push prompt asked) answer)))
          (let ((endpoint "ssh://devbox"))
            (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
            (unless failure
              (should (rexel-test--until
                       (lambda () (member "-L" (car rexel-test--ssh-runs)))))
              (rexel-test--ssh-listen endpoint))
            (should (rexel-test--until (lambda () told)))
            (should (equal (list failure) told))
            (should (equal (and (eq start 'ask)
                                '("No Rex server runs on devbox.  Start one? "))
                           asked))))))))

(ert-deftest rexel-test-ssh-stale-connection-stops-the-forward ()
  "A connection that went silent stops the forward it went through, not a later one."
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let ((endpoint "ssh://devbox/run/rex.sock")
          (other (make-pipe-process :name "rexel-test" :noquery t))
          (through (make-pipe-process :name "rexel-test" :noquery t))
          (earlier (make-pipe-process :name "rexel-test" :noquery t))
          told)
      (unwind-protect
          (progn
            (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
            (process-put earlier :ssh (rexel--make-ssh :endpoint endpoint))
            (rexel--ssh-mark through endpoint)
            (rexel--ssh-stale other)
            (rexel--ssh-stale earlier)
            (should rexel--ssh-forwards)
            (rexel--ssh-stale through)
            (should-not rexel--ssh-forwards)
            (should (rexel-test--until (lambda () told)))
            (should (equal '("the ssh forward was stopped") told)))
        (mapc #'delete-process (list other through earlier))))))

(ert-deftest rexel-test-ssh-cannot-make-the-socket ()
  "ssh failing to make the socket fails the forward at once, with its words."
  (rexel-test--with-ssh
      (lambda (args)
        (let ((socket (car (split-string (cadr (member "-L" args)) ":"))))
          (format "echo 'unix_listener: cannot bind to path %s: Read-only file system' >&2; sleep 30"
                  socket)))
    (let ((endpoint "ssh://devbox/run/rex.sock")
          (start (float-time))
          told)
      (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
      (should (rexel-test--until (lambda () told)))
      (should (< (- (float-time) start) 5))
      (should (string-prefix-p "unix_listener: cannot bind" (car told)))
      (should-not rexel--ssh-forwards))))

(ert-deftest rexel-test-ssh-stale-spares-a-busy-link ()
  "While a connection through the same ssh is written to, ssh is left running."
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let ((endpoint "ssh://devbox/run/rex.sock")
          (silent (make-pipe-process :name "rexel-test" :noquery t))
          (busy (make-pipe-process :name "rexel-test" :noquery t)))
      (unwind-protect
          (progn
            (rexel--ssh-open endpoint #'ignore)
            (rexel--ssh-mark silent endpoint)
            (rexel--ssh-mark busy endpoint)
            (cl-letf (((symbol-function 'rexel--write-earliest)
                       (lambda (process) (eq process busy))))
              (rexel--ssh-stale silent))
            (should rexel--ssh-forwards)
            (rexel--ssh-stale silent)
            (should-not rexel--ssh-forwards))
        (mapc #'delete-process (list silent busy))))))

(ert-deftest rexel-test-ssh-waiters-run-apart ()
  "A waiter that fails does not keep the others from being told."
  (rexel-test--with-ssh (lambda (_args) "exit 255")
    (let ((endpoint "ssh://devbox/run/rex.sock")
          told)
      (rexel--ssh-open endpoint (lambda (_failure) (error "Broken waiter")))
      (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
      (let ((debug-on-error nil))
        (should (rexel-test--until (lambda () told)))))))

(ert-deftest rexel-test-ssh-socket-gone ()
  "A forward whose socket was removed is not used, and ssh is stopped."
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let ((endpoint "ssh://devbox/run/rex.sock"))
      (rexel--ssh-open endpoint #'ignore)
      (rexel-test--ssh-listen endpoint)
      (should (rexel-test--until (lambda () (rexel--ssh-address endpoint))))
      (delete-file (rexel--ssh-socket-file endpoint))
      (should-not (rexel--ssh-address endpoint))
      (should-not rexel--ssh-forwards))))

(ert-deftest rexel-test-ssh-find-script ()
  "The find script finds rex, prints the status after its line, and starts a server."
  (let* ((dir (make-temp-file "rexel-test-rex" t))
         (rex (expand-file-name "rex" dir))
         (running (expand-file-name "running" dir))
         (run (lambda (&rest args)
                (with-temp-buffer
                  (let ((default-directory (file-name-as-directory dir))
                        (process-environment
                         (append (list (concat "PATH=" dir ":/usr/bin:/bin")
                                       (concat "HOME=" dir))
                                 process-environment)))
                    (cons (apply #'call-process "sh" nil '(t nil) nil "-c"
                                 rexel--ssh-find-script "sh" args)
                          (buffer-string)))))))
    (unwind-protect
        (progn
          ;; Unless the Rex app has one.
          (unless (file-exists-p
                   "/Applications/Rex.app/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex")
            (should (equal '(127 . "") (funcall run))))
          (with-temp-file rex
            (insert "#!/bin/sh\n"
                    "case \"$*\" in\n"
                    (format "  *'server status'*) [ -e %s ] || exit 1; " running)
                    "printf '{\\n  \"endpoint\": \"unix:///run/rex.sock\"\\n}\\n' ;;\n"
                    (format "  *'server start'*) touch %s; echo started ;;\n" running)
                    "esac\n"))
          (set-file-modes rex #o755)
          (should (equal '(3 . "\nrexel-status\n") (funcall run)))
          (let ((process-environment (cons "REX_AUTOSTART=0" process-environment)))
            (should (equal 4 (car (funcall run "start")))))
          (should-not (file-exists-p running))
          (should (equal '(0 . "\nrexel-status\n{\n  \"endpoint\": \"unix:///run/rex.sock\"\n}\n")
                         (funcall run "start")))
          (should (file-exists-p running))
          (should (equal 0 (car (funcall run)))))
      (delete-directory dir t))))

(ert-deftest rexel-test-ssh-own-close-keeps-the-forward ()
  "Closing a connection that is still opening leaves ssh running."
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let ((endpoint "ssh://devbox/run/rex.sock")
          clients)
      (rexel--ssh-open endpoint #'ignore)
      ;; A server that takes connections and does not answer yet.
      (make-network-process
       :name "rexel-test-forward" :server t :family 'local
       :service (rexel--ssh-socket-file endpoint) :noquery t
       :log (lambda (_server client _message) (push client clients)))
      (should (rexel-test--until (lambda () (rexel--ssh-address endpoint))))
      (dolist (close (list #'websocket-close
                           (lambda (ws) (delete-process (websocket-conn ws)))))
        (setq clients nil)
        (let ((ws (rexel--ws-open endpoint "/api/data" "p" #'ignore #'ignore #'ignore)))
          (should (rexel-test--until (lambda () clients)))
          (funcall close ws)
          (accept-process-output nil 0.1)
          (should rexel--ssh-forwards))))))

(ert-deftest rexel-test-ssh-ws-open-dials-the-forward ()
  (rexel-test--with-ssh (lambda (_args) "sleep 30")
    (let ((endpoint "ssh://devbox/run/rex.sock")
          ws)
      (unwind-protect
          (progn
            (should-error (rexel--ws-open endpoint "/api/control" "p"
                                          #'ignore #'ignore #'ignore))
            (rexel--ssh-open endpoint #'ignore)
            (rexel-test--ssh-listen endpoint)
            (should (rexel-test--until (lambda () (rexel--ssh-address endpoint))))
            (setq ws (rexel--ws-open endpoint "/api/control" "p"
                                     #'ignore #'ignore #'ignore))
            (should (equal endpoint (rexel--ssh-endpoint (process-get (websocket-conn ws) :ssh))))
            ;; The listener closes it before the WebSocket opens, as ssh does
            ;; for a server that stopped.
            (should (rexel-test--until (lambda () (null rexel--ssh-forwards)))))
        (when ws
          (delete-process (websocket-conn ws)))))))


;;; Connections that are a command

(defconst rexel-test--pipe-status
  "{\"endpoint\": \"npipe:////./pipe/rex-S-1\"}"
  "The status of a server on Windows.")

(defconst rexel-test--dial-script
  (concat
   ;; The request ends with an empty line.
   "while IFS= read -r line; do case $line in \"$(printf '\\r')\"|'') break;; esac; done; "
   "printf 'Welcome to pc\\r\\n\\r\\nHTTP/1.1 101 Switching Protocols\\r\\nUpgrade: websocket\\r\\n"
   "Connection: Upgrade\\r\\nSec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\\r\\n"
   "Sec-WebSocket-Protocol: p\\r\\n\\r\\n\\201\\005hello'; exec sleep 30")
  "A script that opens a WebSocket as rex's dial-stdio does, and says hello.
A greeting of the login shell comes first.  It answers the key of
RFC 6455's example.")

(defmacro rexel-test--with-command (script &rest body)
  "Run BODY with an ssh:// host whose connections run the shell SCRIPT.
`endpoint' is its address."
  (declare (indent 1))
  `(rexel-test--with-ssh (lambda (_args) ,script)
     (cl-letf (((symbol-function 'rexel--unix-sockets-p) #'ignore)
               ((symbol-function 'websocket-genkey)
                (lambda () "dGhlIHNhbXBsZSBub25jZQ==")))
       (let ((endpoint "ssh://pc/run/rex.sock"))
         (rexel--ssh-open endpoint #'ignore)
         (unwind-protect
             (progn ,@body)
           (dolist (process (process-list))
             (when (process-get process :stderr)
               (delete-process process))))))))

(ert-deftest rexel-test-ssh-named-pipe ()
  "Connections to a server on a named pipe run rex on the host."
  (rexel-test--with-ssh
      (lambda (_args) (format "echo rexel-status; echo '%s'" rexel-test--pipe-status))
    (let ((endpoint "ssh://me@pc:2222")
          told)
      (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
      (should-not (rexel--ssh-address endpoint))
      (should (rexel-test--until (lambda () told)))
      (should (equal '(nil) told))
      (should (= 1 (length rexel-test--ssh-runs)))
      ;; TRAMP cannot use the shell of a host with Windows.
      (should-not (rexel--ssh-endpoint-prefix endpoint))
      (let ((command (rexel--ssh-address endpoint)))
        (should (equal "ssh" (car command)))
        (should (equal (list "ssh://me@pc:2222"
                             (format "sh -c '%s' sh" rexel--ssh-dial-script))
                       (cdr (member "--" command))))
        (dolist (option '("BatchMode=yes" "ClearAllForwardings=yes" "RemoteCommand=none"
                          "ControlPath=none"))
          (should (member option command))))
      (rexel--ssh-close endpoint)
      (should-not (rexel--ssh-address endpoint)))))

(ert-deftest rexel-test-ssh-without-sh ()
  "On a host without sh, as Windows, rex runs by its name."
  (pcase-dolist (`(,start ,answer ,rex ,failure ,commands)
                 `((nil nil ,(format "echo hi; echo '%s'" rexel-test--pipe-status) nil
                        ("rex __internal autostart-status --autostart=false 2>&1"))
                   (t nil ,(format "echo '%s'" rexel-test--pipe-status) nil
                      ("rex __internal autostart-status 2>&1"))
                   (nil nil "echo 'Error: rex server is not running'; echo more; exit 1"
                        "no Rex server runs on pc"
                        ("rex __internal autostart-status --autostart=false 2>&1"))
                   (ask t nil nil
                        ("rex __internal autostart-status --autostart=false 2>&1"
                         "rex __internal autostart-status 2>&1"))
                   (nil nil "printf \"'rex' is not recognized,\\r\\nor batch file.\\r\\n\"; exit 1"
                        "'rex' is not recognized,"
                        ("rex __internal autostart-status --autostart=false 2>&1"))))
    (let ((rexel-autostart-server start)
          (endpoint "ssh://pc")
          told)
      (rexel-test--with-ssh
          (lambda (args)
            (let ((command (car (last args))))
              (cond
               ;; What cmd.exe makes of the script can exit with any status.
               ((string-prefix-p "sh -c" command)
                "echo \"'sh' is not recognized\" >&2; exit 3")
               (rex)
               ((string-search "--autostart=false" command)
                "echo 'Error: rex server is not running'; exit 1")
               (t (format "echo '%s'" rexel-test--pipe-status)))))
        (cl-letf (((symbol-function 'rexel--prompt-later) #'funcall)
                  ((symbol-function 'y-or-n-p) (lambda (_prompt) answer)))
          (rexel--ssh-open endpoint (lambda (failure) (setq told (list failure))))
          (should (rexel-test--until (lambda () told)))
          (should (equal (list failure) told))
          (should (equal commands
                         (mapcar (lambda (args) (car (last args)))
                                 (cdr (reverse rexel-test--ssh-runs)))))
          (should (equal (unless failure "rex __internal dial-stdio --autostart=false")
                         (car (last (rexel--ssh-address endpoint))))))))))

(ert-deftest rexel-test-ssh-unreachable-host-is-asked-once ()
  (rexel-test--with-ssh (lambda (_args) "echo 'ssh: no route' >&2; exit 255")
    (let (told)
      (rexel--ssh-open "ssh://pc" (lambda (failure) (setq told (list failure))))
      (should (rexel-test--until (lambda () told)))
      (should (equal '("ssh: no route") told))
      (should (= 1 (length rexel-test--ssh-runs))))))

(ert-deftest rexel-test-ssh-without-unix-sockets ()
  "An Emacs without Unix sockets reaches a server's socket through rex."
  (cl-letf (((symbol-function 'rexel--unix-sockets-p) #'ignore))
    (rexel-test--with-ssh (lambda (_args) rexel-test--status-script)
      (let (told)
        (rexel--ssh-open "ssh://devbox" (lambda (failure) (setq told (list failure))))
        (should (rexel-test--until (lambda () told)))
        (should (equal '(nil) told))
        (should (equal "/ssh:devbox:" (rexel--ssh-endpoint-prefix "ssh://devbox")))
        (should (string-suffix-p " sh -S '/run/user/1000/rex/server x.sock'"
                                 (car (last (rexel--ssh-address "ssh://devbox")))))))
    ;; The command, run by the host's shell, hands rex the socket's path.
    (rexel-test--with-ssh (lambda (_args) "exit 1")
      (let* ((endpoint "ssh://devbox/run/it's%20$HOME.sock")
             (dir (make-temp-file "rexel-test-rex" t))
             (rex (expand-file-name "rex" dir)))
        (unwind-protect
            (progn
              (with-temp-file rex
                (insert "#!/bin/sh\nfor a in \"$@\"; do echo \"$a\"; done\n"))
              (set-file-modes rex #o755)
              (rexel--ssh-open endpoint #'ignore)
              (should-not rexel-test--ssh-runs)
              (let ((process-environment
                     (cons (concat "PATH=" dir ":/usr/bin:/bin") process-environment)))
                (with-temp-buffer
                  (call-process "sh" nil t nil "-c"
                                (car (last (rexel--ssh-address endpoint))))
                  (should (equal (concat "__internal\ndial-stdio\n--autostart=false\n"
                                         "-S\n/run/it's $HOME.sock\n")
                                 (buffer-string))))))
          (delete-directory dir t))))))

(ert-deftest rexel-test-pipe-address ()
  "This machine's server on a named pipe is reached through rex."
  (cl-letf (((symbol-function 'rexel--program) (lambda () "c:/rex.exe")))
    (should (equal '("c:/rex.exe" "__internal" "dial-stdio" "--autostart=false"
                     "-S" "npipe:////./pipe/rex-S-1")
                   (rexel--address "npipe:////./pipe/rex-S-1"))))
  (should (equal "/run/rex.sock" (rexel--address "/run/rex.sock")))
  (should-not (rexel--address "ssh://nowhere")))

(ert-deftest rexel-test-command-carries-a-websocket ()
  (rexel-test--with-command rexel-test--dial-script
    (let* ((default-directory "/nonexistent/")
           opened messages
           (ws (rexel--ws-open endpoint "/api/control" "p"
                               (lambda (_ws) (setq opened t))
                               (lambda (_ws frame)
                                 (push (websocket-frame-text frame) messages))
                               #'ignore))
           (process (websocket-conn ws)))
      (should (rexel-test--until (lambda () messages)))
      (should opened)
      (should (equal '("hello") messages))
      (should (eq (rexel--ssh-get endpoint) (process-get process :ssh)))
      ;; Its end closes the WebSocket at once.
      (let (closed)
        (setf (websocket-on-close ws) (lambda (_ws) (setq closed t)))
        (delete-process process)
        (should closed)))))

(ert-deftest rexel-test-command-failure-is-told ()
  "The last line a command writes says why the server cannot be reached."
  (pcase-dolist (`(,script ,timeout ,failure)
                 '(("echo first >&2; exec 0<&- 1>&-; (sleep 0.2; echo last >&2) & exit 1"
                    10 "last")
                   ("printf 'no newline' >&2; exit 1" 10 "no newline")
                   ;; A child of the command keeps its standard error open.
                   ("echo held >&2; sleep 8 0<&- 1>&- & exit 1" 0.3 "held")
                   ("echo 'slow login' >&2; exec sleep 30" 0.3 "slow login")))
    (rexel-test--with-command script
      (let ((rexel--ssh-timeout timeout)
            (rexel--conns nil)
            shown)
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args)
                     (when format (push (apply #'format-message format args) shown)))))
          (rexel--connect (list "pc" endpoint) #'ignore)
          (should (rexel-test--until
                   (lambda ()
                     (member (concat "rexel: cannot reach pc: " failure) shown))))
          (should-not rexel--conns)
          (should-not rexel--ssh-forwards))))))

(ert-deftest rexel-test-command-refused-is-told-once ()
  "A command that ends with its refusal closes its connection once."
  (rexel-test--with-command
      "printf 'HTTP/1.1 403 Forbidden\\r\\n\\r\\n'"
    (let* ((rexel--conns nil)
           states
           (rexel-connection-functions
            (list (lambda (_host state) (push state states)))))
      (cl-letf (((symbol-function 'message) #'ignore))
        (rexel--connect (list "pc" endpoint) #'ignore)
        ;; Emacs is busy until the command has exited.
        (call-process "sleep" nil nil nil "0.3")
        (should (rexel-test--until (lambda () states)))
        (let ((end (+ (float-time) 0.5)))
          (while (< (float-time) end)
            (accept-process-output nil 0.05)))
        (should (equal '(closed) states))))))

(ert-deftest rexel-test-command-that-cannot-start-is-told ()
  (rexel-test--with-command "exit"
    (let ((rexel--conns nil)
          shown)
      (cl-letf (((symbol-function 'rexel--open-command)
                 (lambda (&rest _) (error "Searching for program: ssh")))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (when format (push (apply #'format-message format args) shown)))))
        (rexel--ssh-close endpoint)
        (rexel--connect (list "pc" endpoint) #'ignore)
        (should (rexel-test--until
                 (lambda ()
                   (member "rexel: cannot reach pc: Searching for program: ssh"
                           shown))))))))

(ert-deftest rexel-test-command-output-is-read-at-once ()
  (let ((process-adaptive-read-buffering t)
        (before (process-list))
        (seen 'unset))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq seen process-adaptive-read-buffering)
                 (error "Stop"))))
      (should-error (rexel--open-command "rexel-test" '("true"))))
    (should-not seen)
    (should (equal before (process-list)))))

(ert-deftest rexel-test-command-pipe-holds-an-upload-message ()
  (let (size)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq size (symbol-value 'w32-pipe-buffer-size))
                 (error "Stop"))))
      (should-error (rexel--open-command "rexel-test" '("true"))))
    (should (> size (length (rexel--binary-frame
                             (make-string rexel--upload-chunk-bytes ?x)))))))

(ert-deftest rexel-test-command-is-forgotten-with-its-last-connection ()
  "One failed connection of several does not lose the way to the server."
  (rexel-test--with-command "exit 1"
    (let ((one (make-pipe-process :name "rexel-test" :noquery t))
          (two (make-pipe-process :name "rexel-test" :noquery t)))
      (unwind-protect
          (progn
            (rexel--ssh-mark one endpoint)
            (rexel--ssh-mark two endpoint)
            (rexel--ssh-stale one)
            (should (rexel--ssh-address endpoint))
            (delete-process one)
            (rexel--ssh-stale two)
            (should-not (rexel--ssh-address endpoint)))
        (mapc #'delete-process (list one two))))))

(ert-deftest rexel-test-leave-servers-waits-for-a-command ()
  "An exiting Emacs leaves rex the time to pass on the close frame."
  (let* ((ws (rexel-test--ws))
         (rexel--conns (list (rexel--make-conn :ws ws)))
         (rexel--exit-timeout 0.2)
         (start (float-time)))
    (process-put (websocket-conn ws) :stderr t)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string) #'ignore))
          (rexel--leave-servers)
          (should (<= 0.2 (- (float-time) start))))
      (rexel-test--ws-delete ws))))


;;; Dialling

(ert-deftest rexel-test-dial-waits-for-ssh ()
  "An ssh:// endpoint is dialled once forwarded, the next one if it is not."
  (let ((conn (rexel--make-conn :endpoints (list "ssh://devbox" "b") :host "devbox"))
        (rexel--conns nil)
        dialled closed opened ready)
    (rexel-test--with-dials dialled
      (cl-letf (((symbol-function 'rexel--ssh-open)
                 (lambda (endpoint callback) (push (cons endpoint callback) opened)))
                ((symbol-function 'rexel--ssh-address)
                 (lambda (endpoint) (and (member endpoint ready) "/tmp/forward.sock"))))
        (should (rexel--dial conn))
        (should-not dialled)
        (should (equal "ssh://devbox" (rexel--conn-forwarding conn)))
        (should (equal '("b") (rexel--conn-untried conn)))
        ;; A connect meanwhile waits for the same dial.
        (push conn rexel--conns)
        (let ((inhibit-message t))
          (rexel--connect (cons "devbox" (rexel--conn-endpoints conn)) #'ignore))
        (should (= 1 (length opened)))
        (should-not (rexel--conn-timer conn))
        (setq ready '("ssh://devbox"))
        (funcall (cdar opened) nil)
        (should (equal '("ssh://devbox") (mapcar #'car dialled)))
        (should-not (rexel--conn-forwarding conn))
        (should (equal '("b") (rexel--conn-untried conn)))
        ;; Not forwarded, the next endpoint is dialled.
        (setq ready nil dialled nil opened nil)
        (rexel--dial conn)
        (funcall (cdar opened) "ssh: no route")
        (should (equal '("b") (mapcar #'car dialled)))
        (should (equal "ssh: no route" (rexel--conn-failure conn)))
        (should-not closed)
        ;; With none left, the dial ends.
        (setf (rexel--conn-endpoints conn) (list "ssh://devbox"))
        (setq opened nil)
        (rexel--dial conn)
        (funcall (cdar opened) "ssh: no route")
        (should closed)
        ;; A forward that ends unasked is ignored once the dial moved on.
        (setq closed nil)
        (funcall (cdar opened) "ssh: no route")
        (should-not closed)))))

(ert-deftest rexel-test-fail-waiters-says-why ()
  (let ((conn (rexel--make-conn :host "devbox" :on-ready (list #'ignore)
                                :failure "ssh: no route"))
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args) (push (apply #'format format args) messages))))
      (should (rexel--fail-waiters conn)))
    (should (equal '("rexel: cannot reach devbox: ssh: no route") messages))
    (should-not (rexel--conn-failure conn))))

(ert-deftest rexel-test-welcome-stops-other-forwards ()
  "Once an endpoint answers, ssh stops forwarding the others."
  (let ((conn (rexel--make-conn :endpoints (list "ssh://a" "ssh://b" "c")
                                :endpoint "ssh://b" :failure "old"))
        stopped)
    (cl-letf (((symbol-function 'rexel--ssh-close)
               (lambda (endpoint) (push endpoint stopped)))
              ((symbol-function 'rexel--declare-actions) #'ignore))
      (rexel--on-control-message
       conn (format "{\"type\":\"welcome\",\"protocol\":\"rex.control.v1\",\"api_revision\":%d}"
                    rexel--api-revision)))
    (should (equal '("ssh://a" "c") (reverse stopped)))
    (should-not (rexel--conn-failure conn))))

(ert-deftest rexel-test-forgotten-conn-stops-forwards ()
  (let* ((conn (rexel--make-conn :endpoints (list "ssh://a" "b")))
         (rexel--conns (list conn))
         stopped)
    (cl-letf (((symbol-function 'rexel--ssh-close)
               (lambda (endpoint) (push endpoint stopped))))
      (rexel--forget-conn conn))
    (should-not rexel--conns)
    (should (equal '("ssh://a" "b") (reverse stopped)))))

(ert-deftest rexel-test-shared-forward-stays ()
  "A forward another connection uses or waits for is not stopped."
  (let* ((conn (rexel--make-conn :endpoints (list "ssh://a" "ssh://b" "ssh://c")
                                 :endpoint "ssh://c"))
         (rexel--conns (list conn
                             (rexel--make-conn :endpoint "ssh://a")
                             (rexel--make-conn :forwarding "ssh://b")))
         stopped)
    (cl-letf (((symbol-function 'rexel--ssh-close)
               (lambda (endpoint) (push endpoint stopped)))
              ((symbol-function 'rexel--declare-actions) #'ignore))
      (rexel--on-control-message
       conn (format "{\"type\":\"welcome\",\"protocol\":\"rex.control.v1\",\"api_revision\":%d}"
                    rexel--api-revision))
      (should-not stopped)
      (rexel--forget-conn conn))
    (should (equal '("ssh://c") stopped))))

(ert-deftest rexel-test-resume-waits-for-ssh ()
  "A stream that dropped while ssh forwards nothing resumes once it does."
  (rexel-test--with-fake-conn _sent
    (let (opened waiting closed (ready nil))
      (setf (rexel--conn-endpoint rexel--conn) "ssh://devbox")
      (cl-letf (((symbol-function 'rexel--ssh-address)
                 (lambda (_endpoint) ready))
                ((symbol-function 'rexel--ssh-open)
                 (lambda (endpoint callback) (push (cons endpoint callback) waiting)))
                ((symbol-function 'rexel--open-stream)
                 (lambda (hello) (push hello opened)))
                ((symbol-function 'rexel--on-data-close)
                 (lambda (_buf _stream) (setq closed t))))
        (setq rexel--stream (rexel--make-stream :token (make-string 16 ?t) :received 5)
              rexel--data-state 'live)
        (rexel--resume-stream)
        (should (eq 'welcome rexel--data-state))
        (should (eq 'live (rexel--stream-resume rexel--stream)))
        (should-not opened)
        (should (equal "ssh://devbox" (caar waiting)))
        (setq ready "/tmp/forward.sock")
        (funcall (cdar waiting) nil)
        (should (equal (list (concat "\x02" (make-string 16 ?t)
                                     (bindat-pack (bindat-type uintr 64) 5)))
                       opened))
        ;; ssh failed, but the connection is back through another endpoint.
        (setq opened nil waiting nil ready nil)
        (rexel--send-resume)
        (setf (rexel--conn-endpoint rexel--conn) "https://devbox")
        (funcall (cdar waiting) "ssh: no route")
        (should (= 1 (length opened)))
        (should-not closed)
        ;; ssh failed and nothing else answered.
        (setf (rexel--conn-endpoint rexel--conn) "ssh://devbox")
        (setq waiting nil)
        (rexel--send-resume)
        (funcall (cdar waiting) "ssh: no route")
        (should closed)
        ;; A stream replaced meanwhile is left alone.
        (setq closed nil waiting nil)
        (rexel--send-resume)
        (setq rexel--stream (rexel--make-stream))
        (funcall (cdar waiting) "ssh: no route")
        (should-not closed)))))

(ert-deftest rexel-test-probe-of-an-ended-connection ()
  "A probe that finds its connection ended meanwhile stops no ssh."
  (let* ((ws (rexel-test--ws 'open 1))
         (process (websocket-conn ws))
         stale)
    (process-put process :ssh (rexel--make-ssh))
    (unwind-protect
        (cl-letf (((symbol-function 'websocket-send) #'ignore)
                  ((symbol-function 'rexel--ssh-stale)
                   (lambda (_process) (setq stale t)))
                  ((symbol-function 'accept-process-output)
                   (lambda (process &rest _) (delete-process process))))
          (rexel--probe ws)
          (timer-event-handler (process-get process :probe))
          (should-not stale))
      (rexel-test--ws-delete ws))))

(ert-deftest rexel-test-leave-servers-stops-ssh-after-the-close ()
  "ssh runs until the server closed the connection, or the exit timeout."
  (let* ((ws (rexel-test--ws))
         (rexel--conns (list (rexel--make-conn :ws ws)))
         (rexel--exit-timeout 0.2)
         order)
    (process-put (websocket-conn ws) :ssh (rexel--make-ssh))
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (&rest _) (push 'close-frame order)))
                  ((symbol-function 'rexel--ssh-close-all)
                   (lambda () (push 'ssh order))))
          (let ((start (float-time)))
            (rexel--leave-servers)
            (should (<= 0.2 (- (float-time) start))))
          (should (equal '(close-frame ssh) (reverse order))))
      (rexel-test--ws-delete ws))
    ;; Once the server has closed the connection, ssh stops at once.
    (let* ((ws (rexel-test--ws))
           (rexel--conns (list (rexel--make-conn :ws ws)))
           (rexel--exit-timeout 5))
      (process-put (websocket-conn ws) :ssh (rexel--make-ssh))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (process _string) (delete-process process)))
                ((symbol-function 'rexel--ssh-close-all) #'ignore))
        (let ((start (float-time)))
          (rexel--leave-servers)
          (should (> 1 (- (float-time) start))))))))

(provide 'rexel-ssh-test)
;;; rexel-ssh-test.el ends here
