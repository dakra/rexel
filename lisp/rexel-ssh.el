;;; rexel-ssh.el --- Rex servers reached over ssh for rexel -*- lexical-binding: t; -*-

;; Author: Daniel Kraus <daniel@kraus.my>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A server at an ssh:// address, ssh://[USER@]HOST[:PORT][/SOCKET], is
;; reached through ssh, which forwards the server's Unix socket SOCKET
;; to one on this machine; every connection to the server dials that
;; one.  Without SOCKET, rex on the host tells the socket of the user's
;; server, and starts the server as `rexel-autostart-server' allows.
;; Where ssh cannot forward, as to the named pipe of a server on Windows
;; and to an Emacs without Unix sockets, each connection is an ssh of its
;; own instead, running `rex __internal dial-stdio' on the host.
;; A TRAMP directory of a method that runs ssh names such an address
;; too.  rexel.el loads this file.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)

(defvar rexel-autostart-server)
(defvar rexel--connect-timeout)

(declare-function rexel--parse-json "rexel" (string))
(declare-function rexel--normalize-endpoint "rexel" (address))
(declare-function rexel--unix-sockets-p "rexel" ())
(declare-function rexel--pipe-endpoint-p "rexel" (endpoint))
(declare-function rexel--stderr-pipe "rexel" (name on-line on-end))
(declare-function rexel--prompt-later "rexel" (function))
(declare-function rexel--write-earliest "rexel" (process))

(cl-defstruct (rexel--ssh (:constructor rexel--make-ssh))
  "The ssh forward of the server at the ssh:// ENDPOINT.
SOCKET is the Unix socket on this machine that ssh forwards to the
server's.  COMMAND is non-nil if nothing is forwarded: the ssh command
each connection runs, whose standard streams lead to the server.
PROCESS is the ssh process: first the one finding the server, if the
endpoint names no socket, then the forward.  READY is non-nil once ssh has
made SOCKET, or COMMAND is known.  WAITERS are the functions to call then
with nil, or with a message saying why that failed.  ERROR is the last line
ssh wrote to its standard error.  TIMER is the timer of the process's
deadline.  PIPE is non-nil if the server listens on a named pipe, as on
Windows."
  endpoint socket command process ready waiters error timer pipe)

(defvar rexel--ssh-forwards nil
  "Alist from an ssh:// endpoint to its `rexel--ssh'.")

(defvar rexel--ssh-directory nil
  "Directory of this Emacs's forwarded sockets, once made.")

(defvar rexel--ssh-timeout 30
  "Seconds each ssh run has, to find a server or to forward its socket.
A connection that is a command has as long to open.")

(defconst rexel--ssh-options
  '("-T" "-o" "BatchMode=yes" "-o" "ControlMaster=no" "-o" "ControlPath=none"
    "-o" "ServerAliveInterval=15" "-o" "ServerAliveCountMax=3")
  "Options of every ssh run: it asks nothing and has a connection of its own.")

(defconst rexel--ssh-rex-script
  (concat "r=$(command -v rex) || r=$HOME/.local/bin/rex; "
          "[ -x \"$r\" ] || r=\"/Applications/Rex.app/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex\"; "
          "[ -x \"$r\" ] || exit 127; ")
  "Start of a shell script that finds rex, as $r, or exits with 127.")

(defconst rexel--ssh-dial-script
  (concat rexel--ssh-rex-script
          "exec \"$r\" __internal dial-stdio --autostart=false \"$@\"")
  "Shell script joining its standard streams to the user's Rex server.
Its arguments go to rex.")

(defconst rexel--ssh-find-script
  (concat rexel--ssh-rex-script
          "printf \"\\nrexel-status\\n\"; "
          "s() { \"$r\" --autostart=false server status --json 2>/dev/null; }; "
          "s && exit; "
          "case \"${REX_AUTOSTART-}\" in \"\"|1|t|T|true|TRUE|True) ;; *) exit 4;; esac; "
          "[ \"$1\" = start ] || exit 3; "
          "\"$r\" server start >&2 && s")
  "Shell script printing the status of the user's Rex server as JSON.
The JSON follows a line rexel-status, as the shell's startup files can
print before it.  A host without sh prints no such line, whatever its
shell makes of the script.  With the argument start the script starts the
server when none runs.  It exits with 127 when it finds no rex, with 3 when
no server runs and with 4 when REX_AUTOSTART is off as well.")

(defconst rexel--ssh-tramp-methods '("ssh" "sshx" "scp" "scpx" "rsync")
  "TRAMP methods whose files are reached over ssh.")


;;; Addresses

(defun rexel--ssh-endpoint-p (endpoint)
  "Return non-nil if ENDPOINT is an ssh:// URL."
  (string-prefix-p "ssh://" endpoint))

(defun rexel--ssh-split (endpoint)
  "Return (DESTINATION . SOCKET) of the ssh:// ENDPOINT.
DESTINATION is the URL without the socket path, SOCKET the path or nil."
  (string-match "\\`\\(ssh://[^/]*\\)\\(/.*\\)?\\'" endpoint)
  (cons (match-string 1 endpoint)
        (when-let* ((path (match-string 2 endpoint)))
          (url-unhex-string path))))

(defun rexel--ssh-name (destination)
  "Return the ssh DESTINATION as it is named in messages."
  (string-remove-prefix "ssh://" destination))

(defun rexel--ssh-tramp-endpoint (file)
  "Return the ssh:// endpoint of the machine the TRAMP FILE is on, or nil.
It is nil unless FILE has a method of `rexel--ssh-tramp-methods' and no hops."
  (let ((host (file-remote-p file 'host)))
    (when (and (member (file-remote-p file 'method) rexel--ssh-tramp-methods)
               ;; Emacs 29 leaves the hops out of the prefix.
               (not (string-search "|" (concat (file-remote-p file)
                                               (file-remote-p file 'hop))))
               host (not (string-empty-p host)))
      (let ((user (file-remote-p file 'user))
            (port (and (string-match "#\\(.+\\)\\'" host) (match-string 1 host)))
            (name (replace-regexp-in-string "#.*\\'" "" host)))
        (concat "ssh://" (and user (concat user "@"))
                (if (string-search ":" name) (format "[%s]" name) name)
                (and port (concat ":" port)))))))

(defun rexel--ssh-endpoint-prefix (endpoint)
  "Return the /ssh: TRAMP prefix of the machine at ENDPOINT, or nil.
It is nil unless ENDPOINT is an ssh:// URL, and for a host with Windows,
which has no shell TRAMP can use."
  (when (and (rexel--ssh-endpoint-p endpoint)
             (not (when-let* ((ssh (rexel--ssh-get endpoint)))
                    (rexel--ssh-pipe ssh))))
    (let ((url (url-generic-parse-url endpoint)))
      (format "/ssh:%s%s%s:"
              (if-let* ((user (url-user url))) (concat user "@") "")
              (url-host url)
              (if-let* ((port (url-portspec url))) (format "#%d" port) "")))))


;;; Forwards

(defun rexel--ssh-socket-file (endpoint)
  "Return the path of the socket ssh forwards for ENDPOINT on this machine.
The sockets are in a directory of this Emacs's own."
  (unless (and rexel--ssh-directory (file-directory-p rexel--ssh-directory))
    (setq rexel--ssh-directory
          (with-file-modes #o700 (make-temp-file "rexel-ssh-" t))))
  (expand-file-name (concat (substring (md5 endpoint) 0 16) ".sock")
                    rexel--ssh-directory))

(defun rexel--ssh-get (endpoint)
  "Return the forward of ENDPOINT, or nil."
  (alist-get endpoint rexel--ssh-forwards nil nil #'equal))

(defun rexel--ssh-current-p (ssh)
  "Return non-nil if SSH is the forward of its endpoint."
  (eq ssh (rexel--ssh-get (rexel--ssh-endpoint ssh))))

(defun rexel--ssh-address (endpoint)
  "Return what a connection to the ssh:// ENDPOINT opens.
It is the socket ssh forwards, or the command that leads to the server, a
list, and nil until ssh is ready.  A forward whose ssh ended or whose
socket is gone is forgotten."
  (when-let* ((ssh (rexel--ssh-get endpoint))
              ((rexel--ssh-ready ssh)))
    (cond ((rexel--ssh-command ssh))
          ((and (process-live-p (rexel--ssh-process ssh))
                (file-exists-p (rexel--ssh-socket ssh)))
           (rexel--ssh-socket ssh))
          (t (rexel--ssh-finish ssh "the ssh forward ended")
             nil))))

(defun rexel--ssh-open (endpoint callback)
  "Call CALLBACK once `rexel--ssh-address' has an address for ENDPOINT.
ssh is started unless it runs.  CALLBACK runs from a timer, with nil, or
with a message saying why the server cannot be reached."
  (let ((ssh (rexel--ssh-get endpoint)))
    (cond
     ((null ssh)
      (setq ssh (rexel--make-ssh :endpoint endpoint :waiters (list callback)
                                 :socket (rexel--ssh-socket-file endpoint)))
      (push (cons endpoint ssh) rexel--ssh-forwards)
      (pcase-let ((`(,destination . ,path) (rexel--ssh-split endpoint)))
        (if path
            (rexel--ssh-reach ssh destination path)
          (rexel--ssh-find ssh destination rexel-autostart-server))))
     ((rexel--ssh-ready ssh) (run-at-time 0 nil callback nil))
     (t (push callback (rexel--ssh-waiters ssh))))))

(defun rexel--ssh-args (&rest args)
  "Return the arguments of an ssh run with ARGS."
  (append rexel--ssh-options
          (list "-o" (format "ConnectTimeout=%d" rexel--connect-timeout))
          args))

(defun rexel--ssh-remote-args (destination command)
  "Return the arguments of an ssh running COMMAND on DESTINATION."
  (rexel--ssh-args "-o" "ClearAllForwardings=yes" "-o" "ForwardAgent=no"
                   "-o" "RemoteCommand=none" "--" destination command))

(defun rexel--ssh-run (ssh destination args on-exit)
  "Run ssh with ARGS as the process of the forward SSH.
Call ON-EXIT with its exit status and output.  Each line ssh writes to its
standard error becomes SSH's ERROR in turn.  The process has
`rexel--ssh-timeout' seconds to reach DESTINATION and do its part, and
a process that cannot start fails the forward."
  (setf (rexel--ssh-error ssh) nil
        (rexel--ssh-timer ssh)
        (run-at-time rexel--ssh-timeout nil
                     (lambda ()
                       (rexel--ssh-finish
                        ssh (format "ssh to %s timed out%s" (rexel--ssh-name destination)
                                    (if-let* ((line (rexel--ssh-error ssh)))
                                        (concat ": " line)
                                      ""))))))
  (let ((default-directory temporary-file-directory)
        (out nil) (done nil) proc err)
    (let ((finish
           (lambda (&rest _)
             ;; ssh can exit before or after its standard error ends.
             (when (and proc (not done)
                        (not (process-live-p proc)) (not (process-live-p err)))
               (setq done t)
               (cancel-timer (rexel--ssh-timer ssh))
               (delete-process err)
               (when (rexel--ssh-current-p ssh)
                 (funcall on-exit (process-exit-status proc)
                          (apply #'concat (nreverse out))))))))
      (condition-case e
          (setq err (rexel--stderr-pipe
                     "rexel ssh stderr"
                     (lambda (line)
                       (setf (rexel--ssh-error ssh) line)
                       ;; ssh cannot make the socket.
                       (when (and (not (rexel--ssh-ready ssh))
                                  (string-search (rexel--ssh-socket ssh) line))
                         (rexel--ssh-finish ssh line)))
                     finish)
                proc (make-process
                      :name "rexel ssh" :command (cons "ssh" args)
                      :connection-type 'pipe :noquery t :coding 'utf-8 :stderr err
                      :filter (lambda (_ text) (push text out))
                      :sentinel finish))
        (error (when err (delete-process err))
               (rexel--ssh-finish ssh (error-message-string e))))
      (setf (rexel--ssh-process ssh) proc))))

(defun rexel--ssh-failure (ssh status destination)
  "Return why SSH's process to DESTINATION exited with STATUS."
  (or (rexel--ssh-error ssh)
      (format "ssh to %s exited with status %d" (rexel--ssh-name destination) status)))

(defun rexel--ssh-find (ssh destination start &optional plain)
  "Find the user's server on DESTINATION, then have connections reach it.
SSH is the forward.  START, a value of `rexel-autostart-server',
says whether to start the server if none runs.  A host without sh, as
Windows, is asked once more with PLAIN, which runs rex by its name."
  (when (rexel--ssh-current-p ssh)
    (let ((name (rexel--ssh-name destination)))
      (rexel--ssh-run
       ssh destination
       (rexel--ssh-remote-args
        destination
        (if plain
            (format "rex __internal autostart-status%s 2>&1"
                    (if (eq start t) "" " --autostart=false"))
          (format "sh -c '%s' sh%s" rexel--ssh-find-script
                  (if (eq start t) " start" ""))))
       (lambda (status output)
         (let* ((json (and (string-match (if plain "^{" "^rexel-status\n") output)
                           (substring output (if plain (match-beginning 0) (match-end 0)))))
                (endpoint (and json (eql status 0)
                               (ignore-errors
                                 (alist-get 'endpoint (rexel--parse-json json)))))
                (socket (rexel--normalize-endpoint endpoint)))
           (when (and plain (string-search "server is not running" output))
             (setq status 3))
           (cond
            ((and socket (file-name-absolute-p socket))
             (rexel--ssh-reach ssh destination socket))
            ((rexel--pipe-endpoint-p endpoint)
             (setf (rexel--ssh-pipe ssh) t)
             (rexel--ssh-run-rex ssh destination nil plain))
            ((not (or json plain (eql status 255)))
             (rexel--ssh-find ssh destination start t))
            ((and (eql status 3) (eq start 'ask))
             (rexel--prompt-later
              (lambda ()
                (let (yes)
                  (unwind-protect
                      (setq yes (y-or-n-p
                                 (format "No Rex server runs on %s.  Start one? "
                                         name)))
                    (if yes
                        (rexel--ssh-find ssh destination t plain)
                      (rexel--ssh-finish
                       ssh (format "no Rex server runs on %s" name))))))))
            (t (rexel--ssh-finish
                ssh (pcase status
                      (0 (format "the Rex server on %s has no Unix socket or named pipe"
                                 name))
                      (3 (format "no Rex server runs on %s" name))
                      (4 (format "no Rex server runs on %s, and REX_AUTOSTART is off there"
                                 name))
                      (127 (format "rex is not installed on %s" name))
                      ;; The first line of a shell's error names rex.
                      (_ (or (and plain (car (split-string output "[\r\n]+" t)))
                             (rexel--ssh-failure ssh status destination)))))))))))))

(defun rexel--ssh-reach (ssh destination path)
  "Have the connections of SSH reach the server at the socket PATH on DESTINATION.
ssh forwards the socket, if Emacs can open the forwarded one."
  (if (rexel--unix-sockets-p)
      (rexel--ssh-forward ssh destination path)
    (rexel--ssh-run-rex ssh destination path)))

(defun rexel--ssh-run-rex (ssh destination &optional path plain)
  "Have each connection of SSH run rex on DESTINATION, joined to a server.
That is the server at the socket PATH, by default the user's.  PLAIN is
as for `rexel--ssh-find'."
  (setf (rexel--ssh-command ssh)
        (cons "ssh"
              (rexel--ssh-remote-args
               destination
               (if plain
                   "rex __internal dial-stdio --autostart=false"
                 (format "sh -c '%s' sh%s" rexel--ssh-dial-script
                         (if path
                             (format " -S '%s'" (string-replace "'" "'\\''" path))
                           ""))))))
  (rexel--ssh-finish ssh nil))

(defun rexel--ssh-forward (ssh destination path)
  "Have ssh forward SSH's socket to the socket PATH on DESTINATION.
The forward SSH is ready once ssh has logged in and made the socket."
  (let ((socket (rexel--ssh-socket ssh))
        timer)
    (ignore-errors (delete-file socket))
    (rexel--ssh-run
     ssh destination
     ;; The forwards of the user's ssh configuration may fail.
     (rexel--ssh-args "-N" "-o" "ExitOnForwardFailure=no"
                      "-o" "StreamLocalBindUnlink=yes"
                      "-o" "StreamLocalBindMask=0177" "-L" (concat socket ":" path)
                      "--" destination)
     (lambda (status _output)
       (rexel--ssh-finish ssh (rexel--ssh-failure ssh status destination))))
    ;; ssh -N closes its standard output once it has logged in, and before
    ;; Emacs 31 a pipe at end of file keeps Emacs busy (Bug#79436).
    (when-let* ((process (rexel--ssh-process ssh)))
      (set-process-filter process t))
    (setq timer (run-at-time 0.05 0.05
                             (lambda ()
                               (cond ((not (rexel--ssh-current-p ssh))
                                      (cancel-timer timer))
                                     ((file-exists-p socket)
                                      (cancel-timer timer)
                                      (rexel--ssh-finish ssh nil))))))))

(defun rexel--ssh-finish (ssh failure)
  "Tell the waiters of the forward SSH that it is ready, or FAILURE.
With FAILURE, a message, the forward is forgotten and its ssh stopped.
Do nothing unless SSH is still its endpoint's forward."
  (when (rexel--ssh-current-p ssh)
    (when-let* ((timer (rexel--ssh-timer ssh)))
      (cancel-timer timer))
    (if (not failure)
        (setf (rexel--ssh-ready ssh) t)
      (setq rexel--ssh-forwards (cl-remove ssh rexel--ssh-forwards :key #'cdr))
      (when-let* ((process (rexel--ssh-process ssh)))
        (delete-process process))
      (ignore-errors (delete-file (rexel--ssh-socket ssh))))
    (dolist (waiter (nreverse (cl-shiftf (rexel--ssh-waiters ssh) nil)))
      (run-at-time 0 nil waiter failure))))

(defun rexel--ssh-close (endpoint)
  "Stop ssh forwarding the socket of the server at ENDPOINT, if it does."
  (when-let* ((ssh (rexel--ssh-get endpoint)))
    (rexel--ssh-finish ssh "the ssh forward was stopped")))

(defun rexel--ssh-mark (process endpoint)
  "Note on the connection PROCESS that it goes through ENDPOINT's forward."
  (process-put process :ssh (rexel--ssh-get endpoint)))

(defun rexel--ssh-stale (through)
  "Stop the ssh forward a connection went through, if it still runs.
THROUGH is the connection's process, or the forward itself, or nil for
none.  It is left running while a connection through it is written to.
Without a forward, the way to the server is forgotten once no other
connection uses it, and the next dial looks for the server again."
  (let ((ssh (if (processp through) (process-get through :ssh) through)))
    (when (and ssh (rexel--ssh-current-p ssh)
               (not (cl-some (lambda (other)
                               (and (eq ssh (process-get other :ssh))
                                    (process-live-p other)
                                    (if (rexel--ssh-command ssh)
                                        (not (eq other through))
                                      ;; The connections through a forward
                                      ;; share one link: the silence can be
                                      ;; that write's bytes going first.
                                      (rexel--write-earliest other))))
                             (process-list))))
      (rexel--ssh-finish ssh "the ssh forward was stopped"))))

(defun rexel--ssh-close-all ()
  "Stop every ssh forward and remove their sockets, for an exiting Emacs."
  (mapc #'rexel--ssh-close (mapcar #'car rexel--ssh-forwards))
  (when rexel--ssh-directory
    (ignore-errors (delete-directory rexel--ssh-directory t))))

(provide 'rexel-ssh)
;;; rexel-ssh.el ends here
