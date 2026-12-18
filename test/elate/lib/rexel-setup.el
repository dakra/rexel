;;; rexel-setup.el --- Shared elate startup for rexel scenarios -*- lexical-binding: t; -*-

;; Loaded from a scenario's session.eval_file.  Puts rexel from this
;; checkout and its dependencies on the load-path and defines the helpers
;; the scenarios call.  The sandbox's HOME is not the user's, so everything
;; that lives there is found from the real home or from REXEL_ELATE_*
;; environment variables.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst rexel-elate-home
  (file-name-as-directory (expand-file-name (concat "~" (user-real-login-name))))
  "The user's home directory, which the sandbox's HOME hides.")

(defun rexel-elate--dir (env &rest candidates)
  "Return the directory named by the variable ENV, else the first of CANDIDATES.
CANDIDATES are relative to `rexel-elate-home'; the last one is returned
when none exists."
  (or (getenv env)
      (let ((dirs (mapcar (lambda (c) (expand-file-name c rexel-elate-home))
                          candidates)))
        (or (seq-find #'file-directory-p dirs) (car (last dirs))))))

(let* ((here (file-name-directory (or load-file-name buffer-file-name)))
       (repo (expand-file-name "../../../" here))
       (ghostel (rexel-elate--dir "REXEL_ELATE_GHOSTEL"
                                  ".emacs.d/lib/ghostel" ".cache/ghostel"))
       (compat (rexel-elate--dir "REXEL_ELATE_COMPAT" ".emacs.d/lib/compat")))
  (when (file-directory-p compat)
    (add-to-list 'load-path compat))
  (add-to-list 'load-path (rexel-elate--dir "REXEL_ELATE_WEBSOCKET"
                                            ".emacs.d/lib/websocket"
                                            ".cache/emacs-websocket"))
  (add-to-list 'load-path (expand-file-name "lisp" ghostel))
  (add-to-list 'load-path (expand-file-name "lisp" repo))
  (setq ghostel-module-directory ghostel))

(setq load-prefer-newer t
      ring-bell-function 'ignore
      use-short-answers t
      vc-handled-backends nil)

(require 'ghostel)
(require 'rexel)

(defvar rexel-elate-sock
  (or (getenv "REXEL_ELATE_SOCK")
      (if (eq system-type 'darwin)
          (expand-file-name "Library/Application Support/rex/server.sock"
                            rexel-elate-home)
        (format "/run/user/%d/rex/server.sock" (user-real-uid))))
  "Socket of the Rex server the scenarios run against.")

(defvar rexel-elate-label
  (format "%s-%d" (or (getenv "REXEL_ELATE_LABEL") "rexel-elate") (emacs-pid))
  "Label of the session a scenario creates, and prefix of its other ones.")

(defvar rexel-elate-relay-sock
  (format "/tmp/%s.sock" rexel-elate-label)
  "Socket the `unix' relay listens on.")

(defvar rexel-elate-port nil
  "Port the `tcp' relay listens on, chosen when it first starts.")

(defvar rexel-elate-hosts nil
  "The hosts `rexel--hosts' returns in the sandbox.")

;; Host discovery asks the rex program, which looks under HOME.
(advice-add 'rexel--hosts :override (lambda () rexel-elate-hosts))


;;; Hosts and relays

(defun rexel-elate--free-port ()
  "Return a TCP port nothing listens on."
  (let* ((server (make-network-process :name "rexel-elate-port" :server t
                                       :host "127.0.0.1" :service t
                                       :family 'ipv4 :noquery t))
         (port (process-contact server :service)))
    (delete-process server)
    port))

(defun rexel-elate--listen (kind)
  "Return the socat address the relay of KIND, `unix' or `tcp', listens on."
  (pcase kind
    ('unix (format "UNIX-LISTEN:%s,fork,backlog=64" rexel-elate-relay-sock))
    ('tcp (format "TCP-LISTEN:%d,bind=127.0.0.1,reuseaddr,fork,backlog=64"
                  (or rexel-elate-port
                      (setq rexel-elate-port (rexel-elate--free-port)))))))

(defvar rexel-elate--relays nil
  "Alist of relay kind and the socat process listening for it.")

(defun rexel-elate--relay-name (kind)
  "Return the name the relay of KIND runs under.
It is on the command line of the relay and of the children carrying its
connections, for pgrep and pkill."
  (format "%s-%s" rexel-elate-label kind))

(defvar rexel-elate--ssh-dir nil
  "Directory of the stand-in for ssh, once written.")

(defun rexel-elate--ssh-down ()
  "Return the file that makes the stand-in for ssh fail while it exists."
  (expand-file-name "down" rexel-elate--ssh-dir))

(defun rexel-elate--ssh-kind-p (kind)
  "Return non-nil if hosts of KIND are reached through the stand-in for ssh."
  (memq kind '(ssh pipe)))

(defun rexel-elate--fake-ssh (kind)
  "Put a stand-in for ssh first on `exec-path'.
It forwards a socket to this machine's server with a socat relay named
as that of `ssh', and runs a remote command here, under the user's real
HOME and with rex on the PATH.  With KIND `pipe' the host is as one with
Windows: it has no sh, its server names a pipe, and a connection is a
socat named as the relay of `pipe' that runs rex.  While
`rexel-elate--ssh-down' exists, it fails as an unreachable host does."
  (unless rexel-elate--ssh-dir
    (setq rexel-elate--ssh-dir (make-temp-file "rexel-elate-ssh" t))
    (let ((ssh (expand-file-name "ssh" rexel-elate--ssh-dir)))
      (with-temp-file ssh
        (insert "#!/bin/sh\n"
                "socket= target=\n"
                "while [ $# -gt 0 ]; do\n"
                "  case $1 in\n"
                "    -L) socket=${2%%:*}; target=${2#*:}; shift 2 ;;\n"
                "    -o) shift 2 ;;\n"
                "    --) shift; break ;;\n"
                "    *) shift ;;\n"
                "  esac\n"
                "done\n"
                "dest=$1; shift\n"
                (format "if [ -e %s ]; then\n"
                        (shell-quote-argument (rexel-elate--ssh-down)))
                "  echo \"ssh: connect to host ${dest#ssh://} port 22: Connection refused\" >&2\n"
                "  exit 255\n"
                "fi\n"
                "if [ -n \"$socket\" ]; then\n"
                (format "  exec socat -lp %s \"UNIX-LISTEN:$socket,fork,backlog=64\" \"UNIX-CONNECT:\\\"$target\\\"\"\n"
                        (rexel-elate--relay-name 'ssh))
                "fi\n"
                (format "HOME=%s PATH=%s:$PATH; export HOME PATH\n"
                        (shell-quote-argument (directory-file-name rexel-elate-home))
                        (shell-quote-argument
                         (directory-file-name (file-name-directory (rexel--program)))))
                (if (eq kind 'ssh)
                    ""
                  (concat
                   "case $1 in\n"
                   "  sh*) echo \"'sh' is not recognized\" >&2; exit 1 ;;\n"
                   "  *autostart-status*) sh -c \"$1\" |\n"
                   "    sed 's#\"endpoint\": \"unix:[^\"]*\"#\"endpoint\": \"npipe:////./pipe/rex\"#'\n"
                   "    exit ;;\n"
                   (format "  *dial-stdio*) exec socat -lp %s STDIO \"EXEC:$1\" ;;\n"
                           (rexel-elate--relay-name 'pipe))
                   "esac\n"))
                "exec sh -c \"$*\"\n"))
      (set-file-modes ssh #o755)))
  (add-to-list 'exec-path rexel-elate--ssh-dir))

(defun rexel-elate--ssh-process ()
  "Return the process of the stand-in for ssh that forwards, or nil."
  (when-let* ((ssh (cdar rexel--ssh-forwards)))
    (rexel--ssh-process ssh)))

(defun rexel-elate--command-processes ()
  "Return the processes that are connections of rexel, as for `pipe'."
  (seq-filter (lambda (process) (process-get process :stderr)) (process-list)))

(defun rexel-elate-relay-running-p (kind)
  "Return non-nil while the relay of KIND accepts connections."
  (if (rexel-elate--ssh-kind-p kind)
      (not (file-exists-p (rexel-elate--ssh-down)))
    (process-live-p (alist-get kind rexel-elate--relays))))

(defun rexel-elate-relay-start (kind)
  "Start the socat relay of KIND to the server and wait until it listens.
Return its process.  For `ssh' and `pipe', only let the stand-in for ssh
connect again: rexel starts it itself."
  (if (rexel-elate--ssh-kind-p kind)
      (ignore-errors (delete-file (rexel-elate--ssh-down)))
    (unless (rexel-elate-relay-running-p kind)
      (when (eq kind 'unix)
        (ignore-errors (delete-file rexel-elate-relay-sock)))
      (let ((process (make-process
                      :name (format "rexel-elate-relay-%s" kind)
                      :command (list "socat" "-lp" (rexel-elate--relay-name kind)
                                     (rexel-elate--listen kind)
                                     (format "UNIX-CONNECT:\"%s\"" rexel-elate-sock))
                      :connection-type 'pipe :noquery t)))
        (with-timeout (5 (error "The %s relay does not listen" kind))
          (while (not (if (eq kind 'unix)
                          (rexel--socket-live-p rexel-elate-relay-sock)
                        (ignore-errors
                          (delete-process
                           (make-network-process :name "rexel-elate-probe"
                                                 :host "127.0.0.1"
                                                 :service rexel-elate-port
                                                 :noquery t))
                          t)))
            (sleep-for 0.05)))
        (setf (alist-get kind rexel-elate--relays) process)))))

(defun rexel-elate-relay-stop (kind)
  "Kill the relay of KIND with every connection it carries.
rexel's ssh then fails until the relay starts again."
  (when (rexel-elate--ssh-kind-p kind)
    (write-region "" nil (rexel-elate--ssh-down)))
  (call-process "pkill" nil nil nil "-KILL" "-f"
                (format "socat -lp %s " (rexel-elate--relay-name kind)))
  (dolist (process (pcase kind
                     ('ssh (list (rexel-elate--ssh-process)))
                     ('pipe (rexel-elate--command-processes))
                     (_ (list (alist-get kind rexel-elate--relays)))))
    (with-timeout (5)
      (while (process-live-p process)
        (accept-process-output process 0.05))))
  (when (eq kind 'unix)
    (ignore-errors (delete-file rexel-elate-relay-sock))))

(defvar rexel-elate--frozen nil
  "Pids of the relay children `rexel-elate-relay-freeze' stopped.")

(defun rexel-elate-relay-freeze (kind)
  "Stop the relay of KIND from carrying its open connections.
The listener keeps accepting new ones.  `rexel-elate-relay-reap' ends
the stopped ones."
  (let ((parents (pcase kind
                   ('ssh (list (rexel-elate--ssh-process)))
                   ('pipe (rexel-elate--command-processes))
                   (_ (list (alist-get kind rexel-elate--relays))))))
    (setq rexel-elate--frozen
          (process-lines-ignore-status
           "pgrep" "-P" (mapconcat (lambda (process)
                                     (number-to-string (process-id process)))
                                   parents ",")))
    (dolist (pid rexel-elate--frozen)
      (call-process "kill" nil nil nil "-STOP" pid))
    rexel-elate--frozen))

(defun rexel-elate-relay-reap ()
  "Kill the connections `rexel-elate-relay-freeze' stopped."
  (dolist (pid rexel-elate--frozen)
    (call-process "kill" nil nil nil "-KILL" pid))
  (setq rexel-elate--frozen nil))

(defun rexel-elate-host (kind)
  "Return the (LABEL . ENDPOINTS) host of KIND, starting the relay it needs.
`local' is this machine's server, `unix' and `tcp' reach it through a
relay and carry a label, as a server on another machine does.  `ssh'
reaches it through the stand-in for ssh, at an ssh:// address without a
socket, and `pipe' does as at a host with Windows.  `tls' is the server's
tailnet address in REXEL_ELATE_TAILNET.  `fallback' lists a dead endpoint before the tcp relay."
  (pcase kind
    ('local (list nil rexel-elate-sock))
    ('unix (rexel-elate-relay-start 'unix)
           (list "unix" rexel-elate-relay-sock))
    ('tcp (rexel-elate-relay-start 'tcp)
          (list "tcp" (format "http://127.0.0.1:%d" rexel-elate-port)))
    ((or 'ssh 'pipe) (rexel-elate--fake-ssh kind)
                     (rexel-elate-relay-start kind)
                     (list (symbol-name kind) "ssh://rexel-elate"))
    ('fallback (rexel-elate-relay-start 'tcp)
               (cons "fallback"
                     (rexel--endpoints
                      (list (format "http://127.0.0.1:%d" (rexel-elate--free-port))
                            (format "http://127.0.0.1:%d" rexel-elate-port)))))
    ('tls (cons "tls" (rexel--endpoints
                       (list (or (getenv "REXEL_ELATE_TAILNET")
                                 (error "REXEL_ELATE_TAILNET is not set"))))))))

(defun rexel-elate-use (&rest kinds)
  "Make the hosts of KINDS the ones rexel knows, and return them."
  (setq rexel-elate-hosts
        (mapcar #'rexel-elate-host
                (mapcar (lambda (k) (if (stringp k) (intern k) k)) kinds))))


;;; Sessions and block buffers

(defun rexel-elate-blocks (&optional label)
  "Return the live block buffers, those of the session labelled LABEL if given.
The selected window's buffer comes first when it is one of them."
  (let ((buffers (seq-filter
                  (lambda (buf)
                    (and (buffer-local-value 'rexel--block-id buf)
                         (or (null label)
                             (string-prefix-p (format "*rex:%s" label)
                                              (buffer-name buf)))))
                  (buffer-list)))
        (selected (window-buffer)))
    (if (memq selected buffers)
        (cons selected (remq selected buffers))
      buffers)))

(defun rexel-elate-block ()
  "Return the block buffer to act on: the selected window's, else the first."
  (or (car (rexel-elate-blocks)) (error "No block buffer")))

(defun rexel-elate-live-p (&optional buffer)
  "Return non-nil when BUFFER's block streams live; default `rexel-elate-block'."
  (when-let* ((buf (or buffer (car (rexel-elate-blocks)))))
    (eq (buffer-local-value 'rexel--data-state buf) 'live)))

(defun rexel-elate-new-session (&optional suffix)
  "Create and attach a session labelled `rexel-elate-label' plus SUFFIX.
It is made on the first host in use."
  (let ((host (car rexel-elate-hosts))
        (label (concat rexel-elate-label suffix)))
    (cl-letf (((symbol-function 'rexel--read-host) (lambda () host)))
      (rexel-new-session label))
    label))

(defun rexel-elate-start (kind)
  "Use the host of KIND alone and attach a new session on it."
  (rexel-elate-use kind)
  (rexel-elate-new-session))

(defun rexel-elate-shell ()
  "Replace the block's shell with a bash that reads no startup files.
Its prompt is \"$ \"."
  (rexel-elate-send "exec /bin/bash --norc --noprofile\n")
  (rexel-elate-send "PS1='$ '\n"))

(defun rexel-elate-prompt-p (&optional buffer)
  "Return non-nil when the terminal of BUFFER ends in the \"$ \" prompt."
  (and (rexel-elate-live-p buffer)
       (string-match-p "\\(?:\\`\\|\n\\)\\$\\'"
                       (string-trim-right (rexel-elate-text buffer)))
       t))

(defun rexel-elate-answer (string &optional keep)
  "Put STRING into the open minibuffer, replacing its contents unless KEEP."
  (with-selected-window (or (active-minibuffer-window)
                            (error "No minibuffer is open"))
    (unless keep
      (delete-minibuffer-contents))
    (insert string)
    string))

(defun rexel-elate-asks-p (regexp)
  "Return non-nil when the open minibuffer's prompt starts with REGEXP."
  (when-let* ((prompt (minibuffer-prompt)))
    (string-match-p (concat "\\`\\(?:" regexp "\\)") prompt)))

(defun rexel-elate-choices ()
  "Return the completions the open minibuffer offers, in their order."
  (with-selected-window (or (active-minibuffer-window)
                            (error "No minibuffer is open"))
    (all-completions "" minibuffer-completion-table)))

(defun rexel-elate-load-consult ()
  "Load consult-rexel from this checkout, and consult-ghostel if it is there.
consult and Embark come from REXEL_ELATE_CONSULT and REXEL_ELATE_EMBARK or
the user's Emacs directory."
  (let ((repo (expand-file-name "../" (file-name-directory
                                       (locate-library "rexel")))))
    (add-to-list 'load-path (rexel-elate--dir "REXEL_ELATE_CONSULT"
                                              ".emacs.d/lib/consult" ".cache/consult"))
    (add-to-list 'load-path (rexel-elate--dir "REXEL_ELATE_EMBARK"
                                              ".emacs.d/lib/embark" ".cache/embark"))
    (add-to-list 'load-path (expand-file-name "extensions/consult-ghostel"
                                              ghostel-module-directory))
    (add-to-list 'load-path (expand-file-name "extensions/consult-rexel" repo))
    ;; No autoloads are loaded here, and consult-ghostel's project source
    ;; relies on the one of `ghostel-project-buffer-list'.
    (require 'ghostel-project)
    (require 'consult-rexel)))

(defun rexel-elate-grouped-choices ()
  "Return the completions of the open minibuffer as (GROUP . NAME), in order.
NAME is without the characters `consult' appends to tell its sources apart."
  (with-selected-window (or (active-minibuffer-window)
                            (error "No minibuffer is open"))
    (let ((group (completion-metadata-get
                  (completion-metadata "" minibuffer-completion-table
                                       minibuffer-completion-predicate)
                  'group-function)))
      (mapcar (lambda (choice)
                (cons (and group (funcall group choice nil))
                      (substring-no-properties
                       (replace-regexp-in-string "[\x100000-\x10fffd]+\\'" ""
                                                 choice))))
              (all-completions "" minibuffer-completion-table
                               minibuffer-completion-predicate)))))

(defun rexel-elate-choice-p (group name)
  "Return non-nil when the open minibuffer offers NAME in GROUP."
  (and (member (cons group name) (rexel-elate-grouped-choices)) t))

(defun rexel-elate-answer-label (&optional suffix)
  "Put `rexel-elate-label' plus SUFFIX into the open minibuffer."
  (rexel-elate-answer (concat rexel-elate-label suffix)))

(defun rexel-elate-buffer-name-p (&optional suffix buffer)
  "Return non-nil when BUFFER is named after the session with SUFFIX.
The name is *rex:LABEL:TAB* and *rex:LABEL@HOST:TAB* on a labelled host."
  (let* ((buf (or buffer (rexel-elate-block)))
         (conn (buffer-local-value 'rexel--conn buf))
         (host (and conn (rexel--conn-host conn))))
    (and (string-match-p
          (format "\\`\\*rex:%s%s:[^:*]+\\*\\'"
                  (regexp-quote (concat rexel-elate-label suffix))
                  (if host (concat "@" (regexp-quote host)) ""))
          (buffer-name buf))
         t)))

(defun rexel-elate-named-p (tab &optional buffer suffix)
  "Return non-nil when BUFFER is named after the session with SUFFIX and TAB."
  (let* ((buf (or buffer (rexel-elate-block)))
         (conn (buffer-local-value 'rexel--conn buf))
         (host (and conn (rexel--conn-host conn))))
    (equal (buffer-name buf)
           (format "*rex:%s%s%s:%s*" rexel-elate-label (or suffix "")
                   (if host (concat "@" host) "") tab))))

(defun rexel-elate-call (method &optional payload conn)
  "Call the control METHOD with PAYLOAD on CONN and return its result.
CONN defaults to the block buffer's connection.  Signal the server's error."
  (let* ((conn (or conn (buffer-local-value 'rexel--conn (rexel-elate-block))))
         (answer nil))
    (rexel--request conn method payload
                    (lambda (result err) (setq answer (list result err))))
    (with-timeout (10 (error "No answer to %s" method))
      (while (null answer)
        (accept-process-output nil 0.05)))
    (when (cadr answer)
      (error "%s: %s" method (rexel--error-string (cadr answer))))
    (car answer)))

(defun rexel-elate-sessions (&optional conn)
  "Return the (LABEL . ID) of every session on the server of CONN."
  (mapcar (lambda (s) (cons (alist-get 'label s) (alist-get 'session_id s)))
          (alist-get 'sessions (rexel-elate-call "session.list" nil conn))))

(defun rexel-elate-session-id (label &optional conn)
  "Return the ID of the session labelled LABEL on the server of CONN, or nil."
  (cdr (assoc label (rexel-elate-sessions conn))))

(defun rexel-elate-client-count (sid)
  "Return the number of rexel clients connected and attached to SID.
A control connection of its own attaches to ask, and is not counted.
Clients whose connection was lost stay listed for a while and are skipped."
  (rexel-elate--control
   (lambda (conn)
     (rexel-elate-call "session.attach" `((session_id . ,sid)) conn)
     (1- (seq-count
          (lambda (client)
            (and (equal (alist-get 'name (alist-get 'info client)) "rexel")
                 (equal (alist-get 'connection_state client) "connected")))
          (alist-get 'clients
                     (rexel-elate-call "session.list_clients"
                                       `((session_id . ,sid)) conn)))))))

(defun rexel-elate-clients (sid)
  "Return the IDs of the clients attached to SID, lost ones included."
  (rexel-elate--control
   (lambda (conn)
     (rexel-elate-call "session.attach" `((session_id . ,sid)) conn)
     (seq-map (lambda (client) (alist-get 'client_id client))
              (alist-get 'clients
                         (rexel-elate-call "session.list_clients"
                                           `((session_id . ,sid)) conn))))))

(defun rexel-elate-view ()
  "Return the server's view of the block buffer's session."
  (with-current-buffer (rexel-elate-block)
    (rexel-elate-call "session.view" `((session_id . ,rexel--session-id)))))

(defun rexel-elate-tabs ()
  "Return, for each tab of the block buffer's session, its number of blocks."
  (mapcar (lambda (window)
            (length (alist-get 'blocks (seq-first (alist-get 'layers window)))))
          (alist-get 'windows (rexel-elate-view))))

(defun rexel-elate-tab-count (buffer)
  "Return how many tabs the session of the block BUFFER has on the server."
  (length (alist-get 'windows
                     (rexel-elate-call
                      "session.view"
                      `((session_id . ,(buffer-local-value 'rexel--session-id buffer)))
                      (buffer-local-value 'rexel--conn buffer)))))

(defun rexel-elate--control (fn)
  "Call FN with a ready control connection of its own to the server.
That client has no label: the server keeps it a while after it left."
  (let* ((rexel--conns nil)
         (rexel-client-label nil)
         (done nil)
         (conn nil))
    (rexel--connect (list nil rexel-elate-sock)
                    (lambda (c) (setq conn c done t)))
    (with-timeout (10 (error "Cannot reach %s" rexel-elate-sock))
      (while (not done) (accept-process-output nil 0.05)))
    (unwind-protect
        (funcall fn conn)
      (ignore-errors (websocket-close (rexel--conn-ws conn))))))

(defun rexel-elate-on-server-p (&optional suffix)
  "Return non-nil when the server has the session with SUFFIX."
  (and (rexel-elate--control
        (lambda (conn)
          (rexel-elate-session-id (concat rexel-elate-label suffix) conn)))
       t))

(defun rexel-elate-session-count (&optional suffix)
  "Return how many sessions with SUFFIX the server has."
  (rexel-elate--control
   (lambda (conn)
     (seq-count (lambda (s) (equal (car s) (concat rexel-elate-label suffix)))
                (rexel-elate-sessions conn)))))

(defvar rexel-elate-files-dir)

(defun rexel-elate-project (suffix)
  "Make a project named `rexel-elate-label' plus SUFFIX and return its root.
It holds the file src/a.txt."
  (let ((root (file-name-as-directory
               (expand-file-name (concat rexel-elate-label suffix)
                                 rexel-elate-files-dir))))
    (make-directory (expand-file-name "src" root) t)
    (write-region "" nil (expand-file-name "src/a.txt" root))
    (add-hook 'project-find-functions
              (lambda (dir)
                (and (string-prefix-p root (expand-file-name dir))
                     (cons 'transient root))))
    root))

(defun rexel-elate-delay-request (method seconds)
  "Send every later request for METHOD only after SECONDS, as a slow link would.
`rexel-elate-undelay-requests' ends that."
  (advice-add 'rexel--request :around
              (lambda (request conn name &rest args)
                (if (equal name method)
                    (run-at-time seconds nil
                                 (lambda () (apply request conn name args)))
                  (apply request conn name args)))
              '((name . rexel-elate-delay))))

(defun rexel-elate-undelay-requests ()
  "Send requests at once again."
  (advice-remove 'rexel--request 'rexel-elate-delay))

(defun rexel-elate--destroy (conn sid)
  "Destroy session SID on CONN, which has to attach to it first."
  (rexel-elate-call "session.attach" `((session_id . ,sid)) conn)
  (rexel-elate-call "session.destroy" `((session_id . ,sid)) conn))

(defun rexel-elate-destroy (&optional suffix)
  "Destroy the session labelled `rexel-elate-label' plus SUFFIX from outside.
Another client does it, on a connection the attached one does not share."
  (rexel-elate--control
   (lambda (conn)
     (when-let* ((sid (rexel-elate-session-id (concat rexel-elate-label suffix)
                                              conn)))
       (rexel-elate--destroy conn sid)))))

(defvar rexel-elate--other nil
  "The connection of the client `rexel-elate-other-take' plays.")

(defun rexel-elate-other-take (cols rows &optional buffer)
  "As another client, take the block of BUFFER and size it COLS by ROWS.
That client stays connected until `rexel-elate-other-leave'.  BUFFER
defaults to `rexel-elate-block'."
  (let* ((buf (or buffer (rexel-elate-block)))
         (sid (buffer-local-value 'rexel--session-id buf))
         (bid (buffer-local-value 'rexel--block-id buf)))
    (unless rexel-elate--other
      (let ((rexel--conns nil))
        (rexel--connect (list nil rexel-elate-sock)
                        (lambda (c) (setq rexel-elate--other c))))
      (with-timeout (10 (error "Cannot reach %s" rexel-elate-sock))
        (while (not rexel-elate--other) (accept-process-output nil 0.05))))
    (rexel-elate-call "session.attach" `((session_id . ,sid)) rexel-elate--other)
    (rexel-elate-call "session.own_block"
                      `((session_id . ,sid) (block_ids . ,(vector bid))
                        (mode . "take"))
                      rexel-elate--other)
    (rexel-elate-call "com.superlogical.terminal.resize"
                      `((session_id . ,sid) (block_id . ,bid)
                        (args . ((columns . ,cols) (rows . ,rows))))
                      rexel-elate--other)
    t))

(defun rexel-elate-other-leave ()
  "Disconnect the client of `rexel-elate-other-take'."
  (when rexel-elate--other
    (ignore-errors (websocket-close (rexel--conn-ws rexel-elate--other)))
    (setq rexel-elate--other nil))
  t)

(defun rexel-elate-mode-line (&optional buffer)
  "Return the text of the mode line of the window showing BUFFER.
BUFFER defaults to `rexel-elate-block'."
  (let ((buf (or buffer (rexel-elate-block))))
    (format-mode-line (buffer-local-value 'mode-line-format buf) nil
                      (get-buffer-window buf) buf)))

(defun rexel-elate-preview ()
  "Show the block in the selected window while reading a string, as a picker does.
The window shows its own buffer again afterwards."
  (interactive)
  (let* ((window (selected-window))
         (shown (window-buffer window))
         (block (rexel-elate-block)))
    (minibuffer-with-setup-hook (lambda () (set-window-buffer window block))
      (unwind-protect
          (read-string "Preview: ")
        (set-window-buffer window shown)))))

(defun rexel-elate-cleanup ()
  "Destroy every session a scenario created and stop the relays."
  (ignore-errors
    (rexel-elate--control
     (lambda (conn)
       (pcase-dolist (`(,label . ,sid) (rexel-elate-sessions conn))
         (when (string-prefix-p rexel-elate-label label)
           (ignore-errors (rexel-elate--destroy conn sid)))))))
  (rexel-elate-relay-stop 'unix)
  (when rexel-elate-port
    (rexel-elate-relay-stop 'tcp))
  (rexel-elate-agent-stop)
  (when rexel-elate--socket-dir
    (ignore-errors (delete-directory rexel-elate--socket-dir t)))
  (ignore-errors (delete-directory rexel-elate-files-dir t))
  t)

(add-hook 'kill-emacs-hook #'rexel-elate-cleanup)


;;; The terminal

(defun rexel-elate-text (&optional buffer)
  "Return the whole terminal text of BUFFER, by default `rexel-elate-block'.
It is read from the terminal, so the buffer need not be displayed."
  (with-current-buffer (or buffer (rexel-elate-block))
    (ghostel--copy-all-text ghostel--term)))

(defun rexel-elate-has (regexp &optional buffer)
  "Return non-nil when REGEXP matches the terminal text of BUFFER."
  (and (string-match-p regexp (rexel-elate-text buffer)) t))

(defun rexel-elate-shows (regexp &optional buffer)
  "Return non-nil when REGEXP matches the Emacs buffer BUFFER.
Unlike `rexel-elate-has' this sees only what ghostel rendered into it.
BUFFER defaults to `rexel-elate-block'."
  (with-current-buffer (or buffer (rexel-elate-block))
    (save-excursion
      (goto-char (point-min))
      (and (re-search-forward regexp nil t) t))))

(defun rexel-elate-count (regexp &optional buffer)
  "Return how often REGEXP matches in the terminal text of BUFFER."
  (let ((text (rexel-elate-text buffer))
        (start 0)
        (count 0))
    (while (string-match regexp text start)
      (setq count (1+ count)
            start (max (1+ start) (match-end 0))))
    count))

(defun rexel-elate-send (string &optional buffer)
  "Type STRING into the block of BUFFER as terminal input."
  (with-current-buffer (or buffer (rexel-elate-block))
    (ghostel-send-string string)))

(defun rexel-elate-size (&optional buffer)
  "Return the (COLS . ROWS) of the terminal in BUFFER."
  (with-current-buffer (or buffer (rexel-elate-block))
    (ghostel-terminal-size)))

(defun rexel-elate-size-line (tag &optional buffer)
  "Return the regexp of the line \"TAG ROWS COLS\" for BUFFER's terminal size.
`echo TAG $(stty size)' prints that line when the program agrees."
  (pcase-let ((`(,cols . ,rows) (rexel-elate-size buffer)))
    (format "^%s %d %d$" tag rows cols)))

(defun rexel-elate-window-size (&optional buffer)
  "Return the (COLS . ROWS) the windows showing BUFFER give its terminal.
A window gives the columns a line fills without wrapping and its whole
text lines, as for a process in Emacs; of several windows the smallest
of each wins.  BUFFER defaults to `rexel-elate-block'.  Nil when no
window shows it."
  (when-let* ((windows (get-buffer-window-list
                        (or buffer (rexel-elate-block)) nil t)))
    (cons (apply #'min (mapcar #'window-max-chars-per-line windows))
          (apply #'min (mapcar (lambda (w)
                                 (with-selected-window w
                                   (floor (window-screen-lines))))
                               windows)))))

(defun rexel-elate-fits-p (&optional buffer)
  "Return non-nil when BUFFER's terminal has the size its windows give it."
  (equal (rexel-elate-size buffer) (rexel-elate-window-size buffer)))

(defun rexel-elate--relay-process (endpoint)
  "Return the process of the relay that listens for ENDPOINT."
  (cond ((rexel--ssh-endpoint-p endpoint) (rexel-elate--ssh-process))
        ((rexel--network-endpoint-p endpoint) (alist-get 'tcp rexel-elate--relays))
        (t (alist-get 'unix rexel-elate--relays))))

(defun rexel-elate-drop-connection (which)
  "Drop a connection of the block buffer as a dead network would.
WHICH is `data' for its stream or `control' for its server connection.
Emacs has no process for a stream ghostel reads: there the relay drops
every connection but its oldest, the control connection of a server that
was not redialled."
  (with-current-buffer (rexel-elate-block)
    (if (and (eq which 'data) (rexel--stream-native rexel--stream))
        (let* ((listener (number-to-string
                          (process-id (rexel-elate--relay-process
                                       (rexel--conn-endpoint rexel--conn)))))
               (control (process-lines-ignore-status "pgrep" "-o" "-P" listener)))
          (dolist (pid (process-lines-ignore-status "pgrep" "-P" listener))
            (unless (member pid control)
              (call-process "kill" nil nil nil "-KILL" pid))))
      (delete-process
       (websocket-conn (pcase which
                         ('data (rexel--stream-ws rexel--stream))
                         ('control (rexel--conn-ws rexel--conn))))))))

(defun rexel-elate-drop-after-connect ()
  "Drop the control connection right after the next `data.connect' is sent.
Its answer is lost with the connection."
  (advice-add 'rexel--request :around
              (lambda (request conn name &rest args)
                (apply request conn name args)
                (when (equal name "data.connect")
                  (advice-remove 'rexel--request 'rexel-elate-drop)
                  (delete-process (websocket-conn (rexel--conn-ws conn)))))
              '((name . rexel-elate-drop))))

(defun rexel-elate-spoil-hello ()
  "Make the next HELLO carry a ticket the server does not know."
  (advice-add 'rexel--hello :filter-return
              (lambda (_hello)
                (advice-remove 'rexel--hello 'rexel-elate-spoil)
                (concat "\x01" (make-string 16 ?x)))
              '((name . rexel-elate-spoil))))

(defun rexel-elate-in-order-p (&rest regexps)
  "Return non-nil when REGEXPS match the terminal text one after another."
  (let ((text (rexel-elate-text))
        (start 0))
    (while (and regexps start)
      (setq start (and (string-match (pop regexps) text start) (match-end 0))))
    (and start t)))

(defun rexel-elate-clear-messages ()
  "Empty the *Messages* buffer, so that `rexel-elate-messages-p' sees new ones."
  (with-current-buffer (messages-buffer)
    (let ((inhibit-read-only t))
      (erase-buffer))))

(defvar rexel-elate--ticks nil
  "Times at which the timer of `rexel-elate-ticker-start' ran, newest first.")

(defvar rexel-elate--ticker nil
  "The timer of `rexel-elate-ticker-start'.")

(defun rexel-elate-ticker-start ()
  "Start a timer that notes the time every 50 ms."
  (setq rexel-elate--ticks (list (float-time))
        rexel-elate--ticker
        (run-at-time 0.05 0.05 (lambda () (push (float-time) rexel-elate--ticks)))))

(defun rexel-elate-ticker-stop ()
  "Stop the ticker and return the longest time between two of its runs."
  (cancel-timer rexel-elate--ticker)
  (let ((ticks (cons (float-time) rexel-elate--ticks))
        (longest 0))
    (while (cdr ticks)
      (setq longest (max longest (- (car ticks) (cadr ticks)))
            ticks (cdr ticks)))
    longest))

(defun rexel-elate-messages-p (regexp)
  "Return non-nil when REGEXP matches in the *Messages* buffer."
  (with-current-buffer (messages-buffer)
    (save-excursion
      (goto-char (point-min))
      (and (re-search-forward regexp nil t) t))))


;;; Files to upload

(defvar rexel-elate-files-dir
  (expand-file-name (format "rexel-elate-files-%d" (emacs-pid))
                    temporary-file-directory)
  "Directory of the files a scenario creates.")

(defun rexel-elate-file (name bytes)
  "Create the file NAME of BYTES random-looking bytes and return its path."
  (let ((file (expand-file-name name rexel-elate-files-dir))
        (coding-system-for-write 'binary))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (set-buffer-multibyte nil)
      (let ((line (concat (secure-hash 'sha256 name) "\n")))
        (dotimes (_ (/ bytes (length line)))
          (insert line))
        (insert (substring line 0 (% bytes (length line))))))
    file))

(defun rexel-elate-sparse-file (name bytes)
  "Create the file NAME holding BYTES zero bytes and return its path."
  (let ((file (expand-file-name name rexel-elate-files-dir)))
    (make-directory (file-name-directory file) t)
    (call-process "dd" nil nil nil "if=/dev/zero" (concat "of=" file)
                  "bs=1" "count=0" (format "seek=%d" bytes))
    file))

(defun rexel-elate-files (count bytes)
  "Create COUNT files of BYTES bytes, named many-NN.txt, and return their paths."
  (mapcar (lambda (i) (rexel-elate-file (format "many-%02d.txt" i) bytes))
          (number-sequence 1 count)))

(defconst rexel-elate-png
  (base64-decode-string
   (concat "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhf"
           "DwAChwGA60e6kgAAAABJRU5ErkJggg=="))
  "A PNG image of one pixel.")

(defun rexel-elate-gz-file (name bytes)
  "Create the file NAME of BYTES bytes, gzip it and return the path of NAME.gz."
  (let ((file (rexel-elate-file name bytes)))
    (call-process "gzip" nil nil nil "-f" file)
    (concat file ".gz")))

(defun rexel-elate-png-line ()
  "Return the regexp of the line `cksum' prints for a pasted `rexel-elate-png'."
  (let ((file (expand-file-name "pasted.png" rexel-elate-files-dir))
        (coding-system-for-write 'binary))
    (make-directory rexel-elate-files-dir t)
    (write-region rexel-elate-png nil file nil 'silent)
    (format "^%s .*ghostel-clipboard-[^/]*\\.png$" (rexel-elate-cksum file))))

(defun rexel-elate-tramp-file (file)
  "Return the name of the local FILE as a TRAMP host sees it.
The `mock' method is a shell on this machine, as in TRAMP's own tests."
  (require 'tramp)
  (add-to-list 'tramp-methods
               `("mock"
                 (tramp-login-program ,tramp-default-remote-shell)
                 (tramp-login-args (("-i")))
                 (tramp-remote-shell ,tramp-default-remote-shell)
                 (tramp-remote-shell-args ("-c"))
                 (tramp-connection-timeout 10)))
  (concat "/mock::" file))

(defun rexel-elate-cksum-line (file)
  "Return the regexp of the line `cksum' prints for a copy of FILE."
  (format "^%s .*%s$" (rexel-elate-cksum file)
          (regexp-quote (file-name-nondirectory file))))

(defun rexel-elate-dnd (files)
  "Drop FILES on the block buffer's window as the X11 and pgtk ports do."
  (with-current-buffer (rexel-elate-block)
    (dnd-handle-multiple-urls
     (get-buffer-window) (mapcar (lambda (f) (concat "file://" f)) files) 'copy)))

(defun rexel-elate-drop (files)
  "Drop FILES on the block buffer's window as the NS and w32 ports do.
The event goes through the command loop to the buffer's binding."
  (with-current-buffer (rexel-elate-block)
    (push `(drag-n-drop ,(posn-at-point (window-point (get-buffer-window))
                                        (get-buffer-window))
                        (file (copy) ,@files))
          unread-command-events)))

(defun rexel-elate-yank-media (mimetype data)
  "Paste clipboard DATA of MIMETYPE with the handler `yank-media' would call."
  (with-current-buffer (rexel-elate-block)
    (funcall (cdr (seq-find (lambda (h)
                              (if (stringp (car h))
                                  (string-match-p (car h) (symbol-name mimetype))
                                (eq (car h) mimetype)))
                            yank-media--registered-handlers))
             mimetype data)))

(defun rexel-elate-cksum (file)
  "Return the checksum and size `cksum' prints for FILE, as \"SUM SIZE\"."
  (with-temp-buffer
    (call-process "cksum" nil t nil file)
    (goto-char (point-min))
    (looking-at "\\([0-9]+ [0-9]+\\)")
    (match-string 1)))

(defvar rexel-elate-copies-dir
  (expand-file-name "copies/" rexel-elate-files-dir)
  "Directory a scenario downloads files into.")

(defun rexel-elate-copy (file)
  "Return the path FILE is downloaded to."
  (expand-file-name (file-name-nondirectory file) rexel-elate-copies-dir))

(defun rexel-elate-copied-p (file)
  "Return non-nil when the copy of FILE has its checksum and size."
  (let ((copy (rexel-elate-copy file)))
    (and (file-exists-p copy)
         (equal (rexel-elate-cksum file) (rexel-elate-cksum copy)))))

(defun rexel-elate-uploads ()
  "Return the files the server stores for the block buffer's block.
The server runs on this machine and keeps them beside its socket."
  (with-current-buffer (rexel-elate-block)
    (seq-mapcat
     (lambda (dir) (directory-files-recursively dir ""))
     ;; uploads/SERVER-PID/BLOCK/UPLOAD/NAME
     (file-expand-wildcards
      (expand-file-name (concat "uploads/*/"
                                (car (last (split-string rexel--block-id ":"))))
                        (file-name-directory rexel-elate-sock))))))

(defun rexel-elate-uploading-p (&optional buffer)
  "Return non-nil while BUFFER's block has files in a batch or queued."
  (with-current-buffer (or buffer (rexel-elate-block))
    (and (or rexel--uploads rexel--upload-queue) t)))

(defvar rexel-elate--hold-at nil
  "Bytes of its file after which `rexel-elate-hold-upload' stops an upload.")

(defvar rexel-elate--held nil
  "The arguments of the `rexel--upload-send-chunk' call held back, if any.")

(defun rexel-elate--hold (send buf upload)
  "Call SEND with BUF and UPLOAD unless the hold is due; then keep them."
  (if (and rexel-elate--hold-at
           (>= (rexel--upload-sent upload) rexel-elate--hold-at))
      (setq rexel-elate--held (list buf upload)
            rexel-elate--hold-at nil)
    (funcall send buf upload)))

(advice-add 'rexel--upload-send-chunk :around #'rexel-elate--hold)

(defun rexel-elate-hold-upload (bytes)
  "Stop the next upload that has sent BYTES of its file, as a slow link would.
Its connection stays open; `rexel-elate-release-upload' sends the rest.
A fast link sends a file before a step can look at it."
  (setq rexel-elate--hold-at bytes
        rexel-elate--held nil))

(defun rexel-elate-upload-held-p ()
  "Return non-nil while `rexel-elate-hold-upload' holds an upload."
  (and rexel-elate--held t))

(defun rexel-elate-release-upload ()
  "Send the rest of the held upload, from a timer as rexel does."
  (when-let* ((args rexel-elate--held))
    (setq rexel-elate--held nil)
    (apply #'run-at-time 0 nil #'rexel--upload-send-chunk args)
    t))

(defvar rexel-elate--key-sent nil
  "Time `rexel-elate-key-probe-arm' ran.")

(defvar rexel-elate--key-at nil
  "Time the command `rexel-elate-key-probe' ran.")

(defvar rexel-elate-key-uploading nil
  "Non-nil if a block buffer was uploading when `rexel-elate-key-probe' ran.")

(defun rexel-elate-key-probe ()
  "Note when this command runs; type M-x rexel-elate-key-probe RET raw."
  (interactive)
  (setq rexel-elate--key-at (float-time)
        rexel-elate-key-uploading
        (and (seq-some #'rexel-elate-uploading-p (rexel-elate-blocks)) t)))

(defun rexel-elate-key-probe-arm ()
  "Forget the last run of `rexel-elate-key-probe' and note the time."
  (setq rexel-elate--key-at nil
        rexel-elate--key-sent (float-time)))

(defun rexel-elate-key-latency ()
  "Return the seconds from `rexel-elate-key-probe-arm' to the probe, or nil."
  (and rexel-elate--key-at (- rexel-elate--key-at rexel-elate--key-sent)))

(defvar rexel-elate--progress nil
  "The bytes the block buffer's batch had sent, and since when.")

(defun rexel-elate-upload-progress ()
  "Return the bytes the block buffer's batch has sent so far, nil without one."
  (with-current-buffer (rexel-elate-block)
    (and rexel--uploads (apply #'+ (mapcar #'rexel--upload-sent rexel--uploads)))))

(defun rexel-elate-upload-stalled-p (seconds)
  "Return non-nil once the block buffer's batch has sent nothing for SECONDS.
Each call notes the progress; the count starts at the first call that
sees it unchanged."
  (let ((sent (rexel-elate-upload-progress)))
    (if (and sent (eql sent (car rexel-elate--progress)))
        (>= (- (float-time) (cdr rexel-elate--progress)) seconds)
      (setq rexel-elate--progress (cons sent (float-time)))
      nil)))

(defvar rexel-elate--output-reads nil
  "Times Emacs read output of `rexel-elate-output-ticker-start', newest first.")

(defvar rexel-elate--output-ticker nil
  "The process of `rexel-elate-output-ticker-start'.")

(defun rexel-elate-output-ticker-start ()
  "Start a process that prints a line every 100 ms and note each read."
  (setq rexel-elate--output-reads (list (float-time))
        rexel-elate--output-ticker
        (make-process :name "rexel-elate-output-ticker" :noquery t
                      :command '("sh" "-c" "while :; do echo x; sleep 0.1; done")
                      :filter (lambda (_process _output)
                                (push (float-time) rexel-elate--output-reads)))))

(defun rexel-elate-output-ticker-stop ()
  "Stop the output ticker and return the longest time between two reads."
  (delete-process rexel-elate--output-ticker)
  (let ((reads (cons (float-time) rexel-elate--output-reads))
        (longest 0))
    (while (cdr reads)
      (setq longest (max longest (- (car reads) (cadr reads)))
            reads (cdr reads)))
    longest))

;;; Port forwards

(defun rexel-elate-server-file ()
  "Return the script of the HTTP server the scenarios run in a block.
It answers GET /file/PATH with the file PATH, any other GET with
\"served PORT PATH\", and a POST with the MD5 of what was posted.  It
listens on the port it is given, or on the Unix socket of that path."
  (let ((file (expand-file-name "serve.py" rexel-elate-files-dir)))
    (unless (file-exists-p file)
      (make-directory rexel-elate-files-dir t)
      (with-temp-file file
        (insert "import hashlib, http.server, socketserver, sys, urllib.parse
where = sys.argv[1]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def reply(self, body):
        self.send_response(200)
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)
    def do_GET(self):
        if self.path.startswith('/file/'):
            self.reply(open(urllib.parse.unquote(self.path[5:]), 'rb').read())
        else:
            self.reply(('served %s %s\\n' % (where, self.path)).encode())
    def do_POST(self):
        n = int(self.headers['Content-Length'])
        h = hashlib.md5()
        while n > 0:
            d = self.rfile.read(min(n, 65536))
            h.update(d)
            n -= len(d)
        self.reply(('md5 %s\\n' % h.hexdigest()).encode())
class U(socketserver.ThreadingMixIn, socketserver.UnixStreamServer):
    daemon_threads = True
if '/' in where:
    U(where, H).serve_forever()
else:
    http.server.ThreadingHTTPServer(('127.0.0.1', int(where)), H).serve_forever()
")))
    file))

(defun rexel-elate-serve (port)
  "Start the HTTP server of `rexel-elate-server-file' on PORT in the block.
PORT can be the path of a Unix socket.  It runs as a background job of
the block's shell."
  (rexel-elate-send (format "python3 %s %s &\n"
                            (shell-quote-argument (rexel-elate-server-file)) port)))

(defun rexel-elate-serve-stop (port)
  "Stop the block's HTTP server on PORT."
  (rexel-elate-send (format "pkill -f 'serve.py %s'\n" port)))

(defun rexel-elate-listed-p (port)
  "Return non-nil when the server listed PORT for the block."
  (with-current-buffer (rexel-elate-block)
    (and (listp rexel--ports) (assq port rexel--ports) t)))

(defun rexel-elate-forward (port &optional reverse)
  "Return the forward to PORT of the block's machine once its tunnel exists.
With REVERSE, return the reverse forward to PORT of this machine once
the server listens for it."
  (seq-find (lambda (forward)
              (and (equal port (rexel--forward-port forward))
                   (rexel--forward-block forward)
                   (if reverse
                       (and (rexel--forward-reverse forward)
                            (rexel--forward-listen-port forward))
                     (not (rexel--forward-reverse forward)))))
            rexel--forwards))

(defun rexel-elate-local (port)
  "Return the local port of the forward to PORT."
  (rexel--forward-listen-port (rexel-elate-forward port)))

(defun rexel-elate-remote (port)
  "Return the port the server listens on for the reverse forward to PORT."
  (rexel--forward-listen-port (rexel-elate-forward port t)))

(defun rexel-elate-serve-here (port)
  "Start the HTTP server of `rexel-elate-server-file' on PORT, run by Emacs.
PORT can be the path of a Unix socket."
  (make-process :name (format "rexel-elate-serve-%s" port) :noquery t
                :command (list "python3" (rexel-elate-server-file)
                               (format "%s" port))))

(defun rexel-elate-serve-here-stop (port)
  "Stop the HTTP server Emacs runs on PORT."
  (delete-process (format "rexel-elate-serve-%s" port)))

(defun rexel-elate-listening-p (port)
  "Return non-nil when a program accepts connections on PORT of this machine.
PORT can be the path of a Unix socket."
  (ignore-errors
    (delete-process
     (apply #'make-network-process :name "rexel-elate-probe" :noquery t
            (if (stringp port)
                (list :family 'local :service port)
              (list :host "127.0.0.1" :service port))))
    t))

(defvar rexel-elate--socket-dir nil
  "The directory `rexel-elate-socket-dir' made.")

(defun rexel-elate-socket-dir ()
  "Make a directory for the Unix sockets of a scenario and return it.
Its name is short, as the path of a socket has to be."
  (setq rexel-elate--socket-dir
        (file-name-as-directory (make-temp-file "/tmp/rexel-elate-sock" t))))

(defun rexel-elate-private-socket-p (path)
  "Return non-nil when PATH is a socket only its owner can connect to."
  (equal "srw-------" (file-attribute-modes (file-attributes path))))

(defun rexel-elate--curl-url (port path)
  "Return curl's arguments for PATH on PORT, a port or a Unix socket's path."
  (if (stringp port)
      (list "--unix-socket" port (concat "http://x" path))
    (list (format "http://127.0.0.1:%d%s" port path))))

(defun rexel-elate-block-curl (tag port path &rest args)
  "Type a curl of PATH on PORT of the block's machine, with ARGS, into the block.
PORT can be the path of a Unix socket.  The terminal shows curl's output
and then \"TAG=\" and its exit status."
  (rexel-elate-send
   (format "curl -s -m 60 %s %s; echo %s=$?\n"
           (mapconcat #'shell-quote-argument args " ")
           (mapconcat #'identity (rexel-elate--curl-url port path) " ")
           tag)))

(defun rexel-elate-tunnels ()
  "Return the (LABEL . OWNER) of the tunnel blocks in the block's session."
  (with-current-buffer (rexel-elate-block)
    (delq nil
          (mapcar (lambda (block)
                    (and (equal (alist-get 'creator_name block)
                                "com.superlogical.tunnel")
                         (cons (alist-get 'label block) (alist-get 'owner block))))
                  (alist-get 'blocks
                             (rexel-elate-call
                              "session.list_blocks"
                              `((session_id . ,rexel--session-id))))))))

(defvar rexel-elate--curl nil
  "The (EXIT-STATUS . OUTPUT) of the last `rexel-elate-curl', nil while it runs.")

(defun rexel-elate-curl (&rest args)
  "Run curl with ARGS in the background, for `rexel-elate-curled'."
  (setq rexel-elate--curl nil)
  (let ((buf (generate-new-buffer " rexel-elate-curl")))
    (make-process
     :name "rexel-elate-curl" :buffer buf :noquery t
     :command (append '("curl" "-s" "-m" "30") args)
     :sentinel (lambda (process _change)
                 (unless (process-live-p process)
                   (setq rexel-elate--curl
                         (cons (process-exit-status process)
                               (with-current-buffer buf (buffer-string))))
                   (kill-buffer buf))))))

(defun rexel-elate-get (port path &rest args)
  "Request PATH from PORT of this machine with curl and its ARGS.
PORT can be the path of a Unix socket."
  (apply #'rexel-elate-curl (append args (rexel-elate--curl-url port path))))

(defun rexel-elate-curled (&optional regexp)
  "Return non-nil once curl ended, with output matching REGEXP if given."
  (and rexel-elate--curl
       (or (null regexp) (string-match-p regexp (cdr rexel-elate--curl)))
       t))

(defun rexel-elate-curl-failed-p ()
  "Return non-nil once curl ended without an answer."
  (and rexel-elate--curl (/= 0 (car rexel-elate--curl))))

(defun rexel-elate-md5 (file)
  "Return the MD5 of FILE's bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (md5 (current-buffer) nil nil 'binary)))

(defvar rexel-elate-browsed nil
  "The URLs `browse-url' was asked to open, newest first.")

(setq browse-url-browser-function
      (lambda (url &rest _) (push url rexel-elate-browsed)))

(defun rexel-elate-link (text)
  "Return the position and the URI of the link whose text has TEXT, or nil.
The link is one ghostel found in the block buffer."
  (with-current-buffer (rexel-elate-block)
    (save-excursion
      (goto-char (point-min))
      (when (search-forward text nil t)
        (when-let* ((uri (ghostel--uri-at-pos (match-beginning 0))))
          (cons (match-beginning 0) uri))))))

(defun rexel-elate-open-link (text)
  "Open the link whose text has TEXT in the block buffer, as RET on it does."
  (with-current-buffer (rexel-elate-block)
    (save-excursion
      (goto-char (car (rexel-elate-link text)))
      (ghostel-open-link-at-point))))

(defun rexel-elate-leave-tunnel (label)
  "Leave a tunnel block labelled LABEL without an owner in the block's session.
Another client makes it and disconnects."
  (let ((sid (buffer-local-value 'rexel--session-id (rexel-elate-block))))
    (rexel-elate--control
     (lambda (conn)
       (rexel-elate-call "session.attach" `((session_id . ,sid)) conn)
       (rexel-elate-call "session.new_block"
                         `((session_id . ,sid)
                           (flavor . "com.superlogical.tunnel.dial")
                           (options . ((host . "localhost") (port . 9)))
                           (label . ,label))
                         conn)))))

;;; Opening URLs and files

(defun rexel-elate-owned-p ()
  "Return non-nil when this Emacs owns the block, as `rex open' in it asks."
  (with-current-buffer (rexel-elate-block)
    (equal rexel--owner (rexel--conn-client-id rexel--conn))))

(defun rexel-elate-visiting (name)
  "Return the buffer that visits a file named NAME in any directory, or nil."
  (seq-find (lambda (buffer)
              (when-let* ((file (buffer-file-name buffer)))
                (equal name (file-name-nondirectory file))))
            (buffer-list)))

;;; The ssh agent

(defvar rexel-elate--agent nil
  "The (PID . DIRECTORY) of the ssh agent `rexel-elate-agent-start' started.")

(defun rexel-elate-agent-start ()
  "Start an ssh agent that holds one new key, and return its socket.
The key's comment is rexel-elate-key, and its public half is the file
key.pub beside the socket."
  (let* ((dir (make-temp-file "/tmp/rexel-elate-agent" t))
         (socket (expand-file-name "agent" dir))
         (key (expand-file-name "key" dir))
         (process-environment (cons (concat "SSH_AUTH_SOCK=" socket)
                                    process-environment)))
    (unless (zerop (call-process "ssh-keygen" nil nil nil "-q" "-t" "ed25519"
                                 "-N" "" "-C" "rexel-elate-key" "-f" key))
      (error "Cannot make a key"))
    (with-temp-buffer
      (call-process "ssh-agent" nil t nil "-a" socket)
      (goto-char (point-min))
      (re-search-forward "SSH_AGENT_PID=\\([0-9]+\\)")
      (setq rexel-elate--agent (cons (string-to-number (match-string 1)) dir)))
    (unless (zerop (call-process "ssh-add" nil nil nil key))
      (error "Cannot add the key"))
    socket))

(defun rexel-elate-agent-stop ()
  "Stop the ssh agent of `rexel-elate-agent-start' and delete its key."
  (pcase rexel-elate--agent
    (`(,pid . ,dir)
     (ignore-errors (signal-process pid 'TERM))
     (ignore-errors (delete-directory dir t))
     (setq rexel-elate--agent nil))))

(defun rexel-elate-agent-tunnel ()
  "Return the owner of the block's session's agent tunnel of rexel, or nil."
  (cdr (assoc "rexel -R ssh-agent" (rexel-elate-tunnels))))

(defun rexel-elate-agent-left-p (sid)
  "Return non-nil when session SID holds an agent tunnel of rexel.
The server is asked on a connection of its own, which closes no tunnel
as attaching the session in rexel would."
  (rexel-elate--control
   (lambda (conn)
     (rexel-elate-call "session.attach" `((session_id . ,sid)) conn)
     (and (seq-some (lambda (block)
                      (equal (alist-get 'label block) "rexel -R ssh-agent"))
                    (alist-get 'blocks
                               (rexel-elate-call "session.list_blocks"
                                                 `((session_id . ,sid)) conn)))
          t))))

(defun rexel-elate-agent-forward ()
  "Return the ssh agent forward once the server serves it, or nil."
  (seq-find (lambda (forward)
              (and (rexel--forward-agent forward) (rexel--forward-block forward)))
            rexel--forwards))

(defun rexel-elate-agent-keys (tag)
  "Type a command that prints TAG, =, and how many of the agent's keys are ours.
That is 1 while the block's ssh reaches the agent of `rexel-elate-agent-start'."
  (rexel-elate-send (format "echo %s=$(ssh-add -l 2>&1 | grep -c rexel-elate-key)\n"
                            tag)))

(defun rexel-elate-agent-replace ()
  "Have another client replace the session's agent tunnel with its own, and leave.
Its tunnel then has no owner, and no agent answers the terminals."
  (let ((sid (buffer-local-value 'rexel--session-id (rexel-elate-block))))
    (rexel-elate--control
     (lambda (conn)
       (rexel-elate-call "session.attach" `((session_id . ,sid)) conn)
       (seq-doseq (block (alist-get 'blocks
                                    (rexel-elate-call "session.list_blocks"
                                                      `((session_id . ,sid)) conn)))
         (when (equal (alist-get 'label block) "rexel -R ssh-agent")
           (rexel-elate-call "block.close"
                             `((session_id . ,sid)
                               (block_id . ,(alist-get 'block_id block)))
                             conn)))
       (rexel-elate-call "session.new_block"
                         `((session_id . ,sid)
                           (flavor . "com.superlogical.tunnel.listen")
                           (options . ((ssh_agent . t)
                                       (client_target . "/nonexistent/agent")))
                           (label . "another client's agent"))
                         conn)))))

;;; Actions, requests and events

(defvar rexel-elate-action-call nil
  "The CALL of the newest call of the action emacs.elate-echo.")

(defun rexel-elate-label-client ()
  "Label this Emacs for the server, after the session's label, and return it."
  (customize-set-variable 'rexel-client-label (concat "emacs-" rexel-elate-label))
  rexel-client-label)

(defun rexel-elate-define-actions ()
  "Define the actions the scenarios call.
emacs.elate-echo answers with its text, emacs.elate-refuse and
emacs.elate-fail signal, and emacs.elate-ask asks first."
  (rexel-define-action
   "emacs.elate-echo"
   (lambda (args call)
     (setq rexel-elate-action-call call)
     `((text . ,(concat "echo-" (alist-get 'text args)))))
   :title "Echo"
   :args '((type . "object")
           (properties . ((text . ((type . "string")))))
           (required . ["text"])))
  (rexel-define-action "emacs.elate-refuse"
                       (lambda (&rest _) (user-error "Not now r%d" (* 6 7))))
  (rexel-define-action "emacs.elate-fail"
                       (lambda (&rest _) (error "Broke f%d" (* 6 7))))
  (rexel-define-action "emacs.elate-ask"
                       (lambda (&rest _)
                         (if (y-or-n-p "Elate asks; answer? ")
                             (format "yes-%d" (* 6 7))
                           (user-error "Declined")))))

(defun rexel-elate-declared-p ()
  "Return non-nil when the server answered the newest declaration of actions."
  (not (rexel--conn-declaring (buffer-local-value 'rexel--conn (rexel-elate-block)))))

(defun rexel-elate-do (action tag &optional client)
  "Type a command that calls ACTION, with its arguments, and prints TAG=STATUS.
It names this Emacs by its label unless CLIENT is `none'."
  (rexel-elate-send
   (format "rex %sdo %s; echo %s=$?\n"
           (if (eq client 'none) "" (format "-C %s " rexel-client-label))
           action tag)))

(defvar rexel-elate-replies nil
  "The answers of `rexel-elate-request', each (NAME RESULT ERROR).")

(defun rexel-elate-request (name target method &optional payload)
  "Call METHOD with PAYLOAD on TARGET with `rexel-request', as the request NAME.
`rexel-elate-reply' has its answer."
  (setf (alist-get name rexel-elate-replies nil t) nil)
  (rexel-request target method payload
                 (lambda (result err)
                   (setf (alist-get name rexel-elate-replies)
                         (list result err))))
  t)

(defun rexel-elate-reply (name)
  "Return (RESULT ERROR) of the request NAME, or nil while it is unanswered."
  (alist-get name rexel-elate-replies))

(defun rexel-elate-reply-code (name)
  "Return the error code of the answer to the request NAME, or nil."
  (alist-get 'code (cadr (rexel-elate-reply name))))

(defun rexel-elate-create-elsewhere (suffix)
  "As another client, create a session labelled with SUFFIX and return its ID.
This Emacs is not attached to it."
  (rexel-elate--control
   (lambda (conn)
     (alist-get 'session_id
                (rexel-elate-call "session.create"
                                  `((label . ,(concat rexel-elate-label suffix)))
                                  conn)))))

(defvar rexel-elate-events nil
  "The events `rexel-elate-note-event' got, each (TYPE NAME SESSION-ID HOST).")

(defun rexel-elate-note-event (type payload session host)
  "Note the event TYPE with PAYLOAD of SESSION on HOST.
For `rexel-event-functions'."
  (push (list type (alist-get 'name payload) session host) rexel-elate-events))

(defvar rexel-elate-states nil
  "The calls `rexel-elate-note-state' got, each (HOST STATE), the last first.")

(defun rexel-elate-note-state (host state)
  "Note the STATE of the connection to HOST, for `rexel-connection-functions'."
  (push (list host state) rexel-elate-states))

(defun rexel-elate-event-p (type name session)
  "Return non-nil when the event TYPE, of a block's NAME, came for SESSION.
The host is that of the block buffer."
  (and (member (list type name session (rexel-host (rexel-elate-block)))
               rexel-elate-events)
       t))

(provide 'rexel-setup)
;;; rexel-setup.el ends here
