;;; rexel-list.el --- List of Rex hosts, sessions and blocks -*- lexical-binding: t; -*-

;; Author: xtang
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A `special-mode' buffer listing Rex hosts, their sessions and the
;; terminal blocks in each session, attached and detached alike.
;; `rexel-list' pops to `*Rex*'; `display-buffer-alist' decides where
;; the buffer appears, such as in a side window:
;;
;;   (add-to-list 'display-buffer-alist
;;                '("\\`\\*Rex\\*\\'"
;;                  (display-buffer-in-side-window)
;;                  (side . left)
;;                  (window-width . 32)
;;                  (dedicated . t)))
;;
;; Already-connected servers (and this machine's server when live) list
;; their sessions at once; other hosts connect on demand when activated.
;; The buffer updates from `rexel--event-functions' without polling.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'ghostel)
(require 'rexel)


;;; Customization

(defgroup rexel-list nil
  "List buffer for Rex hosts, sessions and blocks."
  :group 'rexel
  :prefix "rexel-list-")

(defcustom rexel-list-icon-function nil
  "Optional function returning an icon string for an item in `rexel-list'.
When non-nil, called with (KIND &optional NAME), where KIND is
`host-local', `host-remote', `host-offline' or `block'.  For `block',
NAME is the lowercase program or title string."
  :type '(choice (const :tag "None" nil)
                 function))


;;; Faces

(defface rexel-list-host
  '((t :inherit bold))
  "Face for host headings in `rexel-list'.")

(defface rexel-list-session
  '((t :inherit shadow))
  "Face for detached session headings in `rexel-list'.")

(defface rexel-list-attached
  '((t :inherit font-lock-keyword-face))
  "Face for attached session headings in `rexel-list'.")

(defface rexel-list-detail
  '((t :inherit shadow))
  "Face for secondary annotations in `rexel-list'.")


;;; Server data

(cl-defstruct (rexel-list--server (:constructor rexel-list--make-server))
  "Server-side state fetched for one connection while `*Rex*' is open.
SESSIONS is an alist of (SID . LABEL) for all sessions on the server.
VIEWS maps session IDs to their latest `session.view' alists.
PROCESSES maps block IDs to their latest `terminal.process' reports.
STATUSES maps detached block IDs to their `terminal.program_status' records."
  (sessions nil)
  (views (make-hash-table :test #'equal))
  (processes (make-hash-table :test #'equal))
  (statuses (make-hash-table :test #'equal)))

(defconst rexel-list-buffer-name "*Rex*"
  "Name of the `rexel-list' buffer.")

(defvar rexel-list--hosts nil
  "Known hosts as (LABEL . ENDPOINTS) pairs from `rexel--hosts'.")

(defvar rexel-list--data (make-hash-table :test #'eq)
  "Map from `rexel--conn' to its `rexel-list--server' snapshot.")

(defvar rexel-list--collapsed (make-hash-table :test #'equal)
  "Set of collapsed host and session keys in `*Rex*'.")

(defvar rexel-list--render-timer nil
  "Debounced timer for re-rendering `*Rex*'.")

(defun rexel-list--server-data (conn)
  "Return the `rexel-list--server' for CONN, creating one if absent."
  (or (gethash conn rexel-list--data)
      (puthash conn (rexel-list--make-server) rexel-list--data)))

(defun rexel-list--conn-for (host)
  "Return the live `rexel--conn' for HOST, a (LABEL . ENDPOINTS) pair."
  (let ((label (car host))
        (endpoints (cdr host)))
    (seq-find (lambda (c)
                (or (equal (rexel--conn-host c) label)
                    (equal (rexel--conn-endpoints c) endpoints)))
              rexel--conns)))

(defun rexel-list--discover-hosts ()
  "Populate `rexel-list--hosts' from `rexel--hosts' and open `rexel--conns'."
  (let ((hosts (rexel--hosts)))
    (dolist (conn rexel--conns)
      (let ((label (rexel--conn-host conn)))
        (unless (assoc label hosts)
          (setq hosts
                (append hosts (list (cons label
                                          (rexel--conn-endpoints conn))))))))
    (setq rexel-list--hosts hosts)))

(defun rexel-list--fetch-session (conn sid)
  "Fetch the view and process reports for session SID on CONN."
  (when (rexel--ready-p conn)
    (rexel--request
     conn "session.view" `((session_id . ,sid))
     (lambda (view err)
       (when (and (null err) (get-buffer rexel-list-buffer-name))
         (let ((data (rexel-list--server-data conn)))
           (puthash sid view (rexel-list--server-views data))
           (when-let* ((label (alist-get 'label view)))
             (setf (alist-get sid (rexel-list--server-sessions data)
                              nil nil #'equal)
                   label))
           (rexel-list--schedule-render)
           (let ((bids (mapcar #'car (rexel--view-terminal-blocks view))))
             (rexel--with-processes
              conn sid bids
              (lambda (reports)
                (when (get-buffer rexel-list-buffer-name)
                  (let ((procs (rexel-list--server-processes data)))
                    (pcase-dolist (`(,bid . ,rep) reports)
                      (puthash bid rep procs)))
                  (rexel-list--schedule-render))))
             (dolist (bid bids)
               (unless (buffer-live-p (gethash bid (rexel--conn-blocks conn)))
                 (rexel--request
                  conn "com.superlogical.terminal.program_status"
                  `((session_id . ,sid) (block_id . ,bid))
                  (lambda (res status-err)
                    (when (and (null status-err)
                               (get-buffer rexel-list-buffer-name))
                      (let ((entries
                             (mapcar
                              (lambda (r)
                                (rexel--status-entry
                                 r (alist-get 'effective_app r)))
                              (alist-get 'records res))))
                        (puthash bid entries (rexel-list--server-statuses data))
                        (rexel-list--schedule-render))))))))))))))

(defun rexel-list--fetch-host (conn)
  "List all sessions on CONN and fetch each session's view."
  (when (rexel--ready-p conn)
    (rexel--request
     conn "session.attach_all" '((event_scope . "session"))
     (lambda (result err)
       (cond
        (err
         (message "rexel: session.attach_all: %s" (rexel--error-string err)))
        ((get-buffer rexel-list-buffer-name)
         (let ((data (rexel-list--server-data conn))
               (sessions nil))
           (seq-doseq (s (alist-get 'sessions result))
             (let* ((sid (alist-get 'session_id s))
                    (label (or (alist-get 'label s)
                               (substring sid (max 0 (- (length sid) 6))))))
               (push (cons sid label) sessions)))
           (setf (rexel-list--server-sessions data) (nreverse sessions))
           (rexel-list--schedule-render)
           (pcase-dolist (`(,sid . ,_) (rexel-list--server-sessions data))
             (rexel-list--fetch-session conn sid)))))))))

(defun rexel-list--connect-host (host &optional callback)
  "Connect to HOST, a (LABEL . ENDPOINTS) pair, and fetch its sessions.
Call optional CALLBACK with the ready connection."
  (let ((conn (rexel-list--conn-for host)))
    (if (rexel--ready-p conn)
        (progn
          (rexel-list--fetch-host conn)
          (when callback (funcall callback conn)))
      (condition-case err
          (progn
            (rexel--connect
             host
             (lambda (ready)
               (rexel-list--fetch-host ready)
               (when callback (funcall callback ready))))
            (rexel-list--schedule-render))
        (error
         (message "rexel: %s" (error-message-string err))
         (rexel-list--schedule-render))))))

(defun rexel-list--revert (&optional _ignore-auto _noconfirm)
  "Refresh known hosts and sessions in `*Rex*'."
  (rexel-list--discover-hosts)
  (dolist (host rexel-list--hosts)
    (let ((conn (rexel-list--conn-for host)))
      (cond
       ((rexel--ready-p conn)
        (rexel-list--fetch-host conn))
       ((null (car host))
        (rexel-list--connect-host host)))))
  (rexel-list--schedule-render))


;;; Events

(defun rexel-list--on-event (conn event sid payload)
  "Update `*Rex*' incrementally for EVENT on CONN and session SID.
PAYLOAD is the event alist or nil from `rexel--event-functions'."
  (when (get-buffer rexel-list-buffer-name)
    (pcase event
      ('connection-closed
       (remhash conn rexel-list--data)
       (rexel-list--schedule-render))
      ('view-applied
       (let ((existing (gethash conn rexel-list--data))
             (data (rexel-list--server-data conn)))
         (puthash sid payload (rexel-list--server-views data))
         (when-let* ((label (alist-get 'label payload)))
           (setf (alist-get sid (rexel-list--server-sessions data)
                            nil nil #'equal)
                 label))
         (if existing
             (rexel-list--schedule-render)
           ;; First view on a connection without a snapshot (e.g. after
           ;; reconnect): fetch all sessions once so subsequent
           ;; `view-applied' events update in place instead of bursting.
           (rexel-list--fetch-host conn))))
      ('process-changed
       (when-let* ((data (gethash conn rexel-list--data))
                   (bid (alist-get 'block_id payload)))
         (puthash bid payload (rexel-list--server-processes data))
         (rexel-list--schedule-render)))
      ('block-closed
       (when-let* ((data (gethash conn rexel-list--data))
                   (bid (alist-get 'block_id payload)))
         (remhash bid (rexel-list--server-processes data))
         (remhash bid (rexel-list--server-statuses data)))
       ;; Attached sessions receive `view-applied' from core; only fetch
       ;; detached ones here.
       (unless (assoc sid (rexel--conn-sessions conn))
         (rexel-list--fetch-session conn sid)))
      ('session-view-changed
       (cond
        ;; Attached sessions are refreshed by `rexel--schedule-view-refresh'.
        ((assoc sid (rexel--conn-sessions conn)))
        ((when-let* ((data (gethash conn rexel-list--data)))
           (assoc sid (rexel-list--server-sessions data)))
         (rexel-list--fetch-session conn sid))
        (t
         (rexel-list--fetch-host conn))))
      ('session-destroyed
       (when-let* ((data (gethash conn rexel-list--data)))
         (setf (rexel-list--server-sessions data)
               (assoc-delete-all sid (rexel-list--server-sessions data)))
         (remhash sid (rexel-list--server-views data)))
       (rexel-list--schedule-render))
      ('session-forgotten
       (rexel-list--schedule-render)))))


;;; Rendering

(defun rexel-list--toggle-collapsed (key)
  "Toggle collapsed state for node KEY."
  (if (gethash key rexel-list--collapsed)
      (remhash key rexel-list--collapsed)
    (puthash key t rexel-list--collapsed)))

(defun rexel-list--item-key (item)
  "Return a stable identity key for line property ITEM."
  (pcase (plist-get item :type)
    ('host    (list 'host (car (plist-get item :host))))
    ('session (list 'session (car (plist-get item :host))
                    (plist-get item :sid)))
    ('block   (list 'block (car (plist-get item :host))
                    (plist-get item :sid) (plist-get item :bid)))))

(defun rexel-list--icon (kind &optional name)
  "Return the optional icon prefix for KIND and NAME, or empty string."
  (let ((icon (and rexel-list-icon-function
                   (funcall rexel-list-icon-function kind name))))
    (if (and (stringp icon) (not (string-empty-p icon)))
        (concat icon " ")
      "")))

(defun rexel-list--short-dir (dir &optional home)
  "Return DIR shortened relative to HOME when given, else as-is."
  (when (and (stringp dir) (not (string-empty-p dir)))
    (let* ((remote (file-remote-p dir 'localname))
           (clean (directory-file-name (or remote dir)))
           (short (cond
                   (home (rexel--home-relative clean home))
                   (remote clean)
                   (t (abbreviate-file-name clean)))))
      (if (string-empty-p short) "/" short))))

(defun rexel-list--block-parts (conn block proc live)
  "Return (PRIMARY DIR HINT STATUS) describing BLOCK on CONN.
PROC is its `terminal.process' report (or nil) and LIVE its live buffer."
  (let* ((bid (alist-get 'block_id block))
         (fg (alist-get 'foreground proc))
         (prog (rexel--process-program proc))
         (title (and live
                     (let ((gt (buffer-local-value 'ghostel-title live)))
                       (and (stringp gt) (not (string-empty-p gt)) gt))))
         (blabel (let ((l (alist-get 'label block)))
                   (and (stringp l) (not (string-empty-p l)) l)))
         (primary (or title prog blabel "shell"))
         (raw-cwd (or (alist-get 'cwd fg)
                      (and live (buffer-local-value 'default-directory live))))
         (dir (rexel-list--short-dir raw-cwd (alist-get 'home proc)))
         (show-dir (and dir (not (string-search dir primary)) dir))
         (data (gethash conn rexel-list--data))
         (recs (if live
                   (buffer-local-value 'ghostel-program-status live)
                 (and data (gethash bid (rexel-list--server-statuses data)))))
         (status (and recs (ghostel-status-label recs)))
         (hint (downcase (or prog title blabel ""))))
    (list primary show-dir hint status)))

(define-button-type 'rexel-list-button
  'face nil
  'follow-link t)

(defun rexel-list--insert-block (host conn sid tab block layer)
  "Insert a line for BLOCK in TAB of session SID on HOST/CONN.
LAYER is the block's layer alist."
  (let* ((bid (alist-get 'block_id block))
         (tid (alist-get 'window_id tab))
         (buf (gethash bid (rexel--conn-blocks conn)))
         (live (and (buffer-live-p buf) buf))
         (data (gethash conn rexel-list--data))
         (proc (and data (gethash bid (rexel-list--server-processes data))))
         (item (list :type 'block :host host :conn conn :sid sid
                     :bid bid :tab-id tid))
         (note (rexel--layer-note layer))
         (start (point)))
    (pcase-let ((`(,primary ,dir ,hint ,status)
                 (rexel-list--block-parts conn block proc live)))
      (insert "    ")
      (let ((beg (point)))
        (when (and status (not (string-empty-p status)))
          (insert (string-trim-left status) " "))
        (insert (rexel-list--icon 'block hint)
                (propertize primary
                            'face (if live 'default 'rexel-list-detail)))
        (when dir
          (insert "  " (propertize dir 'face 'rexel-list-detail)))
        (unless (string-empty-p note)
          (insert (propertize note 'face 'rexel-list-detail)))
        (make-text-button beg (point)
                          :type 'rexel-list-button
                          'action (lambda (_btn) (rexel-list--activate item))))
      (insert "\n")
      (put-text-property start (point) 'rexel-list-item item))))

(defun rexel-list--insert-session (host conn sid label)
  "Insert the header and blocks for session SID (LABEL) on HOST/CONN."
  (let* ((attached (and (assoc sid (rexel--conn-sessions conn)) t))
         (skey (list 'session (car host) sid))
         (collapsed (gethash skey rexel-list--collapsed))
         (item (list :type 'session :host host :conn conn
                     :sid sid :label label))
         (start (point)))
    (insert "  ")
    (let ((beg (point)))
      (insert (propertize label 'face (if attached
                                          'rexel-list-attached
                                        'rexel-list-session)))
      (when collapsed
        (insert (propertize " ..." 'face 'rexel-list-detail)))
      (unless attached
        (insert (propertize "  detached" 'face 'rexel-list-detail)))
      (make-text-button beg (point)
                        :type 'rexel-list-button
                        'action (lambda (_btn) (rexel-list--activate item))))
    (insert "\n")
    (put-text-property start (point) 'rexel-list-item item)
    (unless collapsed
      (when-let* ((data (gethash conn rexel-list--data))
                  (view (gethash sid (rexel-list--server-views data))))
        (seq-doseq (tab (alist-get 'windows view))
          (pcase-dolist (`(,block . ,layer) (rexel--tab-terminal-blocks tab))
            (rexel-list--insert-block
             host conn sid tab block layer)))))))

(defun rexel-list--insert-host (host)
  "Insert the heading and sessions for HOST, a (LABEL . ENDPOINTS) pair."
  (let* ((label (car host))
         (conn (rexel-list--conn-for host))
         (ready (rexel--ready-p conn))
         (hkey (list 'host label))
         (collapsed (gethash hkey rexel-list--collapsed))
         (icon-kind (cond ((not ready) 'host-offline)
                          ((null label) 'host-local)
                          (t 'host-remote)))
         (state (cond (ready "")
                      ((and conn (or (rexel--conn-forwarding conn)
                                     (when-let* ((ws (rexel--conn-ws conn)))
                                       (process-live-p (websocket-conn ws)))))
                       "  connecting...")
                      (t "  disconnected")))
         (item (list :type 'host :host host :conn conn))
         (start (point)))
    (let ((beg (point)))
      (insert (rexel-list--icon icon-kind label)
              (propertize (or label "local")
                          'face (if ready 'rexel-list-host 'rexel-list-detail)))
      (when (and ready collapsed)
        (insert (propertize " ..." 'face 'rexel-list-detail)))
      (unless (string-empty-p state)
        (insert (propertize state 'face 'rexel-list-detail)))
      (make-text-button beg (point)
                        :type 'rexel-list-button
                        'action (lambda (_btn) (rexel-list--activate item))))
    (insert "\n")
    (put-text-property start (point) 'rexel-list-item item)
    (when (and ready (not collapsed))
      (let* ((data (gethash conn rexel-list--data))
             (sessions (if data
                           (rexel-list--server-sessions data)
                         (rexel--conn-sessions conn))))
        (if (null sessions)
            (insert (propertize "  (no sessions)\n" 'face 'rexel-list-detail))
          (pcase-dolist (`(,sid . ,slabel) sessions)
            (rexel-list--insert-session host conn sid slabel)))))))

(defun rexel-list--render ()
  "Re-render `*Rex*' from `rexel--conns' and `rexel-list--data'."
  (when-let* ((buf (get-buffer rexel-list-buffer-name)))
    (with-current-buffer buf
      (let* ((win (get-buffer-window buf t))
             (old-item (get-text-property (point) 'rexel-list-item))
             (old-key (and old-item (rexel-list--item-key old-item)))
             (old-start (and (window-live-p win) (window-start win)))
             (inhibit-read-only t))
        (erase-buffer)
        (if (null rexel-list--hosts)
            (insert (propertize "No Rex servers found.  Press g to refresh.\n"
                                'face 'rexel-list-detail))
          (let ((first t))
            (dolist (host rexel-list--hosts)
              (unless first (insert "\n"))
              (setq first nil)
              (rexel-list--insert-host host))))
        (goto-char (point-min))
        (when old-key
          (let ((found nil))
            (while (and (not found) (not (eobp)))
              (let ((it (get-text-property (point) 'rexel-list-item)))
                (if (and it (equal (rexel-list--item-key it) old-key))
                    (setq found (point))
                  (forward-line 1))))
            (goto-char (or found (point-min)))))
        (when (and (window-live-p win) old-start)
          (set-window-start win (min old-start (point-max)) t))))))

(defun rexel-list--schedule-render (&rest _)
  "Schedule a debounced re-render of `*Rex*'."
  (when (get-buffer rexel-list-buffer-name)
    (unless rexel-list--render-timer
      (setq rexel-list--render-timer
            (run-with-timer
             0.05 nil
             (lambda ()
               (setq rexel-list--render-timer nil)
               (rexel-list--render)))))))


;;; Commands

(defun rexel-list--item-at-point ()
  "Return the `rexel-list-item' plist at point, or signal a user error."
  (or (get-text-property (point) 'rexel-list-item)
      (get-text-property (line-beginning-position) 'rexel-list-item)
      (user-error "No Rex item at point")))

(defun rexel-list--require-conn (item)
  "Return the ready `rexel--conn' for ITEM, or signal a user error."
  (let ((conn (or (plist-get item :conn)
                  (rexel-list--conn-for (plist-get item :host)))))
    (unless (rexel--ready-p conn)
      (user-error "Rex server is not connected"))
    conn))

(defun rexel-list--activate (item)
  "Activate host, session or block ITEM."
  (pcase (plist-get item :type)
    ('host
     (let* ((host (plist-get item :host))
            (conn (rexel-list--conn-for host)))
       (if (rexel--ready-p conn)
           (progn
             (rexel-list--toggle-collapsed (list 'host (car host)))
             (rexel-list--render))
         (rexel-list--connect-host host))))
    ('session
     (rexel-list--toggle-collapsed
      (list 'session (car (plist-get item :host)) (plist-get item :sid)))
     (rexel-list--render))
    ('block
     (let ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (bid (plist-get item :bid)))
       (or (rexel--pop-to-block conn bid)
           (progn
             (ghostel-ensure-module)
             (rexel--with-session
              conn sid
              (lambda (_view)
                (unless (rexel--pop-to-block conn bid)
                  (message "rexel: the Rex block is gone"))))))))))

(defun rexel-list-next ()
  "Move point to the next Rex item."
  (interactive)
  (let ((pos (point)))
    (forward-line 1)
    (while (and (not (eobp))
                (not (get-text-property (point) 'rexel-list-item)))
      (forward-line 1))
    (unless (get-text-property (point) 'rexel-list-item)
      (goto-char pos))))

(defun rexel-list-previous ()
  "Move point to the previous Rex item."
  (interactive)
  (let ((pos (point)))
    (forward-line -1)
    (while (and (not (bobp))
                (not (get-text-property (point) 'rexel-list-item)))
      (forward-line -1))
    (unless (get-text-property (point) 'rexel-list-item)
      (goto-char pos))))

(defun rexel-list-activate ()
  "Activate the Rex item at point."
  (interactive)
  (rexel-list--activate (rexel-list--item-at-point)))

(defun rexel-list-toggle-collapse ()
  "Toggle collapsed state of the host or session at point."
  (interactive)
  (let* ((item (rexel-list--item-at-point))
         (key (pcase (plist-get item :type)
                ('host (list 'host (car (plist-get item :host))))
                ((or 'session 'block)
                 (list 'session (car (plist-get item :host))
                       (plist-get item :sid))))))
    (rexel-list--toggle-collapsed key)
    (rexel-list--render)))

(defun rexel-list-attach ()
  "Attach to the session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let ((conn (rexel-list--require-conn item))
          (sid (plist-get item :sid)))
      (ghostel-ensure-module)
      (rexel--attach-session conn sid rexel-attach-display))))

(defun rexel-list-new-tab ()
  "Open a new terminal tab in the session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (cwd (rexel--shell-directory conn)))
      (ghostel-ensure-module)
      (rexel--with-session
       conn sid
       (lambda (_view) (rexel--open-tab conn sid cwd))))))

(defun rexel-list-new-session (&optional label)
  "Create a Rex session labelled LABEL on the host at point.
Interactively, ask for LABEL only with a prefix argument, as
`rexel-new-session' does."
  (interactive
   (list (and current-prefix-arg (read-string "Session label: "))))
  (let* ((item (rexel-list--item-at-point))
         (host (plist-get item :host))
         (dir default-directory)
         (label (if rexel-session-label-function
                    (funcall rexel-session-label-function (or label ""))
                  label))
         (create (lambda (conn)
                   (let ((default-directory dir))
                     (rexel--create-session
                      conn label (rexel--shell-directory conn)
                      (lambda (sid) (rexel--attach-session conn sid)))))))
    (ghostel-ensure-module)
    (let ((conn (rexel-list--conn-for host)))
      (if (rexel--ready-p conn)
          (funcall create conn)
        (rexel-list--connect-host host create)))))

(defun rexel-list-detach ()
  "Detach from the attached session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (buf (seq-find (lambda (b)
                            (and (eq (buffer-local-value 'rexel--conn b) conn)
                                 (equal (rexel-session-id b) sid)))
                          (rexel-block-buffers))))
      (unless buf
        (user-error "Session is not attached"))
      (with-current-buffer buf
        (rexel-detach)))))

(defun rexel-list-rename-session ()
  "Rename the session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (data (gethash conn rexel-list--data))
           (current (or (and data
                             (alist-get sid (rexel-list--server-sessions data)
                                        nil nil #'equal))
                        (alist-get sid (rexel--conn-sessions conn)
                                   nil nil #'equal)
                        ""))
           (label (read-string "Session label: " current)))
      (rexel--rename-session
       conn sid label
       (lambda (_result err)
         (if err
             (message "rexel: session.set_label: %s" (rexel--error-string err))
           (rexel-list--fetch-session conn sid)))))))

(defun rexel-list-close-block ()
  "Close the terminal block at point, honoring `rexel-undoable-close'."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (eq (plist-get item :type) 'block)
      (user-error "Point is not on a block"))
    (let* ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (bid (plist-get item :bid))
           (buf (gethash bid (rexel--conn-blocks conn)))
           (running (and (buffer-live-p buf)
                         (with-current-buffer buf
                           (ghostel-command-running-p)))))
      (when (or (and (buffer-live-p buf) (not running))
                (yes-or-no-p "Close this Rex block? "))
        (rexel--close-block conn sid bid)))))

(defun rexel-list-destroy-session ()
  "Destroy the session at point after confirmation."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (data (gethash conn rexel-list--data))
           (label (or (and data
                           (alist-get sid (rexel-list--server-sessions data)
                                      nil nil #'equal))
                      sid)))
      (rexel--destroy-session conn sid label t))))

(defun rexel-list-sync-layout ()
  "Rebuild frame windows from the layout of the tab at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (eq (plist-get item :type) 'block)
      (user-error "Point is not on a block"))
    (let* ((conn (rexel-list--require-conn item))
           (sid (plist-get item :sid))
           (bid (plist-get item :bid))
           (buf (gethash bid (rexel--conn-blocks conn))))
      (if (buffer-live-p buf)
          (with-current-buffer buf
            (rexel-sync-layout))
        (ghostel-ensure-module)
        (rexel--with-session
         conn sid
         (lambda (view)
           (when-let* ((tab (or (rexel--block-tab view bid)
                                (rexel--active-tab view))))
             (rexel--show-tab conn sid view tab))))))))


;;; Mode

(defvar rexel-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'rexel-list-next)
    (define-key map (kbd "p") #'rexel-list-previous)
    (define-key map (kbd "RET") #'rexel-list-activate)
    (define-key map (kbd "TAB") #'rexel-list-toggle-collapse)
    (define-key map (kbd "c") #'rexel-list-new-tab)
    (define-key map (kbd "N") #'rexel-list-new-session)
    (define-key map (kbd "a") #'rexel-list-attach)
    (define-key map (kbd "d") #'rexel-list-detach)
    (define-key map (kbd "$") #'rexel-list-rename-session)
    (define-key map (kbd "x") #'rexel-list-close-block)
    (define-key map (kbd "K") #'rexel-list-destroy-session)
    (define-key map (kbd "=") #'rexel-list-sync-layout)
    map)
  "Keymap for `rexel-list-mode'.")

(defun rexel-list--cleanup ()
  "Tear down hooks, timers and cached snapshots when `*Rex*' is killed."
  (remove-hook 'rexel--event-functions #'rexel-list--on-event)
  (remove-hook 'rexel-block-mode-hook #'rexel-list--schedule-render)
  (remove-hook 'ghostel-program-status-functions #'rexel-list--schedule-render)
  (when rexel-list--render-timer
    (cancel-timer rexel-list--render-timer)
    (setq rexel-list--render-timer nil))
  (clrhash rexel-list--data))

(define-derived-mode rexel-list-mode special-mode "Rex"
  "Major mode for listing Rex hosts, sessions and terminal blocks."
  (setq-local truncate-lines t
              revert-buffer-function #'rexel-list--revert)
  (add-hook 'kill-buffer-hook #'rexel-list--cleanup nil t)
  (add-hook 'rexel--event-functions #'rexel-list--on-event)
  (add-hook 'rexel-block-mode-hook #'rexel-list--schedule-render)
  (add-hook 'ghostel-program-status-functions #'rexel-list--schedule-render))

;;;###autoload
(defun rexel-list ()
  "Display the list of Rex hosts, sessions and terminal blocks."
  (interactive)
  (let ((dir default-directory)
        (buf (get-buffer-create rexel-list-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'rexel-list-mode)
        (rexel-list-mode))
      (setq default-directory dir)
      (revert-buffer nil t))
    (pop-to-buffer buf)))

(provide 'rexel-list)

;;; rexel-list.el ends here
