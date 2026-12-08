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
;;                  (dedicated . t)
;;                  (window-parameters . ((no-delete-other-windows . t)))))
;;
;; Already-connected servers (and this machine's server when live) list
;; their sessions at once; other hosts connect on demand when activated.
;; The buffer updates from `rexel-event-functions' and
;; `rexel-connection-functions' without polling.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'ghostel)
(require 'rexel)


;;; Server data

(cl-defstruct (rexel-list--server (:constructor rexel-list--make-server))
  "Server-side state fetched for one host while `*Rex*' is open.
SESSIONS is an alist of (SID . LABEL) for all sessions on the server.
VIEWS maps session IDs to their latest `session.view' alists.
PROCESSES maps block IDs to their latest `terminal.process' reports.
STATUSES maps detached block IDs to their `terminal.program_status' entries."
  (sessions nil)
  (views (make-hash-table :test #'equal))
  (processes (make-hash-table :test #'equal))
  (statuses (make-hash-table :test #'equal)))

(defconst rexel-list-buffer-name "*Rex*"
  "Name of the `rexel-list' buffer.")

(defconst rexel-list--terminal-creator "com.superlogical.terminal"
  "Creator name of Rex terminal blocks.")

(defconst rexel-list--display-action
  '(display-buffer-use-some-window (inhibit-same-window . t))
  "`display-buffer' action used when showing a block from `*Rex*'.")

(defvar rexel-list--hosts nil
  "Known host labels, each a string or nil for this machine's server.")

(defvar rexel-list--data (make-hash-table :test #'equal)
  "Map from host label to its `rexel-list--server' snapshot.")

(defvar rexel-list--conn-state (make-hash-table :test #'equal)
  "Map from host label to transient state (`connecting' or `lost').")

(defvar rexel-list--collapsed (make-hash-table :test #'equal)
  "Set of collapsed host and session keys in `*Rex*'.")

(defvar rexel-list--render-timer nil
  "Debounced timer for re-rendering `*Rex*'.")

(defun rexel-list--error-string (err)
  "Return a readable string for an error alist ERR from `rexel-request'."
  (or (alist-get 'message err)
      (alist-get 'code err)
      "unknown error"))

(defun rexel-list--server-data (host)
  "Return the `rexel-list--server' for HOST, creating one if absent."
  (or (gethash host rexel-list--data)
      (puthash host (rexel-list--make-server) rexel-list--data)))

(defun rexel-list--connected-p (host)
  "Return non-nil if Emacs has an open connection to HOST."
  (and (member host (rexel-connected-hosts)) t))

(defun rexel-list--block-buffer (host bid)
  "Return the live buffer showing block BID on HOST, or nil."
  (when-let* ((buf (rexel-block-buffer bid))
              ((equal (rexel-host buf) host)))
    buf))

(defun rexel-list--tab-terminal-blocks (tab)
  "Return TAB's terminal blocks as (BLOCK . LAYER), tiled layer first."
  (let (blocks)
    (seq-doseq (layer (alist-get 'layers tab))
      (seq-doseq (block (alist-get 'blocks layer))
        (when (equal (alist-get 'creator_name block)
                     rexel-list--terminal-creator)
          (push (cons block layer) blocks))))
    (nreverse blocks)))

(defun rexel-list--view-terminal-block-ids (view)
  "Return the block IDs of all terminal blocks in VIEW."
  (let (bids)
    (seq-doseq (tab (alist-get 'windows view))
      (pcase-dolist (`(,block . ,_) (rexel-list--tab-terminal-blocks tab))
        (push (alist-get 'block_id block) bids)))
    (nreverse bids)))

(defun rexel-list--layer-note (layer)
  "Return \" (floating)\" or \" (minimized)\" for LAYER above tiled, else \"\"."
  (cond ((equal (alist-get 'state layer) "minimized") " (minimized)")
        ((equal (alist-get 'kind layer) "tiled") "")
        (t " (floating)")))

(defun rexel-list--home-relative (dir home)
  "Return DIR with a leading HOME directory written as ~."
  (let ((home (and home (file-name-as-directory home))))
    (cond ((null home) dir)
          ((equal (file-name-as-directory dir) home) "~")
          ((string-prefix-p home dir) (concat "~/" (substring dir (length home))))
          (t dir))))

(defun rexel-list--block-description (block process)
  "Describe BLOCK from its `terminal.process' report PROCESS, or its label."
  (let* ((fg (alist-get 'foreground process))
         (program (seq-some (lambda (key) (alist-get key fg))
                            '(script argv0 name)))
         (cwd (alist-get 'cwd fg)))
    (if (or (null program) (member (alist-get 'name fg) '(nil "login" "rex")))
        (let ((label (alist-get 'label block)))
          (if (member label '(nil "")) "block" label))
      (concat (string-remove-prefix "-" (file-name-nondirectory program))
              (when cwd
                (concat " in " (rexel-list--home-relative
                                cwd (alist-get 'home process))))))))

(defun rexel-list--discover-hosts ()
  "Populate `rexel-list--hosts' from known and connected Rex servers."
  (let ((hosts (copy-sequence (rexel-known-hosts))))
    (dolist (host (rexel-connected-hosts))
      (unless (member host hosts)
        (setq hosts (append hosts (list host)))))
    (setq rexel-list--hosts hosts)))

(defun rexel-list--fetch-session (host sid)
  "Fetch the view, process reports and detached statuses for SID on HOST."
  (when (rexel-list--connected-p host)
    (rexel-request
     host "session.view" `((session_id . ,sid))
     (lambda (view err)
       (when (and (null err) (get-buffer rexel-list-buffer-name))
         (let ((data (rexel-list--server-data host)))
           (puthash sid view (rexel-list--server-views data))
           (when-let* ((label (alist-get 'label view)))
             (setf (alist-get sid (rexel-list--server-sessions data)
                              nil nil #'equal)
                   label))
           (rexel-list--schedule-render)
           (dolist (bid (rexel-list--view-terminal-block-ids view))
             (rexel-request
              host "com.superlogical.terminal.process"
              `((session_id . ,sid) (block_id . ,bid))
              (lambda (res proc-err)
                (when (and (null proc-err)
                           (get-buffer rexel-list-buffer-name))
                  (puthash bid res (rexel-list--server-processes data))
                  (rexel-list--schedule-render))))
             (unless (rexel-list--block-buffer host bid)
               (rexel-request
                host "com.superlogical.terminal.program_status"
                `((session_id . ,sid) (block_id . ,bid))
                (lambda (res status-err)
                  (when (and (null status-err)
                             (get-buffer rexel-list-buffer-name))
                    (puthash bid
                             (mapcar #'rexel-status-entry
                                     (alist-get 'records res))
                             (rexel-list--server-statuses data))
                    (rexel-list--schedule-render))))))))))))

(defun rexel-list--fetch-host (host)
  "Subscribe to events on HOST, list its sessions and fetch their views."
  (when (rexel-list--connected-p host)
    (rexel-request
     host "session.attach_all" '((event_scope . "all"))
     (lambda (result err)
       (cond
        (err
         (message "rexel: session.attach_all: %s"
                  (rexel-list--error-string err)))
        ((get-buffer rexel-list-buffer-name)
         (let ((data (rexel-list--server-data host))
               (sessions nil))
           (seq-doseq (s (alist-get 'sessions result))
             (let* ((sid (alist-get 'session_id s))
                    (label (or (alist-get 'label s)
                               (substring sid (max 0 (- (length sid) 6))))))
               (push (cons sid label) sessions)))
           (setf (rexel-list--server-sessions data) (nreverse sessions))
           (rexel-list--schedule-render)
           (pcase-dolist (`(,sid . ,_) (rexel-list--server-sessions data))
             (rexel-list--fetch-session host sid)))))))))

(defun rexel-list--connect-host (host &optional callback)
  "Connect to HOST and fetch its sessions.
Call optional CALLBACK without arguments once the connection is open."
  (if (rexel-list--connected-p host)
      (progn
        (rexel-list--fetch-host host)
        (when callback (funcall callback)))
    (puthash host 'connecting rexel-list--conn-state)
    (rexel-list--schedule-render)
    (condition-case err
        (rexel-connect host callback)
      (error
       (remhash host rexel-list--conn-state)
       (message "rexel: %s" (error-message-string err))
       (rexel-list--schedule-render)))))

(defun rexel-list--revert (&optional _ignore-auto _noconfirm)
  "Refresh known hosts and sessions in `*Rex*'."
  (rexel-list--discover-hosts)
  (dolist (host rexel-list--hosts)
    (cond
     ((rexel-list--connected-p host)
      (rexel-list--fetch-host host))
     ((null host)
      (rexel-list--connect-host host))))
  (rexel-list--schedule-render))


;;; Events

(defun rexel-list--drop-session (host sid)
  "Drop session SID from HOST's cached snapshot."
  (when-let* ((data (gethash host rexel-list--data)))
    (setf (rexel-list--server-sessions data)
          (assoc-delete-all sid (rexel-list--server-sessions data)))
    (remhash sid (rexel-list--server-views data))))

(defun rexel-list--on-connection (host state)
  "Update `*Rex*' when HOST's connection enters STATE.
Installed on `rexel-connection-functions'."
  (when (get-buffer rexel-list-buffer-name)
    (pcase state
      ('connected
       (remhash host rexel-list--conn-state)
       (unless (member host rexel-list--hosts)
         (setq rexel-list--hosts (append rexel-list--hosts (list host))))
       (rexel-list--fetch-host host)
       (rexel-list--schedule-render))
      ('lost
       (puthash host 'lost rexel-list--conn-state)
       (rexel-list--schedule-render))
      ('closed
       (remhash host rexel-list--conn-state)
       (remhash host rexel-list--data)
       (rexel-list--schedule-render)))))

(defun rexel-list--on-server-event (type payload sid host)
  "Update `*Rex*' incrementally for server event TYPE with PAYLOAD.
SID is the session ID (nil for server-level events) and HOST the server
label, as passed to `rexel-event-functions'."
  (when (get-buffer rexel-list-buffer-name)
    (pcase type
      ("session_created"
       (rexel-list--fetch-host host))
      ("session_destroyed"
       (rexel-list--drop-session host (or sid (alist-get 'session_id payload)))
       (rexel-list--schedule-render))
      ("session_view_changed"
       (if (when-let* ((data (gethash host rexel-list--data)))
             (assoc sid (rexel-list--server-sessions data)))
           (rexel-list--fetch-session host sid)
         (rexel-list--fetch-host host)))
      ("block_closed"
       (when-let* ((data (gethash host rexel-list--data))
                   (bid (alist-get 'block_id payload)))
         (remhash bid (rexel-list--server-processes data))
         (remhash bid (rexel-list--server-statuses data)))
       (rexel-list--fetch-session host sid))
      ((or "client_connected" "client_disconnected")
       (rexel-list--schedule-render))
      ("block_event"
       (when (equal (alist-get 'creator_name payload)
                    rexel-list--terminal-creator)
         (when-let* ((data (gethash host rexel-list--data))
                     (bid (alist-get 'block_id payload)))
           (let ((event (alist-get 'payload payload)))
             (pcase (alist-get 'name payload)
               ("process_changed"
                (puthash bid event (rexel-list--server-processes data))
                (rexel-list--schedule-render))
               ("program_status_changed"
                (when-let* ((record (alist-get 'record event)))
                  (let ((entry (rexel-status-entry record))
                        (statuses (rexel-list--server-statuses data)))
                    (setf (alist-get (car entry) (gethash bid statuses)
                                     nil nil #'equal)
                          (cdr entry))
                    (rexel-list--schedule-render))))
               ("program_status_removed"
                (when-let* ((ids (alist-get 'ids event))
                            (statuses (rexel-list--server-statuses data))
                            (cur (gethash bid statuses)))
                  (puthash bid
                           (seq-remove (lambda (e)
                                         (seq-contains-p ids (car e)))
                                       cur)
                           statuses)
                  (rexel-list--schedule-render)))))))))))


;;; Rendering

(defun rexel-list--toggle-collapsed (key)
  "Toggle collapsed state for node KEY."
  (if (gethash key rexel-list--collapsed)
      (remhash key rexel-list--collapsed)
    (puthash key t rexel-list--collapsed)))

(defun rexel-list--item-key (item)
  "Return a stable identity key for line property ITEM."
  (pcase (plist-get item :type)
    ('host    (list 'host (plist-get item :host)))
    ('session (list 'session (plist-get item :host)
                    (plist-get item :sid)))
    ('block   (list 'block (plist-get item :host)
                    (plist-get item :sid) (plist-get item :bid)))))

(defun rexel-list--block-label (block proc live)
  "Return the text describing BLOCK, using PROC and its LIVE buffer."
  (or (and live
           (let ((title (buffer-local-value 'ghostel-title live)))
             (and (stringp title) (not (string-empty-p title)) title)))
      (rexel-list--block-description block proc)))

(define-button-type 'rexel-list-button
  'face nil
  'follow-link t)

(defun rexel-list--insert-block (host sid block layer)
  "Insert a line for BLOCK of session SID on HOST.
LAYER is the block's layer alist."
  (let* ((bid (alist-get 'block_id block))
         (live (rexel-list--block-buffer host bid))
         (data (gethash host rexel-list--data))
         (proc (and data (gethash bid (rexel-list--server-processes data))))
         (recs (if live
                   (buffer-local-value 'ghostel-program-status live)
                 (and data (gethash bid (rexel-list--server-statuses data)))))
         (status (and recs (ghostel-status-label recs)))
         (note (rexel-list--layer-note layer))
         (item (list :type 'block :host host :sid sid :bid bid))
         (start (point)))
    (insert "    ")
    (let ((beg (point)))
      (when (and status (not (string-empty-p status)))
        (insert (string-trim-left status) " "))
      (insert (propertize (rexel-list--block-label block proc live)
                          'face (if live 'default 'shadow)))
      (unless (string-empty-p note)
        (insert (propertize note 'face 'shadow)))
      (make-text-button beg (point)
                        :type 'rexel-list-button
                        'action (lambda (_btn) (rexel-list--activate item))))
    (insert "\n")
    (put-text-property start (point) 'rexel-list-item item)))

(defun rexel-list--insert-session (host sid label)
  "Insert the header and blocks for session SID (LABEL) on HOST."
  (let* ((attached (rexel-attached-p host sid))
         (collapsed (gethash (list 'session host sid) rexel-list--collapsed))
         (item (list :type 'session :host host :sid sid))
         (start (point)))
    (insert "  ")
    (let ((beg (point)))
      (insert (propertize label
                          'face (if attached 'font-lock-keyword-face 'shadow)))
      (when collapsed
        (insert (propertize " ..." 'face 'shadow)))
      (unless attached
        (insert (propertize "  detached" 'face 'shadow)))
      (make-text-button beg (point)
                        :type 'rexel-list-button
                        'action (lambda (_btn) (rexel-list--activate item))))
    (insert "\n")
    (put-text-property start (point) 'rexel-list-item item)
    (unless collapsed
      (when-let* ((data (gethash host rexel-list--data))
                  (view (gethash sid (rexel-list--server-views data))))
        (seq-doseq (tab (alist-get 'windows view))
          (pcase-dolist (`(,block . ,layer)
                         (rexel-list--tab-terminal-blocks tab))
            (rexel-list--insert-block host sid block layer)))))))

(defun rexel-list--insert-host (host)
  "Insert the heading and sessions for HOST."
  (let* ((ready (rexel-list--connected-p host))
         (collapsed (gethash (list 'host host) rexel-list--collapsed))
         (conn-state (gethash host rexel-list--conn-state))
         (state (cond (ready "")
                      ((eq conn-state 'lost) "  reconnecting...")
                      ((eq conn-state 'connecting) "  connecting...")
                      (t "  disconnected")))
         (item (list :type 'host :host host))
         (start (point)))
    (let ((beg (point)))
      (insert (propertize (or host "local")
                          'face (if ready 'bold 'shadow)))
      (when (and ready collapsed)
        (insert (propertize " ..." 'face 'shadow)))
      (unless (string-empty-p state)
        (insert (propertize state 'face 'shadow)))
      (make-text-button beg (point)
                        :type 'rexel-list-button
                        'action (lambda (_btn) (rexel-list--activate item))))
    (insert "\n")
    (put-text-property start (point) 'rexel-list-item item)
    (when (and ready (not collapsed))
      (when-let* ((data (gethash host rexel-list--data)))
        (let ((sessions (rexel-list--server-sessions data)))
          (if (null sessions)
              (insert (propertize "  (no sessions)\n" 'face 'shadow))
            (pcase-dolist (`(,sid . ,slabel) sessions)
              (rexel-list--insert-session host sid slabel))))))))

(defun rexel-list--render ()
  "Re-render `*Rex*' from connected hosts and `rexel-list--data'."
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
                                'face 'shadow))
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

(defun rexel-list--require-connected (host)
  "Ensure HOST has an open connection, or signal a user error."
  (unless (rexel-list--connected-p host)
    (user-error "Rex server is not connected"))
  host)

(defun rexel-list--session-at-point ()
  "Return (HOST SID LABEL) for the session or block at point."
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((host (rexel-list--require-connected (plist-get item :host)))
           (sid (plist-get item :sid))
           (data (gethash host rexel-list--data))
           (label (and data
                       (alist-get sid (rexel-list--server-sessions data)
                                  nil nil #'equal))))
      (list host sid label))))

(defun rexel-list--activate (item)
  "Activate host, session or block ITEM."
  (pcase (plist-get item :type)
    ('host
     (let ((host (plist-get item :host)))
       (if (rexel-list--connected-p host)
           (progn
             (rexel-list--toggle-collapsed (list 'host host))
             (rexel-list--render))
         (rexel-list--connect-host host))))
    ('session
     (rexel-list--toggle-collapsed
      (list 'session (plist-get item :host) (plist-get item :sid)))
     (rexel-list--render))
    ('block
     (let ((host (rexel-list--require-connected (plist-get item :host)))
           (sid (plist-get item :sid))
           (bid (plist-get item :bid)))
       (rexel-show-block host sid bid rexel-list--display-action)))))

(defun rexel-list--move (step)
  "Move point by STEP lines to the next Rex item, staying put if none."
  (let ((pos (point)))
    (forward-line step)
    (while (and (not (if (> step 0) (eobp) (bobp)))
                (not (get-text-property (point) 'rexel-list-item)))
      (forward-line step))
    (unless (get-text-property (point) 'rexel-list-item)
      (goto-char pos))))

(defun rexel-list-next ()
  "Move point to the next Rex item."
  (interactive)
  (rexel-list--move 1))

(defun rexel-list-previous ()
  "Move point to the previous Rex item."
  (interactive)
  (rexel-list--move -1))

(defun rexel-list-activate ()
  "Activate the Rex item at point."
  (interactive)
  (rexel-list--activate (rexel-list--item-at-point)))

(defun rexel-list-toggle-collapse ()
  "Toggle collapsed state of the host or session at point."
  (interactive)
  (let* ((item (rexel-list--item-at-point))
         (key (pcase (plist-get item :type)
                ('host (list 'host (plist-get item :host)))
                ((or 'session 'block)
                 (list 'session (plist-get item :host)
                       (plist-get item :sid))))))
    (rexel-list--toggle-collapsed key)
    (rexel-list--render)))

(defun rexel-list-attach ()
  "Attach to the session at point."
  (interactive)
  (pcase-let ((`(,host ,sid ,_) (rexel-list--session-at-point)))
    (rexel-attach-session host sid)))

(defun rexel-list-new-tab ()
  "Open a new terminal tab in the session at point."
  (interactive)
  (pcase-let ((`(,host ,sid ,_) (rexel-list--session-at-point)))
    (rexel-create-tab
     host sid nil
     (lambda (new-sid new-bid)
       (rexel-show-block host new-sid new-bid rexel-list--display-action)))))

(defun rexel-list-new-session (&optional label)
  "Create a Rex session labelled LABEL on the host at point.
Interactively, ask for LABEL only with a prefix argument, as
`rexel-new-session' does."
  (interactive
   (list (and current-prefix-arg (read-string "Session label: "))))
  (let* ((item (rexel-list--item-at-point))
         (host (plist-get item :host))
         (dir default-directory)
         (create
          (lambda ()
            (let ((default-directory dir))
              (rexel-create-session
               host label
               (lambda (sid bid)
                 (rexel-show-block host sid bid
                                   rexel-list--display-action)))))))
    (if (rexel-list--connected-p host)
        (funcall create)
      (rexel-list--connect-host host create))))

(defun rexel-list-detach ()
  "Detach from the attached session at point."
  (interactive)
  (pcase-let ((`(,host ,sid ,_) (rexel-list--session-at-point)))
    (unless (rexel-attached-p host sid)
      (user-error "Session is not attached"))
    (rexel-detach-session host sid)))

(defun rexel-list-rename-session ()
  "Rename the session at point."
  (interactive)
  (pcase-let* ((`(,host ,sid ,current) (rexel-list--session-at-point))
               (label (read-string "Session label: " (or current ""))))
    (rexel-request
     host "session.set_label"
     `((session_id . ,sid) (label . ,label))
     (lambda (_result err)
       (if err
           (message "rexel: session.set_label: %s"
                    (rexel-list--error-string err))
         (rexel-list--fetch-session host sid))))))

(defun rexel-list-close-block ()
  "Close the terminal block at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (eq (plist-get item :type) 'block)
      (user-error "Point is not on a block"))
    (let* ((host (rexel-list--require-connected (plist-get item :host)))
           (sid (plist-get item :sid))
           (bid (plist-get item :bid))
           (buf (rexel-list--block-buffer host bid)))
      (if buf
          (with-current-buffer buf
            (rexel-close-block))
        (when (yes-or-no-p "Close this Rex block? ")
          (rexel-request host "block.close"
                         `((session_id . ,sid) (block_id . ,bid))))))))

(defun rexel-list-destroy-session ()
  "Destroy the session at point after confirmation."
  (interactive)
  (pcase-let ((`(,host ,sid ,label) (rexel-list--session-at-point)))
    (when (yes-or-no-p
           (format "Destroy Rex session %s and its programs? " (or label sid)))
      (rexel-request host "session.destroy" `((session_id . ,sid))))))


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
    map)
  "Keymap for `rexel-list-mode'.")

(defun rexel-list--cleanup ()
  "Tear down hooks, timers and cached snapshots when `*Rex*' is killed."
  (remove-hook 'rexel-event-functions #'rexel-list--on-server-event)
  (remove-hook 'rexel-connection-functions #'rexel-list--on-connection)
  (remove-hook 'rexel-block-mode-hook #'rexel-list--schedule-render)
  (remove-hook 'ghostel-program-status-functions #'rexel-list--schedule-render)
  (when rexel-list--render-timer
    (cancel-timer rexel-list--render-timer)
    (setq rexel-list--render-timer nil))
  (clrhash rexel-list--data)
  (clrhash rexel-list--conn-state))

(define-derived-mode rexel-list-mode special-mode "Rex"
  "Major mode for listing Rex hosts, sessions and terminal blocks."
  (setq-local truncate-lines t
              revert-buffer-function #'rexel-list--revert)
  (add-hook 'kill-buffer-hook #'rexel-list--cleanup nil t)
  (add-hook 'rexel-event-functions #'rexel-list--on-server-event)
  (add-hook 'rexel-connection-functions #'rexel-list--on-connection)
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
