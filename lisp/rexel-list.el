;;; rexel-list.el --- List of Rex hosts, sessions and blocks -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Daniel Kraus <daniel@kraus.my>

;; Author: Daniel Kraus <daniel@kraus.my>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A list buffer showing Rex hosts, sessions and terminal blocks,
;; attached and detached alike.  `rexel-list' pops to the buffer;
;; `display-buffer-alist' decides where it appears, such as in a side
;; window:
;;
;;   (add-to-list 'display-buffer-alist
;;                '("\\`\\*Rex\\*\\'"
;;                  (display-buffer-in-side-window)
;;                  (side . left)
;;                  (slot . -1)
;;                  (window-width . 32)
;;                  (dedicated . t)
;;                  (window-parameters . ((no-delete-other-windows . t)))))
;;
;; This machine's server connects automatically when live; remote hosts
;; connect on demand when activated, unless `rexel-list-auto-connect-hosts'
;; names them.  `rexel-list-jump' and `rexel-list-jump-session' pick a
;; block or session with `completing-read'.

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

(defcustom rexel-list-auto-connect-hosts nil
  "Which remote Rex hosts `rexel-list' connects to automatically.
This machine's server always connects when live.  When nil, remote
hosts are listed and connect when activated.  When t, every known
host connects on open or revert.  A list of host label strings names
the remote hosts to connect automatically."
  :type '(choice (const :tag "On demand" nil)
                 (const :tag "All known hosts" t)
                 (repeat :tag "Named remote hosts" string)))

(defcustom rexel-list-local-host-label
  (if (eq system-type 'darwin) "This Mac" "Local")
  "Label shown for this machine's Rex server."
  :type 'string)

(defcustom rexel-list-show-directory t
  "Non-nil to show a block's shortened working directory."
  :type 'boolean)

(defcustom rexel-list-show-status t
  "Non-nil to show program status labels reported by Rex and ghostel."
  :type 'boolean)

(defcustom rexel-list-icon-function #'rexel-list-default-icon
  "Function returning an icon string for an item in `rexel-list'.
Called with (KIND &optional NAME), where KIND is one of `host-local',
`host-remote', `host-offline', `block', `add', `expanded' or
`collapsed'.  For `block', NAME is the lowercase program or title
string, or nil."
  :type 'function)


;;; Faces

(defface rexel-list-host
  '((t :inherit bold))
  "Face for connected host lines in `rexel-list'.")

(defface rexel-list-host-offline
  '((t :inherit shadow))
  "Face for disconnected or unreachable host lines in `rexel-list'.")

(defface rexel-list-session
  '((t :inherit shadow))
  "Face for detached session lines in `rexel-list'.")

(defface rexel-list-session-attached
  '((t :inherit font-lock-keyword-face))
  "Face for attached session lines in `rexel-list'.")

(defface rexel-list-block
  '((t :inherit default))
  "Face for attached terminal block lines in `rexel-list'.")

(defface rexel-list-block-detached
  '((t :inherit shadow))
  "Face for terminal block lines of detached sessions.")

(defface rexel-list-block-active
  '((t :inherit (region bold) :extend t))
  "Face for the currently active terminal block in `rexel-list'.")

(defface rexel-list-directory
  '((t :inherit shadow))
  "Face for working directory annotations in `rexel-list'.")

(defface rexel-list-status
  '((t :inherit warning))
  "Face for program status annotations in `rexel-list'.")

(defface rexel-list-button
  '((t :inherit shadow))
  "Face for inline action buttons in `rexel-list'.")


;;; Data Structures & State

(cl-defstruct (rexel-list--host (:constructor rexel-list--make-host))
  "One Rex server entry in `rexel-list'.
LABEL is nil for this machine's server.  STATUS is one of
`disconnected', `connecting', `connected' or `error'."
  label endpoints (status 'disconnected) error conn sessions)

(cl-defstruct (rexel-list--session (:constructor rexel-list--make-session))
  "One Rex session entry in `rexel-list'."
  id label attached blocks)

(cl-defstruct (rexel-list--block (:constructor rexel-list--make-block))
  "One terminal block entry in `rexel-list'."
  id tab-id tab-name title program cwd buffer status-text)

(defconst rexel-list-buffer-name "*Rex*"
  "Name of the `rexel-list' buffer.")

(defconst rexel-list--attach-all-payload '((event_scope . "session"))
  "Payload for `session.attach_all' to list and subscribe to sessions.")

(defvar rexel-list--hosts nil
  "Ordered list of `rexel-list--host' entries.")

(defvar rexel-list--collapsed (make-hash-table :test #'equal)
  "Set of collapsed host and session keys in `rexel-list'.")

(defvar rexel-list--active-block-id nil
  "Block ID of the most recently selected Rex block buffer.")

(defvar rexel-list--render-timer nil
  "Debounced timer for re-rendering `rexel-list-buffer-name'.")

(defvar rexel-list--hooks-installed nil
  "Non-nil while `rexel-list' global hooks are installed.")

(defvar rexel-list--jump-history nil
  "Minibuffer history for `rexel-list-jump'.")

(defvar rexel-list--session-jump-history nil
  "Minibuffer history for `rexel-list-jump-session'.")


;;; Formatting Helpers

(defun rexel-list-default-icon (kind &optional _name)
  "Return a Unicode icon string for KIND.
NAME is ignored by the default implementation."
  (pcase kind
    ('host-local   "⌂")
    ('host-remote  "⌘")
    ('host-offline "○")
    ('block        "›")
    ('add          "+")
    ('expanded     "▾")
    ('collapsed    "▸")
    (_             "")))

(defun rexel-list--icon (kind &optional name)
  "Return the icon string for KIND and optional NAME."
  (or (funcall rexel-list-icon-function kind name) ""))

(defun rexel-list--host-name (label)
  "Return display label for host LABEL (nil for this machine)."
  (or label rexel-list-local-host-label))

(defun rexel-list--session-name (host-label label)
  "Return session LABEL qualified with HOST-LABEL for remote hosts."
  (if host-label
      (format "%s@%s" label host-label)
    label))

(defun rexel-list--collapsed-p (key)
  "Return non-nil when tree node KEY is collapsed."
  (gethash key rexel-list--collapsed))

(defun rexel-list--toggle-collapsed (key)
  "Toggle collapsed state of tree node KEY."
  (if (gethash key rexel-list--collapsed)
      (remhash key rexel-list--collapsed)
    (puthash key t rexel-list--collapsed)))

(defun rexel-list--abbreviate-dir (dir &optional home)
  "Return DIR shortened relative to HOME or the local home directory."
  (when (and (stringp dir) (not (string-empty-p dir)))
    (let* ((local (directory-file-name
                   (or (file-remote-p dir 'localname) dir)))
           (short (if home
                      (rexel--home-relative local home)
                    (abbreviate-file-name local))))
      (if (string-empty-p short) "/" short))))

(defun rexel-list--truncate (str max-width)
  "Truncate STR to fit within MAX-WIDTH columns."
  (if (or (<= max-width 0) (<= (string-width str) max-width))
      str
    (if (<= max-width 1)
        "…"
      (concat (truncate-string-to-width str (1- max-width)) "…"))))

(defun rexel-list--program-from-process (report)
  "Return foreground program name from `terminal.process' REPORT, or nil."
  (when report
    (let* ((fg (alist-get 'foreground report))
           (prog (seq-some (lambda (k) (alist-get k fg))
                           '(script argv0 name))))
      (when (and (stringp prog)
                 (not (member (alist-get 'name fg) '(nil "login" "rex"))))
        (string-remove-prefix "-" (file-name-nondirectory prog))))))

(defun rexel-list--cwd-from-process (report)
  "Return shortened cwd from `terminal.process' REPORT, or nil."
  (when report
    (when-let* ((fg (alist-get 'foreground report))
                (cwd (alist-get 'cwd fg)))
      (rexel-list--abbreviate-dir cwd (alist-get 'home report)))))

(defun rexel-list--buffer-status (buf)
  "Return program status label for block buffer BUF, or nil."
  (when (and rexel-list-show-status (buffer-live-p buf))
    (when-let* ((records (buffer-local-value 'ghostel-program-status buf)))
      (ghostel-status-label records))))

(defun rexel-list--block-display (blk)
  "Return (PRIMARY . DIR) strings describing `rexel-list--block' BLK."
  (let* ((buf (rexel-list--block-buffer blk))
         (live (and (buffer-live-p buf) buf))
         (title (or (and live
                         (let ((gt (buffer-local-value 'ghostel-title live)))
                           (and (stringp gt) (not (string-empty-p gt)) gt)))
                    (rexel-list--block-title blk)))
         (program (rexel-list--block-program blk))
         (tab-name (rexel-list--block-tab-name blk))
         (cwd (or (rexel-list--block-cwd blk)
                  (and live
                       (rexel-list--abbreviate-dir
                        (buffer-local-value 'default-directory live)))))
         (primary (cond
                   ((and (stringp title) (not (string-empty-p title))) title)
                   ((and (stringp program) (not (string-empty-p program)))
                    program)
                   ((and (stringp tab-name) (not (string-empty-p tab-name)))
                    tab-name)
                   (t "terminal")))
         (dir (and rexel-list-show-directory
                   (stringp cwd)
                   (not (string-empty-p cwd))
                   (not (string-search cwd primary))
                   (not (equal cwd primary))
                   cwd)))
    (cons primary dir)))


;;; Host & Session Queries

(defun rexel-list--auto-connect-p (label)
  "Return non-nil if host LABEL should connect automatically."
  (cond
   ((null label) t)
   ((eq rexel-list-auto-connect-hosts t) t)
   ((listp rexel-list-auto-connect-hosts)
    (member label rexel-list-auto-connect-hosts))
   (t nil)))

(defun rexel-list--find-host (label)
  "Return the `rexel-list--host' for LABEL, or nil."
  (seq-find (lambda (h) (equal (rexel-list--host-label h) label))
            rexel-list--hosts))

(defun rexel-list--find-host-by-conn (conn)
  "Return the `rexel-list--host' matching CONN, or nil."
  (seq-find (lambda (h)
              (or (eq (rexel-list--host-conn h) conn)
                  (equal (rexel-list--host-label h) (rexel--conn-host conn))))
            rexel-list--hosts))

(defun rexel-list--find-conn (label endpoints)
  "Return an existing `rexel--conn' for LABEL or ENDPOINTS, or nil."
  (seq-find (lambda (c)
              (or (equal (rexel--conn-host c) label)
                  (equal (rexel--conn-endpoints c) endpoints)))
            rexel--conns))

(defun rexel-list--discover-hosts ()
  "Reconcile `rexel-list--hosts' with `rexel--hosts' and `rexel--conns'."
  (let ((pairs (rexel--hosts))
        (updated nil))
    (dolist (conn rexel--conns)
      (let ((label (rexel--conn-host conn)))
        (unless (assoc label pairs)
          (setq pairs
                (append pairs (list (cons label
                                          (rexel--conn-endpoints conn))))))))
    (pcase-dolist (`(,label . ,endpoints) pairs)
      (let ((prev (rexel-list--find-host label)))
        (if prev
            (progn
              (setf (rexel-list--host-endpoints prev) endpoints)
              (push prev updated))
          (push (rexel-list--make-host :label label :endpoints endpoints)
                updated))))
    (setq rexel-list--hosts (nreverse updated))))

(defun rexel-list--merge-blocks (conn sid view old-blocks)
  "Build `rexel-list--block' entries for SID's VIEW on CONN.
Preserves cached program, directory and status fields from OLD-BLOCKS
to prevent label flicker while fresh process reports arrive."
  (let* ((numbers (rexel--session-numbers conn sid view))
         (names (rexel--view-block-names view numbers))
         (conn-blocks (rexel--conn-blocks conn))
         (prev-map (make-hash-table :test #'equal))
         (blocks nil))
    (dolist (old old-blocks)
      (puthash (rexel-list--block-id old) old prev-map))
    (seq-doseq (tab (alist-get 'windows view))
      (let ((tab-id (alist-get 'window_id tab))
            (tab-label (rexel--tab-label tab)))
        (pcase-dolist (`(,block . ,_layer) (rexel--tab-terminal-blocks tab))
          (let* ((bid (alist-get 'block_id block))
                 (prev (gethash bid prev-map))
                 (buf (gethash bid conn-blocks))
                 (live (and (buffer-live-p buf) buf))
                 (bname (or (cdr (assoc bid names)) tab-label))
                 (blabel (alist-get 'label block)))
            (push (rexel-list--make-block
                   :id bid
                   :tab-id tab-id
                   :tab-name bname
                   :title (unless (member blabel '(nil "")) blabel)
                   :program (and prev (rexel-list--block-program prev))
                   :cwd (and prev (rexel-list--block-cwd prev))
                   :buffer live
                   :status-text (or (rexel-list--buffer-status live)
                                    (and prev
                                         (rexel-list--block-status-text prev))))
                  blocks)))))
    (nreverse blocks)))

(defun rexel-list--enrich-blocks (conn sid sess &optional callback)
  "Fetch process and status info for blocks of SESS (SID on CONN).
Call optional CALLBACK when process reports complete."
  (let* ((blocks (rexel-list--session-blocks sess))
         (bids (mapcar #'rexel-list--block-id blocks)))
    (if (not (and bids (rexel--ready-p conn)))
        (when callback (funcall callback))
      (rexel--with-processes
       conn sid bids
       (lambda (reports)
         (dolist (blk blocks)
           (when-let* ((rep (cdr (assoc (rexel-list--block-id blk) reports))))
             (when-let* ((prog (rexel-list--program-from-process rep)))
               (setf (rexel-list--block-program blk) prog))
             (when-let* ((cwd (rexel-list--cwd-from-process rep)))
               (setf (rexel-list--block-cwd blk) cwd))))
         (rexel-list--schedule-render)
         (when callback (funcall callback))))
      (when rexel-list-show-status
        (dolist (blk blocks)
          (unless (rexel-list--block-buffer blk)
            (let ((bid (rexel-list--block-id blk)))
              (rexel--request
               conn "com.superlogical.terminal.program_status"
               `((session_id . ,sid) (block_id . ,bid))
               (lambda (result err)
                 (unless err
                   (let* ((entries
                           (mapcar
                            (lambda (r)
                              (rexel--status-entry
                               r (alist-get 'effective_app r)))
                            (alist-get 'records result)))
                          (text (ghostel-status-label entries)))
                     (setf (rexel-list--block-status-text blk) text)
                     (rexel-list--schedule-render))))))))))))

(defun rexel-list--fetch-session (conn sess &optional callback)
  "Fetch the view and block details for SESS on CONN.
Call optional CALLBACK once the view (and its process details) are loaded."
  (let ((sid (rexel-list--session-id sess)))
    (if (not (rexel--ready-p conn))
        (when callback (funcall callback))
      (rexel--request
       conn "session.view" `((session_id . ,sid))
       (lambda (view err)
         (if err
             (when callback (funcall callback))
           (when-let* ((label (alist-get 'label view)))
             (setf (rexel-list--session-label sess) label))
           (setf (rexel-list--session-blocks sess)
                 (rexel-list--merge-blocks
                  conn sid view (rexel-list--session-blocks sess)))
           (rexel-list--schedule-render)
           (rexel-list--enrich-blocks conn sid sess callback)))))))

(defun rexel-list--fetch-host (host conn &optional callback)
  "List all sessions of HOST on CONN and fetch their blocks.
Call optional CALLBACK once all sessions and their views are loaded."
  (if (not (rexel--ready-p conn))
      (when callback (funcall callback))
    (setf (rexel-list--host-status host) 'connected
          (rexel-list--host-conn host) conn
          (rexel-list--host-error host) nil)
    (rexel--request
     conn "session.attach_all" rexel-list--attach-all-payload
     (lambda (result err)
       (if err
           (progn
             (setf (rexel-list--host-error host) (rexel--error-string err))
             (rexel-list--schedule-render)
             (when callback (funcall callback)))
         (let* ((old (rexel-list--host-sessions host))
                (attached (rexel--conn-sessions conn))
                (sessions nil))
           (seq-doseq (s (alist-get 'sessions result))
             (let* ((sid (alist-get 'session_id s))
                    (label (or (alist-get 'label s)
                               (substring sid (max 0 (- (length sid) 6)))))
                    (prev (seq-find
                           (lambda (p) (equal (rexel-list--session-id p) sid))
                           old)))
               (push (rexel-list--make-session
                      :id sid
                      :label label
                      :attached (and (assoc sid attached) t)
                      :blocks (and prev (rexel-list--session-blocks prev)))
                     sessions)))
           (setq sessions (nreverse sessions))
           (setf (rexel-list--host-sessions host) sessions)
           (rexel-list--schedule-render)
           (if (null sessions)
               (when callback (funcall callback))
             (let ((pending (length sessions)))
               (dolist (sess sessions)
                 (rexel-list--fetch-session
                  conn sess
                  (lambda ()
                    (when (and callback (zerop (cl-decf pending)))
                      (funcall callback)))))))))))))

(defun rexel-list--connect-host (host &optional callback)
  "Connect asynchronously to `rexel-list--host' HOST.
When sessions are loaded, call optional CALLBACK with the connection."
  (setf (rexel-list--host-status host) 'connecting
        (rexel-list--host-error host) nil)
  (rexel-list--schedule-render)
  (let* ((done nil)
         (timeout (+ rexel--connect-timeout 2))
         (guard (run-at-time
                 timeout nil
                 (lambda ()
                   (unless done
                     (setq done t)
                     (when (eq (rexel-list--host-status host) 'connecting)
                       (setf (rexel-list--host-status host) 'disconnected
                             (rexel-list--host-error host) "timed out")
                       (rexel-list--schedule-render)))))))
    (condition-case err
        (rexel--connect
         (cons (rexel-list--host-label host)
               (rexel-list--host-endpoints host))
         (lambda (conn)
           (setq done t)
           (cancel-timer guard)
           (rexel-list--fetch-host
            host conn (when callback (lambda () (funcall callback conn))))))
      (error
       (setq done t)
       (cancel-timer guard)
       (setf (rexel-list--host-status host) 'error
             (rexel-list--host-error host) (error-message-string err))
       (rexel-list--schedule-render)))))

(defun rexel-list--sync-buffers ()
  "Sync live block buffer references and statuses without server RPC."
  (dolist (host rexel-list--hosts)
    (when-let* ((conn (rexel-list--host-conn host)))
      (let ((conn-blocks (rexel--conn-blocks conn))
            (attached (rexel--conn-sessions conn)))
        (dolist (sess (rexel-list--host-sessions host))
          (setf (rexel-list--session-attached sess)
                (and (assoc (rexel-list--session-id sess) attached) t))
          (dolist (blk (rexel-list--session-blocks sess))
            (let* ((buf (gethash (rexel-list--block-id blk) conn-blocks))
                   (live (and (buffer-live-p buf) buf)))
              (setf (rexel-list--block-buffer blk) live)
              (when live
                (setf (rexel-list--block-status-text blk)
                      (rexel-list--buffer-status live))))))))))

(defun rexel-list--revert (&optional _ignore-auto _noconfirm)
  "Refresh hosts, sessions and blocks for `revert-buffer'."
  (rexel-list--discover-hosts)
  (dolist (host rexel-list--hosts)
    (let* ((label (rexel-list--host-label host))
           (conn (rexel-list--find-conn label
                                        (rexel-list--host-endpoints host))))
      (cond
       ((and conn (rexel--ready-p conn))
        (rexel-list--fetch-host host conn))
       ((and (rexel-list--auto-connect-p label)
             (not (eq (rexel-list--host-status host) 'connecting)))
        (rexel-list--connect-host host))
       ((not (eq (rexel-list--host-status host) 'connecting))
        (setf (rexel-list--host-status host) 'disconnected
              (rexel-list--host-conn host) nil)))))
  (rexel-list--schedule-render))


;;; Event Handling

(defun rexel-list--on-event (conn event sid payload)
  "Update `rexel-list' incrementally for EVENT on CONN and session SID.
PAYLOAD carries event-specific details from `rexel--event-functions'."
  (when (get-buffer rexel-list-buffer-name)
    (when-let* ((host (rexel-list--find-host-by-conn conn)))
      (let ((sess (and sid
                       (seq-find
                        (lambda (s) (equal (rexel-list--session-id s) sid))
                        (rexel-list--host-sessions host)))))
        (pcase event
          ('view-applied
           (if sess
               (progn
                 (setf (rexel-list--session-attached sess) t
                       (rexel-list--session-label sess)
                       (or (alist-get 'label payload)
                           (rexel-list--session-label sess))
                       (rexel-list--session-blocks sess)
                       (rexel-list--merge-blocks
                        conn sid payload (rexel-list--session-blocks sess)))
                 (rexel-list--schedule-render))
             (rexel-list--fetch-host host conn)))
          ('process-changed
           (when (and sess (consp payload))
             (let* ((bid (car payload))
                    (rep (cdr payload))
                    (blk (seq-find
                          (lambda (b) (equal (rexel-list--block-id b) bid))
                          (rexel-list--session-blocks sess))))
               (when blk
                 (when-let* ((prog (rexel-list--program-from-process rep)))
                   (setf (rexel-list--block-program blk) prog))
                 (when-let* ((cwd (rexel-list--cwd-from-process rep)))
                   (setf (rexel-list--block-cwd blk) cwd))
                 (rexel-list--schedule-render)))))
          ('block-closed
           (if sess
               (let ((bid (alist-get 'block_id payload)))
                 (setf (rexel-list--session-blocks sess)
                       (cl-remove bid (rexel-list--session-blocks sess)
                                  :key #'rexel-list--block-id :test #'equal))
                 (rexel-list--schedule-render)
                 (rexel-list--fetch-session conn sess))
             (rexel-list--fetch-host host conn)))
          ('session-view-changed
           (if sess
               (rexel-list--fetch-session conn sess)
             (rexel-list--fetch-host host conn)))
          ('session-destroyed
           (setf (rexel-list--host-sessions host)
                 (cl-remove sid (rexel-list--host-sessions host)
                            :key #'rexel-list--session-id :test #'equal))
           (rexel-list--schedule-render))
          ('session-forgotten
           (when sess
             (setf (rexel-list--session-attached sess) nil)
             (dolist (blk (rexel-list--session-blocks sess))
               (setf (rexel-list--block-buffer blk) nil))
             (rexel-list--schedule-render))))))))

(defun rexel-list--update-active-block (&rest _)
  "Record the currently selected Rex block buffer and refresh highlight."
  (let* ((win (selected-window))
         (buf (and (window-live-p win) (window-buffer win))))
    (when (and (buffer-live-p buf)
               (not (equal (buffer-name buf) rexel-list-buffer-name))
               (rexel-block-p buf))
      (let ((bid (rexel-block-id buf)))
        (when (and bid (not (equal bid rexel-list--active-block-id)))
          (setq rexel-list--active-block-id bid)
          (rexel-list--schedule-render))))))


;;; Rendering

(defun rexel-list--item-key (item)
  "Return a stable identity key for line property ITEM."
  (pcase (plist-get item :type)
    ('host    (list 'host (rexel-list--host-label (plist-get item :host))))
    ('session (list 'session
                    (rexel-list--host-label (plist-get item :host))
                    (rexel-list--session-id (plist-get item :session))))
    ('block   (list 'block
                    (rexel-list--host-label (plist-get item :host))
                    (rexel-list--session-id (plist-get item :session))
                    (rexel-list--block-id (plist-get item :block))))))

(defun rexel-list--insert-host (host width)
  "Insert the line for `rexel-list--host' HOST within WIDTH columns."
  (let* ((label (rexel-list--host-label host))
         (status (rexel-list--host-status host))
         (connected (eq status 'connected))
         (name (rexel-list--host-name label))
         (icon-kind (cond ((not connected) 'host-offline)
                          ((null label) 'host-local)
                          (t 'host-remote)))
         (icon (rexel-list--icon icon-kind name))
         (suffix (pcase status
                   ('connecting " (connecting…)")
                   ('error " (offline)")
                   ('disconnected " (connect)")
                   (_ "")))
         (face (if connected 'rexel-list-host 'rexel-list-host-offline))
         (prefix (if (string-empty-p icon) " " (concat " " icon " ")))
         (avail (max 4 (- width (string-width prefix) (string-width suffix))))
         (text (concat prefix
                       (rexel-list--truncate name avail)
                       (propertize suffix 'face 'rexel-list-host-offline)))
         (item (list :type 'host :host host))
         (start (point)))
    (insert-text-button
     text
     'face face
     'follow-link t
     'help-echo (if connected
                    (format "Host %s (RET: toggle, N: new session)" name)
                  (format "Host %s (RET: connect)" name))
     'action (lambda (_btn) (rexel-list--activate-item item)))
    (insert "\n")
    (put-text-property start (point) 'rexel-list-item item)))

(defun rexel-list--insert-session (host sess width)
  "Insert the header line for SESS on HOST within WIDTH columns."
  (let* ((host-label (rexel-list--host-label host))
         (sid (rexel-list--session-id sess))
         (label (rexel-list--session-label sess))
         (attached (rexel-list--session-attached sess))
         (ckey (list 'session host-label sid))
         (collapsed (rexel-list--collapsed-p ckey))
         (face (if attached
                   'rexel-list-session-attached
                 'rexel-list-session))
         (item (list :type 'session :host host :session sess))
         (add-icon (rexel-list--icon 'add))
         (chev-icon (rexel-list--icon (if collapsed 'collapsed 'expanded)))
         (right-width (+ (string-width add-icon) 1 (string-width chev-icon) 1))
         (left-prefix "  ")
         (avail (max 4 (- width (string-width left-prefix) right-width 1)))
         (short-label (rexel-list--truncate label avail))
         (pad (max 1 (- width (string-width left-prefix)
                        (string-width short-label) right-width)))
         (start (point)))
    (insert left-prefix)
    (insert-text-button
     short-label
     'face face
     'follow-link t
     'help-echo (format "Session %s (%s)" label
                        (if attached "attached" "detached"))
     'action (lambda (_btn) (rexel-list--activate-item item)))
    (insert (make-string pad ?\s))
    (insert-text-button
     add-icon
     'face 'rexel-list-button
     'follow-link t
     'help-echo "New tab in this session"
     'action (lambda (_btn) (rexel-list--new-tab-in-session host sess)))
    (insert " ")
    (insert-text-button
     chev-icon
     'face 'rexel-list-button
     'follow-link t
     'help-echo "Toggle session collapse"
     'action (lambda (_btn)
               (rexel-list--toggle-collapsed ckey)
               (rexel-list--render)))
    (insert " \n")
    (put-text-property start (point) 'rexel-list-item item)))

(defun rexel-list--insert-block (host sess blk width)
  "Insert the row for BLK of SESS on HOST within WIDTH columns."
  (let* ((bid (rexel-list--block-id blk))
         (buf (rexel-list--block-buffer blk))
         (attached (and (buffer-live-p buf) t))
         (active (and rexel-list--active-block-id
                      (equal bid rexel-list--active-block-id)))
         (pair (rexel-list--block-display blk))
         (primary (car pair))
         (dir (cdr pair))
         (status (rexel-list--block-status-text blk))
         (hint (downcase (or (rexel-list--block-program blk) primary "")))
         (icon (rexel-list--icon 'block hint))
         (prefix (if (string-empty-p icon) "   " (concat "   " icon " ")))
         (status-str (if (and status (not (string-empty-p status)))
                         (concat " [" status "]")
                       ""))
         (base-face (cond (active 'rexel-list-block-active)
                          (attached 'rexel-list-block)
                          (t 'rexel-list-block-detached)))
         (dir-face (if active 'rexel-list-block-active 'rexel-list-directory))
         (st-face (if active 'rexel-list-block-active 'rexel-list-status))
         (avail (max 4 (- width (string-width prefix)
                          (string-width status-str) 1)))
         (item (list :type 'block :host host :session sess :block blk))
         (text (concat
                (propertize prefix 'face base-face)
                (if (and dir (> avail (+ (string-width primary) 3)))
                    (let ((d (rexel-list--truncate
                              dir (- avail (string-width primary) 1))))
                      (concat (propertize primary 'face base-face)
                              (propertize " " 'face base-face)
                              (propertize d 'face dir-face)))
                  (propertize (rexel-list--truncate primary avail)
                              'face base-face))
                (unless (string-empty-p status-str)
                  (propertize status-str 'face st-face))))
         (start (point)))
    (insert-text-button
     text
     'face base-face
     'follow-link t
     'help-echo (format "%s%s%s" primary
                        (if dir (concat "  " dir) "")
                        (if attached "" " (detached)"))
     'action (lambda (_btn) (rexel-list--activate-item item)))
    (insert (propertize "\n"
                        'face (if active 'rexel-list-block-active 'default)))
    (put-text-property start (point) 'rexel-list-item item)))

(defun rexel-list--render ()
  "Re-render `rexel-list-buffer-name' from current state."
  (when-let* ((buf (get-buffer rexel-list-buffer-name)))
    (rexel-list--sync-buffers)
    (with-current-buffer buf
      (let* ((win (get-buffer-window buf t))
             (width (if (window-live-p win)
                        (max 16 (window-body-width win))
                      40))
             (old-item (get-text-property (point) 'rexel-list-item))
             (old-key (and old-item (rexel-list--item-key old-item)))
             (old-start (and (window-live-p win) (window-start win)))
             (inhibit-read-only t)
             (restore nil))
        (erase-buffer)
        (if (null rexel-list--hosts)
            (insert (propertize " No Rex servers found.\n" 'face 'shadow)
                    (propertize " Press g to refresh.\n" 'face 'shadow))
          (let ((first t))
            (dolist (host rexel-list--hosts)
              (unless first (insert "\n"))
              (setq first nil)
              (let ((hkey (list 'host (rexel-list--host-label host)))
                    (hpos (point)))
                (rexel-list--insert-host host width)
                (when (equal old-key hkey) (setq restore hpos))
                (when (and (eq (rexel-list--host-status host) 'connected)
                           (not (rexel-list--collapsed-p hkey)))
                  (let ((sessions (rexel-list--host-sessions host)))
                    (if (null sessions)
                        (insert (propertize "   (no sessions)\n" 'face 'shadow))
                      (dolist (sess sessions)
                        (let ((skey (list 'session
                                          (rexel-list--host-label host)
                                          (rexel-list--session-id sess)))
                              (spos (point)))
                          (rexel-list--insert-session host sess width)
                          (when (equal old-key skey) (setq restore spos))
                          (unless (rexel-list--collapsed-p skey)
                            (dolist (blk (rexel-list--session-blocks sess))
                              (let ((bkey (list 'block
                                                (rexel-list--host-label host)
                                                (rexel-list--session-id sess)
                                                (rexel-list--block-id blk)))
                                    (bpos (point)))
                                (rexel-list--insert-block host sess blk width)
                                (when (equal old-key bkey)
                                  (setq restore bpos))))))))))))))
        (goto-char (or restore (point-min)))
        (when (and (window-live-p win) old-start)
          (set-window-start win (min old-start (point-max)) t))))))

(defun rexel-list--schedule-render (&rest _)
  "Schedule a debounced re-render of `rexel-list-buffer-name'."
  (when (get-buffer rexel-list-buffer-name)
    (unless rexel-list--render-timer
      (setq rexel-list--render-timer
            (run-with-timer
             0.05 nil
             (lambda ()
               (setq rexel-list--render-timer nil)
               (rexel-list--render)))))))


;;; Actions

(defun rexel-list--item-at-point ()
  "Return the `rexel-list-item' plist at point, or signal a user error."
  (or (get-text-property (point) 'rexel-list-item)
      (get-text-property (line-beginning-position) 'rexel-list-item)
      (user-error "No Rex item at point")))

(defun rexel-list--require-conn (host)
  "Return the ready `rexel--conn' of HOST, or signal a user error."
  (let ((conn (rexel-list--host-conn host)))
    (unless (and conn (rexel--ready-p conn))
      (user-error "Rex server connection is not ready"))
    conn))

(defun rexel-list--open-block (host sess blk)
  "Pop to BLK of SESS on HOST, attaching the session first when needed."
  (let ((bid (rexel-list--block-id blk))
        (buf (rexel-list--block-buffer blk)))
    (setq rexel-list--active-block-id bid)
    (rexel-list--schedule-render)
    (if (buffer-live-p buf)
        (pop-to-buffer buf)
      (let ((conn (rexel-list--require-conn host))
            (sid (rexel-list--session-id sess)))
        (ghostel-ensure-module)
        (rexel--attach
         conn sid
         (lambda (_view)
           (unless (rexel--pop-to-block conn bid)
             (message "rexel: the Rex block is gone"))))))))

(defun rexel-list--open-session (host sess)
  "Pop to the most recent block of SESS on HOST, or attach it."
  (let* ((conn (rexel-list--require-conn host))
         (sid (rexel-list--session-id sess))
         (buf (seq-find (lambda (b)
                          (and (eq (buffer-local-value 'rexel--conn b) conn)
                               (equal (rexel-session-id b) sid)))
                        (rexel-block-buffers))))
    (if (buffer-live-p buf)
        (progn
          (setq rexel-list--active-block-id (rexel-block-id buf))
          (rexel-list--schedule-render)
          (pop-to-buffer buf))
      (ghostel-ensure-module)
      (rexel--attach-session conn sid rexel-attach-display))))

(defun rexel-list--activate-item (item)
  "Activate host, session or block described by ITEM."
  (pcase (plist-get item :type)
    ('host
     (let ((host (plist-get item :host)))
       (if (eq (rexel-list--host-status host) 'connected)
           (progn
             (rexel-list--toggle-collapsed
              (list 'host (rexel-list--host-label host)))
             (rexel-list--render))
         (rexel-list--connect-host host))))
    ('session
     (let ((host (plist-get item :host))
           (sess (plist-get item :session)))
       (rexel-list--toggle-collapsed
        (list 'session (rexel-list--host-label host)
              (rexel-list--session-id sess)))
       (rexel-list--render)))
    ('block
     (rexel-list--open-block (plist-get item :host)
                             (plist-get item :session)
                             (plist-get item :block)))))

(defun rexel-list--new-tab-in-session (host sess)
  "Open a new terminal tab in SESS on HOST."
  (let* ((conn (rexel-list--require-conn host))
         (sid (rexel-list--session-id sess))
         (cwd (when (null (rexel--conn-host conn))
                (expand-file-name default-directory))))
    (ghostel-ensure-module)
    (rexel--with-session
     conn sid
     (lambda (_view)
       (rexel--open-tab conn sid cwd)))))


;;; Interactive Commands

(defun rexel-list-next ()
  "Move point to the next item line in `rexel-list'."
  (interactive)
  (let ((pos (point)))
    (forward-line 1)
    (while (and (not (eobp))
                (not (get-text-property (point) 'rexel-list-item)))
      (forward-line 1))
    (unless (get-text-property (point) 'rexel-list-item)
      (goto-char pos))))

(defun rexel-list-previous ()
  "Move point to the previous item line in `rexel-list'."
  (interactive)
  (let ((pos (point)))
    (forward-line -1)
    (while (and (not (bobp))
                (not (get-text-property (point) 'rexel-list-item)))
      (forward-line -1))
    (unless (get-text-property (point) 'rexel-list-item)
      (goto-char pos))))

(defun rexel-list-activate ()
  "Activate the item at point in `rexel-list'."
  (interactive)
  (rexel-list--activate-item (rexel-list--item-at-point)))

(defun rexel-list-toggle-collapse ()
  "Toggle collapsed state of the host or session at point."
  (interactive)
  (let* ((item (rexel-list--item-at-point))
         (host (plist-get item :host))
         (sess (plist-get item :session))
         (key (pcase (plist-get item :type)
                ('host (list 'host (rexel-list--host-label host)))
                ((or 'session 'block)
                 (list 'session (rexel-list--host-label host)
                       (rexel-list--session-id sess))))))
    (rexel-list--toggle-collapsed key)
    (rexel-list--render)))

(defun rexel-list-attach-session ()
  "Attach to the session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (rexel-list--open-session (plist-get item :host)
                              (plist-get item :session))))

(defun rexel-list-new-tab ()
  "Open a new terminal tab in the session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (rexel-list--new-tab-in-session (plist-get item :host)
                                    (plist-get item :session))))

(defun rexel-list-new-session (&optional label)
  "Create a new Rex session labelled LABEL on the host at point."
  (interactive (list (read-string "New session label (empty for default): ")))
  (let* ((item (rexel-list--item-at-point))
         (host (plist-get item :host))
         (cwd (when (null (rexel-list--host-label host))
                (expand-file-name default-directory))))
    (ghostel-ensure-module)
    (rexel-list--connect-host
     host
     (lambda (conn)
       (rexel--create-session
        conn label cwd
        (lambda (sid)
          (rexel--attach-session conn sid rexel-attach-display)))))))

(defun rexel-list-detach-session ()
  "Detach from the attached session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((conn (rexel-list--require-conn (plist-get item :host)))
           (sid (rexel-list--session-id (plist-get item :session)))
           (buf (seq-find (lambda (b)
                            (and (eq (buffer-local-value 'rexel--conn b) conn)
                                 (equal (rexel-session-id b) sid)))
                          (rexel-block-buffers))))
      (unless buf
        (user-error "Session is not attached"))
      (with-current-buffer buf
        (rexel-detach)))))

(defun rexel-list-rename-session ()
  "Rename the Rex session at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((host (plist-get item :host))
           (sess (plist-get item :session))
           (conn (rexel-list--require-conn host))
           (sid (rexel-list--session-id sess))
           (label (read-string "Session label: "
                               (rexel-list--session-label sess))))
      (rexel--rename-session
       conn sid label
       (lambda (_result err)
         (if err
             (message "rexel: session.set_label: %s" (rexel--error-string err))
           (rexel-list--fetch-session conn sess)))))))

(defun rexel-list-close-block ()
  "Close the terminal block at point, honoring `rexel-undoable-close'."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (eq (plist-get item :type) 'block)
      (user-error "Point is not on a block"))
    (let* ((host (plist-get item :host))
           (sess (plist-get item :session))
           (blk (plist-get item :block))
           (buf (rexel-list--block-buffer blk)))
      (if (buffer-live-p buf)
          (kill-buffer buf)
        (let ((conn (rexel-list--require-conn host)))
          (when (yes-or-no-p "Close this Rex block? ")
            (rexel--close-block conn (rexel-list--session-id sess)
                                (rexel-list--block-id blk))))))))

(defun rexel-list-destroy-session ()
  "Destroy the Rex session at point after confirmation."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (memq (plist-get item :type) '(session block))
      (user-error "Point is not on a session or block"))
    (let* ((host (plist-get item :host))
           (sess (plist-get item :session))
           (conn (rexel-list--require-conn host)))
      (rexel--destroy-session conn (rexel-list--session-id sess)
                              (rexel-list--session-label sess) t))))

(defun rexel-list-sync-layout ()
  "Rebuild frame windows from the layout of the tab at point."
  (interactive)
  (let ((item (rexel-list--item-at-point)))
    (unless (eq (plist-get item :type) 'block)
      (user-error "Point is not on a block"))
    (let* ((host (plist-get item :host))
           (sess (plist-get item :session))
           (blk (plist-get item :block))
           (conn (rexel-list--require-conn host))
           (sid (rexel-list--session-id sess))
           (tab-id (rexel-list--block-tab-id blk)))
      (ghostel-ensure-module)
      (rexel--with-session
       conn sid
       (lambda (view)
         (when-let* ((tab (or (and tab-id
                                   (seq-find
                                    (lambda (w)
                                      (equal (alist-get 'window_id w) tab-id))
                                    (alist-get 'windows view)))
                              (rexel--active-tab view))))
           (rexel--show-tab conn sid view tab)))))))


;;; Minibuffer Jump

(defun rexel-list--unique-alist (entries)
  "Return ENTRIES of (LABEL SUFFIX . ITEM) with unique string keys."
  (mapcar (lambda (entry)
            (let ((label (car entry))
                  (suffix (cadr entry))
                  (item (cddr entry)))
              (cons (if (and suffix
                             (cdr (seq-filter (lambda (o)
                                                (equal (car o) label))
                                              entries)))
                        (format "%s <%s>" label suffix)
                      label)
                    item)))
          entries))

(defun rexel-list--short-id (id)
  "Return the trailing 6 characters of ID."
  (substring id (max 0 (- (length id) 6))))

(defun rexel-list--candidates (kind)
  "Return ordered (LABEL . ITEM) candidates for KIND (`block' or `session').
Attached items come first in MRU order with the current item placed
after the previous one so RET toggles between them, followed by detached
items and unconnected remote hosts."
  (let* ((mru (rexel-block-buffers))
         (cur-bid (and (rexel-block-p) (rexel-block-id)))
         (cur-sid (and (rexel-block-p) (rexel-session-id)))
         (attached nil)
         (detached nil)
         (hosts nil))
    (dolist (host rexel-list--hosts)
      (let ((hlabel (rexel-list--host-label host)))
        (if (not (eq (rexel-list--host-status host) 'connected))
            (push (list (format "@%s  %s"
                                (rexel-list--host-name hlabel)
                                (propertize "(connect)" 'face 'shadow))
                        nil
                        :type 'host :host host)
                  hosts)
          (dolist (sess (rexel-list--host-sessions host))
            (let* ((sid (rexel-list--session-id sess))
                   (sname (rexel-list--session-name
                           hlabel (rexel-list--session-label sess)))
                   (blocks (rexel-list--session-blocks sess)))
              (if (eq kind 'session)
                  (let* ((is-att (rexel-list--session-attached sess))
                         (n (length blocks))
                         (hint (and blocks
                                    (car (rexel-list--block-display
                                          (car blocks)))))
                         (meta (concat
                                (when (> n 0)
                                  (format " (%d tab%s%s)" n
                                          (if (= n 1) "" "s")
                                          (if hint (concat ": " hint) "")))
                                (unless is-att " [detached]")))
                         (label (concat sname
                                        (propertize meta 'face 'shadow)))
                         (entry (cons label
                                      (cons (rexel-list--short-id sid)
                                            (list :type 'session
                                                  :host host :session sess)))))
                    (if is-att
                        (let ((rank (or (seq-position
                                         mru nil
                                         (lambda (b _)
                                           (equal (rexel-session-id b) sid)))
                                        (length mru))))
                          (when (and (equal sid cur-sid)
                                     (seq-some
                                      (lambda (b)
                                        (not (equal (rexel-session-id b) sid)))
                                      mru))
                            (setq rank (1+ (length mru))))
                          (push (cons rank entry) attached))
                      (push entry detached)))
                (if (null blocks)
                    (push (list (format "%s  %s" sname
                                        (propertize "(attach)" 'face 'shadow))
                                (rexel-list--short-id sid)
                                :type 'session :host host :session sess)
                          detached)
                  (dolist (blk blocks)
                    (let* ((bid (rexel-list--block-id blk))
                           (buf (rexel-list--block-buffer blk))
                           (live (and (buffer-live-p buf) buf))
                           (pair (rexel-list--block-display blk))
                           (st (rexel-list--block-status-text blk))
                           (label
                            (concat
                             sname " / " (car pair)
                             (if (cdr pair)
                                 (concat "  " (propertize (cdr pair)
                                                          'face 'shadow))
                               "")
                             (if (and st (not (string-empty-p st)))
                                 (concat " " (propertize (format "[%s]" st)
                                                         'face
                                                         'rexel-list-status))
                               "")
                             (unless live
                               (concat "  " (propertize "(detached)"
                                                        'face 'shadow)))))
                           (entry (cons label
                                        (cons (rexel-list--short-id bid)
                                              (list :type 'block
                                                    :host host :session sess
                                                    :block blk)))))
                      (if live
                          (let ((rank (or (seq-position mru live)
                                          (length mru))))
                            (when (and (equal bid cur-bid) (cdr mru))
                              (setq rank (1+ (length mru))))
                            (push (cons rank entry) attached))
                        (push entry detached)))))))))))
    (setq attached
          (mapcar #'cdr (sort attached (lambda (a b) (< (car a) (car b))))))
    (rexel-list--unique-alist
     (append attached (nreverse detached) (nreverse hosts)))))

(defun rexel-list--with-ready-hosts (callback)
  "Call CALLBACK once host data is ready, discovering hosts if needed."
  (rexel-list--sync-buffers)
  (if rexel-list--hosts
      (funcall callback)
    (rexel-list--discover-hosts)
    (let ((pending 0)
          (finished nil))
      (cl-labels ((done ()
                    (when (and (not finished) (zerop pending))
                      (setq finished t)
                      (rexel--prompt-later callback))))
        (dolist (host rexel-list--hosts)
          (let* ((label (rexel-list--host-label host))
                 (conn (rexel-list--find-conn
                        label (rexel-list--host-endpoints host))))
            (cond
             ((and conn (rexel--ready-p conn))
              (cl-incf pending)
              (rexel-list--fetch-host host conn
                                      (lambda () (cl-decf pending) (done))))
             ((rexel-list--auto-connect-p label)
              (cl-incf pending)
              (rexel-list--connect-host
               host (lambda (_c) (cl-decf pending) (done)))))))
        (when (zerop pending)
          (funcall callback))))))

(defun rexel-list--jump (kind prompt history)
  "Prompt for KIND (`block' or `session') with PROMPT and HISTORY."
  (rexel-list--with-ready-hosts
   (lambda ()
     (let ((choices (rexel-list--candidates kind)))
       (unless choices
         (user-error "No Rex servers or sessions available"))
       (let ((item (let ((minibuffer-history-variable history))
                     (rexel--read-choice prompt choices))))
         (pcase (plist-get item :type)
           ('block
            (rexel-list--open-block (plist-get item :host)
                                    (plist-get item :session)
                                    (plist-get item :block)))
           ('session
            (rexel-list--open-session (plist-get item :host)
                                      (plist-get item :session)))
           ('host
            (rexel-list--connect-host
             (plist-get item :host)
             (lambda (_conn)
               (rexel--prompt-later
                (lambda () (rexel-list--jump kind prompt history))))))))))))

;;;###autoload
(defun rexel-list-jump ()
  "Jump to any Rex block across hosts and sessions via completion."
  (interactive)
  (rexel-list--jump 'block "Rex block: " 'rexel-list--jump-history))

;;;###autoload
(defun rexel-list-jump-session ()
  "Jump to any Rex session across hosts via completion."
  (interactive)
  (rexel-list--jump 'session "Rex session: " 'rexel-list--session-jump-history))


;;; Mode & Entry Point

(defvar rexel-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'rexel-list-next)
    (define-key map (kbd "p") #'rexel-list-previous)
    (define-key map (kbd "RET") #'rexel-list-activate)
    (define-key map (kbd "TAB") #'rexel-list-toggle-collapse)
    (define-key map (kbd "<tab>") #'rexel-list-toggle-collapse)
    (define-key map (kbd "+") #'rexel-list-new-tab)
    (define-key map (kbd "c") #'rexel-list-new-tab)
    (define-key map (kbd "N") #'rexel-list-new-session)
    (define-key map (kbd "a") #'rexel-list-attach-session)
    (define-key map (kbd "d") #'rexel-list-detach-session)
    (define-key map (kbd "$") #'rexel-list-rename-session)
    (define-key map (kbd "x") #'rexel-list-close-block)
    (define-key map (kbd "K") #'rexel-list-destroy-session)
    (define-key map (kbd "=") #'rexel-list-sync-layout)
    (define-key map (kbd "j") #'rexel-list-jump)
    (define-key map (kbd "J") #'rexel-list-jump-session)
    map)
  "Keymap for `rexel-list-mode'.")

(defun rexel-list--install-hooks ()
  "Install global hooks for live updates while `rexel-list' exists."
  (unless rexel-list--hooks-installed
    (setq rexel-list--hooks-installed t)
    (add-hook 'rexel--event-functions #'rexel-list--on-event)
    (add-hook 'rexel-block-mode-hook #'rexel-list--schedule-render)
    (add-hook 'ghostel-program-status-functions #'rexel-list--schedule-render)
    (add-hook 'window-buffer-change-functions #'rexel-list--update-active-block)
    (add-hook 'window-selection-change-functions
              #'rexel-list--update-active-block)))

(defun rexel-list--cleanup ()
  "Tear down hooks and timers when `rexel-list-buffer-name' is killed."
  (when rexel-list--hooks-installed
    (setq rexel-list--hooks-installed nil)
    (remove-hook 'rexel--event-functions #'rexel-list--on-event)
    (remove-hook 'rexel-block-mode-hook #'rexel-list--schedule-render)
    (remove-hook 'ghostel-program-status-functions
                 #'rexel-list--schedule-render)
    (remove-hook 'window-buffer-change-functions
                 #'rexel-list--update-active-block)
    (remove-hook 'window-selection-change-functions
                 #'rexel-list--update-active-block))
  (when rexel-list--render-timer
    (cancel-timer rexel-list--render-timer)
    (setq rexel-list--render-timer nil)))

(define-derived-mode rexel-list-mode special-mode "Rex"
  "Major mode for listing Rex hosts, sessions and terminal blocks."
  (setq-local truncate-lines t
              revert-buffer-function #'rexel-list--revert)
  (add-hook 'kill-buffer-hook #'rexel-list--cleanup nil t)
  (rexel-list--install-hooks))

;;;###autoload
(defun rexel-list ()
  "Display the list of Rex hosts, sessions and terminal blocks."
  (interactive)
  (rexel-list--update-active-block)
  (let ((buf (get-buffer-create rexel-list-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'rexel-list-mode)
        (rexel-list-mode))
      (revert-buffer nil t))
    (pop-to-buffer buf)))

(provide 'rexel-list)

;;; rexel-list.el ends here
