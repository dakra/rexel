;;; rexel-list-test.el --- Tests for rexel-list -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for `rexel-list', its async server queries, incremental event
;; handling, commands and cleanup, with public `rexel' functions stubbed.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rexel-list)

(defmacro rexel-list-test--with-clean-state (&rest body)
  "Run BODY with isolated `rexel-list' state and tear it down afterwards."
  (declare (indent 0))
  `(let ((rexel-list--hosts nil)
         (rexel-list--data (make-hash-table :test #'equal))
         (rexel-list--conn-state (make-hash-table :test #'equal))
         (rexel-list--collapsed (make-hash-table :test #'equal))
         (rexel-list--render-timer nil)
         (rexel-event-functions nil)
         (rexel-connection-functions nil))
     (unwind-protect
         (progn ,@body)
       (when-let* ((buf (get-buffer rexel-list-buffer-name)))
         (kill-buffer buf))
       (rexel-list--cleanup))))

(defun rexel-list-test--make-view (label blocks)
  "Build a Rex view alist with session LABEL and terminal BLOCKS.
Each element of BLOCKS is (BID BLABEL) or (BID BLABEL TAB-ID TAB-LABEL)."
  `((label . ,label)
    (windows
     . ,(vconcat
         (mapcar (lambda (spec)
                   (pcase-let ((`(,bid ,blabel ,tid ,tlabel)
                                (list (nth 0 spec) (nth 1 spec)
                                      (or (nth 2 spec) (concat "win-" (nth 0 spec)))
                                      (nth 3 spec))))
                     `((window_id . ,tid)
                       (label . ,(or tlabel ""))
                       (focused_block_id . ,bid)
                       (layers
                        . [((kind . "tiled")
                            (state . "normal")
                            (blocks
                             . [((block_id . ,bid)
                                 (label . ,(or blabel ""))
                                 (creator_name . "com.superlogical.terminal"))]))]))))
                 blocks)))))

(ert-deftest rexel-list-test-fetch-host-populates-sessions-views-and-processes ()
  "Fetching a host runs attach_all (scope all), session.view and terminal RPCs."
  (rexel-list-test--with-clean-state
    (let* ((rexel-list--hosts '(nil))
           (view (rexel-list-test--make-view "work" '(("blk-1" ""))))
           (scope nil))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () '(nil)))
                ((symbol-function 'rexel-attached-p) (lambda (_h _s) nil))
                ((symbol-function 'rexel-block-buffer) (lambda (_b) nil))
                ((symbol-function 'rexel-request)
                 (lambda (_h method payload &optional cb)
                   (pcase method
                     ("session.attach_all"
                      (setq scope (alist-get 'event_scope payload))
                      (funcall cb '((sessions . [((session_id . "sid-1")
                                                  (label . "work"))]))
                               nil))
                     ("session.view"
                      (funcall cb view nil))
                     ("com.superlogical.terminal.process"
                      (funcall cb '((home . "/Users/me")
                                    (foreground . ((name . "fish")
                                                   (cwd . "/Users/me/proj"))))
                               nil))
                     ("com.superlogical.terminal.program_status"
                      (funcall cb '((records . [((id . "")
                                                 (state . "blocked")
                                                 (kind . "input")
                                                 (effective_app . "claude"))]))
                               nil)))))
                ((symbol-function 'ghostel-status-label)
                 (lambda (recs) (and recs " [status]"))))
        (rexel-list--fetch-host nil)
        (rexel-list--render)
        (should (equal scope "all"))
        (let ((txt (with-current-buffer rexel-list-buffer-name
                     (buffer-string))))
          (should (string-search "local" txt))
          (should (string-search "work" txt))
          (should (string-search "detached" txt))
          (should (string-search "fish in ~/proj" txt))
          (let ((status-pos (string-search "[status]" txt))
                (fish-pos (string-search "fish" txt)))
            (should status-pos)
            (should (< status-pos fish-pos))))))))

(ert-deftest rexel-list-test-connect-host-reuses-connected-and-handles-error ()
  "Connecting reuses an open host and handles dial errors without throwing."
  (rexel-list-test--with-clean-state
    (let ((dialed nil)
          (fetched nil)
          (cb-called nil))
      (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () '("box")))
                ((symbol-function 'rexel-connect)
                 (lambda (&rest _) (setq dialed t)))
                ((symbol-function 'rexel-list--fetch-host)
                 (lambda (h) (setq fetched h))))
        (rexel-list--connect-host "box" (lambda () (setq cb-called t)))
        (should-not dialed)
        (should (equal fetched "box"))
        (should cb-called)))
    ;; Disconnected host marks connecting state and schedules a render.
    (let ((rendered nil))
      (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () nil))
                ((symbol-function 'rexel-connect) #'ignore)
                ((symbol-function 'rexel-list--schedule-render)
                 (lambda (&rest _) (setq rendered t))))
        (rexel-list--connect-host "box")
        (should rendered)
        (should (eq (gethash "box" rexel-list--conn-state) 'connecting))))
    ;; Synchronous error clears connecting state and does not propagate.
    (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () nil))
              ((symbol-function 'rexel-connect)
               (lambda (&rest _) (error "Connection refused"))))
      (should-not (rexel-list--connect-host "dead"))
      (should-not (gethash "dead" rexel-list--conn-state)))))

(ert-deftest rexel-list-test-connection-lifecycle ()
  "Connection state transitions update host list, status text and cache."
  (rexel-list-test--with-clean-state
    (let ((connected nil)
          (fetched nil))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel-connected-hosts)
                 (lambda () (and connected '("tramp"))))
                ((symbol-function 'rexel-list--fetch-host)
                 (lambda (h) (push h fetched))))
        ;; `connected' adds unknown host and fetches it.
        (setq connected t)
        (puthash "tramp" 'connecting rexel-list--conn-state)
        (rexel-list--on-connection "tramp" 'connected)
        (should (member "tramp" rexel-list--hosts))
        (should-not (gethash "tramp" rexel-list--conn-state))
        (should (equal fetched '("tramp")))
        ;; `lost' renders reconnecting.
        (setq connected nil)
        (rexel-list--server-data "tramp")
        (rexel-list--on-connection "tramp" 'lost)
        (rexel-list--render)
        (should (string-search "tramp  reconnecting..."
                               (with-current-buffer rexel-list-buffer-name
                                 (buffer-string))))
        ;; `closed' clears cache and renders disconnected.
        (rexel-list--on-connection "tramp" 'closed)
        (should-not (gethash "tramp" rexel-list--data))
        (should-not (gethash "tramp" rexel-list--conn-state))
        (rexel-list--render)
        (should (string-search "tramp  disconnected"
                               (with-current-buffer rexel-list-buffer-name
                                 (buffer-string))))))))

(ert-deftest rexel-list-test-incremental-events ()
  "Server events update sessions, views, processes and program statuses."
  (rexel-list-test--with-clean-state
    (let ((rexel-list--hosts '("box"))
          (fetched nil)
          (rendered nil))
      (let ((data (rexel-list--server-data "box")))
        (setf (rexel-list--server-sessions data)
              '(("sid-1" . "one") ("sid-2" . "two"))))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel-list--fetch-host)
                 (lambda (_h) (push 'host fetched)))
                ((symbol-function 'rexel-list--fetch-session)
                 (lambda (_h sid) (push sid fetched)))
                ((symbol-function 'rexel-list--schedule-render)
                 (lambda (&rest _) (setq rendered t))))
        ;; `session_created' refreshes the host.
        (rexel-list--on-server-event "session_created" nil nil "box")
        (should (equal fetched '(host)))
        ;; `session_view_changed' refreshes a known session or whole host.
        (setq fetched nil)
        (rexel-list--on-server-event "session_view_changed" nil "sid-1" "box")
        (should (equal fetched '("sid-1")))
        (setq fetched nil)
        (rexel-list--on-server-event "session_view_changed" nil "sid-new" "box")
        (should (equal fetched '(host)))
        ;; `process_changed' updates cached process report with zero RPCs.
        (setq fetched nil)
        (rexel-list--on-server-event
         "block_event"
         '((creator_name . "com.superlogical.terminal")
           (name . "process_changed")
           (block_id . "blk-1")
           (payload . ((home . "/Users/me")
                       (foreground . ((name . "python3")
                                      (cwd . "/Users/me/app"))))))
         "sid-1" "box")
        (should-not fetched)
        (should (gethash "blk-1" (rexel-list--server-processes
                                  (gethash "box" rexel-list--data))))
        ;; `program_status_changed' and `program_status_removed' update cache.
        (rexel-list--on-server-event
         "block_event"
         '((creator_name . "com.superlogical.terminal")
           (name . "program_status_changed")
           (block_id . "blk-1")
           (payload . ((record . ((id . "")
                                  (state . "blocked")
                                  (kind . "question")
                                  (effective_app . "claude"))))))
         "sid-1" "box")
        (should-not fetched)
        (let ((entries (gethash "blk-1" (rexel-list--server-statuses
                                         (gethash "box" rexel-list--data)))))
          (should (equal (plist-get (cdr (assoc "" entries)) :app) "claude")))
        (rexel-list--on-server-event
         "block_event"
         '((creator_name . "com.superlogical.terminal")
           (name . "program_status_removed")
           (block_id . "blk-1")
           (payload . ((ids . [""]))))
         "sid-1" "box")
        (should-not (gethash "blk-1" (rexel-list--server-statuses
                                      (gethash "box" rexel-list--data))))
        ;; `block_closed' clears cached process/status and fetches session.
        (rexel-list--on-server-event
         "block_closed" '((block_id . "blk-1")) "sid-1" "box")
        (should-not (gethash "blk-1" (rexel-list--server-processes
                                      (gethash "box" rexel-list--data))))
        (should (equal fetched '("sid-1")))
        ;; `client_connected' schedules render.
        (setq rendered nil)
        (rexel-list--on-server-event "client_connected" nil "sid-1" "box")
        (should rendered)
        ;; `session_destroyed' removes session with zero RPCs.
        (setq fetched nil)
        (rexel-list--on-server-event
         "session_destroyed" '((session_id . "sid-2")) nil "box")
        (should-not fetched)
        (should-not (assoc "sid-2" (rexel-list--server-sessions
                                    (gethash "box" rexel-list--data))))))))

(ert-deftest rexel-list-test-render-buttons-collapse-and-standard-bindings ()
  "The buffer uses standard `special-mode' bindings and clickable buttons."
  (rexel-list-test--with-clean-state
    (let ((rexel-list--hosts '(nil "macmini"))
          (view (rexel-list-test--make-view "proj" '(("blk-1" "shell")))))
      (let ((data (rexel-list--server-data nil)))
        (setf (rexel-list--server-sessions data) '(("sid-1" . "proj")))
        (puthash "sid-1" view (rexel-list--server-views data)))
      (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () '(nil)))
                ((symbol-function 'rexel-attached-p) (lambda (_h _s) t))
                ((symbol-function 'rexel-block-buffer) (lambda (_b) nil)))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (should (eq revert-buffer-function #'rexel-list--revert))
          (should (eq (key-binding (kbd "q")) #'quit-window))
          (should (eq (key-binding (kbd "g")) #'revert-buffer))
          (rexel-list--render)
          (goto-char (point-min))
          (should (button-at (point)))
          (should (string-search "shell" (buffer-string)))
          (should (string-search "macmini  disconnected" (buffer-string)))
          (rexel-list-next)
          (rexel-list-toggle-collapse)
          (should-not (string-search "shell" (buffer-string)))
          (should (string-search "..." (buffer-string)))
          (rexel-list-toggle-collapse)
          (should (string-search "shell" (buffer-string))))))))

(ert-deftest rexel-list-test-activate-block-uses-rexel-show-block ()
  "Activating a block calls `rexel-show-block' beside `*Rex*'."
  (rexel-list-test--with-clean-state
    (let ((rexel-list--hosts '("box"))
          (shown nil))
      (let ((data (rexel-list--server-data "box")))
        (setf (rexel-list--server-sessions data) '(("sid-9" . "still-marsh")))
        (puthash "sid-9"
                 (rexel-list-test--make-view "still-marsh" '(("blk-9" "app")))
                 (rexel-list--server-views data)))
      (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () '("box")))
                ((symbol-function 'rexel-attached-p) (lambda (_h _s) nil))
                ((symbol-function 'rexel-block-buffer) (lambda (_b) nil))
                ((symbol-function 'rexel-show-block)
                 (lambda (host sid bid action)
                   (setq shown (list host sid bid action)))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-next)
          (rexel-list-next)
          (rexel-list-activate)
          (should (equal shown (list "box" "sid-9" "blk-9"
                                     rexel-list--display-action))))))))

(ert-deftest rexel-list-test-new-session-and-tab-show-block ()
  "Creating a session or tab delegates to public API and shows its block."
  (rexel-list-test--with-clean-state
    (let ((rexel-list--hosts '(nil))
          (connected t)
          (created nil)
          (shown nil))
      (let ((data (rexel-list--server-data nil)))
        (setf (rexel-list--server-sessions data) '(("sid-1" . "alpha")))
        (puthash "sid-1"
                 (rexel-list-test--make-view "alpha" '(("blk-1" "sh")))
                 (rexel-list--server-views data)))
      (cl-letf (((symbol-function 'rexel-connected-hosts)
                 (lambda () (and connected '(nil))))
                ((symbol-function 'rexel-attached-p) (lambda (_h _s) t))
                ((symbol-function 'rexel-block-buffer) (lambda (_b) nil))
                ((symbol-function 'rexel-create-session)
                 (lambda (host label cb)
                   (setq created (list host label default-directory))
                   (funcall cb "sid-new" "blk-new")))
                ((symbol-function 'rexel-create-tab)
                 (lambda (host sid label cb)
                   (setq created (list host sid label))
                   (funcall cb sid "blk-tab")))
                ((symbol-function 'rexel-show-block)
                 (lambda (host sid bid action)
                   (setq shown (list host sid bid action)))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (setq default-directory "/tmp/origin/")
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-new-session "work")
          (should (equal created '(nil "work" "/tmp/origin/")))
          (should (equal shown (list nil "sid-new" "blk-new"
                                     rexel-list--display-action)))
          ;; Open a new tab on session line.
          (rexel-list-next)
          (rexel-list-new-tab)
          (should (equal created '(nil "sid-1" nil)))
          (should (equal shown (list nil "sid-1" "blk-tab"
                                     rexel-list--display-action)))
          ;; Disconnected host raises clean user-error on new-tab.
          (setq connected nil)
          (should-error (rexel-list-new-tab) :type 'user-error))))))

(ert-deftest rexel-list-test-attach-detach-rename-destroy ()
  "Session commands delegate to public APIs and enforce attach state."
  (rexel-list-test--with-clean-state
    (let ((rexel-list--hosts '(nil))
          (attached nil)
          (calls nil))
      (let ((data (rexel-list--server-data nil)))
        (setf (rexel-list--server-sessions data) '(("sid-1" . "alpha")))
        (puthash "sid-1"
                 (rexel-list-test--make-view "alpha" '(("blk-1" "sh")))
                 (rexel-list--server-views data)))
      (cl-letf (((symbol-function 'rexel-connected-hosts) (lambda () '(nil)))
                ((symbol-function 'rexel-attached-p) (lambda (_h _s) attached))
                ((symbol-function 'rexel-block-buffer) (lambda (_b) nil))
                ((symbol-function 'rexel-attach-session)
                 (lambda (h s) (push (list 'attach h s) calls)))
                ((symbol-function 'rexel-detach-session)
                 (lambda (h s) (push (list 'detach h s) calls)))
                ((symbol-function 'read-string) (lambda (&rest _) "beta"))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'rexel-request)
                 (lambda (h method payload &optional _cb)
                   (push (list 'req h method payload) calls))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-next) ; session
          (rexel-list-attach)
          (should (equal (car calls) '(attach nil "sid-1")))
          (should-error (rexel-list-detach) :type 'user-error)
          (setq attached t)
          (rexel-list-detach)
          (should (equal (car calls) '(detach nil "sid-1")))
          (rexel-list-rename-session)
          (should (equal (car calls)
                         '(req nil "session.set_label"
                               ((session_id . "sid-1") (label . "beta")))))
          (rexel-list-destroy-session)
          (should (equal (car calls)
                         '(req nil "session.destroy"
                               ((session_id . "sid-1"))))))))))

(ert-deftest rexel-list-test-close-block-attached-and-detached ()
  "Closing uses `rexel-close-block' for live buffers and `block.close' else."
  (rexel-list-test--with-clean-state
    (let ((rexel-list--hosts '(nil))
          (buf (generate-new-buffer " *rex-close-test*"))
          (live-buf nil)
          (closed nil))
      (unwind-protect
          (progn
            (let ((data (rexel-list--server-data nil)))
              (setf (rexel-list--server-sessions data) '(("sid-1" . "s")))
              (puthash "sid-1"
                       (rexel-list-test--make-view "s" '(("blk-1" "sh")))
                       (rexel-list--server-views data)))
            (cl-letf (((symbol-function 'rexel-connected-hosts)
                       (lambda () '(nil)))
                      ((symbol-function 'rexel-attached-p) (lambda (_h _s) t))
                      ((symbol-function 'rexel-block-buffer)
                       (lambda (_b) live-buf))
                      ((symbol-function 'rexel-host) (lambda (_b) nil))
                      ((symbol-function 'rexel-close-block)
                       (lambda () (setq closed (list 'buffer (current-buffer)))))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'rexel-request)
                       (lambda (h m p &optional _cb)
                         (setq closed (list 'rpc h m p)))))
              (with-current-buffer (get-buffer-create rexel-list-buffer-name)
                (rexel-list-mode)
                (rexel-list--render)
                (goto-char (point-min))
                (rexel-list-next)
                (rexel-list-next)
                ;; With a live block buffer, delegates to `rexel-close-block'.
                (setq live-buf buf)
                (rexel-list-close-block)
                (should (equal closed (list 'buffer buf)))
                ;; Without a buffer, confirms and sends `block.close'.
                (setq live-buf nil closed nil)
                (rexel-list-close-block)
                (should (equal closed
                               '(rpc nil "block.close"
                                     ((session_id . "sid-1")
                                      (block_id . "blk-1"))))))))
        (kill-buffer buf)))))

(ert-deftest rexel-list-test-buffer-local-cleanup ()
  "Killing `*Rex*' removes hooks, timers and cached snapshots."
  (rexel-list-test--with-clean-state
    (let ((buf (get-buffer-create rexel-list-buffer-name))
          (other (generate-new-buffer " *other*")))
      (rexel-list--server-data nil)
      (puthash nil 'connecting rexel-list--conn-state)
      (with-current-buffer buf
        (rexel-list-mode)
        (should (local-variable-p 'kill-buffer-hook)))
      (should (memq #'rexel-list--on-server-event rexel-event-functions))
      (should (memq #'rexel-list--on-connection rexel-connection-functions))
      (kill-buffer other)
      (should (memq #'rexel-list--on-server-event rexel-event-functions))
      (should (memq #'rexel-list--on-connection rexel-connection-functions))
      (kill-buffer buf)
      (should-not (memq #'rexel-list--on-server-event rexel-event-functions))
      (should-not (memq #'rexel-list--on-connection rexel-connection-functions))
      (should (zerop (hash-table-count rexel-list--data)))
      (should (zerop (hash-table-count rexel-list--conn-state)))
      (should-not rexel-list--render-timer))))

(provide 'rexel-list-test)

;;; rexel-list-test.el ends here
