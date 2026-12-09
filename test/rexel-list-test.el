;;; rexel-list-test.el --- Tests for rexel-list -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for `rexel-list', its async server queries, incremental event
;; handling, commands and cleanup, with connections and requests stubbed.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rexel-list)

;; The tests run without ghostel's native module.
(fset 'ghostel-ensure-module #'ignore)

(defmacro rexel-list-test--with-clean-state (&rest body)
  "Run BODY with isolated `rexel-list' state and tear it down afterwards."
  (declare (indent 0))
  `(let ((rexel-list--hosts nil)
         (rexel-list--data (make-hash-table :test #'eq))
         (rexel-list--collapsed (make-hash-table :test #'equal))
         (rexel-list--render-timer nil)
         (rexel--conns nil)
         (rexel--event-functions nil))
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

(ert-deftest rexel-list-test-notify-demotes-errors ()
  "Errors in `rexel--event-functions' are demoted and do not stop other hooks."
  (let* ((called nil)
         (rexel--event-functions
          (list (lambda (&rest _) (error "Boom"))
                (lambda (_c ev sid payload)
                  (setq called (list ev sid payload))))))
    (rexel--notify (rexel--make-conn) 'session-destroyed "sid-1" '((a . 1)))
    (should (equal called '(session-destroyed "sid-1" ((a . 1)))))))

(ert-deftest rexel-list-test-fetch-host-populates-sessions-views-and-processes ()
  "Fetching a host runs attach_all, session.view and terminal.process."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '((nil "sock")))
           (view (rexel-list-test--make-view "work" '(("blk-1" "")))))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel--request)
                 (lambda (_c method _payload &optional cb)
                   (pcase method
                     ("session.attach_all"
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
        (rexel-list--fetch-host conn)
        (rexel-list--render)
        (let ((txt (with-current-buffer rexel-list-buffer-name
                     (buffer-string))))
          (should (string-search "local" txt))
          (should (string-search "work" txt))
          (should (string-search "detached" txt))
          (should (string-search "fish  ~/proj" txt))
          (let ((status-pos (string-search "[status]" txt))
                (fish-pos (string-search "fish" txt)))
            (should status-pos)
            (should (< status-pos fish-pos))))))))

(ert-deftest rexel-list-test-connect-host-reuses-ready-and-handles-error ()
  "Connecting reuses a ready conn and handles dial errors without throwing."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :host "box" :endpoints '("ssh://box")
                                   :client-id t))
           (rexel--conns (list conn))
           (dialed nil)
           (fetched nil)
           (cb-conn nil))
      (cl-letf (((symbol-function 'rexel--connect)
                 (lambda (&rest _) (setq dialed t)))
                ((symbol-function 'rexel-list--fetch-host)
                 (lambda (c) (setq fetched c))))
        (rexel-list--connect-host '("box" "ssh://box")
                                  (lambda (c) (setq cb-conn c)))
        (should-not dialed)
        (should (eq fetched conn))
        (should (eq cb-conn conn))))
    ;; Disconnected host whose dial signals an error does not propagate,
    ;; and connecting schedules an immediate render for feedback.
    (let ((rendered nil))
      (cl-letf (((symbol-function 'rexel--connect) #'ignore)
                ((symbol-function 'rexel-list--schedule-render)
                 (lambda (&rest _) (setq rendered t))))
        (rexel-list--connect-host '("box" "ssh://box"))
        (should rendered)))
    (cl-letf (((symbol-function 'rexel--connect)
               (lambda (&rest _) (error "Connection refused"))))
      (should-not (rexel-list--connect-host '("dead" "ssh://dead"))))))

(ert-deftest rexel-list-test-view-applied-without-cache-fetches-host ()
  "After reconnect or external attach, `view-applied' fetches the host once."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :host "box" :endpoints '("ssh://box")
                                   :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '(("box" "ssh://box")))
           (fetched nil))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel-list--fetch-host)
                 (lambda (c) (push c fetched))))
        (rexel-list--on-event
         conn 'view-applied "sid-1"
         (rexel-list-test--make-view "work" '(("blk-1" ""))))
        ;; Second `view-applied' before `attach_all' answers must not re-fetch.
        (rexel-list--on-event
         conn 'view-applied "sid-2"
         (rexel-list-test--make-view "other" '(("blk-2" ""))))
        (should (equal fetched (list conn)))
        (should (gethash conn rexel-list--data))))))

(ert-deftest rexel-list-test-incremental-events-and-disconnect ()
  "Events update incrementally without double-fetching attached sessions."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :host "box" :endpoints '("ssh://box")
                                   :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '(("box" "ssh://box")))
           (fetched nil))
      (setf (rexel--conn-sessions conn) '(("sid-att" . "att")))
      (let ((data (rexel-list--server-data conn)))
        (setf (rexel-list--server-sessions data)
              '(("sid-att" . "att") ("sid-det" . "det"))))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel-list--fetch-host)
                 (lambda (_c) (push 'host fetched)))
                ((symbol-function 'rexel-list--fetch-session)
                 (lambda (_c sid) (push sid fetched))))
        ;; Attached `session-view-changed' does NOT duplicate core's fetch.
        (rexel-list--on-event conn 'session-view-changed "sid-att" nil)
        (should-not fetched)
        ;; Detached `session-view-changed' fetches only that session.
        (rexel-list--on-event conn 'session-view-changed "sid-det" nil)
        (should (equal fetched '("sid-det")))
        ;; Unknown session fetches the host.
        (setq fetched nil)
        (rexel-list--on-event conn 'session-view-changed "sid-new" nil)
        (should (equal fetched '(host)))
        ;; `view-applied' updates label and view with zero RPCs.
        (setq fetched nil)
        (rexel-list--on-event
         conn 'view-applied "sid-att"
         (rexel-list-test--make-view "renamed" '(("blk-1" ""))))
        (should-not fetched)
        (should (equal (alist-get "sid-att"
                                  (rexel-list--server-sessions
                                   (gethash conn rexel-list--data))
                                  nil nil #'equal)
                       "renamed"))
        ;; `process-changed' uses uniform alist payload with `block_id'.
        (rexel-list--on-event
         conn 'process-changed "sid-att"
         '((block_id . "blk-1")
           (home . "/Users/me")
           (foreground . ((name . "python3") (cwd . "/Users/me/app")))))
        (should-not fetched)
        (should (gethash "blk-1" (rexel-list--server-processes
                                  (gethash conn rexel-list--data))))
        ;; `session-destroyed' removes session with zero RPCs.
        (rexel-list--on-event conn 'session-destroyed "sid-det" nil)
        (should-not (assoc "sid-det" (rexel-list--server-sessions
                                      (gethash conn rexel-list--data))))
        ;; `connection-closed' clears snapshot and renders disconnected.
        (setf (rexel--conn-client-id conn) nil)
        (rexel-list--on-event conn 'connection-closed nil nil)
        (should-not (gethash conn rexel-list--data))
        (rexel-list--render)
        (should (string-search "disconnected"
                               (with-current-buffer rexel-list-buffer-name
                                 (buffer-string))))))))

(ert-deftest rexel-list-test-render-buttons-collapse-and-standard-bindings ()
  "The buffer uses standard `special-mode' bindings and clickable buttons."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '((nil "sock") ("macmini" "ssh://macmini")))
           (view (rexel-list-test--make-view "proj" '(("blk-1" "shell")))))
      (let ((data (rexel-list--server-data conn)))
        (setf (rexel-list--server-sessions data) '(("sid-1" . "proj")))
        (puthash "sid-1" view (rexel-list--server-views data)))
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
        (should (string-search "shell" (buffer-string)))))))

(ert-deftest rexel-list-test-detached-block-attaches-and-pops ()
  "Activating a detached block attaches its session and pops to it."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :host "box" :endpoints '("ssh://box")
                                   :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '(("box" "ssh://box")))
           (attached nil)
           (popped nil))
      (let ((data (rexel-list--server-data conn)))
        (setf (rexel-list--server-sessions data) '(("sid-9" . "still-marsh")))
        (puthash "sid-9"
                 (rexel-list-test--make-view "still-marsh" '(("blk-9" "app")))
                 (rexel-list--server-views data)))
      (cl-letf (((symbol-function 'rexel--with-session)
                 (lambda (_c sid cb) (setq attached sid) (funcall cb nil)))
                ((symbol-function 'rexel--pop-to-block)
                 (lambda (_c bid &optional _a)
                   (when attached (setq popped bid) t))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-next)
          (rexel-list-next)
          (rexel-list-activate)
          (should (equal attached "sid-9"))
          (should (equal popped "blk-9")))))))

(ert-deftest rexel-list-test-new-session-respects-label-fn-and-reuses-conn ()
  "Creating a session reuses a ready conn, label function and origin cwd."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '((nil "sock")))
           (rexel-session-label-function (lambda (s) (concat "pre-" s)))
           (dialed nil)
           (created nil))
      (cl-letf (((symbol-function 'rexel--connect)
                 (lambda (&rest _) (setq dialed t)))
                ((symbol-function 'rexel--create-session)
                 (lambda (_c label cwd _cb)
                   (setq created (list label cwd)))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (setq default-directory "/tmp/origin/")
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-new-session "work")
          (should-not dialed)
          (should (equal created '("pre-work" "/tmp/origin"))))))))

(ert-deftest rexel-list-test-close-block-ignores-kill-buffer-keep ()
  "Closing a block calls `rexel--close-block' even with `keep' kill action."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '((nil "sock")))
           (rexel-kill-buffer-action 'keep)
           (buf (generate-new-buffer " *rex-close-test*"))
           (closed nil))
      (unwind-protect
          (progn
            (puthash "blk-1" buf (rexel--conn-blocks conn))
            (let ((data (rexel-list--server-data conn)))
              (setf (rexel-list--server-sessions data) '(("sid-1" . "s")))
              (puthash "sid-1"
                       (rexel-list-test--make-view "s" '(("blk-1" "sh")))
                       (rexel-list--server-views data)))
            (cl-letf (((symbol-function 'ghostel-command-running-p)
                       (lambda () nil))
                      ((symbol-function 'rexel--close-block)
                       (lambda (_c sid bid) (setq closed (list sid bid)))))
              (with-current-buffer (get-buffer-create rexel-list-buffer-name)
                (rexel-list-mode)
                (rexel-list--render)
                (goto-char (point-min))
                (rexel-list-next)
                (rexel-list-next)
                (rexel-list-close-block)
                (should (equal closed '("sid-1" "blk-1"))))))
        (kill-buffer buf)))))

(ert-deftest rexel-list-test-new-tab-and-rename-and-sync ()
  "New tab checks conn; rename and sync delegate to core functions."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (rexel--conns (list conn))
           (rexel-list--hosts '((nil "sock")))
           (buf (generate-new-buffer " *rex-sync-test*"))
           (renamed nil)
           (synced nil))
      (unwind-protect
          (progn
            (puthash "blk-1" buf (rexel--conn-blocks conn))
            (let ((data (rexel-list--server-data conn)))
              (setf (rexel-list--server-sessions data) '(("sid-1" . "alpha")))
              (puthash "sid-1"
                       (rexel-list-test--make-view "alpha" '(("blk-1" "sh")))
                       (rexel-list--server-views data)))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "beta"))
                      ((symbol-function 'rexel--rename-session)
                       (lambda (_c sid label &optional _cb)
                         (setq renamed (list sid label))))
                      ((symbol-function 'rexel-sync-layout)
                       (lambda () (setq synced (current-buffer)))))
              (with-current-buffer (get-buffer-create rexel-list-buffer-name)
                (rexel-list-mode)
                (rexel-list--render)
                (goto-char (point-min))
                (rexel-list-next) ; session
                (rexel-list-rename-session)
                (should (equal renamed '("sid-1" "beta")))
                (rexel-list-next) ; block
                (rexel-list-sync-layout)
                (should (eq synced buf))
                ;; Disconnected conn raises clean user-error on new-tab.
                (setf (rexel--conn-client-id conn) nil)
                (should-error (rexel-list-new-tab) :type 'user-error))))
        (kill-buffer buf)))))

(ert-deftest rexel-list-test-buffer-local-cleanup ()
  "Killing `*Rex*' removes hooks, timers and cached snapshots."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (buf (get-buffer-create rexel-list-buffer-name))
           (other (generate-new-buffer " *other*")))
      (rexel-list--server-data conn)
      (with-current-buffer buf
        (rexel-list-mode)
        (should (local-variable-p 'kill-buffer-hook)))
      (should (memq #'rexel-list--on-event rexel--event-functions))
      (kill-buffer other)
      (should (memq #'rexel-list--on-event rexel--event-functions))
      (kill-buffer buf)
      (should-not (memq #'rexel-list--on-event rexel--event-functions))
      (should (zerop (hash-table-count rexel-list--data)))
      (should-not rexel-list--render-timer))))

(provide 'rexel-list-test)

;;; rexel-list-test.el ends here
