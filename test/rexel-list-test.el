;;; rexel-list-test.el --- Tests for rexel-list -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for `rexel-list', its incremental event updates, button rendering,
;; actions and minibuffer jump commands, with connections and requests
;; stubbed.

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
         (rexel-list--collapsed (make-hash-table :test #'equal))
         (rexel-list--active-block-id nil)
         (rexel-list--render-timer nil)
         (rexel-list--hooks-installed nil)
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

(ert-deftest rexel-list-test-auto-connect-policy ()
  "Local host always auto-connects; remote hosts follow the custom option."
  (let ((rexel-list-auto-connect-hosts nil))
    (should (rexel-list--auto-connect-p nil))
    (should-not (rexel-list--auto-connect-p "macmini"))
    (should-not (rexel-list--auto-connect-p "studio")))
  (let ((rexel-list-auto-connect-hosts t))
    (should (rexel-list--auto-connect-p nil))
    (should (rexel-list--auto-connect-p "macmini")))
  (let ((rexel-list-auto-connect-hosts '("macmini")))
    (should (rexel-list--auto-connect-p nil))
    (should (rexel-list--auto-connect-p "macmini"))
    (should-not (rexel-list--auto-connect-p "studio"))))

(ert-deftest rexel-list-test-merge-blocks-preserves-metadata ()
  "Refreshing a view keeps cached program, cwd and status to avoid flicker."
  (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
         (old (list (rexel-list--make-block
                     :id "blk-1" :tab-name "1"
                     :program "claude" :cwd "~/proj" :status-text "waiting")))
         (view (rexel-list-test--make-view "work" '(("blk-1" ""))))
         (merged (rexel-list--merge-blocks conn "sid-1" view old))
         (blk (car merged)))
    (should (= (length merged) 1))
    (should (equal (rexel-list--block-program blk) "claude"))
    (should (equal (rexel-list--block-cwd blk) "~/proj"))
    (should (equal (rexel-list--block-status-text blk) "waiting"))))

(ert-deftest rexel-list-test-incremental-events ()
  "Server events update the affected session or block without full reload."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (blk (rexel-list--make-block :id "blk-1" :tab-name "1"
                                        :program "fish" :cwd "~/a"))
           (sess (rexel-list--make-session :id "sid-1" :label "alpha"
                                           :attached t :blocks (list blk)))
           (host (rexel-list--make-host :label nil :endpoints '("sock")
                                        :status 'connected :conn conn
                                        :sessions (list sess)))
           (fetched nil))
      (setq rexel-list--hosts (list host))
      (with-current-buffer (get-buffer-create rexel-list-buffer-name)
        (rexel-list-mode))
      (cl-letf (((symbol-function 'rexel-list--fetch-host)
                 (lambda (&rest _) (push 'host fetched)))
                ((symbol-function 'rexel-list--fetch-session)
                 (lambda (_c s &optional _cb)
                   (push (rexel-list--session-id s) fetched))))
        ;; `process-changed' updates in place with zero RPC.
        (rexel-list--on-event
         conn 'process-changed "sid-1"
         (cons "blk-1"
               '((home . "/Users/me")
                 (foreground . ((name . "python3") (cwd . "/Users/me/app"))))))
        (should (equal (rexel-list--block-program blk) "python3"))
        (should (equal (rexel-list--block-cwd blk) "~/app"))
        (should-not fetched)
        ;; `view-applied' updates label and blocks in place with zero RPC.
        (rexel-list--on-event
         conn 'view-applied "sid-1"
         (rexel-list-test--make-view "renamed" '(("blk-1" "") ("blk-2" "sh"))))
        (should (equal (rexel-list--session-label sess) "renamed"))
        (should (= (length (rexel-list--session-blocks sess)) 2))
        (should-not fetched)
        ;; `session-view-changed' refreshes only that single session.
        (rexel-list--on-event conn 'session-view-changed "sid-1" nil)
        (should (equal fetched '("sid-1")))
        ;; `session-forgotten' marks session detached with zero extra RPC.
        (setq fetched nil)
        (rexel-list--on-event conn 'session-forgotten "sid-1" nil)
        (should-not (rexel-list--session-attached sess))
        (should-not fetched)
        ;; `session-destroyed' removes session in place with zero extra RPC.
        (rexel-list--on-event conn 'session-destroyed "sid-1" nil)
        (should-not (rexel-list--host-sessions host))
        (should-not fetched)))))

(ert-deftest rexel-list-test-render-buttons-and-collapse ()
  "The list buffer renders clickable buttons and toggles collapse cleanly."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (live-buf (generate-new-buffer " *rex-list-test-blk*")))
      (unwind-protect
          (let* ((blk (rexel-list--make-block :id "blk-1" :tab-name "1"
                                              :program "fish"
                                              :cwd "~/proj"
                                              :buffer live-buf))
                 (sess (rexel-list--make-session :id "sid-1" :label "proj"
                                                 :attached t
                                                 :blocks (list blk)))
                 (local (rexel-list--make-host :label nil :endpoints '("sock")
                                               :status 'connected :conn conn
                                               :sessions (list sess)))
                 (remote (rexel-list--make-host :label "macmini"
                                                :endpoints '("ssh://macmini")
                                                :status 'disconnected)))
            (puthash "blk-1" live-buf (rexel--conn-blocks conn))
            (setf (rexel--conn-sessions conn) '(("sid-1" . "proj")))
            (setq rexel-list--hosts (list local remote)
                  rexel-list--active-block-id "blk-1")
            (with-current-buffer (get-buffer-create rexel-list-buffer-name)
              (rexel-list-mode)
              (should (eq revert-buffer-function #'rexel-list--revert))
              (should (eq (key-binding (kbd "q")) #'quit-window))
              (should (eq (key-binding (kbd "g")) #'revert-buffer))
              (rexel-list--render)
              (let ((txt (buffer-string)))
                (should (string-search rexel-list-local-host-label txt))
                (should (string-search "proj" txt))
                (should (string-search "fish" txt))
                (should (string-search "macmini" txt))
                (should (string-search "(connect)" txt)))
              ;; Host line has a standard button.
              (goto-char (point-min))
              (should (button-at (point)))
              ;; Move to session line, collapse and re-expand.
              (rexel-list-next)
              (should (eq (plist-get (rexel-list--item-at-point) :type) 'session))
              (rexel-list-toggle-collapse)
              (should-not (string-search "fish" (buffer-string)))
              (rexel-list-toggle-collapse)
              (should (string-search "fish" (buffer-string)))))
        (kill-buffer live-buf)))))

(ert-deftest rexel-list-test-remote-host-connects-on-demand ()
  "Activating a disconnected remote host dials it on demand."
  (rexel-list-test--with-clean-state
    (let ((dialed nil)
          (remote (rexel-list--make-host :label "macmini"
                                         :endpoints '("ssh://macmini")
                                         :status 'disconnected)))
      (setq rexel-list--hosts (list remote))
      (cl-letf (((symbol-function 'rexel--connect)
                 (lambda (host _cb) (setq dialed host))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-activate)
          (should (equal dialed '("macmini" "ssh://macmini")))
          (should (eq (rexel-list--host-status remote) 'connecting)))))))

(ert-deftest rexel-list-test-detached-block-attaches-and-pops ()
  "Activating a detached block attaches its session and uses `rexel--pop-to-block'."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :host "macmini" :endpoints '("ssh://macmini")
                                   :client-id t))
           (attached nil)
           (popped nil)
           (blk (rexel-list--make-block :id "blk-9" :title "Issue 12"))
           (sess (rexel-list--make-session :id "sid-9" :label "still-marsh"
                                           :attached nil :blocks (list blk)))
           (host (rexel-list--make-host :label "macmini"
                                        :endpoints '("ssh://macmini")
                                        :status 'connected :conn conn
                                        :sessions (list sess))))
      (setq rexel-list--hosts (list host))
      (cl-letf (((symbol-function 'rexel--ready-p) (lambda (_) t))
                ((symbol-function 'rexel--attach)
                 (lambda (_c sid cb) (setq attached sid) (funcall cb nil)))
                ((symbol-function 'rexel--pop-to-block)
                 (lambda (_c bid &optional _a) (setq popped bid) t)))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-next)
          (rexel-list-next)
          (rexel-list-activate)
          (should (equal attached "sid-9"))
          (should (equal popped "blk-9"))
          (should (equal rexel-list--active-block-id "blk-9")))))))

(ert-deftest rexel-list-test-new-tab-checks-conn-before-use ()
  "Opening a tab on a disconnected host signals a clean user error."
  (rexel-list-test--with-clean-state
    (let* ((sess (rexel-list--make-session :id "sid-1" :label "alpha"))
           (host (rexel-list--make-host :label "macmini" :status 'disconnected
                                        :conn nil :sessions (list sess))))
      (should-error (rexel-list--new-tab-in-session host sess)
                    :type 'user-error))))

(ert-deftest rexel-list-test-close-and-rename-delegate-to-rexel ()
  "Closing and renaming delegate to `rexel--close-block' and `rexel--rename-session'."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (blk (rexel-list--make-block :id "blk-1" :tab-name "1"))
           (sess (rexel-list--make-session :id "sid-1" :label "alpha"
                                           :blocks (list blk)))
           (host (rexel-list--make-host :label nil :endpoints '("sock")
                                        :status 'connected :conn conn
                                        :sessions (list sess)))
           (closed nil)
           (renamed nil))
      (setq rexel-list--hosts (list host))
      (cl-letf (((symbol-function 'rexel--ready-p) (lambda (_) t))
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'read-string) (lambda (&rest _) "beta"))
                ((symbol-function 'rexel--close-block)
                 (lambda (_c sid bid) (setq closed (list sid bid))))
                ((symbol-function 'rexel--rename-session)
                 (lambda (_c sid label &optional _cb)
                   (setq renamed (list sid label)))))
        (with-current-buffer (get-buffer-create rexel-list-buffer-name)
          (rexel-list-mode)
          (rexel-list--render)
          (goto-char (point-min))
          (rexel-list-next) ; session
          (rexel-list-rename-session)
          (should (equal renamed '("sid-1" "beta")))
          (rexel-list-next) ; block
          (rexel-list-close-block)
          (should (equal closed '("sid-1" "blk-1"))))))))

(ert-deftest rexel-list-test-jump-candidates-mru-and-toggle ()
  "Jump candidates place the previous attached item first for RET toggle."
  (rexel-list-test--with-clean-state
    (let* ((conn (rexel--make-conn :endpoints '("sock") :client-id t))
           (buf1 (generate-new-buffer " *rex-j1*"))
           (buf2 (generate-new-buffer " *rex-j2*")))
      (unwind-protect
          (let* ((blk1 (rexel-list--make-block :id "blk-1" :program "fish"
                                               :buffer buf1))
                 (blk2 (rexel-list--make-block :id "blk-2" :program "claude"
                                               :buffer buf2))
                 (blk3 (rexel-list--make-block :id "blk-3" :title "Issue 12"))
                 (s1 (rexel-list--make-session :id "sid-1" :label "alpha"
                                               :attached t :blocks (list blk1)))
                 (s2 (rexel-list--make-session :id "sid-2" :label "beta"
                                               :attached t :blocks (list blk2)))
                 (s3 (rexel-list--make-session :id "sid-3" :label "gamma"
                                               :attached nil :blocks (list blk3)))
                 (local (rexel-list--make-host :label nil :status 'connected
                                               :conn conn
                                               :sessions (list s1 s2 s3)))
                 (remote (rexel-list--make-host :label "macmini"
                                                :status 'disconnected)))
            (setq rexel-list--hosts (list local remote))
            (cl-letf (((symbol-function 'rexel-block-buffers)
                       (lambda () (list buf1 buf2)))
                      ((symbol-function 'rexel-block-p)
                       (lambda (&optional b)
                         (memq (or b (current-buffer)) (list buf1 buf2))))
                      ((symbol-function 'rexel-block-id)
                       (lambda (&optional b)
                         (if (eq (or b (current-buffer)) buf1) "blk-1" "blk-2")))
                      ((symbol-function 'rexel-session-id)
                       (lambda (&optional b)
                         (if (eq (or b (current-buffer)) buf1) "sid-1" "sid-2"))))
              (with-current-buffer buf1
                (let ((blocks (rexel-list--candidates 'block))
                      (sessions (rexel-list--candidates 'session)))
                  (should (= (length blocks) 4))
                  (should (equal (rexel-list--block-id
                                  (plist-get (cdar blocks) :block))
                                 "blk-2"))
                  (should (= (length sessions) 4))
                  (should (equal (rexel-list--session-id
                                  (plist-get (cdar sessions) :session))
                                 "sid-2"))))))
        (kill-buffer buf1)
        (kill-buffer buf2)))))

(ert-deftest rexel-list-test-buffer-local-cleanup ()
  "Killing `*Rex*' tears down hooks via its buffer-local `kill-buffer-hook'."
  (rexel-list-test--with-clean-state
    (let ((buf (get-buffer-create rexel-list-buffer-name))
          (other (generate-new-buffer " *other-buf*")))
      (with-current-buffer buf
        (rexel-list-mode)
        (should (local-variable-p 'kill-buffer-hook)))
      (should rexel-list--hooks-installed)
      (should (memq #'rexel-list--on-event rexel--event-functions))
      ;; Killing an unrelated buffer keeps hooks active.
      (kill-buffer other)
      (should rexel-list--hooks-installed)
      ;; Killing `*Rex*' cleans everything up.
      (kill-buffer buf)
      (should-not rexel-list--hooks-installed)
      (should-not (memq #'rexel-list--on-event rexel--event-functions))
      (should-not rexel-list--render-timer))))

(provide 'rexel-list-test)

;;; rexel-list-test.el ends here
