;;; forge-cp-ui.el --- Magit-section UI, right split & ghostel integration -*- lexical-binding: t; -*-

;; Author: Roman
;; Keywords: git, tools, vc

;;; Commentary:
;; Mission Control buffer (`*forge-control-plane*') built on `magit-section',
;; with a hidden-until-needed reusable ~50% right split for `ghostel' shells
;; and `magit-status'.

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'compile)
(require 'eieio)
(require 'magit-section)
(require 'subr-x)
(require 'transient)
(require 'forge-cp-core)
(require 'forge-cp-git)
(require 'forge-cp-github)

;;;; External Declarations

(defvar ghostel-buffer-name)
(defvar ghostel-buffer-name-function)
(defvar ghostel--process)
(defvar ghostel--command-running)
(defvar ghostel-command-start-functions)
(defvar ghostel-command-finish-functions)
(defvar ghostel-exit-functions)
(defvar magit-display-buffer-function)
(defvar doom-real-buffer-modes)
(defvar evil-normal-state-map)

(declare-function ghostel "ghostel" (&optional arg))
(declare-function ghostel-send-string "ghostel" (string))
(declare-function magit-status-setup-buffer "magit-status" (directory))
(declare-function magit-diff-range "magit-diff" (rev-or-range &optional args files))
(declare-function persp-add-buffer "persp-mode" (buff-or-buffs &optional perspective switchorno))
(declare-function centaur-tabs-mode-on-p "centaur-tabs" ())
(declare-function centaur-tabs-local-mode "centaur-tabs" (&optional arg))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function vi-tilde-fringe-mode "vi-tilde-fringe" (&optional arg))

;;;; Constants & Buffer-Local State

(defconst forge-cp-buffer-name "*forge-control-plane*"
  "Name of the Git Control Plane buffer.")

(defvar-local forge-cp-worktree-path-stamp nil
  "Permanent buffer-local truename of the worktree owning a `ghostel' buffer.")
(put 'forge-cp-worktree-path-stamp 'permanent-local t)

(defvar-local forge-cp-ghostel-role nil
  "Role of a managed `ghostel' buffer: `'shell' or `'agent'.")
(put 'forge-cp-ghostel-role 'permanent-local t)

(defvar-local forge-cp-agent-state nil
  "Attention state for a managed agent `ghostel' buffer: `'waiting' or `'idle'.")
(put 'forge-cp-agent-state 'permanent-local t)

(defvar-local forge-cp-agent-last-activity 0.0
  "Float epoch time of the most recent PTY redraw in an agent buffer.")
(put 'forge-cp-agent-last-activity 'permanent-local t)

(defvar-local forge-cp-agent-label nil
  "Display label (e.g. \"opencode\", \"hermes\") for an agent `ghostel' buffer.")
(put 'forge-cp-agent-label 'permanent-local t)

(defvar forge-cp-ui--activity-render-timer nil
  "Debounced timer for lightweight UI badge refreshes on agent activity.")

(defvar forge-cp-ui--idle-recheck-timer nil
  "Timer that re-renders badges after `forge-cp-agent-active-window-seconds'.")

(defvar forge-cp-ui--agy-states nil
  "Cached alist of normalized workspace paths to Antigravity Desktop state plists.")

(defvar forge-cp-ui--agy-acked (make-hash-table :test 'equal)
  "Map of Antigravity `conversationId' to last acknowledged `updatedAt' timestamp.")

(defvar-local forge-cp-ui--tickets nil
  "Currently rendered list of `forge-cp-ticket' structs.")

(defvar-local forge-cp-ui--include-todo nil
  "Non-nil when \"Todo\" board stories are included in the view.")

(defvar-local forge-cp-ui--meta nil
  "Header metadata plist (`:project-title', `:last-sync', `:syncing', etc.).")

(defvar-local forge-cp-ui--cached-worktrees nil
  "Most recent list of scanned `forge-cp-worktree' structs.")

(defvar forge-cp-ui-refresh-fn nil
  "Callback `(fn &optional force)' invoked to refresh data from `forge-cp'.")

(defvar forge-cp-ui-rebuild-fn nil
  "Callback `(fn include-todo-p)' invoked to rebuild tickets from cached data.")

(defvar forge-cp-ui-add-worktree-fn nil
  "Callback `(fn worktree)' to optimistically register a newly created worktree.")

;;;; Faces

(defface forge-cp-header-title
  '((t :inherit bold :height 1.15))
  "Face for the control plane banner title."
  :group 'forge-cp)

(defface forge-cp-header-meta
  '((t :inherit font-lock-comment-face))
  "Face for secondary header metadata."
  :group 'forge-cp)

(defface forge-cp-notice
  '((t :inherit warning :weight semi-bold))
  "Face for actionable notices in the control plane header."
  :group 'forge-cp)

(defface forge-cp-error
  '((t :inherit error :weight bold))
  "Face for errors in the control plane header."
  :group 'forge-cp)

(defface forge-cp-ticket-id
  '((t :inherit magit-section-heading :weight bold))
  "Face for ticket short IDs."
  :group 'forge-cp)

(defface forge-cp-ticket-status-active
  '((t :inherit font-lock-keyword-face :weight semi-bold))
  "Face for active / In Progress ticket status labels."
  :group 'forge-cp)

(defface forge-cp-ticket-status-todo
  '((t :inherit font-lock-comment-face))
  "Face for Todo ticket status labels."
  :group 'forge-cp)

(defface forge-cp-status-not-opened
  '((t :inherit font-lock-string-face :weight bold))
  "Face for NOT OPENED CR state."
  :group 'forge-cp)

(defface forge-cp-status-draft
  '((t :inherit font-lock-comment-face :weight bold))
  "Face for DRAFT CR state."
  :group 'forge-cp)

(defface forge-cp-status-open
  '((t :inherit success :weight bold))
  "Face for OPEN CR state."
  :group 'forge-cp)

(defface forge-cp-status-merged
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for MERGED CR state."
  :group 'forge-cp)

(defface forge-cp-status-closed
  '((t :inherit error :weight bold))
  "Face for CLOSED CR state."
  :group 'forge-cp)

(defface forge-cp-ci-pass
  '((t :inherit success :weight bold))
  "Face for CI PASS badge."
  :group 'forge-cp)

(defface forge-cp-ci-fail
  '((t :inherit error :weight bold))
  "Face for CI FAIL badge."
  :group 'forge-cp)

(defface forge-cp-ci-running
  '((t :inherit warning :weight bold))
  "Face for CI RUN badge."
  :group 'forge-cp)

(defface forge-cp-ci-none
  '((t :inherit font-lock-comment-face))
  "Face for CI neutral/skipped badge."
  :group 'forge-cp)

(defface forge-cp-term-badge
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for the live `[term]' worktree indicator."
  :group 'forge-cp)

(defface forge-cp-agent-run
  '((t :inherit warning :weight bold))
  "Face for an actively streaming `[agent:run]' badge."
  :group 'forge-cp)

(defface forge-cp-agent-wait
  '((t :inherit error :weight bold :inverse-video t))
  "Face for an attention-needing `[agent:wait!]' badge."
  :group 'forge-cp)

(defface forge-cp-agent-active
  '((t :inherit font-lock-builtin-face :weight bold))
  "Face for a live `[agent]' TUI badge."
  :group 'forge-cp)

(defface forge-cp-local-dirty
  '((t :inherit warning :weight bold))
  "Face for dirty local worktree indicator."
  :group 'forge-cp)

(defface forge-cp-branch
  '((t :inherit font-lock-variable-name-face))
  "Face for git branch names."
  :group 'forge-cp)

;;;; Magit Section Classes & Stable Identity Methods

(defclass forge-cp-root-section (magit-section) ())
(defclass forge-cp-ticket-section (magit-section) ())
(defclass forge-cp-cr-section (magit-section) ())
(defclass forge-cp-check-section (magit-section) ())

(cl-defmethod magit-section-ident-value ((section forge-cp-ticket-section))
  "Return stable identity string for a ticket SECTION."
  (forge-cp-ticket-id (oref section value)))

(cl-defmethod magit-section-ident-value ((section forge-cp-cr-section))
  "Return stable identity string for a CR SECTION."
  (let ((cr (oref section value)))
    (format "%s:%s:%s"
            (or (forge-cp-cr-repo cr) "")
            (or (forge-cp-cr-number cr) "local")
            (or (forge-cp-cr-branch cr) ""))))

(cl-defmethod magit-section-ident-value ((section forge-cp-check-section))
  "Return stable identity string for a CI check SECTION."
  (forge-cp-check-name (oref section value)))

;;;; 3-Layer Per-Worktree Ghostel Integration

(defun forge-cp-ui--truename-dir (path)
  "Return canonical directory truename for PATH, or nil."
  (when (and (stringp path) (not (string-empty-p path)))
    (file-name-as-directory
     (condition-case nil
         (file-truename (expand-file-name path))
       (error (expand-file-name path))))))

(defun forge-cp-ui--ghostel-live-p (buf)
  "Return non-nil if BUF is a live `ghostel-mode' buffer with a live process."
  (and (buffer-live-p buf)
       (with-current-buffer buf
         (and (derived-mode-p 'ghostel-mode)
              (boundp 'ghostel--process)
              (process-live-p ghostel--process)))))

(defun forge-cp-ui--ghostel-buffer-name (wt-path repo &optional role)
  "Compute deterministic `ghostel' buffer name for WT-PATH, REPO, and ROLE.
ROLE is `'shell' (default) or `'agent'."
  (let* ((repo-short (if (and (stringp repo) (not (string-empty-p repo)))
                         (file-name-nondirectory repo)
                       "repo"))
         (wt-base (file-name-nondirectory (directory-file-name wt-path)))
         (prefix (if (eq role 'agent) "*ghostel-agent:" "*ghostel:")))
    (format "%s%s:%s*" prefix repo-short wt-base)))

(defun forge-cp-ui--ghostel-role-matches-p (buf role)
  "Return non-nil if BUF matches ROLE (`'shell' or `'agent')."
  (let ((buf-role (buffer-local-value 'forge-cp-ghostel-role buf)))
    (if (eq role 'agent)
        (eq buf-role 'agent)
      (not (eq buf-role 'agent)))))

(defun forge-cp-ui-find-ghostel-buffer (wt-path &optional repo role)
  "Locate a live `ghostel' buffer for WT-PATH and ROLE (`'shell' or `'agent').
1. Buffer with `forge-cp-worktree-path-stamp' matching truename and ROLE.
2. Buffer with deterministic name for ROLE.
3. For `'shell' only: live `ghostel-mode' buffer inside WT-PATH (non-agent)."
  (when (and (stringp wt-path) (not (string-empty-p wt-path)))
    (let* ((role (or role 'shell))
           (target-true (forge-cp-ui--truename-dir wt-path))
           (det-name (forge-cp-ui--ghostel-buffer-name wt-path repo role))
           (bufs (buffer-list)))
      (or
       ;; Layer 1: permanent worktree path stamp + role
       (cl-find-if
        (lambda (b)
          (and (forge-cp-ui--ghostel-live-p b)
               (forge-cp-ui--ghostel-role-matches-p b role)
               (let ((stamp (buffer-local-value 'forge-cp-worktree-path-stamp b)))
                 (and stamp (string= (forge-cp-ui--truename-dir stamp) target-true)))))
        bufs)
       ;; Layer 2: deterministic buffer name
       (let ((named (get-buffer det-name)))
         (when (and (forge-cp-ui--ghostel-live-p named)
                    (forge-cp-ui--ghostel-role-matches-p named role))
           named))
       ;; Layer 3 (shell only): any non-agent ghostel buffer inside wt-path
       (when (eq role 'shell)
         (cl-find-if
          (lambda (b)
            (and (forge-cp-ui--ghostel-live-p b)
                 (forge-cp-ui--ghostel-role-matches-p b 'shell)
                 (let ((dir (forge-cp-ui--truename-dir
                             (buffer-local-value 'default-directory b))))
                   (and dir (string-prefix-p target-true dir)))))
          bufs))))))

(defun forge-cp-ui-agent-status (buf)
  "Compute live status symbol for agent `ghostel' buffer BUF.
Returns `'waiting', `'running', `'active', or `'idle'."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((now (float-time))
            (window (max 1 (or forge-cp-agent-active-window-seconds 4))))
        (cond
         ((eq forge-cp-agent-state 'waiting) 'waiting)
         ((and (numberp forge-cp-agent-last-activity)
               (> forge-cp-agent-last-activity 0.0)
               (< (- now forge-cp-agent-last-activity) window))
          'running)
         ((bound-and-true-p ghostel--command-running) 'active)
         (t 'idle))))))

(defun forge-cp-ui--schedule-badge-rerender (&optional delay)
  "Schedule a lightweight cached re-render of `*forge-control-plane*'."
  (when-let* ((cp-buf (get-buffer forge-cp-buffer-name)))
    (when (and (buffer-live-p cp-buf) (get-buffer-window cp-buf t))
      (unless (and (timerp forge-cp-ui--activity-render-timer)
                   (memq forge-cp-ui--activity-render-timer timer-list))
        (setq forge-cp-ui--activity-render-timer
              (run-at-time
               (or delay 0.5) nil
               (lambda ()
                 (setq forge-cp-ui--activity-render-timer nil)
                 (when-let* ((b (get-buffer forge-cp-buffer-name)))
                   (when (and (buffer-live-p b) (get-buffer-window b t))
                     (with-current-buffer b
                       (forge-cp-ui-render forge-cp-ui--tickets
                                           forge-cp-ui--meta
                                           forge-cp-ui--cached-worktrees)))))))))))

(defun forge-cp-ui--schedule-idle-recheck ()
  "Schedule a re-render after the active window to decay `[agent:run]'."
  (when (timerp forge-cp-ui--idle-recheck-timer)
    (cancel-timer forge-cp-ui--idle-recheck-timer))
  (let ((wait (+ 0.5 (max 1 (or forge-cp-agent-active-window-seconds 4)))))
    (setq forge-cp-ui--idle-recheck-timer
          (run-at-time
           wait nil
           (lambda ()
             (setq forge-cp-ui--idle-recheck-timer nil)
             (forge-cp-ui--schedule-badge-rerender 0.05))))))

(defun forge-cp-ui--on-ghostel-command-start (buf)
  "Mark agent BUF active on OSC 133 command start."
  (when (and (buffer-live-p buf)
             (eq (buffer-local-value 'forge-cp-ghostel-role buf) 'agent))
    (with-current-buffer buf
      (setq-local forge-cp-agent-state 'idle
                  forge-cp-agent-last-activity (float-time)))
    (forge-cp-ui--schedule-badge-rerender 0.2)
    (forge-cp-ui--schedule-idle-recheck)))

(defun forge-cp-ui--on-ghostel-command-finish (buf _exit-code)
  "Mark unselected agent BUF as `'waiting' on OSC 133 command finish."
  (when (and (buffer-live-p buf)
             (eq (buffer-local-value 'forge-cp-ghostel-role buf) 'agent))
    (unless (eq (window-buffer (selected-window)) buf)
      (with-current-buffer buf
        (setq-local forge-cp-agent-state 'waiting)))
    (forge-cp-ui--schedule-badge-rerender 0.1)))

(defun forge-cp-ui--on-ghostel-exit (_buf _status)
  "Refresh `*forge-control-plane*' badges when a managed `ghostel' exits."
  (forge-cp-ui--schedule-badge-rerender 0.1))

(defun forge-cp-ui--on-ghostel-notification (&rest _)
  "Mark unselected agent buffer as `'waiting' on OSC 9 / OSC 777 notification."
  (let ((buf (current-buffer)))
    (when (and (buffer-live-p buf)
               (eq (buffer-local-value 'forge-cp-ghostel-role buf) 'agent)
               (not (eq (window-buffer (selected-window)) buf)))
      (setq-local forge-cp-agent-state 'waiting)
      (forge-cp-ui--schedule-badge-rerender 0.1))))

(defun forge-cp-ui--on-ghostel-redraw (buf &optional _force)
  "Track recent PTY output activity in managed agent `ghostel' buffers."
  (when (and (buffer-live-p buf)
             (eq (buffer-local-value 'forge-cp-ghostel-role buf) 'agent))
    (let* ((now (float-time))
           (prev (buffer-local-value 'forge-cp-agent-last-activity buf))
           (window (max 1 (or forge-cp-agent-active-window-seconds 4)))
           (was-idle (>= (- now (or prev 0.0)) window)))
      (with-current-buffer buf
        (setq-local forge-cp-agent-last-activity now))
      (when was-idle
        (forge-cp-ui--schedule-badge-rerender 0.3))
      (forge-cp-ui--schedule-idle-recheck))))

(defun forge-cp-ui-clear-waiting-on-focus (&optional _frame)
  "Clear `'waiting' badge when user focuses a managed agent buffer."
  (let ((buf (window-buffer (selected-window))))
    (when (and (buffer-live-p buf)
               (eq (buffer-local-value 'forge-cp-ghostel-role buf) 'agent)
               (eq (buffer-local-value 'forge-cp-agent-state buf) 'waiting))
      (with-current-buffer buf
        (setq-local forge-cp-agent-state 'idle))
      (forge-cp-ui--schedule-badge-rerender 0.05))))

(defun forge-cp-ui--install-ghostel-hooks ()
  "Wire `ghostel' command, notification, redraw, and exit hooks for radar."
  (add-hook 'ghostel-command-start-functions #'forge-cp-ui--on-ghostel-command-start)
  (add-hook 'ghostel-command-finish-functions #'forge-cp-ui--on-ghostel-command-finish)
  (add-hook 'ghostel-exit-functions #'forge-cp-ui--on-ghostel-exit)
  (advice-add 'ghostel--handle-notification :after #'forge-cp-ui--on-ghostel-notification)
  (advice-add 'ghostel--redraw-now :after #'forge-cp-ui--on-ghostel-redraw))

(with-eval-after-load 'ghostel
  (forge-cp-ui--install-ghostel-hooks))

(defun forge-cp-ui--resolve-agent-command (cmd-str)
  "Resolve executable path in CMD-STR, checking user CLI directories as fallback."
  (let* ((trimmed (string-trim (or cmd-str "")))
         (parts (split-string-and-unquote trimmed))
         (exe (car parts))
         (rest (cdr parts))
         (resolved
          (when exe
            (or (executable-find exe)
                (cl-find-if
                 #'file-executable-p
                 (mapcar (lambda (dir) (expand-file-name exe dir))
                         '("~/.opencode/bin"
                           "~/.local/bin"
                           "~/.cargo/bin"
                           "~/.npm-global/bin"
                           "/snap/bin"
                           "/usr/local/bin")))))))
    (if resolved
        (mapconcat #'shell-quote-argument (cons resolved rest) " ")
      trimmed)))

;;;; Antigravity Desktop Hook State Reader

(defun forge-cp-ui--normalize-path-key (path)
  "Normalize PATH for workspace matching (case-insensitive under `/mnt/')."
  (when (and (stringp path) (not (string-empty-p path)))
    (let* ((expanded (condition-case nil
                         (file-truename (expand-file-name path))
                       (error (expand-file-name path))))
           (clean (directory-file-name expanded)))
      (if (string-match-p "\\`/mnt/[A-Za-z]\\(?:/\\|\\'\\)" clean)
          (downcase clean)
        clean))))

(defun forge-cp-ui-read-antigravity-states (&optional dir now)
  "Read live Antigravity Desktop conversation states from DIR.
Returns a sorted alist of `(NORMALIZED-PATH . PLIST)' where PLIST has
`:status' (`'running', `'waiting', `'error'), `:conversation-id', and
`:updated-at'."
  (let ((state-dir (or dir forge-cp-antigravity-state-dir))
        (cur-time (or now (float-time)))
        (stale-limit (max 60 (or forge-cp-antigravity-stale-seconds 7200)))
        (run-limit (max 30 (or forge-cp-antigravity-running-timeout-seconds 600)))
        (by-ws (make-hash-table :test 'equal)))
    (when (and (stringp state-dir) (file-directory-p state-dir))
      (dolist (file (directory-files state-dir t "\\.json\\'"))
        (ignore-errors
          (let* ((raw (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string)))
                 (parsed (json-parse-string raw
                                            :object-type 'alist
                                            :array-type 'list
                                            :null-object nil
                                            :false-object nil))
                 (conv-id (alist-get 'conversationId parsed))
                 (workspaces (alist-get 'workspaces parsed))
                 (raw-status (alist-get 'status parsed))
                 (updated-at (or (alist-get 'updatedAt parsed) 0.0))
                 (age (- cur-time updated-at))
                 (status (cond
                          ((> age stale-limit) nil)
                          ((equal raw-status "running")
                           (when (<= age run-limit) 'running))
                          ((equal raw-status "waiting") 'waiting)
                          ((equal raw-status "error") 'error)
                          (t nil))))
            (when (and status workspaces)
              (dolist (ws workspaces)
                (when-let* ((key (forge-cp-ui--normalize-path-key ws)))
                  (let ((existing (gethash key by-ws)))
                    (when (or (null existing)
                              (> updated-at (or (plist-get existing :updated-at) 0.0)))
                      (puthash key
                               (list :status status
                                     :conversation-id conv-id
                                     :updated-at updated-at)
                               by-ws))))))))))
    (let ((alist nil))
      (maphash (lambda (k v) (push (cons k v) alist)) by-ws)
      (sort alist (lambda (a b) (string< (car a) (car b)))))))

(defun forge-cp-ui-antigravity-status-for-path (wt-path &optional states)
  "Return active Antigravity Desktop state plist matching WT-PATH, or nil."
  (when-let* ((wt-key (forge-cp-ui--normalize-path-key wt-path)))
    (let ((wt-prefix (concat wt-key "/"))
          (best nil))
      (dolist (entry (or states forge-cp-ui--agy-states))
        (let ((ws-key (car entry))
              (info (cdr entry)))
          (when (or (string= ws-key wt-key)
                    (string-prefix-p wt-prefix ws-key))
            (let* ((conv-id (plist-get info :conversation-id))
                   (updated-at (or (plist-get info :updated-at) 0.0))
                   (status (plist-get info :status))
                   (acked-at (and conv-id (gethash conv-id forge-cp-ui--agy-acked))))
              (unless (and (memq status '(waiting error))
                           acked-at
                           (>= acked-at updated-at))
                (when (or (null best)
                          (> updated-at (or (plist-get best :updated-at) 0.0)))
                  (setq best info)))))))
      best)))

(defun forge-cp-ui--ack-antigravity-for-cr (cr)
  "Acknowledge any waiting/error Antigravity Desktop alert on CR's worktree."
  (when-let* ((wt (and cr (forge-cp-cr-worktree cr)))
              (wt-path (forge-cp-worktree-path wt))
              (info (forge-cp-ui-antigravity-status-for-path wt-path))
              (conv-id (plist-get info :conversation-id)))
    (when (memq (plist-get info :status) '(waiting error))
      (puthash conv-id (or (plist-get info :updated-at) (float-time))
               forge-cp-ui--agy-acked)
      (forge-cp-ui--schedule-badge-rerender 0.05))))

(defun forge-cp-ui-poll-antigravity-states ()
  "Refresh cached Antigravity Desktop states and re-render only if changed."
  (let ((fresh (forge-cp-ui-read-antigravity-states)))
    (unless (equal fresh forge-cp-ui--agy-states)
      (setq forge-cp-ui--agy-states fresh)
      (when-let* ((cp-buf (get-buffer forge-cp-buffer-name)))
        (when (and (buffer-live-p cp-buf) (get-buffer-window cp-buf t))
          (with-current-buffer cp-buf
            (forge-cp-ui-render forge-cp-ui--tickets
                                forge-cp-ui--meta
                                forge-cp-ui--cached-worktrees)))))))

(defun forge-cp-ui--register-workspace-buffer (buf)
  "Register BUF with Doom's active `persp-mode' workspace if available."
  (when (and (buffer-live-p buf) (fboundp 'persp-add-buffer))
    (ignore-errors (persp-add-buffer buf))))

;;;; Hidden-Until-Needed Reusable Right Split

(defun forge-cp-ui--find-right-pane ()
  "Return the live right-pane window in the current frame, or nil.
Never returns a window currently displaying `*forge-control-plane*'."
  (let ((cp-buf (get-buffer forge-cp-buffer-name)))
    (cl-find-if (lambda (w)
                  (and (window-parameter w 'forge-cp-right-pane)
                       (not (eq (window-buffer w) cp-buf))))
                (window-list nil 'no-minibuf))))

(defun forge-cp-ui--ensure-right-pane ()
  "Return the reusable right-pane window, creating a ~50% right split if needed."
  (or (forge-cp-ui--find-right-pane)
      (let* ((cp-win (or (get-buffer-window forge-cp-buffer-name)
                         (selected-window)))
             (new-win
              (with-selected-window cp-win
                (if (>= (frame-width) 130)
                    (split-window-right)
                  (split-window-below)))))
        (set-window-parameter new-win 'forge-cp-right-pane t)
        new-win)))

(defun forge-cp--display-in-right-pane (buffer)
  "Display BUFFER in the reusable right split and return that window.
Configures `quit-restore' and `magit-dedicated' so pressing `q' in Magit
closes the right split back to full width and refocuses `*forge-control-plane*'
without killing background `ghostel' buffers."
  (let ((cp-win (get-buffer-window forge-cp-buffer-name))
        (win (forge-cp-ui--ensure-right-pane)))
    (set-window-buffer win buffer)
    (set-window-parameter win 'quit-restore (list 'window 'window cp-win buffer))
    (set-window-parameter win 'magit-dedicated t)
    (forge-cp-ui--register-workspace-buffer buffer)
    (select-window win)
    win))

(defun forge-cp-ui--open-or-toggle-ghostel (wt-path repo &optional no-toggle)
  "Open or toggle a regular shell `ghostel' for WT-PATH in the right split.
When NO-TOGGLE is non-nil, focus the existing terminal instead of hiding it."
  (unless (and (stringp wt-path) (file-directory-p wt-path))
    (user-error "Worktree directory does not exist: %s" wt-path))
  (let* ((existing (forge-cp-ui-find-ghostel-buffer wt-path repo 'shell))
         (right-win (forge-cp-ui--find-right-pane)))
    (if (and (not no-toggle)
             existing right-win (eq (window-buffer right-win) existing))
        ;; Toggle off: hide right split while keeping ghostel process alive.
        (delete-window right-win)
      (let ((win (forge-cp-ui--ensure-right-pane))
            (det-name (forge-cp-ui--ghostel-buffer-name wt-path repo 'shell))
            (target-true (forge-cp-ui--truename-dir wt-path)))
        (set-window-parameter win 'magit-dedicated nil)
        (if existing
            (progn
              (with-current-buffer existing
                (setq-local forge-cp-worktree-path-stamp target-true)
                (setq-local forge-cp-ghostel-role 'shell))
              (set-window-buffer win existing)
              (forge-cp-ui--register-workspace-buffer existing)
              (select-window win))
          ;; Clean up any dead ghostel buffer sharing the deterministic name.
          (let ((stale (get-buffer det-name)))
            (when (and stale (not (forge-cp-ui--ghostel-live-p stale)))
              (kill-buffer stale)))
          (require 'ghostel)
          (select-window win)
          (let ((default-directory (file-name-as-directory (expand-file-name wt-path)))
                (ghostel-buffer-name det-name)
                (ghostel-buffer-name-function nil))
            (let ((buf (ghostel)))
              (when (buffer-live-p buf)
                (with-current-buffer buf
                  (setq-local forge-cp-worktree-path-stamp target-true)
                  (setq-local forge-cp-ghostel-role 'shell))
                (forge-cp-ui--register-workspace-buffer buf)))))
        ;; Re-render cached view so `[term]' indicator updates immediately.
        (when-let* ((cp-buf (get-buffer forge-cp-buffer-name)))
          (with-current-buffer cp-buf
            (forge-cp-ui-render forge-cp-ui--tickets forge-cp-ui--meta
                                forge-cp-ui--cached-worktrees)))))))

(defun forge-cp-ui--prompt-agent-command ()
  "Prompt user for an agent CLI from `forge-cp-agent-commands'.
Returns `(LABEL . COMMAND-STRING)'."
  (let* ((labels (mapcar #'car forge-cp-agent-commands))
         (choice (completing-read "Agent command: " labels nil nil nil nil (car labels)))
         (trimmed (string-trim choice)))
    (when (string-empty-p trimmed)
      (user-error "No agent command selected"))
    (if-let* ((entry (assoc trimmed forge-cp-agent-commands)))
        entry
      (cons (file-name-nondirectory (car (split-string-and-unquote trimmed)))
            trimmed))))

(defun forge-cp-ui--open-or-toggle-agent (wt-path repo &optional force-new)
  "Open or toggle a dedicated coding-agent `ghostel' buffer for WT-PATH.
Completely separate from the regular `t' shell buffer.
With non-nil FORCE-NEW, prompt to launch a fresh agent session."
  (unless (and (stringp wt-path) (file-directory-p wt-path))
    (user-error "Worktree directory does not exist: %s" wt-path))
  (let* ((existing (forge-cp-ui-find-ghostel-buffer wt-path repo 'agent))
         (right-win (forge-cp-ui--find-right-pane)))
    (cond
     ((and (not force-new)
           existing right-win (eq (window-buffer right-win) existing))
      ;; Toggle off: hide right split while keeping agent running.
      (delete-window right-win))
     ((and (not force-new) existing)
      (let ((win (forge-cp-ui--ensure-right-pane))
            (target-true (forge-cp-ui--truename-dir wt-path)))
        (set-window-parameter win 'magit-dedicated nil)
        (with-current-buffer existing
          (setq-local forge-cp-worktree-path-stamp target-true)
          (setq-local forge-cp-ghostel-role 'agent)
          (setq-local forge-cp-agent-state 'idle))
        (set-window-buffer win existing)
        (forge-cp-ui--register-workspace-buffer existing)
        (select-window win)
        (forge-cp-ui--schedule-badge-rerender 0.05)))
     (t
      (let* ((spec (forge-cp-ui--prompt-agent-command))
             (label (car spec))
             (cmd (forge-cp-ui--resolve-agent-command (cdr spec)))
             (win (forge-cp-ui--ensure-right-pane))
             (det-name (forge-cp-ui--ghostel-buffer-name wt-path repo 'agent))
             (target-true (forge-cp-ui--truename-dir wt-path)))
        (when (and existing force-new)
          (unless (y-or-n-p (format "Kill existing agent buffer %s and restart? "
                                    (buffer-name existing)))
            (user-error "Kept existing agent buffer"))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer existing)))
        (let ((stale (get-buffer det-name)))
          (when (and stale (not (forge-cp-ui--ghostel-live-p stale)))
            (kill-buffer stale)))
        (set-window-parameter win 'magit-dedicated nil)
        (require 'ghostel)
        (select-window win)
        (let ((default-directory (file-name-as-directory (expand-file-name wt-path)))
              (ghostel-buffer-name det-name)
              (ghostel-buffer-name-function nil))
          (let ((buf (ghostel)))
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (setq-local forge-cp-worktree-path-stamp target-true)
                (setq-local forge-cp-ghostel-role 'agent)
                (setq-local forge-cp-agent-label label)
                (setq-local forge-cp-agent-state 'idle)
                (setq-local forge-cp-agent-last-activity (float-time)))
              (forge-cp-ui--register-workspace-buffer buf)
              ;; Launch bare agent CLI cleanly after shell initializes.
              (run-at-time
               0.15 nil
               (lambda ()
                 (when (forge-cp-ui--ghostel-live-p buf)
                   (with-current-buffer buf
                     (ghostel-send-string (concat cmd "\r")))))))))
        (when-let* ((cp-buf (get-buffer forge-cp-buffer-name)))
          (with-current-buffer cp-buf
            (forge-cp-ui-render forge-cp-ui--tickets forge-cp-ui--meta
                                forge-cp-ui--cached-worktrees))))))))

;;;; Formatting & Section Rendering

(defun forge-cp-ui--format-cr-status (status)
  "Return propertized status pill string for CR STATUS."
  (pcase status
    ('not-opened (propertize "NOT OPENED" 'font-lock-face 'forge-cp-status-not-opened))
    ('draft      (propertize "DRAFT     " 'font-lock-face 'forge-cp-status-draft))
    ('open       (propertize "OPEN      " 'font-lock-face 'forge-cp-status-open))
    ('merged     (propertize "MERGED    " 'font-lock-face 'forge-cp-status-merged))
    ('closed     (propertize "CLOSED    " 'font-lock-face 'forge-cp-status-closed))
    (_           (propertize "UNKNOWN   " 'font-lock-face 'forge-cp-ci-none))))

(defun forge-cp-ui--format-ci (ci-status)
  "Return propertized CI icon + badge string for CI-STATUS."
  (pcase ci-status
    ('pass    (propertize "✓ PASS" 'font-lock-face 'forge-cp-ci-pass))
    ('fail    (propertize "✗ FAIL" 'font-lock-face 'forge-cp-ci-fail))
    ('running (propertize "● RUN " 'font-lock-face 'forge-cp-ci-running))
    (_        (propertize "—     " 'font-lock-face 'forge-cp-ci-none))))

(defun forge-cp-ui--format-check-status (status)
  "Return propertized icon + status label for a single check STATUS."
  (pcase status
    ('pass    (propertize "✓ PASS" 'font-lock-face 'forge-cp-ci-pass))
    ('fail    (propertize "✗ FAIL" 'font-lock-face 'forge-cp-ci-fail))
    ('running (propertize "● RUN " 'font-lock-face 'forge-cp-ci-running))
    ('skipped (propertize "⊘ SKIP" 'font-lock-face 'forge-cp-ci-none))
    (_        (propertize "—     " 'font-lock-face 'forge-cp-ci-none))))

(defun forge-cp-ui--format-agent-badge (buf)
  "Format live agent badge string for agent `ghostel' buffer BUF."
  (let ((label (or (buffer-local-value 'forge-cp-agent-label buf) "agent"))
        (status (forge-cp-ui-agent-status buf)))
    (pcase status
      ('waiting (propertize (format "[%s:wait!]" label) 'font-lock-face 'forge-cp-agent-wait))
      ('running (propertize (format "[%s:run]" label)   'font-lock-face 'forge-cp-agent-run))
      ('active  (propertize (format "[%s]" label)       'font-lock-face 'forge-cp-agent-active))
      (_        (propertize (format "[%s:idle]" label)  'font-lock-face 'forge-cp-header-meta)))))

(defun forge-cp-ui--format-agy-badge (info)
  "Format Antigravity Desktop badge string for status plist INFO."
  (pcase (plist-get info :status)
    ('running (propertize "[agy:run]"   'font-lock-face 'forge-cp-agent-run))
    ('waiting (propertize "[agy:wait!]" 'font-lock-face 'forge-cp-agent-wait))
    ('error   (propertize "[agy:err!]"  'font-lock-face 'forge-cp-agent-wait))
    (_ nil)))

(defun forge-cp-ui--format-worktree-tags (cr)
  "Return local worktree status tags (dirty, ahead/behind, `[term]', agent, agy)."
  (let ((wt (forge-cp-cr-worktree cr))
        (parts nil))
    (when wt
      (let ((wt-path (forge-cp-worktree-path wt))
            (dirty (forge-cp-worktree-dirty wt))
            (ahead (or (forge-cp-worktree-ahead wt) 0))
            (behind (or (forge-cp-worktree-behind wt) 0)))
        (if wt-path
            (progn
              (when dirty
                (push (propertize "*" 'font-lock-face 'forge-cp-local-dirty) parts))
              (when (> ahead 0)
                (push (propertize (format "+%d" ahead) 'font-lock-face 'forge-cp-ci-pass) parts))
              (when (> behind 0)
                (push (propertize (format "-%d" behind) 'font-lock-face 'forge-cp-ci-fail) parts))
              (when (forge-cp-ui-find-ghostel-buffer wt-path (forge-cp-cr-repo cr) 'shell)
                (push (propertize "[term]" 'font-lock-face 'forge-cp-term-badge) parts))
              (when-let* ((agent-buf (forge-cp-ui-find-ghostel-buffer
                                      wt-path (forge-cp-cr-repo cr) 'agent)))
                (push (forge-cp-ui--format-agent-badge agent-buf) parts))
              (when-let* ((agy-info (forge-cp-ui-antigravity-status-for-path wt-path))
                          (badge (forge-cp-ui--format-agy-badge agy-info)))
                (push badge parts)))
          (push (propertize "[branch]" 'font-lock-face 'forge-cp-header-meta) parts))))
    (mapconcat #'identity (nreverse parts) " ")))

(defun forge-cp-ui--format-review-conflict (cr)
  "Return review, merge-conflict, and unresolved-comment tags for CR."
  (let ((parts nil)
        (unresolved (or (forge-cp-cr-unresolved-comments cr) 0)))
    (when (eq (forge-cp-cr-mergeable cr) 'conflicting)
      (push (propertize "CONFLICT" 'font-lock-face 'forge-cp-ci-fail) parts))
    (pcase (forge-cp-cr-review-state cr)
      ("APPROVED"
       (push (propertize "APPROVED" 'font-lock-face 'forge-cp-ci-pass) parts))
      ("CHANGES_REQUESTED"
       (push (propertize "CHANGES" 'font-lock-face 'forge-cp-ci-fail) parts))
      ("REVIEW_REQUIRED"
       (push (propertize "REVIEW" 'font-lock-face 'forge-cp-ci-running) parts)))
    (when (> unresolved 0)
      (push (propertize (format "💬%d" unresolved) 'font-lock-face 'forge-cp-ci-running) parts))
    (mapconcat #'identity (nreverse parts) " ")))

(defun forge-cp-ui--insert-header (meta tickets)
  "Insert top status banner using META and TICKETS."
  (let* ((project-title (or (plist-get meta :project-title) "Git Control Plane"))
         (syncing (plist-get meta :syncing))
         (last-sync (plist-get meta :last-sync))
         (notice (plist-get meta :notice))
         (err (plist-get meta :error))
         (sync-str (cond
                    (syncing (propertize "syncing…" 'font-lock-face 'forge-cp-ci-running))
                    (last-sync (propertize (format "synced %s" last-sync)
                                           'font-lock-face 'forge-cp-header-meta))
                    (t (propertize "not synced yet" 'font-lock-face 'forge-cp-header-meta))))
         (todo-str (if forge-cp-ui--include-todo "Todo: ON" "Todo: OFF")))
    (insert (propertize (format " %s" project-title) 'font-lock-face 'forge-cp-header-title)
            "  "
            (propertize (format "[%d stories | %s]" (length tickets) todo-str)
                        'font-lock-face 'forge-cp-header-meta)
            "  "
            sync-str
            "\n")
    (insert (propertize
             " Keys: [TAB] fold  [t] term  [a] agent  [m/RET] magit  [d] diff  [l] ci-log  [!] attn  [w] wt  [f] todo  [gr] sync  [?] help\n"
             'font-lock-face 'forge-cp-header-meta))
    (when err
      (insert (propertize (format " ERROR: %s\n" err) 'font-lock-face 'forge-cp-error)))
    (when notice
      (insert (propertize (format " NOTICE: %s\n" notice) 'font-lock-face 'forge-cp-notice)))
    (insert "\n")))

(defun forge-cp-ui--insert-cr-section (cr)
  "Insert a `forge-cp-cr-section' for CR, with collapsible CI check children."
  (let* ((checks (forge-cp-cr-checks cr))
         (repo-short (file-name-nondirectory (or (forge-cp-cr-repo cr) "")))
         (ref-str (if (forge-cp-cr-number cr)
                      (format "%s#%d" repo-short (forge-cp-cr-number cr))
                    (format "%s:local" repo-short)))
         (status-pill (forge-cp-ui--format-cr-status (forge-cp-cr-status cr)))
         (ci-badge (forge-cp-ui--format-ci (forge-cp-cr-ci-status cr)))
         (review-str (forge-cp-ui--format-review-conflict cr))
         (wt-str (forge-cp-ui--format-worktree-tags cr))
         (branch-str (when (forge-cp-cr-branch cr)
                       (propertize (forge-cp-cr-branch cr)
                                   'font-lock-face 'forge-cp-branch)))
         (title-str (or (forge-cp-cr-title cr) ""))
         (heading (concat
                   "  " status-pill "  " ci-badge "  "
                   (propertize (format "%-22s" ref-str) 'font-lock-face 'bold)
                   " " title-str
                   (if (and branch-str (not (equal title-str (forge-cp-cr-branch cr))))
                       (concat "  (" branch-str ")")
                     "")
                   (if (string-empty-p review-str) "" (concat "  " review-str))
                   (if (string-empty-p wt-str) "" (concat "  " wt-str)))))
    (magit-insert-section (forge-cp-cr-section cr t)
      (magit-insert-heading heading)
      (when checks
        (dolist (chk checks)
          (magit-insert-section (forge-cp-check-section chk)
            (insert "      "
                    (forge-cp-ui--format-check-status (forge-cp-check-status chk))
                    "  "
                    (or (forge-cp-check-name chk) "check")
                    "\n")))))))

(defun forge-cp-ui--insert-ticket-section (ticket)
  "Insert a `forge-cp-ticket-section' for TICKET and its CRs."
  (let* ((status (or (forge-cp-ticket-board-status ticket) "Active"))
         (is-todo (string= (downcase (string-trim status)) "todo"))
         (status-face (if is-todo
                          'forge-cp-ticket-status-todo
                        'forge-cp-ticket-status-active))
         (crs (forge-cp-ticket-crs ticket))
         (heading (concat
                   (propertize (format "[%s]" status) 'font-lock-face status-face)
                   " "
                   (propertize (or (forge-cp-ticket-short-id ticket) "UNLINKED")
                               'font-lock-face 'forge-cp-ticket-id)
                   "  "
                   (or (forge-cp-ticket-title ticket) "")
                   (propertize (format " (%d)" (length crs))
                               'font-lock-face 'forge-cp-header-meta))))
    (magit-insert-section (forge-cp-ticket-section ticket is-todo)
      (magit-insert-heading heading)
      (if crs
          (dolist (cr crs)
            (forge-cp-ui--insert-cr-section cr))
        (insert (propertize "  (no pull requests or local branches yet — press `w' to create worktree)\n"
                            'font-lock-face 'forge-cp-header-meta)))
      (insert "\n"))))

(defun forge-cp-ui--snapshot-visibility ()
  "Record current visibility of all sections in `magit-section-visibility-cache'."
  (when magit-root-section
    (magit-map-sections
     (lambda (sec)
       (unless (eq sec magit-root-section)
         (magit-section-cache-visibility sec)))
     magit-root-section)))

(defun forge-cp-ui-render (tickets &optional meta cached-worktrees)
  "Render TICKETS into the current `*forge-control-plane*' buffer.
Preserves section fold states and restores cursor position (including
`window-point' on non-selected windows) to the same section."
  (let* ((inhibit-read-only t)
         (wins (get-buffer-window-list (current-buffer) nil t))
         (primary-win (or (get-buffer-window (current-buffer)) (car wins)))
         (saved-pos (if primary-win (window-point primary-win) (point)))
         (saved-ident (when-let* ((sec (ignore-errors
                                         (magit-section-at saved-pos))))
                        (unless (eq sec magit-root-section)
                          (magit-section-ident sec))))
         (saved-line (save-excursion
                       (goto-char (min saved-pos (point-max)))
                       (line-number-at-pos)))
         (saved-starts (mapcar (lambda (w) (cons w (window-start w))) wins)))
    (forge-cp-ui--snapshot-visibility)
    (setq forge-cp-ui--tickets tickets)
    (when meta
      (setq forge-cp-ui--meta meta))
    (when cached-worktrees
      (setq forge-cp-ui--cached-worktrees cached-worktrees))
    (setq-local magit-section-cache-visibility t)
    (erase-buffer)
    (magit-insert-section (forge-cp-root-section)
      (forge-cp-ui--insert-header (or forge-cp-ui--meta meta) tickets)
      (if tickets
          (dolist (tkt tickets)
            (forge-cp-ui--insert-ticket-section tkt))
        (insert (propertize
                 " No active stories or pull requests found.\n Press `f' to show Todo stories or `gr' to sync.\n"
                 'font-lock-face 'forge-cp-header-meta))))
    ;; Restore cursor position cleanly by section identity on buffer + all windows.
    (let ((target (and saved-ident
                       (magit-get-section saved-ident magit-root-section))))
      (cond
       (target
        (goto-char (oref target start)))
       (t
        (goto-char (point-min))
        (forward-line (max 0 (1- saved-line))))))
    (let ((restored-pos (point)))
      (dolist (entry saved-starts)
        (let ((w (car entry))
              (ws (cdr entry)))
          (when (window-live-p w)
            (set-window-point w restored-pos)
            (when (<= ws (point-max))
              (set-window-start w ws t))))))
    (magit-section-update-highlight)))

;;;; Section Context Helpers

(defun forge-cp-ui--section-of-class (class)
  "Return the nearest enclosing section of CLASS at point, or nil."
  (let ((sec (magit-current-section)))
    (while (and sec (not (object-of-class-p sec class)))
      (setq sec (oref sec parent)))
    sec))

(defun forge-cp-ui--cr-at-point ()
  "Return `forge-cp-cr' at point, or nil."
  (when-let* ((sec (forge-cp-ui--section-of-class 'forge-cp-cr-section)))
    (oref sec value)))

(defun forge-cp-ui--ticket-at-point ()
  "Return `forge-cp-ticket' at point, or nil."
  (when-let* ((sec (forge-cp-ui--section-of-class 'forge-cp-ticket-section)))
    (oref sec value)))

(defun forge-cp-ui--check-at-point ()
  "Return `forge-cp-check' at point, or nil."
  (when-let* ((sec (forge-cp-ui--section-of-class 'forge-cp-check-section)))
    (oref sec value)))

;;;; Interactive Commands

(defun forge-cp-ui-open-magit ()
  "Open `magit-status' in the right split for the CR worktree at point."
  (interactive)
  (let ((cr (forge-cp-ui--cr-at-point)))
    (unless cr
      (user-error "Move point to a PR / branch row first"))
    (let* ((wt (forge-cp-cr-worktree cr))
           (wt-path (and wt (forge-cp-worktree-path wt))))
      (cond
       ((and wt-path (file-directory-p wt-path))
        (forge-cp-ui--ack-antigravity-for-cr cr)
        (require 'magit)
        (let ((magit-display-buffer-function #'forge-cp--display-in-right-pane))
          (magit-status-setup-buffer (file-name-as-directory wt-path))))
       ((y-or-n-p (format "No local worktree checked out for %s. Create one now? "
                          (or (forge-cp-cr-branch cr) (forge-cp-cr-title cr))))
        (forge-cp-ui-new-worktree))
       (t
        (message "No local worktree for this CR"))))))

(defun forge-cp-ui-ret ()
  "Context-aware RET: open check URL, open Magit for CR, or toggle ticket fold."
  (interactive)
  (cond
   ((forge-cp-ui--check-at-point)
    (forge-cp-ui-browse))
   ((forge-cp-ui--cr-at-point)
    (let* ((cr (forge-cp-ui--cr-at-point))
           (wt (forge-cp-cr-worktree cr))
           (wt-path (and wt (forge-cp-worktree-path wt))))
      (if (and wt-path (file-directory-p wt-path))
          (forge-cp-ui-open-magit)
        (if (forge-cp-cr-url cr)
            (browse-url (forge-cp-cr-url cr))
          (forge-cp-ui-open-magit)))))
   ((forge-cp-ui--ticket-at-point)
    (magit-section-toggle (forge-cp-ui--section-of-class 'forge-cp-ticket-section)))
   (t
    (message "Nothing actionable at point"))))

(defun forge-cp-ui-toggle-terminal ()
  "Open or toggle the regular per-worktree `ghostel' shell in the right split."
  (interactive)
  (let ((cr (forge-cp-ui--cr-at-point)))
    (unless cr
      (user-error "Move point to a PR / branch row first"))
    (let* ((wt (forge-cp-cr-worktree cr))
           (wt-path (and wt (forge-cp-worktree-path wt))))
      (cond
       ((and wt-path (file-directory-p wt-path))
        (forge-cp-ui--open-or-toggle-ghostel wt-path (forge-cp-cr-repo cr)))
       ((y-or-n-p (format "No local worktree checked out for %s. Create one now? "
                          (or (forge-cp-cr-branch cr) (forge-cp-cr-title cr))))
        (forge-cp-ui-new-worktree))
       (t
        (message "No local worktree for this CR"))))))

(defun forge-cp-ui-toggle-agent (&optional force-new)
  "Open or toggle a dedicated coding-agent `ghostel' buffer in the right split.
Uses a separate `*ghostel-agent:...*' buffer independent from `t'.
With prefix arg FORCE-NEW (`C-u a'), prompt to start a fresh agent session."
  (interactive "P")
  (let ((cr (forge-cp-ui--cr-at-point)))
    (unless cr
      (user-error "Move point to a PR / branch row first"))
    (let* ((wt (forge-cp-cr-worktree cr))
           (wt-path (and wt (forge-cp-worktree-path wt))))
      (cond
       ((and wt-path (file-directory-p wt-path))
        (forge-cp-ui--open-or-toggle-agent wt-path (forge-cp-cr-repo cr) force-new))
       ((y-or-n-p (format "No local worktree checked out for %s. Create one now? "
                          (or (forge-cp-cr-branch cr) (forge-cp-cr-title cr))))
        (forge-cp-ui-new-worktree))
       (t
        (message "No local worktree for this CR"))))))

(defun forge-cp-ui-diff-branch ()
  "Open `magit-diff-range' against the branch merge-base in the right split.
Shows all committed and uncommitted changes on the CR's local worktree."
  (interactive)
  (let ((cr (forge-cp-ui--cr-at-point)))
    (unless cr
      (user-error "Move point to a PR / branch row first"))
    (let* ((wt (forge-cp-cr-worktree cr))
           (wt-path (and wt (forge-cp-worktree-path wt))))
      (unless (and wt-path (file-directory-p wt-path))
        (user-error "No local worktree checked out for %s"
                    (or (forge-cp-cr-branch cr) (forge-cp-cr-title cr))))
      (forge-cp-ui--ack-antigravity-for-cr cr)
      (message "Resolving merge-base for %s..." (or (forge-cp-cr-branch cr) wt-path))
      (forge-cp-git-resolve-merge-base-async
       wt-path
       (lambda (rev)
         (if (null rev)
             (message "forge-cp: could not determine default base branch for %s" wt-path)
           (require 'magit-diff)
           (let ((default-directory (file-name-as-directory wt-path))
                 (magit-display-buffer-function #'forge-cp--display-in-right-pane))
             (magit-diff-range rev))))))))

(defun forge-cp-ui--pick-actions-target ()
  "Return GitHub Actions target plist at point, or nil."
  (let* ((chk (forge-cp-ui--check-at-point))
         (cr (forge-cp-ui--cr-at-point))
         (wt (and cr (forge-cp-cr-worktree cr)))
         (wt-path (and wt (forge-cp-worktree-path wt))))
    (cond
     (chk
      (when-let* ((parsed (forge-cp-github-parse-actions-url (forge-cp-check-url chk))))
        (list :repo (plist-get parsed :repo)
              :run-id (plist-get parsed :run-id)
              :job-id (plist-get parsed :job-id)
              :name (or (forge-cp-check-name chk) "job")
              :failed-p (eq (forge-cp-check-status chk) 'fail)
              :wt-path wt-path)))
     (cr
      (let* ((checks (forge-cp-cr-checks cr))
             (chosen (or (cl-find-if
                          (lambda (c)
                            (and (eq (forge-cp-check-status c) 'fail)
                                 (forge-cp-github-parse-actions-url (forge-cp-check-url c))))
                          checks)
                         (cl-find-if
                          (lambda (c)
                            (forge-cp-github-parse-actions-url (forge-cp-check-url c)))
                          checks))))
        (when chosen
          (let ((parsed (forge-cp-github-parse-actions-url (forge-cp-check-url chosen))))
            (list :repo (plist-get parsed :repo)
                  :run-id (plist-get parsed :run-id)
                  :job-id (plist-get parsed :job-id)
                  :name (or (forge-cp-check-name chosen) "run")
                  :failed-p (eq (forge-cp-check-status chosen) 'fail)
                  :wt-path wt-path))))))))

(defun forge-cp-ui-view-ci-logs ()
  "Fetch GitHub Actions logs for the check or PR at point into the right split.
Opens in `compilation-mode' rooted at the CR's local worktree when available."
  (interactive)
  (let ((target (forge-cp-ui--pick-actions-target)))
    (unless target
      (user-error "No GitHub Actions check run found at point"))
    (let* ((repo (plist-get target :repo))
           (run-id (plist-get target :run-id))
           (job-id (plist-get target :job-id))
           (name (plist-get target :name))
           (failed-p (plist-get target :failed-p))
           (wt-path (plist-get target :wt-path))
           (buf-name (format "*forge-cp-ci:%s:%s*"
                             (file-name-nondirectory repo)
                             (forge-cp-worktree-slug name))))
      (message "Fetching GitHub Actions logs for %s (%s)..." name repo)
      (forge-cp-github-fetch-actions-log-async
       repo run-id job-id failed-p
       (lambda (ok text)
         (if (not ok)
             (message "forge-cp: failed to fetch CI logs: %s" text)
           (let ((buf (get-buffer-create buf-name)))
             (with-current-buffer buf
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert text)
                 (ansi-color-apply-on-region (point-min) (point-max)))
               (when (and wt-path (file-directory-p wt-path))
                 (setq default-directory (file-name-as-directory wt-path)))
               (compilation-mode)
               (goto-char (point-min)))
             (let ((win (forge-cp--display-in-right-pane buf)))
               (set-window-parameter win 'magit-dedicated nil)))))))))

(defun forge-cp-ui--cr-attention-reason (cr)
  "Return attention reason string for CR, or nil if no attention needed."
  (let* ((wt (forge-cp-cr-worktree cr))
         (wt-path (and wt (forge-cp-worktree-path wt)))
         (agent-buf (and wt-path
                         (forge-cp-ui-find-ghostel-buffer
                          wt-path (forge-cp-cr-repo cr) 'agent)))
         (agy-info (and wt-path
                        (forge-cp-ui-antigravity-status-for-path wt-path))))
    (cond
     ((and agent-buf (eq (forge-cp-ui-agent-status agent-buf) 'waiting))
      (format "%s waiting" (or (buffer-local-value 'forge-cp-agent-label agent-buf) "agent")))
     ((and agy-info (eq (plist-get agy-info :status) 'waiting))
      "Antigravity waiting")
     ((and agy-info (eq (plist-get agy-info :status) 'error))
      "Antigravity error")
     ((eq (forge-cp-cr-ci-status cr) 'fail) "CI failed")
     ((eq (forge-cp-cr-mergeable cr) 'conflicting) "merge conflict")
     ((equal (forge-cp-cr-review-state cr) "CHANGES_REQUESTED") "changes requested")
     ((> (or (forge-cp-cr-unresolved-comments cr) 0) 0)
      (format "%d unresolved comments" (forge-cp-cr-unresolved-comments cr)))
     (t nil))))

(defun forge-cp-ui-next-attention ()
  "Jump to the next CR needing attention (waiting agent/agy, failed CI, conflicts)."
  (interactive)
  (let ((agent-waiting nil)
        (other-attn nil))
    (when magit-root-section
      (magit-map-sections
       (lambda (sec)
         (when (object-of-class-p sec 'forge-cp-cr-section)
           (let* ((cr (oref sec value))
                  (reason (forge-cp-ui--cr-attention-reason cr)))
             (when reason
               (if (or (string-suffix-p "waiting" reason)
                       (string-prefix-p "Antigravity" reason))
                   (push (cons sec reason) agent-waiting)
                 (push (cons sec reason) other-attn))))))
       magit-root-section))
    (let* ((candidates (append (nreverse agent-waiting) (nreverse other-attn)))
           (cur-pos (point))
           (next (or (cl-find-if (lambda (item) (> (oref (car item) start) cur-pos))
                                 candidates)
                     (car candidates))))
      (if (null next)
          (message "forge-cp: all clear — no agents waiting or failing checks")
        (let* ((sec (car next))
               (reason (cdr next))
               (parent (oref sec parent)))
          (when (and parent (oref parent hidden))
            (magit-section-show parent))
          (goto-char (oref sec start))
          (magit-section-update-highlight)
          (message "Attention: %s (%s)"
                   (or (forge-cp-cr-branch (oref sec value))
                       (forge-cp-cr-title (oref sec value)))
                   reason))))))

(defun forge-cp-ui--cr-checkout-spec (cr)
  "Return (BRANCH . EXISTING-REMOTE-P) if CR has an un-checked-out branch.
Returns nil when CR is nil, has no branch, or already has a checked-out
worktree directory."
  (when (and cr (forge-cp-cr-branch cr))
    (let* ((wt (forge-cp-cr-worktree cr))
           (wt-path (and wt (forge-cp-worktree-path wt))))
      (unless (and wt-path (file-directory-p wt-path))
        (cons (forge-cp-cr-branch cr)
              (and (not (eq (forge-cp-cr-status cr) 'not-opened)) t))))))

(defun forge-cp-ui-new-worktree ()
  "Create a new managed worktree for the Story or CR at point and open `ghostel'."
  (interactive)
  (let* ((cr (forge-cp-ui--cr-at-point))
         (ticket (forge-cp-ui--ticket-at-point))
         (repos (forge-cp-git-list-base-repos forge-cp-ui--cached-worktrees)))
    (unless repos
      (user-error "No local base git repositories found in %S" forge-cp-repo-directories))
    (let* ((preferred-repo (or (and cr (forge-cp-cr-repo cr))
                               (and ticket (forge-cp-ticket-repo ticket))))
           (default-match (assoc preferred-repo repos))
           (chosen-repo-name
            (if (and default-match (or cr (= (length repos) 1)))
                (car default-match)
              (completing-read "Target repository: "
                               (mapcar #'car repos)
                               nil t nil nil (car default-match))))
           (base-path (cdr (assoc chosen-repo-name repos)))
           (checkout-spec (forge-cp-ui--cr-checkout-spec cr))
           (existing-remote-p (cdr checkout-spec))
           (branch-name
            (if checkout-spec
                (car checkout-spec)
              (let* ((default-slug
                      (if ticket
                          (forge-cp-worktree-slug
                           (downcase (truncate-string-to-width
                                      (or (forge-cp-ticket-title ticket) "work")
                                      32 nil nil nil)))
                        "work"))
                     (slug (read-string
                            (format "Branch slug (%s): " chosen-repo-name)
                            default-slug)))
                (if ticket
                    (forge-cp-format-branch-for-ticket ticket chosen-repo-name slug)
                  (forge-cp-worktree-slug slug))))))
      (message "Creating worktree %s in %s..." branch-name chosen-repo-name)
      (forge-cp-git-create-worktree-async
       base-path branch-name existing-remote-p
       (lambda (ok path-or-err)
         (if (not ok)
             (message "forge-cp: worktree creation failed: %s" path-or-err)
           (message "forge-cp: created worktree %s" path-or-err)
           (when (functionp forge-cp-ui-add-worktree-fn)
             (funcall forge-cp-ui-add-worktree-fn
                      (forge-cp-worktree-create
                       :repo chosen-repo-name
                       :repo-root base-path
                       :branch branch-name
                       :path path-or-err
                       :dirty nil
                       :ahead 0
                       :behind 0)))
           (forge-cp-ui--open-or-toggle-ghostel path-or-err chosen-repo-name t)
           (when (functionp forge-cp-ui-refresh-fn)
             (funcall forge-cp-ui-refresh-fn t))))))))

(defun forge-cp-ui-toggle-todo ()
  "Toggle visibility of \"Todo\" board stories in `*forge-control-plane*'."
  (interactive)
  (setq forge-cp-ui--include-todo (not forge-cp-ui--include-todo))
  (if (functionp forge-cp-ui-rebuild-fn)
      (funcall forge-cp-ui-rebuild-fn forge-cp-ui--include-todo)
    (when (functionp forge-cp-ui-refresh-fn)
      (funcall forge-cp-ui-refresh-fn t)))
  (message "forge-cp: Todo stories %s"
           (if forge-cp-ui--include-todo "shown" "hidden")))

(defun forge-cp-ui--url-at-point ()
  "Return the GitHub URL for the check, PR, Story, or project header at point."
  (or (when-let* ((chk (forge-cp-ui--check-at-point)))
        (forge-cp-check-url chk))
      (when-let* ((cr (forge-cp-ui--cr-at-point)))
        (forge-cp-cr-url cr))
      (when-let* ((tkt (forge-cp-ui--ticket-at-point)))
        (forge-cp-ticket-url tkt))
      (plist-get forge-cp-ui--meta :project-url)))

(defun forge-cp-ui-browse ()
  "Open the URL of the check, PR, Story, or Project v2 board in the browser."
  (interactive)
  (let ((url (forge-cp-ui--url-at-point)))
    (if (and (stringp url) (not (string-empty-p url)))
        (browse-url url)
      (user-error "No URL associated with item at point"))))

(defun forge-cp-ui-refresh ()
  "Manually refresh GitHub and local git state (bypasses focus debounce)."
  (interactive)
  (if (functionp forge-cp-ui-refresh-fn)
      (funcall forge-cp-ui-refresh-fn t)
    (message "forge-cp: refresh handler not initialized")))

(defun forge-cp-ui-quit ()
  "Hide any open right pane and bury `*forge-control-plane*'."
  (interactive)
  (when-let* ((right-win (forge-cp-ui--find-right-pane)))
    (when (and (window-live-p right-win) (not (one-window-p t)))
      (delete-window right-win)))
  (quit-window))

;;;; Transient Help Menu

(transient-define-prefix forge-cp-dispatch ()
  "Git Control Plane command menu."
  [["Worktrees & Terminals"
    ("t" "Toggle shell terminal (right pane)"     forge-cp-ui-toggle-terminal)
    ("a" "Toggle/launch coding agent terminal"    forge-cp-ui-toggle-agent)
    ("m" "Open Magit status (right pane)"         forge-cp-ui-open-magit)
    ("d" "Diff branch vs merge-base (right pane)" forge-cp-ui-diff-branch)
    ("w" "Create new Story worktree"              forge-cp-ui-new-worktree)]
   ["Review, CI & Navigation"
    ("l" "View GitHub Actions log (right pane)"   forge-cp-ui-view-ci-logs)
    ("!" "Jump to next item needing attention"    forge-cp-ui-next-attention)
    ("RET" "Open Magit / URL / toggle"            forge-cp-ui-ret)
    ("o" "Open item / board in browser"           forge-cp-ui-browse)]
   ["View & Sync"
    ("f" "Toggle Todo stories"                    forge-cp-ui-toggle-todo)
    ("g" "Refresh GitHub + git"                   forge-cp-ui-refresh)
    ("TAB" "Toggle section fold"                  magit-section-toggle)
    ("S-TAB" "Cycle all folds"                    magit-section-cycle-global)
    ("q" "Quit control plane"                     forge-cp-ui-quit)]])

;;;; Major Mode & Keymaps

(defvar forge-control-plane-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map magit-section-mode-map)
    (define-key map (kbd "TAB")       #'magit-section-toggle)
    (define-key map [tab]             #'magit-section-toggle)
    (define-key map [backtab]         #'magit-section-cycle-global)
    (define-key map (kbd "M-1")       #'magit-section-show-level-1-all)
    (define-key map (kbd "M-2")       #'magit-section-show-level-2-all)
    (define-key map (kbd "M-3")       #'magit-section-show-level-3-all)
    (define-key map (kbd "RET")       #'forge-cp-ui-ret)
    (define-key map [return]          #'forge-cp-ui-ret)
    (define-key map (kbd "m")         #'forge-cp-ui-open-magit)
    (define-key map (kbd "d")         #'forge-cp-ui-diff-branch)
    (define-key map (kbd "t")         #'forge-cp-ui-toggle-terminal)
    (define-key map (kbd "a")         #'forge-cp-ui-toggle-agent)
    (define-key map (kbd "l")         #'forge-cp-ui-view-ci-logs)
    (define-key map (kbd "!")         #'forge-cp-ui-next-attention)
    (define-key map (kbd "w")         #'forge-cp-ui-new-worktree)
    (define-key map (kbd "f")         #'forge-cp-ui-toggle-todo)
    (define-key map (kbd "o")         #'forge-cp-ui-browse)
    (define-key map (kbd "g")         #'forge-cp-ui-refresh)
    (define-key map (kbd "?")         #'forge-cp-dispatch)
    (define-key map (kbd "q")         #'forge-cp-ui-quit)
    map)
  "Keymap for `forge-control-plane-mode'.")

(defun forge-cp-ui--setup-evil-bindings ()
  "Configure Evil normal and motion state bindings for `forge-control-plane-mode'."
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'forge-control-plane-mode 'normal))
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(normal motion) forge-control-plane-mode-map
      (kbd "TAB")       #'magit-section-toggle
      [tab]             #'magit-section-toggle
      [backtab]         #'magit-section-cycle-global
      (kbd "M-1")       #'magit-section-show-level-1-all
      (kbd "M-2")       #'magit-section-show-level-2-all
      (kbd "M-3")       #'magit-section-show-level-3-all
      (kbd "za")        #'magit-section-toggle
      (kbd "zc")        #'magit-section-hide
      (kbd "zo")        #'magit-section-show
      (kbd "RET")       #'forge-cp-ui-ret
      [return]          #'forge-cp-ui-ret
      (kbd "m")         #'forge-cp-ui-open-magit
      (kbd "d")         #'forge-cp-ui-diff-branch
      (kbd "t")         #'forge-cp-ui-toggle-terminal
      (kbd "a")         #'forge-cp-ui-toggle-agent
      (kbd "l")         #'forge-cp-ui-view-ci-logs
      (kbd "!")         #'forge-cp-ui-next-attention
      (kbd "w")         #'forge-cp-ui-new-worktree
      (kbd "f")         #'forge-cp-ui-toggle-todo
      (kbd "o")         #'forge-cp-ui-browse
      (kbd "gr")        #'forge-cp-ui-refresh
      (kbd "?")         #'forge-cp-dispatch
      (kbd "q")         #'forge-cp-ui-quit)))

(with-eval-after-load 'evil
  (forge-cp-ui--setup-evil-bindings))

(define-derived-mode forge-control-plane-mode magit-section-mode "Forge-CP"
  "Major mode for the Doom Emacs Git Control Plane (`*forge-control-plane*')."
  :group 'forge-cp
  (setq-local truncate-lines t)
  (setq-local buffer-read-only t)
  (setq-local magit-section-cache-visibility t)
  ;; Clean mission-control chrome.
  (when (bound-and-true-p display-line-numbers-mode)
    (display-line-numbers-mode -1))
  (setq-local display-line-numbers nil)
  (when (and (bound-and-true-p vi-tilde-fringe-mode)
             (fboundp 'vi-tilde-fringe-mode))
    (vi-tilde-fringe-mode -1))
  (when (and (fboundp 'centaur-tabs-mode-on-p)
             (fboundp 'centaur-tabs-local-mode)
             (centaur-tabs-mode-on-p))
    (centaur-tabs-local-mode 1))
  (when (and (bound-and-true-p minimap-mode)
             (fboundp 'minimap-mode))
    (minimap-mode -1)))

(provide 'forge-cp-ui)
;;; forge-cp-ui.el ends here
