;;; forge-cp.el --- Doom Emacs Git Control Plane entry point -*- lexical-binding: t; -*-

;; Author: Roman
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (magit-section "4.0") (transient "0.7"))
;; Keywords: git, tools, vc

;;; Commentary:
;; Top-level entry point and three-trigger non-blocking sync orchestrator for
;; the Doom Emacs Git Control Plane (`*forge-control-plane*').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'forge-cp-core)
(require 'forge-cp-git)
(require 'forge-cp-github)
(require 'forge-cp-ui)
(require 'forge-cp-inspect)
(require 'forge-cp-agy)

;;;; External Declarations

(defvar doom-real-buffer-modes)
(defvar persp-mode)
(declare-function persp-add-buffer "persp-mode" (buff-or-buffs &optional perspective switchorno))
(declare-function +workspace-switch "workspaces" (name &optional auto-create-p))
(declare-function +workspace/display "workspaces" ())

;;;; Orchestrator State

(defvar forge-cp--refresh-in-flight nil
  "Non-nil while an async GitHub + local git sync cycle is running.")

(defvar forge-cp--last-refresh-time 0.0
  "Float epoch seconds when the last refresh started.")

(defvar forge-cp--poll-timer nil
  "Periodic visibility-gated background poll timer.")

(defvar forge-cp--agy-poll-timer nil
  "Lightweight 3-second timer polling Antigravity Desktop hook state files.")

(defvar forge-cp--backfill-attempted (make-hash-table :test 'equal)
  "Set of off-board ticket IDs already queried for backfill.
Cleared on manual refresh so non-existent local branch issue numbers are
not re-queried on every background poll.")

(defvar forge-cp--cache
  (list :board-tickets nil
        :prs nil
        :issue-metadata nil
        :backfill-metadata nil
        :worktrees nil
        :project-title nil
        :project-url nil
        :notice nil
        :error nil
        :last-sync nil)
  "Cached raw data from the most recent GitHub + local git sync.")

;;;; Cache Assembly & Rendering

(defun forge-cp--merge-metadata-tickets (board-tickets extra-meta backfill-meta)
  "Combine BOARD-TICKETS with EXTRA-META and BACKFILL-META without duplicates.
Preserves BOARD-TICKETS entries as authoritative for board status while
enriching placeholder/off-board tickets with titles and URLs."
  (let ((seen (make-hash-table :test 'equal))
        (combined nil))
    (dolist (tkt board-tickets)
      (when-let* ((id (forge-cp-ticket-id tkt)))
        (puthash id t seen)
        (push tkt combined)))
    (dolist (tkt (append extra-meta backfill-meta))
      (when-let* ((id (forge-cp-ticket-id tkt)))
        (unless (gethash id seen)
          (puthash id t seen)
          (push tkt combined))))
    (nreverse combined)))

(defun forge-cp--collect-placeholder-issue-ids (tickets)
  "Return list of off-board ticket IDs in TICKETS lacking a real title.
Skips IDs already recorded in `forge-cp--backfill-attempted'."
  (let ((ids nil))
    (dolist (tkt tickets)
      (let ((id (forge-cp-ticket-id tkt))
            (short-id (forge-cp-ticket-short-id tkt))
            (title (forge-cp-ticket-title tkt))
            (repo (forge-cp-ticket-repo tkt)))
        (when (and id
                   (not (equal id "UNLINKED"))
                   (not (gethash id forge-cp--backfill-attempted))
                   repo
                   (string-match-p "/" repo)
                   (or (null title)
                       (string-empty-p title)
                       (equal title short-id)))
          (push id ids))))
    (nreverse ids)))

(defun forge-cp--build-and-render (&optional syncing-p)
  "Rebuild tickets from `forge-cp--cache' and render `*forge-control-plane*'."
  (when-let* ((buf (get-buffer forge-cp-buffer-name)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let* ((extra-meta (forge-cp--merge-metadata-tickets
                            (plist-get forge-cp--cache :backfill-metadata)
                            (plist-get forge-cp--cache :issue-metadata)
                            nil))
               (tickets (forge-cp-build-tickets
                         (plist-get forge-cp--cache :board-tickets)
                         (plist-get forge-cp--cache :prs)
                         (plist-get forge-cp--cache :worktrees)
                         forge-cp-ui--include-todo
                         extra-meta))
               (meta (list :project-title (plist-get forge-cp--cache :project-title)
                           :project-url (plist-get forge-cp--cache :project-url)
                           :last-sync (plist-get forge-cp--cache :last-sync)
                           :syncing syncing-p
                           :notice (plist-get forge-cp--cache :notice)
                           :error (plist-get forge-cp--cache :error))))
          (forge-cp-ui-render tickets meta (plist-get forge-cp--cache :worktrees))
          tickets)))))

(defun forge-cp--rebuild-from-cache (_include-todo-p)
  "Rebuild and re-render `*forge-control-plane*' using cached raw data."
  (forge-cp--build-and-render forge-cp--refresh-in-flight))

(defun forge-cp--optimistically-add-worktree (wt)
  "Add newly created worktree WT to cache and re-render immediately."
  (let ((existing (plist-get forge-cp--cache :worktrees)))
    (setq forge-cp--cache
          (plist-put forge-cp--cache :worktrees (cons wt existing))))
  (forge-cp--build-and-render forge-cp--refresh-in-flight))

;;;; Async Refresh Orchestration

(defun forge-cp--update-cache-from-sync (prev-cache gh-res git-wts sync-time)
  "Merge sync results GH-RES and GIT-WTS into PREV-CACHE at SYNC-TIME.
When GH-RES contains `:error', preserves cached GitHub board tickets, PRs,
issue metadata, project metadata, and last successful sync timestamp while
still updating local `:worktrees' and surfacing `:error'."
  (let ((gh-err (plist-get gh-res :error)))
    (if gh-err
        (list :board-tickets (plist-get prev-cache :board-tickets)
              :prs (plist-get prev-cache :prs)
              :issue-metadata (plist-get prev-cache :issue-metadata)
              :backfill-metadata (plist-get prev-cache :backfill-metadata)
              :worktrees git-wts
              :project-title (plist-get prev-cache :project-title)
              :project-url (plist-get prev-cache :project-url)
              :notice (or (plist-get gh-res :notice)
                          (plist-get prev-cache :notice))
              :error gh-err
              :last-sync (or (plist-get prev-cache :last-sync) sync-time))
      (list :board-tickets (plist-get gh-res :board-tickets)
            :prs (plist-get gh-res :prs)
            :issue-metadata (plist-get gh-res :issue-metadata)
            :backfill-metadata (plist-get prev-cache :backfill-metadata)
            :worktrees git-wts
            :project-title (plist-get gh-res :project-title)
            :project-url (plist-get gh-res :project-url)
            :notice (plist-get gh-res :notice)
            :error nil
            :last-sync sync-time))))

;;;###autoload
(defun forge-cp-refresh (&optional force)
  "Trigger a non-blocking GitHub + local git sync for `*forge-control-plane*'.
When FORCE is nil, respects `forge-cp-focus-debounce-seconds' (and backs off
to `forge-cp-poll-interval' while rate-limited).
Never starts overlapping refresh cycles."
  (interactive (list t))
  (let* ((now (float-time))
         (rate-limited-p (let ((err (plist-get forge-cp--cache :error)))
                           (and (stringp err)
                                (let ((case-fold-search t))
                                  (string-match-p "rate limit" err)))))
         (min-debounce (if rate-limited-p
                           (max 60 (or forge-cp-poll-interval 60))
                         (or forge-cp-focus-debounce-seconds 10))))
    (when (and (not forge-cp--refresh-in-flight)
               (or force
                   (>= (- now forge-cp--last-refresh-time) min-debounce)))
      (when force
        (clrhash forge-cp--backfill-attempted)
        (forge-cp-ui-clear-detail-cache)
        (forge-cp-inspect-clear-cache))
      (setq forge-cp--refresh-in-flight t
            forge-cp--last-refresh-time now)
      (forge-cp--build-and-render t)
      (let ((gh-done nil)
            (git-done nil)
            (gh-res nil)
            (git-wts nil))
        (cl-labels
            ((finish-sync ()
               (setq forge-cp--cache
                     (forge-cp--update-cache-from-sync
                      forge-cp--cache
                      gh-res
                      git-wts
                      (format-time-string "%H:%M:%S")))
               (let* ((tickets (forge-cp--build-and-render nil))
                      (missing-ids (and (null (plist-get gh-res :error))
                                        (forge-cp--collect-placeholder-issue-ids tickets))))
                 (if (null missing-ids)
                     (setq forge-cp--refresh-in-flight nil)
                   (dolist (id missing-ids)
                     (puthash id t forge-cp--backfill-attempted))
                   (forge-cp-github-backfill-issues-async
                    missing-ids
                    (lambda (backfilled)
                      (when backfilled
                        (let ((existing (plist-get forge-cp--cache :backfill-metadata)))
                          (setq forge-cp--cache
                                (plist-put forge-cp--cache
                                           :backfill-metadata
                                           (forge-cp--merge-metadata-tickets
                                            backfilled existing nil)))))
                      (setq forge-cp--refresh-in-flight nil)
                      (forge-cp--build-and-render nil)))))))
          ;; Run GitHub GraphQL and local git scan concurrently.
          (forge-cp-github-fetch-async
           (lambda (res)
             (setq gh-res res
                   gh-done t)
             (when (and gh-done git-done)
               (finish-sync))))
          (forge-cp-git-scan-async
           (lambda (wts)
             (setq git-wts wts
                   git-done t)
             (when (and gh-done git-done)
               (finish-sync)))))))))

;;;; Three-Trigger Sync Wiring (Focus, Visibility Timer, Manual)

(defun forge-cp--buffer-visible-p ()
  "Return non-nil if `*forge-control-plane*' is visible in any live window."
  (when-let* ((buf (get-buffer forge-cp-buffer-name)))
    (and (buffer-live-p buf)
         (get-buffer-window buf t)
         t)))

(defun forge-cp--on-window-selection-change (&optional _frame)
  "Debounced refresh when `*forge-control-plane*' window becomes selected."
  (when (eq (current-buffer) (get-buffer forge-cp-buffer-name))
    (forge-cp-refresh nil)))

(defun forge-cp--on-focus-change ()
  "Debounced refresh when an Emacs frame gains focus while buffer is visible."
  (when (and (frame-focus-state)
             (forge-cp--buffer-visible-p))
    (forge-cp-refresh nil)))

(defun forge-cp--on-poll-timer ()
  "Periodic background sync while `*forge-control-plane*' is visible."
  (when (forge-cp--buffer-visible-p)
    (forge-cp-refresh nil)))

(defun forge-cp--on-agy-poll-timer ()
  "Poll Antigravity Desktop hook state files while buffer is visible."
  (when (forge-cp--buffer-visible-p)
    (forge-cp-ui-poll-antigravity-states)))

(defun forge-cp--ensure-triggers ()
  "Install focus hooks and periodic visibility-gated poll timers."
  (add-hook 'window-selection-change-functions #'forge-cp--on-window-selection-change)
  (add-hook 'window-selection-change-functions #'forge-cp-ui-clear-waiting-on-focus)
  (add-function :after after-focus-change-function #'forge-cp--on-focus-change)
  (unless (and (timerp forge-cp--poll-timer)
               (memq forge-cp--poll-timer timer-list))
    (let ((interval (max 10 (or forge-cp-poll-interval 60))))
      (setq forge-cp--poll-timer
            (run-with-timer interval interval #'forge-cp--on-poll-timer))))
  (unless (and (timerp forge-cp--agy-poll-timer)
               (memq forge-cp--agy-poll-timer timer-list))
    (setq forge-cp--agy-poll-timer
          (run-with-timer 3 3 #'forge-cp--on-agy-poll-timer))))

(defun forge-cp--teardown-triggers ()
  "Clean up hooks and timers when `*forge-control-plane*' is killed."
  (remove-hook 'window-selection-change-functions #'forge-cp--on-window-selection-change)
  (remove-hook 'window-selection-change-functions #'forge-cp-ui-clear-waiting-on-focus)
  (remove-function after-focus-change-function #'forge-cp--on-focus-change)
  (when (timerp forge-cp--poll-timer)
    (cancel-timer forge-cp--poll-timer)
    (setq forge-cp--poll-timer nil))
  (when (timerp forge-cp--agy-poll-timer)
    (cancel-timer forge-cp--agy-poll-timer)
    (setq forge-cp--agy-poll-timer nil)))

;;;; Entry Point

(setq forge-cp-ui-refresh-fn #'forge-cp-refresh
      forge-cp-ui-rebuild-fn #'forge-cp--rebuild-from-cache
      forge-cp-ui-add-worktree-fn #'forge-cp--optimistically-add-worktree)

;;;###autoload
(defun forge-cp-reload ()
  "Reload all `forge-cp' modules from source and re-render live buffers."
  (interactive)
  (let ((load-prefer-newer t)
        (modules '("forge-cp-core"
                   "forge-cp-git"
                   "forge-cp-github"
                   "forge-cp-ui"
                   "forge-cp-inspect"
                   "forge-cp-agy"
                   "forge-cp")))
    (dolist (mod modules)
      (load mod nil t))
    (when-let* ((buf (get-buffer forge-cp-buffer-name)))
      (when (buffer-live-p buf)
        (forge-cp--build-and-render forge-cp--refresh-in-flight)))
    (when-let* ((insp-buf (get-buffer forge-cp-inspect-buffer-name)))
      (when (buffer-live-p insp-buf)
        (forge-cp-inspect--render-buffer insp-buf)))
    (message "forge-cp: reloaded %d modules" (length modules))))

(defun forge-cp--ensure-workspace ()
  "Switch to or create the dedicated `forge-cp-workspace-name' workspace.
Returns non-nil if Doom workspaces (`persp-mode') are active and a switch
was performed."
  (when (and (stringp forge-cp-workspace-name)
             (not (string-empty-p forge-cp-workspace-name))
             (bound-and-true-p persp-mode)
             (fboundp '+workspace-switch))
    (+workspace-switch forge-cp-workspace-name t)
    t))

;;;###autoload
(defun forge-control-plane ()
  "Open or switch to the Doom Emacs Git Control Plane (`*forge-control-plane*')."
  (interactive)
  (let ((used-workspace (forge-cp--ensure-workspace)))
    (when (boundp 'doom-real-buffer-modes)
      (add-to-list 'doom-real-buffer-modes 'forge-control-plane-mode)
      (add-to-list 'doom-real-buffer-modes 'forge-cp-inspect-mode))
    (let* ((existing (get-buffer forge-cp-buffer-name))
           (buf (or existing (get-buffer-create forge-cp-buffer-name))))
      (with-current-buffer buf
        (unless (derived-mode-p 'forge-control-plane-mode)
          (forge-control-plane-mode))
        (when forge-cp-inspect-follow-mode-enabled
          (add-hook 'post-command-hook #'forge-cp-inspect--maybe-follow-cursor nil t))
        (add-hook 'kill-buffer-hook #'forge-cp--teardown-triggers nil t))
      (when (fboundp 'persp-add-buffer)
        (ignore-errors (persp-add-buffer buf)))
      ;; Display full width unless already visible in a window.
      (if-let* ((win (get-buffer-window buf)))
          (select-window win)
        (switch-to-buffer buf)
        (set-window-parameter (selected-window) 'forge-cp-right-pane nil)
        (set-window-parameter (selected-window) 'magit-dedicated nil)
        (delete-other-windows))
      (when (and used-workspace (fboundp '+workspace/display))
        (+workspace/display))
      (forge-cp--ensure-triggers)
      (setq forge-cp-ui--agy-states (forge-cp-ui-read-antigravity-states))
      (forge-cp--build-and-render forge-cp--refresh-in-flight)
      (forge-cp-refresh nil)
      buf)))

(provide 'forge-cp)
;;; forge-cp.el ends here
