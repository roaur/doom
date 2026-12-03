;;; forge-cp-inspect.el --- Right-pane Story/PR inspector & review actions -*- lexical-binding: t; -*-

;; Author: Roman
;; Keywords: git, tools, vc

;;; Commentary:
;; Context-aware in-Emacs Inspector (`*forge-cp-inspect*') for Stories and Pull
;; Requests / local branches, featuring Markdown rendering, task checklist
;; progress, unresolved review threads with diff hunks, `file:line' navigation,
;; optional follow-cursor preview mode, and Magit-style comment/review compose.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'magit-section)
(require 'subr-x)
(require 'forge-cp-core)
(require 'forge-cp-git)
(require 'forge-cp-github)
(require 'forge-cp-ui)

;;;; External Declarations

(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function evil-normal-state "evil-states" (&optional arg))
(declare-function markdown-mode "markdown-mode" ())
(declare-function vi-tilde-fringe-mode "vi-tilde-fringe" (&optional arg))

;;;; Constants & State

(defconst forge-cp-inspect-buffer-name "*forge-cp-inspect*"
  "Name of the Right-Pane Inspector buffer.")

(defconst forge-cp-compose-buffer-name "*forge-cp-compose*"
  "Name of the Magit-style Markdown comment/review compose buffer.")

(defvar forge-cp-inspect--cache (make-hash-table :test 'equal)
  "Tier-2 cache mapping target state keys to fetched Story/PR detail plists.")

(defvar forge-cp-inspect--in-flight (make-hash-table :test 'equal)
  "Set of target identities currently fetching Inspector details.")

(defvar forge-cp-inspect-follow-mode-enabled nil
  "Non-nil when moving cursor in `*forge-control-plane*' updates an open Inspector.")

(defvar forge-cp-inspect--follow-timer nil
  "Debounced timer for follow-cursor Inspector updates.")

(defvar forge-cp-inspect--last-follow-ident nil
  "Last section identity rendered by follow-cursor mode.")

(defvar-local forge-cp-inspect--target-kind nil
  "Current target kind in `*forge-cp-inspect*': `'ticket' or `'cr'.")

(defvar-local forge-cp-inspect--target nil
  "Current `forge-cp-ticket' or `forge-cp-cr' displayed in `*forge-cp-inspect*'.")

(defvar-local forge-cp-inspect--parent-ticket nil
  "Enclosing `forge-cp-ticket' when inspecting a `forge-cp-cr'.")

;; Testable async overrides
(defvar forge-cp-inspect-fetch-pr-fn nil
  "Optional override `(fn repo number include-files-p callback)' for tests.")

(defvar forge-cp-inspect-fetch-issue-fn nil
  "Optional override `(fn repo number callback)' for tests.")

(defvar forge-cp-inspect-reply-fn nil
  "Optional override `(fn thread-id body callback)' for tests.")

(defvar forge-cp-inspect-resolve-fn nil
  "Optional override `(fn thread-id resolve-p callback)' for tests.")

(defvar forge-cp-inspect-comment-fn nil
  "Optional override `(fn kind repo number body callback)' for tests.")

(defvar forge-cp-inspect-review-fn nil
  "Optional override `(fn repo number event body callback)' for tests.")

;;;; Magit Section Classes

(defclass forge-cp-inspect-root-section (magit-section) ())
(defclass forge-cp-inspect-story-section (magit-section) ())
(defclass forge-cp-inspect-body-section (magit-section) ())
(defclass forge-cp-inspect-prs-section (magit-section) ())
(defclass forge-cp-inspect-threads-group-section (magit-section) ())
(defclass forge-cp-inspect-thread-section (magit-section) ())
(defclass forge-cp-inspect-comments-group-section (magit-section) ())
(defclass forge-cp-inspect-comment-section (magit-section) ())

(cl-defmethod magit-section-ident-value ((section forge-cp-inspect-story-section))
  "Return stable identity for a linked Story SECTION."
  (forge-cp-ticket-id (oref section value)))

(cl-defmethod magit-section-ident-value ((section forge-cp-inspect-thread-section))
  "Return stable identity for a review thread SECTION."
  (let ((th (oref section value)))
    (or (forge-cp-review-thread-id th)
        (format "%s:%s"
                (or (forge-cp-review-thread-path th) "")
                (or (forge-cp-review-thread-line th) 0)))))

(cl-defmethod magit-section-ident-value ((section forge-cp-inspect-comment-section))
  "Return stable identity for a comment SECTION."
  (let ((cm (oref section value)))
    (or (forge-cp-comment-id cm)
        (format "%s:%s"
                (or (forge-cp-comment-author cm) "")
                (or (forge-cp-comment-created-at cm) "")))))

;;;; Cache Helpers

(defun forge-cp-inspect-clear-cache ()
  "Clear cached Story and PR inspector payloads."
  (clrhash forge-cp-inspect--cache)
  (clrhash forge-cp-inspect--in-flight))

(defun forge-cp-inspect--ticket-cache-key (ticket)
  "Compute state-sensitive cache key for `forge-cp-ticket' TICKET."
  (format "issue|%s|%s|%d/%d"
          (or (forge-cp-ticket-id ticket) "")
          (or (forge-cp-ticket-board-status ticket) "")
          (or (forge-cp-ticket-checklist-done ticket) 0)
          (or (forge-cp-ticket-checklist-total ticket) 0)))

(defun forge-cp-inspect--cr-cache-key (cr)
  "Compute state-sensitive cache key for `forge-cp-cr' CR."
  (concat "pr|" (forge-cp-ui--cr-cache-key cr)))

(defun forge-cp-inspect--invalidate-current ()
  "Invalidate cached Inspector data for the currently displayed target."
  (when (buffer-live-p (get-buffer forge-cp-inspect-buffer-name))
    (with-current-buffer forge-cp-inspect-buffer-name
      (pcase forge-cp-inspect--target-kind
        ('ticket
         (when forge-cp-inspect--target
           (remhash (forge-cp-inspect--ticket-cache-key forge-cp-inspect--target)
                    forge-cp-inspect--cache)))
        ('cr
         (when forge-cp-inspect--target
           (remhash (forge-cp-inspect--cr-cache-key forge-cp-inspect--target)
                    forge-cp-inspect--cache)
           (remhash (forge-cp-ui--cr-cache-key forge-cp-inspect--target)
                    forge-cp-ui--detail-cache)))))))

;;;; Markdown & Diff Hunk Formatting

(defun forge-cp-inspect--format-inline-md (line)
  "Apply lightweight inline faces (`code', `@user') to a single Markdown LINE."
  (let ((out (copy-sequence line))
        (pos 0))
    (while (string-match "`\\([^`\n]+\\)`" out pos)
      (let ((m-start (match-beginning 0))
            (m-end (match-end 0)))
        (add-text-properties m-start m-end
                             '(font-lock-face font-lock-constant-face)
                             out)
        (setq pos m-end)))
    (setq pos 0)
    (while (string-match "\\(?:\\`\\|[[:space:](]\\)\\(@[A-Za-z0-9_.-]+\\)" out pos)
      (let ((u-start (match-beginning 1))
            (u-end (match-end 1)))
        (add-text-properties u-start u-end
                             '(font-lock-face forge-cp-branch)
                             out)
        (setq pos u-end)))
    out))

(defun forge-cp-inspect--insert-markdown (text &optional indent)
  "Insert Markdown TEXT with clean indentation and faces."
  (let ((pad (or indent "  "))
        (body (string-trim-right (or text "")))
        (in-fence nil))
    (if (string-empty-p body)
        (insert pad (propertize "(no description provided)\n"
                                'font-lock-face 'forge-cp-header-meta))
      (dolist (raw (split-string body "\n"))
        (let ((line (string-trim-right raw "\r")))
          (cond
           ((string-match-p "\\`[[:space:]]*\\(?:```\\|~~~\\)" line)
            (setq in-fence (not in-fence))
            (insert pad (propertize line 'font-lock-face 'forge-cp-header-meta) "\n"))
           (in-fence
            (insert pad "  " (propertize line 'font-lock-face 'font-lock-constant-face) "\n"))
           ((string-match "\\`\\(#+\\)[[:space:]]+\\(.+\\)\\'" line)
            (insert pad
                    (propertize (match-string 2 line) 'font-lock-face 'forge-cp-ticket-id)
                    "\n"))
           ((string-match "\\`\\([[:space:]]*\\)[-*+][[:space:]]+\\[\\([ xX]\\)\\][[:space:]]*\\(.*\\)\\'"
                          line)
            (let* ((sub-pad (match-string 1 line))
                   (checked (not (string= (match-string 2 line) " ")))
                   (rest (forge-cp-inspect--format-inline-md (match-string 3 line)))
                   (box (if checked
                            (propertize "☑" 'font-lock-face 'forge-cp-ci-pass)
                          (propertize "☐" 'font-lock-face 'forge-cp-header-meta))))
              (insert pad sub-pad box " "
                      (if checked
                          (propertize rest 'font-lock-face 'forge-cp-header-meta)
                        rest)
                      "\n")))
           ((string-match "\\`>[[:space:]]?\\(.*\\)\\'" line)
            (insert pad
                    (propertize (concat "│ " (match-string 1 line))
                                'font-lock-face 'forge-cp-header-meta)
                    "\n"))
           (t
            (insert pad (forge-cp-inspect--format-inline-md line) "\n"))))))))

(defun forge-cp-inspect--insert-diff-hunk (hunk &optional indent max-lines)
  "Insert syntax-colored unified diff HUNK (last MAX-LINES lines)."
  (when (and (stringp hunk) (not (string-empty-p (string-trim hunk))))
    (let* ((pad (or indent "      "))
           (limit (or max-lines 10))
           (lines (split-string (string-trim-right hunk) "\n"))
           (header-line (when (and lines (string-prefix-p "@@" (car lines)))
                          (car lines)))
           (body-lines (if header-line (cdr lines) lines))
           (tail (if (> (length body-lines) limit)
                     (last body-lines limit)
                   body-lines)))
      (when header-line
        (insert pad (propertize header-line 'font-lock-face 'forge-cp-header-meta) "\n"))
      (when (> (length body-lines) limit)
        (insert pad (propertize "…\n" 'font-lock-face 'forge-cp-header-meta)))
      (dolist (raw tail)
        (let* ((l (string-trim-right raw "\r"))
               (face (cond
                      ((string-prefix-p "+" l) 'forge-cp-ci-pass)
                      ((string-prefix-p "-" l) 'forge-cp-ci-fail)
                      (t 'forge-cp-header-meta))))
          (insert pad (propertize l 'font-lock-face face) "\n"))))))

(defun forge-cp-inspect--format-checklist-bar (done total &optional width)
  "Render `[███░░] ☑ DONE/TOTAL' progress bar."
  (let* ((w (max 3 (or width 6)))
         (filled (if (> total 0)
                     (round (* (float w) (/ (float done) (float total))))
                   0))
         (empty (max 0 (- w filled))))
    (concat (propertize "[" 'font-lock-face 'forge-cp-header-meta)
            (propertize (make-string filled ?█) 'font-lock-face 'forge-cp-ci-pass)
            (propertize (make-string empty ?░) 'font-lock-face 'forge-cp-header-meta)
            (propertize "]" 'font-lock-face 'forge-cp-header-meta)
            " "
            (propertize (format "☑ %d/%d tasks" done total)
                        'font-lock-face
                        (if (= done total) 'forge-cp-ci-pass 'forge-cp-ticket-status-active)))))

;;;; Rendering Story & PR Inspector Views

(defun forge-cp-inspect--insert-comment (cm &optional indent)
  "Insert a `forge-cp-inspect-comment-section' for `forge-cp-comment' CM."
  (let* ((pad (or indent "    "))
         (author (or (forge-cp-comment-author cm) "user"))
         (age (or (forge-cp-format-relative-age (forge-cp-comment-created-at cm)) "")))
    (magit-insert-section (forge-cp-inspect-comment-section cm nil)
      (magit-insert-heading
        (concat pad
                (propertize (concat "@" author) 'font-lock-face 'forge-cp-branch)
                (if (string-empty-p age)
                    ""
                  (concat " · " (propertize age 'font-lock-face 'forge-cp-header-meta)))))
      (forge-cp-inspect--insert-markdown (forge-cp-comment-body cm) (concat pad "  "))
      (insert "\n"))))

(defun forge-cp-inspect--insert-thread (th &optional start-folded)
  "Insert a `forge-cp-inspect-thread-section' for `forge-cp-review-thread' TH."
  (let* ((path (or (forge-cp-review-thread-path th) "file"))
         (line (forge-cp-review-thread-line th))
         (resolved-p (forge-cp-review-thread-is-resolved th))
         (outdated-p (forge-cp-review-thread-is-outdated th))
         (comments (forge-cp-review-thread-comments th))
         (loc (if line (format "%s:%d" path line) path))
         (icon (if resolved-p
                   (propertize "✓" 'font-lock-face 'forge-cp-ci-pass)
                 (propertize "💬" 'font-lock-face 'forge-cp-ci-running))))
    (magit-insert-section (forge-cp-inspect-thread-section th start-folded)
      (magit-insert-heading
        (concat "    " icon " "
                (propertize loc 'font-lock-face 'bold)
                (if outdated-p
                    (concat " " (propertize "[outdated]" 'font-lock-face 'forge-cp-header-meta))
                  "")
                (propertize (format " (%d)" (length comments))
                            'font-lock-face 'forge-cp-header-meta)))
      (forge-cp-inspect--insert-diff-hunk (forge-cp-review-thread-diff-hunk th) "      " 8)
      (dolist (cm comments)
        (forge-cp-inspect--insert-comment cm "      ")))))

(defun forge-cp-inspect--render-ticket (ticket details loading-p)
  "Render Story/Issue TICKET with optional DETAILS plist into current buffer."
  (let* ((status (or (forge-cp-ticket-board-status ticket) "Active"))
         (id (or (forge-cp-ticket-id ticket) "UNLINKED"))
         (title (or (plist-get details :title) (forge-cp-ticket-title ticket) ""))
         (body (or (plist-get details :body) (forge-cp-ticket-body ticket) ""))
         (labels (or (plist-get details :labels) (forge-cp-ticket-labels ticket)))
         (assignees (plist-get details :assignees))
         (comments (plist-get details :comments))
         (chk (forge-cp-parse-markdown-checklist body))
         (chk-done (car chk))
         (chk-total (cdr chk))
         (crs (forge-cp-ticket-crs ticket))
         (follow-str (if forge-cp-inspect-follow-mode-enabled "Follow: ON" "Follow: OFF")))
    (insert " "
            (propertize (format "[%s]" status) 'font-lock-face 'forge-cp-ticket-status-active)
            " "
            (propertize id 'font-lock-face 'forge-cp-header-title)
            "  "
            (propertize follow-str 'font-lock-face
                        (if forge-cp-inspect-follow-mode-enabled
                            'forge-cp-ci-pass
                          'forge-cp-header-meta))
            "\n "
            (propertize title 'font-lock-face 'bold)
            "\n")
    (when (or labels assignees)
      (insert " "
              (if labels
                  (propertize (format "Labels: %s  " (string-join labels ", "))
                              'font-lock-face 'forge-cp-header-meta)
                "")
              (if assignees
                  (propertize (format "Assignees: %s"
                                      (mapconcat (lambda (a) (concat "@" a)) assignees ", "))
                              'font-lock-face 'forge-cp-header-meta)
                "")
              "\n"))
    (when (> chk-total 0)
      (insert " " (forge-cp-inspect--format-checklist-bar chk-done chk-total 8) "\n"))
    (insert (propertize " Keys: [A] agy  [c] comment  [o] browse  [I] follow  [g] reload  [q] close\n\n"
                        'font-lock-face 'forge-cp-header-meta))
    (when-let* ((err (and details (not (plist-get details :ok)) (plist-get details :error))))
      (insert " " (propertize (format "ERROR: %s\n\n" err) 'font-lock-face 'forge-cp-error)))
    (magit-insert-section (forge-cp-inspect-body-section "description" nil)
      (magit-insert-heading (propertize " Description" 'font-lock-face 'forge-cp-ticket-id))
      (forge-cp-inspect--insert-markdown body "   ")
      (insert "\n"))
    (when crs
      (magit-insert-section (forge-cp-inspect-prs-section "prs" nil)
        (magit-insert-heading
          (propertize (format " Linked PRs & Branches (%d)" (length crs))
                      'font-lock-face 'forge-cp-ticket-id))
        (dolist (cr crs)
          (let ((repo-s (file-name-nondirectory (or (forge-cp-cr-repo cr) "")))
                (num (forge-cp-cr-number cr)))
            (insert "   "
                    (forge-cp-ui--format-cr-status (forge-cp-cr-status cr))
                    "  "
                    (forge-cp-ui--format-ci (forge-cp-cr-ci-status cr))
                    "  "
                    (propertize (if num (format "%s#%d" repo-s num) (format "%s:local" repo-s))
                                'font-lock-face 'bold)
                    "  "
                    (or (forge-cp-cr-title cr) "")
                    "\n")))
        (insert "\n")))
    (cond
     (loading-p
      (insert (propertize " Loading comments from GitHub…\n"
                          'font-lock-face 'forge-cp-ci-running)))
     (details
      (magit-insert-section (forge-cp-inspect-comments-group-section "comments" nil)
        (magit-insert-heading
          (propertize (format " Comments (%d)" (length comments))
                      'font-lock-face 'forge-cp-ticket-id))
        (if comments
            (dolist (cm comments)
              (forge-cp-inspect--insert-comment cm "   "))
          (insert (propertize "   (no comments yet — press `c' to add one)\n"
                              'font-lock-face 'forge-cp-header-meta))))))))

(defun forge-cp-inspect--render-cr (cr parent-ticket details loading-p)
  "Render PR/branch CR with optional PARENT-TICKET and DETAILS plist."
  (let* ((repo (or (forge-cp-cr-repo cr) ""))
         (num (forge-cp-cr-number cr))
         (ref (if num (format "%s#%d" repo num) (format "%s (local branch)" repo)))
         (title (or (plist-get details :title) (forge-cp-cr-title cr) ""))
         (body (or (plist-get details :body) (forge-cp-cr-body cr) ""))
         (head-br (or (plist-get details :head-branch) (forge-cp-cr-branch cr) ""))
         (base-br (or (plist-get details :base-branch) (forge-cp-cr-base-branch cr)))
         (labels (plist-get details :labels))
         (reviewers (plist-get details :reviewers))
         (threads (plist-get details :threads))
         (unresolved-threads (cl-remove-if #'forge-cp-review-thread-is-resolved threads))
         (resolved-threads (cl-remove-if-not #'forge-cp-review-thread-is-resolved threads))
         (comments (plist-get details :comments))
         (diff-str (forge-cp-ui--format-diffstat cr))
         (age-str (forge-cp-ui--format-freshness cr))
         (follow-str (if forge-cp-inspect-follow-mode-enabled "Follow: ON" "Follow: OFF")))
    (insert " "
            (forge-cp-ui--format-cr-status (forge-cp-cr-status cr))
            "  "
            (forge-cp-ui--format-ci (forge-cp-cr-ci-status cr))
            "  "
            (propertize ref 'font-lock-face 'forge-cp-header-title)
            (if (string-empty-p age-str) "" (concat "  " age-str))
            "  "
            (propertize follow-str 'font-lock-face
                        (if forge-cp-inspect-follow-mode-enabled
                            'forge-cp-ci-pass
                          'forge-cp-header-meta))
            "\n "
            (propertize title 'font-lock-face 'bold)
            "\n "
            (propertize head-br 'font-lock-face 'forge-cp-branch)
            (if base-br
                (concat (propertize " → " 'font-lock-face 'forge-cp-header-meta)
                        (propertize base-br 'font-lock-face 'forge-cp-branch))
              "")
            (if (string-empty-p diff-str) "" (concat "   " diff-str))
            "\n")
    (when (or labels reviewers)
      (insert " "
              (if reviewers
                  (propertize (format "Reviewers: %s  " (string-join reviewers ", "))
                              'font-lock-face 'forge-cp-header-meta)
                "")
              (if labels
                  (propertize (format "Labels: %s" (string-join labels ", "))
                              'font-lock-face 'forge-cp-header-meta)
                "")
              "\n"))
    (insert (propertize
             " Keys: [RET] open file:line  [A] agy  [r] reply  [x] resolve  [c] comment  [R] review  [o] browse  [I] follow  [g] reload  [q] close\n\n"
             'font-lock-face 'forge-cp-header-meta))
    (when-let* ((err (and details (not (plist-get details :ok)) (plist-get details :error))))
      (insert " " (propertize (format "ERROR: %s\n\n" err) 'font-lock-face 'forge-cp-error)))
    ;; Linked Story summary & checklist
    (when (and parent-ticket
               (not (equal (forge-cp-ticket-id parent-ticket) "UNLINKED")))
      (let* ((s-body (or (forge-cp-ticket-body parent-ticket) ""))
             (s-chk (forge-cp-parse-markdown-checklist s-body)))
        (magit-insert-section (forge-cp-inspect-story-section parent-ticket t)
          (magit-insert-heading
            (concat " "
                    (propertize "Linked Story: " 'font-lock-face 'forge-cp-ticket-id)
                    (propertize (or (forge-cp-ticket-short-id parent-ticket) "")
                                'font-lock-face 'bold)
                    "  "
                    (or (forge-cp-ticket-title parent-ticket) "")
                    (if (> (cdr s-chk) 0)
                        (concat "  "
                                (propertize (format "☑ %d/%d" (car s-chk) (cdr s-chk))
                                            'font-lock-face 'forge-cp-header-meta))
                      "")))
          (forge-cp-inspect--insert-markdown s-body "   ")
          (insert "\n"))))
    ;; PR / Branch Description
    (magit-insert-section (forge-cp-inspect-body-section "pr-body" nil)
      (magit-insert-heading (propertize " Description" 'font-lock-face 'forge-cp-ticket-id))
      (if (eq (forge-cp-cr-status cr) 'not-opened)
          (insert "   "
                  (propertize "Local branch (no Pull Request opened on GitHub yet).\n\n"
                              'font-lock-face 'forge-cp-header-meta))
        (forge-cp-inspect--insert-markdown body "   ")
        (insert "\n")))
    ;; Review Threads & Comments for GitHub PRs
    (when num
      (cond
       (loading-p
        (insert (propertize " Loading review threads & comments from GitHub…\n"
                            'font-lock-face 'forge-cp-ci-running)))
       (details
        (magit-insert-section (forge-cp-inspect-threads-group-section "unresolved" nil)
          (magit-insert-heading
            (propertize (format " Unresolved Review Threads (%d)" (length unresolved-threads))
                        'font-lock-face
                        (if unresolved-threads 'forge-cp-ci-running 'forge-cp-ticket-id)))
          (if unresolved-threads
              (dolist (th unresolved-threads)
                (forge-cp-inspect--insert-thread th nil))
            (insert (propertize "    (no unresolved review threads)\n\n"
                                'font-lock-face 'forge-cp-header-meta))))
        (when resolved-threads
          (magit-insert-section (forge-cp-inspect-threads-group-section "resolved" t)
            (magit-insert-heading
              (propertize (format " Resolved Review Threads (%d)" (length resolved-threads))
                          'font-lock-face 'forge-cp-header-meta))
            (dolist (th resolved-threads)
              (forge-cp-inspect--insert-thread th nil))))
        (magit-insert-section (forge-cp-inspect-comments-group-section "pr-comments" nil)
          (magit-insert-heading
            (propertize (format " PR Comments (%d)" (length comments))
                        'font-lock-face 'forge-cp-ticket-id))
          (if comments
              (dolist (cm comments)
                (forge-cp-inspect--insert-comment cm "   "))
            (insert (propertize "   (no general PR comments — press `c' to add one)\n"
                                'font-lock-face 'forge-cp-header-meta)))))))))

(defun forge-cp-inspect--render-buffer (buf)
  "Re-render `*forge-cp-inspect*' BUF from its current target and cache."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((inhibit-read-only t)
             (saved-line (line-number-at-pos))
             (kind forge-cp-inspect--target-kind)
             (target forge-cp-inspect--target)
             (parent forge-cp-inspect--parent-ticket))
        (forge-cp-ui--snapshot-visibility)
        (setq-local magit-section-cache-visibility t)
        (erase-buffer)
        (magit-insert-section (forge-cp-inspect-root-section)
          (pcase kind
            ('cr
             (let* ((key (forge-cp-inspect--cr-cache-key target))
                    (details (gethash key forge-cp-inspect--cache))
                    (loading (gethash key forge-cp-inspect--in-flight)))
               (forge-cp-inspect--render-cr target parent details loading)))
            ('ticket
             (let* ((key (forge-cp-inspect--ticket-cache-key target))
                    (details (gethash key forge-cp-inspect--cache))
                    (loading (gethash key forge-cp-inspect--in-flight)))
               (forge-cp-inspect--render-ticket target details loading)))
            (_
             (insert (propertize " Select a Story or PR / branch to inspect.\n"
                                 'font-lock-face 'forge-cp-header-meta)))))
        (when magit-root-section
          (let ((magit-section-cache-visibility nil))
            (magit-section-show magit-root-section)))
        (goto-char (point-min))
        (forward-line (max 0 (1- saved-line)))
        (magit-section-update-highlight)))))

(defun forge-cp-inspect--ensure-loaded (buf &optional force)
  "Fetch Tier-2 GitHub Inspector details for BUF's target if needed."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (pcase forge-cp-inspect--target-kind
        ('cr
         (let* ((cr forge-cp-inspect--target)
                (repo (forge-cp-cr-repo cr))
                (num (forge-cp-cr-number cr))
                (key (forge-cp-inspect--cr-cache-key cr)))
           (when force (remhash key forge-cp-inspect--cache))
           (when (and repo (integerp num)
                      (null (gethash key forge-cp-inspect--cache))
                      (not (gethash key forge-cp-inspect--in-flight)))
             (puthash key t forge-cp-inspect--in-flight)
             (forge-cp-inspect--render-buffer buf)
             (let ((fetcher (or forge-cp-inspect-fetch-pr-fn
                                #'forge-cp-github-fetch-pr-details-async)))
               (funcall
                fetcher repo num nil
                (lambda (res)
                  (remhash key forge-cp-inspect--in-flight)
                  (puthash key res forge-cp-inspect--cache)
                  (forge-cp-inspect--render-buffer buf)))))))
        ('ticket
         (let* ((tkt forge-cp-inspect--target)
                (repo (forge-cp-ticket-repo tkt))
                (num (forge-cp-ticket-number tkt))
                (key (forge-cp-inspect--ticket-cache-key tkt)))
           (when force (remhash key forge-cp-inspect--cache))
           (when (and repo (integerp num)
                      (null (gethash key forge-cp-inspect--cache))
                      (not (gethash key forge-cp-inspect--in-flight)))
             (puthash key t forge-cp-inspect--in-flight)
             (forge-cp-inspect--render-buffer buf)
             (let ((fetcher (or forge-cp-inspect-fetch-issue-fn
                                #'forge-cp-github-fetch-issue-details-async)))
               (funcall
                fetcher repo num
                (lambda (res)
                  (remhash key forge-cp-inspect--in-flight)
                  (puthash key res forge-cp-inspect--cache)
                  (forge-cp-inspect--render-buffer buf)))))))))))

;;;; Opening & Follow-Cursor Mode

(defun forge-cp-inspect--show-target (kind target parent-ticket select-pane-p)
  "Display KIND (`'cr' or `'ticket') TARGET in `*forge-cp-inspect*'."
  (let ((buf (get-buffer-create forge-cp-inspect-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'forge-cp-inspect-mode)
        (forge-cp-inspect-mode))
      (setq forge-cp-inspect--target-kind kind
            forge-cp-inspect--target target
            forge-cp-inspect--parent-ticket parent-ticket))
    (forge-cp-inspect--render-buffer buf)
    (if select-pane-p
        (let ((win (forge-cp--display-in-right-pane buf)))
          (set-window-parameter win 'magit-dedicated t))
      (when-let* ((right-win (forge-cp-ui--find-right-pane)))
        (when (eq (window-buffer right-win) buf)
          (set-window-point right-win (point-min)))))
    (forge-cp-inspect--ensure-loaded buf nil)
    buf))

;;;###autoload
(defun forge-cp-inspect-at-point ()
  "Open `*forge-cp-inspect*' in the right split for the Story or CR at point."
  (interactive)
  (let ((cr (forge-cp-ui--cr-at-point))
        (tkt (forge-cp-ui--ticket-at-point)))
    (cond
     (cr
      (forge-cp-ui--ack-antigravity-for-cr cr)
      (forge-cp-inspect--show-target 'cr cr tkt t))
     (tkt
      (forge-cp-inspect--show-target 'ticket tkt nil t))
     (t
      (user-error "Move point to a Story or PR / branch row first")))))

(defun forge-cp-inspect--maybe-follow-cursor ()
  "Update `*forge-cp-inspect*' on cursor move ONLY if already open in right pane."
  (when (and forge-cp-inspect-follow-mode-enabled
             (eq (current-buffer) (get-buffer forge-cp-buffer-name)))
    (when-let* ((right-win (forge-cp-ui--find-right-pane))
                (insp-buf (get-buffer forge-cp-inspect-buffer-name)))
      ;; Guard: never clobber a ghostel terminal, coding agent, Magit, or CI log buffer!
      (when (eq (window-buffer right-win) insp-buf)
        (let* ((cr (forge-cp-ui--cr-at-point))
               (tkt (forge-cp-ui--ticket-at-point))
               (ident (cond
                       (cr (concat "cr:" (forge-cp-ui-cr-ident cr)))
                       (tkt (concat "tkt:" (or (forge-cp-ticket-id tkt) "")))
                       (t nil))))
          (when (and ident (not (equal ident forge-cp-inspect--last-follow-ident)))
            (setq forge-cp-inspect--last-follow-ident ident)
            (when (timerp forge-cp-inspect--follow-timer)
              (cancel-timer forge-cp-inspect--follow-timer))
            (setq forge-cp-inspect--follow-timer
                  (run-at-time
                   0.12 nil
                   (lambda ()
                     (setq forge-cp-inspect--follow-timer nil)
                     (when-let* ((cp-buf (get-buffer forge-cp-buffer-name))
                                 (rw (forge-cp-ui--find-right-pane))
                                 (ib (get-buffer forge-cp-inspect-buffer-name)))
                       (when (and (buffer-live-p cp-buf)
                                  (eq (window-buffer rw) ib))
                         (with-current-buffer cp-buf
                           (let ((cur-cr (forge-cp-ui--cr-at-point))
                                 (cur-tkt (forge-cp-ui--ticket-at-point)))
                             (cond
                              (cur-cr
                               (forge-cp-inspect--show-target 'cr cur-cr cur-tkt nil))
                              (cur-tkt
                               (forge-cp-inspect--show-target 'ticket cur-tkt nil nil))))))))))))))))

;;;###autoload
(defun forge-cp-inspect-toggle-follow ()
  "Toggle follow-cursor preview mode for `*forge-cp-inspect*'."
  (interactive)
  (setq forge-cp-inspect-follow-mode-enabled
        (not forge-cp-inspect-follow-mode-enabled))
  (setq forge-cp-inspect--last-follow-ident nil)
  (when-let* ((cp-buf (get-buffer forge-cp-buffer-name)))
    (with-current-buffer cp-buf
      (if forge-cp-inspect-follow-mode-enabled
          (add-hook 'post-command-hook #'forge-cp-inspect--maybe-follow-cursor nil t)
        (remove-hook 'post-command-hook #'forge-cp-inspect--maybe-follow-cursor t))))
  (when-let* ((insp-buf (get-buffer forge-cp-inspect-buffer-name)))
    (forge-cp-inspect--render-buffer insp-buf))
  (message "forge-cp: Inspector follow-cursor mode %s"
           (if forge-cp-inspect-follow-mode-enabled "enabled" "disabled")))

;;;; Inspector Interactive Commands

(defun forge-cp-inspect--thread-at-point ()
  "Return `forge-cp-review-thread' enclosing point in `*forge-cp-inspect*', or nil."
  (let ((sec (magit-current-section)))
    (while (and sec (not (object-of-class-p sec 'forge-cp-inspect-thread-section)))
      (setq sec (oref sec parent)))
    (and sec (oref sec value))))

(defun forge-cp-inspect--comment-at-point ()
  "Return `forge-cp-comment' enclosing point in `*forge-cp-inspect*', or nil."
  (let ((sec (magit-current-section)))
    (while (and sec (not (object-of-class-p sec 'forge-cp-inspect-comment-section)))
      (setq sec (oref sec parent)))
    (and sec (oref sec value))))

(defun forge-cp-inspect-visit-thread-location ()
  "Jump to `file:line' in the CR's local worktree for the review thread at point."
  (interactive)
  (let ((th (forge-cp-inspect--thread-at-point)))
    (cond
     ((and th (eq forge-cp-inspect--target-kind 'cr))
      (let* ((cr forge-cp-inspect--target)
             (wt (and cr (forge-cp-cr-worktree cr)))
             (wt-path (and wt (forge-cp-worktree-path wt)))
             (rel-path (forge-cp-review-thread-path th))
             (line (forge-cp-review-thread-line th)))
        (cond
         ((and wt-path (file-directory-p wt-path)
               (stringp rel-path) (not (string-empty-p rel-path)))
          (let ((abs-file (expand-file-name rel-path wt-path)))
            (unless (file-exists-p abs-file)
              (user-error "File does not exist in local worktree: %s" abs-file))
            (let* ((buf (find-file-noselect abs-file))
                   (win (forge-cp--display-in-right-pane buf)))
              (set-window-parameter win 'magit-dedicated nil)
              (with-selected-window win
                (when (and (integerp line) (> line 0))
                  (goto-char (point-min))
                  (forward-line (1- line))
                  (recenter))))))
         (t
          (let* ((first-cm (car (forge-cp-review-thread-comments th)))
                 (url (or (and first-cm (forge-cp-comment-url first-cm))
                          (forge-cp-cr-url cr))))
            (if url
                (browse-url url)
              (user-error "No local worktree checked out for %s"
                          (or (forge-cp-cr-branch cr) "PR"))))))))
     ((magit-current-section)
      (magit-section-toggle (magit-current-section))))))

(defun forge-cp-inspect-reload ()
  "Force-reload Inspector details from GitHub."
  (interactive)
  (forge-cp-inspect--ensure-loaded (current-buffer) t))

(defun forge-cp-inspect-browse ()
  "Open the thread comment, PR, or Story at point in the browser."
  (interactive)
  (let* ((cm (forge-cp-inspect--comment-at-point))
         (th (forge-cp-inspect--thread-at-point))
         (th-cm (and th (car (forge-cp-review-thread-comments th))))
         (url (or (and cm (forge-cp-comment-url cm))
                  (and th-cm (forge-cp-comment-url th-cm))
                  (pcase forge-cp-inspect--target-kind
                    ('cr (and forge-cp-inspect--target
                              (forge-cp-cr-url forge-cp-inspect--target)))
                    ('ticket (and forge-cp-inspect--target
                                  (forge-cp-ticket-url forge-cp-inspect--target)))))))
    (if (and (stringp url) (not (string-empty-p url)))
        (browse-url url)
      (user-error "No URL available for item at point"))))

;;;; Magit-Style Markdown Compose Mode

(defvar-local forge-cp-compose--submit-fn nil
  "Buffer-local `(fn body)' callback invoked on `C-c C-c'.")

(defvar-local forge-cp-compose--allow-empty nil
  "When non-nil, `C-c C-c' permits submitting an empty body.")

(defvar-local forge-cp-compose--return-buffer nil
  "Buffer to restore in the right pane after compose finishes or cancels.")

(defvar forge-cp-compose-minor-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'forge-cp-compose-submit)
    (define-key map (kbd "C-c C-k") #'forge-cp-compose-cancel)
    map)
  "Keymap for `forge-cp-compose-minor-mode'.")

(define-minor-mode forge-cp-compose-minor-mode
  "Magit-style compose minor mode (`C-c C-c' to submit, `C-c C-k' to cancel)."
  :lighter " Forge-Compose"
  :keymap forge-cp-compose-minor-mode-map)

(defun forge-cp-compose--restore-window (ret-buf)
  "Kill compose buffer and restore RET-BUF if live."
  (let ((compose-buf (current-buffer))
        (win (selected-window)))
    (when (and (window-live-p win)
               (buffer-live-p ret-buf))
      (set-window-buffer win ret-buf))
    (when (buffer-live-p compose-buf)
      (kill-buffer compose-buf))))

(defun forge-cp-compose-submit ()
  "Submit the current Markdown compose buffer to GitHub."
  (interactive)
  (let ((body (string-trim (buffer-string)))
        (submit-fn forge-cp-compose--submit-fn)
        (allow-empty forge-cp-compose--allow-empty)
        (ret-buf forge-cp-compose--return-buffer))
    (unless (functionp submit-fn)
      (user-error "No submit action associated with this compose buffer"))
    (when (and (not allow-empty) (string-empty-p body))
      (user-error "Comment body cannot be empty (press C-c C-k to cancel)"))
    (forge-cp-compose--restore-window ret-buf)
    (funcall submit-fn body)))

(defun forge-cp-compose-cancel ()
  "Abort the current compose buffer without posting to GitHub."
  (interactive)
  (let ((ret-buf forge-cp-compose--return-buffer))
    (forge-cp-compose--restore-window ret-buf)
    (message "Canceled")))

(defun forge-cp-inspect--open-compose (prompt allow-empty-p submit-fn)
  "Open `*forge-cp-compose*' in the right split with header PROMPT."
  (let ((ret-buf (current-buffer))
        (buf (get-buffer-create forge-cp-compose-buffer-name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer))
      (if (require 'markdown-mode nil t)
          (markdown-mode)
        (text-mode))
      (forge-cp-compose-minor-mode 1)
      (setq-local forge-cp-compose--submit-fn submit-fn
                  forge-cp-compose--allow-empty allow-empty-p
                  forge-cp-compose--return-buffer ret-buf
                  header-line-format
                  (format " %s — C-c C-c to post, C-c C-k to cancel" prompt)))
    (let ((win (forge-cp--display-in-right-pane buf)))
      (set-window-parameter win 'magit-dedicated nil))))

(defun forge-cp-inspect--after-mutation (ok err success-msg)
  "Handle mutation completion: report status, invalidate caches, and refresh."
  (if (not ok)
      (message "forge-cp: GitHub action failed: %s" (or err "unknown error"))
    (message "forge-cp: %s" success-msg)
    (forge-cp-inspect--invalidate-current)
    (when-let* ((insp-buf (get-buffer forge-cp-inspect-buffer-name)))
      (forge-cp-inspect--ensure-loaded insp-buf t))
    (when (functionp forge-cp-ui-refresh-fn)
      (funcall forge-cp-ui-refresh-fn t))))

(defun forge-cp-inspect-reply ()
  "Reply to the review thread at point (or add a top-level comment)."
  (interactive)
  (if-let* ((th (forge-cp-inspect--thread-at-point))
            (tid (forge-cp-review-thread-id th)))
      (let* ((loc (if (forge-cp-review-thread-line th)
                      (format "%s:%d"
                              (forge-cp-review-thread-path th)
                              (forge-cp-review-thread-line th))
                    (forge-cp-review-thread-path th)))
             (reply-fn (or forge-cp-inspect-reply-fn
                           #'forge-cp-github-reply-review-thread-async)))
        (forge-cp-inspect--open-compose
         (format "Reply to thread (%s)" loc)
         nil
         (lambda (body)
           (message "Posting reply to %s..." loc)
           (funcall reply-fn tid body
                    (lambda (ok err)
                      (forge-cp-inspect--after-mutation
                       ok err (format "Replied to %s" loc)))))))
    (forge-cp-inspect-comment)))

(defun forge-cp-inspect-comment ()
  "Open Magit-style compose buffer to post a top-level Issue or PR comment."
  (interactive)
  (pcase forge-cp-inspect--target-kind
    ('cr
     (let* ((cr forge-cp-inspect--target)
            (repo (and cr (forge-cp-cr-repo cr)))
            (num (and cr (forge-cp-cr-number cr)))
            (comment-fn (or forge-cp-inspect-comment-fn
                            #'forge-cp-github-add-comment-async)))
       (unless (and repo (integerp num))
         (user-error "Cannot comment on a local branch without an open GitHub PR"))
       (forge-cp-inspect--open-compose
        (format "Comment on PR %s#%d" repo num)
        nil
        (lambda (body)
          (message "Posting comment to %s#%d..." repo num)
          (funcall comment-fn 'pr repo num body
                   (lambda (ok err)
                     (forge-cp-inspect--after-mutation
                      ok err (format "Posted comment on %s#%d" repo num))))))))
    ('ticket
     (let* ((tkt forge-cp-inspect--target)
            (repo (and tkt (forge-cp-ticket-repo tkt)))
            (num (and tkt (forge-cp-ticket-number tkt)))
            (comment-fn (or forge-cp-inspect-comment-fn
                            #'forge-cp-github-add-comment-async)))
       (unless (and repo (integerp num))
         (user-error "No GitHub Issue associated with this Story"))
       (forge-cp-inspect--open-compose
        (format "Comment on Issue %s#%d" repo num)
        nil
        (lambda (body)
          (message "Posting comment to %s#%d..." repo num)
          (funcall comment-fn 'issue repo num body
                   (lambda (ok err)
                     (forge-cp-inspect--after-mutation
                      ok err (format "Posted comment on %s#%d" repo num))))))))
    (_
     (user-error "Nothing inspected to comment on"))))

(defun forge-cp-inspect-toggle-resolve ()
  "Resolve or unresolve the review thread at point after confirmation."
  (interactive)
  (let* ((th (forge-cp-inspect--thread-at-point))
         (tid (and th (forge-cp-review-thread-id th))))
    (unless tid
      (user-error "Move point to a review thread first"))
    (let* ((currently-resolved (forge-cp-review-thread-is-resolved th))
           (target-resolve (not currently-resolved))
           (verb (if target-resolve "Resolve" "Unresolve"))
           (loc (if (forge-cp-review-thread-line th)
                    (format "%s:%d"
                            (forge-cp-review-thread-path th)
                            (forge-cp-review-thread-line th))
                  (forge-cp-review-thread-path th)))
           (resolve-fn (or forge-cp-inspect-resolve-fn
                           #'forge-cp-github-set-thread-resolved-async)))
      (when (y-or-n-p (format "%s review thread on %s? " verb loc))
        (message "%sing thread on %s..." (substring verb 0 -1) loc)
        (funcall resolve-fn tid target-resolve
                 (lambda (ok err)
                   (forge-cp-inspect--after-mutation
                    ok err (format "%sd thread on %s" verb loc))))))))

(defun forge-cp-inspect-review ()
  "Submit a Pull Request review (`Approve', `Request changes', or `Comment')."
  (interactive)
  (unless (eq forge-cp-inspect--target-kind 'cr)
    (user-error "PR reviews can only be submitted when inspecting a Pull Request"))
  (let* ((cr forge-cp-inspect--target)
         (repo (and cr (forge-cp-cr-repo cr)))
         (num (and cr (forge-cp-cr-number cr)))
         (review-fn (or forge-cp-inspect-review-fn
                        #'forge-cp-github-submit-pr-review-async)))
    (unless (and repo (integerp num))
      (user-error "No GitHub Pull Request open for this branch"))
    (let* ((choices '(("approve (quick — no comment)" . quick-approve)
                      ("approve (with comment)" . approve)
                      ("request-changes" . request-changes)
                      ("comment" . comment)))
           (picked (completing-read
                    (format "Submit review for %s#%d: " repo num)
                    (mapcar #'car choices) nil t))
           (action (cdr (assoc picked choices))))
      (pcase action
        ('quick-approve
         (when (y-or-n-p (format "Approve %s#%d without comment? " repo num))
           (message "Approving %s#%d..." repo num)
           (funcall review-fn repo num 'approve ""
                    (lambda (ok err)
                      (forge-cp-inspect--after-mutation
                       ok err (format "Approved %s#%d" repo num))))))
        ((or 'approve 'request-changes 'comment)
         (let ((allow-empty (eq action 'approve)))
           (forge-cp-inspect--open-compose
            (format "Review %s#%d [%s]" repo num action)
            allow-empty
            (lambda (body)
              (message "Submitting %s review on %s#%d..." action repo num)
              (funcall review-fn repo num action body
                       (lambda (ok err)
                         (forge-cp-inspect--after-mutation
                          ok err (format "Submitted %s review on %s#%d"
                                         action repo num))))))))))))

;;;; Inspector Major Mode & Keymaps

(defvar forge-cp-inspect-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map magit-section-mode-map)
    (define-key map (kbd "TAB") #'magit-section-toggle)
    (define-key map [tab]       #'magit-section-toggle)
    (define-key map [backtab]   #'magit-section-cycle-global)
    (define-key map (kbd "RET") #'forge-cp-inspect-visit-thread-location)
    (define-key map [return]    #'forge-cp-inspect-visit-thread-location)
    (define-key map (kbd "A")   #'forge-cp-ui-send-to-antigravity)
    (define-key map (kbd "r")   #'forge-cp-inspect-reply)
    (define-key map (kbd "c")   #'forge-cp-inspect-comment)
    (define-key map (kbd "x")   #'forge-cp-inspect-toggle-resolve)
    (define-key map (kbd "R")   #'forge-cp-inspect-review)
    (define-key map (kbd "o")   #'forge-cp-inspect-browse)
    (define-key map (kbd "I")   #'forge-cp-inspect-toggle-follow)
    (define-key map (kbd "g")   #'forge-cp-inspect-reload)
    (define-key map (kbd "q")   #'quit-window)
    map)
  "Keymap for `forge-cp-inspect-mode'.")

(defun forge-cp-inspect--setup-evil-bindings ()
  "Configure Evil normal and motion bindings for `forge-cp-inspect-mode'."
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'forge-cp-inspect-mode 'normal))
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(normal motion) forge-cp-inspect-mode-map
      (kbd "TAB") #'magit-section-toggle
      [tab]       #'magit-section-toggle
      [backtab]   #'magit-section-cycle-global
      (kbd "za")  #'magit-section-toggle
      (kbd "zc")  #'magit-section-hide
      (kbd "zo")  #'magit-section-show
      (kbd "RET") #'forge-cp-inspect-visit-thread-location
      [return]    #'forge-cp-inspect-visit-thread-location
      (kbd "A")   #'forge-cp-ui-send-to-antigravity
      (kbd "r")   #'forge-cp-inspect-reply
      (kbd "c")   #'forge-cp-inspect-comment
      (kbd "x")   #'forge-cp-inspect-toggle-resolve
      (kbd "R")   #'forge-cp-inspect-review
      (kbd "o")   #'forge-cp-inspect-browse
      (kbd "I")   #'forge-cp-inspect-toggle-follow
      (kbd "gr")  #'forge-cp-inspect-reload
      (kbd "q")   #'quit-window)))

(with-eval-after-load 'evil
  (forge-cp-inspect--setup-evil-bindings))

(define-derived-mode forge-cp-inspect-mode magit-section-mode "Forge-Inspect"
  "Major mode for the Right-Pane Story & PR Inspector (`*forge-cp-inspect*')."
  :group 'forge-cp
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local buffer-read-only t)
  (setq-local magit-section-cache-visibility t)
  (when (bound-and-true-p display-line-numbers-mode)
    (display-line-numbers-mode -1))
  (setq-local display-line-numbers nil)
  (when (and (bound-and-true-p vi-tilde-fringe-mode)
             (fboundp 'vi-tilde-fringe-mode))
    (vi-tilde-fringe-mode -1)))

;; Register UI callbacks
(setq forge-cp-ui-inspect-fn #'forge-cp-inspect-at-point
      forge-cp-ui-toggle-follow-fn #'forge-cp-inspect-toggle-follow)

(provide 'forge-cp-inspect)
;;; forge-cp-inspect.el ends here
