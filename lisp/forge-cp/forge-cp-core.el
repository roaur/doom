;;; forge-cp-core.el --- Core data model and ticket joiner for forge-cp -*- lexical-binding: t; -*-

;; Author: Roman
;; Keywords: git, tools, vc

;;; Commentary:
;; Pure data structures, customization variables, ticket-ID extraction helpers,
;; and the pure ticket/PR/worktree joiner for the Doom Emacs Git Control Plane.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;;; Customization

(defgroup forge-cp nil
  "Git Control Plane for supervising LLM-authored changes across repos."
  :group 'tools
  :prefix "forge-cp-")

(defcustom forge-cp-repo-directories '("~/git")
  "List of parent directories containing base git clones."
  :type '(repeat directory)
  :group 'forge-cp)

(defcustom forge-cp-worktree-root "~/git/worktrees"
  "Root directory where managed worktrees are created.
Worktrees are placed under `<forge-cp-worktree-root>/<repo-name>/<branch-slug>'."
  :type 'directory
  :group 'forge-cp)

(defcustom forge-cp-github-project-number nil
  "Integer personal GitHub Project v2 number to read, or nil to auto-select.
When nil, the first open personal Project v2 board returned by GitHub is used."
  :type '(choice (const :tag "Auto-select first open personal project" nil)
                 (integer :tag "Project v2 number"))
  :group 'forge-cp)

(defcustom forge-cp-tracker-repo nil
  "Optional \"owner/repo\" fallback repository for `gh-N/' branch prefixes.
When non-nil, `gh-N/' and `issue-N/' branches resolve against this repository."
  :type '(choice (const :tag "None (infer from repo or active board)" nil)
                 (string :tag "Tracker repo (owner/repo)"))
  :group 'forge-cp)

(defcustom forge-cp-poll-interval 60
  "Seconds between background polls while `*forge-control-plane*' is visible."
  :type 'integer
  :group 'forge-cp)

(defcustom forge-cp-focus-debounce-seconds 10
  "Minimum seconds between focus-triggered background refreshes."
  :type 'integer
  :group 'forge-cp)

(defcustom forge-cp-gh-executable "gh"
  "Executable name or absolute path for the GitHub CLI (`gh').
If not found on `exec-path', `forge-cp-github' also checks `/snap/bin/gh'."
  :type 'string
  :group 'forge-cp)

(defcustom forge-cp-agent-commands
  '(("opencode" . "opencode")
    ("hermes"   . "hermes")
    ("claude"   . "claude")
    ("codex"    . "codex"))
  "Alist of `(LABEL . COMMAND)' coding agent CLIs offered by `a'.
COMMAND may be an executable name, absolute path, or command with arguments.
Custom commands can also be typed directly at the prompt."
  :type '(alist :key-type (string :tag "Label")
                :value-type (string :tag "Command"))
  :group 'forge-cp)

(defcustom forge-cp-agent-active-window-seconds 4
  "Seconds after recent PTY output during which an agent shows `[agent:run]'."
  :type 'integer
  :group 'forge-cp)

(defcustom forge-cp-antigravity-state-dir "/mnt/c/Users/roman/.cache/forge-cp/agy"
  "Directory holding per-conversation JSON files written by Antigravity hooks.
Set to nil to disable Antigravity Desktop status badges."
  :type '(choice (const :tag "Disabled" nil)
                 (directory :tag "State directory"))
  :group 'forge-cp)

(defcustom forge-cp-antigravity-stale-seconds 7200
  "Seconds before an Antigravity Desktop status file is treated as stale."
  :type 'integer
  :group 'forge-cp)

(defcustom forge-cp-antigravity-running-timeout-seconds 600
  "Seconds before an un-updated `running' Antigravity state decays."
  :type 'integer
  :group 'forge-cp)

;;;; Data Structures

(cl-defstruct (forge-cp-check (:constructor forge-cp-check-create))
  "A single CI check run or commit status context."
  name          ; string, e.g. "cargo-test"
  status        ; symbol: 'pass | 'fail | 'running | 'skipped
  url)          ; string or nil

(cl-defstruct (forge-cp-worktree (:constructor forge-cp-worktree-create))
  "A local git worktree or branch-only ref."
  repo          ; string "owner/repo" (or local dir basename if no GitHub remote)
  repo-root     ; string absolute path to base clone in ~/git/<repo>
  branch        ; string, e.g. "gh-12/power-curve"
  path          ; string checked-out worktree directory path, or nil if branch-only
  dirty         ; boolean
  ahead         ; integer
  behind)       ; integer

(cl-defstruct (forge-cp-cr (:constructor forge-cp-cr-create))
  "A Change Request (GitHub PR or synthesized local `'not-opened' branch)."
  forge         ; symbol: 'github
  ticket-id     ; string "owner/repo#12" or "UNLINKED"
  repo          ; string "owner/repo"
  number        ; integer PR number, or nil when status is 'not-opened
  title         ; string (PR title, or branch name when 'not-opened)
  url           ; string or nil
  status        ; symbol: 'not-opened | 'draft | 'open | 'merged | 'closed
  branch        ; string headRefName / local branch name
  mergeable     ; symbol: 'mergeable | 'conflicting | 'unknown | nil
  review-state  ; string: "APPROVED" | "CHANGES_REQUESTED" | "REVIEW_REQUIRED" | nil
  ci-status     ; symbol: 'pass | 'fail | 'running | 'none
  checks        ; list of `forge-cp-check'
  worktree      ; `forge-cp-worktree' or nil
  body          ; optional PR body string used for ticket-ID resolution
  (unresolved-comments 0)) ; integer count of unresolved PR review threads

(cl-defstruct (forge-cp-ticket (:constructor forge-cp-ticket-create))
  "A Story / Issue grouping zero or more `forge-cp-cr' items."
  id            ; string "owner/repo#12" or "UNLINKED"
  short-id      ; string "repo#12" or "UNLINKED"
  repo          ; string "owner/repo" or nil
  number        ; integer or nil
  title         ; string
  url           ; string or nil
  board-status  ; string: "In Progress", "Todo", "Active", etc.
  crs)          ; list of `forge-cp-cr'

;;;; Pure Helpers

(defun forge-cp-ticket-short-id-from-id (ticket-id)
  "Convert full TICKET-ID like \"owner/repo#12\" to \"repo#12\"."
  (cond
   ((or (null ticket-id) (equal ticket-id "UNLINKED"))
    "UNLINKED")
   ((string-match "\\`[^/]+/\\([^#]+#[0-9]+\\)\\'" ticket-id)
    (match-string 1 ticket-id))
   (t ticket-id)))

(defun forge-cp-parse-ticket-id (ticket-id)
  "Parse TICKET-ID \"owner/repo#12\" into (REPO . NUMBER), or nil."
  (when (and (stringp ticket-id)
             (string-match "\\`\\([^#]+\\)#\\([0-9]+\\)\\'" ticket-id))
    (cons (match-string 1 ticket-id)
          (string-to-number (match-string 2 ticket-id)))))

(defun forge-cp-parse-github-remote (remote-url)
  "Extract \"owner/repo\" from a GitHub REMOTE-URL, or return nil.
Supports SSH (`git@github.com:owner/repo.git',
`ssh://git@github.com/owner/repo.git') and HTTPS
(`https://github.com/owner/repo(.git)')."
  (when (stringp remote-url)
    (let ((url (string-trim remote-url)))
      (when (or (string-match
                 "\\`git@github\\.com:\\([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\\)/*\\'"
                 url)
                (string-match
                 "\\`ssh://git@github\\.com\\(?::[0-9]+\\)?/\\([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\\)/*\\'"
                 url)
                (string-match
                 "\\`https?://\\(?:[^@/]+@\\)?github\\.com/\\([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\\)/*\\'"
                 url))
        (let ((slug (match-string 1 url)))
          (setq slug (replace-regexp-in-string "/+\\'" "" slug))
          (setq slug (replace-regexp-in-string "\\.git\\'" "" slug))
          (setq slug (replace-regexp-in-string "/+\\'" "" slug))
          (when (string-match-p "\\`[^/]+/[^/]+\\'" slug)
            slug))))))

(defun forge-cp-extract-body-ticket-id (body default-repo)
  "Extract \"owner/repo#N\" from PR BODY text using DEFAULT-REPO if needed.
Matches Refs/Closes/Fixes/Resolves followed by optional owner/repo and #N."
  (when (and (stringp body) (not (string-empty-p body)))
    (let ((case-fold-search t))
      (when (string-match
             "\\<\\(?:Refs\\|Closes\\|Fixes\\|Resolves\\)[[:space:]]+\\(?:\\([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\\)\\)?#\\([0-9]+\\)\\>"
             body)
        (let ((repo (or (match-string 1 body) default-repo))
              (num (match-string 2 body)))
          (when (and repo (not (string-empty-p repo)) num)
            (format "%s#%s" repo num)))))))

(defun forge-cp-extract-branch-ticket-id (branch repo-full-name active-tickets)
  "Infer ticket ID \"owner/repo#N\" from BRANCH and REPO-FULL-NAME.
Uses ACTIVE-TICKETS for disambiguation.
Pattern 1 (cross-repo): `^<repo-short>-<N>/' where prefix is not `gh'/`issue'.
Pattern 2 (same-repo):  `^(gh|issue)-<N>/'."
  (when (and (stringp branch) (not (string-empty-p branch)))
    (let ((case-fold-search t))
      (cond
       ;; Pattern 2: gh-N/... or issue-N/...
       ((string-match "\\`\\(?:gh\\|issue\\)-\\([0-9]+\\)/" branch)
        (let* ((num (string-to-number (match-string 1 branch)))
               (same-repo-id (when (and repo-full-name
                                        (not (string-empty-p repo-full-name)))
                               (format "%s#%d" repo-full-name num)))
               (matching (cl-remove-if-not
                          (lambda (tkt)
                            (eql (forge-cp-ticket-number tkt) num))
                          active-tickets)))
          (cond
           ((and forge-cp-tracker-repo
                 (not (string-empty-p forge-cp-tracker-repo)))
            (format "%s#%d" forge-cp-tracker-repo num))
           ((and same-repo-id
                 (or (cl-some (lambda (tkt)
                                (equal (forge-cp-ticket-id tkt) same-repo-id))
                              active-tickets)
                     (null matching)))
            same-repo-id)
           ((= (length matching) 1)
            (forge-cp-ticket-id (car matching)))
           (same-repo-id same-repo-id)
           (t nil))))
       ;; Pattern 1: <prefix>-<N>/... where prefix is not gh/issue
       ((string-match "\\`\\([A-Za-z0-9_.-]+\\)-\\([0-9]+\\)/" branch)
        (let* ((prefix (match-string 1 branch))
               (num (string-to-number (match-string 2 branch)))
               (prefix-down (downcase prefix)))
          (unless (member prefix-down '("gh" "issue"))
            (let* ((matched-ticket
                    (or (cl-find-if
                         (lambda (tkt)
                           (and (forge-cp-ticket-repo tkt)
                                (string= (file-name-nondirectory
                                          (forge-cp-ticket-repo tkt))
                                         prefix)))
                         active-tickets)
                        (cl-find-if
                         (lambda (tkt)
                           (and (forge-cp-ticket-repo tkt)
                                (string= (downcase
                                          (file-name-nondirectory
                                           (forge-cp-ticket-repo tkt)))
                                         prefix-down)))
                         active-tickets)))
                   (owner (when (and repo-full-name
                                     (string-match "\\`\\([^/]+\\)/" repo-full-name))
                            (match-string 1 repo-full-name))))
              (cond
               (matched-ticket
                (format "%s#%d" (forge-cp-ticket-repo matched-ticket) num))
               (owner
                (format "%s/%s#%d" owner prefix num))
               (t
                (format "%s#%d" prefix num)))))))
       (t nil)))))

(defun forge-cp-worktree-slug (branch)
  "Sanitize BRANCH into a safe filesystem/buffer slug."
  (let* ((raw (or branch "branch"))
         (clean (replace-regexp-in-string "[^A-Za-z0-9_.-]+" "-" raw))
         (collapsed (replace-regexp-in-string "-+" "-" clean))
         (trimmed (replace-regexp-in-string "\\`-\\|-\\'" "" collapsed)))
    (if (string-empty-p trimmed) "branch" trimmed)))

(defun forge-cp-format-branch-for-ticket (ticket target-repo slug)
  "Format a branch name for TICKET in TARGET-REPO using SLUG.
Uses `gh-<N>/<slug>' when TARGET-REPO matches TICKET's repo (or
`forge-cp-tracker-repo'), otherwise `<ticket-repo-short>-<N>/<slug>'."
  (let* ((ticket-repo (forge-cp-ticket-repo ticket))
         (number (forge-cp-ticket-number ticket))
         (clean-slug (forge-cp-worktree-slug slug)))
    (cond
     ((null number) clean-slug)
     ((or (null ticket-repo)
          (equal ticket-repo target-repo)
          (and forge-cp-tracker-repo
               (equal forge-cp-tracker-repo ticket-repo)))
      (format "gh-%d/%s" number clean-slug))
     (t
      (format "%s-%d/%s"
              (file-name-nondirectory ticket-repo)
              number
              clean-slug)))))

;;;; Pure Joiner

(defun forge-cp--normalize-board-status (status)
  "Return normalized lowercase board STATUS string."
  (downcase (string-trim (or status ""))))

(defun forge-cp--cr-status-rank (status)
  "Return sort priority rank for CR STATUS."
  (pcase status
    ('open 0)
    ('draft 1)
    ('not-opened 2)
    ('merged 3)
    ('closed 4)
    (_ 5)))

(defun forge-cp--cr-active-p (cr)
  "Return non-nil if CR is actively open or draft."
  (memq (forge-cp-cr-status cr) '(open draft)))

(defun forge-cp--merge-cr-records (existing incoming)
  "Merge INCOMING `forge-cp-cr' into a copy of EXISTING, preserving richer fields."
  (let ((merged (copy-forge-cp-cr existing)))
    (when (and (or (null (forge-cp-cr-ticket-id merged))
                   (equal (forge-cp-cr-ticket-id merged) "UNLINKED"))
               (forge-cp-cr-ticket-id incoming)
               (not (equal (forge-cp-cr-ticket-id incoming) "UNLINKED")))
      (setf (forge-cp-cr-ticket-id merged) (forge-cp-cr-ticket-id incoming)))
    (when (and (null (forge-cp-cr-body merged)) (forge-cp-cr-body incoming))
      (setf (forge-cp-cr-body merged) (forge-cp-cr-body incoming)))
    (when (and (null (forge-cp-cr-url merged)) (forge-cp-cr-url incoming))
      (setf (forge-cp-cr-url merged) (forge-cp-cr-url incoming)))
    (when (and (null (forge-cp-cr-checks merged)) (forge-cp-cr-checks incoming))
      (setf (forge-cp-cr-checks merged) (forge-cp-cr-checks incoming)))
    (when (and (eq (forge-cp-cr-ci-status merged) 'none)
               (forge-cp-cr-ci-status incoming)
               (not (eq (forge-cp-cr-ci-status incoming) 'none)))
      (setf (forge-cp-cr-ci-status merged) (forge-cp-cr-ci-status incoming)))
    (when (and (null (forge-cp-cr-mergeable merged)) (forge-cp-cr-mergeable incoming))
      (setf (forge-cp-cr-mergeable merged) (forge-cp-cr-mergeable incoming)))
    (when (and (null (forge-cp-cr-review-state merged)) (forge-cp-cr-review-state incoming))
      (setf (forge-cp-cr-review-state merged) (forge-cp-cr-review-state incoming)))
    (when (and (null (forge-cp-cr-worktree merged)) (forge-cp-cr-worktree incoming))
      (setf (forge-cp-cr-worktree merged) (forge-cp-cr-worktree incoming)))
    (setf (forge-cp-cr-unresolved-comments merged)
          (max (or (forge-cp-cr-unresolved-comments merged) 0)
               (or (forge-cp-cr-unresolved-comments incoming) 0)))
    merged))

(defun forge-cp--make-placeholder-ticket (ticket-id metadata-map)
  "Create an Active `forge-cp-ticket' for TICKET-ID using METADATA-MAP."
  (let* ((known (gethash ticket-id metadata-map))
         (parsed (forge-cp-parse-ticket-id ticket-id))
         (repo (or (and known (forge-cp-ticket-repo known))
                   (car parsed)))
         (num (or (and known (forge-cp-ticket-number known))
                  (cdr parsed)))
         (short-id (or (and known (forge-cp-ticket-short-id known))
                       (forge-cp-ticket-short-id-from-id ticket-id)))
         (title (or (and known (forge-cp-ticket-title known))
                    short-id))
         (url (or (and known (forge-cp-ticket-url known))
                  (when (and repo num (string-match-p "/" repo))
                    (format "https://github.com/%s/issues/%d" repo num)))))
    (forge-cp-ticket-create
     :id ticket-id
     :short-id short-id
     :repo repo
     :number num
     :title title
     :url url
     :board-status "Active"
     :crs nil)))

(defun forge-cp--sort-crs (crs)
  "Sort CRS by status (`open -> draft -> not-opened -> merged -> closed')."
  (sort (copy-sequence crs)
        (lambda (a b)
          (let ((ra (forge-cp--cr-status-rank (forge-cp-cr-status a)))
                (rb (forge-cp--cr-status-rank (forge-cp-cr-status b))))
            (if (/= ra rb)
                (< ra rb)
              (let ((na (forge-cp-cr-number a))
                    (nb (forge-cp-cr-number b)))
                (cond
                 ((and na nb (/= na nb)) (> na nb))
                 ((not (equal (forge-cp-cr-repo a) (forge-cp-cr-repo b)))
                  (string< (or (forge-cp-cr-repo a) "")
                           (or (forge-cp-cr-repo b) "")))
                 (t
                  (string< (or (forge-cp-cr-branch a) "")
                           (or (forge-cp-cr-branch b) ""))))))))))

(defun forge-cp-build-tickets (board-tickets pr-records worktrees include-todo-p
                                             &optional extra-metadata)
  "Join BOARD-TICKETS, PR-RECORDS, and WORKTREES into ordered tickets.
When INCLUDE-TODO-P is non-nil, include \"Todo\" board stories (always excluding
\"Done\").  Optional EXTRA-METADATA is a list of `forge-cp-ticket' structs used
solely to enrich titles/URLs of auto-surfaced off-board tickets without adding
them to the board.  Auto-surfaces active off-board tickets referenced by
open/draft PRs or local issue-prefixed branches without resurrecting
done/closed tickets solely for merged/closed PRs."
  (let* ((metadata-map (make-hash-table :test 'equal))
         (ticket-map (make-hash-table :test 'equal))
         (board-active-order nil)
         (board-todo-order nil)
         (surfaced-order nil)
         (unlinked-crs nil)
         (pr-dedup (make-hash-table :test 'equal))
         (pr-order nil)
         (pr-by-repo-branch (make-hash-table :test 'equal)))

    ;; 0. Seed metadata-map with optional off-board metadata (does not add to board).
    (dolist (tkt extra-metadata)
      (when-let* ((tid (forge-cp-ticket-id tkt)))
        (puthash tid tkt metadata-map)))

    ;; 1. Index metadata for all board tickets and filter visible board tickets.
    (dolist (tkt board-tickets)
      (let* ((tid (forge-cp-ticket-id tkt))
             (norm-status (forge-cp--normalize-board-status
                           (forge-cp-ticket-board-status tkt))))
        (when tid
          (puthash tid tkt metadata-map)
          (cond
           ((string= norm-status "done")
            nil)
           ((string= norm-status "todo")
            (when include-todo-p
              (let ((copy (copy-forge-cp-ticket tkt)))
                (setf (forge-cp-ticket-crs copy) nil)
                (puthash tid copy ticket-map)
                (push tid board-todo-order))))
           (t
            (let ((copy (copy-forge-cp-ticket tkt)))
              (setf (forge-cp-ticket-crs copy) nil)
              (puthash tid copy ticket-map)
              (push tid board-active-order)))))))
    (setq board-active-order (nreverse board-active-order))
    (setq board-todo-order (nreverse board-todo-order))

    ;; Active tickets list used for branch disambiguation.
    (let ((active-tickets
           (mapcar (lambda (tid) (gethash tid ticket-map))
                   (append board-active-order board-todo-order))))

      ;; 2. Deduplicate PR records by (repo . number).
      (dolist (pr pr-records)
        (let* ((key (cons (forge-cp-cr-repo pr) (forge-cp-cr-number pr)))
               (existing (gethash key pr-dedup)))
          (if existing
              (puthash key (forge-cp--merge-cr-records existing pr) pr-dedup)
            (puthash key (copy-forge-cp-cr pr) pr-dedup)
            (push key pr-order))))
      (setq pr-order (nreverse pr-order))

      ;; 3. Resolve ticket-id for each deduplicated PR and index by (repo . branch).
      (let ((resolved-prs nil))
        (dolist (key pr-order)
          (let* ((pr (gethash key pr-dedup))
                 (explicit-id (forge-cp-cr-ticket-id pr))
                 (resolved-id
                  (cond
                   ((and explicit-id
                         (not (string-empty-p explicit-id))
                         (not (equal explicit-id "UNLINKED")))
                    explicit-id)
                   ((forge-cp-extract-body-ticket-id
                     (forge-cp-cr-body pr) (forge-cp-cr-repo pr)))
                   ((forge-cp-extract-branch-ticket-id
                     (forge-cp-cr-branch pr) (forge-cp-cr-repo pr) active-tickets))
                   (t "UNLINKED"))))
            (setf (forge-cp-cr-ticket-id pr) resolved-id)
            (push pr resolved-prs)
            (when (and (forge-cp-cr-repo pr) (forge-cp-cr-branch pr))
              (let* ((rb-key (cons (forge-cp-cr-repo pr) (forge-cp-cr-branch pr)))
                     (cur (gethash rb-key pr-by-repo-branch)))
                ;; Prefer lower status rank (open/draft over merged/closed) for worktree attach.
                (when (or (null cur)
                          (< (forge-cp--cr-status-rank (forge-cp-cr-status pr))
                             (forge-cp--cr-status-rank (forge-cp-cr-status cur))))
                  (puthash rb-key pr pr-by-repo-branch))))))
        (setq resolved-prs (nreverse resolved-prs))

        ;; 4. Attach PRs to tickets (or UNLINKED).
        (dolist (pr resolved-prs)
          (let ((tid (forge-cp-cr-ticket-id pr)))
            (cond
             ((equal tid "UNLINKED")
              (when (forge-cp--cr-active-p pr)
                (push pr unlinked-crs)))
             ((gethash tid ticket-map)
              (let ((tkt (gethash tid ticket-map)))
                (setf (forge-cp-ticket-crs tkt)
                      (append (forge-cp-ticket-crs tkt) (list pr)))))
             ((forge-cp--cr-active-p pr)
              (let ((tkt (forge-cp--make-placeholder-ticket tid metadata-map)))
                (setf (forge-cp-ticket-crs tkt) (list pr))
                (puthash tid tkt ticket-map)
                (push tid surfaced-order)
                (push tkt active-tickets))))))

        ;; 5. Join local worktrees/branches by (repo . branch).
        ;; Deduplicate worktrees preferring checked-out paths over branch-only refs.
        (let ((wt-by-rb (make-hash-table :test 'equal))
              (wt-order nil))
          (dolist (wt worktrees)
            (let* ((rb (cons (forge-cp-worktree-repo wt)
                             (forge-cp-worktree-branch wt)))
                   (existing (gethash rb wt-by-rb)))
              (cond
               ((null existing)
                (puthash rb wt wt-by-rb)
                (push rb wt-order))
               ((and (null (forge-cp-worktree-path existing))
                     (forge-cp-worktree-path wt))
                (puthash rb wt wt-by-rb)))))
          (dolist (rb (nreverse wt-order))
            (let* ((wt (gethash rb wt-by-rb))
                   (matched-pr (gethash rb pr-by-repo-branch)))
              (if matched-pr
                  ;; Attach worktree to matching PR (even if merged/closed) — never duplicate.
                  (setf (forge-cp-cr-worktree matched-pr) wt)
                ;; No PR exists for (repo . branch): synthesize 'not-opened CR if issue-prefixed.
                (let ((tid (forge-cp-extract-branch-ticket-id
                            (forge-cp-worktree-branch wt)
                            (forge-cp-worktree-repo wt)
                            active-tickets)))
                  (when tid
                    (let ((tkt (gethash tid ticket-map)))
                      (unless tkt
                        (setq tkt (forge-cp--make-placeholder-ticket tid metadata-map))
                        (puthash tid tkt ticket-map)
                        (push tid surfaced-order)
                        (push tkt active-tickets))
                      (let ((synth-cr
                             (forge-cp-cr-create
                              :forge 'github
                              :ticket-id tid
                              :repo (forge-cp-worktree-repo wt)
                              :number nil
                              :title (forge-cp-worktree-branch wt)
                              :url nil
                              :status 'not-opened
                              :branch (forge-cp-worktree-branch wt)
                              :mergeable nil
                              :review-state nil
                              :ci-status 'none
                              :checks nil
                              :worktree wt)))
                        (setf (forge-cp-ticket-crs tkt)
                              (append (forge-cp-ticket-crs tkt) (list synth-cr))))))))))))

      ;; 6. Assemble final ordered ticket list with sorted CRs.
      (let* ((ordered-ids (append board-active-order
                                  (nreverse surfaced-order)
                                  board-todo-order))
             (result (mapcar
                      (lambda (tid)
                        (let ((tkt (gethash tid ticket-map)))
                          (setf (forge-cp-ticket-crs tkt)
                                (forge-cp--sort-crs (forge-cp-ticket-crs tkt)))
                          tkt))
                      ordered-ids)))
        (when unlinked-crs
          (setq result
                (append result
                        (list (forge-cp-ticket-create
                               :id "UNLINKED"
                               :short-id "UNLINKED"
                               :repo nil
                               :number nil
                               :title "Unlinked Pull Requests"
                               :url nil
                               :board-status "Unlinked"
                               :crs (forge-cp--sort-crs (nreverse unlinked-crs)))))))
        result))))

(provide 'forge-cp-core)
;;; forge-cp-core.el ends here
