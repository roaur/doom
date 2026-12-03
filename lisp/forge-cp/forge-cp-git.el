;;; forge-cp-git.el --- Async local git and worktree manager for forge-cp -*- lexical-binding: t; -*-

;; Author: Roman
;; Keywords: git, tools, vc

;;; Commentary:
;; Non-blocking local repository discovery, worktree inspection, branch status
;; scanning, and worktree creation using `make-process'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'forge-cp-core)

;;;; Non-Blocking Process Runner

(defun forge-cp-git--run-async (args callback &optional default-dir)
  "Run `git' with ARGS asynchronously and invoke CALLBACK with (EXIT-CODE OUTPUT).
Optional DEFAULT-DIR sets `default-directory' for the subprocess.
Never blocks the Emacs event loop."
  (let* ((default-directory (or default-dir default-directory))
         (buf (generate-new-buffer " *forge-cp-git*"))
         (coding-system-for-read 'utf-8-unix)
         (coding-system-for-write 'utf-8-unix)
         (process-connection-type nil)
         (done nil))
    (condition-case err
        (make-process
         :name "forge-cp-git"
         :buffer buf
         :command (cons "git" args)
         :noquery t
         :connection-type 'pipe
         :coding 'utf-8-unix
         :sentinel
         (lambda (proc _event)
           (when (and (not done)
                      (memq (process-status proc) '(exit signal)))
             (setq done t)
             (let ((exit-code (process-exit-status proc))
                   (output ""))
               (unwind-protect
                   (when (buffer-live-p buf)
                     (with-current-buffer buf
                       (setq output (buffer-string))))
                 (when (buffer-live-p buf)
                   (kill-buffer buf)))
               (funcall callback exit-code output)))))
      (error
       (when (buffer-live-p buf)
         (kill-buffer buf))
       (funcall callback 1 (error-message-string err))))))

;;;; Pure Git Output Parsers

(defun forge-cp-git-parse-worktree-porcelain (output)
  "Parse `git worktree list --porcelain' OUTPUT into alist entries.
Returns a list of plists `(:path PATH :branch BRANCH :bare BOOL)'."
  (let ((entries nil)
        (cur-path nil)
        (cur-branch nil)
        (cur-bare nil))
    (cl-flet ((flush ()
                (when cur-path
                  (push (list :path cur-path
                              :branch cur-branch
                              :bare cur-bare)
                        entries))
                (setq cur-path nil
                      cur-branch nil
                      cur-bare nil)))
      (dolist (line (split-string (or output "") "\n"))
        (setq line (string-trim-right line "\r"))
        (cond
         ((string-empty-p line)
          (flush))
         ((string-prefix-p "worktree " line)
          (when cur-path (flush))
          (setq cur-path (substring line (length "worktree "))))
         ((string-prefix-p "branch refs/heads/" line)
          (setq cur-branch (substring line (length "branch refs/heads/"))))
         ((string= line "bare")
          (setq cur-bare t))))
      (flush))
    (nreverse entries)))

(defun forge-cp-git-parse-status-v2 (output)
  "Parse `git status --porcelain=v2 --branch' OUTPUT.
Returns plist with `:dirty', `:ahead', `:behind', `:branch', and `:untracked'."
  (let ((dirty nil)
        (ahead 0)
        (behind 0)
        (untracked 0)
        (branch nil))
    (dolist (line (split-string (or output "") "\n" t))
      (setq line (string-trim-right line "\r"))
      (cond
       ((string-prefix-p "# branch.head " line)
        (let ((head (substring line (length "# branch.head "))))
          (unless (string= head "(detached)")
            (setq branch head))))
       ((string-match "\\`# branch\\.ab \\+\\([0-9]+\\) -\\([0-9]+\\)\\'" line)
        (setq ahead (string-to-number (match-string 1 line))
              behind (string-to-number (match-string 2 line))))
       ((and (> (length line) 0)
             (eq (aref line 0) ??))
        (setq dirty t
              untracked (1+ untracked)))
       ((and (> (length line) 0)
             (memq (aref line 0) '(?1 ?2 ?u)))
        (setq dirty t))))
    (list :dirty dirty :ahead ahead :behind behind
          :branch branch :untracked untracked)))

(defun forge-cp-git-parse-shortstat (output)
  "Parse `git diff --shortstat' OUTPUT.
Returns plist `(:changed-files INT :additions INT :deletions INT)'."
  (let ((s (or output ""))
        (files 0)
        (adds 0)
        (dels 0))
    (when (string-match "\\([0-9]+\\)[[:space:]]+files?[[:space:]]+changed" s)
      (setq files (string-to-number (match-string 1 s))))
    (when (string-match "\\([0-9]+\\)[[:space:]]+insertions?(\\+)" s)
      (setq adds (string-to-number (match-string 1 s))))
    (when (string-match "\\([0-9]+\\)[[:space:]]+deletions?(-)" s)
      (setq dels (string-to-number (match-string 1 s))))
    (list :changed-files files :additions adds :deletions dels)))

(defun forge-cp-git-parse-porcelain-v1-dirty (output)
  "Parse `git status --porcelain=v1' OUTPUT.
Returns `(:dirty-paths HASH-TABLE :untracked-paths LIST)'."
  (let ((dirty-map (make-hash-table :test 'equal))
        (untracked nil))
    (dolist (raw (split-string (or output "") "\n" t))
      (let ((line (string-trim-right raw "\r")))
        (when (>= (length line) 4)
          (let* ((xy (substring line 0 2))
                 (rest (substring line 3))
                 (path (if (string-match " -> \\(.+\\)\\'" rest)
                           (match-string 1 rest)
                         rest)))
            (puthash path t dirty-map)
            (when (string= xy "??")
              (push path untracked))))))
    (list :dirty-paths dirty-map
          :untracked-paths (nreverse untracked))))

(defun forge-cp-git-parse-numstat-and-status (numstat-out name-status-out &optional dirty-paths)
  "Parse `git diff --numstat' and `git diff --name-status' outputs.
Optional DIRTY-PATHS is a hash-table of uncommitted relative paths.
Returns a list of `forge-cp-file-change' structs."
  (let ((status-entries nil)
        (by-path (make-hash-table :test 'equal))
        (num-entries nil)
        (results nil))
    (dolist (raw (split-string (or name-status-out "") "\n" t))
      (let* ((line (string-trim-right raw "\r"))
             (cols (split-string line "\t"))
             (code (or (car cols) "M"))
             (status (cond
                      ((string-prefix-p "A" code) 'added)
                      ((string-prefix-p "D" code) 'deleted)
                      ((string-prefix-p "R" code) 'renamed)
                      (t 'modified)))
             (old-p (if (eq status 'renamed) (nth 1 cols) nil))
             (new-p (if (eq status 'renamed) (nth 2 cols) (nth 1 cols))))
        (when new-p
          (let ((entry (list :status status :path new-p :old-path old-p)))
            (push entry status-entries)
            (puthash new-p entry by-path)))))
    (setq status-entries (nreverse status-entries))
    (dolist (raw (split-string (or numstat-out "") "\n" t))
      (let* ((line (string-trim-right raw "\r"))
             (cols (split-string line "\t")))
        (when (>= (length cols) 3)
          (let ((adds (if (string= (nth 0 cols) "-") 0 (string-to-number (nth 0 cols))))
                (dels (if (string= (nth 1 cols) "-") 0 (string-to-number (nth 1 cols))))
                (raw-path (nth 2 cols)))
            (push (list :adds adds :dels dels :raw-path raw-path) num-entries)))))
    (setq num-entries (nreverse num-entries))
    (let ((idx 0)
          (same-len (= (length num-entries) (length status-entries))))
      (dolist (ne num-entries)
        (let* ((raw-p (plist-get ne :raw-path))
               (st-entry (or (gethash raw-p by-path)
                             (and same-len (nth idx status-entries))))
               (final-path (or (plist-get st-entry :path) raw-p))
               (old-path (plist-get st-entry :old-path))
               (status (or (plist-get st-entry :status) 'modified))
               (is-dirty (and dirty-paths (gethash final-path dirty-paths) t)))
          (push (forge-cp-file-change-create
                 :path final-path
                 :old-path old-path
                 :status status
                 :additions (plist-get ne :adds)
                 :deletions (plist-get ne :dels)
                 :patch nil
                 :dirty is-dirty)
                results))
        (setq idx (1+ idx))))
    (nreverse results)))

(defun forge-cp-git-parse-commit-log (output)
  "Parse unit-separator (0x1f) delimited `git log' OUTPUT into commits.
Expected format: `%H%x1f%h%x1f%ct%x1f%an%x1f%s'."
  (let ((commits nil))
    (dolist (raw (split-string (or output "") "\n" t))
      (let* ((line (string-trim-right raw "\r"))
             (parts (split-string line "\x1f")))
        (when (>= (length parts) 5)
          (let* ((sha (nth 0 parts))
                 (short (nth 1 parts))
                 (epoch-num (string-to-number (nth 2 parts)))
                 (ts (and (> epoch-num 0) (float epoch-num)))
                 (author (nth 3 parts))
                 (subject (mapconcat #'identity (nthcdr 4 parts) " ")))
            (push (forge-cp-commit-create
                   :sha sha
                   :short-sha short
                   :timestamp ts
                   :author author
                   :subject subject
                   :url nil)
                  commits)))))
    (nreverse commits)))

(defun forge-cp-git-resolve-merge-base-async (wt-path callback)
  "Resolve the merge-base commit between WT-PATH's default branch and HEAD.
Checks `origin/HEAD', `origin/main', `origin/master', `main', and `master'.
Invokes CALLBACK with the merge-base SHA (or base ref fallback), or nil."
  (let ((candidates '("origin/HEAD" "origin/main" "origin/master" "main" "master")))
    (cl-labels
        ((try-next (refs)
           (if (null refs)
               (funcall callback nil)
             (let ((ref (car refs)))
               (forge-cp-git--run-async
                (list "-C" wt-path "--no-optional-locks"
                      "rev-parse" "--verify" "--quiet" ref)
                (lambda (code _out)
                  (if (= code 0)
                      (forge-cp-git--run-async
                       (list "-C" wt-path "--no-optional-locks"
                             "merge-base" ref "HEAD")
                       (lambda (mb-code mb-out)
                         (let ((sha (string-trim mb-out)))
                           (if (and (= mb-code 0) (not (string-empty-p sha)))
                               (funcall callback sha)
                             (funcall callback ref)))))
                    (try-next (cdr refs)))))))))
      (try-next candidates))))

(defun forge-cp-git--scan-worktree-metrics-async (wt-path callback)
  "Collect status, HEAD commit epoch, and merge-base shortstat for WT-PATH.
Invokes CALLBACK with a plist of `:dirty', `:ahead', `:behind', `:additions',
`:deletions', `:changed-files', and `:updated-at'."
  (let ((st (list :dirty nil :ahead 0 :behind 0 :untracked 0))
        (head-ts nil)
        (dstat (list :changed-files 0 :additions 0 :deletions 0))
        (remaining 3))
    (cl-flet ((step-done ()
                (setq remaining (1- remaining))
                (when (= remaining 0)
                  (let* ((untracked (or (plist-get st :untracked) 0))
                         (tracked-files (or (plist-get dstat :changed-files) 0))
                         (total-files (+ tracked-files untracked)))
                    (funcall callback
                             (list :dirty (plist-get st :dirty)
                                   :ahead (or (plist-get st :ahead) 0)
                                   :behind (or (plist-get st :behind) 0)
                                   :additions (or (plist-get dstat :additions) 0)
                                   :deletions (or (plist-get dstat :deletions) 0)
                                   :changed-files total-files
                                   :updated-at head-ts))))))
      (forge-cp-git--run-async
       (list "-C" wt-path "--no-optional-locks" "status" "--porcelain=v2" "--branch")
       (lambda (code out)
         (when (= code 0)
           (setq st (forge-cp-git-parse-status-v2 out)))
         (step-done)))
      (forge-cp-git--run-async
       (list "-C" wt-path "--no-optional-locks" "log" "-1" "--format=%ct" "HEAD")
       (lambda (code out)
         (when (= code 0)
           (let ((n (string-to-number (string-trim out))))
             (when (> n 0)
               (setq head-ts (float n)))))
         (step-done)))
      (forge-cp-git-resolve-merge-base-async
       wt-path
       (lambda (base)
         (if (null base)
             (step-done)
           (forge-cp-git--run-async
            (list "-C" wt-path "--no-optional-locks" "diff" "--shortstat" base)
            (lambda (code out)
              (when (= code 0)
                (setq dstat (forge-cp-git-parse-shortstat out)))
              (step-done)))))))))

;;;; Base Repository Discovery

(defun forge-cp-git--discover-repo-dirs ()
  "Return list of absolute paths to base git clone directories.
Scans immediate subdirectories of `forge-cp-repo-directories' that contain
`.git', skipping `forge-cp-worktree-root'."
  (let* ((wt-root (when (and forge-cp-worktree-root
                             (not (string-empty-p forge-cp-worktree-root)))
                    (directory-file-name
                     (file-truename (expand-file-name forge-cp-worktree-root)))))
         (seen (make-hash-table :test 'equal))
         (repos nil))
    (dolist (parent forge-cp-repo-directories)
      (let ((expanded (expand-file-name parent)))
        (when (file-directory-p expanded)
          (dolist (entry (directory-files expanded t "\\`[^.]"))
            (when (file-directory-p entry)
              (let ((true-entry (directory-file-name (file-truename entry))))
                (unless (or (and wt-root (string= true-entry wt-root))
                            (gethash true-entry seen))
                  (when (file-exists-p (expand-file-name ".git" entry))
                    (puthash true-entry t seen)
                    (push (directory-file-name entry) repos)))))))))
    (nreverse repos)))

(defconst forge-cp-git--default-branches '("main" "master")
  "Base branch names skipped for expensive `git status' polling.
Checked-out worktrees on these branches are still indexed as base repos,
but `git status' is only run on non-default feature/story/PR branches so
large `/mnt/c' clones sitting on `main'/`master' do not stall syncs.")

(defun forge-cp-git--scan-single-repo (repo-dir callback)
  "Scan a single base repository REPO-DIR asynchronously.
Invokes CALLBACK with a list of `forge-cp-worktree' structs."
  (let* ((fallback-name (file-name-nondirectory (directory-file-name repo-dir)))
         (repo-name fallback-name)
         (wt-entries nil)
         (local-branches nil)
         (stage1-remaining 3)
         (on-stage1-done
          (lambda ()
            ;; Filter checked-out worktrees with a branch name.
            (let* ((checked-out (cl-remove-if-not
                                 (lambda (e)
                                   (and (not (plist-get e :bare))
                                        (plist-get e :path)
                                        (plist-get e :branch)
                                        (file-directory-p (plist-get e :path))))
                                 wt-entries))
                   (checked-branches (make-hash-table :test 'equal))
                   (to-status nil)
                   (results nil))
              (dolist (e checked-out)
                (let ((wt-path (plist-get e :path))
                      (wt-branch (plist-get e :branch)))
                  (puthash wt-branch t checked-branches)
                  (if (member wt-branch forge-cp-git--default-branches)
                      ;; Fast path: skip `git status' on base main/master clones.
                      (push (forge-cp-worktree-create
                             :repo repo-name
                             :repo-root repo-dir
                             :branch wt-branch
                             :path wt-path
                             :dirty nil
                             :ahead 0
                             :behind 0)
                            results)
                    (push e to-status))))
              (let* ((status-remaining (length to-status))
                     (finish
                      (lambda ()
                        ;; Append branch-only entries for branches not checked out anywhere.
                        (dolist (br local-branches)
                          (unless (gethash br checked-branches)
                            (push (forge-cp-worktree-create
                                   :repo repo-name
                                   :repo-root repo-dir
                                   :branch br
                                   :path nil
                                   :dirty nil
                                   :ahead 0
                                   :behind 0)
                                  results)))
                        (funcall callback (nreverse results)))))
                (if (= status-remaining 0)
                    (funcall finish)
                  (dolist (e to-status)
                    (let ((wt-path (plist-get e :path))
                          (wt-branch (plist-get e :branch)))
                      (forge-cp-git--scan-worktree-metrics-async
                       wt-path
                       (lambda (st)
                         (push (forge-cp-worktree-create
                                :repo repo-name
                                :repo-root repo-dir
                                :branch wt-branch
                                :path wt-path
                                :dirty (plist-get st :dirty)
                                :ahead (or (plist-get st :ahead) 0)
                                :behind (or (plist-get st :behind) 0)
                                :additions (or (plist-get st :additions) 0)
                                :deletions (or (plist-get st :deletions) 0)
                                :changed-files (or (plist-get st :changed-files) 0)
                                :updated-at (plist-get st :updated-at))
                               results)
                         (setq status-remaining (1- status-remaining))
                         (when (= status-remaining 0)
                           (funcall finish))))))))))))
    ;; 1. Origin remote URL
    (forge-cp-git--run-async
     (list "-C" repo-dir "remote" "get-url" "origin")
     (lambda (code out)
       (when (= code 0)
         (when-let* ((parsed (forge-cp-parse-github-remote out)))
           (setq repo-name parsed)))
       (setq stage1-remaining (1- stage1-remaining))
       (when (= stage1-remaining 0)
         (funcall on-stage1-done))))
    ;; 2. Worktree list
    (forge-cp-git--run-async
     (list "-C" repo-dir "worktree" "list" "--porcelain")
     (lambda (code out)
       (when (= code 0)
         (setq wt-entries (forge-cp-git-parse-worktree-porcelain out)))
       (setq stage1-remaining (1- stage1-remaining))
       (when (= stage1-remaining 0)
         (funcall on-stage1-done))))
    ;; 3. Local branches
    (forge-cp-git--run-async
     (list "-C" repo-dir "for-each-ref" "--format=%(refname:short)" "refs/heads/")
     (lambda (code out)
       (when (= code 0)
         (setq local-branches
               (cl-remove-if #'string-empty-p
                             (mapcar #'string-trim
                                     (split-string out "\n" t)))))
       (setq stage1-remaining (1- stage1-remaining))
       (when (= stage1-remaining 0)
         (funcall on-stage1-done))))))

(defun forge-cp-git-scan-async (callback)
  "Scan all configured base repositories asynchronously.
Invokes CALLBACK with a flat list of `forge-cp-worktree' structs."
  (let ((repo-dirs (forge-cp-git--discover-repo-dirs)))
    (if (null repo-dirs)
        (funcall callback nil)
      (let ((remaining (length repo-dirs))
            (all-worktrees nil))
        (dolist (dir repo-dirs)
          (forge-cp-git--scan-single-repo
           dir
           (lambda (wts)
             (setq all-worktrees (nconc all-worktrees wts))
             (setq remaining (1- remaining))
             (when (= remaining 0)
               (funcall callback all-worktrees)))))))))

;;;; Base Repo Index & Worktree Creation

(defun forge-cp-git-list-base-repos (&optional cached-worktrees)
  "Return alist of (REPO-FULL-NAME . BASE-REPO-PATH) for interactive prompts.
Uses CACHED-WORKTREES when available to avoid spawning git synchronously,
falling back to discovered repository directories.  Deduplicates by repo
name, preferring earlier entries in `forge-cp-repo-directories'."
  (let ((by-root (make-hash-table :test 'equal))
        (seen-names (make-hash-table :test 'equal))
        (result nil))
    (dolist (wt cached-worktrees)
      (when (and (forge-cp-worktree-repo-root wt)
                 (forge-cp-worktree-repo wt))
        (puthash (directory-file-name (forge-cp-worktree-repo-root wt))
                 (forge-cp-worktree-repo wt)
                 by-root)))
    (dolist (dir (forge-cp-git--discover-repo-dirs))
      (let* ((norm-dir (directory-file-name dir))
             (repo-name (or (gethash norm-dir by-root)
                            (let* ((out (with-temp-buffer
                                          (when (zerop (call-process
                                                        "git" nil t nil
                                                        "-C" norm-dir
                                                        "remote" "get-url" "origin"))
                                            (buffer-string))))
                                   (parsed (and out (forge-cp-parse-github-remote out))))
                              (or parsed (file-name-nondirectory norm-dir))))))
        (unless (gethash repo-name seen-names)
          (puthash repo-name t seen-names)
          (push (cons repo-name norm-dir) result))))
    (nreverse result)))

(defun forge-cp-git-create-worktree-async (base-repo-path branch-name existing-remote-p callback)
  "Create a managed worktree for BRANCH-NAME from BASE-REPO-PATH asynchronously.
Places the worktree at `<forge-cp-worktree-root>/<repo-short>/<slug>'.
When EXISTING-REMOTE-P is non-nil, fetches `origin BRANCH-NAME' first.
Invokes CALLBACK with (OK-P PATH-OR-ERROR)."
  (let* ((repo-short (file-name-nondirectory (directory-file-name base-repo-path)))
         (slug (forge-cp-worktree-slug branch-name))
         (parent-dir (expand-file-name repo-short
                                       (expand-file-name forge-cp-worktree-root)))
         (target-path (expand-file-name slug parent-dir)))
    (make-directory parent-dir t)
    (cl-labels
        ((do-add (args)
           (forge-cp-git--run-async
            args
            (lambda (code out)
              (if (= code 0)
                  (funcall callback t target-path)
                (funcall callback nil (string-trim out))))))
         (add-local-or-new ()
           ;; Check if local branch already exists.
           (forge-cp-git--run-async
            (list "-C" base-repo-path "show-ref" "--verify" "--quiet"
                  (concat "refs/heads/" branch-name))
            (lambda (code _out)
              (if (= code 0)
                  (do-add (list "-C" base-repo-path "worktree" "add"
                                target-path branch-name))
                (if existing-remote-p
                    (do-add (list "-C" base-repo-path "worktree" "add"
                                  "-b" branch-name target-path
                                  (concat "origin/" branch-name)))
                  (do-add (list "-C" base-repo-path "worktree" "add"
                                "-b" branch-name target-path))))))))
      (if (file-directory-p target-path)
          (funcall callback t target-path)
        (if existing-remote-p
            (forge-cp-git--run-async
             (list "-C" base-repo-path "fetch" "origin"
                   (format "%s:refs/remotes/origin/%s" branch-name branch-name))
             (lambda (code out)
               (if (= code 0)
                   (add-local-or-new)
                 (funcall callback nil
                          (format "git fetch origin %s failed: %s"
                                  branch-name (string-trim out))))))
          (add-local-or-new))))))

(defun forge-cp-git--count-file-lines (abs-path)
  "Count lines in small text file ABS-PATH (up to 128KB), returning integer."
  (condition-case nil
      (let ((attrs (file-attributes abs-path)))
        (if (or (null attrs)
                (file-directory-p abs-path)
                (> (or (file-attribute-size attrs) 0) 131072))
            0
          (with-temp-buffer
            (insert-file-contents abs-path nil 0 131072)
            (count-lines (point-min) (point-max)))))
    (error 0)))

(defun forge-cp-git-fetch-branch-details-async (wt-path callback)
  "Fetch changed files and commits vs merge-base for WT-PATH asynchronously.
Invokes CALLBACK with `(:ok BOOL :files LIST :commits LIST :merge-base STR)'."
  (forge-cp-git-resolve-merge-base-async
   wt-path
   (lambda (base)
     (let ((diff-ref (or base "HEAD"))
           (log-range (if base (format "%s..HEAD" base) "HEAD"))
           (numstat-out "")
           (namestatus-out "")
           (porcelain-out "")
           (log-out "")
           (remaining 4))
       (cl-flet ((done-one ()
                   (setq remaining (1- remaining))
                   (when (= remaining 0)
                     (let* ((dirty-info (forge-cp-git-parse-porcelain-v1-dirty porcelain-out))
                            (dirty-map (plist-get dirty-info :dirty-paths))
                            (untracked (plist-get dirty-info :untracked-paths))
                            (tracked-files (forge-cp-git-parse-numstat-and-status
                                            numstat-out namestatus-out dirty-map))
                            (tracked-seen (make-hash-table :test 'equal))
                            (extra-untracked nil)
                            (commits (forge-cp-git-parse-commit-log log-out)))
                       (dolist (fc tracked-files)
                         (puthash (forge-cp-file-change-path fc) t tracked-seen))
                       (dolist (upath (seq-take untracked 25))
                         (unless (gethash upath tracked-seen)
                           (let ((lines (forge-cp-git--count-file-lines
                                         (expand-file-name upath wt-path))))
                             (push (forge-cp-file-change-create
                                    :path upath
                                    :old-path nil
                                    :status 'added
                                    :additions lines
                                    :deletions 0
                                    :patch nil
                                    :dirty t)
                                   extra-untracked))))
                       (funcall callback
                                (list :ok t
                                      :files (append tracked-files (nreverse extra-untracked))
                                      :commits commits
                                      :merge-base base))))))
         (forge-cp-git--run-async
          (list "-C" wt-path "--no-optional-locks" "diff" "--numstat" "-M" diff-ref)
          (lambda (code out)
            (when (= code 0) (setq numstat-out out))
            (done-one)))
         (forge-cp-git--run-async
          (list "-C" wt-path "--no-optional-locks" "diff" "--name-status" "-M" diff-ref)
          (lambda (code out)
            (when (= code 0) (setq namestatus-out out))
            (done-one)))
         (forge-cp-git--run-async
          (list "-C" wt-path "--no-optional-locks" "status" "--porcelain=v1" "-uall")
          (lambda (code out)
            (when (= code 0) (setq porcelain-out out))
            (done-one)))
         (forge-cp-git--run-async
          (list "-C" wt-path "--no-optional-locks"
                "log" "-n" "30" "--format=%H%x1f%h%x1f%ct%x1f%an%x1f%s" log-range)
          (lambda (code out)
            (when (= code 0) (setq log-out out))
            (done-one))))))))

(provide 'forge-cp-git)
;;; forge-cp-git.el ends here
