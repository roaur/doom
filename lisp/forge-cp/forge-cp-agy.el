;;; forge-cp-agy.el --- Issue picker, quick-create & Antigravity Desktop dispatch -*- lexical-binding: t; -*-

;; Author: Roman
;; Keywords: git, tools, vc

;;; Commentary:
;; Cross-repo GitHub issue discovery, quick issue creation, worktree
;; orchestration, prompt assembly, and Antigravity Desktop 2.0 dispatch via
;; the `forge-cp-bridge' sidecar spool directory.
;;
;; Structured with a clean separation between issue/worktree/prompt assembly
;; and the Antigravity sidecar transport (`forge-cp-agy-dispatch-fn') so
;; additional agent backends can be plugged in later without touching the UI.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'url-util)
(require 'forge-cp-core)
(require 'forge-cp-git)
(require 'forge-cp-github)
(require 'forge-cp-ui)
(require 'forge-cp-inspect)

;;;; Constants & Testable Overrides

(defconst forge-cp-agy-mode-specs
  '((plan      :slash "/plan"     :label "Plan first (/plan)")
    (grill     :slash "/grill-me" :label "Interview first (/grill-me)")
    (boost     :slash "/boost"    :label "Deep plan & verify (/boost)")
    (implement :slash nil         :label "Implement directly")
    (context   :slash nil         :label "Context only"))
  "Supported dispatch workflow modes and their Antigravity slash prefixes.")

(defconst forge-cp-agy--create-new-label
  "+ Create new issue..."
  "Sentinel candidate label at top of the cross-repo issue picker.")

(defvar forge-cp-agy--session nil
  "Active dispatch session plist driving `forge-cp-agy-dispatch-menu'.")

(defvar forge-cp-agy-dispatch-fn nil
  "Optional override `(fn payload callback)' for testing or alternate backends.")

(defvar forge-cp-agy-fetch-issues-fn nil
  "Optional override `(fn repos callback)' for testing issue picker fetches.")

(defvar forge-cp-agy-fetch-issue-details-fn nil
  "Optional override `(fn repo number callback)' for testing comment fetches.")

(defvar forge-cp-agy-create-issue-fn nil
  "Optional override `(fn repo title body callback)' for testing issue creation.")

(defvar forge-cp-agy-create-worktree-fn nil
  "Optional override `(fn base-repo branch existing-remote-p callback)' for tests.")

;;;; Path & Antigravity Project Resolution

(defun forge-cp-agy-wsl-to-windows-path (path)
  "Convert WSL PATH to a Windows path suitable for Antigravity Desktop.
Converts `/mnt/<drive>/...' to `<DRIVE>:\\...' and native Linux paths to
`\\\\wsl.localhost\\<distro>\\...'."
  (when (and (stringp path) (not (string-empty-p path)))
    (let* ((expanded (condition-case nil
                         (file-truename (expand-file-name path))
                       (error (expand-file-name path))))
           (clean (directory-file-name expanded)))
      (cond
       ((string-match "\\`/mnt/\\([A-Za-z]\\)\\(?:/\\(.*\\)\\)?\\'" clean)
        (let ((drive (upcase (match-string 1 clean)))
              (rest (or (match-string 2 clean) "")))
          (if (string-empty-p rest)
              (format "%s:\\" drive)
            (format "%s:\\%s" drive (replace-regexp-in-string "/" "\\\\" rest)))))
       ((string-prefix-p "/" clean)
        (let ((distro (or (getenv "WSL_DISTRO_NAME") "Ubuntu-26.04")))
          (format "\\\\wsl.localhost\\%s%s"
                  distro
                  (replace-regexp-in-string "/" "\\\\" clean))))
       (t clean)))))

(defun forge-cp-agy-folder-uri-to-wsl-path (uri)
  "Convert an Antigravity `folderUri' URI into a normalized WSL path key, or nil."
  (when (and (stringp uri) (not (string-empty-p uri)))
    (let ((decoded (url-unhex-string (string-trim uri))))
      (cond
       ;; Windows drive URI: file:///c:/Users/roman/git/repo
       ((string-match "\\`file:///\\([A-Za-z]\\):/\\(.*\\)\\'" decoded)
        (let* ((drive (downcase (match-string 1 decoded)))
               (rest (directory-file-name (match-string 2 decoded)))
               (wsl (if (string-empty-p rest)
                        (format "/mnt/%s" drive)
                      (format "/mnt/%s/%s" drive rest))))
          (forge-cp-ui--normalize-path-key wsl)))
       ;; WSL UNC URI: file://wsl.localhost/Ubuntu-26.04/home/roman/.config/doom
       ((string-match "\\`file://\\(?:wsl\\.localhost\\|wsl\\$\\)/[^/]+\\(/.*\\)\\'" decoded)
        (forge-cp-ui--normalize-path-key (match-string 1 decoded)))
       ;; Generic file:///path
       ((string-match "\\`file://\\(/.*\\)\\'" decoded)
        (forge-cp-ui--normalize-path-key (match-string 1 decoded)))
       (t nil)))))

(defun forge-cp-agy--extract-project-uris (parsed)
  "Extract all `folderUri' strings from a parsed Antigravity project JSON alist."
  (let ((uris nil))
    (cl-labels ((walk (node)
                  (cond
                   ((and (consp node) (eq (car node) 'folderUri) (stringp (cdr node)))
                    (push (cdr node) uris))
                   ((consp node)
                    (walk (car node))
                    (walk (cdr node))))))
      (walk parsed))
    (nreverse uris)))

(defun forge-cp-agy-load-projects (&optional projects-dir)
  "Load registered Antigravity Desktop projects from PROJECTS-DIR.
Returns a list of plists `(:id ID :name NAME :paths (WSL-PATH-KEY ...))'."
  (let ((dir (or projects-dir forge-cp-antigravity-projects-dir))
        (projects nil))
    (when (and (stringp dir) (file-directory-p dir))
      (dolist (file (directory-files dir t "\\.json\\'"))
        (ignore-errors
          (let* ((raw (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string)))
                 (parsed (json-parse-string raw
                                            :object-type 'alist
                                            :array-type 'list
                                            :null-object nil
                                            :false-object nil))
                 (id (alist-get 'id parsed))
                 (name (or (alist-get 'name parsed) id))
                 (uris (forge-cp-agy--extract-project-uris parsed))
                 (paths (delq nil (mapcar #'forge-cp-agy-folder-uri-to-wsl-path uris))))
            (when (and (stringp id) (not (string-empty-p id)) paths)
              (push (list :id id :name name :paths paths) projects))))))
    (nreverse projects)))

(defun forge-cp-agy-resolve-project (base-repo-path &optional projects)
  "Resolve Antigravity Desktop project for BASE-REPO-PATH from PROJECTS.
Returns plist `(:project-id ID :project-name NAME :fallback-p BOOL :note STR)'."
  (let* ((proj-list (or projects (forge-cp-agy-load-projects)))
         (target (and base-repo-path
                      (forge-cp-ui--normalize-path-key base-repo-path)))
         (exact nil)
         (best-umbrella nil)
         (best-len -1))
    (when target
      (dolist (p proj-list)
        (dolist (ppath (plist-get p :paths))
          (cond
           ((string= target ppath)
            (setq exact p))
           ((and (string-prefix-p (concat ppath "/") target)
                 (> (length ppath) best-len))
            (setq best-umbrella p
                  best-len (length ppath)))))))
    (cond
     (exact
      (list :project-id (plist-get exact :id)
            :project-name (plist-get exact :name)
            :fallback-p nil
            :note nil))
     (best-umbrella
      (list :project-id (plist-get best-umbrella :id)
            :project-name (plist-get best-umbrella :name)
            :fallback-p t
            :note (format "Repo not registered as an Antigravity project; using umbrella project `%s'"
                          (plist-get best-umbrella :name))))
     (t
      (list :project-id nil
            :project-name nil
            :fallback-p t
            :note "Repo not registered in Antigravity Desktop; launching project-less conversation")))))

;;;; Model & Prompt Assembly (Agent-Agnostic Brief + Antigravity Formatting)

(defun forge-cp-agy-model-id-for-label (label)
  "Resolve model ID string for display LABEL via `forge-cp-antigravity-models'."
  (or (cdr (assoc label forge-cp-antigravity-models))
      (and (stringp label) (not (string-empty-p label)) label)
      (cdar forge-cp-antigravity-models)
      "gemini-4-neon-high"))

(defun forge-cp-agy--mode-plist (mode)
  "Return metadata plist for dispatch MODE symbol."
  (or (cdr (assq mode forge-cp-agy-mode-specs))
      (cdr (assq 'plan forge-cp-agy-mode-specs))))

(defun forge-cp-agy-build-prompt (ticket &rest args)
  "Build the Antigravity dispatch prompt for `forge-cp-ticket' TICKET.
Supported keyword ARGS:
  `:mode'           Symbol: `plan', `grill', `boost', `implement', or `context'.
  `:worktree-path'  WSL path to dedicated git worktree, or nil.
  `:base-repo-path' WSL path to base git clone, or nil.
  `:branch'         Target git branch name, or nil.
  `:body'           Optional override issue Markdown body.
  `:labels'         Optional list of label strings.
  `:comments'       Optional list of `forge-cp-comment' structs."
  (let* ((mode (or (plist-get args :mode) forge-cp-antigravity-default-mode 'plan))
         (mode-meta (forge-cp-agy--mode-plist mode))
         (slash (plist-get mode-meta :slash))
         (wt-path (plist-get args :worktree-path))
         (base-path (plist-get args :base-repo-path))
         (branch (plist-get args :branch))
         (id (or (forge-cp-ticket-id ticket) (forge-cp-ticket-short-id ticket) "issue"))
         (title (or (forge-cp-ticket-title ticket) ""))
         (url (forge-cp-ticket-url ticket))
         (labels (or (plist-get args :labels) (forge-cp-ticket-labels ticket)))
         (raw-body (or (plist-get args :body) (forge-cp-ticket-body ticket) ""))
         (body (string-trim raw-body))
         (comments (plist-get args :comments))
         (win-wt (and wt-path (forge-cp-agy-wsl-to-windows-path wt-path)))
         (win-base (and base-path (forge-cp-agy-wsl-to-windows-path base-path)))
         (lead
          (pcase mode
            ('plan
             (format "%s Work on GitHub issue %s: %s" slash id title))
            ('grill
             (format "%s Interview me to clarify requirements and design decisions for GitHub issue %s: %s"
                     slash id title))
            ('boost
             (format "%s Thoroughly plan, implement, and verify GitHub issue %s: %s"
                     slash id title))
            ('implement
             (format "Implement GitHub issue %s: %s" id title))
            (_
             (format "Context for GitHub issue %s: %s" id title))))
         (lines (list "" lead)))
    ;; Metadata block
    (push (format "## Issue: %s" id) lines)
    (push (format "- **Title:** %s" title) lines)
    (when (and (stringp url) (not (string-empty-p url)))
      (push (format "- **URL:** %s" url) lines))
    (when labels
      (push (format "- **Labels:** %s" (string-join labels ", ")) lines))
    (push "" lines)
    ;; Workspace & git instructions
    (push "## Workspace & Git Instructions" lines)
    (if wt-path
        (progn
          (push (format "- **Worktree (Windows):** `%s`" win-wt) lines)
          (push (format "- **Worktree (WSL):** `%s`" wt-path) lines)
          (when (and (stringp branch) (not (string-empty-p branch)))
            (push (format "- **Branch:** `%s`" branch) lines))
          (push (format "- Work **exclusively** inside this git worktree directory%s."
                        (if win-base
                            (format " — do **not** modify the base clone at `%s`" win-base)
                          ""))
                lines)
          (pcase mode
            ('context
             (push "- Wait for my instructions before making edits." lines))
            (_
             (push "- Keep all edits local in this worktree (run relevant tests when implementing, and do **not** push or open a PR unless I ask) so I can review changes in `forge-cp`."
                   lines))))
      (when win-base
        (push (format "- **Repository (Windows):** `%s`" win-base) lines)
        (push (format "- **Repository (WSL):** `%s`" base-path) lines))
      (push "- No dedicated worktree was created yet; focus on analysis/planning first and do not modify files or push until confirmed."
            lines))
    (push "" lines)
    ;; Description
    (push "## Description" lines)
    (push (if (string-empty-p body) "(no description provided)" body) lines)
    ;; Comments
    (when comments
      (push "" lines)
      (push (format "## Issue Comments (%d)" (length comments)) lines)
      (dolist (cm comments)
        (let ((author (or (forge-cp-comment-author cm) "user"))
              (cbody (string-trim (or (forge-cp-comment-body cm) ""))))
          (unless (string-empty-p cbody)
            (push "" lines)
            (push (format "### @%s" author) lines)
            (push cbody lines)))))
    (mapconcat #'identity (nreverse lines) "\n")))

;;;; Sidecar Spool Transport

(defun forge-cp-agy--bridge-status (&optional queue-dir)
  "Read `_bridge_status.json' heartbeat from QUEUE-DIR, or return nil."
  (let* ((qdir (or queue-dir forge-cp-antigravity-queue-dir))
         (hb-file (and (stringp qdir)
                       (expand-file-name "_bridge_status.json" qdir))))
    (when (and hb-file (file-readable-p hb-file))
      (ignore-errors
        (let* ((raw (with-temp-buffer
                      (insert-file-contents hb-file)
                      (buffer-string)))
               (parsed (json-parse-string raw
                                          :object-type 'alist
                                          :array-type 'list
                                          :null-object nil
                                          :false-object nil))
               (updated (or (alist-get 'updatedAt parsed) 0.0)))
          (list :alive (<= (- (float-time) updated) 60.0)
                :pid (alist-get 'pid parsed)
                :updated-at updated))))))

(defun forge-cp-agy--make-request-id ()
  "Generate a filesystem-safe unique request ID."
  (format "req-%d-%06x"
          (floor (* 1000.0 (float-time)))
          (random #x1000000)))

(defun forge-cp-agy-serialize-request (payload)
  "Serialize dispatch PAYLOAD plist to a JSON string for `forge-cp-bridge'."
  (let ((alist nil))
    (when-let* ((v (plist-get payload :request-id)))
      (push (cons 'requestId v) alist))
    (when-let* ((v (plist-get payload :project-id)))
      (push (cons 'projectId v) alist))
    (when-let* ((v (plist-get payload :model)))
      (push (cons 'model v) alist))
    (when-let* ((v (plist-get payload :title)))
      (push (cons 'title v) alist))
    (when-let* ((v (plist-get payload :prompt)))
      (push (cons 'prompt v) alist))
    (when-let* ((v (plist-get payload :worktree-path)))
      (push (cons 'worktreePath v) alist))
    (when-let* ((v (plist-get payload :repo)))
      (push (cons 'repo v) alist))
    (when-let* ((v (plist-get payload :issue-id)))
      (push (cons 'issueId v) alist))
    (when-let* ((v (plist-get payload :tags)))
      (push (cons 'tags (vconcat v)) alist))
    (json-serialize (nreverse alist))))

(defun forge-cp-agy-enqueue-request (payload callback &optional queue-dir)
  "Write dispatch PAYLOAD to QUEUE-DIR and poll asynchronously for the result.
Invokes CALLBACK with `(OK-P RESULT-PLIST-OR-ERROR-STR)'."
  (if (functionp forge-cp-agy-dispatch-fn)
      (funcall forge-cp-agy-dispatch-fn payload callback)
    (let* ((qdir (expand-file-name (or queue-dir forge-cp-antigravity-queue-dir)))
           (req-id (or (plist-get payload :request-id) (forge-cp-agy--make-request-id)))
           (full-payload (plist-put (copy-sequence payload) :request-id req-id))
           (json-str (forge-cp-agy-serialize-request full-payload))
           (tmp-file (expand-file-name (format ".tmp-%s.json" req-id) qdir))
           (req-file (expand-file-name (format "%s.req.json" req-id) qdir))
           (res-file (expand-file-name (format "%s.result.json" req-id) qdir))
           (deadline (+ (float-time)
                        (max 5 (or forge-cp-antigravity-dispatch-timeout-seconds 25))))
           (timer nil)
           (done nil))
      (condition-case err
          (progn
            (make-directory qdir t)
            (let ((coding-system-for-write 'utf-8-unix))
              (with-temp-file tmp-file
                (insert json-str)))
            (rename-file tmp-file req-file t)
            (setq timer
                  (run-with-timer
                   0.25 0.25
                   (lambda ()
                     (unless done
                       (cond
                        ((file-exists-p res-file)
                         (setq done t)
                         (when (timerp timer) (cancel-timer timer))
                         (let ((parsed
                                (condition-case perr
                                    (with-temp-buffer
                                      (insert-file-contents res-file)
                                      (json-parse-string (buffer-string)
                                                         :object-type 'alist
                                                         :array-type 'list
                                                         :null-object nil
                                                         :false-object nil))
                                  (error
                                   `((ok . nil)
                                     (error . ,(format "Failed to parse bridge result: %s"
                                                       (error-message-string perr))))))))
                           (ignore-errors (delete-file res-file))
                           (if (alist-get 'ok parsed)
                               (funcall callback t
                                        (list :conversation-id (alist-get 'conversationId parsed)
                                              :project-id (alist-get 'projectId parsed)
                                              :model (alist-get 'model parsed)
                                              :title (alist-get 'title parsed)))
                             (funcall callback nil
                                      (or (alist-get 'error parsed)
                                          "Antigravity bridge returned an error")))))
                        ((>= (float-time) deadline)
                         (setq done t)
                         (when (timerp timer) (cancel-timer timer))
                         (ignore-errors (delete-file req-file))
                         (funcall callback nil
                                  "Timed out waiting for `forge-cp-bridge' sidecar — restart Antigravity Desktop if you just enabled it"))))))))
        (error
         (ignore-errors (delete-file tmp-file))
         (funcall callback nil
                  (format "Failed to enqueue Antigravity dispatch: %s"
                          (error-message-string err))))))))

;;;; Worktree & Context Discovery Helpers

(defun forge-cp-agy--cached-worktrees ()
  "Return cached worktrees from `*forge-control-plane*', or nil."
  (when-let* ((buf (get-buffer forge-cp-buffer-name)))
    (when (buffer-live-p buf)
      (buffer-local-value 'forge-cp-ui--cached-worktrees buf))))

(defun forge-cp-agy--find-existing-worktree (ticket &optional cr)
  "Find an existing checked-out `(WT-PATH . BRANCH)' for TICKET or CR, or nil."
  (or
   (when-let* ((wt (and cr (forge-cp-cr-worktree cr)))
               (p (forge-cp-worktree-path wt)))
     (when (file-directory-p p)
       (cons p (or (forge-cp-worktree-branch wt) (forge-cp-cr-branch cr)))))
   (cl-loop for item in (and ticket (forge-cp-ticket-crs ticket))
            for wt = (forge-cp-cr-worktree item)
            for p = (and wt (forge-cp-worktree-path wt))
            when (and p (file-directory-p p))
            return (cons p (or (forge-cp-worktree-branch wt)
                               (forge-cp-cr-branch item))))
   (when (and ticket (forge-cp-ticket-id ticket))
     (let ((tid (forge-cp-ticket-id ticket)))
       (cl-loop for wt in (forge-cp-agy--cached-worktrees)
                for p = (forge-cp-worktree-path wt)
                for br = (forge-cp-worktree-branch wt)
                when (and p (file-directory-p p) br
                          (equal tid (forge-cp-extract-branch-ticket-id
                                      br (forge-cp-worktree-repo wt)
                                      (list ticket))))
                return (cons p br))))))

(defun forge-cp-agy--default-slug-for-ticket (ticket)
  "Compute a clean default branch slug for TICKET."
  (forge-cp-worktree-slug
   (downcase (truncate-string-to-width
              (or (and ticket (forge-cp-ticket-title ticket)) "work")
              32 nil nil nil))))

(defun forge-cp-agy--build-session (ticket &optional cr)
  "Build initial dispatch session plist for TICKET and optional CR."
  (let* ((repos (forge-cp-git-list-base-repos (forge-cp-agy--cached-worktrees)))
         (repo-name (or (and cr (forge-cp-cr-repo cr))
                        (and ticket (forge-cp-ticket-repo ticket))))
         (base-path (cdr (assoc repo-name repos)))
         (existing (forge-cp-agy--find-existing-worktree ticket cr))
         (project-info (forge-cp-agy-resolve-project base-path)))
    (list :ticket ticket
          :repo repo-name
          :base-repo-path base-path
          :existing-worktree-path (car existing)
          :existing-branch (cdr existing)
          :use-worktree (if base-path t nil)
          :branch-slug (forge-cp-agy--default-slug-for-ticket ticket)
          :mode (or forge-cp-antigravity-default-mode 'plan)
          :model-label (or forge-cp-antigravity-default-model
                           (caar forge-cp-antigravity-models)
                           "Neon (High)")
          :include-comments t
          :project-info project-info)))

(defun forge-cp-agy--session-target-branch (session)
  "Return the git branch name that SESSION will use."
  (or (plist-get session :existing-branch)
      (forge-cp-format-branch-for-ticket
       (plist-get session :ticket)
       (plist-get session :repo)
       (or (plist-get session :branch-slug) "work"))))

;;;; Dispatch Execution Pipeline

(defun forge-cp-agy--execute-dispatch (session &optional custom-prompt)
  "Execute worktree setup, issue detail fetch, and sidecar dispatch for SESSION.
When CUSTOM-PROMPT is non-nil, sends it verbatim instead of regenerating."
  (let* ((ticket (plist-get session :ticket))
         (repo (or (plist-get session :repo) (forge-cp-ticket-repo ticket)))
         (num (forge-cp-ticket-number ticket))
         (base-path (plist-get session :base-repo-path))
         (use-wt (and (plist-get session :use-worktree) base-path))
         (existing-wt (plist-get session :existing-worktree-path))
         (branch (forge-cp-agy--session-target-branch session))
         (mode (plist-get session :mode))
         (model-label (plist-get session :model-label))
         (model-id (forge-cp-agy-model-id-for-label model-label))
         (include-comments (and (not custom-prompt)
                                (plist-get session :include-comments)))
         (proj-info (plist-get session :project-info))
         (project-id (plist-get proj-info :project-id))
         (fallback-note (plist-get proj-info :note))
         (title (format "%s: %s"
                        (or (forge-cp-ticket-short-id ticket) "issue")
                        (truncate-string-to-width
                         (or (forge-cp-ticket-title ticket) "") 64 nil nil "…")))
         (need-wt-create (and use-wt (not existing-wt)))
         (need-details (and include-comments repo (integerp num)))
         (wt-done (not need-wt-create))
         (details-done (not need-details))
         (resolved-wt (if use-wt existing-wt nil))
         (fetched-details nil)
         (sent nil)
         (failed nil))
    (let ((hb (forge-cp-agy--bridge-status)))
      (when (and (null forge-cp-agy-dispatch-fn)
                 (or (null hb) (not (plist-get hb :alive))))
        (message "forge-cp: warning — `forge-cp-bridge' heartbeat not seen yet; dispatching anyway...")))
    (cl-labels
        ((maybe-send ()
           (when (and (not sent) (not failed) wt-done details-done)
             (setq sent t)
             (let* ((prompt
                     (or custom-prompt
                         (forge-cp-agy-build-prompt
                          ticket
                          :mode mode
                          :worktree-path resolved-wt
                          :base-repo-path base-path
                          :branch (when resolved-wt branch)
                          :body (and fetched-details (plist-get fetched-details :ok)
                                     (plist-get fetched-details :body))
                          :labels (and fetched-details (plist-get fetched-details :ok)
                                       (plist-get fetched-details :labels))
                          :comments (and fetched-details (plist-get fetched-details :ok)
                                         (plist-get fetched-details :comments)))))
                    (payload (list :project-id project-id
                                   :model model-id
                                   :title title
                                   :prompt prompt
                                   :worktree-path resolved-wt
                                   :repo repo
                                   :issue-id (forge-cp-ticket-id ticket)
                                   :tags '("forge-cp"))))
               (message "forge-cp: sending %s to Antigravity (%s)..."
                        (forge-cp-ticket-short-id ticket) model-label)
               (forge-cp-agy-enqueue-request
                payload
                (lambda (ok res-or-err)
                  (if (not ok)
                      (message "forge-cp: Antigravity dispatch failed: %s" res-or-err)
                    (let ((cid (plist-get res-or-err :conversation-id)))
                      (message "forge-cp: started Antigravity [%s] for %s (%s)%s"
                               model-label
                               (forge-cp-ticket-short-id ticket)
                               (if (and cid (not (string-empty-p cid)))
                                   (truncate-string-to-width cid 8 nil nil nil)
                                 "ok")
                               (if fallback-note (concat " — " fallback-note) ""))
                      (forge-cp-ui-poll-antigravity-states)
                      (when (functionp forge-cp-ui-refresh-fn)
                        (funcall forge-cp-ui-refresh-fn t))))))))))
      ;; 1. Optionally create managed worktree.
      (when need-wt-create
        (message "forge-cp: creating worktree %s in %s..." branch repo)
        (let ((wt-fn (or forge-cp-agy-create-worktree-fn
                         #'forge-cp-git-create-worktree-async)))
          (funcall
           wt-fn base-path branch nil
           (lambda (ok path-or-err)
             (if (not ok)
                 (progn
                   (setq failed t)
                   (message "forge-cp: worktree creation failed: %s" path-or-err))
               (setq resolved-wt path-or-err
                     wt-done t)
               (when (functionp forge-cp-ui-add-worktree-fn)
                 (funcall forge-cp-ui-add-worktree-fn
                          (forge-cp-worktree-create
                           :repo repo
                           :repo-root base-path
                           :branch branch
                           :path path-or-err
                           :dirty nil
                           :ahead 0
                           :behind 0)))
               (maybe-send))))))
      ;; 2. Optionally fetch full issue body & comments.
      (when need-details
        (let ((fetch-fn (or forge-cp-agy-fetch-issue-details-fn
                            #'forge-cp-github-fetch-issue-details-async)))
          (funcall
           fetch-fn repo num
           (lambda (res)
             (setq fetched-details res
                   details-done t)
             (maybe-send)))))
      ;; 3. If neither async pre-step was required, send immediately.
      (maybe-send))))

;;;; Dispatch Transient Menu

(defun forge-cp-agy--header-description ()
  "Render dynamic header summary for `forge-cp-agy-dispatch-menu'."
  (let* ((s forge-cp-agy--session)
         (tkt (plist-get s :ticket))
         (id (or (and tkt (forge-cp-ticket-id tkt)) "(none)"))
         (title (or (and tkt (forge-cp-ticket-title tkt)) ""))
         (proj (plist-get s :project-info))
         (proj-str (cond
                    ((and proj (plist-get proj :project-name)
                          (not (plist-get proj :fallback-p)))
                     (propertize (plist-get proj :project-name) 'face 'forge-cp-ci-pass))
                    ((and proj (plist-get proj :project-name))
                     (propertize (format "%s (umbrella fallback)" (plist-get proj :project-name))
                                 'face 'forge-cp-notice))
                    (t
                     (propertize "project-less fallback" 'face 'forge-cp-notice))))
         (wt-str (cond
                  ((not (plist-get s :use-worktree))
                   (propertize "OFF (base repo)" 'face 'forge-cp-header-meta))
                  ((plist-get s :existing-worktree-path)
                   (propertize (format "reuse %s" (plist-get s :existing-branch))
                               'face 'forge-cp-ci-pass))
                  (t
                   (propertize (format "create %s" (forge-cp-agy--session-target-branch s))
                               'face 'forge-cp-branch)))))
    (concat
     (propertize " Antigravity Dispatch\n" 'face 'forge-cp-header-title)
     (format "  Issue:    %s — %s\n"
             (propertize id 'face 'forge-cp-ticket-id)
             (truncate-string-to-width title 72 nil nil "…"))
     (format "  Project:  %s\n" proj-str)
     (format "  Worktree: %s" wt-str))))

(defun forge-cp-agy--mode-desc ()
  "Dynamic label for the Mode suffix."
  (let* ((mode (plist-get forge-cp-agy--session :mode))
         (label (plist-get (forge-cp-agy--mode-plist mode) :label)))
    (format "Mode: %s" (propertize (or label "plan") 'face 'forge-cp-ticket-status-active))))

(defun forge-cp-agy--model-desc ()
  "Dynamic label for the Model suffix."
  (let ((label (or (plist-get forge-cp-agy--session :model-label) "Neon (High)")))
    (format "Model: %s" (propertize label 'face 'forge-cp-ticket-status-active))))

(defun forge-cp-agy--wt-desc ()
  "Dynamic label for the Worktree toggle suffix."
  (let ((on (plist-get forge-cp-agy--session :use-worktree))
        (has-base (plist-get forge-cp-agy--session :base-repo-path)))
    (format "Worktree: %s"
            (cond
             ((not has-base) (propertize "N/A (no local clone)" 'face 'forge-cp-header-meta))
             (on (propertize "ON" 'face 'forge-cp-ci-pass))
             (t (propertize "OFF (plan-only)" 'face 'forge-cp-header-meta))))))

(defun forge-cp-agy--branch-desc ()
  "Dynamic label for the Branch slug suffix."
  (format "Branch: %s"
          (propertize (or (forge-cp-agy--session-target-branch forge-cp-agy--session) "-")
                      'face 'forge-cp-branch)))

(defun forge-cp-agy--comments-desc ()
  "Dynamic label for the Comments toggle suffix."
  (let ((on (plist-get forge-cp-agy--session :include-comments)))
    (format "Include comments: %s"
            (if on
                (propertize "ON" 'face 'forge-cp-ci-pass)
              (propertize "OFF" 'face 'forge-cp-header-meta)))))

(defun forge-cp-agy-menu-pick-mode ()
  "Pick workflow mode for the current Antigravity dispatch."
  (interactive)
  (let* ((choices (mapcar (lambda (spec)
                            (cons (plist-get (cdr spec) :label) (car spec)))
                          forge-cp-agy-mode-specs))
         (picked (completing-read "Dispatch mode: " (mapcar #'car choices) nil t))
         (sym (cdr (assoc picked choices))))
    (when sym
      (setq forge-cp-agy--session
            (plist-put forge-cp-agy--session :mode sym)))))

(defun forge-cp-agy-menu-pick-model ()
  "Pick Antigravity model & thinking effort for the current dispatch."
  (interactive)
  (let* ((labels (mapcar #'car forge-cp-antigravity-models))
         (cur (plist-get forge-cp-agy--session :model-label))
         (picked (completing-read "Model & effort: " labels nil nil nil nil cur)))
    (unless (string-empty-p (string-trim picked))
      (setq forge-cp-agy--session
            (plist-put forge-cp-agy--session :model-label (string-trim picked))))))

(defun forge-cp-agy-menu-toggle-worktree ()
  "Toggle managed worktree creation ON/OFF."
  (interactive)
  (unless (plist-get forge-cp-agy--session :base-repo-path)
    (user-error "No local clone found for %s"
                (or (plist-get forge-cp-agy--session :repo) "this repo")))
  (setq forge-cp-agy--session
        (plist-put forge-cp-agy--session
                   :use-worktree
                   (not (plist-get forge-cp-agy--session :use-worktree)))))

(defun forge-cp-agy-menu-edit-slug ()
  "Edit branch slug for a new worktree."
  (interactive)
  (when (plist-get forge-cp-agy--session :existing-worktree-path)
    (user-error "Reusing existing worktree on branch `%s'"
                (plist-get forge-cp-agy--session :existing-branch)))
  (let ((slug (read-string "Branch slug: "
                           (or (plist-get forge-cp-agy--session :branch-slug) "work"))))
    (unless (string-empty-p (string-trim slug))
      (setq forge-cp-agy--session
            (plist-put forge-cp-agy--session :branch-slug (forge-cp-worktree-slug slug))))))

(defun forge-cp-agy-menu-toggle-comments ()
  "Toggle including GitHub issue comments in the prompt."
  (interactive)
  (setq forge-cp-agy--session
        (plist-put forge-cp-agy--session
                   :include-comments
                   (not (plist-get forge-cp-agy--session :include-comments)))))

(defun forge-cp-agy-menu-send ()
  "Dispatch the configured session to Antigravity Desktop."
  (interactive)
  (unless forge-cp-agy--session
    (user-error "No active Antigravity dispatch session"))
  (let ((session (copy-sequence forge-cp-agy--session)))
    (forge-cp-agy--execute-dispatch session nil)))

(defun forge-cp-agy-menu-edit-prompt ()
  "Open the generated prompt in `*forge-cp-compose*' before dispatching."
  (interactive)
  (unless forge-cp-agy--session
    (user-error "No active Antigravity dispatch session"))
  (let* ((session (copy-sequence forge-cp-agy--session))
         (ticket (plist-get session :ticket))
         (repo (or (plist-get session :repo) (forge-cp-ticket-repo ticket)))
         (num (forge-cp-ticket-number ticket))
         (use-wt (and (plist-get session :use-worktree)
                      (plist-get session :base-repo-path)))
         (preview-wt
          (when use-wt
            (or (plist-get session :existing-worktree-path)
                (let* ((base (plist-get session :base-repo-path))
                       (repo-short (file-name-nondirectory (directory-file-name base)))
                       (branch (forge-cp-agy--session-target-branch session)))
                  (expand-file-name
                   (forge-cp-worktree-slug branch)
                   (expand-file-name repo-short
                                     (expand-file-name forge-cp-worktree-root)))))))
         (branch (when use-wt (forge-cp-agy--session-target-branch session)))
         (open-editor
          (lambda (details)
            (let ((initial-prompt
                   (forge-cp-agy-build-prompt
                    ticket
                    :mode (plist-get session :mode)
                    :worktree-path preview-wt
                    :base-repo-path (plist-get session :base-repo-path)
                    :branch branch
                    :body (and details (plist-get details :ok) (plist-get details :body))
                    :labels (and details (plist-get details :ok) (plist-get details :labels))
                    :comments (and details (plist-get details :ok) (plist-get details :comments)))))
              (forge-cp-inspect--open-compose
               (format "Antigravity Prompt (%s · %s)"
                       (forge-cp-ticket-short-id ticket)
                       (plist-get session :model-label))
               nil
               (lambda (edited)
                 (forge-cp-agy--execute-dispatch session edited)))
              (when-let* ((cbuf (get-buffer forge-cp-compose-buffer-name)))
                (with-current-buffer cbuf
                  (erase-buffer)
                  (insert initial-prompt)
                  (goto-char (point-min))))))))
    (if (and (plist-get session :include-comments) repo (integerp num))
        (progn
          (message "forge-cp: fetching issue comments for %s#%d..." repo num)
          (let ((fetch-fn (or forge-cp-agy-fetch-issue-details-fn
                              #'forge-cp-github-fetch-issue-details-async)))
            (funcall fetch-fn repo num open-editor)))
      (funcall open-editor nil))))

(transient-define-prefix forge-cp-agy-dispatch-menu ()
  "Configure and send a GitHub issue to Antigravity Desktop."
  :refresh-suffixes t
  [:description forge-cp-agy--header-description
   ["Configuration"
    ("m" forge-cp-agy-menu-pick-mode       :description forge-cp-agy--mode-desc     :transient t)
    ("M" forge-cp-agy-menu-pick-model      :description forge-cp-agy--model-desc    :transient t)
    ("w" forge-cp-agy-menu-toggle-worktree :description forge-cp-agy--wt-desc       :transient t)
    ("b" forge-cp-agy-menu-edit-slug       :description forge-cp-agy--branch-desc   :transient t)
    ("C" forge-cp-agy-menu-toggle-comments :description forge-cp-agy--comments-desc :transient t)]
   ["Actions"
    ("RET" "Send to Antigravity"                 forge-cp-agy-menu-send)
    ("s"   "Send to Antigravity"                 forge-cp-agy-menu-send)
    ("e"   "Edit prompt in buffer, then send"    forge-cp-agy-menu-edit-prompt)
    ("q"   "Cancel"                              transient-quit-one)]])

(defun forge-cp-agy--open-dispatch-menu (ticket &optional cr)
  "Populate session for TICKET (and optional CR) and open dispatch Transient."
  (setq forge-cp-agy--session (forge-cp-agy--build-session ticket cr))
  (forge-cp-agy-dispatch-menu))

;;;; Quick-Create Issue & Cross-Repo Issue Picker

(defun forge-cp-agy--format-issue-candidate (ticket)
  "Format `forge-cp-ticket' TICKET as a picker candidate string."
  (let* ((id (or (forge-cp-ticket-id ticket) (forge-cp-ticket-short-id ticket) ""))
         (title (or (forge-cp-ticket-title ticket) ""))
         (labels (forge-cp-ticket-labels ticket))
         (lbl-str (if labels (format "  [%s]" (string-join labels ", ")) "")))
    (format "%-32s  %s%s" id title lbl-str)))

(defun forge-cp-agy--quick-create-issue (repos &optional default-repo)
  "Prompt for repo, title, and Markdown body to create a new GitHub issue.
On creation, opens `forge-cp-agy-dispatch-menu' for the new issue."
  (unless repos
    (user-error "No GitHub repositories discovered in %S" forge-cp-repo-directories))
  (let* ((repo-names (mapcar #'car repos))
         (def (if (and default-repo (member default-repo repo-names))
                  default-repo
                (car repo-names)))
         (chosen-repo (completing-read "Create issue in repo: " repo-names nil t nil nil def))
         (title (string-trim (read-string (format "Issue title (%s): " chosen-repo)))))
    (when (string-empty-p title)
      (user-error "Issue title cannot be empty"))
    (forge-cp-inspect--open-compose
     (format "New Issue in %s: %s (empty body OK)" chosen-repo title)
     t
     (lambda (body)
       (message "forge-cp: creating GitHub issue in %s..." chosen-repo)
       (let ((create-fn (or forge-cp-agy-create-issue-fn
                            #'forge-cp-github-create-issue-async)))
         (funcall
          create-fn chosen-repo title body
          (lambda (ok ticket-or-err)
            (if (not ok)
                (message "forge-cp: failed to create issue: %s" ticket-or-err)
              (message "forge-cp: created %s" (forge-cp-ticket-id ticket-or-err))
              (forge-cp-agy--open-dispatch-menu ticket-or-err nil)))))))))

(defun forge-cp-agy--completing-read-ordered (prompt candidates)
  "Run `completing-read' with PROMPT preserving CANDIDATES ordering."
  (let ((table (lambda (string pred action)
                 (if (eq action 'metadata)
                     '(metadata (display-sort-function . identity)
                                (cycle-sort-function . identity))
                   (complete-with-action action candidates string pred)))))
    (completing-read prompt table nil t)))

;;;###autoload
(defun forge-cp-agy-pick-and-dispatch ()
  "Fetch open issues across all local repos, pick or create one, and dispatch."
  (interactive)
  (let* ((all-repos (forge-cp-git-list-base-repos (forge-cp-agy--cached-worktrees)))
         (gh-repos (cl-remove-if-not
                    (lambda (pair) (string-match-p "/" (car pair)))
                    all-repos))
         (repo-names (mapcar #'car gh-repos))
         (cur-tkt (and (eq (current-buffer) (get-buffer forge-cp-buffer-name))
                       (forge-cp-ui--ticket-at-point)))
         (cur-cr (and (eq (current-buffer) (get-buffer forge-cp-buffer-name))
                      (forge-cp-ui--cr-at-point)))
         (default-repo (or (and cur-cr (forge-cp-cr-repo cur-cr))
                           (and cur-tkt (forge-cp-ticket-repo cur-tkt)))))
    (unless gh-repos
      (user-error "No local GitHub repositories found in %S" forge-cp-repo-directories))
    (message "forge-cp: fetching open issues across %d repos..." (length repo-names))
    (let ((fetch-fn (or forge-cp-agy-fetch-issues-fn
                        #'forge-cp-github-fetch-open-issues-async)))
      (funcall
       fetch-fn repo-names
       (lambda (res)
         (if (not (plist-get res :ok))
             (message "forge-cp: failed to fetch open issues: %s"
                      (or (plist-get res :error) "unknown error"))
           (let* ((issues (plist-get res :issues))
                  (by-label (make-hash-table :test 'equal))
                  (issue-labels nil))
             (dolist (tkt issues)
               (let ((lbl (forge-cp-agy--format-issue-candidate tkt)))
                 (puthash lbl tkt by-label)
                 (push lbl issue-labels)))
             (let* ((ordered (cons forge-cp-agy--create-new-label
                                   (nreverse issue-labels)))
                    (picked (forge-cp-agy--completing-read-ordered
                             (format "Issue (%d open) or create: " (length issues))
                             ordered)))
               (cond
                ((equal picked forge-cp-agy--create-new-label)
                 (forge-cp-agy--quick-create-issue gh-repos default-repo))
                ((gethash picked by-label)
                 (forge-cp-agy--open-dispatch-menu (gethash picked by-label) nil)))))))))))

;;;###autoload
(defun forge-cp-agy-dispatch-at-point (&optional force-picker)
  "Send the Story/Issue at point to Antigravity Desktop.
Works from both `*forge-control-plane*' and `*forge-cp-inspect*'.
Falls back to `forge-cp-agy-pick-and-dispatch' when not on a linked issue or
when called with prefix arg FORCE-PICKER (`C-u A')."
  (interactive "P")
  (if force-picker
      (forge-cp-agy-pick-and-dispatch)
    (let ((tkt nil)
          (cr nil))
      (cond
       ((derived-mode-p 'forge-cp-inspect-mode)
        (pcase forge-cp-inspect--target-kind
          ('ticket (setq tkt forge-cp-inspect--target))
          ('cr (setq cr forge-cp-inspect--target
                     tkt forge-cp-inspect--parent-ticket))))
       ((derived-mode-p 'forge-control-plane-mode)
        (setq cr (forge-cp-ui--cr-at-point)
              tkt (forge-cp-ui--ticket-at-point))))
      (if (and tkt
               (forge-cp-ticket-repo tkt)
               (integerp (forge-cp-ticket-number tkt))
               (not (equal (forge-cp-ticket-id tkt) "UNLINKED")))
          (forge-cp-agy--open-dispatch-menu tkt cr)
        (forge-cp-agy-pick-and-dispatch)))))

;; Register UI callbacks
(setq forge-cp-ui-agy-dispatch-fn #'forge-cp-agy-dispatch-at-point
      forge-cp-ui-agy-pick-fn #'forge-cp-agy-pick-and-dispatch)

(provide 'forge-cp-agy)
;;; forge-cp-agy.el ends here
