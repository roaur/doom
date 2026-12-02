;;; forge-cp-github.el --- Async GitHub Projects v2 & PR GraphQL adapter -*- lexical-binding: t; -*-

;; Author: Roman
;; Keywords: git, tools, vc

;;; Commentary:
;; Read-only, non-blocking GitHub Projects v2 and Pull Request adapter backed
;; by `gh api graphql' via `make-process' and Emacs 30 native `json-parse-string'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'forge-cp-core)

;;;; GraphQL Query

(defconst forge-cp-github--graphql-fragments
  "fragment PRStubFields on PullRequest {
  number
  title
  url
  body
  state
  isDraft
  mergeable
  reviewDecision
  headRefName
  updatedAt
  repository { nameWithOwner }
}
fragment PRFields on PullRequest {
  ...PRStubFields
  reviewThreads(first: 50) {
    nodes { isResolved }
  }
  commits(last: 1) {
    nodes {
      commit {
        statusCheckRollup {
          state
          contexts(first: 20) {
            nodes {
              __typename
              ... on CheckRun { name status conclusion detailsUrl }
              ... on StatusContext { context state targetUrl }
            }
          }
        }
      }
    }
  }
}"
  "GraphQL PullRequest fragments (`PRStubFields' and full `PRFields').")

(defconst forge-cp-github--project-fields
  "number
title
closed
url
items(first: 50) {
  nodes {
    isArchived
    fieldValueByName(name: \"Status\") {
      ... on ProjectV2ItemFieldSingleSelectValue { name }
    }
    content {
      __typename
      ... on Issue {
        number
        title
        url
        state
        repository { nameWithOwner }
        closedByPullRequestsReferences(first: 10) {
          nodes { ...PRStubFields }
        }
        timelineItems(itemTypes: [CROSS_REFERENCED_EVENT], first: 15) {
          nodes {
            ... on CrossReferencedEvent {
              source {
                __typename
                ... on PullRequest { ...PRStubFields }
              }
            }
          }
        }
      }
    }
  }
}"
  "GraphQL fields queried on a personal ProjectV2 node.")

(defun forge-cp-github--build-graphql-query (&optional project-number)
  "Build the `ControlPlaneSync' GraphQL query string.
When PROJECT-NUMBER is an integer, queries `projectV2(number: N)' directly
\(~3 GraphQL points); otherwise queries the 3 most recently updated personal
projects (~5 GraphQL points)."
  (let ((project-block
         (if (integerp project-number)
             (format "projectV2(number: %d) {\n%s\n}"
                     project-number forge-cp-github--project-fields)
           (format "projectsV2(first: 3, orderBy: {field: UPDATED_AT, direction: DESC}) {\n  nodes {\n%s\n  }\n}"
                   forge-cp-github--project-fields))))
    (format "%s
query ControlPlaneSync {
  viewer {
    login
    %s
  }
  recentPRs: search(query: \"is:pr involves:@me sort:updated-desc\", type: ISSUE, first: 40) {
    nodes {
      ... on PullRequest {
        ...PRFields
        closingIssuesReferences(first: 10) {
          nodes {
            number
            title
            url
            state
            repository { nameWithOwner }
          }
        }
      }
    }
  }
}"
            forge-cp-github--graphql-fragments
            project-block)))

(defconst forge-cp-github--graphql-query
  (forge-cp-github--build-graphql-query nil)
  "Read-only GraphQL query for personal GitHub Projects v2 and recent PRs.")

;;;; Executable Resolution & Async Process Runner

(defun forge-cp-github--resolve-gh ()
  "Resolve the `gh' CLI executable path, checking `/snap/bin/gh' as fallback."
  (or (and forge-cp-gh-executable
           (executable-find forge-cp-gh-executable))
      (cl-find-if #'file-executable-p
                  (list "/snap/bin/gh"
                        "/usr/local/bin/gh"
                        "/usr/bin/gh"
                        (expand-file-name "~/.local/bin/gh")))))

(defun forge-cp-github--run-graphql-async (query callback)
  "Execute GraphQL QUERY via `gh api graphql' asynchronously.
Invokes CALLBACK with `(:exit-code INT :stdout STR :stderr STR :error STR)'."
  (let ((gh (forge-cp-github--resolve-gh)))
    (if (null gh)
        (funcall callback
                 (list :exit-code 127
                       :stdout ""
                       :stderr ""
                       :error "GitHub CLI (`gh') not found — install gh and run: gh auth login -s read:project"))
      (let* ((stdout-buf (generate-new-buffer " *forge-cp-gh-out*"))
             (stderr-buf (generate-new-buffer " *forge-cp-gh-err*"))
             (coding-system-for-read 'utf-8-unix)
             (coding-system-for-write 'utf-8-unix)
             (process-connection-type nil)
             (done nil))
        (condition-case err
            (make-process
             :name "forge-cp-gh"
             :buffer stdout-buf
             :stderr stderr-buf
             :command (list gh "api" "graphql" "-f" (concat "query=" query))
             :noquery t
             :connection-type 'pipe
             :coding 'utf-8-unix
             :sentinel
             (lambda (proc _event)
               (when (and (not done)
                          (memq (process-status proc) '(exit signal)))
                 (setq done t)
                 (let ((code (process-exit-status proc))
                       (out "")
                       (err-str ""))
                   (unwind-protect
                       (progn
                         (when (buffer-live-p stdout-buf)
                           (with-current-buffer stdout-buf
                             (setq out (buffer-string))))
                         (when (buffer-live-p stderr-buf)
                           (with-current-buffer stderr-buf
                             (setq err-str (buffer-string)))))
                     (when (buffer-live-p stdout-buf)
                       (kill-buffer stdout-buf))
                     (when (buffer-live-p stderr-buf)
                       (kill-buffer stderr-buf)))
                   (funcall callback
                            (list :exit-code code
                                  :stdout out
                                  :stderr err-str
                                  :error nil))))))
          (error
           (when (buffer-live-p stdout-buf) (kill-buffer stdout-buf))
           (when (buffer-live-p stderr-buf) (kill-buffer stderr-buf))
           (funcall callback
                    (list :exit-code 1
                          :stdout ""
                          :stderr ""
                          :error (format "Failed to start gh: %s"
                                         (error-message-string err))))))))))

;;;; JSON Normalization Helpers

(defun forge-cp-github--parse-check (node)
  "Normalize a GraphQL CheckRun or StatusContext NODE to `forge-cp-check'."
  (let ((typename (alist-get '__typename node)))
    (cond
     ((equal typename "CheckRun")
      (let* ((name (or (alist-get 'name node) "check"))
             (raw-status (upcase (or (alist-get 'status node) "")))
             (conclusion (upcase (or (alist-get 'conclusion node) "")))
             (status
              (cond
               ((member raw-status '("QUEUED" "IN_PROGRESS" "PENDING" "WAITING" "REQUESTED"))
                'running)
               ((string= conclusion "SUCCESS") 'pass)
               ((member conclusion '("FAILURE" "TIMED_OUT" "ACTION_REQUIRED" "STARTUP_FAILURE"))
                'fail)
               ((member conclusion '("CANCELLED" "NEUTRAL" "SKIPPED" "STALE"))
                'skipped)
               ((string= raw-status "COMPLETED") 'skipped)
               (t 'running))))
        (forge-cp-check-create
         :name name
         :status status
         :url (alist-get 'detailsUrl node))))
     ((equal typename "StatusContext")
      (let* ((name (or (alist-get 'context node) "status"))
             (state (upcase (or (alist-get 'state node) "")))
             (status (pcase state
                       ("SUCCESS" 'pass)
                       ((or "FAILURE" "ERROR") 'fail)
                       ((or "PENDING" "EXPECTED") 'running)
                       (_ 'skipped))))
        (forge-cp-check-create
         :name name
         :status status
         :url (alist-get 'targetUrl node))))
     (t nil))))

(defun forge-cp-github--parse-ci-rollup (pr-node)
  "Extract (CI-STATUS . CHECKS) from PR-NODE's latest commit `statusCheckRollup'."
  (let* ((commits (alist-get 'nodes (alist-get 'commits pr-node)))
         (commit-wrap (car (last commits)))
         (commit (alist-get 'commit commit-wrap))
         (rollup (alist-get 'statusCheckRollup commit)))
    (if (null rollup)
        (cons 'none nil)
      (let* ((ctx-nodes (alist-get 'nodes (alist-get 'contexts rollup)))
             (checks (delq nil (mapcar #'forge-cp-github--parse-check ctx-nodes)))
             (state (upcase (or (alist-get 'state rollup) "")))
             (ci-status
              (pcase state
                ("SUCCESS" 'pass)
                ((or "FAILURE" "ERROR") 'fail)
                ((or "PENDING" "EXPECTED") 'running)
                (_ (cond
                    ((cl-some (lambda (c) (eq (forge-cp-check-status c) 'fail)) checks) 'fail)
                    ((cl-some (lambda (c) (eq (forge-cp-check-status c) 'running)) checks) 'running)
                    ((cl-some (lambda (c) (eq (forge-cp-check-status c) 'pass)) checks) 'pass)
                    (t 'none))))))
        (cons ci-status checks)))))

(defun forge-cp-github--issue-node-to-ticket (issue-node &optional board-status)
  "Convert a GraphQL Issue ISSUE-NODE to a `forge-cp-ticket'."
  (let* ((repo (alist-get 'nameWithOwner (alist-get 'repository issue-node)))
         (num (alist-get 'number issue-node))
         (title (or (alist-get 'title issue-node) ""))
         (url (alist-get 'url issue-node)))
    (when (and repo num)
      (let ((id (format "%s#%d" repo num)))
        (forge-cp-ticket-create
         :id id
         :short-id (forge-cp-ticket-short-id-from-id id)
         :repo repo
         :number num
         :title title
         :url url
         :board-status (or board-status "Active")
         :crs nil)))))

(defun forge-cp-github--parse-pr-node (node &optional explicit-ticket-id)
  "Normalize a GraphQL PullRequest NODE to a `forge-cp-cr'."
  (let* ((repo (alist-get 'nameWithOwner (alist-get 'repository node)))
         (num (alist-get 'number node)))
    (when (and repo num)
      (let* ((state (upcase (or (alist-get 'state node) "OPEN")))
             (is-draft (alist-get 'isDraft node))
             (status (cond
                      ((string= state "MERGED") 'merged)
                      ((string= state "CLOSED") 'closed)
                      (is-draft 'draft)
                      (t 'open)))
             (mergeable-raw (upcase (or (alist-get 'mergeable node) "")))
             (mergeable (pcase mergeable-raw
                          ("MERGEABLE" 'mergeable)
                          ("CONFLICTING" 'conflicting)
                          ("UNKNOWN" 'unknown)
                          (_ nil)))
             (review (alist-get 'reviewDecision node))
             (ci-pair (forge-cp-github--parse-ci-rollup node))
             (closing-nodes (alist-get 'nodes (alist-get 'closingIssuesReferences node)))
             (closing-tid
              (when-let* ((first-issue (car closing-nodes))
                          (i-repo (alist-get 'nameWithOwner (alist-get 'repository first-issue)))
                          (i-num (alist-get 'number first-issue)))
                (format "%s#%d" i-repo i-num)))
             (ticket-id (or explicit-ticket-id closing-tid))
             (thread-nodes (alist-get 'nodes (alist-get 'reviewThreads node)))
             (unresolved-count
              (cl-count-if (lambda (th) (not (alist-get 'isResolved th)))
                           thread-nodes)))
        (forge-cp-cr-create
         :forge 'github
         :ticket-id ticket-id
         :repo repo
         :number num
         :title (or (alist-get 'title node) (format "#%d" num))
         :url (alist-get 'url node)
         :status status
         :branch (alist-get 'headRefName node)
         :mergeable mergeable
         :review-state review
         :ci-status (car ci-pair)
         :checks (cdr ci-pair)
         :worktree nil
         :body (alist-get 'body node)
         :unresolved-comments unresolved-count)))))

(defun forge-cp-github--pr-node-enriched-p (node)
  "Return non-nil if GraphQL PR NODE includes `PRFields' connections."
  (and (listp node)
       (or (assq 'commits node)
           (assq 'reviewThreads node))
       t))

(defun forge-cp-github--merge-enriched-prs (prs enriched-prs)
  "Merge ENRICHED-PRS (`PRFields') into PRS list by `(repo . number)'."
  (if (null enriched-prs)
      prs
    (let ((by-key (make-hash-table :test 'equal)))
      (dolist (cr enriched-prs)
        (puthash (cons (forge-cp-cr-repo cr) (forge-cp-cr-number cr))
                 cr by-key))
      (mapcar (lambda (cr)
                (let* ((key (cons (forge-cp-cr-repo cr) (forge-cp-cr-number cr)))
                       (rich (gethash key by-key)))
                  (if rich
                      (forge-cp--merge-cr-records cr rich)
                    cr)))
              prs))))

(defun forge-cp-github--select-project (projects)
  "Select a Project v2 node from PROJECTS via `forge-cp-github-project-number'."
  (let ((valid (delq nil projects)))
    (if (integerp forge-cp-github-project-number)
        (cl-find-if (lambda (p)
                      (eql (alist-get 'number p) forge-cp-github-project-number))
                    valid)
      (cl-find-if (lambda (p) (not (alist-get 'closed p))) valid))))

(defun forge-cp-github-parse-response (json-string)
  "Parse raw GraphQL JSON-STRING from `ControlPlaneSync'.
Returns plist containing `:board-tickets', `:prs', `:issue-metadata',
`:unenriched-pr-keys', `:project-title', `:project-url', `:notice',
and `:error'."
  (condition-case err
      (let* ((parsed (json-parse-string json-string
                                        :object-type 'alist
                                        :array-type 'list
                                        :null-object nil
                                        :false-object nil))
             (data (alist-get 'data parsed))
             (errors (alist-get 'errors parsed))
             (scope-error-p
              (cl-some
               (lambda (e)
                 (let ((etype (or (alist-get 'type e) ""))
                       (msg (or (alist-get 'message e) "")))
                   (or (string= etype "INSUFFICIENT_SCOPES")
                       (string-match-p "read:project" msg))))
               errors))
             (non-project-404-errors
              (cl-remove-if
               (lambda (e)
                 (and data
                      (integerp forge-cp-github-project-number)
                      (equal (alist-get 'type e) "NOT_FOUND")
                      (member "projectV2" (alist-get 'path e))))
               errors))
             (notice nil)
             (fatal-error nil)
             (board-tickets nil)
             (prs nil)
             (issue-metadata nil)
             (enriched-keys (make-hash-table :test 'equal))
             (board-stub-keys nil)
             (unenriched-pr-keys nil)
             (project-title nil)
             (project-url nil))
        (cond
         (scope-error-p
          (setq notice "GitHub token missing read:project scope — run: gh auth refresh -s read:project"))
         ((and errors (null data))
          (setq fatal-error
                (mapconcat (lambda (e) (or (alist-get 'message e) "GraphQL error"))
                           errors "; ")))
         (non-project-404-errors
          (setq notice
                (format "GitHub partial warning: %s"
                        (mapconcat (lambda (e) (or (alist-get 'message e) "GraphQL error"))
                                   non-project-404-errors "; ")))))
        (when data
          ;; 1. Parse Project v2 board items (supports both `projectV2' and `projectsV2').
          (let* ((viewer (alist-get 'viewer data))
                 (direct-project (alist-get 'projectV2 viewer))
                 (projects-wrap (alist-get 'projectsV2 viewer))
                 (projects (alist-get 'nodes projects-wrap))
                 (project (or direct-project
                              (forge-cp-github--select-project projects))))
            (if project
                (progn
                  (setq project-title (alist-get 'title project)
                        project-url (alist-get 'url project))
                  (dolist (item (alist-get 'nodes (alist-get 'items project)))
                    (unless (alist-get 'isArchived item)
                      (let* ((content (alist-get 'content item))
                             (status-val (or (alist-get 'name (alist-get 'fieldValueByName item))
                                             "In Progress"))
                             (visible-board-item-p
                              (not (string= (forge-cp--normalize-board-status status-val)
                                            "done"))))
                        (when (equal (alist-get '__typename content) "Issue")
                          (when-let* ((tkt (forge-cp-github--issue-node-to-ticket
                                            content status-val)))
                            (push tkt board-tickets)
                            (let ((tid (forge-cp-ticket-id tkt)))
                              ;; Linked closing PRs
                              (dolist (pr-node (alist-get 'nodes
                                                          (alist-get 'closedByPullRequestsReferences content)))
                                (when-let* ((cr (forge-cp-github--parse-pr-node pr-node tid)))
                                  (let ((key (cons (forge-cp-cr-repo cr) (forge-cp-cr-number cr))))
                                    (if (forge-cp-github--pr-node-enriched-p pr-node)
                                        (puthash key t enriched-keys)
                                      (when visible-board-item-p
                                        (push key board-stub-keys))))
                                  (push cr prs)))
                              ;; Cross-referenced PRs from issue timeline
                              (dolist (ev (alist-get 'nodes (alist-get 'timelineItems content)))
                                (let ((src (alist-get 'source ev)))
                                  (when (equal (alist-get '__typename src) "PullRequest")
                                    (when-let* ((cr (forge-cp-github--parse-pr-node src tid)))
                                      (let ((key (cons (forge-cp-cr-repo cr) (forge-cp-cr-number cr))))
                                        (if (forge-cp-github--pr-node-enriched-p src)
                                            (puthash key t enriched-keys)
                                          (when visible-board-item-p
                                            (push key board-stub-keys))))
                                      (push cr prs))))))))))))
              (unless (or scope-error-p notice fatal-error)
                (setq notice
                      (if (integerp forge-cp-github-project-number)
                          (format "GitHub Project v2 #%d not found" forge-cp-github-project-number)
                        "No open personal GitHub Project v2 board found")))))

          ;; 2. Parse recentPRs search results and collect closing issue metadata.
          (dolist (node (alist-get 'nodes (alist-get 'recentPRs data)))
            (when (alist-get 'number node)
              (dolist (issue-node (alist-get 'nodes (alist-get 'closingIssuesReferences node)))
                (when-let* ((tkt (forge-cp-github--issue-node-to-ticket issue-node "Active")))
                  (push tkt issue-metadata)))
              (when-let* ((cr (forge-cp-github--parse-pr-node node)))
                (when (forge-cp-github--pr-node-enriched-p node)
                  (puthash (cons (forge-cp-cr-repo cr) (forge-cp-cr-number cr))
                           t enriched-keys))
                (push cr prs))))

          ;; 3. Collect board stub PRs not already enriched by `recentPRs'.
          (let ((seen-stubs (make-hash-table :test 'equal)))
            (dolist (key (nreverse board-stub-keys))
              (when (and (car key) (cdr key)
                         (not (gethash key enriched-keys))
                         (not (gethash key seen-stubs)))
                (puthash key t seen-stubs)
                (push key unenriched-pr-keys)))
            (setq unenriched-pr-keys (nreverse unenriched-pr-keys))))

        (list :board-tickets (nreverse board-tickets)
              :prs (nreverse prs)
              :issue-metadata (nreverse issue-metadata)
              :unenriched-pr-keys unenriched-pr-keys
              :project-title project-title
              :project-url project-url
              :notice notice
              :error fatal-error))
    (error
     (list :board-tickets nil
           :prs nil
           :issue-metadata nil
           :unenriched-pr-keys nil
           :project-title nil
           :project-url nil
           :notice nil
           :error (format "Failed to parse GitHub GraphQL JSON: %s"
                          (error-message-string err))))))

;;;; Public Async API

(defun forge-cp-github-enrich-prs-async (pr-keys callback)
  "Fetch full `PRFields' for board-linked PR-KEYS asynchronously.
PR-KEYS is a list of `(\"owner/repo\" . NUMBER)' pairs not already in
`recentPRs'.  Invokes CALLBACK with a list of `forge-cp-cr' structs."
  (let ((valid-specs nil)
        (seen (make-hash-table :test 'equal))
        (idx 0))
    (dolist (pair pr-keys)
      (let ((repo-full (car pair))
            (num (cdr pair)))
        (when (and (< idx 15)
                   (stringp repo-full)
                   (integerp num)
                   (not (gethash pair seen))
                   (string-match "\\`\\([A-Za-z0-9_.-]+\\)/\\([A-Za-z0-9_.-]+\\)\\'" repo-full))
          (puthash pair t seen)
          (push (list (format "pr%d" idx)
                      (match-string 1 repo-full)
                      (match-string 2 repo-full)
                      num)
                valid-specs)
          (setq idx (1+ idx)))))
    (if (null valid-specs)
        (funcall callback nil)
      (let* ((aliased
              (mapconcat
               (lambda (spec)
                 (pcase-let ((`(,alias ,owner ,repo ,num) spec))
                   (format
                    "  %s: repository(owner: \"%s\", name: \"%s\") { pullRequest(number: %d) { ...PRFields } }"
                    alias owner repo num)))
               (nreverse valid-specs)
               "\n"))
             (query (format "%s\nquery EnrichBoardPRs {\n%s\n}"
                            forge-cp-github--graphql-fragments
                            aliased)))
        (forge-cp-github--run-graphql-async
         query
         (lambda (res)
           (let ((stdout (string-trim (or (plist-get res :stdout) "")))
                 (crs nil))
             (when (and (not (string-empty-p stdout))
                        (string-prefix-p "{" stdout))
               (ignore-errors
                 (let* ((parsed (json-parse-string stdout
                                                   :object-type 'alist
                                                   :array-type 'list
                                                   :null-object nil
                                                   :false-object nil))
                        (data (alist-get 'data parsed)))
                   (dolist (entry data)
                     (when-let* ((pr-node (alist-get 'pullRequest (cdr entry)))
                                 (cr (forge-cp-github--parse-pr-node pr-node)))
                       (push cr crs))))))
             (funcall callback (nreverse crs)))))))))

(defun forge-cp-github-fetch-async (callback)
  "Fetch personal GitHub Project v2 board and recent PRs asynchronously.
Automatically enriches any visible board-linked PRs not already covered by
`recentPRs', then invokes CALLBACK with the normalized response plist."
  (forge-cp-github--run-graphql-async
   (forge-cp-github--build-graphql-query forge-cp-github-project-number)
   (lambda (res)
     (let ((proc-err (plist-get res :error))
           (exit-code (plist-get res :exit-code))
           (stdout (string-trim (or (plist-get res :stdout) "")))
           (stderr (string-trim (or (plist-get res :stderr) ""))))
       (cond
        (proc-err
         (funcall callback (list :board-tickets nil :prs nil :issue-metadata nil
                                 :project-title nil :project-url nil
                                 :notice nil :error proc-err)))
        ((and (not (string-empty-p stdout))
              (string-prefix-p "{" stdout))
         (let* ((parsed (forge-cp-github-parse-response stdout))
                (unenriched (and (null (plist-get parsed :error))
                                 (plist-get parsed :unenriched-pr-keys))))
           (if (null unenriched)
               (funcall callback parsed)
             (forge-cp-github-enrich-prs-async
              unenriched
              (lambda (enriched-crs)
                (when enriched-crs
                  (setq parsed
                        (plist-put parsed :prs
                                   (forge-cp-github--merge-enriched-prs
                                    (plist-get parsed :prs)
                                    enriched-crs))))
                (funcall callback parsed))))))
        ((or (string-match-p "not logged" stderr)
             (string-match-p "gh auth login" stderr)
             (string-match-p "HTTP 401" stderr)
             (string-match-p "authentication" (downcase stderr)))
         (funcall callback
                  (list :board-tickets nil :prs nil :issue-metadata nil
                        :project-title nil :project-url nil
                        :notice nil
                        :error "GitHub CLI not authenticated — run: gh auth login -s read:project")))
        ((or (string-match-p "read:project" stderr)
             (string-match-p "INSUFFICIENT_SCOPES" stderr))
         (funcall callback
                  (list :board-tickets nil :prs nil :issue-metadata nil
                        :project-title nil :project-url nil
                        :notice "GitHub token missing read:project scope — run: gh auth refresh -s read:project"
                        :error nil)))
        (t
         (funcall callback
                  (list :board-tickets nil :prs nil :issue-metadata nil
                        :project-title nil :project-url nil
                        :notice nil
                        :error (format "gh api graphql failed (exit %d)%s"
                                       exit-code
                                       (if (string-empty-p stderr) ""
                                         (concat ": " stderr)))))))))))

(defun forge-cp-github-backfill-issues-async (issue-ids callback)
  "Fetch titles, URLs, and states for off-board ISSUE-IDS asynchronously.
ISSUE-IDS is a list of \"owner/repo#N\" strings.  Invokes CALLBACK with a
list of `forge-cp-ticket' metadata structs."
  (let* ((valid-specs nil)
         (seen (make-hash-table :test 'equal))
         (idx 0))
    (dolist (tid issue-ids)
      (when (and (< idx 25)
                 (not (gethash tid seen))
                 (string-match
                  "\\`\\([A-Za-z0-9_.-]+\\)/\\([A-Za-z0-9_.-]+\\)#\\([0-9]+\\)\\'"
                  tid))
        (puthash tid t seen)
        (push (list (format "i%d" idx)
                    (match-string 1 tid)
                    (match-string 2 tid)
                    (string-to-number (match-string 3 tid)))
              valid-specs)
        (setq idx (1+ idx))))
    (if (null valid-specs)
        (funcall callback nil)
      (let* ((fragments
              (mapconcat
               (lambda (spec)
                 (pcase-let ((`(,alias ,owner ,repo ,num) spec))
                   (format
                    "  %s: repository(owner: \"%s\", name: \"%s\") { issue(number: %d) { number title url state repository { nameWithOwner } } }"
                    alias owner repo num)))
               (nreverse valid-specs)
               "\n"))
             (query (format "query BackfillIssues {\n%s\n}" fragments)))
        (forge-cp-github--run-graphql-async
         query
         (lambda (res)
           (let ((stdout (string-trim (or (plist-get res :stdout) "")))
                 (tickets nil))
             (when (and (not (string-empty-p stdout))
                        (string-prefix-p "{" stdout))
               (ignore-errors
                 (let* ((parsed (json-parse-string stdout
                                                   :object-type 'alist
                                                   :array-type 'list
                                                   :null-object nil
                                                   :false-object nil))
                        (data (alist-get 'data parsed)))
                   (dolist (pair data)
                     (let ((issue (alist-get 'issue (cdr pair))))
                       (when issue
                         (when-let* ((tkt (forge-cp-github--issue-node-to-ticket
                                           issue "Active")))
                           (push tkt tickets))))))))
             (funcall callback (nreverse tickets)))))))))

;;;; GitHub Actions Run / Job Log Fetcher

(defun forge-cp-github-parse-actions-url (url)
  "Parse a GitHub Actions URL into `(:repo REPO :run-id ID :job-id ID)'.
Returns nil when URL is not a GitHub Actions run/job URL."
  (when (and (stringp url)
             (string-match
              "github\\.com/\\([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\\)/actions/runs/\\([0-9]+\\)\\(?:/jobs?/\\([0-9]+\\)\\)?"
              url))
    (list :repo (match-string 1 url)
          :run-id (match-string 2 url)
          :job-id (match-string 3 url))))

(defun forge-cp-github--run-gh-async (args callback)
  "Run `gh' with ARGS asynchronously; invoke CALLBACK with (CODE OUT ERR)."
  (let ((gh (forge-cp-github--resolve-gh)))
    (if (null gh)
        (funcall callback 127 "" "GitHub CLI (`gh') not found")
      (let* ((stdout-buf (generate-new-buffer " *forge-cp-gh-cmd-out*"))
             (stderr-buf (generate-new-buffer " *forge-cp-gh-cmd-err*"))
             (coding-system-for-read 'utf-8-unix)
             (coding-system-for-write 'utf-8-unix)
             (process-connection-type nil)
             (done nil))
        (condition-case err
            (make-process
             :name "forge-cp-gh-cmd"
             :buffer stdout-buf
             :stderr stderr-buf
             :command (cons gh args)
             :noquery t
             :connection-type 'pipe
             :coding 'utf-8-unix
             :sentinel
             (lambda (proc _event)
               (when (and (not done)
                          (memq (process-status proc) '(exit signal)))
                 (setq done t)
                 (let ((code (process-exit-status proc))
                       (out "")
                       (err-str ""))
                   (unwind-protect
                       (progn
                         (when (buffer-live-p stdout-buf)
                           (with-current-buffer stdout-buf
                             (setq out (buffer-string))))
                         (when (buffer-live-p stderr-buf)
                           (with-current-buffer stderr-buf
                             (setq err-str (buffer-string)))))
                     (when (buffer-live-p stdout-buf) (kill-buffer stdout-buf))
                     (when (buffer-live-p stderr-buf) (kill-buffer stderr-buf)))
                   (funcall callback code out err-str)))))
          (error
           (when (buffer-live-p stdout-buf) (kill-buffer stdout-buf))
           (when (buffer-live-p stderr-buf) (kill-buffer stderr-buf))
           (funcall callback 1 "" (error-message-string err))))))))

(defun forge-cp-github-fetch-actions-log-async (repo run-id job-id failed-only-p callback)
  "Fetch GitHub Actions logs for REPO / RUN-ID / JOB-ID asynchronously.
When FAILED-ONLY-P is non-nil, tries `--log-failed' first and falls back to
`--log' if empty.  Invokes CALLBACK with (OK-P TEXT-OR-ERROR)."
  (let* ((base-args (append (list "run" "view")
                            (when (and run-id (null job-id)) (list run-id))
                            (list "--repo" repo)
                            (when job-id (list "--job" job-id))))
         (primary-args (append base-args (list (if failed-only-p "--log-failed" "--log"))))
         (fallback-args (append base-args (list "--log"))))
    (forge-cp-github--run-gh-async
     primary-args
     (lambda (code out err-str)
       (cond
        ((and (= code 0) (not (string-empty-p (string-trim out))))
         (funcall callback t out))
        (failed-only-p
         (forge-cp-github--run-gh-async
          fallback-args
          (lambda (fb-code fb-out fb-err)
            (if (= fb-code 0)
                (funcall callback t (if (string-empty-p (string-trim fb-out))
                                        "(no log output returned by GitHub Actions)\n"
                                      fb-out))
              (funcall callback nil (string-trim (if (string-empty-p fb-err) fb-out fb-err)))))))
        ((= code 0)
         (funcall callback t "(no log output returned by GitHub Actions)\n"))
        (t
         (funcall callback nil (string-trim (if (string-empty-p err-str) out err-str)))))))))

(provide 'forge-cp-github)
;;; forge-cp-github.el ends here
