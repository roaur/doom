;;; forge-cp-test.el --- ERT test suite for forge-cp -*- lexical-binding: t; -*-

;;; Commentary:
;; Automated unit tests covering remote URL parsing, ticket ID extraction
;; precedence, GitHub GraphQL JSON normalization, local git porcelain parsing,
;; pure ticket/PR/worktree joining, and magit-section fold/cursor preservation.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'forge-cp-core)
(require 'forge-cp-git)
(require 'forge-cp-github)
(require 'forge-cp-ui)
(require 'forge-cp)

;;;; Remote URL Parsing

(ert-deftest forge-cp-test-parse-github-remote ()
  (should (equal (forge-cp-parse-github-remote "git@github.com:roaur/intervals-review.git")
                 "roaur/intervals-review"))
  (should (equal (forge-cp-parse-github-remote "git@github.com:roaur/intervals-review")
                 "roaur/intervals-review"))
  (should (equal (forge-cp-parse-github-remote "ssh://git@github.com/roaur/my.repo.git")
                 "roaur/my.repo"))
  (should (equal (forge-cp-parse-github-remote "ssh://git@github.com:22/roaur/my-repo.git")
                 "roaur/my-repo"))
  (should (equal (forge-cp-parse-github-remote "https://github.com/roaur/my-repo.git\n")
                 "roaur/my-repo"))
  (should (equal (forge-cp-parse-github-remote "https://github.com/roaur/my-repo/")
                 "roaur/my-repo"))
  (should (null (forge-cp-parse-github-remote "git@gitlab.com:roaur/my-repo.git")))
  (should (null (forge-cp-parse-github-remote "")))
  (should (null (forge-cp-parse-github-remote nil))))

;;;; Ticket ID Extraction & Branch Formatting

(ert-deftest forge-cp-test-extract-body-ticket-id ()
  (should (equal (forge-cp-extract-body-ticket-id "Implements feature.\nCloses #42" "roaur/app")
                 "roaur/app#42"))
  (should (equal (forge-cp-extract-body-ticket-id "fixes roaur/tracker#19 in passing" "roaur/app")
                 "roaur/tracker#19"))
  (should (equal (forge-cp-extract-body-ticket-id "Refs #7." "roaur/api")
                 "roaur/api#7"))
  (should (equal (forge-cp-extract-body-ticket-id "Resolves org/core#101" "roaur/api")
                 "org/core#101"))
  (should (null (forge-cp-extract-body-ticket-id "Just a random #42 mention" "roaur/app")))
  (should (null (forge-cp-extract-body-ticket-id nil "roaur/app"))))

(ert-deftest forge-cp-test-extract-branch-ticket-id ()
  (let* ((t1 (forge-cp-ticket-create :id "roaur/web#12" :short-id "web#12"
                                     :repo "roaur/web" :number 12
                                     :title "Power curve" :board-status "In Progress"))
         (t2 (forge-cp-ticket-create :id "otherorg/api#7" :short-id "api#7"
                                     :repo "otherorg/api" :number 7
                                     :title "Rate limit" :board-status "In Progress"))
         (active (list t1 t2)))
    ;; Same-repo gh-N/
    (let ((forge-cp-tracker-repo nil))
      (should (equal (forge-cp-extract-branch-ticket-id "gh-12/power-curve" "roaur/web" active)
                     "roaur/web#12"))
      ;; Disambiguates unique active ticket number across repos
      (should (equal (forge-cp-extract-branch-ticket-id "issue-7/client-retry" "roaur/web" active)
                     "otherorg/api#7"))
      ;; Cross-repo explicit prefix matches active ticket repo owner
      (should (equal (forge-cp-extract-branch-ticket-id "api-7/endpoint" "roaur/web" active)
                     "otherorg/api#7"))
      ;; Cross-repo explicit prefix falls back to owner from current repo
      (should (equal (forge-cp-extract-branch-ticket-id "worker-99/job" "roaur/web" active)
                     "roaur/worker#99"))
      ;; Unprefixed branch returns nil
      (should (null (forge-cp-extract-branch-ticket-id "main" "roaur/web" active)))
      (should (null (forge-cp-extract-branch-ticket-id "feat/no-ticket" "roaur/web" active))))
    ;; Tracker repo override
    (let ((forge-cp-tracker-repo "roaur/tracker"))
      (should (equal (forge-cp-extract-branch-ticket-id "gh-55/sync" "roaur/web" active)
                     "roaur/tracker#55")))))

(ert-deftest forge-cp-test-slug-and-branch-format ()
  (should (equal (forge-cp-worktree-slug "gh-12/power curve!") "gh-12-power-curve"))
  (let ((tkt (forge-cp-ticket-create :id "roaur/core#12" :short-id "core#12"
                                     :repo "roaur/core" :number 12)))
    (let ((forge-cp-tracker-repo nil))
      (should (equal (forge-cp-format-branch-for-ticket tkt "roaur/core" "add-tests")
                     "gh-12/add-tests"))
      (should (equal (forge-cp-format-branch-for-ticket tkt "roaur/web" "add-tests")
                     "core-12/add-tests")))))

;;;; Git Porcelain Parsers

(ert-deftest forge-cp-test-git-porcelain-parsers ()
  (let* ((wt-out (concat
                  "worktree /home/roman/git/app\n"
                  "HEAD abcdef1\n"
                  "branch refs/heads/main\n\n"
                  "worktree /home/roman/git/worktrees/app/gh-12-curve\n"
                  "HEAD 1234567\n"
                  "branch refs/heads/gh-12/curve\n"))
         (wts (forge-cp-git-parse-worktree-porcelain wt-out)))
    (should (= (length wts) 2))
    (should (equal (plist-get (nth 0 wts) :branch) "main"))
    (should (equal (plist-get (nth 1 wts) :path) "/home/roman/git/worktrees/app/gh-12-curve"))
    (should (equal (plist-get (nth 1 wts) :branch) "gh-12/curve")))
  ;; Status with upstream + dirty
  (let ((st1 (forge-cp-git-parse-status-v2
              "# branch.oid abc\n# branch.head gh-12/curve\n# branch.ab +3 -1\n1 .M N... 100644 100644 100644 a b foo.el\n")))
    (should (eq (plist-get st1 :dirty) t))
    (should (= (plist-get st1 :ahead) 3))
    (should (= (plist-get st1 :behind) 1)))
  ;; Status without upstream + clean
  (let ((st2 (forge-cp-git-parse-status-v2
              "# branch.oid abc\n# branch.head main\n")))
    (should (null (plist-get st2 :dirty)))
    (should (= (plist-get st2 :ahead) 0))
    (should (= (plist-get st2 :behind) 0))))

;;;; GitHub GraphQL JSON Normalization

(ert-deftest forge-cp-test-github-parse-response ()
  (let* ((json
          "{
            \"data\": {
              \"viewer\": {
                \"login\": \"roaur\",
                \"projectsV2\": {
                  \"nodes\": [
                    {
                      \"number\": 1,
                      \"title\": \"Roadmap\",
                      \"closed\": false,
                      \"url\": \"https://github.com/users/roaur/projects/1\",
                      \"items\": {
                        \"nodes\": [
                          {
                            \"isArchived\": false,
                            \"fieldValueByName\": { \"name\": \"In Progress\" },
                            \"content\": {
                              \"__typename\": \"Issue\",
                              \"number\": 12,
                              \"title\": \"Power curve\",
                              \"url\": \"https://github.com/roaur/app/issues/12\",
                              \"state\": \"OPEN\",
                              \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                              \"closedByPullRequestsReferences\": {
                                \"nodes\": [
                                  {
                                    \"number\": 101,
                                    \"title\": \"Implement curve\",
                                    \"url\": \"https://github.com/roaur/app/pull/101\",
                                    \"body\": \"Closes #12\",
                                    \"state\": \"OPEN\",
                                    \"isDraft\": false,
                                    \"mergeable\": \"CONFLICTING\",
                                    \"reviewDecision\": \"CHANGES_REQUESTED\",
                                    \"headRefName\": \"gh-12/curve\",
                                    \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                                    \"commits\": {
                                      \"nodes\": [{
                                        \"commit\": {
                                          \"statusCheckRollup\": {
                                            \"state\": \"FAILURE\",
                                            \"contexts\": {
                                              \"nodes\": [
                                                { \"__typename\": \"CheckRun\", \"name\": \"cargo-test\", \"status\": \"COMPLETED\", \"conclusion\": \"FAILURE\", \"detailsUrl\": \"https://ci/1\" },
                                                { \"__typename\": \"StatusContext\", \"context\": \"lint\", \"state\": \"SUCCESS\", \"targetUrl\": \"https://ci/2\" }
                                              ]
                                            }
                                          }
                                        }
                                      }]
                                    }
                                  }
                                ]
                              },
                              \"timelineItems\": {
                                \"nodes\": [
                                  {
                                    \"source\": {
                                      \"__typename\": \"PullRequest\",
                                      \"number\": 102,
                                      \"title\": \"WIP UI\",
                                      \"url\": \"https://github.com/roaur/app/pull/102\",
                                      \"body\": \"\",
                                      \"state\": \"OPEN\",
                                      \"isDraft\": true,
                                      \"mergeable\": \"MERGEABLE\",
                                      \"reviewDecision\": \"REVIEW_REQUIRED\",
                                      \"headRefName\": \"gh-12/ui\",
                                      \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                                      \"commits\": {
                                        \"nodes\": [{
                                          \"commit\": {
                                            \"statusCheckRollup\": {
                                              \"state\": \"PENDING\",
                                              \"contexts\": {
                                                \"nodes\": [
                                                  { \"__typename\": \"CheckRun\", \"name\": \"build\", \"status\": \"IN_PROGRESS\", \"conclusion\": null, \"detailsUrl\": \"https://ci/3\" }
                                                ]
                                              }
                                            }
                                          }
                                        }]
                                      }
                                    }
                                  }
                                ]
                              }
                            }
                          }
                        ]
                      }
                    }
                  ]
                }
              },
              \"recentPRs\": {
                \"nodes\": [
                  {
                    \"number\": 103,
                    \"title\": \"Old merged PR\",
                    \"url\": \"https://github.com/roaur/app/pull/103\",
                    \"body\": \"Refs #12\",
                    \"state\": \"MERGED\",
                    \"isDraft\": false,
                    \"mergeable\": \"UNKNOWN\",
                    \"reviewDecision\": \"APPROVED\",
                    \"headRefName\": \"gh-12/prep\",
                    \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                    \"commits\": { \"nodes\": [] },
                    \"closingIssuesReferences\": { \"nodes\": [] }
                  },
                  {
                    \"number\": 104,
                    \"title\": \"Closed attempt\",
                    \"url\": \"https://github.com/roaur/app/pull/104\",
                    \"body\": \"Refs #12\",
                    \"state\": \"CLOSED\",
                    \"isDraft\": false,
                    \"mergeable\": \"UNKNOWN\",
                    \"reviewDecision\": null,
                    \"headRefName\": \"gh-12/abandoned\",
                    \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                    \"commits\": { \"nodes\": [] },
                    \"closingIssuesReferences\": { \"nodes\": [] }
                  }
                ]
              }
            }
          }")
         (res (forge-cp-github-parse-response json))
         (prs (plist-get res :prs)))
    (should (null (plist-get res :error)))
    (should (null (plist-get res :notice)))
    (should (equal (plist-get res :project-title) "Roadmap"))
    (should (= (length (plist-get res :board-tickets)) 1))
    (should (= (length prs) 4))
    (let ((pr101 (cl-find 101 prs :key #'forge-cp-cr-number))
          (pr102 (cl-find 102 prs :key #'forge-cp-cr-number))
          (pr103 (cl-find 103 prs :key #'forge-cp-cr-number))
          (pr104 (cl-find 104 prs :key #'forge-cp-cr-number)))
      (should (eq (forge-cp-cr-status pr101) 'open))
      (should (eq (forge-cp-cr-ci-status pr101) 'fail))
      (should (eq (forge-cp-cr-mergeable pr101) 'conflicting))
      (should (equal (forge-cp-cr-review-state pr101) "CHANGES_REQUESTED"))
      (should (= (length (forge-cp-cr-checks pr101)) 2))
      (should (eq (forge-cp-cr-status pr102) 'draft))
      (should (eq (forge-cp-cr-ci-status pr102) 'running))
      (should (eq (forge-cp-cr-status pr103) 'merged))
      (should (eq (forge-cp-cr-status pr104) 'closed)))))

(ert-deftest forge-cp-test-github-partial-scope-error ()
  (let* ((json
          "{
            \"data\": {
              \"viewer\": { \"login\": \"roaur\", \"projectsV2\": null },
              \"recentPRs\": {
                \"nodes\": [
                  {
                    \"number\": 5,
                    \"title\": \"Standalone PR\",
                    \"url\": \"https://github.com/roaur/app/pull/5\",
                    \"body\": \"\",
                    \"state\": \"OPEN\",
                    \"isDraft\": false,
                    \"mergeable\": \"MERGEABLE\",
                    \"reviewDecision\": null,
                    \"headRefName\": \"fix/typo\",
                    \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                    \"commits\": { \"nodes\": [] },
                    \"closingIssuesReferences\": { \"nodes\": [] }
                  }
                ]
              }
            },
            \"errors\": [
              { \"type\": \"INSUFFICIENT_SCOPES\", \"message\": \"Your token has not been granted the required scopes (read:project).\" }
            ]
          }")
         (res (forge-cp-github-parse-response json)))
    (should (null (plist-get res :error)))
    (should (string-match-p "read:project" (plist-get res :notice)))
    (should (= (length (plist-get res :prs)) 1))))

(ert-deftest forge-cp-test-github-partial-non-scope-error ()
  (let* ((json
          "{
            \"data\": {
              \"viewer\": { \"login\": \"roaur\", \"projectsV2\": { \"nodes\": [] } },
              \"recentPRs\": { \"nodes\": [] }
            },
            \"errors\": [
              { \"type\": \"FORBIDDEN\", \"message\": \"Resource protected by organization SAML enforcement.\" }
            ]
          }")
         (res (forge-cp-github-parse-response json)))
    (should (null (plist-get res :error)))
    (should (string-match-p "SAML enforcement" (plist-get res :notice)))))

(ert-deftest forge-cp-test-backfill-negative-cache ()
  (let ((forge-cp--backfill-attempted (make-hash-table :test 'equal))
        (tkt (forge-cp-ticket-create :id "roaur/app#99999" :short-id "app#99999"
                                     :repo "roaur/app" :number 99999
                                     :title "app#99999" :board-status "Active")))
    (should (equal (forge-cp--collect-placeholder-issue-ids (list tkt))
                   '("roaur/app#99999")))
    (puthash "roaur/app#99999" t forge-cp--backfill-attempted)
    (should (null (forge-cp--collect-placeholder-issue-ids (list tkt))))))

(ert-deftest forge-cp-test-cr-checkout-spec-and-header-browse ()
  ;; Branch-only local 'not-opened CR checks out existing local branch (existing-remote-p = nil)
  (let* ((wt-branch-only (forge-cp-worktree-create :repo "roaur/app" :repo-root "/tmp/app"
                                                   :branch "gh-12/local-only" :path nil))
         (cr-local (forge-cp-cr-create :forge 'github :repo "roaur/app" :status 'not-opened
                                       :branch "gh-12/local-only" :worktree wt-branch-only))
         (cr-remote (forge-cp-cr-create :forge 'github :repo "roaur/app" :number 55
                                        :status 'open :branch "gh-12/remote" :worktree nil)))
    (should (equal (forge-cp-ui--cr-checkout-spec cr-local)
                   '("gh-12/local-only" . nil)))
    (should (equal (forge-cp-ui--cr-checkout-spec cr-remote)
                   '("gh-12/remote" . t))))
  ;; Pressing `o' on header banner resolves :project-url
  (with-temp-buffer
    (forge-control-plane-mode)
    (forge-cp-ui-render nil (list :project-title "Roadmap"
                                  :project-url "https://github.com/users/roaur/projects/1")
                        nil)
    (goto-char (point-min))
    (should (equal (forge-cp-ui--url-at-point)
                   "https://github.com/users/roaur/projects/1"))))

;;;; Pure Joiner

(ert-deftest forge-cp-test-build-tickets-joiner ()
  (let* ((t-ip (forge-cp-ticket-create :id "roaur/app#12" :short-id "app#12"
                                       :repo "roaur/app" :number 12
                                       :title "Power curve" :board-status "In Progress"))
         (t-todo (forge-cp-ticket-create :id "roaur/app#13" :short-id "app#13"
                                         :repo "roaur/app" :number 13
                                         :title "Backlog item" :board-status "Todo"))
         (t-done (forge-cp-ticket-create :id "roaur/app#14" :short-id "app#14"
                                         :repo "roaur/app" :number 14
                                         :title "Old finished" :board-status "Done"))
         (pr-open (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#12"
                                      :repo "roaur/app" :number 101 :title "Open PR"
                                      :status 'open :branch "gh-12/open" :ci-status 'pass))
         (pr-merged (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#12"
                                        :repo "roaur/app" :number 100 :title "Merged PR"
                                        :status 'merged :branch "gh-12/merged" :ci-status 'pass))
         (pr-done-merged (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#14"
                                             :repo "roaur/app" :number 99 :title "Done PR"
                                             :status 'merged :branch "gh-14/old" :ci-status 'pass))
         (pr-unlinked (forge-cp-cr-create :forge 'github :ticket-id nil
                                          :repo "roaur/app" :number 105 :title "Hotfix"
                                          :status 'open :branch "hotfix/null" :ci-status 'none))
         ;; Local worktree on merged branch -> must attach to pr-merged, NOT duplicate as 'not-opened
         (wt-merged (forge-cp-worktree-create :repo "roaur/app" :repo-root "/tmp/app"
                                              :branch "gh-12/merged" :path "/tmp/wt/merged"
                                              :dirty nil :ahead 0 :behind 0))
         ;; Local worktree on unpushed branch for #12 -> must synthesize 'not-opened CR
         (wt-local (forge-cp-worktree-create :repo "roaur/app" :repo-root "/tmp/app"
                                             :branch "gh-12/new-local" :path "/tmp/wt/new"
                                             :dirty t :ahead 2 :behind 0))
         ;; Local branch for off-board issue #20 -> must auto-surface "Active" ticket
         (wt-offboard (forge-cp-worktree-create :repo "roaur/app" :repo-root "/tmp/app"
                                                :branch "gh-20/spike" :path "/tmp/wt/spike"
                                                :dirty nil :ahead 1 :behind 0))
         (tickets-no-todo (forge-cp-build-tickets
                           (list t-ip t-todo t-done)
                           (list pr-open pr-merged pr-done-merged pr-unlinked)
                           (list wt-merged wt-local wt-offboard)
                           nil))
         (tickets-with-todo (forge-cp-build-tickets
                             (list t-ip t-todo t-done)
                             (list pr-open pr-merged pr-done-merged pr-unlinked)
                             (list wt-merged wt-local wt-offboard)
                             t)))
    ;; Without Todo: #12, auto-surfaced #20, UNLINKED (no #13 Todo, no #14 Done)
    (should (equal (mapcar #'forge-cp-ticket-id tickets-no-todo)
                   '("roaur/app#12" "roaur/app#20" "UNLINKED")))
    ;; With Todo: includes #13, still excludes #14 Done
    (should (equal (mapcar #'forge-cp-ticket-id tickets-with-todo)
                   '("roaur/app#12" "roaur/app#20" "roaur/app#13" "UNLINKED")))
    ;; Verify #12 CRs: ordered open -> not-opened -> merged, with worktree attached to merged (no dup!)
    (let* ((t12 (car tickets-no-todo))
           (crs (forge-cp-ticket-crs t12)))
      (should (= (length crs) 3))
      (should (equal (mapcar #'forge-cp-cr-status crs)
                     '(open not-opened merged)))
      (should (equal (forge-cp-worktree-path (forge-cp-cr-worktree (nth 2 crs)))
                     "/tmp/wt/merged"))
      (should (equal (forge-cp-cr-branch (nth 1 crs)) "gh-12/new-local")))))

;;;; UI Rendering & Fold / Cursor Preservation

(ert-deftest forge-cp-test-ui-fold-and-cursor-preservation ()
  (let* ((chk (forge-cp-check-create :name "unit-tests" :status 'pass :url "https://ci/1"))
         (cr1 (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#12"
                                  :repo "roaur/app" :number 101 :title "First PR"
                                  :status 'open :branch "gh-12/first"
                                  :ci-status 'pass :checks (list chk)))
         (cr2 (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#12"
                                  :repo "roaur/app" :number 102 :title "Second PR"
                                  :status 'draft :branch "gh-12/second"
                                  :ci-status 'running :checks nil))
         (t1 (forge-cp-ticket-create :id "roaur/app#12" :short-id "app#12"
                                     :repo "roaur/app" :number 12
                                     :title "Power curve" :board-status "In Progress"
                                     :crs (list cr1 cr2)))
         (t2 (forge-cp-ticket-create :id "roaur/app#13" :short-id "app#13"
                                     :repo "roaur/app" :number 13
                                     :title "Todo story" :board-status "Todo"
                                     :crs nil))
         (meta (list :project-title "Roadmap" :last-sync "08:00:00")))
    (with-temp-buffer
      (forge-control-plane-mode)
      (forge-cp-ui-render (list t1 t2) meta nil)
      ;; Verify ticket #12 starts expanded and Todo #13 starts folded.
      (let* ((sec-t1 (cl-find-if (lambda (s) (object-of-class-p s 'forge-cp-ticket-section))
                                 (oref magit-root-section children)))
             (sec-t2 (nth 1 (oref magit-root-section children)))
             (sec-cr1 (nth 0 (oref sec-t1 children)))
             (sec-cr2 (nth 1 (oref sec-t1 children))))
        (should (null (oref sec-t1 hidden)))
        (should (oref sec-t2 hidden))
        ;; Expand cr1 (shows check) and collapse t1? Instead: expand cr1, move point to cr2.
        (magit-section-show sec-cr1)
        (should (null (oref sec-cr1 hidden)))
        (magit-section-show sec-t2)
        (should (null (oref sec-t2 hidden)))
        (goto-char (oref sec-cr2 start))
        (let ((ident-before (magit-section-ident (magit-current-section))))
          ;; Re-render with updated title on cr1 (new struct instances, same identity).
          (let* ((cr1-new (copy-forge-cp-cr cr1))
                 (t1-new (copy-forge-cp-ticket t1)))
            (setf (forge-cp-cr-title cr1-new) "First PR (updated)")
            (setf (forge-cp-ticket-crs t1-new) (list cr1-new cr2))
            (forge-cp-ui-render (list t1-new (copy-forge-cp-ticket t2)) meta nil))
          ;; Verify cursor stayed on cr2 and fold states survived refresh.
          (should (equal (magit-section-ident (magit-current-section)) ident-before))
          (let* ((new-t1 (nth 0 (oref magit-root-section children)))
                 (new-t2 (nth 1 (oref magit-root-section children)))
                 (new-cr1 (nth 0 (oref new-t1 children))))
            (should (null (oref new-cr1 hidden)))
            (should (null (oref new-t2 hidden)))))))))

(ert-deftest forge-cp-test-non-selected-window-point-and-right-pane ()
  (let* ((cr1 (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#12"
                                  :repo "roaur/app" :number 101 :title "PR 1"
                                  :status 'open :branch "gh-12/one" :ci-status 'pass))
         (cr2 (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#12"
                                  :repo "roaur/app" :number 102 :title "PR 2"
                                  :status 'draft :branch "gh-12/two" :ci-status 'none))
         (t1 (forge-cp-ticket-create :id "roaur/app#12" :short-id "app#12"
                                     :repo "roaur/app" :number 12
                                     :title "Story" :board-status "In Progress"
                                     :crs (list cr1 cr2)))
         (cp-buf (get-buffer-create forge-cp-buffer-name))
         (other-buf (generate-new-buffer " *forge-cp-test-other*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer cp-buf)
          (forge-control-plane-mode)
          (forge-cp-ui-render (list t1) (list :project-title "Test") nil)
          ;; Sticky right-pane tag on the control-plane window must be ignored.
          (set-window-parameter (selected-window) 'forge-cp-right-pane t)
          (should (null (forge-cp-ui--find-right-pane)))
          (set-window-parameter (selected-window) 'forge-cp-right-pane nil)
          ;; Move point to CR 2, then open another window and select it.
          (let* ((cp-win (selected-window))
                 (sec-t1 (car (oref magit-root-section children)))
                 (sec-cr2 (nth 1 (oref sec-t1 children)))
                 (ident-before (magit-section-ident sec-cr2)))
            (set-window-point cp-win (oref sec-cr2 start))
            (let ((right-win (split-window-below)))
              (set-window-buffer right-win other-buf)
              (select-window right-win)
              ;; Re-render cp-buf while right-win is selected (simulates 60s background poll).
              (with-current-buffer cp-buf
                (forge-cp-ui-render (list t1) (list :project-title "Test" :last-sync "09:00:00") nil))
              ;; Verify cp-win's window-point stayed on CR 2 instead of jumping to line 1.
              (with-current-buffer cp-buf
                (should (equal (magit-section-ident (magit-section-at (window-point cp-win)))
                               ident-before))))))
      (when (buffer-live-p cp-buf) (kill-buffer cp-buf))
      (when (buffer-live-p other-buf) (kill-buffer other-buf)))))

(ert-deftest forge-cp-test-actions-url-and-review-threads ()
  ;; Actions URL parsing (job URL, run-only URL, non-Actions URL)
  (should (equal (forge-cp-github-parse-actions-url
                  "https://github.com/roaur/ha-collector/actions/runs/123456/job/789012")
                 '(:repo "roaur/ha-collector" :run-id "123456" :job-id "789012")))
  (should (equal (forge-cp-github-parse-actions-url
                  "https://github.com/roaur/ha-collector/actions/runs/123456")
                 '(:repo "roaur/ha-collector" :run-id "123456" :job-id nil)))
  (should (null (forge-cp-github-parse-actions-url "https://example.com/ci/1")))
  ;; GraphQL reviewThreads unresolved count parsing + badge rendering
  (let* ((json
          "{
            \"data\": {
              \"viewer\": { \"login\": \"roaur\", \"projectsV2\": { \"nodes\": [] } },
              \"recentPRs\": {
                \"nodes\": [
                  {
                    \"number\": 77,
                    \"title\": \"PR with comments\",
                    \"url\": \"https://github.com/roaur/app/pull/77\",
                    \"body\": \"\",
                    \"state\": \"OPEN\",
                    \"isDraft\": false,
                    \"mergeable\": \"MERGEABLE\",
                    \"reviewDecision\": \"REVIEW_REQUIRED\",
                    \"headRefName\": \"gh-7/fix\",
                    \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                    \"reviewThreads\": {
                      \"nodes\": [
                        { \"isResolved\": false },
                        { \"isResolved\": true },
                        { \"isResolved\": false }
                      ]
                    },
                    \"commits\": { \"nodes\": [] },
                    \"closingIssuesReferences\": { \"nodes\": [] }
                  }
                ]
              }
            }
          }")
         (res (forge-cp-github-parse-response json))
         (cr (car (plist-get res :prs))))
    (should (= (forge-cp-cr-unresolved-comments cr) 2))
    (should (string-match-p "💬2" (forge-cp-ui--format-review-conflict cr)))))

(ert-deftest forge-cp-test-agent-separation-and-status ()
  ;; Deterministic names keep shell and agent buffers completely separate.
  (should (equal (forge-cp-ui--ghostel-buffer-name "/tmp/wt/gh-1" "roaur/ha-collector" 'shell)
                 "*ghostel:ha-collector:gh-1*"))
  (should (equal (forge-cp-ui--ghostel-buffer-name "/tmp/wt/gh-1" "roaur/ha-collector" 'agent)
                 "*ghostel-agent:ha-collector:gh-1*"))
  ;; Role isolation + status state machine
  (with-temp-buffer
    (setq-local forge-cp-ghostel-role 'agent)
    (should (forge-cp-ui--ghostel-role-matches-p (current-buffer) 'agent))
    (should-not (forge-cp-ui--ghostel-role-matches-p (current-buffer) 'shell))
    (setq-local forge-cp-agent-state 'waiting)
    (should (eq (forge-cp-ui-agent-status (current-buffer)) 'waiting))
    (setq-local forge-cp-agent-state 'idle)
    (setq-local forge-cp-agent-last-activity (float-time))
    (should (eq (forge-cp-ui-agent-status (current-buffer)) 'running))
    (setq-local forge-cp-agent-last-activity 0.0)
    (setq-local ghostel--command-running t)
    (should (eq (forge-cp-ui-agent-status (current-buffer)) 'active))
    (setq-local ghostel--command-running nil)
    (should (eq (forge-cp-ui-agent-status (current-buffer)) 'idle))))

(ert-deftest forge-cp-test-attention-jump ()
  (let* ((cr-ok (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#1"
                                    :repo "roaur/app" :number 10 :title "Clean PR"
                                    :status 'open :branch "gh-1/ok" :ci-status 'pass))
         (cr-fail (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#2"
                                      :repo "roaur/app" :number 11 :title "Failing PR"
                                      :status 'open :branch "gh-2/fail" :ci-status 'fail))
         (t1 (forge-cp-ticket-create :id "roaur/app#1" :short-id "app#1"
                                     :repo "roaur/app" :number 1 :title "Clean"
                                     :board-status "In Progress" :crs (list cr-ok)))
         (t2 (forge-cp-ticket-create :id "roaur/app#2" :short-id "app#2"
                                     :repo "roaur/app" :number 2 :title "Needs attn"
                                     :board-status "Todo" :crs (list cr-fail))))
    (with-temp-buffer
      (forge-control-plane-mode)
      (forge-cp-ui-render (list t1 t2) (list :project-title "Test") nil)
      (goto-char (point-min))
      (forge-cp-ui-next-attention)
      (should (equal (forge-cp-cr-branch (forge-cp-ui--cr-at-point)) "gh-2/fail")))))

(ert-deftest forge-cp-test-antigravity-hook-states-and-ack ()
  (let* ((tmp-dir (make-temp-file "forge-cp-agy-test-" t))
         (now (float (truncate (float-time))))
         (forge-cp-ui--agy-acked (make-hash-table :test 'equal))
         (forge-cp-ui--agy-states nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "conv-1.json" tmp-dir)
            (insert (format "{\"conversationId\":\"conv-1\",\"workspaces\":[\"/mnt/c/users/roman/git/worktrees/ha-collector/gh-1-fix\"],\"status\":\"running\",\"updatedAt\":%.2f}" now)))
          (with-temp-file (expand-file-name "conv-2.json" tmp-dir)
            (insert (format "{\"conversationId\":\"conv-2\",\"workspaces\":[\"/mnt/c/Users/roman/git/worktrees/homelab-infra/ha-collector-1-fix\"],\"status\":\"waiting\",\"updatedAt\":%.2f}" now)))
          (let ((states (forge-cp-ui-read-antigravity-states tmp-dir now)))
            (setq forge-cp-ui--agy-states states)
            ;; Case-insensitive matching under /mnt/c/
            (let ((s1 (forge-cp-ui-antigravity-status-for-path
                       "/mnt/c/Users/roman/git/worktrees/ha-collector/gh-1-fix"))
                  (s2 (forge-cp-ui-antigravity-status-for-path
                       "/mnt/c/Users/roman/git/worktrees/homelab-infra/ha-collector-1-fix")))
              (should (eq (plist-get s1 :status) 'running))
              (should (equal (forge-cp-ui--format-agy-badge s1) "[agy:run]"))
              (should (eq (plist-get s2 :status) 'waiting))
              (should (equal (forge-cp-ui--format-agy-badge s2) "[agy:wait!]"))
              ;; Acking clears waiting until a newer updatedAt arrives
              (puthash "conv-2" now forge-cp-ui--agy-acked)
              (should (null (forge-cp-ui-antigravity-status-for-path
                             "/mnt/c/Users/roman/git/worktrees/homelab-infra/ha-collector-1-fix"))))))
      (delete-directory tmp-dir t))))

(ert-deftest forge-cp-test-github-stub-merge-and-unenriched-detection ()
  ;; Board uses lightweight PRStubFields: PR #201 is also in recentPRs (enriched),
  ;; PR #202 is only on an active board story (flagged for enrichment), and
  ;; PR #203 is on a Done story (ignored for enrichment).
  (let* ((json
          "{
            \"data\": {
              \"viewer\": {
                \"login\": \"roaur\",
                \"projectsV2\": {
                  \"nodes\": [
                    {
                      \"number\": 1,
                      \"title\": \"Backend\",
                      \"closed\": false,
                      \"url\": \"https://github.com/users/roaur/projects/1\",
                      \"items\": {
                        \"nodes\": [
                          {
                            \"isArchived\": false,
                            \"fieldValueByName\": { \"name\": \"In Progress\" },
                            \"content\": {
                              \"__typename\": \"Issue\",
                              \"number\": 1,
                              \"title\": \"Collector connect\",
                              \"url\": \"https://github.com/roaur/app/issues/1\",
                              \"state\": \"OPEN\",
                              \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                              \"closedByPullRequestsReferences\": {
                                \"nodes\": [
                                  {
                                    \"number\": 201,
                                    \"title\": \"My PR\",
                                    \"url\": \"https://github.com/roaur/app/pull/201\",
                                    \"body\": \"Closes #1\",
                                    \"state\": \"OPEN\",
                                    \"isDraft\": false,
                                    \"mergeable\": \"MERGEABLE\",
                                    \"reviewDecision\": \"APPROVED\",
                                    \"headRefName\": \"gh-1/fix\",
                                    \"repository\": { \"nameWithOwner\": \"roaur/app\" }
                                  }
                                ]
                              },
                              \"timelineItems\": {
                                \"nodes\": [
                                  {
                                    \"source\": {
                                      \"__typename\": \"PullRequest\",
                                      \"number\": 202,
                                      \"title\": \"Bot PR\",
                                      \"url\": \"https://github.com/roaur/app/pull/202\",
                                      \"body\": \"Refs #1\",
                                      \"state\": \"OPEN\",
                                      \"isDraft\": false,
                                      \"mergeable\": \"MERGEABLE\",
                                      \"reviewDecision\": \"REVIEW_REQUIRED\",
                                      \"headRefName\": \"bot/patch\",
                                      \"repository\": { \"nameWithOwner\": \"roaur/app\" }
                                    }
                                  }
                                ]
                              }
                            }
                          },
                          {
                            \"isArchived\": false,
                            \"fieldValueByName\": { \"name\": \"Done\" },
                            \"content\": {
                              \"__typename\": \"Issue\",
                              \"number\": 2,
                              \"title\": \"Finished item\",
                              \"url\": \"https://github.com/roaur/app/issues/2\",
                              \"state\": \"CLOSED\",
                              \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                              \"closedByPullRequestsReferences\": {
                                \"nodes\": [
                                  {
                                    \"number\": 203,
                                    \"title\": \"Old PR\",
                                    \"url\": \"https://github.com/roaur/app/pull/203\",
                                    \"body\": \"Closes #2\",
                                    \"state\": \"MERGED\",
                                    \"isDraft\": false,
                                    \"mergeable\": \"UNKNOWN\",
                                    \"reviewDecision\": \"APPROVED\",
                                    \"headRefName\": \"gh-2/done\",
                                    \"repository\": { \"nameWithOwner\": \"roaur/app\" }
                                  }
                                ]
                              },
                              \"timelineItems\": { \"nodes\": [] }
                            }
                          }
                        ]
                      }
                    }
                  ]
                }
              },
              \"recentPRs\": {
                \"nodes\": [
                  {
                    \"number\": 201,
                    \"title\": \"My PR\",
                    \"url\": \"https://github.com/roaur/app/pull/201\",
                    \"body\": \"Closes #1\",
                    \"state\": \"OPEN\",
                    \"isDraft\": false,
                    \"mergeable\": \"MERGEABLE\",
                    \"reviewDecision\": \"APPROVED\",
                    \"headRefName\": \"gh-1/fix\",
                    \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                    \"reviewThreads\": { \"nodes\": [{ \"isResolved\": false }] },
                    \"commits\": {
                      \"nodes\": [{
                        \"commit\": {
                          \"statusCheckRollup\": {
                            \"state\": \"SUCCESS\",
                            \"contexts\": { \"nodes\": [] }
                          }
                        }
                      }]
                    },
                    \"closingIssuesReferences\": { \"nodes\": [] }
                  }
                ]
              }
            }
          }")
         (res (forge-cp-github-parse-response json)))
    ;; Only #202 needs enrichment (#201 is in recentPRs, #203 is on Done story).
    (should (equal (plist-get res :unenriched-pr-keys)
                   '(("roaur/app" . 202))))
    ;; Simulate enriching #202 and building joined tickets.
    (let* ((enriched-202 (forge-cp-cr-create :forge 'github
                                             :repo "roaur/app"
                                             :number 202
                                             :title "Bot PR"
                                             :status 'open
                                             :branch "bot/patch"
                                             :ci-status 'fail
                                             :checks (list (forge-cp-check-create
                                                            :name "lint" :status 'fail))
                                             :unresolved-comments 3))
           (merged-prs (forge-cp-github--merge-enriched-prs
                        (plist-get res :prs) (list enriched-202)))
           (tickets (forge-cp-build-tickets (plist-get res :board-tickets)
                                            merged-prs nil nil))
           (crs (forge-cp-ticket-crs (car tickets)))
           (cr201 (cl-find 201 crs :key #'forge-cp-cr-number))
           (cr202 (cl-find 202 crs :key #'forge-cp-cr-number)))
      ;; #201 picked up rollup SUCCESS ('pass) even with empty check contexts, plus 1 comment.
      (should (eq (forge-cp-cr-ci-status cr201) 'pass))
      (should (= (forge-cp-cr-unresolved-comments cr201) 1))
      ;; #202 retained its board ticket-id while gaining enriched CI & comment fields.
      (should (equal (forge-cp-cr-ticket-id cr202) "roaur/app#1"))
      (should (eq (forge-cp-cr-ci-status cr202) 'fail))
      (should (= (length (forge-cp-cr-checks cr202)) 1))
      (should (= (forge-cp-cr-unresolved-comments cr202) 3)))))

(ert-deftest forge-cp-test-github-pinned-project-query-and-404 ()
  (should (string-match-p "projectV2(number: 4)"
                          (forge-cp-github--build-graphql-query 4)))
  (should (string-match-p "projectsV2(first: 3"
                          (forge-cp-github--build-graphql-query nil)))
  ;; Direct viewer.projectV2 parsing
  (let* ((forge-cp-github-project-number 4)
         (ok-json
          "{
            \"data\": {
              \"viewer\": {
                \"login\": \"roaur\",
                \"projectV2\": {
                  \"number\": 4,
                  \"title\": \"Pinned Board\",
                  \"closed\": false,
                  \"url\": \"https://github.com/users/roaur/projects/4\",
                  \"items\": { \"nodes\": [] }
                }
              },
              \"recentPRs\": { \"nodes\": [] }
            }
          }")
         (missing-json
          "{
            \"data\": {
              \"viewer\": { \"login\": \"roaur\", \"projectV2\": null },
              \"recentPRs\": { \"nodes\": [] }
            },
            \"errors\": [
              {
                \"type\": \"NOT_FOUND\",
                \"path\": [\"viewer\", \"projectV2\"],
                \"message\": \"Could not resolve to a ProjectV2 with the number 4.\"
              }
            ]
          }")
         (ok-res (forge-cp-github-parse-response ok-json))
         (missing-res (forge-cp-github-parse-response missing-json)))
    (should (equal (plist-get ok-res :project-title) "Pinned Board"))
    (should (null (plist-get ok-res :notice)))
    (should (null (plist-get missing-res :error)))
    (should (equal (plist-get missing-res :notice)
                   "GitHub Project v2 #4 not found"))))

(ert-deftest forge-cp-test-cache-preserves-github-state-on-error ()
  (let* ((t1 (forge-cp-ticket-create :id "roaur/ha-collector#1"
                                     :short-id "ha-collector#1"
                                     :repo "roaur/ha-collector"
                                     :number 1
                                     :title "Collector doesn't connect by default"
                                     :board-status "In Progress"))
         (pr1 (forge-cp-cr-create :forge 'github
                                  :ticket-id "roaur/ha-collector#1"
                                  :repo "roaur/ha-collector"
                                  :number 10
                                  :title "Fix default URL"
                                  :status 'open
                                  :branch "gh-1/fix"))
         (wt-old (forge-cp-worktree-create :repo "roaur/ha-collector"
                                           :repo-root "/tmp/ha"
                                           :branch "gh-1/fix"
                                           :path "/tmp/wt/ha"
                                           :dirty nil :ahead 0 :behind 0))
         (wt-new (forge-cp-worktree-create :repo "roaur/ha-collector"
                                           :repo-root "/tmp/ha"
                                           :branch "gh-1/fix"
                                           :path "/tmp/wt/ha"
                                           :dirty t :ahead 1 :behind 0))
         (good-cache (list :board-tickets (list t1)
                           :prs (list pr1)
                           :issue-metadata nil
                           :backfill-metadata nil
                           :worktrees (list wt-old)
                           :project-title "@roaur's Personal Backend"
                           :project-url "https://github.com/users/roaur/projects/1"
                           :notice nil
                           :error nil
                           :last-sync "12:28:53"))
         (err-gh-res (list :board-tickets nil :prs nil :issue-metadata nil
                           :project-title nil :project-url nil :notice nil
                           :error "API rate limit exceeded for user ID 8894190."))
         (after-err (forge-cp--update-cache-from-sync
                     good-cache err-gh-res (list wt-new) "12:29:53")))
    ;; Cached GitHub stories, titles, PRs, project title, and last good sync time survive!
    (should (equal (plist-get after-err :error)
                   "API rate limit exceeded for user ID 8894190."))
    (should (equal (plist-get after-err :last-sync) "12:28:53"))
    (should (equal (plist-get after-err :project-title) "@roaur's Personal Backend"))
    (should (= (length (plist-get after-err :board-tickets)) 1))
    (should (equal (forge-cp-ticket-title (car (plist-get after-err :board-tickets)))
                   "Collector doesn't connect by default"))
    (should (= (length (plist-get after-err :prs)) 1))
    ;; Local git worktree updates STILL flow through during GitHub errors.
    (should (eq (forge-cp-worktree-dirty (car (plist-get after-err :worktrees))) t))
    ;; Next successful sync clears error and updates timestamp.
    (let ((recovered (forge-cp--update-cache-from-sync
                      after-err
                      (list :board-tickets (list t1) :prs (list pr1)
                            :issue-metadata nil :project-title "@roaur's Personal Backend"
                            :project-url "https://github.com/users/roaur/projects/1"
                            :notice nil :error nil)
                      (list wt-new)
                      "12:35:00")))
      (should (null (plist-get recovered :error)))
      (should (equal (plist-get recovered :last-sync) "12:35:00")))))

(provide 'forge-cp-test)
;;; forge-cp-test.el ends here
