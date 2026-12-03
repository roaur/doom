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
(require 'forge-cp-inspect)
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
        ;; Folded sections must actually carry `invisible' overlays on their bodies.
        (should (invisible-p (oref sec-t2 content)))
        (should (invisible-p (oref sec-cr1 content)))
        (should (invisible-p (oref sec-cr2 content)))
        (should-not (invisible-p (oref sec-t1 content)))
        ;; Expand cr1 and t2, leave cr2 folded, move point to cr2.
        (magit-section-show sec-cr1)
        (should (null (oref sec-cr1 hidden)))
        (should-not (invisible-p (oref sec-cr1 content)))
        (magit-section-show sec-t2)
        (should (null (oref sec-t2 hidden)))
        (should-not (invisible-p (oref sec-t2 content)))
        (goto-char (oref sec-cr2 start))
        (let ((ident-before (magit-section-ident (magit-current-section))))
          ;; Re-render with updated title on cr1 (new struct instances, same identity).
          (let* ((cr1-new (copy-forge-cp-cr cr1))
                 (t1-new (copy-forge-cp-ticket t1)))
            (setf (forge-cp-cr-title cr1-new) "First PR (updated)")
            (setf (forge-cp-ticket-crs t1-new) (list cr1-new cr2))
            (forge-cp-ui-render (list t1-new (copy-forge-cp-ticket t2)) meta nil))
          ;; Verify cursor stayed on cr2 and fold states (including overlays!) survived refresh.
          (should (equal (magit-section-ident (magit-current-section)) ident-before))
          (let* ((new-t1 (nth 0 (oref magit-root-section children)))
                 (new-t2 (nth 1 (oref magit-root-section children)))
                 (new-cr1 (nth 0 (oref new-t1 children)))
                 (new-cr2 (nth 1 (oref new-t1 children))))
            (should (null (oref new-cr1 hidden)))
            (should-not (invisible-p (oref new-cr1 content)))
            (should (oref new-cr2 hidden))
            (should (invisible-p (oref new-cr2 content)))
            (should (null (oref new-t2 hidden)))
            (should-not (invisible-p (oref new-t2 content)))
            ;; Now fold t1 and re-render: t1 must stay visually folded after refresh.
            (magit-section-hide new-t1)
            (should (invisible-p (oref new-t1 content)))
            (forge-cp-ui-render (list (copy-forge-cp-ticket t1) (copy-forge-cp-ticket t2)) meta nil)
            (let ((after-t1 (nth 0 (oref magit-root-section children))))
              (should (oref after-t1 hidden))
              (should (invisible-p (oref after-t1 content))))))))))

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

;;;; Phase 1: Checklists, Timestamps, Diffstat, Rollups & KPI Filters

(ert-deftest forge-cp-test-markdown-checklist-and-timestamps ()
  ;; Markdown checklist counts ignore fenced code blocks.
  (let ((body (concat "Intro\n"
                      "- [x] First task\n"
                      "- [X] Second task\n"
                      "* [ ] Pending task\n"
                      "```markdown\n"
                      "- [ ] Example inside fence\n"
                      "```\n"
                      "+ [ ] Fourth task\n")))
    (should (equal (forge-cp-parse-markdown-checklist body) '(2 . 4))))
  (should (equal (forge-cp-parse-markdown-checklist nil) '(0 . 0)))
  ;; ISO-8601 & numeric timestamp parsing + relative age formatting
  (let* ((base (forge-cp-parse-timestamp "2026-12-02T12:00:00Z")))
    (should (numberp base))
    (should (equal (forge-cp-format-relative-age (- base 20) base) "now"))
    (should (equal (forge-cp-format-relative-age (- base 360) base) "6m"))
    (should (equal (forge-cp-format-relative-age (- base (* 3 3600)) base) "3h"))
    (should (equal (forge-cp-format-relative-age (- base (* 4 86400)) base) "4d"))))

(ert-deftest forge-cp-test-diffstat-rollup-and-kpi-filters ()
  (let* ((wt-dirty (forge-cp-worktree-create
                    :repo "roaur/app" :repo-root "/tmp/app" :branch "gh-12/refresh"
                    :path "/tmp/wt/refresh" :dirty t :ahead 1 :behind 0
                    :additions 190 :deletions 24 :changed-files 4 :updated-at 1000.0))
         (cr-fail (forge-cp-cr-create
                   :forge 'github :ticket-id "roaur/app#12" :repo "roaur/app" :number 48
                   :title "Refresh loop" :status 'open :branch "gh-12/refresh"
                   :ci-status 'fail :mergeable 'mergeable :unresolved-comments 2
                   :additions 50 :deletions 10 :changed-files 2
                   :worktree wt-dirty))
         (cr-ready (forge-cp-cr-create
                    :forge 'github :ticket-id "roaur/app#12" :repo "roaur/app" :number 49
                    :title "Ready PR" :status 'open :branch "gh-12/ready"
                    :ci-status 'pass :mergeable 'mergeable :review-state "APPROVED"
                    :additions 40 :deletions 5 :changed-files 2))
         (cr-merged (forge-cp-cr-create
                     :forge 'github :ticket-id "roaur/app#12" :repo "roaur/app" :number 47
                     :title "Prep" :status 'merged :branch "gh-12/prep"
                     :ci-status 'pass :additions 100 :deletions 20 :changed-files 3))
         (tkt (forge-cp-ticket-create
               :id "roaur/app#12" :short-id "app#12" :repo "roaur/app" :number 12
               :title "OAuth refresh" :board-status "In Progress"
               :checklist-done 3 :checklist-total 5
               :crs (list cr-fail cr-ready cr-merged))))
    ;; Dirty local worktree diffstat takes precedence over stale GitHub PR counts.
    (should (equal (forge-cp-cr-effective-diffstat cr-fail)
                   '(:additions 190 :deletions 24 :changed-files 4)))
    ;; Diffbar renders non-zero both sides.
    (should (equal (substring-no-properties (forge-cp-ui--format-diffbar 190 24 5))
                   "++++-"))
    (should (equal (substring-no-properties (forge-cp-ui--format-diffbar 0 0 5))
                   "·····"))
    ;; Story rollup sums stages and diffstat.
    (let ((rollup (forge-cp-ticket-rollup tkt)))
      (should (= (plist-get rollup :open) 1))
      (should (= (plist-get rollup :review) 1))
      (should (= (plist-get rollup :merged) 1))
      (should (= (plist-get rollup :total) 3))
      (should (= (plist-get rollup :additions) 330))
      (should (= (plist-get rollup :deletions) 49)))
    ;; KPIs and filter slices
    (let ((kpis (forge-cp-ui--compute-kpis (list tkt))))
      (should (= (plist-get kpis :attention) 1))
      (should (= (plist-get kpis :ci-fail) 1))
      (should (= (plist-get kpis :ready) 1))
      (should (= (plist-get kpis :active) 1)))
    (let ((only-ready (forge-cp-ui-filter-tickets (list tkt) 'ready))
          (only-ci (forge-cp-ui-filter-tickets (list tkt) 'ci-fail)))
      (should (= (length (forge-cp-ticket-crs (car only-ready))) 1))
      (should (= (forge-cp-cr-number (car (forge-cp-ticket-crs (car only-ready)))) 49))
      (should (= (forge-cp-cr-number (car (forge-cp-ticket-crs (car only-ci)))) 48)))
    ;; Header KPI strip & story rollup render cleanly.
    (with-temp-buffer
      (forge-control-plane-mode)
      (forge-cp-ui-render (list tkt) (list :project-title "Test") nil)
      (let ((txt (buffer-string)))
        (should (string-match-p "⚠ 1 attn" txt))
        (should (string-match-p "✓ 1 ready" txt))
        (should (string-match-p "☑ 3/5" txt))
        (should (string-match-p "Pipeline:" txt))))))

(ert-deftest forge-cp-test-github-tier1-diffstat-and-checklist ()
  (let* ((json
          "{
            \"data\": {
              \"viewer\": {
                \"login\": \"roaur\",
                \"projectsV2\": {
                  \"nodes\": [{
                    \"number\": 1,
                    \"title\": \"Board\",
                    \"closed\": false,
                    \"url\": \"https://github.com/users/roaur/projects/1\",
                    \"items\": {
                      \"nodes\": [{
                        \"isArchived\": false,
                        \"fieldValueByName\": { \"name\": \"In Progress\" },
                        \"content\": {
                          \"__typename\": \"Issue\",
                          \"number\": 15,
                          \"title\": \"Auth\",
                          \"body\": \"- [x] Step 1\\n- [ ] Step 2\",
                          \"url\": \"https://github.com/roaur/app/issues/15\",
                          \"state\": \"OPEN\",
                          \"labels\": { \"nodes\": [{ \"name\": \"backend\" }] },
                          \"repository\": { \"nameWithOwner\": \"roaur/app\" },
                          \"closedByPullRequestsReferences\": {
                            \"nodes\": [{
                              \"number\": 55,
                              \"title\": \"Add auth\",
                              \"url\": \"https://github.com/roaur/app/pull/55\",
                              \"body\": \"Closes #15\",
                              \"state\": \"OPEN\",
                              \"isDraft\": false,
                              \"mergeable\": \"MERGEABLE\",
                              \"reviewDecision\": \"APPROVED\",
                              \"baseRefName\": \"main\",
                              \"headRefName\": \"gh-15/auth\",
                              \"additions\": 210,
                              \"deletions\": 35,
                              \"changedFiles\": 6,
                              \"updatedAt\": \"2026-12-02T12:00:00Z\",
                              \"repository\": { \"nameWithOwner\": \"roaur/app\" }
                            }]
                          },
                          \"timelineItems\": { \"nodes\": [] }
                        }
                      }]
                    }
                  }]
                }
              },
              \"recentPRs\": { \"nodes\": [] }
            }
          }")
         (res (forge-cp-github-parse-response json))
         (tkt (car (plist-get res :board-tickets)))
         (cr (car (plist-get res :prs))))
    (should (= (forge-cp-ticket-checklist-done tkt) 1))
    (should (= (forge-cp-ticket-checklist-total tkt) 2))
    (should (equal (forge-cp-ticket-labels tkt) '("backend")))
    (should (= (forge-cp-cr-additions cr) 210))
    (should (= (forge-cp-cr-deletions cr) 35))
    (should (= (forge-cp-cr-changed-files cr) 6))
    (should (equal (forge-cp-cr-base-branch cr) "main"))
    (should (equal (forge-cp-cr-updated-at cr) "2026-12-02T12:00:00Z"))))

;;;; Phase 2: Git & GitHub Tier-2 Parsers, Lazy Cache & Expandable Sections

(ert-deftest forge-cp-test-git-diff-and-commit-parsers ()
  (should (equal (forge-cp-git-parse-shortstat
                  " 4 files changed, 190 insertions(+), 24 deletions(-)\n")
                 '(:changed-files 4 :additions 190 :deletions 24)))
  (should (equal (forge-cp-git-parse-shortstat " 1 file changed, 12 deletions(-)\n")
                 '(:changed-files 1 :additions 0 :deletions 12)))
  (let* ((dirty-info (forge-cp-git-parse-porcelain-v1-dirty
                      " M src/a.rs\n?? src/new.rs\n"))
         (dirty-map (plist-get dirty-info :dirty-paths))
         (files (forge-cp-git-parse-numstat-and-status
                 "120\t18\tsrc/a.rs\n10\t2\tsrc/{old => renamed}.rs\n-\t-\timg/logo.png\n"
                 "M\tsrc/a.rs\nR100\tsrc/old.rs\tsrc/renamed.rs\nA\timg/logo.png\n"
                 dirty-map))
         (commits (forge-cp-git-parse-commit-log
                   (concat "abcdef123456" "\x1f" "abcdef1" "\x1f" "1796230000" "\x1f" "Roman" "\x1f" "Fix auth retry\n"))))
    (should (equal (plist-get dirty-info :untracked-paths) '("src/new.rs")))
    (should (= (length files) 3))
    (should (eq (forge-cp-file-change-dirty (nth 0 files)) t))
    (should (= (forge-cp-file-change-additions (nth 0 files)) 120))
    (should (eq (forge-cp-file-change-status (nth 1 files)) 'renamed))
    (should (equal (forge-cp-file-change-path (nth 1 files)) "src/renamed.rs"))
    (should (equal (forge-cp-file-change-old-path (nth 1 files)) "src/old.rs"))
    (should (eq (forge-cp-file-change-status (nth 2 files)) 'added))
    (should (= (length commits) 1))
    (should (equal (forge-cp-commit-short-sha (car commits)) "abcdef1"))
    (should (equal (forge-cp-commit-subject (car commits)) "Fix auth retry"))))

(ert-deftest forge-cp-test-github-pr-files-and-details-parsers ()
  (let ((files (forge-cp-github-parse-pr-files-json
                "[{\"filename\":\"src/app.rs\",\"status\":\"modified\",\"additions\":12,\"deletions\":3,\"patch\":\"@@ -1,2 +1,4 @@\\n+ok\"}]")))
    (should (= (length files) 1))
    (should (equal (forge-cp-file-change-path (car files)) "src/app.rs"))
    (should (eq (forge-cp-file-change-status (car files)) 'modified))
    (should (string-match-p "\\+ok" (forge-cp-file-change-patch (car files)))))
  (let* ((pr-json
          "{
            \"data\": {
              \"repository\": {
                \"pullRequest\": {
                  \"title\": \"PR Title\",
                  \"body\": \"Body text\",
                  \"baseRefName\": \"main\",
                  \"headRefName\": \"gh-1/fix\",
                  \"updatedAt\": \"2026-12-02T12:00:00Z\",
                  \"author\": { \"login\": \"roaur\" },
                  \"labels\": { \"nodes\": [{ \"name\": \"bug\" }] },
                  \"reviewRequests\": { \"nodes\": [{ \"requestedReviewer\": { \"login\": \"alice\" } }] },
                  \"comments\": { \"nodes\": [{ \"id\": \"IC_1\", \"author\": { \"login\": \"bob\" }, \"body\": \"LGTM\", \"createdAt\": \"2026-12-02T11:00:00Z\", \"url\": \"https://gh/c1\" }] },
                  \"reviewThreads\": {
                    \"nodes\": [{
                      \"id\": \"PRRT_1\",
                      \"isResolved\": false,
                      \"isOutdated\": false,
                      \"path\": \"src/app.rs\",
                      \"line\": 42,
                      \"originalLine\": 42,
                      \"diffHunk\": \"@@ -40,3 +40,4 @@\\n+let x = 1;\",
                      \"comments\": { \"nodes\": [{ \"id\": \"PRRC_1\", \"author\": { \"login\": \"alice\" }, \"body\": \"Rename x\", \"createdAt\": \"2026-12-02T11:30:00Z\", \"url\": \"https://gh/t1\" }] }
                    }]
                  },
                  \"commits\": {
                    \"nodes\": [{
                      \"commit\": {
                        \"oid\": \"1234567890\",
                        \"abbreviatedOid\": \"1234567\",
                        \"committedDate\": \"2026-12-02T10:00:00Z\",
                        \"messageHeadline\": \"Initial fix\",
                        \"url\": \"https://gh/commit/1234567\",
                        \"author\": { \"name\": \"Roman\", \"user\": { \"login\": \"roaur\" } }
                      }
                    }]
                  }
                }
              }
            }
          }")
         (res (forge-cp-github-parse-pr-details-response pr-json)))
    (should (plist-get res :ok))
    (should (equal (plist-get res :reviewers) '("alice")))
    (should (= (length (plist-get res :threads)) 1))
    (should (equal (forge-cp-review-thread-id (car (plist-get res :threads))) "PRRT_1"))
    (should (= (forge-cp-review-thread-line (car (plist-get res :threads))) 42))
    (should (= (length (plist-get res :commits)) 1))
    (should (equal (forge-cp-commit-subject (car (plist-get res :commits))) "Initial fix"))))

(ert-deftest forge-cp-test-tier2-lazy-cache-and-expandable-sections ()
  (let* ((forge-cp-ui--detail-cache (make-hash-table :test 'equal))
         (forge-cp-ui--detail-in-flight (make-hash-table :test 'equal))
         (cr1 (forge-cp-cr-create :forge 'github :ticket-id "roaur/app#1"
                                  :repo "roaur/app" :number 10 :title "Feature"
                                  :status 'open :branch "gh-1/feat"
                                  :updated-at "2026-12-02T10:00:00Z"))
         (cr2 (copy-forge-cp-cr cr1))
         (tkt (forge-cp-ticket-create :id "roaur/app#1" :short-id "app#1"
                                      :repo "roaur/app" :number 1 :title "Story"
                                      :board-status "In Progress" :crs (list cr1)))
         (fc (forge-cp-file-change-create :path "src/lib.rs" :status 'modified
                                          :additions 14 :deletions 2))
         (cm (forge-cp-commit-create :sha "deadbeef" :short-sha "deadbee"
                                     :subject "Add lib" :author "roaur")))
    ;; Cache key changes when updatedAt changes.
    (setf (forge-cp-cr-updated-at cr2) "2026-12-02T11:00:00Z")
    (should-not (equal (forge-cp-ui--cr-cache-key cr1)
                       (forge-cp-ui--cr-cache-key cr2)))
    ;; Populate cache and verify Files and Commits sections render under CR.
    (puthash (forge-cp-ui--cr-cache-key cr1)
             (list :files (list fc) :commits (list cm))
             forge-cp-ui--detail-cache)
    (with-temp-buffer
      (forge-control-plane-mode)
      (forge-cp-ui-render (list tkt) (list :project-title "Test") nil)
      (let ((txt (buffer-string)))
        (should (string-match-p "Files (1)" txt))
        (should (string-match-p "src/lib.rs" txt))
        (should (string-match-p "Commits (1)" txt))
        (should (string-match-p "deadbee" txt))))))

;;;; Phase 3: Right-Pane Inspector, Follow-Mode Guard & Compose

(ert-deftest forge-cp-test-inspector-story-and-pr-rendering ()
  (let* ((forge-cp-inspect--cache (make-hash-table :test 'equal))
         (forge-cp-inspect--in-flight (make-hash-table :test 'equal))
         (tkt (forge-cp-ticket-create
               :id "roaur/app#12" :short-id "app#12" :repo "roaur/app" :number 12
               :title "OAuth refresh" :board-status "In Progress"
               :body "- [x] Design\n- [ ] Ship" :labels '("auth")))
         (cr (forge-cp-cr-create
              :forge 'github :ticket-id "roaur/app#12" :repo "roaur/app" :number 48
              :title "Refresh guard" :status 'open :branch "gh-12/refresh"
              :base-branch "main" :ci-status 'pass))
         (th-open (forge-cp-review-thread-create
                   :id "PRRT_open" :path "src/auth.rs" :line 25 :is-resolved nil
                   :diff-hunk "@@ -20,2 +20,3 @@\n+retry()"
                   :comments (list (forge-cp-comment-create
                                    :id "C1" :author "alice" :body "Add jitter here"))))
         (th-done (forge-cp-review-thread-create
                   :id "PRRT_done" :path "src/old.rs" :line 5 :is-resolved t
                   :comments (list (forge-cp-comment-create
                                    :id "C2" :author "bob" :body "Fixed")))))
    (puthash (forge-cp-inspect--cr-cache-key cr)
             (list :ok t :body "Implements refresh guard"
                   :threads (list th-open th-done) :comments nil)
             forge-cp-inspect--cache)
    (with-temp-buffer
      (forge-cp-inspect-mode)
      (setq forge-cp-inspect--target-kind 'cr
            forge-cp-inspect--target cr
            forge-cp-inspect--parent-ticket tkt)
      (forge-cp-inspect--render-buffer (current-buffer))
      (let ((txt (buffer-string)))
        (should (string-match-p "Linked Story: app#12" txt))
        (should (string-match-p "Unresolved Review Threads (1)" txt))
        (should (string-match-p "src/auth.rs:25" txt))
        (should (string-match-p "Add jitter here" txt))
        (should (string-match-p "Resolved Review Threads (1)" txt))))))

(ert-deftest forge-cp-test-inspector-follow-guard-and-compose ()
  ;; Compose submit invokes callback with trimmed body and closes compose buffer.
  (let ((submitted nil)
        (insp-buf (generate-new-buffer " *forge-cp-insp-ret*"))
        (comp-buf (get-buffer-create forge-cp-compose-buffer-name)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer comp-buf)
          (text-mode)
          (forge-cp-compose-minor-mode 1)
          (insert "  @alice good catch!  \n")
          (setq-local forge-cp-compose--submit-fn (lambda (b) (setq submitted b))
                      forge-cp-compose--allow-empty nil
                      forge-cp-compose--return-buffer insp-buf)
          (forge-cp-compose-submit)
          (should (equal submitted "@alice good catch!"))
          (should-not (buffer-live-p comp-buf))
          (should (eq (window-buffer (selected-window)) insp-buf)))
      (when (buffer-live-p insp-buf) (kill-buffer insp-buf))
      (when (buffer-live-p comp-buf) (kill-buffer comp-buf))))
  ;; Follow-cursor guard: does NOT clobber a right pane displaying a non-inspector buffer.
  (let ((forge-cp-inspect-follow-mode-enabled t)
        (forge-cp-inspect--last-follow-ident nil)
        (cp-buf (get-buffer-create forge-cp-buffer-name))
        (term-buf (generate-new-buffer " *mock-ghostel*"))
        (insp-buf (get-buffer-create forge-cp-inspect-buffer-name)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer cp-buf)
          (forge-control-plane-mode)
          (let ((right-win (split-window-right)))
            (set-window-parameter right-win 'forge-cp-right-pane t)
            (set-window-buffer right-win term-buf)
            (forge-cp-inspect--maybe-follow-cursor)
            (should (eq (window-buffer right-win) term-buf))
            (should (null forge-cp-inspect--follow-timer))))
      (when (buffer-live-p cp-buf) (kill-buffer cp-buf))
      (when (buffer-live-p term-buf) (kill-buffer term-buf))
      (when (buffer-live-p insp-buf) (kill-buffer insp-buf)))))

;;;; Phase 4: Cross-Repo Open Issues, Quick-Create & Antigravity Dispatch

(ert-deftest forge-cp-test-github-open-issues-query-and-parser ()
  (let ((q (forge-cp-github-build-open-issues-query
            '("roaur/app" "roaur/infra" "roaur/app" "invalid-no-slash") 20)))
    (should (stringp q))
    (should (string-match-p "r0: repository(owner: \"roaur\", name: \"app\")" q))
    (should (string-match-p "r1: repository(owner: \"roaur\", name: \"infra\")" q))
    (should-not (string-match-p "r2:" q))
    (should (string-match-p "first: 20" q)))
  (let* ((json
          "{
            \"data\": {
              \"r0\": {
                \"issues\": {
                  \"nodes\": [{
                    \"number\": 10,
                    \"title\": \"Older issue\",
                    \"body\": \"Body A\",
                    \"url\": \"https://github.com/roaur/app/issues/10\",
                    \"updatedAt\": \"2026-12-01T10:00:00Z\",
                    \"labels\": { \"nodes\": [{ \"name\": \"bug\" }] },
                    \"repository\": { \"nameWithOwner\": \"roaur/app\" }
                  }]
                }
              },
              \"r1\": {
                \"issues\": {
                  \"nodes\": [{
                    \"number\": 42,
                    \"title\": \"Newer issue\",
                    \"body\": \"Body B\",
                    \"url\": \"https://github.com/roaur/infra/issues/42\",
                    \"updatedAt\": \"2026-12-02T15:00:00Z\",
                    \"labels\": { \"nodes\": [{ \"name\": \"ops\" }] },
                    \"repository\": { \"nameWithOwner\": \"roaur/infra\" }
                  }]
                }
              }
            }
          }")
         (res (forge-cp-github-parse-open-issues-response json))
         (issues (plist-get res :issues)))
    (should (plist-get res :ok))
    (should (= (length issues) 2))
    (should (equal (forge-cp-ticket-id (nth 0 issues)) "roaur/infra#42"))
    (should (equal (forge-cp-ticket-id (nth 1 issues)) "roaur/app#10"))
    (should (equal (forge-cp-ticket-labels (nth 0 issues)) '("ops"))))
  (let ((created (forge-cp-github-parse-created-issue-url
                  "https://github.com/roaur/app/issues/99\n"
                  "roaur/app" "Add caching" "- [ ] Step 1")))
    (should created)
    (should (equal (forge-cp-ticket-id created) "roaur/app#99"))
    (should (= (forge-cp-ticket-number created) 99))
    (should (= (forge-cp-ticket-checklist-total created) 1))))

(ert-deftest forge-cp-test-agy-path-and-project-resolution ()
  (should (equal (forge-cp-agy-wsl-to-windows-path "/mnt/c/Users/roman/git/worktrees/app/gh-12-fix")
                 "C:\\Users\\roman\\git\\worktrees\\app\\gh-12-fix"))
  (let ((process-environment (cons "WSL_DISTRO_NAME=Ubuntu-26.04" process-environment)))
    (should (equal (forge-cp-agy-wsl-to-windows-path "/home/roman/.config/doom")
                   "\\\\wsl.localhost\\Ubuntu-26.04\\home\\roman\\.config\\doom")))
  (should (equal (forge-cp-agy-folder-uri-to-wsl-path
                  "file:///c%3A/Users/roman/git/ant-ha-bridge")
                 "/mnt/c/users/roman/git/ant-ha-bridge"))
  (should (equal (forge-cp-agy-folder-uri-to-wsl-path
                  "file://wsl.localhost/Ubuntu-26.04/home/roman/.config/doom")
                 "/home/roman/.config/doom"))
  (let ((projects (list (list :id "proj-app" :name "ant-ha-bridge"
                              :paths '("/mnt/c/users/roman/git/ant-ha-bridge"))
                        (list :id "proj-git" :name "git"
                              :paths '("/mnt/c/users/roman/git")))))
    ;; Exact match
    (let ((exact (forge-cp-agy-resolve-project "/mnt/c/Users/roman/git/ant-ha-bridge" projects)))
      (should (equal (plist-get exact :project-id) "proj-app"))
      (should-not (plist-get exact :fallback-p)))
    ;; Umbrella fallback for unregistered repo under C:\Users\roman\git
    (let ((umbrella (forge-cp-agy-resolve-project "/mnt/c/Users/roman/git/deepseek-harness" projects)))
      (should (equal (plist-get umbrella :project-id) "proj-git"))
      (should (plist-get umbrella :fallback-p))
      (should (string-match-p "umbrella project" (plist-get umbrella :note))))
    ;; Project-less fallback for ~/git repo
    (let ((none (forge-cp-agy-resolve-project "/home/roman/git/intervals-coach" projects)))
      (should (null (plist-get none :project-id)))
      (should (plist-get none :fallback-p)))))

(ert-deftest forge-cp-test-agy-prompt-builder-and-models ()
  (should (equal (forge-cp-agy-model-id-for-label "Neon (High)") "gemini-4-neon-high"))
  (should (equal (forge-cp-agy-model-id-for-label "Neon (Extra)") "gemini-4-neon-xhigh"))
  (should (equal (forge-cp-agy-model-id-for-label "Carbon (High)") "gemini-4-carbon-high"))
  (let* ((tkt (forge-cp-ticket-create
               :id "roaur/app#7" :short-id "app#7" :repo "roaur/app" :number 7
               :title "Add retry jitter" :url "https://github.com/roaur/app/issues/7"
               :body "Please add jitter." :labels '("reliability")))
         (cm (forge-cp-comment-create :author "alice" :body "Cap delay at 30s"))
         (prompt-plan (forge-cp-agy-build-prompt
                       tkt
                       :mode 'plan
                       :worktree-path "/mnt/c/Users/roman/git/worktrees/app/gh-7-jitter"
                       :base-repo-path "/mnt/c/Users/roman/git/app"
                       :branch "gh-7/jitter"
                       :comments (list cm)))
         (prompt-grill (forge-cp-agy-build-prompt
                        tkt
                        :mode 'grill
                        :worktree-path nil
                        :base-repo-path "/mnt/c/Users/roman/git/app")))
    (should (string-prefix-p "/plan Work on GitHub issue roaur/app#7" prompt-plan))
    (should (string-match-p "C:\\\\Users\\\\roman\\\\git\\\\worktrees\\\\app\\\\gh-7-jitter" prompt-plan))
    (should (string-match-p "gh-7/jitter" prompt-plan))
    (should (string-match-p "Cap delay at 30s" prompt-plan))
    (should (string-match-p "do \\*\\*not\\*\\* push" prompt-plan))
    (should (string-prefix-p "/grill-me Interview me" prompt-grill))
    (should (string-match-p "No dedicated worktree was created yet" prompt-grill))))

(ert-deftest forge-cp-test-agy-dispatch-pipeline-and-serialization ()
  (let* ((dispatched-payload nil)
         (dispatch-count 0)
         (wt-created-args nil)
         (tkt (forge-cp-ticket-create
               :id "roaur/app#15" :short-id "app#15" :repo "roaur/app" :number 15
               :title "Fix metrics" :url "https://github.com/roaur/app/issues/15"
               :body "Initial body"))
         (session (list :ticket tkt
                        :repo "roaur/app"
                        :base-repo-path "/mnt/c/Users/roman/git/app"
                        :existing-worktree-path nil
                        :existing-branch nil
                        :use-worktree t
                        :branch-slug "fix-metrics"
                        :mode 'plan
                        :model-label "Neon (High)"
                        :include-comments t
                        :project-info (list :project-id "proj-app"
                                            :project-name "app"
                                            :fallback-p nil
                                            :note nil)))
         (forge-cp-agy-create-worktree-fn
          (lambda (base branch remote-p cb)
            (setq wt-created-args (list base branch remote-p))
            (funcall cb t "/mnt/c/Users/roman/git/worktrees/app/gh-15-fix-metrics")))
         (forge-cp-agy-fetch-issue-details-fn
          (lambda (_repo _num cb)
            (funcall cb (list :ok t
                              :body "Full issue body"
                              :labels '("metrics")
                              :comments (list (forge-cp-comment-create
                                               :author "bob" :body "Check prod logs"))))))
         (forge-cp-agy-dispatch-fn
          (lambda (payload cb)
            (setq dispatch-count (1+ dispatch-count)
                  dispatched-payload payload)
            (funcall cb t (list :conversation-id "conv-12345678")))))
    (forge-cp-agy--execute-dispatch session nil)
    (should (= dispatch-count 1))
    (should (equal wt-created-args
                   '("/mnt/c/Users/roman/git/app" "gh-15/fix-metrics" nil)))
    (should dispatched-payload)
    (should (equal (plist-get dispatched-payload :project-id) "proj-app"))
    (should (equal (plist-get dispatched-payload :model) "gemini-4-neon-high"))
    (should (equal (plist-get dispatched-payload :worktree-path)
                   "/mnt/c/Users/roman/git/worktrees/app/gh-15-fix-metrics"))
    (should (string-match-p "Check prod logs" (plist-get dispatched-payload :prompt)))
    (let* ((json-str (forge-cp-agy-serialize-request
                      (plist-put (copy-sequence dispatched-payload) :request-id "req-1")))
           (parsed (json-parse-string json-str :object-type 'alist :array-type 'list)))
      (should (equal (alist-get 'requestId parsed) "req-1"))
      (should (equal (alist-get 'projectId parsed) "proj-app"))
      (should (equal (alist-get 'model parsed) "gemini-4-neon-high"))
      (should (equal (alist-get 'worktreePath parsed)
                     "/mnt/c/Users/roman/git/worktrees/app/gh-15-fix-metrics"))
      (should (equal (alist-get 'tags parsed) '("forge-cp"))))))

;;;; Dedicated Doom Workspace Integration

(defvar persp-mode)
(defvar +workspace--last)
(defvar +workspaces-main)

(ert-deftest forge-cp-test-open-dedicated-workspace ()
  (let ((events nil)
        (persp-mode t)
        (forge-cp-workspace-name "forge-cp"))
    (cl-letf (((symbol-function '+workspace-switch)
               (lambda (name &optional auto-create)
                 (push (list :switch name auto-create) events)))
              ((symbol-function '+workspace/display)
               (lambda () (push (list :display) events)))
              ((symbol-function 'persp-add-buffer)
               (lambda (buf &rest _)
                 (push (list :add-buf (buffer-name buf)) events)))
              ((symbol-function 'forge-cp--ensure-triggers) #'ignore)
              ((symbol-function 'forge-cp-ui-read-antigravity-states) (lambda () nil))
              ((symbol-function 'forge-cp--build-and-render) #'ignore)
              ((symbol-function 'forge-cp-refresh) #'ignore))
      (let ((buf (forge-control-plane)))
        (unwind-protect
            (let ((ordered (nreverse events)))
              (should (equal (nth 0 ordered) '(:switch "forge-cp" t)))
              (should (equal (nth 1 ordered) (list :add-buf forge-cp-buffer-name)))
              (should (equal (nth 2 ordered) '(:display))))
          (when (buffer-live-p buf)
            (kill-buffer buf))))))
  ;; Disabled when forge-cp-workspace-name is nil
  (let ((switched nil)
        (persp-mode t)
        (forge-cp-workspace-name nil))
    (cl-letf (((symbol-function '+workspace-switch)
               (lambda (&rest _) (setq switched t))))
      (should-not (forge-cp--ensure-workspace))
      (should-not switched)))
  ;; Disabled when persp-mode is nil
  (let ((switched nil)
        (persp-mode nil)
        (forge-cp-workspace-name "forge-cp"))
    (cl-letf (((symbol-function '+workspace-switch)
               (lambda (&rest _) (setq switched t))))
      (should-not (forge-cp--ensure-workspace))
      (should-not switched))))

(ert-deftest forge-cp-test-quit-dedicated-workspace ()
  ;; 1. Returns to +workspace--last when it exists
  (let ((switched-to nil)
        (displayed nil)
        (quit-called nil)
        (persp-mode t)
        (forge-cp-workspace-name "forge-cp")
        (+workspace--last "dev")
        (+workspaces-main "main"))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "forge-cp"))
              ((symbol-function '+workspace-exists-p) (lambda (n) (equal n "dev")))
              ((symbol-function '+workspace-list-names) (lambda () '("main" "dev" "forge-cp")))
              ((symbol-function '+workspace-switch)
               (lambda (name &optional auto-create)
                 (setq switched-to (list name auto-create))))
              ((symbol-function '+workspace/display) (lambda () (setq displayed t)))
              ((symbol-function 'quit-window) (lambda (&rest _) (setq quit-called t))))
      (forge-cp-ui-quit)
      (should (equal switched-to '("dev" t)))
      (should displayed)
      (should-not quit-called)))
  ;; 2. Falls back to another existing workspace if +workspace--last does not exist
  (let ((switched-to nil)
        (persp-mode t)
        (forge-cp-workspace-name "forge-cp")
        (+workspace--last "gone")
        (+workspaces-main "main"))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "forge-cp"))
              ((symbol-function '+workspace-exists-p) (lambda (_) nil))
              ((symbol-function '+workspace-list-names) (lambda () '("forge-cp" "other")))
              ((symbol-function '+workspace-switch)
               (lambda (name &optional auto-create)
                 (setq switched-to (list name auto-create))))
              ((symbol-function '+workspace/display) #'ignore))
      (forge-cp-ui-quit)
      (should (equal switched-to '("other" t)))))
  ;; 3. Creates +workspaces-main (Doom homescreen) if forge-cp is the only workspace
  (let ((switched-to nil)
        (persp-mode t)
        (forge-cp-workspace-name "forge-cp")
        (+workspace--last nil)
        (+workspaces-main "main"))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "forge-cp"))
              ((symbol-function '+workspace-exists-p) (lambda (_) nil))
              ((symbol-function '+workspace-list-names) (lambda () '("forge-cp")))
              ((symbol-function '+workspace-switch)
               (lambda (name &optional auto-create)
                 (setq switched-to (list name auto-create))))
              ((symbol-function '+workspace/display) #'ignore))
      (forge-cp-ui-quit)
      (should (equal switched-to '("main" t)))))
  ;; 4. Falls back to quit-window when not in the dedicated workspace
  (let ((quit-called nil)
        (persp-mode t)
        (forge-cp-workspace-name "forge-cp"))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "main"))
              ((symbol-function '+workspace-switch)
               (lambda (&rest _) (ert-fail "Should not switch workspace")))
              ((symbol-function 'forge-cp-ui--find-right-pane) (lambda () nil))
              ((symbol-function 'quit-window) (lambda (&rest _) (setq quit-called t))))
      (forge-cp-ui-quit)
      (should quit-called))))

(provide 'forge-cp-test)
;;; forge-cp-test.el ends here
