;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
;; (setq user-full-name "John Doe"
;;       user-mail-address "john@doe.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-symbol-font' -- for symbols
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
;;(setq doom-font (font-spec :family "Fira Code" :size 12 :weight 'semi-light)
;;      doom-variable-pitch-font (font-spec :family "Fira Sans" :size 13))
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
(setq doom-theme 'doom-one)

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~/org/")


;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `with-eval-after-load' block, otherwise Doom's defaults may override your
;; settings. E.g.
;;
;;   (with-eval-after-load 'PACKAGE
;;     (setq x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look them up).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;; Alternatively, use `C-h o' to look up a symbol (functions, variables, faces,
;; etc).
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.
(use-package! majutsu
  :commands (majutsu majutsu-log)
  :init
  (map! :leader
        :desc "Majutsu (Jujutsu)"
        "g j" #'majutsu))

(when (and (eq system-type 'gnu/linux)
           (getenv "WSL_DISTRO_NAME"))
  (defun wsl-copy (text)
    (let ((process-connection-type nil))
      (let ((proc (start-process "clip.exe" nil "clip.exe")))
        (process-send-string proc text)
        (process-send-eof proc))))
  (setq interprogram-cut-function 'wsl-copy))

;; in config.el
(map! :leader
      :desc "Docker"
      "d" #'docker)

(unless (display-graphic-p)
  (defun my/set-terminal-title ()
    (send-string-to-terminal
     (format "\033]0;%s — Doom\007" (buffer-name))))
  (add-hook 'window-configuration-change-hook #'my/set-terminal-title))

;; Force UTF-8 on all process communications and ghostel buffers
(setq default-process-coding-system '(utf-8-unix . utf-8-unix))

;; Tell terraform-mode to use `tofu` for formatting and CLI commands (SPC m ...)

(after! terraform-mode
  (setq terraform-command "tofu"))



;; If using lsp-mode (Doom's default): tell terraform-ls to use the `tofu` binary

(after! lsp-terraform
  (setq lsp-terraform-ls-terraform-exec-path (executable-find "tofu")))

(use-package! sops
  :config
  (global-sops-mode 1))

(use-package! forge-cp
  :commands (forge-control-plane forge-cp-refresh forge-cp-reload)
  :init
  (map! :leader
        :desc "Git Control Plane"
        "g p" #'forge-control-plane)
  :config
  (set-popup-rule! "^\\*forge-control-plane\\*$" :ignore t)
  (setq forge-cp-github-project-number 2
        forge-cp-repo-directories '("/mnt/c/Users/roman/git" "~/git")
        forge-cp-worktree-root "/mnt/c/Users/roman/git/worktrees"
        forge-cp-antigravity-state-dir "/mnt/c/Users/roman/.cache/forge-cp/agy"
        forge-cp-antigravity-queue-dir "/mnt/c/Users/roman/.cache/forge-cp/agy-queue"
        forge-cp-antigravity-projects-dir "/mnt/c/Users/roman/.gemini/config/projects"))
