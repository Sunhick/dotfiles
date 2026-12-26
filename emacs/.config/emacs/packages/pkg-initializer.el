;;; pkg-initializer.el --- All package declarations (use-package)  -*- lexical-binding: t -*-
;;
;; Copyright (c) 2018-2026 Sunil
;;
;; Author: Sunil <sunhick@gmail.com>

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Single file for all package configuration using use-package.
;; Each declaration handles install, defer, keybindings, and config.

;;; Code:

;; ── Completion framework (vertico + orderless + marginalia) ──────

(use-package vertico
  :init (vertico-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :init (marginalia-mode))

;; ── Completion at point (corfu) ─────────────────────────────────

(use-package corfu
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-quit-no-match 'separator)
  :init (global-corfu-mode 1))

;; ── Git ─────────────────────────────────────────────────────────

(use-package magit
  :defer t
  :bind ("C-x g" . magit-status)
  :init
  (setq vc-handled-backends (delq 'Git vc-handled-backends)))

;; ── Search ──────────────────────────────────────────────────────

(use-package fzf
  :defer t
  :bind (("C-c f f" . fzf-git-files)
         ("C-c f g" . fzf-git)
         ("C-c f d" . fzf-directory)
         ("C-c f s" . fzf-git-grep)
         ("C-c f p" . fzf-projectile)))

(use-package rg
  :defer t
  :commands (rg rg-project rg-dwim)
  :config (rg-enable-menu))

;; ── Editing ─────────────────────────────────────────────────────

;; Miryoku-friendly: leader + plain letters (no shifted modifiers,
;; no two home-row mods held at once).
(use-package multiple-cursors
  :defer t
  :bind (("C-c m n" . mc/mark-next-like-this)
         ("C-c m p" . mc/mark-previous-like-this)
         ("C-c m a" . mc/mark-all-like-this)
         ("C-c m l" . mc/edit-lines)))

(use-package smartparens
  :defer 1
  :diminish smartparens-mode
  :config
  (require 'smartparens-config)
  (diminish 'smartparens-strict-mode)
  (smartparens-global-mode t))

;; ── UI helpers ──────────────────────────────────────────────────

(use-package which-key
  :diminish
  :custom
  (which-key-popup-type 'minibuffer)
  (which-key-idle-delay 0.5)
  (which-key-show-early-on-C-h t)
  (which-key-idle-secondary-delay 0.05)
  :config (which-key-mode))

(use-package windmove
  :ensure nil ; built-in
  :config
  (setq windmove-wrap-around t))

;; ── Org mode ────────────────────────────────────────────────────

(use-package org
  :defer t
  :bind (("C-c c" . org-capture)
         ("C-c a" . org-agenda)
         ("C-c l" . org-store-link))
  :custom
  (org-directory (expand-file-name "~/org"))
  (org-default-notes-file (expand-file-name "inbox.org" org-directory))
  (org-agenda-files (list org-directory))
  ;; Todo workflow
  (org-todo-keywords '((sequence "TODO(t)" "IN-PROGRESS(i)" "WAITING(w)" "|" "DONE(d)" "CANCELLED(c)")))
  (org-todo-keyword-faces
   '(("TODO" . (:foreground "#e2746b" :weight bold))
     ("IN-PROGRESS" . (:foreground "#d8a246" :weight bold))
     ("WAITING" . (:foreground "#c57e98" :weight bold))
     ("DONE" . (:foreground "#99b578" :weight bold))
     ("CANCELLED" . (:foreground "#9c9076" :weight bold))))
  ;; Logging
  (org-log-done 'time)
  (org-log-into-drawer t)
  ;; Visual
  (org-startup-indented t)
  (org-startup-folded 'content)
  (org-hide-emphasis-markers t)
  (org-ellipsis " ▾")
  (org-pretty-entities t)
  ;; Source blocks
  (org-src-fontify-natively t)
  (org-src-tab-acts-natively t)
  (org-edit-src-content-indentation 0)
  ;; Refile
  (org-refile-targets '((org-agenda-files :maxlevel . 3)))
  (org-refile-use-outline-path 'file)
  (org-outline-path-complete-in-steps nil)
  ;; Tags
  (org-tag-alist '(("@work" . ?w) ("@personal" . ?p)
                   ("crypto" . ?c) ("distributed" . ?d)
                   ("tla" . ?t) ("emacs" . ?e)
                   ("reading" . ?r) ("idea" . ?i)))
  :config
  (make-directory org-directory t)

  ;; Agenda views
  (setq org-agenda-custom-commands
        '(("d" "Dashboard"
           ((agenda "" ((org-agenda-span 7)))
            (todo "IN-PROGRESS" ((org-agenda-overriding-header "In Progress")))
            (todo "WAITING" ((org-agenda-overriding-header "Waiting")))
            (todo "TODO" ((org-agenda-overriding-header "Backlog")))))
          ("r" "Reading List"
           ((tags "reading" ((org-agenda-overriding-header "Reading List")))))))

  ;; Capture templates
  (setq org-capture-templates
        '(("t" "Todo" entry (file+headline "inbox.org" "Tasks")
           "* TODO %?\n%U\n%a\n")
          ("n" "Note" entry (file+headline "notes.org" "Notes")
           "* %?\n%U\n")
          ("r" "Reading" entry (file+headline "reading.org" "To Read")
           "* TODO %? :reading:\n:PROPERTIES:\n:URL: %^{URL}\n:END:\n%U\n")
          ("p" "Paper" entry (file+headline "papers.org" "Papers")
           "* TODO %^{Title} :reading:\n:PROPERTIES:\n:AUTHOR: %^{Author}\n:URL: %^{URL}\n:END:\n** Summary\n%?\n%U\n")
          ("i" "Idea" entry (file+headline "ideas.org" "Ideas")
           "* %? :idea:\n%U\n")
          ("j" "Journal" entry (file+olp+datetree "journal.org")
           "* %?\n%U\n")
          ("w" "Work" entry (file+headline "work.org" "Tasks")
           "* TODO %? :@work:\n%U\n%a\n"))))

;; org-superstar: maintained successor to org-bullets (same look)
(use-package org-superstar
  :defer t
  :hook (org-mode . org-superstar-mode))

;; ── LSP (eglot — built into Emacs 29+) ─────────────────────────

(use-package eglot
  :ensure nil ; built-in
  :defer t
  :hook (python-mode . eglot-ensure)
  :custom
  (eglot-autoshutdown t)
  (eglot-extend-to-xref t)
  :config
  (add-hook 'eglot-managed-mode-hook #'eldoc-mode))

;; ── Language modes ──────────────────────────────────────────────

;; Tree-sitter modes (Emacs 29+) — better syntax highlighting & navigation
;; Grammars install automatically on first use via treesit-auto
(use-package treesit-auto
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

;; Remap major modes to tree-sitter variants where available
(setq major-mode-remap-alist
      '((python-mode    . python-ts-mode)
        (js-mode        . js-ts-mode)
        (typescript-mode . typescript-ts-mode)
        (json-mode      . json-ts-mode)
        (css-mode       . css-ts-mode)
        (yaml-mode      . yaml-ts-mode)
        (bash-mode      . bash-ts-mode)
        (c-mode         . c-ts-mode)
        (c++-mode       . c++-ts-mode)
        (rust-mode      . rust-ts-mode)
        (go-mode        . go-ts-mode)
        (toml-mode      . toml-ts-mode)))

;; Eglot hooks for tree-sitter modes
(dolist (hook '(python-ts-mode-hook
               rust-ts-mode-hook
               go-ts-mode-hook
               typescript-ts-mode-hook))
  (add-hook hook #'eglot-ensure))

;; The remap above means go-mode/rust-mode (and their gofmt and
;; rust-format-on-save hooks below) never run when a grammar is installed.
;; Format on save through the language server instead. Errors are demoted
;; to messages so a missing server or a syntax error never blocks a save.
(defun my/eglot-format-before-save ()
  "Format the buffer with eglot if a server manages it."
  (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
    (with-demoted-errors "Format on save: %S"
      (eglot-format-buffer))))

(dolist (hook '(go-ts-mode-hook rust-ts-mode-hook))
  (add-hook hook (lambda ()
                   (add-hook 'before-save-hook #'my/eglot-format-before-save nil t))))

;; Fallback non-treesit packages (used when grammar not available)
(use-package go-mode
  :defer t
  :hook (go-mode . (lambda ()
                     (add-hook 'before-save-hook #'gofmt-before-save nil t)))
  :bind (:map go-mode-map
         ("C-c C-r" . go-remove-unused-imports)
         ("C-c C-g" . go-goto-imports)
         ("C-c C-f" . gofmt)))

(use-package rust-mode
  :defer t
  :hook ((rust-mode . eglot-ensure)
         (rust-mode . (lambda ()
                        (setq indent-tabs-mode nil)
                        (setq rust-format-on-save t)))))

;; No typescript-mode package: it is archived upstream, and the built-in
;; typescript-ts-mode (via treesit-auto) handles .ts/.tsx.

(use-package yaml-mode :defer t)
(use-package protobuf-mode :defer t)
(use-package groovy-mode :defer t)
(use-package markdown-mode :defer t)

(use-package gn-mode
  :defer t
  :mode "\\.gn\\'")

(use-package google-c-style
  :defer t
  :hook ((c-mode-common . google-set-c-style)
         (c-mode-common . google-make-newline-indent)))

;; ── Diff / Merge ────────────────────────────────────────────────

(use-package ediff
  :ensure nil ; built-in
  :defer t
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-diff-options "-w"))

;; ── AI Agent (Kiro via ACP) ──────────────────────────────────────
;; Install: git clone https://github.com/xenodium/acp.el ~/.local/share/emacs/site-lisp/acp
;;          git clone https://github.com/xenodium/agent-shell.el ~/.local/share/emacs/site-lisp/agent-shell

(let* ((data-home (or (getenv "XDG_DATA_HOME") (expand-file-name "~/.local/share")))
       (acp-dir (expand-file-name "emacs/site-lisp/acp" data-home))
       (shell-maker-dir (expand-file-name "emacs/site-lisp/shell-maker" data-home))
       (agent-dir (expand-file-name "emacs/site-lisp/agent-shell" data-home)))
  (when (file-directory-p shell-maker-dir)
    (add-to-list 'load-path shell-maker-dir))
  ;; Load on the first C-c k: agent-shell pulls in ~76 libraries
  ;; (dired, flymake, url, ...), about 40% of startup time.
  (when (and (file-directory-p acp-dir) (file-directory-p agent-dir))
    (add-to-list 'load-path acp-dir)
    (add-to-list 'load-path agent-dir)
    (setq acp-logging-enabled nil)
    (autoload 'agent-shell "agent-shell" nil t)
    (global-set-key (kbd "C-c k") #'agent-shell)
    (with-eval-after-load 'agent-shell
      (setq agent-shell-default-client
            (acp-make-client :command (expand-file-name "~/.toolbox/bin/kiro-cli")
                             :command-params '("acp" "--trust-all-tools"))))))

;; ── Process manager (proced) ──────────────────────────────────────

(use-package proced
  :ensure nil ; built-in
  :defer t
  :bind ("C-c p" . proced)
  :custom
  (proced-auto-update-flag nil)
  (proced-enable-color-flag t)
  (proced-format 'short)
  (proced-filter 'user)
  (proced-tree-flag t))

;; ── PDF reading ──────────────────────────────────────────────────

(use-package pdf-tools
  :defer t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :custom
  (pdf-view-display-size 'fit-page)
  (pdf-view-use-scaling t)
  (pdf-view-use-imagemagick nil)
  :config
  (pdf-tools-install :no-query))

;; ── RSS (elfeed) ─────────────────────────────────────────────────

(use-package elfeed
  :defer t
  :bind ("C-c r" . elfeed)
  :custom
  (elfeed-db-directory (expand-file-name "emacs/elfeed" xdg-data-home))
  (elfeed-search-filter "+unread")
  (elfeed-feeds
   '(;; Emacs
     ("https://planet.emacslife.com/atom.xml" emacs)
     ("https://protesilaos.com/codelog.xml" emacs prot)
     ("https://irreal.org/blog/?feed=rss2" emacs)
     ("https://sachachua.com/blog/feed/" emacs weekly)
     ;; Security / Crypto / Hardware keys
     ("https://krebsonsecurity.com/feed/" security)
     ("https://www.schneier.com/feed/atom/" security crypto)
     ("https://blog.yubico.com/feed/" yubikey security)
     ("https://words.filippo.io/rss/" crypto go)
     ("https://soatok.blog/feed/" crypto)
     ("https://www.nitrokey.com/blog/feed" hardware-security)
     ("https://blog.trailofbits.com/feed/" crypto audits)
     ("https://blog.cryptographyengineering.com/feed/" crypto)
     ("https://eprint.iacr.org/rss/rss.xml" crypto papers)
     ;; Formal methods / TLA+
     ("https://www.hillelwayne.com/index.xml" formal-methods tla)
     ("https://foundation.tlapl.us/blog/index.xml" tla formal-methods)
     ("https://emptysqua.re/blog/feed" tla python)
     ("https://www.microsoft.com/en-us/research/blog/tag/leslie-lamport/feed/" lamport formal)
     ;; Distributed systems
     ("https://brooker.co.za/blog/rss.xml" distributed-systems)
     ("https://martin.kleppmann.com/feed.xml" distributed-systems crdt)
     ("https://jepsen.io/blog/feed" distributed-systems testing)
     ("https://muratbuffalo.blogspot.com/feeds/posts/default" distributed-systems papers)
     ("https://decentralizedthoughts.github.io/feed.xml" distributed-systems consensus)
     ("https://www.micahlerner.com/feed.xml" distributed-systems papers)
     ("https://blog.acolyer.org/feed/" distributed-systems papers)
     ;; Linux / Systems
     ;;("https://lwn.net/headlines/rss" linux)
     ;;("https://blog.cloudflare.com/rss/" systems networking)
     ;;("https://jvns.ca/atom.xml" linux systems)
     ;;("https://rachelbythebay.com/w/atom.xml" systems debugging)
     ;; Git
     ("https://github.blog/feed/" git github)
     ;; AWS / Amazon DEs
     ("https://www.allthingsdistributed.com/atom.xml" aws distributed-systems)
     ("https://www.tbray.org/ongoing/ongoing.atom" systems standards)
     ("https://perspectives.mvdirona.com/feed/" aws infrastructure)
     ("https://aws.amazon.com/blogs/architecture/feed/" aws architecture)
     ("https://aws.amazon.com/blogs/compute/feed/" aws compute)
     ("https://aws.amazon.com/blogs/security/feed/" aws security)
     ;; Tech general
     ("https://news.ycombinator.com/rss" hn tech)
     ("https://lobste.rs/rss" lobsters tech)
     ("https://drewdevault.com/blog/index.xml" foss systems)
     ;; Personal
     ("https://sunhick.github.io/feed.xml" personal)
     ))
  :config
  ;; Use the default frame font (not variable-pitch)
  (add-hook 'elfeed-search-mode-hook (lambda () (setq-local line-spacing 4)))
  (add-hook 'elfeed-show-mode-hook
            (lambda ()
              (setq-local line-spacing 4)
              ;; Force monospace in article view (shr uses variable-pitch by default)
              (setq-local shr-use-fonts nil)
              ;; Limit image width to window width
              (setq-local shr-max-image-proportion 0.6)
              (face-remap-add-relative 'variable-pitch :family my/preferred-font)))
  (set-face-attribute 'elfeed-search-title-face nil :font (face-attribute 'default :font))
  (set-face-attribute 'elfeed-search-feed-face nil :font (face-attribute 'default :font))
  (set-face-attribute 'elfeed-search-tag-face nil :font (face-attribute 'default :font))

  ;; Open articles in eww (Emacs browser) instead of external browser
  (defun my/elfeed-open-in-eww ()
    "Open current elfeed entry URL in eww."
    (interactive)
    (let ((url (elfeed-entry-link elfeed-show-entry)))
      (when url (eww url))))

  (define-key elfeed-show-mode-map (kbd "b") #'my/elfeed-open-in-eww))

(use-package elfeed-org
  :defer t
  :after elfeed
  :config
  (elfeed-org))

;; ── SHR / EWW ──────────────────────────────────────────────────
;; Force shr (used by eww and elfeed) to respect the default Emacs font
(setq shr-use-fonts nil)

(add-hook 'eww-mode-hook
          (lambda ()
            (buffer-face-set 'default)))

;; ── Misc ────────────────────────────────────────────────────────

(use-package restclient :defer t)

;; ── Theme ───────────────────────────────────────────────────────
;; Ochre Dim, matching Ghostty and tmux. It isn't on MELPA yet, so load it
;; from the ochre-theme submodule at the root of the dotfiles repo. This file
;; is a symlink into that repo, hence `file-truename'.

(let* ((file (file-truename (or load-file-name buffer-file-name)))
       (root (locate-dominating-file file "ochre-theme"))
       (dir (and root (expand-file-name "ochre-theme/emacs" root))))
  (if (not (and dir (file-exists-p (expand-file-name "ochre-dim-theme.el" dir))))
      (display-warning 'dotfiles "No Ochre theme: run `git submodule update --init' in the dotfiles repo")
    (add-to-list 'custom-theme-load-path dir)
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme 'ochre-dim t)))

;; ── Eshell prompt ────────────────────────────────────────────────

(use-package eshell
  :ensure nil ; built-in
  :defer t
  :config
  (defun my/eshell-prompt ()
    "Custom eshell prompt: φ dirname ❯"
    (let* ((last-status eshell-last-command-status)
           (dir (abbreviate-file-name (eshell/pwd)))
           (basename (file-name-nondirectory (directory-file-name dir)))
           (basename (if (string= basename "") "~" basename))
           (green "#99b578")
           (red "#e2746b")
           (cyan "#63ae9d")
           (white "#c2b291"))
      (concat
       (propertize "φ" 'face `(:foreground ,(if (= last-status 0) green red)))
       " "
       (propertize basename 'face `(:foreground ,cyan))
       " "
       (propertize "❯" 'face `(:foreground ,white))
       " ")))

  (setq eshell-prompt-function #'my/eshell-prompt)
  (setq eshell-prompt-regexp "^φ .* ❯ ")
  (setq eshell-highlight-prompt nil))

;; ── Shell-mode (fix bash prompt rendering) ──────────────────────

(use-package shell
  :ensure nil ; built-in
  :defer t
  :config
  ;; Interpret ANSI color codes so bash prompt renders correctly
  (add-hook 'shell-mode-hook #'ansi-color-for-comint-mode-on)
  ;; Track directory changes from the shell
  (add-hook 'shell-mode-hook #'dirtrack-mode)
  ;; Match our prompt pattern for dirtrack
  (add-hook 'shell-mode-hook
            (lambda ()
              (setq dirtrack-list '("^φ \\(.*?\\) ❯ " 1)))))

(provide 'pkg-initializer)

;;; pkg-initializer.el ends here
