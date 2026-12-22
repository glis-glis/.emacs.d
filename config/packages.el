;;; packages.el --- Load packages -*- lexical-binding: t; -*-
;;; Commentary:

;; Copyright (C) 2021 Andreas Füglistaler
;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

;;; Code:

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Packages for Package management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 5))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(setq package-enable-at-startup nil)

;; Use-package for ease of configuration
(straight-use-package 'use-package)
(eval-when-compile (require 'use-package))

;; Needed to remove minor modes from bar
(use-package delight
  :straight t
  :config
  (delight '((outline-minor-mode nil "outline")
             (abbrev-mode nil "abbrev")
             (eldoc-mode nil "ElDoc")
             (counsel-mode nil "counsel"))))

;; Needed for key bindings
(use-package general
  :straight t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; REPL and eval helpers (R, Python, Janet)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; These are only thin dispatchers. The real work is done by the language
;; packages' own commands:
;;   R      -> ess-eval-line / ess-eval-region / ess-eval-buffer
;;   Python -> python-shell-send-statement (line) / -region / -buffer
;;   Janet  -> no built-in inferior REPL in janet-mode, hence the small
;;             comint wrapper below (ajrepl / ajnc are third-party alternatives)
;;
(require 'subr-x)

(defvar my/janet-repl-buffer-name "*janet-repl*"
  "Name of the Janet REPL buffer.")

(defun my/janet-repl ()
  "Start a Janet REPL in a comint buffer and switch to it."
  (interactive)
  (require 'comint)
  (let ((buf (get-buffer-create my/janet-repl-buffer-name)))
    (unless (comint-check-proc buf)
      (with-current-buffer buf
        (make-comint-in-buffer "janet" buf "janet" nil "-s")
        (comint-mode)
        (setq-local comint-prompt-regexp "^janet:[0-9]+:> ")
        (setq-local comint-input-ignoredups t)
        (setq-local comint-prompt-read-only t)
        (setq-local comint-process-echoes nil)))
    (pop-to-buffer buf)))

(defun my/janet-send-string (string)
  "Send STRING to the Janet REPL, starting it if necessary."
  (unless (comint-check-proc my/janet-repl-buffer-name)
    (my/janet-repl))
  (comint-send-string (get-buffer-process my/janet-repl-buffer-name)
                      (concat string "\n")))

(defun my/eval-line ()
  "Send the current line, or active region, to the REPL for this buffer."
  (interactive)
  (cond
   ((derived-mode-p 'ess-mode)
    (if (use-region-p)
        (ess-eval-region (region-beginning) (region-end))
      (ess-eval-line)))
   ((derived-mode-p 'python-mode)
    (unless (python-shell-get-process) (run-python))
    (cond
     ((use-region-p) (python-shell-send-region (region-beginning) (region-end)))
     ((fboundp 'python-shell-send-statement) (python-shell-send-statement))
     (t (python-shell-send-region (line-beginning-position) (line-end-position)))))
   ((derived-mode-p 'janet-mode)
    (my/janet-send-string
     (if (use-region-p)
         (buffer-substring-no-properties (region-beginning) (region-end))
       (string-trim (thing-at-point 'line t)))))
   (t (user-error "No REPL eval defined for this buffer"))))

(defun my/eval-buffer ()
  "Send the whole buffer to the REPL for this buffer."
  (interactive)
  (cond
   ((derived-mode-p 'ess-mode) (ess-eval-buffer))
   ((derived-mode-p 'python-mode)
    (unless (python-shell-get-process) (run-python))
    (python-shell-send-buffer))
   ((derived-mode-p 'janet-mode)
    (my/janet-send-string
     (buffer-substring-no-properties (point-min) (point-max))))
   (t (user-error "No REPL eval defined for this buffer"))))

(defun my/open-repl ()
  "Switch to (or start) the REPL for the current buffer's language."
  (interactive)
  (cond
   ((derived-mode-p 'ess-mode)
    (condition-case nil
        (ess-switch-to-inferior-or-script-buffer)
      (error (call-interactively #'R))))
   ((derived-mode-p 'python-mode)
    (let ((proc (python-shell-get-process)))
      (if proc (pop-to-buffer (process-buffer proc)) (run-python))))
   ((derived-mode-p 'janet-mode) (my/janet-repl))
   (t (user-error "No REPL defined for this buffer"))))

(defun my/evil-surround-visual (char)
  "Surround the visual selection using the pair registered for CHAR."
  (require 'evil-surround)
  (evil-surround-region (region-beginning) (region-end) 'inclusive char)
  (evil-exit-visual-state))

(defun my/evil-wrap-paren ()   (interactive) (my/evil-surround-visual ?\())
(defun my/evil-wrap-brace ()   (interactive) (my/evil-surround-visual ?\{))
(defun my/evil-wrap-bracket () (interactive) (my/evil-surround-visual ?\[))
(defun my/evil-wrap-angle ()   (interactive) (my/evil-surround-visual ?<))

;; RStudio-style keys: C-RET = line/region, C-S-RET = buffer.
;; GUI only: a terminal cannot send C-RET (it looks like RET).
(general-define-key
 :states '(normal insert emacs visual)
 "<C-return>"   #'my/eval-line
 "<C-S-return>" #'my/eval-buffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Vim imitation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package evil
  :straight t

  :custom
  (evil-want-C-u-scroll t)

  :init
  (setq evil-want-integration t
        evil-want-keybinding nil)
  (evil-mode 1)

  :config
  ;; Search result in center
  (defun my-center-line (&rest _)
    (evil-scroll-line-to-center nil))
  (advice-add 'evil-search-next :after #'my-center-line)
  (advice-add 'evil-search-previous :after #'my-center-line)

  ;; leader-key
  (evil-set-leader 'insert (kbd "C-,"))
  (evil-set-leader 'normal (kbd ","))
  (evil-set-leader 'motion (kbd ","))

  :general ;; General emacs- and evil- keybindings
  ("<leader>v" 'evil-window-vsplit
   "<leader>h" 'evil-window-split
   "<leader><tab>" 'evil-window-next
   "<leader><backtab>" 'evil-window-prev
   "<leader>>" 'evil-window-increase-width
   "<leader><" 'evil-window-decrease-width
   "<leader>=" 'balance-windows

   "<leader>w" 'save-buffer
   "<leader>q" 'evil-quit
   "<leader>Q" 'save-buffers-kill-emacs
   "<leader>k" 'kill-current-buffer
   "<leader>K" (lambda()
                 (interactive)
                 (mapc 'kill-buffer (delq (current-buffer) (buffer-list))))

   "<leader>i" 'imenu
   "<leader>s" 'ff-find-other-file
   "<leader>c" #'my/ninja-compile
   "<leader>C" #'recompile
   "<leader>R" #'my/open-repl)
  (:states 'motion
   "gb" 'pop-global-mark))

;; Some needed stuff for vim imitation
(use-package evil-collection
  :after evil
  :straight t
  :custom
  (evil-collection-setup-minibuffer t)
  (evil-collection-want-unimpaired-p nil)
  :config
  (evil-collection-init))

;; Jump from opening keyword to closing keyword
(use-package evil-matchit
  :after evil
  :straight t
  :delight
  :config
  (global-evil-matchit-mode 1))

;; Surround selected text with (), {}, [], "", ...
(use-package evil-surround
  :straight t
  :config
  (global-evil-surround-mode 1)
  (setq-default evil-surround-pairs-alist
                (append '((?\( . ("(" . ")"))
                          (?\[ . ("[" . "]"))
                          (?\{ . ("{" . "}"))
                          (?< . ("<" . ">")))
                        evil-surround-pairs-alist))
  (general-define-key
   :states 'visual
   "(" #'my/evil-wrap-paren
   "{" #'my/evil-wrap-brace
   "[" #'my/evil-wrap-bracket
   "<" #'my/evil-wrap-angle))

(defun my/ninja-build-dir ()
  "Return the directory holding build.ninja for the current buffer, or nil.
Looks for build.ninja in the current tree, then for build/build.ninja
in a parent (the usual out-of-tree layout)."
  (or (locate-dominating-file default-directory "build.ninja")
      (let ((root (locate-dominating-file default-directory "build/build.ninja")))
        (and root (expand-file-name "build/" root)))))

(defun my/ninja-compile ()
  "Compile the current project with ninja."
  (interactive)
  (let ((dir (my/ninja-build-dir)))
    (unless dir
      (user-error "No build.ninja found above %s" default-directory))
    (compile (format "ninja -C %s" (shell-quote-argument dir)))))

;; Do redu correctly
(use-package undo-fu
  :straight t
  :general
  (:states 'normal
   "u" 'undo-fu-only-undo
   "C-r" 'undo-fu-only-redo
   "U" 'undo-fu-only-redo))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Appearance Packages
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Color theme
(use-package eclipse-theme
  :straight t
  :config
  (load-theme 'eclipse t)
  (set-face-italic 'font-lock-comment-face t))

;; Show indentation with line
(use-package highlight-indent-guides
  :straight t
  :delight
  :init
  (add-hook 'prog-mode-hook 'highlight-indent-guides-mode)
  (setq highlight-indent-guides-auto-character-face-perc 30
        highlight-indent-guides-method 'character))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Completion and outline Packages
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Auto-complete
(use-package company
  :straight t
  :delight
  :init (add-hook 'after-init-hook 'global-company-mode)
  :config
  (setq company-backends (delete 'company-semantic company-backends))
  (setq-default company-dabbrev-downcase 0        ;; Case sensitive
                company-idle-delay 0              ;; No delay
                company-minimum-prefix-length 2)  ;; Start after 2 characters

  :general
  (company-active-map
   "<tab>" 'company-complete-common-or-cycle ;; cycle with tab
   "<backtab>" 'company-select-previous))

(use-package company-math
  :straight t
  :after company
  :config
  (add-to-list 'company-backends 'company-math-symbols-unicode)
  (add-to-list 'company-backends 'company-latex-commands))

;; Minibuffer completion
(use-package ivy
  :straight t
  :delight

  :config
  (ivy-mode 1)
  (setq ivy-count-format "%d/%d ")

  :general
  ("<leader>b" 'ivy-switch-buffer))

(use-package swiper
  :straight t
  :general
  (:states 'motion
   "/" 'swiper))

;; Ivy-enhanced versions of common Emacs
(use-package counsel
  :straight t
  :delight
  :config
  (counsel-mode 1)
  :general
  ("<leader>e" 'counsel-find-file
   "<leader>f" 'counsel-git
   "<leader>g" 'counsel-git-grep
   "<leader>z" (lambda () (interactive) (counsel-fzf nil "/data"))))

(use-package treemacs
  :straight t
  :config
  (define-key treemacs-mode-map [mouse-1] #'treemacs-single-click-expand-action)
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  :general
  ("<leader>t" 'treemacs))

(use-package treemacs-evil
  :straight t
  :after (treemacs evil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Programming Packages
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Syntax checking
(use-package flycheck
  :straight t
  :delight
  :config
  (global-flycheck-mode)
  :general
  ("<leader>n" 'flycheck-next-error
   "<leader>p" 'flycheck-previous-error))

;; Dlang
(use-package d-mode
  :straight t)

;; Dlang run unittests
(use-package flycheck-d-unittest
  :after (flycheck d-mode)
  :straight t
  :config
  (setup-flycheck-d-unittest))

;; Lua
(use-package lua-mode
  :straight t)

;; Raku
(use-package raku-mode
  :defer t
  :straight t)

;; Lsp mode
(use-package lsp-mode
  :straight t
  :general
  ("<leader>r" #'lsp-rename
   "<leader>a" #'lsp-execute-code-action
   "<leader>-" #'lsp-find-references)
  :config
  (add-hook 'c-mode-common-hook #'lsp)
  (add-hook 'd-mode-hook  #'lsp)
  (add-hook 'lua-mode-hook  #'lsp)
  (add-hook 'sh-mode-hook   #'lsp)
  (add-hook 'python-mode-hook #'lsp)
  (add-hook 'tex-mode-hook #'lsp)
  (add-hook 'latex-mode-hook #'lsp)
  :init
  (setq lsp-modeline-diagnostics-enable nil))

(use-package lsp-latex
  :straight t)

(use-package lsp-treemacs
  :straight t)

(use-package smart-compile
  :straight t)

(use-package cmake-mode
  :straight t)

(use-package wgrep
  :straight t)

(use-package markdown-mode
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode))
  :init (setq markdown-command "/usr/bin/multimarkdown"))

(use-package racket-mode
  :straight t
  :init
  (add-hook 'racket-xp-mode-hook
            (lambda ()
              (remove-hook 'pre-redisplay-functions
                           #'racket-xp-pre-redisplay
                           t)))
  :config
  (add-hook 'racket-mode-hook #'racket-xp-mode))

;; Janet
(use-package janet-mode
  :straight t)

;; R
(use-package ess
  :straight t
  :config
  (setq ess-indent-with-fancy-comments nil))

;; Python (built-in python.el; REPL started on first eval)
(use-package python
  :straight nil
  :ensure nil
  :config
  (setq python-shell-interpreter "python3"))

(use-package eat
  :straight t
  :custom
  (eat-kill-buffer-on-exit t)
  :general
    ("<leader>E" #'eat-other-window)   )

;; Re-read files changed on disk (Claude Code, git checkout, anything)
(global-auto-revert-mode 1)
(setq auto-revert-interval 1        ;; only matters where no file notifications
      auto-revert-verbose nil       ;; don't echo every revert
      global-auto-revert-non-file-buffers t)  ;; dired buffers too

;; Show VCS hunks in the fringe so you see what changed, git-style
(use-package diff-hl
  :straight t
  :init
  (setq diff-hl-side 'left)
  :hook
  ((prog-mode . diff-hl-mode)
   (text-mode . diff-hl-mode)
   (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (diff-hl-flydiff-mode 1))         ;; updates as you type/change

(use-package magit
  :straight t
  :general
  ("<leader>G" 'magit-status))

(provide 'packages)
;;; packages.el ends here
