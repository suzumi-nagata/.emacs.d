;;; init.el --- my init config
;;
;; Copyright (C) 2021 Suzumi Nagata
;;
;; Author: Suzumi Nagata <http://github/suzumi-nagata>
;; Maintainer: Suzumi Nagata <suzumi.nag@gmail.com>
;; Created: January 15, 2021
;; Modified: January 15, 2021
;; Version: 0.0.1
;; Keywords:
;; Homepage: https://github.com/nagata/init
;; Package-Requires: ((emacs 27.1) (cl-lib "0.5"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  description
;;
;;; Code:

;; Uncomment to debug
;; (setq debug-on-error t)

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

(straight-use-package 'use-package)

;; add ~/.emacs.d/lisp to load the rest of configuration files
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Prefer a newer .el over an older .elc.  Without this, editing a source
;; file and restarting silently keeps running the stale compiled version.
(setq load-prefer-newer t)

;; Disable native comp warnings
(setq-default warning-minimum-level :emergency)

(require 'custom-functions)
(my/autosave-backup-dirs)

(require 'modeline)
(require 'init-org)
(require 'init-gcal)
(use-package s :straight t)
(require 'org-protocol-capture-html)

(setq package-install-upgrade-built-in t)

(progn (unload-feature 'transient t) (require 'transient))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;                             Global Keybindings                              ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(global-set-key (kbd "C-x k") 'kill-current-buffer)
(global-set-key (kbd "C-x 2") (lambda () (interactive)(split-window-vertically) (other-window 1)))
(global-set-key (kbd "C-x 3") (lambda () (interactive)(split-window-horizontally) (other-window 1)))

(global-set-key (kbd "C-x M-f") 'close-wrong-buffer-and-find-file)
(global-set-key (kbd "C-x C-b") 'ibuffer)

(global-set-key (kbd "C-c k w") 'bk/kill-inner-word)
(global-set-key (kbd "C-c y y") 'bk/copy-whole-line)

(global-set-key (kbd "C-c ç") 'org-capture)
(global-set-key (kbd "C-c d") 'duplicate-line)
(global-set-key (kbd "C-c m") 'mc/mark-all-like-this)
(global-set-key (kbd "C-c r") 'replace-string)
(global-set-key (kbd "C-c R") 'query-replace)
(global-set-key (kbd "C-c l") (lambda() (interactive) (yas-deactivate-extra-mode 'latex-mode) (message "latex snippets deactivated")))
(global-set-key (kbd "C-c L") (lambda() (interactive) (yas-activate-extra-mode 'latex-mode) (message "latex snippets activated")))

(global-set-key (kbd "C-c b") (lambda() (interactive) (my-insert-pair  "\[" "\]")))
(global-set-key (kbd "C-c v") (lambda() (interactive) (my-insert-pair  "\{" "\}")))
(global-set-key (kbd "C-c u") (lambda() (interactive) (my-insert-pair  "\<" "\>")))
(global-set-key (kbd "C-c c") 'insert-curly-braces)
(global-set-key (kbd "C-c p") 'insert-parentheses)
(global-set-key (kbd "C-c e") (lambda() (interactive) (my-insert-pair  "\"" "\"")))

(global-set-key (kbd "C-c x i") 'ag-project)
(global-set-key (kbd "C-c x u") 'dumb-jump-go)
(global-set-key (kbd "C-c x ç") 'xref-find-references)
(global-set-key (kbd "C-c x o") 'xref-find-definitions)
(global-set-key (kbd "C-c x p") 'xref-pop-marker-stack)
(global-set-key (kbd "C-c x j") 'lsp-ivy-workspace-symbol)
(global-set-key (kbd "C-c x l") 'lsp-execute-code-action)

(global-set-key (kbd "C-M-p") 'xref-pop-marker-stack)
(global-set-key (kbd "C-M-'") 'org-toggle-inline-images)

(global-set-key (kbd "C-q") 'er/expand-region)
(global-set-key (kbd "C-r") 'mark-next-like-this)
(global-set-key (kbd "C-ç") 'other-window)
(global-set-key (kbd "C-s") 'swiper)
(global-set-key (kbd "C-w") 'kill-region-or-backward-word)

(global-set-key (kbd "M-p") 'move-line-up)
(global-set-key (kbd "M-n") 'move-line-down)
(global-set-key (kbd "M-ç") 'avy-goto-char)

(global-set-key (kbd "M-H") 'windmove-left)
(global-set-key (kbd "M-J") 'windmove-down)
(global-set-key (kbd "M-K") 'windmove-up)
(global-set-key (kbd "M-L") 'windmove-right)

(global-set-key (kbd "M-S-<right>") 'enlarge-window-horizontally)
(global-set-key (kbd "M-S-<left>") 'shrink-window-horizontally)
(global-set-key (kbd "M-S-<down>") 'shrink-window)
(global-set-key (kbd "M-S-<up>") 'enlarge-window)

(global-set-key "\C-x\C-m" 'compile)

(global-set-key (kbd "<f1>") 'find-file-project-root)
(global-set-key (kbd "<f2>") 'display-line-numbers-mode)
(global-set-key (kbd "<f5>") 'x509-viewkey)
(global-set-key (kbd "<f6>") 'x509-viewasn1)
(global-set-key (kbd "<f7>") 'x509-viewcrl)
(global-set-key (kbd "<f8>") 'x509-viewcert)
(global-set-key (kbd "<f9>") 'copy-current-line-position-to-clipboard)
(global-set-key (kbd "<f10>") 'lsp-workspace-restart)
(global-set-key (kbd "<f11>") 'find-magit-project-root)
(global-set-key (kbd "<f12>") 'org-agenda)

(global-set-key (kbd "C-x b") 'switch-to-buffer)
(global-set-key (kbd "C-x C-f") 'find-file)
(global-set-key (kbd "C-x g") 'magit-status)

(global-set-key (kbd "C-o") 'open-line-with-reindent)

(global-set-key (kbd "<escape>") #'turn-on-evil-mode)

(global-set-key (kbd "C-c n l") 'org-roam-buffer-toggle)
(global-set-key (kbd "C-c n i") 'org-roam-node-insert)
(global-set-key (kbd "C-c n f") 'org-roam-node-find)
(global-set-key (kbd "C-c n k") (lambda() (interactive)(find-file "~/Org/roam/20210117203010-index.org")))
(global-set-key (kbd "C-c n ç") 'org-roam-capture)
(global-set-key (kbd "C-c n d") 'deft)
(global-set-key (kbd "C-c n a") 'orb-note-actions)
(global-set-key (kbd "C-c n j") 'org-roam-dailies-capture-today)

(global-set-key (kbd "C-c M-e") 'emojify-insert-emoji)
(global-set-key (kbd "C-c M-t") 'google-translate-query-translate)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;                                  appearance                                 ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Default font
;; (set-frame-font "Input Mono Compressed 11" nil t)
(add-to-list 'default-frame-alist '(font . "Input Mono Compressed 11"))

;; Base theme
(if (display-graphic-p)
    (progn
      ;; (add-to-list 'default-frame-alist '(fullscreen . maximized))
      (use-package dracula-theme
        :straight (dracula-theme :type git :host github :repo "dracula/emacs"
                                 :fork (:host github
                                        :repo "suzumi-nagata/dracula")))
      (load-theme 'dracula t))
  (progn
    (use-package monokai-theme :straight t)
    (load-theme 'monokai t))
  )

;; Faces color configurations
(when (display-graphic-p)
  (custom-set-faces
   '(highlight ((t (:background "orange" :foreground "black"))))
   '(bold ((t (:foreground "orange" :weight bold))))
   '(show-paren-match ((t (:background "orange" :foreground "black" :weight extra-bold))))
   '(default ((t (:background "#131417"))))
   ;; org mode
   '(org-level-1 ((t (:inherit outline-1 :height 1.15))))
   '(org-level-2 ((t (:inherit outline-2 :height 1.1))))
   '(org-level-3 ((t (:inherit outline-3 :height 1.05))))
   '(org-level-4 ((t (:inherit outline-4 :height 1.0))))
   '(org-level-5 ((t (:inherit outline-5 :height 1.0))))
   '(org-level-5 ((t (:inherit outline-5 :height 1.0))))
   '(org-hide ((t (:background "#131417" :foreground "#131417"))))
   '(org-agenda-date ((t (:background "gray4" :foreground "ForestGreen"))))
   '(org-agenda-date-today ((t (:background "orange" :foreground "#300b66"))))
   '(org-agenda-date-weekend ((t (:background "#97BC62" :foreground "NavyBlue"))))
   '(org-block-begin-line ((t (:background "#606c7d"))))
   '(org-block-end-line ((t (:background "#606c7d"))))
   '(org-block ((t (:background "#323f4f"))))
   '(org-verbatim ((t (:inherit shadow :foreground "DarkGoldenrod1" :box (:line-width 1 :color "grey75" :style pressed-button)))))
   ;; '(org-link ((t (:inherit org-link :foreground "dark orange"))))
   '(org-list-dt ((t (:foreground "#97FF62" :weight bold))))
   '(ediff-odd-diff-A ((t (:background "#0a2832"))))
   '(ediff-even-diff-A ((t (:background "#0a2832"))))
   '(ediff-odd-diff-B ((t (:background "#0a2832"))))
   '(ediff-even-diff-B ((t (:background "#0a2832"))))
   ;; muted green bg and explicitly unset the foreground so syntax
   ;; highlighting shows through (theme specs are layered, so just omitting
   ;; :foreground would still inherit Dracula's dark text).
   '(ediff-current-diff-B ((t (:background "#0b2014" :foreground unspecified))))
   '(ediff-fine-diff-B ((t (:background "#1a4a2e" :foreground unspecified))))
   ))

(set-face-attribute  'mode-line
              nil
              :foreground "LawnGreen"
              :background "#0a2832"
              :box '(:line-width 1 :style released-button))
(set-face-attribute  'mode-line-inactive
              nil
              :foreground "ForestGreen"
              :background "gray4"
              :box '(:line-width 1 :style released-button))

;; GUI
(when (display-graphic-p)
  (add-to-list 'default-frame-alist '(background-color . "#131417"))
  (set-face-attribute 'fringe nil :background nil)
  )

;; Terminal
(unless (display-graphic-p)
  (set-face-attribute 'region nil :background "blue")
  )

; General Appearance ;;;;;;;;;;;;;;;;;;

;; Disable the scroll bar
(scroll-bar-mode -1)
;; Disable toolbar
(tool-bar-mode -1)
;; Disable menu bar
(menu-bar-mode -1)
;; Show parenthesis match
(show-paren-mode 1)
;; Disable the bell animation
(setq visible-bell nil)
(setq ring-bell-function #'ignore)
;; Overwrite selected text
(delete-selection-mode t)
;; Disable the startup screen
(setq inhibit-startup-screen t)
;; No more typing the whole yes or no. Just y or n will do.
(fset 'yes-or-no-p 'y-or-n-p)
;; Remember window layout
(winner-mode)
;; Raise undo-limit to 80Mb
(setq undo-limit 80000000)
;; Smooth scrolling lines
(setq scroll-conservatively 100)
(setq split-height-threshold nil)
(setq split-width-threshold 80)
;; Use utf-8 as default coding system
(setq locale-coding-system 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(set-selection-coding-system 'utf-8)
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(setq default-buffer-file-coding-system 'utf-8)
(require 'iso-transl)
;; Indentation Style
(setq-default tab-width 4)
(setq-default indent-tabs-mode nil)
(setq-default tab-always-indent t)
(setq c-default-style "linux" c-basic-offset 4)
(setq kill-ring-max 100)
;; Makes *scratch* empty.
(setq initial-scratch-message "")
;; Removes *messages* from the buffer.
(setq-default message-log-max nil)
(kill-buffer "*Messages*")
;; Removes *Completions* from buffer after you've opened a file.
(add-hook 'minibuffer-exit-hook
          '(lambda () (let ((buffer "*Completions*"))
                        (and (get-buffer buffer)
                             (kill-buffer buffer)))))
;; Pretty way to show buffers with same name
(require 'uniquify)
(setq uniquify-buffer-name-style 'reverse)
(setq uniquify-separator " • ")
(setq uniquify-after-kill-buffer-p t)
(setq parens-require-spaces nil)
(setq uniquify-ignore-buffers-re "^\\*")
;; If truncate-lines is true, there is no "visual line break"
;; If word-wrap is ture, words are wrapped on space
(add-hook 'org-mode-hook '(lambda () (setq truncate-lines nil
                                           word-wrap t)))
(add-hook 'prog-mode-hook '(lambda () (setq truncate-lines t
                                            word-wrap nil)))
;; Divide windows equaly when splitting
(setq window-combination-resize t)

;; Note, on a newly installed OS, there is a need to run
;; M-x all-the-icons-install-fonts
;; To install the required fonts
(use-package all-the-icons :straight t)

(use-package emojify :straight t :hook (after-init . global-emojify-mode))

(setq-default display-line-numbers-type 'relative)
(setq-default display-line-numbers-mode)
;; (add-hook 'prog-mode-hook 'display-line-numbers-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;        productivity packages       ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package ivy :straight t
  :init (ivy-mode 1)
  :config
  (setq ivy-ignore-buffers '("\\` " "\\`\\*"))
  (setq ivy-count-format "%d/%d ")
  (setq ivy-initial-inputs-alist nil))
(use-package counsel :straight t
  :bind (("M-x" . counsel-M-x)))
;; IDO-style directory navigation
(define-key ivy-minibuffer-map (kbd "RET") #'ivy-alt-done)
(define-key ivy-minibuffer-map (kbd "<tab>") #'ivy-partial-or-done)
(dolist (k '("C-j" "C-RET"))
  (define-key ivy-minibuffer-map (kbd k) #'ivy-immediate-done))
(use-package ws-butler :straight t :config (add-hook 'prog-mode-hook #'ws-butler-mode))
(use-package expand-region :straight t)
(use-package mark-multiple :straight t)
(use-package swiper :straight t)
(use-package avy :straight t)
(use-package sudo-edit :straight t)
(use-package subword :straight t
  :config
  (global-subword-mode 1))
(use-package rainbow-mode :straight t :hook prog-mode)
(use-package rainbow-delimiters :straight t :init (add-hook 'prog-mode-hook #'rainbow-delimiters-mode))
(use-package dumb-jump :straight t)
(use-package multiple-cursors :straight t)
;; (use-package beacon :straight t :config (beacon-mode 1))
(use-package f :straight t)
(use-package sudo-edit :straight t)
(use-package projectile :straight t
  :init (projectile-mode +1)
  :bind (:map projectile-mode-map ("M-s" . projectile-command-map)))

(use-package ibuffer-vc :straight t
  :config
  (add-hook 'ibuffer-hook
            (lambda ()
              (ibuffer-vc-set-filter-groups-by-vc-root)
              (unless (eq ibuffer-sorting-mode 'alphabetic)
                (ibuffer-do-sort-by-alphabetic)))))

(use-package golden-ratio-scroll-screen :straight t)
(global-set-key [remap scroll-down-command] 'golden-ratio-scroll-screen-down)
(global-set-key [remap scroll-up-command] 'golden-ratio-scroll-screen-up)

(use-package hl-todo :straight t
  :init (setq hl-todo-keyword-faces
              '(("TODO"   . "#FF0000")
                ("FIXME"  . "#FF0000")
                ("DEBUG"  . "#A020F0")
                ("GOTCHA" . "#FF4500")
                ("STUB"   . "#1E90FF")))
  :hook (prog-mode . hl-todo-mode))

(use-package vlf :straight t)
(use-package ag :straight t)
(use-package xclip :straight t :init (xclip-mode 1))
(use-package hl-line :straight t :init (when (display-graphic-p) (global-hl-line-mode 1)))
(use-package yasnippet :straight t
  :config
  (use-package yasnippet-snippets :straight t)
  (yas-reload-all)
  :init (yas-global-mode 1))
(use-package flycheck :straight t :config (add-hook 'after-init-hook #'global-flycheck-mode))
(use-package magit :straight t
  :config
  (setq git-commit-summary-max-length 50)
  (setq magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (add-hook 'git-commit-mode-hook #'(lambda ()
                                    (ispell-change-dictionary "en_US")
                                    (flyspell-mode))))
(require 'ispell)
(setq ispell-program-name "/usr/bin/aspell")

(setq ediff-window-setup-function 'ediff-setup-windows-plain)

(defun show-trailing-whitespace ()
  "Enable display of trailing whitespace in this buffer."
  (setq-local show-trailing-whitespace t))
(dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook))
  (add-hook hook 'show-trailing-whitespace))
;; (use-package vterm :straight t)

(use-package ghostel
  :straight t
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

(defun close-wrong-buffer-and-magit ()
  "Close current buffer and find file from current path."
  (interactive)
  (let ((dirname (buffer-name)))
  (magit-status)
  (kill-buffer dirname)))
(defun find-magit-project-root (project)
  "Open magit starting from a PROJECT root."
  (interactive (list (completing-read
                      "Select a project: "
                      projects-roots-path
                      nil t)))
  (find-file (cdr (assoc project projects-roots-path)))
  (close-wrong-buffer-and-magit))

(use-package evil
  :straight t
  :hook (after-init . evil-mode)
  :init
  ;; use emacs bindings in insert-mode
  (setq evil-disable-insert-state-bindings t)
  (setq evil-want-keybinding nil)
  :config
  (evil-define-key 'normal global-map "q" 'er/expand-region)
  (evil-define-key 'normal global-map "ç" 'other-window)
  (evil-define-key 'normal global-map "m" 'back-to-indentation)
  (evil-define-key 'normal global-map (kbd "C-a") 'evil-beginning-of-line)
  (evil-define-key 'normal global-map (kbd "C-e") 'evil-last-non-blank)
  (evil-define-key 'normal global-map (kbd "C-v") 'golden-ratio-scroll-screen-down)
  (evil-define-key 'normal global-map (kbd "M-v") 'golden-ratio-scroll-screen-up)
  ;; (evil-define-key 'normal global-map (kbd "y") 'kill-ring-save)
  (evil-define-key 'normal global-map (kbd "p") 'yank)
  (define-key org-agenda-mode-map "h" 'evil-backward-char)
  (define-key org-agenda-mode-map "j" 'evil-next-line)
  (define-key org-agenda-mode-map "k" 'evil-previous-line)
  (define-key org-agenda-mode-map "l" 'evil-forward-char)
  (define-key org-agenda-mode-map "f" 'org-agenda-redo-all)
  (define-key org-agenda-mode-map "a" 'org-agenda-redo-all)
  )

(use-package framemove
  :config (setq framemove-hook-into-windmove t)
  :straight t)

(use-package s :straight t)

(use-package google-this :straight t
  :config
  (google-this-mode 1))

(use-package google-translate :straight t
  :config
  ;; Seems like this is an ongoing problem with google api updates,
  ;; see: https://github.com/atykhonov/google-translate/issues/52
  (defun google-translate--search-tkk () "Search TKK." (list 430675 2721866130))
  (setq google-translate-backend-method 'curl))

(use-package evil-surround :straight t
  :config
  (global-evil-surround-mode 1))

(use-package evil-collection
  :straight t
  :config
  (setq-default evil-collection-company-use-tng nil)
  (setq-default evil-collection-calendar-want-org-bindings t)
  (setq-default evil-collection-outline-bind-tab-p t)
  (setq evil-collection-mode-list
        '(2048-game ag alchemist anaconda-mode apropos arc-mode auto-package-update bm bookmark
                    (buff-menu "buff-menu")
                    calc calendar cider cmake-mode comint company compile consult
                    (custom cus-edit)
                    cus-theme dashboard daemons deadgrep debbugs debug devdocs dictionary diff-mode dired dired-sidebar disk-usage distel doc-view docker ebib edbi edebug eglot explain-pause-mode elfeed elisp-mode elisp-refs elisp-slime-nav embark emms epa ert eshell eval-sexp-fu evil-mc eww finder flycheck flymake free-keys geiser ggtags git-timemachine gnus go-mode grep guix hackernews helm help helpful hg-histedit hungry-delete ibuffer image image-dired image+ imenu imenu-list
                    (indent "indent")
                    indium info ivy js2-mode leetcode lispy log-edit log-view lsp-ui-imenu lua-mode kotlin-mode macrostep man magit magit-todos monky mpdel mu4e mu4e-conversation neotree newsticker notmuch nov
                    (replace)
                    omnisharp org-present zmusic osx-dictionary outline p4
                    (package-menu package)
                    pass
                    (pdf pdf-view)
                    popup proced
                    (process-menu simple)
                    prodigy profiler python quickrun racer racket-describe realgud reftex restclient rg ripgrep rjsx-mode robe rtags ruby-mode scroll-lock sh-script shortdoc simple slime sly speedbar tab-bar tablist tabulated-list tar-mode telega
                    (term term ansi-term multi-term)
                    tetris thread tide timer-list transmission trashed tuareg typescript-mode vc-annotate vc-dir vc-git vdiff view vlf vterm w3m wdired wgrep which-key woman xref youtube-dl
                    (ztree ztree-diff)
                    xwidget))
  (evil-collection-init))

(use-package evil-org :straight t
  :after org
  :config
  (evil-org-set-key-theme '(textobjects navigation todo))
  :hook (org-mode . evil-org-mode))

(use-package evil-easymotion
  :straight t
  :config
  (evilem-default-keybindings "SPC"))

(use-package diff-hl
  :straight t
  :config
  (global-diff-hl-mode))

(use-package blamer
  :straight t
  :bind (("s-c" . blamer-show-commit-info))
  :defer 20
  :custom
  (blamer-idle-time 0.3)
  (blamer-min-offset 70)
  :custom-face
  (blamer-face ((t :foreground "#7a88cf"
                    :background nil
                    :height 100
                    :italic t)))
  :config
  (global-blamer-mode 1))

(save-place-mode 1)

(setq global-auto-revert-non-file-buffers t)
(setq global-auto-revert-mode t)

(use-package smex :straight t
  :config
  (require 'smex)
  (smex-initialize))

(use-package insert-shebang :straight t :defer 1)

(use-package x509-mode :straight t)

(use-package yaml-mode :straight t)

;; (use-package reformatter :straight t)

(use-package djvu :straight t)

(add-hook 'markdown-mode-hook '(lambda () (setq-local fill-column 90)))

(use-package obsidian
  :straight t
  :custom
  ;; location of obsidian vault
  (obsidian-directory "~/garden/content/")
  (obsidian-daily-notes-directory "~/garden/content/Dailies")

  ;; Default location for new notes from `obsidian-capture'
  (obsidian-inbox-directory "Notes")
  ;; Templates, shared with the Obsidian core Templates plugin
  (obsidian-templates-directory "templates")
  ;; Useful if you're going to be using wiki links
  (markdown-enable-wiki-links t)

  :init
  (add-hook 'markdown-mode-hook
            (lambda ()
              (let ((vault-path (file-truename "~/garden/content/"))
                    (file-path (and buffer-file-name (file-truename buffer-file-name))))
                (when (and file-path (string-prefix-p vault-path file-path))
                  (require 'obsidian)
                  (obsidian-mode 1)
                  (obsidian-backlinks-mode 1)))))

  :config
  (require 'obsidian-qmd)

  ;; The vault is the zettelkasten: literature notes go to Literature/,
  ;; permanent notes to Notes/, both stamped from content/templates/.
  (defun my/obsidian-new-note ()
    "Create a permanent note in the vault from `templates/note.md'."
    (interactive)
    (let* ((title (read-from-minibuffer "Claim (the note's title): "))
           (file (expand-file-name (concat title ".md")
                                   (expand-file-name "Notes" obsidian-directory))))
      (with-current-buffer (find-file file)
        (unless (file-exists-p file)
          (obsidian-apply-template
           (expand-file-name (concat obsidian-templates-directory "/note.md")
                             obsidian-directory)))
        (save-buffer))))

  (defun my/citar-markdown-note (key entry)
    "Create a markdown literature note for KEY from ENTRY.
Fills `Literature/<citekey>.md' from `templates/literature.md' in the
vault, substituting the same {{placeholders}} the Obsidian citation
plugin understands."
    (let* ((file (expand-file-name (concat key ".md")
                                   (car citar-notes-paths)))
           (template (expand-file-name "templates/literature.md" obsidian-directory))
           (fields `(("citekey" . ,key)
                     ("title" . ,(or (citar-get-value "title" entry) ""))
                     ("authorString" . ,(or (citar-get-value "author" entry) ""))
                     ("year" . ,(or (citar-get-value "year" entry) ""))
                     ("containerTitle" . ,(or (citar-get-value "journaltitle" entry)
                                              (citar-get-value "booktitle" entry)
                                              ""))
                     ("DOI" . ,(or (citar-get-value "doi" entry) ""))
                     ("URL" . ,(or (citar-get-value "url" entry) "")))))
      (with-current-buffer (find-file file)
        (erase-buffer)
        (insert-file-contents template)
        (pcase-dolist (`(,placeholder . ,value) fields)
          (goto-char (point-min))
          (while (search-forward (format "{{%s}}" placeholder) nil t)
            (replace-match value t t)))
        (save-buffer))))

  (defun my/obsidian-course-names ()
    "Return the names of the course notes under `Courses/' in the vault."
    (let ((dir (expand-file-name "Courses" obsidian-directory)))
      (when (file-directory-p dir)
        (sort (mapcar #'file-name-base
                      (directory-files dir t "\\`[^.#].*\\.md\\'"))
              #'string<))))

  (defun my/reading-unit-slug (string)
    "Return STRING as a lowercase, filename-safe unit id."
    (let ((slug (downcase (string-trim string))))
      (setq slug (replace-regexp-in-string "[^a-z0-9._-]+" "-" slug))
      (setq slug (replace-regexp-in-string "\\`[-._]+\\|[-._]+\\'" "" slug))
      (if (string-empty-p slug) "unit" slug)))

  ;; Capture templates, in the spirit of `org-capture'.  `C-c n ç' prompts
  ;; for one of these, asks for a title, and stamps a new note from the
  ;; matching file in `templates/'.  The first entry is the default, so RET
  ;; at the prompt keeps the old plain-note behaviour.
  (defvar my/obsidian-capture-templates
    '((:name "Permanent note" :template "note.md" :directory "Notes")
      (:name "Course" :template "course.md" :directory "Courses")
      (:name "Grimoire entry" :template "grimoire-entry.md"
        :directory "SRS Grimoire" :number t)
      (:name "Grimoire pre-op" :template "grimoire-pre-op.md"
        :directory "SRS Grimoire" :number t)
      (:name "Grimoire recovery" :template "grimoire-recovery.md"
        :directory "SRS Grimoire" :number t)
      (:name "Grimoire ritual" :template "grimoire-ritual.md"
        :directory "SRS Grimoire" :number t))
    "Templates offered by `my/obsidian-capture'.
Each entry is a plist with a display :name, the :template file in
`obsidian-templates-directory', and the target :directory.  With
:number non-nil the note is named NNN-slug.md and its title is
prefixed with the entry number (used by the SRS Grimoire).")

  (defun my/obsidian--capture-entry ()
    "Prompt for a capture template and return its plist."
    (let* ((choices (mapcar (lambda (entry)
                              (cons (plist-get entry :name) entry))
                            my/obsidian-capture-templates))
           (default (plist-get (car my/obsidian-capture-templates) :name)))
      (cdr (assoc (completing-read "Capture: " choices nil t nil nil default)
                  choices))))

  (defun my/obsidian--next-grimoire-number (dir)
    "Return the next free grimoire entry number for DIR."
    (let ((number 0))
      (when (file-directory-p dir)
        (dolist (file (directory-files dir t "\\`[0-9]+-.*\\.md\\'"))
          (setq number (max number
                            (string-to-number (file-name-nondirectory file))))))
      (1+ number)))

  (defun my/obsidian--insert-template (template title)
    "Insert TEMPLATE at point, substituting TITLE, date and time."
    (let ((text (with-temp-buffer
                  (insert-file-contents template)
                  (buffer-string)))
          (date (format-time-string "%Y-%m-%d"))
          (time (format-time-string "%H:%M:%S")))
      (dolist (pair `(("{{title}}" . ,title)
                      ("{{date}}" . ,date)
                      ("{{time}}" . ,time)))
        (setq text (replace-regexp-in-string
                    (regexp-quote (car pair)) (cdr pair) text t t)))
      (goto-char (point-min))
      (insert text)))

  (defun my/obsidian-capture ()
    "Create a new vault note from a template, like `org-capture'."
    (interactive)
    (let* ((entry (my/obsidian--capture-entry))
           (title (string-trim (read-from-minibuffer "Title: ")))
           (dir (expand-file-name (plist-get entry :directory) obsidian-directory))
           (template (expand-file-name
                      (concat obsidian-templates-directory "/"
                              (plist-get entry :template))
                      obsidian-directory))
           (number (and (plist-get entry :number)
                        (my/obsidian--next-grimoire-number dir)))
           (note-title (if number (format "%03d - %s" number title) title))
           (file (expand-file-name
                  (if number
                      (format "%03d-%s.md" number (my/reading-unit-slug title))
                    (concat title ".md"))
                  dir)))
      (when (string-empty-p title)
        (user-error "A title is required"))
      (when (file-exists-p file)
        (user-error "Note already exists: %s"
                    (file-relative-name file obsidian-directory)))
      (make-directory dir t)
      (with-current-buffer (find-file file)
        (my/obsidian--insert-template template note-title)
        (save-buffer))
      (message "Created %s" (file-relative-name file obsidian-directory))))

  (defun my/citar-create-unit-note (key course unit title)
    "Create or open a reading unit note for KEY.
COURSE is the course note's file name without extension, or an
empty string for a source that is not part of a course.  UNIT is
the unit id (e.g. \"ch03\"), TITLE its human-readable title.  The
note goes to `Reading/<citekey>--<unit>.md', stamped from
`templates/unit.md'."
    (interactive
     (progn
       (require 'citar)
       (let* ((key (citar-select-ref))
              (course (completing-read "Course (RET for none): "
                                       (my/obsidian-course-names)
                                       nil nil nil nil ""))
              (unit (read-string "Unit id (e.g. ch03, lec03): "))
              (title (read-string "Unit title: " unit)))
         (list key course unit title))))
    (when (string-empty-p unit)
      (user-error "A unit id is required"))
    (let* ((unit (my/reading-unit-slug unit))
           (course (string-trim course))
           (dir (expand-file-name "Reading" obsidian-directory))
           (file (expand-file-name (concat key "--" unit ".md") dir))
           (template (expand-file-name "templates/unit.md" obsidian-directory))
           (fields `(("citekey" . ,key)
                     ("title" . ,title)
                     ("course" . ,course)
                     ("unit" . ,unit))))
      (make-directory dir t)
      (if (file-exists-p file)
          (find-file file)
        (with-current-buffer (find-file file)
          (insert-file-contents template)
          (pcase-dolist (`(,placeholder . ,value) fields)
            (goto-char (point-min))
            (while (search-forward (format "{{%s}}" placeholder) nil t)
              (replace-match value t t)))
          ;; The course is optional; leave a plain source line when absent.
          (when (string-empty-p course)
            (goto-char (point-min))
            (when (search-forward " · Course: [[]]" nil t)
              (replace-match "" t t)))
          (save-buffer)
          (message "Created %s" (file-relative-name file obsidian-directory))))))

  (use-package citar :straight t
    :custom
    (citar-bibliography '("~/garden/content/bibliography.bib"))
    (citar-notes-paths '("~/garden/content/Literature"))
    (citar-file-note-extensions '("md"))
    ;; Citekeys become markdown notes in the vault, not org notes in org-roam.
    (citar-note-format-function #'my/citar-markdown-note)
    :config
    (require 'citar-markdown))


  ;; These bindings are only suggestions; it's okay to use other bindings
  :bind (:map obsidian-mode-map
              ;; Semantic vault search via qmd
              ("C-c n n" . obsidian-qmd-search)
              ;; New note through a capture-template prompt (default:
              ;; templates/note.md)
              ("C-c n ç" . my/obsidian-capture)
              ;; New literature note for a citekey, stamped from
              ;; templates/literature.md into Literature/
              ("C-c n r" . citar-create-note)
              ;; If you prefer you can use `obsidian-insert-wikilink'
              ("C-c n i" . obsidian-insert-wikilink)
              ("C-c C-l" . obsidian-insert-link)
              ;; Open file pointed to by link at point
              ("C-c n o" . obsidian-follow-link-at-point)
              ;; Open a different note from vault
              ("C-c n f" . obsidian-jump)
              ;; Follow a backlink for the current file
              ("C-c n b" . obsidian-backlink-jump)
              ("C-c n k" . citar-insert-citation)
              ("C-c n l" . obsidian-toggle-backlinks-panel)
              ))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;           end productivity          ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;               company               ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package company :straight t
  :config
  (setq company-idle-delay 0)
  (setq company-minimum-prefix-length 2)
  (setq company-dabbrev-downcase nil)
  (setq company-show-numbers t))

;; Remap company navigation keys
(with-eval-after-load 'company
  (define-key company-active-map (kbd "M-n") nil)
  (define-key company-active-map (kbd "M-p") nil)
  (define-key company-active-map (kbd "C-n") #'company-select-next)
  (define-key company-active-map (kbd "C-p") #'company-select-previous))

(global-company-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                latex                ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package pdf-tools :straight t)

(use-package tex
  :defer t
  :straight auctex
  :config
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq TeX-save-query nil))

(use-package company-reftex :straight t)
(use-package company-auctex :straight t)
(use-package latex-preview-pane :straight t)

(pdf-loader-install)

(use-package magic-latex-buffer :straight t :init (add-hook 'latex-mode-hook 'magic-latex-buffer))

;; Use pdf-tools to open PDF files
(setq TeX-view-program-selection '((output-pdf "PDF Tools"))
      TeX-source-correlate-start-server t)

;; Update PDF buffers after successful LaTeX runs
(add-hook 'TeX-after-compilation-finished-functions
           #'TeX-revert-document-buffer)

;; (use-package company-bibtex :straight t
;;   :config (add-to-list 'company-backends 'company-bibtex))

(use-package auctex-latexmk :straight t
  :init (with-eval-after-load 'tex (auctex-latexmk-setup))
  :config
  ;; Use Latexmk as the default command.
  ;; (We have to use a hook instead of `setq-default' because AUCTeX sets this variable on mode activation.)
  (defun my-tex-set-latexmk-as-default ()
    (setq TeX-command-default "LatexMk"))
  (add-hook 'TeX-mode-hook #'my-tex-set-latexmk-as-default)

  ;; Compile to PDF when `TeX-PDF-mode' is active.
  (setq auctex-latexmk-inherit-TeX-PDF-mode t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                 lsp                 ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package lsp-mode :straight t
  :init
  (add-hook 'c-mode-hook #'lsp-deferred)
  (add-hook 'c++-mode-hook #'lsp-deferred)
  (add-hook 'python-mode-hook #'lsp-deferred)
  (add-hook 'go-mode-hook #'lsp-deferred)
  (add-hook 'sh-mode-hook #'lsp-deferred)
  (add-hook 'rustic-mode-hook #'lsp-deferred)
  (add-hook 'java-mode-hook #'lsp-deferred)
  (setq gc-cons-threshold 100000000)
  (setq lsp-file-watch-threshold 20000)
  :config
  (setq lsp-rust-analyzer-cargo-watch-command "clippy")
  (setq lsp-rust-analyzer-server-display-inlay-hints t)
  (setq lsp-eldoc-render-all t)
  :commands (lsp lsp-deferred))

(use-package lsp-ui :straight t
  :commands lsp-ui-mode
  :config
  (setq lsp-ui-doc-enable t           ; Enable documentation popups
        lsp-ui-doc-delay 0          ; Delay for hover popup (in seconds)
        lsp-ui-doc-position 'top ; Position the popup near the cursor
        lsp-ui-doc-show-with-cursor t ; Show popup when point rests on a symbol
        lsp-ui-sideline-enable nil    ; Disable sideline if you prefer popups only
        lsp-eldoc-enable-hover nil
        lsp-ui-flycheck-enable t)     ; Enable flycheck popups
  )

(use-package lsp-ivy :straight t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;               dap-mode              ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package dap-mode :straight t)
;TODO: add dap support to c, c++
;; (require 'dap-lldb)
(require 'dap-cpptools)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                golang               ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package go-mode :straight t
  :config
  (add-hook 'go-mode-hook #'lsp-deferred)
  (add-to-list 'auto-mode-alist (cons "\\.go\\'" 'go-mode))
  (add-hook 'before-save-hook 'gofmt-before-save)
  )

(use-package exec-path-from-shell :straight t
  :config
  (exec-path-from-shell-initialize)
  (add-to-list 'exec-path "/home/nagata/go/bin")
  (setenv "GOPATH" "/home/nagata/go"))

(lsp-register-custom-settings
 '(("gopls.completeUnimported" t t)
   ("gopls.staticcheck" t t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                python               ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package pyvenv :straight t
  :config
  (setq pyvenv-workon "emacs")  ; Default venv
  (pyvenv-tracking-mode 1))

(add-to-list 'exec-path "/home/nagata/.local/bin")
(setenv "JAVA_HOME" "/usr/lib/jvm/java-11-openjdk/")

(lsp-register-custom-settings
 '(("pyls.plugins.pyls_mypy.enabled" t t)
   ("pyls.plugins.pyls_mypy.live_mode" nil t)
   ("pyls.plugins.pyls_black.enabled" t t)
   ("pyls.plugins.pyls_isort.enabled" t t)

   ;; Disable these as they're duplicated by flake8
   ("pyls.plugins.pycodestyle.enabled" nil t)
   ("pyls.plugins.mccabe.enabled" nil t)
   ("pyls.plugins.pyflakes.enabled" nil t)))

;; (use-package lsp-python-ms :straight t
;;   :after lsp-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                 java                ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package lsp-java :straight t
  :config
  (setq lsp-java-java-path "java"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;               flutter               ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (with-eval-after-load "dart-mode"
;;   (define-key dart-mode-map (kbd "C-c C-o") 'dart-format-buffer))

(use-package dart-mode :straight t
  :config
  ;; (require 'reformatter)
  ;; (reformatter-define dart-format
  ;;   :program "dart"
  ;;   :args '("format"))
  ;; (add-hook 'before-save-hook 'dart-format-buffer)

  )

(use-package lsp-dart :straight t
  :config
  (setq lsp-dart-sdk-dir "/opt/flutter/bin/cache/dart-sdk/")
  (with-eval-after-load "projectile"
  (add-to-list 'projectile-project-root-files-bottom-up "pubspec.yaml")
  (add-to-list 'projectile-project-root-files-bottom-up "BUILD"))
  ;; (setq lsp-auto-guess-root t)
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                 rust                ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package rustic :straight t
  :bind (:map rustic-mode-map
              ("M-j" . lsp-ui-imenu)
              ("M-?" . lsp-find-references)
              ("C-c C-c l" . flycheck-list-errors)
              ;; ("C-c C-c a" . lsp-execute-code-action)
              ("C-c C-c r" . lsp-rename)
              ("C-c C-c q" . lsp-workspace-restart)
              ("C-c C-c Q" . lsp-workspace-shutdown)
              ("C-c C-c s" . lsp-rust-analyzer-status))
  :config
  ;; uncomment for less flashiness
  ;; (setq lsp-eldoc-hook nil)
  ;; (setq lsp-enable-symbol-highlighting nil)
  ;; (setq lsp-signature-auto-activate nil)

  ;; comment to disable rustfmt on save
  (setq rustic-format-on-save t)
  (add-hook 'rustic-mode-hook 'rk/rustic-mode-hook)

  (with-eval-after-load 'dap-cpptools
    ;; Add a template specific for debugging Rust programs.
    ;; It is used for new projects, where I can M-x dap-edit-debug-template
    (dap-register-debug-template "Rust::CppTools Run Configuration"
                                 (list :type "cppdbg"
                                       :request "launch"
                                       :name "Rust::Run"
                                       :MIMode "gdb"
                                       :miDebuggerPath "rust-gdb"
                                       :environment []
                                       :program "${workspaceFolder}/target/debug/hello / replace with binary"
                                       :cwd "${workspaceFolder}"
                                       :console "external"
                                       :dap-compilation "cargo build"
                                       :dap-compilation-dir "${workspaceFolder}")))

  (with-eval-after-load 'dap-mode
    (setq dap-default-terminal-kind "integrated") ;; Make sure that terminal programs open a term for I/O in an Emacs buffer
    (dap-auto-configure-mode +1))
  )

(defun rk/rustic-mode-hook ()
  ;; so that run C-c C-c C-r works without having to confirm, but don't try to
  ;; save rust buffers that are not file visiting. Once
  ;; https://github.com/brotzeit/rustic/issues/253 has been resolved this should
  ;; no longer be necessary.
  (when buffer-file-name
    (setq-local buffer-save-without-query t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;                ispell               ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun spell (language)
  "Enable flyspell in this buffer for LANGUAGE as en or pt."
  (interactive "sLanguage: ")
  (if (string= "pt" language)
      (ispell-change-dictionary "pt_BR"))
  (if (string= "en" language)
      (ispell-change-dictionary "en_US"))
  (if (string= "" language)
      (flyspell-mode 0)
    (flyspell-mode 1))
  )

(use-package flyspell-correct :straight t
  :after flyspell
  :bind (:map flyspell-mode-map ("C-;" . flyspell-correct-wrapper)))

(use-package flyspell-correct-ivy :straight t
  :after flyspell-correct)

(use-package flyspell :straight t
  :config
  (add-hook 'prog-mode-hook 'flyspell-prog-mode))

;; Async spell checking for Markdown notes via Enchant. Much lighter than
;; flyspell, whose post-command hook forces a Markdown font-lock redisplay on
;; every keystroke. Dictionaries come from Enchant (en_US, pt_BR, pt_PT via
;; aspell); use `M-x jinx-languages' to switch per buffer, or set
;; `jinx-languages' to e.g. "en_US pt_BR" to check both at once.
(use-package jinx
  :straight t
  :hook (markdown-mode . jinx-mode)
  :config
  (setq jinx-languages "en_US")
  (define-key jinx-mode-map (kbd "C-;") #'jinx-correct))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;             global hooks            ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(add-hook 'before-save-hook 'whitespace-cleanup)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                                        ;         end of init commands        ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq-default auto-save-visited-mode t)

(unless (server-running-p)
  (server-start))

(org-roam-db-autosync-enable)
(org-agenda nil " ")
(kill-buffer "*scratch*")

(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

(provide 'init)
;;; init.el ends here
