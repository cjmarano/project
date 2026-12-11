;; -*- lexical-binding: nil +*+

(require 'package)

(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives
	         '("elpa"  . "https://elpa.gnu.org/packages/")t)
(add-to-list 'package-archives
             '("nongnu" . "https://elpa.nongnu.org/nongnu/")t)
(add-to-list 'package-archives
             '("org" . "https://orgmode.org/elpa/")t)

(package-initialize)

(require 'use-package)

(setq package-native-compile t)

(defun packages-require (&rest packs)
  "Install & load a package . If package not available install automaticaly."
  (mapc  (lambda (package)
           (unless (package-installed-p package)
             (package-install package)
             )
	       )

         packs

         ))

(add-to-list 'exec-path "/Users/charles.marano/.pyenv/shims/")

;; changed from ~/.cache/emacs
(setq user-emacs-directory "~/.emacs.d/")

;; Setup load-path, autoloads and your lisp system
(add-to-list 'load-path "~/.emacs.d/elpa")

(add-to-list 'load-path "/home/linuxbrew/.linuxbrew/bin")

(with-eval-after-load 'flycheck
  (setq-default flycheck-disabled-checkers '(emacs-lisp-checkdoc)))

;; (use-package no-littering)

;; (require 'no-littering)
;; (setq auto-save-file-name-transforms
;;      `((".*" ,(no-littering-expand-var-file-name "auto-save/") t)))

(add-to-list 'default-frame-alist '(height . 50))
(add-to-list 'default-frame-alist '(width . 110))

(server-start)

(global-display-line-numbers-mode 1)
(setq history-length 10)
(setq savehist-mode t)
;; (setq-default cursor-type 'hbar)
;; (setq set-cursor-color "Cyan")
(setq ring-bell-function 'ignore)
(setq inhibit-splash-screen t)
(setq inhibit-startup-screen t)
(global-font-lock-mode 1)
(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)
(transient-mark-mode t)
(column-number-mode t)
(tool-bar-mode -1)
(global-hl-line-mode +1)
(setq global-auto-revert-mode 1)
(setq auto-revert-use-notify t)
(setq use-short-answers t)
(setq ediff-split-window-function 'split-window-horizontally)
(setq file-name-shadow-properties '(invisible t))
(file-name-shadow-mode)
(setq-default create-lockfiles nil)
(delete-selection-mode 1)

(defun my-split-window-func ()
  (interactive)
  (split-window-below)
  (set-window-buffer (next-window) (other-buffer)))

(global-set-key (kbd "C-x 4") #'my-split-window-func)

;; (dolist (mode '(org-mode-hook
;;                 term-mode-hook
;;                 shell-mode-hook
;;                 eshell-mode-hook
;; ;;                vterm-mode-hook))
;;                 (add-hook mode (lambda () (display-line-numbers-mode 0))))))

(defun nolinum ()
  (global-line-mode 0)
  )
(add-hook 'org-mode-hook 'nolinum)

;; (keymap-global-set "\s-l" 'goto-line)
(keymap-global-set "<f11>" 'goto-line)

(recentf-mode 1)
(setq recentf-max-menu-items 20)
(setq recentf-max-saved-items 25)
(keymap-global-set "C-c r" 'recentf-save-list)
(global-set-key "\C-x\ \C-r" 'recentf-open-files)

(setq delete-by-moving-to-trash t)
(setq dired-dwim-target t)

(when (string= system-type "darwin")
  (setq dired-use-ls-dired nil))

(add-hook 'dired-load-hook
          (lambda ()
            (require 'dired-x)))

(setq ediff-diff-options "--text")

;; (use-package treemacs
;;  :ensure t)

;; (use-package treemacs-nerd-icons
;;   :config
;;   (treemacs-nerd-icons-config))

(use-package dashboard
:ensure t
:init
(progn
(setq dashboard-items '((recents   . 10)
                       (bookmarks . 5)
                       (projects  . 5)))
(setq dashboard-item-shortcuts '((recents   . "r")
                                 (bookmarks . "m")
                                 (projects  . "p")
                                 ))

(setq dashboard-show-shortcuts nil)
(setq dashboard-center-contents nil)
(setq dashboard-banner-logo-title "Plucky")
(setq dashboard-set-file-icons t)
(setq dashboard-set-heading-icons t)
(setq dashboard-display-icons-p t)     ; display icons on both GUI and terminal
(setq dashboard-startup-banner "~/Pictures/Trefoil.png")
(setq initial-buffer-choice (lambda () (get-buffer-create "*dashboard*")))
(setq dashboard-set-init-info t)

(setq dashboard-startupify-list '(dashboard-insert-banner
                                  dashboard-insert-newline
                                  dashboard-insert-banner-title
                                  dashboard-insert-newline
                                  dashboard-insert-navigator
                                  dashboard-insert-newline
                                  dashboard-insert-init-info
                                  dashboard-insert-items
                                  dashboard-insert-newline))
  )

:config
(dashboard-setup-startup-hook))

(use-package doom-modeline)
(doom-modeline-mode 1)
(use-package nerd-icons)
(setq doom-modeline-buffer-file-name-style 'file-name)
(setq doom-modeline-buffer-encoding nil)
(setq doom-modeline-env-enable-python t)
(setq doom-modeline-minor-modes t)
(setq doom-modeline-buffer-name t)
(setq doom-modeline-project-detection 'auto)
;; (setq doom-modeline-env-version nil)
;; (setq doom-modeline-env-enable-ruby t)
;; (setq doom-modeline-env-enable-rust t)

(setq isearch-lazy-count t)
(setq lazy-count-prefix-format "(%s/%s) ")
(setq lazy-count-suffix-format nil)
;; Make regular Isearch interpret the empty space as regular
;; expression matching any character between words you give it.
(setq search-whitespace-regexp ".*?")

(use-package nerd-icons-completion)
(nerd-icons-completion-mode)

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package magit
  :defer t
  :commands magit-status
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))
  (keymap-global-set "C-x g" 'magit-status)

(use-package which-key
  :defer 0
  :diminish which-key-mode
  :config
  (which-key-mode)
  (setq which-key-idle-delay .9))

;; (setq vterm-always-compile-module t)
;; (use-package vterm
;;   :defer t
;;   :ensure t)

(use-package vertico
 :init
 (vertico-mode))

(use-package nerd-icons-dired
 :hook (dired-mode . nerd-icons-dired-mode))

(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind
  ;; (("C-c n r" . denote-rename-file)
  ;;  ("C-c n l" . denote-link)
  ;;  ("C-c n c" . denote-link-after-creating)
  ;;  ("C-c n b" . denote-backlinks)
  ;;   )
  :config
(setq denote-directory (expand-file-name "~/project/org/notes/"))
(setq denotes-known-keywords '("emacs" "init" "general" "shell" "story"))
(setq completion-styles '(substring basic))
(setq denote-file-type nil))
;; (keymap-global-set "S-b" 'denote)
(keymap-global-set "<f12>" 'denote)

(keymap-global-set "C-c n t" 'denote-journal-link-or-create-entry)

(use-package denote-journal
  :ensure t
  ;; :hook (calendar-mode . denote-journal-calendar-mode)
  :config
  ;; Use the "journal" subdirectory of the `denote-directory'.  Set this
  ;; to nil to use the `denote-directory' instead.
  (setq denote-journal-directory
        (expand-file-name "journal" denote-directory))
  ;; Default keyword for new journal entries. It can also be a list of
  ;; strings.
  (setq denote-journal-keyword "journal")
  ;; Read the doc string of `denote-journal-title-format'.
  (setq denote-journal-title-format 'day-date-month-year))

(use-package consult
;; Replace bindings. Lazily loaded due by `use-package'.
:bind (;; C-c bindings in `mode-specific-map'
       ("C-c M-x" . consult-mode-command)
       ("C-c h" . consult-history)
       ("C-c k" . consult-kmacro)
       ("C-c m" . consult-man)
       ("C-c i" . consult-info)
       ([remap Info-search] . consult-info)
       ;; C-x bindings in `ctl-x-map'
       ("C-x M-:" . consult-complex-command)
       ("C-x b" . consult-buffer)
       ;; ("C-x 4 b" . consult-buffer-other-window)
       ;; ("C-x 5 b" . consult-buffer-other-frame)
       ;; ("C-x t b" . consult-buffer-other-tab)
       ;; ("C-x r b" . consult-bookmark)
       ;; ("C-x p b" . consult-project-buffer))
))

(use-package consult-denote
  :ensure t
  :bind
  (("C-c d" . consult-denote-find)
   ("C-c n g" . consult-denote-grep))
  :config
  (consult-denote-mode 1))

(use-package marginalia
;; Bind `marginalia-cycle' locally in the minibuffer.  To make the binding
;; available in the *Completions* buffer, add it to the
;; `completion-list-mode-map'.
:bind (:map minibuffer-local-map
            ("M-A" . marginalia-cycle))
;; The :init section is always executed.
:init
;; Marginalia must be activated in the :init section of use-package such that
;; the mode gets enabled right away. Note that this forces loading the
;; package.
(marginalia-mode))

;; Note that the built-in `describe-function' includes both functions
;; and macros. `helpful-function' is functions only, so we provide
;; `helpful-callable' as a drop-in replacement.
(global-set-key (kbd "C-h f") #'helpful-callable)
(global-set-key (kbd "C-h v") #'helpful-variable)
(global-set-key (kbd "C-h k") #'helpful-key)
(global-set-key (kbd "C-h x") #'helpful-command)

;; Lookup the current symbol at point. C-c C-d is a common keybinding
;; for this in lisp modes.
(global-set-key (kbd "C-c C-d") #'helpful-at-point)

;; Look up *F*unctions (excludes macros).
;; By default, C-h F is bound to `Info-goto-emacs-command-node'. Helpful
;; already links to the manual, if a function is referenced there.
(global-set-key (kbd "C-h F") #'helpful-function)

(use-package smartparens
  :ensure smartparens  ;; install the package
  :hook (emacs-lisp-mode-hook common-lisp-mode-hook lisp-mode-hook)
  :config
  ;; load default config
  (require 'smartparens-config))

(use-package org
  :pin gnu
  :commands (org-capture org-agenda)
  :hook (org-mode . efs/org-mode-setup)
  :config
  (setq org-ellipsis " ▾")

  (defun efs/org-font-setup ()
    ;; Replace list hyphen with dot
    (font-lock-add-keywords 'org-mode
                            '(("^ *\\([-]\\) "
                               (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

;; Set faces for heading levels
(with-eval-after-load 'org-faces
  (dolist (face '((org-level-1 . 1.2)
                  (org-level-2 . 1.1)
                  (org-level-3 . 1.05)
                  (org-level-4 . 1.0)
                  (org-level-5 . 1.1)
                  (org-level-6 . 1.1)
                  (org-level-7 . 1.1)
                  (org-level-8 . 1.1))))
  (set-face-attribute (car face) nil :font "JetBrainsmono" :weight 'regular :height (cdr face)))

;; Ensure that anything that should be fixed-pitch in Org files appears that way
(set-face-attribute 'org-block unspecified :inherit 'fixed-pitch)
(set-face-attribute 'org-code unspecified :inherit '(shadow fixed-pitch))
(set-face-attribute 'org-table unspecified :inherit '(shadow fixed-pitch))
(set-face-attribute 'org-verbatim unspecified :inherit '(shadow fixed-pitch))
(set-face-attribute 'org-special-keyword unspecified :inherit '(font-lock-comment-face fixed-pitch))
(set-face-attribute 'org-meta-line unspecified :inherit '(font-lock-comment-face fixed-pitch))
(set-face-attribute 'org-checkbox unspecified :inherit 'fixed-pitch)))

(setq org-hide-emphasis-markers t)

(require 'org-indent)
(set-face-attribute 'org-indent nil :inherit '(org-hide fixed-pitch))
  
(add-to-list 'org-emphasis-alist
             '("_" (:foreground "red")
               ))

(add-to-list 'org-emphasis-alist
             '("+" (:foreground "LightGreen")
               ))

(defun efs/org-mode-setup ()
"Second setup."
(variable-pitch-mode 1)
(visual-line-mode 1))
;; ---------------------------------------------------------

(setq org-agenda-files
      '("~/project/org/journal/journal.org"
        "~/project/org/notes/notes.org"
        "~/project/org/tasks/tasks.org"
        "~/project/org/daily/daily.org"))

(setq org-todo-keywords
      '((sequence "TODO(t)" "NEXT(n)" "WAITING(w)" "|" "DONE(d)" "ISSUE(i)")
        (sequence "COMPLETED(c)")))

(setq org-refile-targets
      '(("Archive.org" :maxlevel . 1)
        ("Tasks.org" :maxlevel . 1)))

(setq org-tag-alist
      '((:startgroup)
       ; Put mutually exclusive tags here
        (:endgroup)
        ("@note" . ?t)
        ("@code" . ?c)
        ("@init" . ?i)))

(setq org-capture-templates
      '(("t" "Todo" entry (file+headline "~/project/org/tasks/tasks.org" "Tasks")
         "* TODO %?\n  %i\n  %a")
        ("j" "Journal" entry (file+olp+datetree "~/project/org/journal/journal.org")
         "* %?\nEntered on %U\n  %i\n  %a")))

(use-package org-bullets
  :after org
  :hook (org-mode . org-bullets-mode)
  :custom
  (org-bullets-bullet-list '("◉" "○" "●" "○" "●" "○" "●")))

;; (use-package org-roam
;;   :ensure t
;;   :init
;; ;;  (setq org-roam-v2-ack t)
;;   :custom
;;   (org-roam-directory "~/project/org/roam")
;;   (org-roam-completion-everywhere t)

;;   :bind (("C-c n l" . org-roam-buffer-toggle)
;;          ("C-c n f" . org-roam-node-find)
;;          ("C-c n i" . org-roam-node-insert)
;;          :map org-mode-map
;;          ("C-M-i" . completion-at-point)
;;          :map org-roam-dailies-map
;;          ("Y" . org-roam-dailies-capture-yesterday)
;;          ("T" . org-roam-dailies-capture-tomorrow))
;;   :bind-keymap
;;   ("C-c n d" . org-roam-dailies-map)
;;   :config
  ;; (require 'org-roam-dailies) ;; Ensure the keymap is available
  ;; (org-roam-db-autosync-mode))

;; entries below seem to be additional, not required
(keymap-set global-map "C-c l" 'org-store-link)
(keymap-set global-map "C-c a" 'org-agenda)
(keymap-set global-map "C-c c" 'org-capture)
(setq org-log-done 'time)

(with-eval-after-load 'org
      (org-babel-do-load-languages
          'org-babel-load-languages
          '((emacs-lisp . t)
          (python . t)
          (ruby . t)
          (eshell . t)
          (lisp . t)
          (rust . t)
          ))
    (push '("conf-unix" . conf-unix) org-src-lang-modes))

(require 'org-tempo)

;; (let ((org-confirm-babel-evaluate nil)))

(use-package eglot
  :ensure nil
  :defer t
  :hook (python-mode . eglot-ensure)
  :hook (rust-mode . eglot-ensure))
  ;; could probably add ruby here
  ;; :hook (ruby-mode . eglot-ensure)
(add-hook 'python-mode-hook 'eglot-ensure)
    (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(python-mode . ("ruff")))
    (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '((ruby-mode ruby-ts-mode) "ruby-lsp")))
    (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '((python-mode python-ts-mode) "pylsp")))
    (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '((rust-mode rust-ts-mode) "rust-analyzer"))))

'(use-package flymake-ruff)
(add-hook 'python-mode-hook #'flymake-ruff-load)

;; (use-package 'ruff-format)
;; (add-hook 'python-mode-hook 'ruff-format-on-save-mode)

;; (add-hook 'rust-mode-hook
;;           (lambda () (setq indent-tabs-mode nil)))

;; (add-hook 'rust-mode-hook
;;           (lambda () (prettify-symbols-mode)))

;; (setq rust-format-on-save t)

(setq python-indent-guess-indent-offset t)
(setq python-indent-guess-indent-offset-verbose nil)

(setq python-python-command "$HOME/.pyenv/shims/python3")
(setq python-shell-completion-native-enable nil)

;; (use-package rustic
;;   :ensure nil
;;   :defer t
;;   :bind (:map rustic-mode-map
;;               ("M-j" . lsp-ui-imenu)
;;               ("M-?" . lsp-find-references)
;;               ("C-c C-c l" . flycheck-list-errors)
;;               ("C-c C-c a" . lsp-execute-code-action)
;;               ("C-c C-c r" . lsp-rename)
;;               ("C-c C-c q" . lsp-workspace-restart)
;;               ("C-c C-c Q" . lsp-workspace-shutdown)
;;               ("C-c C-c s" . lsp-rust-analyzer-status)
;;               ("C-c C-c e" . lsp-rust-analyzer-expand-macro)
;;               ("C-c C-c h" . lsp-ui-doc-glance))

;;   :config
;; comment to disable rustfmt on save
;; (add-hook 'rustic-mode-hook 'rk/rustic-mode-hook))

;; (defun rk/rustic-mode-hook ()
;; ;; You can run C-c C-c C-r without having to confirm.  Don't try to
;; ;; save rust buffers that are not file visiting.  Once
;; ;; https://github.com/brotzeit/rustic/issues/253 has
;; ;; been resolved this should
;; ;; no longer be necessary.
;; (when buffer-file-name
;;   (setq-local buffer-save-without-query t))
;; (add-hook 'before-save-hook 'lsp-format-buffer nil t))

(use-package toml-mode
;;  :ensure nil
  :defer t)

(add-hook 'after-init-hook 'global-company-mode)
(use-package company
  :bind (:map company-active-map
              ("<tab>" . company-complete-selection))
          (:map python-mode-map
              ("<tab>" . company-indent-or-complete-common))
  :custom
(company-minimum-prefix-length 1)
(company-idle-delay 0.5))

(use-package company-box
  :hook (company-mode . company-box-mode))

(setq inferior-lisp-program "/opt/homebrew/bin/sbcl")
(add-to-list 'load-path "~/.emacs.d/elpa/slime-20260329.2133")
(load (expand-file-name "~/.quicklisp/slime-helper.el"))
;; (require 'slime-autoloads)
;; (slime-setup)

;; Enable Rainbow Delimiters.
(add-hook 'emacs-lisp-mode-hook 'rainbow-delimiters-mode)
(add-hook 'lisp-interaction-mode-hook 'rainbow-delimiters-mode)
(add-hook 'lisp-mode-hook 'rainbow-delimiters-mode)

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(Info-additional-directory-list '("/home/linuxbrew/.linuxbrew/share/info/"))
 ;; Info-default-directory-list '("/opt/homebrew/share/info"))
 '(backup-directory-alist '(("" . "~/.backups")))
 '(company-box-enable-icon t)
 '(company-box-icons-alist 'company-box-icons-images)
 '(custom-enabled-themes '(sanityinc-tomorrow-eighties))
 '(custom-safe-themes
   '("04aa1c3ccaee1cc2b93b246c6fbcd597f7e6832a97aaeac7e5891e6863236f9f"
     "2fe6cd72e1b04e18cbcc5c0997aff2db6cf21e138974dbf2075274f25331ee74"
     default))
 '(ignored-local-variable-values '((Lexical-binding . t)))
 '(package-selected-packages
   '(0blayout 0x0 0xc 2bit async auto-compile cargo cargo-mode
              color-theme-sanityinc-tomorrow company company-box
              consult-ag consult-denote dashboard denote-journal
              diffview dired-open dired-open-with dired-single
              dired-subtree doom-modeline exec-path-from-shell
              external-completion flycheck-pyflakes flycheck-rust
              flymake flymake-ruff helpful jsonrpc lsp-ui magit
              marginalia material-theme nerd-icons-completion
              nerd-icons-dired no-littering ob-rust orderless
              org-bullets org-roam paredit python-mode pyvenv
              rainbow-delimiters ruff-format rustic show-font slime
              smartparens toml-mode track-changes trashed
              tree-sitter-langs treemacs-nerd-icons use-package
              vertico visual-fill-column vterm wfnames which-key xref
              )))

'(python-shell-interpeter "$HOME/.pyenv/shims/python3")

;; duplicate of above? add-hook is different than selected packages.
;; below is for delimiters in all programming modes.
(add-hook 'prog-mode-hook #'rainbow-delimiters-mode)

;; (use-package flycheck
;;   :ensure t
;;   :config
;;   (add-hook 'after-init-hook #'global-flycheck-mode)
;;   )

(setq gc-cons-threshold (expt 2 23)) ;; 8MB
(setq gc-cons-percentage 0.5)

(provide 'init)
;;; init.el ends here
