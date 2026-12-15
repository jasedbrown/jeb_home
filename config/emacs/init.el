;; -*- lexical-binding: t; -*-

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; jasobrown's emacs config.

(setq confirm-kill-emacs 'yes-or-no-p)

;; if starting emacs with a custom user-emacs-directory
;; https://emacs.stackexchange.com/questions/4253/how-to-start-emacs-with-a-custom-user-emacs-directory
(setq user-init-file (or load-file-name (buffer-file-name)))
(setq user-emacs-directory (file-name-directory user-init-file))

;; save customized variables into a separate file, not init.el
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Saving-Customizations.html
;; (setq custom-file (expand-file-name "custom.el" user-emacs-directory))
;; (load-file custom-file)

(setopt use-short-answers t)
(tool-bar-mode 0)
(menu-bar-mode 0)
(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode 0))

;; backup/auto-save config - mostly to not pollute my emacs home config dir
;; Set up backup files in XDG-compliant directories
(defvar user-cache-directory
  (or (getenv "XDG_CACHE_HOME")
      (concat (getenv "HOME") "/.cache")))

(defvar user-backup-directory
  (concat user-cache-directory "/emacs/backup"))

(defvar user-auto-save-directory
  (concat user-cache-directory "/emacs/auto-save"))

;; Create the backup directory if it doesn't exist
(make-directory user-backup-directory t)
(make-directory user-auto-save-directory t)

;; Configure backup settings
(setq backup-directory-alist `((".*" . ,user-backup-directory)))
(setq auto-save-file-name-transforms `((".*" ,user-auto-save-directory t)))
(setq auto-save-list-file-prefix (concat user-auto-save-directory "/.saves-"))

;; Additional backup settings (optional but recommended)
(setq backup-by-copying t)
(setq delete-old-versions t)
(setq kept-new-versions 6)
(setq kept-old-versions 2)
(setq version-control t)


(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)

(show-paren-mode 1)
(column-number-mode 1)
(global-display-line-numbers-mode 1)

;; parens matching - automatically pairs braces when you create them
(electric-pair-mode 1)

;; this function finds the line number for a matching paren, and prints to minibuffer.
;; chatgpt created this for me
(defun show-paren-line-number ()
  "Display the line number of the matching paren."
  (when (and (bound-and-true-p show-paren-mode)
             (or (eq (char-after) ?\() (eq (char-after) ?\[) (eq (char-after) ?\{)
                 (eq (char-before) ?\)) (eq (char-before) ?\]) (eq (char-before) ?\})))
    (let* ((pos (save-excursion
                  (condition-case nil
                      (progn
                        (forward-list (if (looking-at-p "[[({]") 1 -1))
                        (point))
                    (error nil))))
           (line-number (when pos (line-number-at-pos pos))))
      (when line-number
        (message "Matching paren is on line: %d" line-number)))))

;; Hook the function to run when show-paren-mode is active
(add-hook 'post-command-hook 'show-paren-line-number)

;; don't use global line highlight
(global-hl-line-mode 0)

;; save mini-buffer history
(setq history-length 25)
(savehist-mode 1)

;; Remember and restore the last cursor location of opened files
(save-place-mode 1)

;; Revert buffers when the underlying file has changed
(global-auto-revert-mode 1)
;; Revert Dired and other buffers
(setq global-auto-revert-non-file-buffers t)

;; mode-line - The ModeLine is defined by the variable ‘mode-line-format’
(setq-default mode-line-format
              '("%e"
               mode-line-buffer-identification
               "   "
               mode-line-position
               "  "
               mode-line-misc-info))

;; When running as a per-project daemon (see `ec' in local/bin), show the
;; daemon's name in the mode line and skip the "type C-x #" client message.
(let ((name (daemonp)))
  (when name
    (setq server-client-instructions nil)
    (when (stringp name)
      (add-to-list 'global-mode-string (format " [%s]" name) t))))

;; Increase the amount of data which Emacs reads from the process
(setq read-process-output-max (* 1024 1024))

;; a handful of friendlier page scrolling settings
(setq scroll-conservatively 20)
(setq scroll-margin 3)
;; Preserve point's vertical screen position when scrolling.
(setq scroll-preserve-screen-position t)

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; package support via straight.el
;; https://systemcrafters.net/advanced-package-management/using-straight-el/
;; https://github.com/radian-software/straight.el 

;; Avoid scanning every straight repo during startup. `M-x straight-check-all`
;; still checks explicitly, and check-on-save keeps edited packages fresh.
(setq straight-check-for-modifications '(check-on-save find-when-checking))

;; copy-and-paste base install block for getting straight.el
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

;; point straight-use-package.el to straight
(straight-use-package 'use-package)
(setq straight-use-package-by-default t)

;; Keep straight from installing or autoloading packages that modern Emacs
;; already provides. Packages like Rustic depend on `project' and `xref';
;; if straight's copies shadow the built-ins, Eglot/Rustic can trip over
;; duplicate feature providers when opening Rust buffers.
(use-package project
  :straight (:type built-in))
(use-package xref
  :straight (:type built-in)
  :bind (("M-." . xref-find-definitions)
         ("M-," . xref-go-back)
         ("C-M-," . xref-go-forward)
         ("M-?" . xref-find-references)
         ("C-M-." . xref-find-apropos)))
(use-package eldoc
  :straight (:type built-in))
(use-package flymake
  :straight (:type built-in)
  :defer t)

(use-package hydra)

;; themes
;; currently liking prot's https://github.com/protesilaos/ef-themes
(use-package ef-themes)
(load-theme 'ef-maris-dark t)

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; dired hacking
(use-package dired
  :straight nil
  :commands (dired dired-jump)
  :bind (("C-x C-j" . dired-jump))
  :custom ((dired-listing-switches "-agho")))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; emacs <-> system copy/paste integration

;; Use system clipboard for all copy/paste
(setq select-enable-clipboard t
      select-enable-primary t)

;; Wayland clipboard integration
(setq x-select-enable-clipboard-manager t)

;; Terminal Emacs clipboard integration
(unless (display-graphic-p)
  (cond
   ((eq system-type 'darwin)
    (setq interprogram-cut-function
          (lambda (text &optional _push)
            (let ((process-connection-type nil))
              (let ((proc (start-process "pbcopy" "*Messages*" "pbcopy")))
                (process-send-string proc text)
                (process-send-eof proc)))))
    (setq interprogram-paste-function
          (lambda ()
            (shell-command-to-string "pbpaste | tr -d '\r'"))))
   ((and (executable-find "wl-copy")
         (executable-find "wl-paste"))
    (setq interprogram-cut-function
          (lambda (text &optional _push)
            (let ((process-connection-type nil))
              (let ((proc (start-process "wl-copy" "*Messages*" "wl-copy" "-f" "-n")))
                (process-send-string proc text)
                (process-send-eof proc)))))
    (setq interprogram-paste-function
          (lambda ()
            (shell-command-to-string "wl-paste -n | tr -d '\r'"))))))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; Minibuffer completion

;; which-key: displays in the mini buffer the key bindings following
;; your currently entered incomplete command
;; https://github.com/justbur/emacs-which-key
(use-package which-key
  :init
  (which-key-mode))

;; vertico - vertical completion UI (for example, when selecting files
;; in a directory, in the mini buffer). replacement of older selectrum.el
;; https://github.com/minad/vertico
(use-package vertico
  :init
  (vertico-mode))

;; Orderless: flexible matching (fuzzy-like, space-separated terms)
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion)) ;; sane file paths
     (eglot (styles orderless)))))            ;; fuzzy LSP completions

;; Marginalia: annotations (docs, file metadata, etc.)
(use-package marginalia
  :init
  (marginalia-mode))

;; Consult: better versions of common commands
(use-package consult
  :bind
  (("C-s" . consult-line)              ;; search buffer
   ("C-x b" . consult-buffer)          ;; switch buffer
   ("M-y" . consult-yank-pop)          ;; browse kill ring
   ("C-c r" . consult-ripgrep)         ;; project grep
   ("C-x 4 b" . consult-buffer-other-window)
   ("C-x 5 b" . consult-buffer-other-frame)))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; In-buffer completions

;; Corfu: popup completion at point
(use-package corfu
  :init
  (global-corfu-mode)    ;; enable everywhere
  :custom
  (corfu-auto t)         ;; auto popup
  (corfu-auto-prefix 2)  ;; show after 2 chars
  (corfu-cycle t)        ;; cycle around candidates
  (corfu-preselect-first nil)
  :bind
  (:map corfu-map
        ("C-n" . corfu-next)
        ("C-p" . corfu-previous)
        ("M-<" . corfu-first)
        ("M->" . corfu-last)))

;; Yasnippet: not used directly, but eglot uses it as its snippet engine.
;; When it's installed, eglot tells language servers it supports snippet
;; completions (function args as tab stops, rust-analyzer postfix `.match',
;; `.if', etc.), and turns on `yas-minor-mode' itself in the buffers that
;; need it. So no `yas-global-mode'; just make sure it's installed (its
;; autoloads are all eglot needs).
(use-package yasnippet
  :defer t)

;; Cape: add extra completion sources on top of eglot
(use-package cape
  :straight t
  :config
  (add-to-list 'completion-at-point-functions #'cape-dabbrev) ;; words in buffer
  (add-to-list 'completion-at-point-functions #'cape-file))   ;; filenames

;; Completion function: completion > indent
(defun tab-indent-or-complete ()
  "Try completion, else indent."
  (interactive)
  (cond
   ((minibufferp) (minibuffer-complete))
   ((completion-at-point))
   (t (indent-for-tab-command))))

;; Bind CAPS_LOCK to completion (requires OS-level remapping first)
(global-set-key (kbd "C-t") #'tab-indent-or-complete)


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; vterm
(use-package vterm
  :custom
  (vterm-always-compile-module t)
  :bind (:map vterm-mode-map
              ("C-g" . vterm-send-escape)))

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; ace-window - modern window switching with visual feedback
;; https://github.com/abo-abo/ace-window
(use-package ace-window
  :straight t
  :bind ("M-o" . ace-window)
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  (aw-scope 'frame)
  (aw-background t)
  (aw-char-position 'top-left)
  (aw-minibuffer-char ?z))

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; IBuffer: buffer list manangement: IBuffer (https://www.emacswiki.org/emacs/IbufferMode)
(global-set-key (kbd "C-x C-b") 'ibuffer)

;; auto-mode-alist adjustments (https://www.emacswiki.org/emacs/AutoModeAlist)
(add-to-list 'auto-mode-alist '("\\.h\\'" . c++-mode))
(add-to-list 'auto-mode-alist '("\\.cc\\'" . c++-mode))
(add-to-list 'auto-mode-alist '("\\.cpp\\'" . c++-mode))
;; CUDA-related files should just use c++ mode
(add-to-list 'auto-mode-alist '("\\.cu\\'" . c++-mode))
;; CMake
(add-to-list 'auto-mode-alist '("CMakeLists\\.txt\\'" . cmake-mode))
(add-to-list 'auto-mode-alist '("\\.cmake\\'" . cmake-mode))
;; Docker
(add-to-list 'auto-mode-alist '("Dockerfile\\'" . dockerfile-mode))
;; Protobuf
(add-to-list 'auto-mode-alist '("\\.proto\\'" . protobuf-mode))
;; Protobuf
(add-to-list 'auto-mode-alist '("\\.gnuplot\\'" . gnuplot-mode))

;; define and then _load_ filter
(setq ibuffer-saved-filter-groups
      (quote (("home"
               ("agents" (mode . agent-shell-mode))
               ("rust" (or
                        (mode . rust-mode)
                        (mode . rustic-mode)))
               ("java" (or
                        (mode . java-mode)
                        (mode . java-ts-mode)))
               ("python" (or
                          (mode . python-mode)
                          (mode . python-ts-mode)))
               ("ruby" (mode . ruby-mode))
               ("golang" (mode . go-mode))
               ("c/c++" (or
                         (mode . c-mode)
                         (mode . c++-mode)))
               ("lua" (mode . lua-mode))
               ("toml" (mode . toml-mode))
               ("yaml" (mode . yaml-mode))
               ("shell script" (or
                                (mode . shell-script-mode)
                                (mode . sh-mode)))
               ("databass" (or
                            (mode . sql-mode)
                            (mode . "\\.test")
                            (name . "\\.spec")))
               ("docs" (mode . markdown-mode))
               ("gnuplot" (mode . markdown-mode))
               ("emacs" (or
                         (name . "\\.el")
                         (name . "^\\*scratch\\*$")
                         (name . "^\\*Messages\\*$")))
               ))))

(add-hook 'ibuffer-mode-hook
	  (lambda ()
	     (ibuffer-switch-to-saved-filter-groups "home")))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; magit magick!
(use-package magit
  :commands (magit-status magit-dispatch magit-file-dispatch))

;; (use-package jj-mode
;;   :straight (:host github :repo "bolivier/jj-mode.el")
;;   :commands (jj-log jj-squash-transient jj-bookmark-transient
;;                     jj-new-transient jj-rebase-transient))

(defun my/git-commit-spellcheck ()
  "Spell-check commit message before saving."
  (ispell-buffer))

(add-hook 'git-commit-setup-hook
          (lambda ()
            ;; Run ispell automatically before saving the commit message
            (add-hook 'before-save-hook #'my/git-commit-spellcheck nil t)))

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; projectile

(use-package projectile
  :straight t
  :init
  (projectile-mode +1)
  ;; projectile-mode makes itself a project.el backend, but its `project-files'
  ;; ignores the DIRS argument and always lists the whole repo. eglot asks for
  ;; the dirs under each crate rust-analyzer registers a file watch for, so in
  ;; a big workspace every crate expands to every directory, blowing past
  ;; `eglot-max-file-watches' -- and eglot then drops *all* the watches, so
  ;; rust-analyzer never hears about files changed outside emacs (git
  ;; checkout, etc). Leave project.el on its built-in VC backend; projectile's
  ;; own commands don't use this hook.
  (remove-hook 'project-find-functions #'project-projectile)
  :bind (:map projectile-mode-map
              ("s-p" . projectile-command-map)
              ("C-c p" . projectile-command-map))
  :custom
  ;; courtesy of claude.ai:
  ;; Configure Projectile for better TRAMP performance
  (projectile-enable-caching t)  ; Important for TRAMP performance
  (projectile-file-exists-remote-cache-expire nil)  ; Cache remote file existence

  ;; If you want to exclude some remote operations for better performance
  (projectile-file-exists-remote-cache-expire nil)
  (projectile-git-command "git ls-files -zc --exclude-standard")  ; Faster than default
  (projectile-indexing-method 'alien)  ; Usually faster for git projects
  ;; keep frecency history (machine-local state) out of the dotfiles repo
  (projectile-frecency-file (concat user-cache-directory "/emacs/projectile-frecency.eld"))
)

;; apparently, `deadgrep` is thw newer hotness, but not sure
;; if it integrates with projectile
(use-package ripgrep
  :straight t)


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; inline errors
(use-package flycheck
  :commands (flycheck-mode global-flycheck-mode))

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; org-mode and friends
;; (use-package org
;;   :straight t)

;; (defun my/org-table-toggle-x ()
;;   "Toggle current org-table cell between empty and X."
;;   (interactive)
;;   (let ((cur (org-table-get-field)))
;;     (org-table-get-field nil (if (string-blank-p (string-trim cur)) "X" ""))
;;     (org-table-align)))

;; (define-key org-mode-map (kbd "C-c x") #'my/org-table-toggle-x)


(use-package markdown-mode
  :straight t
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode)))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; LLM magick
(use-package agent-shell
  :straight t
  :commands (agent-shell agent-shell-toggle agent-shell-new-shell
                         agent-shell-prompt-compose)
  :init
  (setq agent-shell-completion-mode t)
  :config
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t)))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; rust fun!
;; Make sure the Rust Tree-sitter grammar exists:
;; M-x treesit-install-language-grammar RET rust RET

;; Enable native tree-sitter in `rust-mode'. Rustic derives from `rust-mode',
;; so this must be set before Rustic is loaded for `.rs' buffers.
(use-package rust-mode
  :straight t
  :defer t
  :init
  (setq rust-mode-treesitter-derive t))

;; Load Rustic when opening Rust files. With `rust-mode-treesitter-derive'
;; enabled above, `rustic-mode' derives through `rust-ts-mode' on Emacs 29+.
(use-package rustic
  :straight (rustic :type git :host github :repo "emacs-rustic/rustic")
  :mode ("\\.rs\\'" . rustic-mode)
  :init
  (setq rustic-lsp-client 'eglot))

(use-package toml-mode
  :straight t
  :mode ("\\.toml\\'" . toml-mode))

(use-package yaml-mode
  :straight t
  :mode (("\\.ya?ml\\'" . yaml-mode)
         ("\\.yml\\'" . yaml-mode)))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; java-related settings, originally borrowed from
;; https://github.com/neppramod/java_emacs/tree/master
;;
;; lsp-java (https://github.com/emacs-lsp/lsp-java) is a thin, emacs
;; client/wrapper around the eclipse jdtls (https://github.com/eclipse-jdtls/eclipse.jdt.ls).
(use-package java-mode
  :straight nil
  :mode ("\\.java\\'" . java-ts-mode)
  :config
  ;; Optional: customize tree-sitter features
  (setq java-ts-mode-indent-offset 4))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; c/c++-related settings
;; C/C++ LSP support is configured via eglot hooks below


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; python-related settings, mostly borrowed from a post on the emacs lsp page:
;; https://emacs-lsp.github.io/lsp-mode/page/lsp-pylsp/
;;
;; using pylsp: https://github.com/python-lsp/python-lsp-server
;; Using built-in python-ts-mode with tree-sitter
(use-package python
  :straight nil
  :mode ("\\.py\\'" . python-ts-mode))

;; Sources used by `M-x treesit-install-language-grammar'. Installed grammars
;; are loaded locally at mode startup, so these URLs are not touched normally.
(setq treesit-language-source-alist
      '((rust       "https://github.com/tree-sitter/tree-sitter-rust")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
        (tsx        "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; golang-related settings. Need a Go SDK installed, and the go-lsp server (gopls)
;; Make sure the the go tools bin is on the path ($HOME/go/bin): 
;; https://github.com/golang/tools/blob/master/gopls/doc/emacs.md
;; autoload only when needed
;; (use-package go-mode
;;   :straight t
;;   :mode ("\\.go\\'" . go-mode))

;; ; autoload only when needed
;; (use-package lua-mode
;;   :straight t
;;   :mode ("\\.lua\\'" . lua-mode))


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; SQL related

;; sqlformat: https://github.com/purcell/sqlformat?tab=readme-ov-file
;; currentlyusing pgformatter to do the dirty work: https://github.com/darold/pgFormatter
(use-package sqlformat
  :straight t
  :commands (sqlformat sqlformat-buffer sqlformat-region sqlformat-on-save-mode)
  :custom
  (sqlformat-command 'pgformatter))

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
;; random LSP-related

;; for shell lsp fun, use this bash-language-server ()https://github.com/bash-lsp/bash-language-server).
;; you'll need to hand install it via `npm i -g bash-language-server'


;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
;; now set up eglot, *after* all the language modes
(use-package eglot
  :straight (:type built-in)
  :commands (eglot eglot-ensure)
  :hook ((rustic-mode . eglot-ensure)
         (python-ts-mode . eglot-ensure)
         (java-ts-mode . eglot-ensure)
         (go-mode . eglot-ensure)
         (c-mode . eglot-ensure)
         (c++-mode . eglot-ensure)
         (sh-mode . eglot-ensure))
  :config
  (add-to-list 'eglot-server-programs
               '(sh-mode . ("bash-language-server" "start")))
  (add-to-list 'eglot-server-programs
               '((java-mode java-ts-mode) . ("jdtls")))
  (add-to-list 'eglot-server-programs
               '(quint-mode . ("quint-language-server" "--stdio")))
  ;; jdtls asks to watch dirs outside the project (e.g. ~/.gradle/caches),
  ;; which blows past `eglot-max-file-watches' and drops all watches.
  ;; Only watch inside the project root. (A defvar, not a defcustom.)
  (setq eglot-watch-files-outside-project-root nil)
  :custom
  (eglot-events-buffer-config '(:size 0 :format full))
  (eglot-extend-to-xref t)
  ;; the default, minus `eglot-mode-line-session' (the project name)
  (eglot-mode-line-format '(eglot-mode-line-menu
                            eglot-mode-line-error
                            eglot-mode-line-pending-requests
                            eglot-mode-line-progress
                            eglot-mode-line-action-suggestion))
  ;; the default, plus a mode-line marker when code actions exist at point
  (eglot-code-action-indications '(eldoc-hint left-fringe margin mode-line))
  (eglot-ignored-server-capabilities '(:inlayHintProvider))
  (eglot-connect-timeout 120)
  (eglot-sync-connect nil)
  (eglot-workspace-configuration
   '((:rust-analyzer
      :cargo (:buildScripts (:enable t)
              :features "all")
      :checkOnSave t
      :check (:command "clippy"
              :extraArgs ["--target-dir" "target/rust-analyzer"])
      :cargo (:buildScripts (:enable t))
      :procMacro (:enable t
                  :attributes (:enable t))
      :diagnostics (:disabled ["unresolved-proc-macro"]
                    :experimental (:enable t))
      :inlayHints (:lifetimeElisionHints (:enable "skip_trivial")
                   :chainingHints (:enable t)
                   :closureReturnTypeHints (:enable "always")))
     (:bashIde
      :globPattern "**/*@(.sh|.inc|.bash|.command|.zsh)"))))

;; eglot doesn't sort the xref output, whereas lsp-mode did :homer-cry:
;; i asked chatgpt for this.
(defun my/xref-sort (xrefs)
  "Sort XREFS by file name, then line number."
  (cl-sort (copy-sequence xrefs)
           (lambda (a b)
             (let* ((loc-a (xref-item-location a))
                    (loc-b (xref-item-location b))
                    (file-a (xref-location-group loc-a))
                    (file-b (xref-location-group loc-b)))
               (if (string= file-a file-b)
                   (< (xref-location-line loc-a)
                      (xref-location-line loc-b))
                 (string< file-a file-b))))))

(advice-add 'xref--show-xrefs :around
            (lambda (orig fetcher display-action &rest args)
              (funcall orig
                       (lambda ()
                         (my/xref-sort (funcall fetcher)))
                       display-action
                       args)))

;; eglot doesn't have the nice breadcrumb header, and i miss it
(use-package breadcrumb
  :straight t
  :commands (breadcrumb-local-mode breadcrumb-imenu-crumbs breadcrumb-project-crumbs)
  :init
  (require 'subr-x)
  :hook (prog-mode . breadcrumb-local-mode))

;; folding for treesit! https://github.com/emacs-tree-sitter/treesit-fold
(use-package treesit-fold
  :straight (treesit-fold :type git :host github :repo "emacs-tree-sitter/treesit-fold")
  :commands (treesit-fold-close
             treesit-fold-close-all
             treesit-fold-open
             treesit-fold-toggle
             treesit-fold-open-all
             treesit-fold-mode
             global-treesit-fold-mode
             treesit-fold-open-recursively
             treesit-fold-line-comment-mode)
  :config
  (set-face-attribute 'treesit-fold-replacement-face nil
                      :foreground "#808080"
                      :box nil
                      :weight 'bold))

(setq global-treesit-fold-mode t)
(setq treesit-fold-line-count-show t)

(use-package treesit-fold-indicators
  :straight (treesit-fold-indicators :type git :host github :repo "emacs-tree-sitter/treesit-fold"))
(setq global-treesit-fold-indicators-mode 1)

;; Systems and General Purpose
(add-hook 'c-ts-mode-hook #'treesit-fold-mode)
(add-hook 'c++-ts-mode-hook #'treesit-fold-mode)
(add-hook 'java-ts-mode-hook #'treesit-fold-mode)
(add-hook 'rust-ts-mode-hook #'treesit-fold-mode)

;; kirigami: a frontend to many backend folding engines,
;; https://www.jamescherti.com/emacs-kirigami-code-text-folding/
(use-package kirigami
  :commands (kirigami-open-fold
             kirigami-open-fold-rec
             kirigami-close-fold
             kirigami-toggle-fold
             kirigami-open-folds
             kirigami-close-folds-except-current
             kirigami-close-folds)

  :bind
  ;; simple keybindings
  (("C-c f o" . kirigami-open-fold)          ; Open fold at point
   ("C-c f O" . kirigami-open-fold-rec)      ; Open fold recursively
   ("C-c f r" . kirigami-open-folds)         ; Open all folds
   ("C-c f c" . kirigami-close-fold)         ; Close fold at point
   ("C-c f m" . kirigami-close-folds)        ; Close all folds
   ("C-c f a" . kirigami-toggle-fold)))      ; Toggle fold at point

;; -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
;; Debugging with Dape + LLDB DAP.
(use-package dape
  :straight t
  :commands (dape)
  :bind (("C-c d d" . dape)
         ("C-c d b" . dape-breakpoint-toggle)
         ("C-c d c" . dape-continue)
         ("C-c d n" . dape-next)
         ("C-c d s" . dape-step-in)
         ("C-c d o" . dape-step-out)
         ("C-c d r" . dape-restart)
         ("C-c d q" . dape-quit))
  :custom
  (dape-key-prefix "\C-cd")
  (dape-buffer-window-arrangement 'gud)
  :config
  ;; The Apple CLT binary exists on this machine, but plain `lldb-dap' is not
  ;; currently on PATH.
  (setf (plist-get (alist-get 'lldb-dap dape-configs) 'command)
        "/Library/Developer/CommandLineTools/usr/bin/lldb-dap"))

(use-package repeat
  :straight nil
  :config
  (repeat-mode 1))

;; TLA+ related.
;; https://quint-lang.org
(use-package quint-mode
  :straight (:host github :repo "informalsystems/quint"
             :files ("editor-plugins/emacs/quint-mode.el"))
  :mode "\\.qnt\\'"
  :hook (quint-mode . eglot-ensure))
