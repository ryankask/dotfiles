;;; Load miscellaneous packages -*- lexical-binding: t; -*-

(use-package 1password
  :commands (1p-item-get 1p-read))

(defun my-avy-action-embark (pt)
  (unwind-protect
      (save-excursion
        (goto-char pt)
        (embark-act)))
  (select-window
   (cdr (ring-ref avy-ring 0)))
  t)

(use-package avy
  :ensure t
  :bind (("C-'" . avy-goto-char-timer)
         :map goto-map
         ("l" . avy-goto-line)
         ("w" . avy-goto-word-0)
         ("M-w" . avy-goto-word-1)
         :map isearch-mode-map
         ("C-'" . avy-isearch))
  :custom
  (avy-keys '(?a ?r ?s ?t ?n ?e ?i ?o))
  (avy-timeout-seconds 0.3)
  :config
  ;; Extra actions from Karthink (https://github.com/karthink/.emacs.d)
  (setf (alist-get ?. avy-dispatch-alist) 'my-avy-action-embark))

(use-package ace-window
  :ensure t
  :bind (("C-o C-o" . ace-window)
         ("s-o" . ace-window))
  :custom
  (aw-keys '(?n ?e ?i ?o ?t ?s ?r ?a))
  :config
  (pcase-dolist (`(,oldkey . ,item) '((?n ?f aw-flip-window)
                                      (?o ?k delete-other-windows "Delete Other Windows")))
    (assq-delete-all oldkey aw-dispatch-alist)
    (add-to-list 'aw-dispatch-alist item)))

(use-package casual
  :ensure t
  :defer t
  :custom
  (casual-keybinding-primary "s-h")
  ;; Editing modes such as Org and CSV bind the secondary key instead.
  (casual-keybinding-secondary "s-h")
  :init
  (pcase-dolist (`(,mode . ,package)
                '((bookmark-bmenu-mode . casual-bookmarks)
                  (calc-mode . casual-calc)
                  (calendar-mode . casual-calendar)
                  (compilation-mode . casual-compile)
                  (csv-mode . casual-csv)
                  (dired-mode . casual-dired)
                  (help-mode . casual-help)
                  (ibuffer-mode . casual-ibuffer)
                  (image-mode . casual-image)
                  (Info-mode . casual-info)
                  (isearch-mode . casual-isearch)
                  (org-mode . casual-org)
                  (reb-mode . casual-re-builder)))
    (let ((setup (intern (format "%s-setup" package))))
      (autoload setup (symbol-name package))
      (add-hook (intern (format "%s-hook" mode)) setup))))

(use-package css-mode
  :defer t
  :custom
  (css-indent-offset 2))

(use-package csv-mode
  :ensure t
  :hook ((csv-mode . (lambda () (visual-line-mode -1)))
         (csv-mode . csv-guess-set-separator)
         (csv-mode . csv-align-mode)))

(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind (nil
         :prefix-map my-denote-map
         :prefix "C-o n"
         ("n" . denote)
         ("f" . denote-open-or-create-with-command)
         ("r" . denote-rename-file)
         ("i" . denote-link)
         ("b" . denote-backlinks)
         ("d" . denote-dired)
         ("g" . denote-grep))
  :custom
  (denote-directory (expand-file-name "~/Sync/notes"))
  (denote-known-keywords '("home" "work" "tech"))
  (denote-save-buffers t)
  :config
  (denote-rename-buffer-mode 1))

(use-package disproject
  :ensure (:host github :repo "aurtzy/disproject")
  :bind ("s-p" . disproject-dispatch)
  :custom
  (disproject-find-line-command #'consult-line-multi)
  (disproject-switch-to-buffer-command #'consult-project-buffer)
  (disproject-shell-command #'ghostel-project)
  :config
  (transient-append-suffix 'disproject-dispatch 'disproject-shell
    '("S" "Shell list" ghostel-project-list-buffers))
  (transient-append-suffix 'disproject-dispatch '(2 -1)
    ["Extra"
     ("W" "Kill path" my-copy-project-relative-path-as-kill)]))

(use-package deadgrep
  :ensure t
  :bind ("C-c u" . deadgrep))

(use-package dockerfile-ts-mode
  :mode "[/\\]\\(?:Containerfile\\|Dockerfile\\)\\(?:\\.[^/\\]*\\)?\\'")

(use-package ediff
  :defer t
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally))

(use-package envrc
  :ensure t
  :hook (elpaca-after-init . envrc-global-mode)
  :custom
  (envrc-remote t)
  (envrc-show-summary-in-minibuffer nil)
  :config
  (bind-key "C-o v" envrc-command-map 'envrc-mode-map))

(use-package expand-region
  :ensure t
  :bind ("C-=" . er/expand-region))

(use-package gcmh
  :ensure t
  :demand t
  :custom
  (gcmh-idle-delay 'auto)
  (gcmh-auto-idle-delay-factor 10)
  (gcmh-high-cons-threshold (* 16 1024 1024))
  (gcmh-verbose nil)
  :config
  (gcmh-mode 1))

;; internal
(use-package golink
  :commands golink-create
  :bind ("C-o g" . golink-open)
  :init
  (with-eval-after-load 'embark
    (bind-key "g" #'golink-create embark-url-map)))

(defun my-ghostel-verify-download (download dir &rest args)
  "Check a module that DOWNLOAD put in DIR with `gh attestation verify'.
The module must come from ghostel's release workflow, built from the
tag of the version it claims.  Delete it when the check fails, so
Emacs never loads it."
  (when (apply download dir args)
    (let ((module (expand-file-name
                   (concat "ghostel-module" module-file-suffix) dir))
          (version (ghostel--read-module-sidecar-version dir))
          (status "no version file")
          (output ""))
      (when version
        (with-temp-buffer
          (setq status
                (condition-case err
                    (call-process
                     "gh" nil t nil "attestation" "verify" module
                     "--repo" "dakra/ghostel"
                     "--signer-workflow"
                     "dakra/ghostel/.github/workflows/release.yml"
                     "--source-ref" (concat "refs/tags/v" version))
                  (error (error-message-string err))))
          (setq output (string-trim (buffer-string)))))
      (if (eq status 0)
          (progn (message "ghostel: module %s attestation verified" version)
                 t)
        (ignore-errors (delete-file module))
        (ignore-errors (delete-file (ghostel--module-sidecar-path dir)))
        (display-warning
         'ghostel
         (format "Deleted %s: attestation check failed (%s)\n%s"
                 module status output)
         :error)
        nil))))

(use-package ghostel
  :ensure t
  :custom
  (ghostel-module-directory (expand-file-name "ghostel/" user-emacs-directory))
  (ghostel-module-auto-install 'download)
  :init
  ;; In :init so the check is in place before anything can download.
  (advice-add 'ghostel--download-module :around #'my-ghostel-verify-download)
  :bind (nil
         :map ghostel-mode-map
         ("C-o C-t" . ghostel-copy-mode)
         ("C-c C-j" . nil)
         ("C-c C-o" . ghostel-semi-char-mode)
         ("C-c M-i" . consult-imenu)
         :map ghostel-semi-char-mode-map
         ("C-c M-h" . consult-ghostel-history)
         ("C-k" . my-ghostel-send-C-k-and-kill)
         ("C-s" . consult-line))
  :config
  (defun my-ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (setopt ghostel-keymap-exceptions (append '("C-o") ghostel-keymap-exceptions))
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer))
  ;; Make this Emacs the $EDITOR of ghostel shells, so `git commit' and
  ;; friends open their file here instead of starting another Emacs.
  (add-hook 'ghostel-pre-spawn-hook #'with-editor-export-editor)
  (add-to-list 'display-buffer-alist
               '((derived-mode . ghostel-mode)
                 (display-buffer-reuse-window display-buffer-below-selected)
                 (window-min-height . 28))))

(use-package ghostel-org
  :after org)

(use-package helpful
  :ensure t
  :bind (("C-h f" . helpful-callable)
         ("C-h v" . helpful-variable)
         ("C-h k" . helpful-key)
         ("C-h F" . helpful-function)
         ("C-h C" . helpful-command)
         ("C-o C-h" . helpful-at-point)))

(use-package js-mode
  :defer t
  :custom
  (js-indent-level 2))

(use-package json-ts-mode
  :defer t)

(use-package just-mode
  :ensure t
  :defer t)

(use-package lex
  :bind (nil
         :prefix-map my-lex-map
         :prefix "C-c l"
         ("a" . lex-alternatives)))

(defun my-lispy-emacs-lisp-mode-hook ()
  "Enable lispy-mode in any Emacs lisp buffer except for the scratch buffer."
  (when (not (string= (buffer-name) "*scratch*"))
    (lispy-mode 1)))

(use-package lispy
  :ensure (:host github :repo "enzuru/lispy")
  :hook (emacs-lisp-mode . my-lispy-emacs-lisp-mode-hook)
  :bind (nil
         :map lispy-mode-map-lispy
         ("C-s-," . lispy-mark))
  :custom
  (lispy-close-quotes-at-end-p t)
  :config
  ;; Colemak-friendly replacements
  ;; Note this comment from the author: https://github.com/abo-abo/lispy/issues/324#issuecomment-270357175
  (lispy-define-key lispy-mode-map "n" 'lispy-down)
  (lispy-define-key lispy-mode-map "e" 'lispy-up)
  (lispy-define-key lispy-mode-map "i" 'lispy-right)
  (lispy-define-key lispy-mode-map "t" 'lispy-flow)
  (lispy-define-key lispy-mode-map "f" 'lispy-teleport)
  (lispy-define-key lispy-mode-map "j" 'lispy-new-copy)
  (lispy-define-key lispy-mode-map "k" 'lispy-eval)
  (lispy-define-key lispy-mode-map "y" 'lispy-tab)
  (lispy-define-key lispy-mode-map "l" 'lispy-occur)
  (lispy-define-key lispy-mode-map "v" 'lispy-mark-car)

  (lispy-defverb
   "other"
   (("h" lispy-move-left)
    ("n" lispy-down-slurp)
    ("e" lispy-up-slurp)
    ("i" lispy-move-right)
    ("SPC" lispy-other-space)
    ("d" lispy-goto-mode)))

  (defhydra lh-knight ()
    "knight"
    ("n" lispy-knight-down)
    ("e" lispy-knight-up)
    ("z" nil)))

(use-package lua-ts-mode
  :defer t)

(defun my-magit-mode-setup ()
  (setq-local truncate-lines nil))

(defun my-git-commit-setup-client-buffer ()
  "Set up a Git message buffer that emacsclient opened before Magit loaded.
Once loaded, `git-commit' does this itself from `find-file-hook', but
`git commit' in a ghostel shell can come first."
  (unless (featurep 'git-commit)
    (require 'git-commit)
    (git-commit-setup-check-buffer)))

(use-package magit
  :ensure t
  :bind (("s-m m" . magit-status)
         ("s-m d" . magit-file-dispatch)
         ("s-m l" . magit-log)
         ("s-m f" . magit-log-buffer-file)
         ("s-m b" . magit-blame))
  :hook
  (magit-mode . my-magit-mode-setup)
  :init
  (add-hook 'server-visit-hook #'my-git-commit-setup-client-buffer)
  :custom
  (magit-define-global-key-bindings nil)
  (magit-diff-refine-hunk t)
  (magit-tramp-pipe-stty-settings 'pty))

(use-package mermaid-ts-mode
  :mode "\\.mmd\\'"
  :ensure (:host github :repo "JonathanHope/mermaid-ts-mode" :files ("mermaid-ts-mode.el")))

(defun my-project-get-relative-path (path &optional project)
  "Return PATH relative to the root of PROJECT. If PROJECT is nil,
use the current project."
  (let ((project (or project (project-current))))
    (file-relative-name path (project-root project))))

(defun my-copy-project-relative-path-as-kill (&optional path)
  "Copy PATH relative to the current project's path to the
 kill ring. If PATH is nil, use `buffer-file-name'."
  (interactive)
  (when-let* ((path (or path buffer-file-name))
              (rel-path (my-project-get-relative-path path)))
    (kill-new rel-path)))

(use-package project
  :custom
  (project-vc-extra-root-markers (list ".project" "pyproject.toml"))
  :bind (nil
         :map project-prefix-map
         ("s" . ghostel-project)
         ("S" . ghostel-project-list-buffers)
         ("w" . my-copy-project-relative-path-as-kill))
  :config
  (when (listp project-switch-commands)
    (add-to-list 'project-switch-commands '(ghostel-project "Shell") t)
    (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Shell list") t)))

(use-package rainbow-delimiters
  :ensure t
  :hook
  (prog-mode . rainbow-delimiters-mode-enable))

(use-package rst-mode
  :defer t
  :hook (rst-mode . my-fill-column-setup))

(use-package sh-script
  :defer t
  :custom
  (sh-basic-offset 2)
  (sh-indent-for-continuation sh-basic-offset)
  :config
  (dolist (capf (list #'sh-completion-at-point-function
                      #'comint-completion-at-point))
    (advice-add capf :around
                (lambda (orig)
                  (cape-wrap-properties orig :exclusive 'no)))))

(defun tempel-setup-capf ()
  (setq-local completion-at-point-functions
              (cons #'tempel-expand
                    completion-at-point-functions)))

(defun my-tempel-immediate-done-beginning ()
  "If required, move to the beginning of the first field and then
finish the session."
  (interactive)
  (when-let* ((pos (tempel--beginning)))
    (when (> (point) pos)
      (goto-char pos))
    (tempel-done)))

(defun my-tempel-immediate-done-end ()
  "If required, move to the last field and then finish the
session."
  (interactive)
  (when-let* ((pos (tempel--end)))
    (when (< (point) pos)
      (goto-char pos))
    (tempel-done)))

(use-package tempel
  :disabled t
  :ensure (:host github :repo "minad/tempel")
  :bind (:map tempel-map
         ("s-]" . tempel-next)
         ("s-[" . tempel-previous)
         ("s-<return>" . tempel-done)
         ("C-s-[" . my-tempel-immediate-done-beginning)
         ("C-s-]" . my-tempel-immediate-done-end))
  :hook ((prog-mode text-mode) . tempel-setup-capf))

(use-package toml-ts-mode
  :defer t)

(defun my-typescript-mode-hook ()
  "Set up a Typescript base mode managed buffer"
  (eglot-ensure)
  (setq-local my-format-with-lsp nil)
  (apheleia-mode))

(use-package typescript-ts-mode
  :hook (typescript-ts-base-mode . my-typescript-mode-hook))

(use-package typst-ts-mode
  :ensure (:type git :host codeberg :repo "meow_king/typst-ts-mode" :branch "main")
  :custom
  (typst-ts-indent-offset 2)
  :bind (nil
         :map typst-ts-mode-map
         ("C-c C-c" . typst-ts-tmenu))
  :config
  (with-eval-after-load 'consult-imenu
    (setq consult-imenu-config
          (append consult-imenu-config
                  '((typst-ts-mode :toplevel "Headings" :types
                                   ((?h "Headings" typst-ts-markup-header-face)
                                    (?f "Functions" font-lock-function-name-face)))))))
  (with-eval-after-load 'jinx
    (add-to-list
     'jinx-exclude-faces
     '(typst-ts-mode
       font-lock-warning-face font-lock-function-name-face font-lock-function-call-face
       font-lock-variable-name-face font-lock-variable-use-face font-lock-keyword-face
       font-lock-comment-delimiter-face font-lock-type-face font-lock-constant-face
       font-lock-builtin-face font-lock-preprocessor-face
       font-lock-negation-char-face font-lock-escape-face font-lock-number-face
       font-lock-operator-face font-lock-property-use-face font-lock-punctuation-face
       font-lock-bracket-face font-lock-delimiter-face font-lock-misc-punctuation-face
       typst-ts-markup-item-indicator-face typst-ts-markup-term-indicator-face
       typst-ts-markup-rawspan-indicator-face typst-ts-markup-rawspan-blob-face
       typst-ts-markup-rawblock-indicator-face typst-ts-markup-rawblock-lang-face
       typst-ts-markup-rawblock-blob-face
       typst-ts-error-face typst-ts-shorthand-face typst-ts-markup-linebreak-face
       typst-ts-markup-quote-face typst-ts-markup-url-face typst-ts-math-indicator-face)))
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '((typst-ts-mode) "tinymist"))))

;; internal
(use-package use-package-helpers
  :config
  (dolist (func '(eval-last-sexp lispy-eval))
    (advice-add func :before-until #'uph-eval-last-sexp-advice)))

(use-package verb
  :ensure t
  :after org
  :init
  (keymap-set org-mode-map "C-c C-r" verb-command-map))

(defun my-yaml-ts-mode-setup ()
  "Hook used for yaml-ts-mode"
  (setq-local tab-width 2))

(use-package yaml-ts-mode
  :hook (yaml-ts-mode . my-yaml-ts-mode-setup))

(defun my-yasnippet-snippet-mode-hook ()
  (setq-local require-final-newline nil))

(use-package yasnippet
  :ensure t
  :hook ((elpaca-after-init . yas-global-mode)
         (snippet-mode . my-yasnippet-snippet-mode-hook))
  :custom
  (yas-snippet-dirs (list (expand-file-name "snippets/" user-emacs-directory)
                          (expand-file-name "cloud/snippets" user-emacs-directory)))
  :init
  (setopt yas-alias-to-yas/prefix-p nil))

(defun my-yasnippet-capf-install ()
  (add-to-list 'completion-at-point-functions #'yasnippet-capf))

(use-package yasnippet-capf
  :ensure t
  :after yasnippet)

(provide 'init-misc)
