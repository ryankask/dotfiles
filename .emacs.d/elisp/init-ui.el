;;; -*- lexical-binding: t; -*-

(require 'cl-lib)

(unless noninteractive
  (set-face-attribute 'default nil :family "Iosevka" :height 160)
  (set-face-attribute 'fixed-pitch nil :family "Iosevka")
  (set-face-attribute 'fixed-pitch-serif nil :family "Iosevka Slab")
  (set-face-attribute 'variable-pitch nil :family "Iosevka Aile")
  (set-fontset-font t 'unicode "Symbols Nerd Font Mono" nil 'append)
  (set-fontset-font t 'emoji "Noto Color Emoji"))

;; mode line settings
(column-number-mode t)
(size-indication-mode t)

;; Most of these are from doom-ui.el
(setq confirm-kill-emacs 'yes-or-no-p
      ring-bell-function #'ignore
      visible-bell nil
      frame-resize-pixelwise t
      window-resize-pixelwise nil
      use-dialog-box nil
      enable-recursive-minibuffers t
      use-short-answers t
      ;; Do not allow the cursor in the minibuffer prompt
      minibuffer-prompt-properties
      '(read-only t intangible t cursor-intangible t face minibuffer-prompt))

(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

(defun my-toggle-window-dedication ()
  "Toggles window dedication in the selected window."
  (interactive)
  (set-window-dedicated-p
   (selected-window)
   (not (window-dedicated-p (selected-window)))))

(use-package window
  :bind
  ("s-`" . delete-window)
  ("s-1" . delete-other-windows)
  ("s-2" . split-window-below)
  ("s-3" . split-window-right)
  ("s-w d" . my-toggle-window-dedication))

(use-package windmove
  :bind (("C-s-h" . windmove-left)
         ("C-s-n" . windmove-down)
         ("C-s-e" . windmove-up)
         ("C-s-i" . windmove-right)
         ("s-w h" . windmove-left)
         ("s-w n" . windmove-down)
         ("s-w e" . windmove-up)
         ("s-w i" . windmove-right)
         :repeat-map my-windmove-repeat-map
         ("h" . windmove-left)
         ("n" . windmove-down)
         ("e" . windmove-up)
         ("i" . windmove-right)))

(use-package tab-bar
  :hook (elpaca-after-init . tab-bar-history-mode)
  :custom
  (tab-bar-history-limit 100)
  :bind (("M-s-ESC" . tab-bar-history-back)
         ("C-M-s-]" . tab-bar-history-forward)
         ("C-c <left>" . nil)
         ("C-c <right>" . nil)))

(use-package display-line-numbers
  :custom
  (display-line-numbers-grow-only t)
  :hook ((prog-mode text-mode conf-mode) . display-line-numbers-mode))

(defvar my-theme-appearance-themes
  '((light . modus-operandi)
    (dark . modus-vivendi))
  "Theme to load for each desktop appearance, `light' or `dark'.")

(defvar my-theme-appearance-function #'ignore
  "Function of no arguments that returns the desktop appearance.
It returns `light', `dark' or nil.  Platform modules such as init-macos
set it.  When it returns nil, the startup theme is the `light' one.")

(defun my-theme-background-mode (&optional theme)
  "Return the background mode of THEME: `light', `dark' or nil.
THEME defaults to the highest-priority enabled theme that has one.  The
Modus, Ef and Doric themes declare it.  The `user' theme does not."
  (seq-some (lambda (theme)
              (plist-get (get theme 'theme-properties) :background-mode))
            (if theme (list theme) custom-enabled-themes)))

(defun my-theme-apply-appearance (appearance)
  "Load the theme in `my-theme-appearance-themes' for APPEARANCE.
Do nothing if the active theme already has that background mode."
  (unless (eq appearance (my-theme-background-mode))
    (modus-themes-load-theme
     (alist-get appearance my-theme-appearance-themes))))

(defun my-modus-themes-customise-faces ()
  "Set faces that use colours from the active theme's palette.
Add them to the active theme, not to the `user' theme with
`custom-set-faces'.  Customize saves `user' faces to `custom-file',
which would fix the colours of whichever theme was active."
  (modus-themes-with-colors
    (custom-theme-set-faces
     (modus-themes-get-current-theme)
     `(gptel-response-highlight ((,c :background ,bg-hl-line))))))

(defun my-modus-themes-init ()
  (require 'modus-themes)
  (my-theme-apply-appearance
   (or (funcall my-theme-appearance-function) 'light)))

(defvar my-modus-themes-common-palette-overrides
  '((bg-region bg-lavender)
    (fg-region unspecified)
    (bg-paren-match bg-magenta-intense)
    (border-mode-line-active bg-mode-line-active)
    (border-mode-line-inactive bg-mode-line-inactive))
  "Overrides to set for each core modus theme")

(use-package modus-themes
  :ensure (:host github :repo "protesilaos/modus-themes" :depth 1)
  :custom
  (modus-themes-bold-constructs nil)
  (modus-themes-italic-constructs t)
  :bind ("C-o w" . modus-themes-toggle)
  :hook ((elpaca-after-init . modus-themes-include-derivatives-mode)
         (elpaca-after-init . my-modus-themes-init)
         (modus-themes-after-load-theme . my-modus-themes-customise-faces))
  :config
  ;; Per theme, not `modus-themes-common-palette-overrides': that also
  ;; applies to Ef themes, which lack `bg-lavender' and
  ;; `bg-mode-line-inactive'.  Plain `set', because `custom-set-variables'
  ;; marks the values as saved and Customize copies them to `custom-file'.
  (dolist (theme modus-themes-items)
    (set (intern (format "%s-palette-overrides" theme))
         my-modus-themes-common-palette-overrides)))

(use-package ef-themes
  :after modus-themes
  :ensure (:host github :repo "protesilaos/ef-themes" :depth 1))

(defun my-doric-themes--retrieve-palette-value (color palette)
  "Return COLOR from PALETTE."
  (let ((value (car (alist-get color palette))))
    (cond
     ((or (stringp value)
          (eq value 'unspecified))
      value)
     ((and (symbolp value) value)
      (my-doric-themes--retrieve-palette-value value palette))
     (t
      'unspecified))))

(defun my-doric-themes-get-color-value (color &optional overrides theme)
  "Return color value of named COLOR for current Doric theme."
  (if-let* ((theme (or theme (doric-themes--current-theme)))
            (palette (symbol-value (intern (format "%s-palette" theme))))
            (value (my-doric-themes--retrieve-palette-value color palette)))
      value
    'unspecified))

(defun my-doric-themes-init ()
  (require 'doric-themes)
  (doric-themes-select 'doric-light))

(use-package doric-themes
  :ensure (:host github :repo "protesilaos/doric-themes" :depth 1))

(defcustom my-theme-update-external-themes t
  "Determines whether changing a modus-theme or ef-themes theme also
updates other software's themes like kitty."
  :type 'boolean)

(defvar my-theme-update-external-themes-ready nil
  "Ensure that emacs only sends theme updates after loading.")

(defun my-theme-match-theme (theme)
  (if (null my-theme-update-external-themes-ready)
      (setq my-theme-update-external-themes-ready t)
    (when my-theme-update-external-themes
      (themegen-activate-kitty-theme theme))))

(use-package themegen
  :commands (themegen-activate-kitty-theme themegen-generate-kitty-themes)
  :hook ((modus-themes-after-load-theme
          . (lambda () (my-theme-match-theme (modus-themes-get-current-theme))))
         (doric-themes-post-load
          . (lambda () (my-theme-match-theme (doric-themes--current-theme))))))

(use-package transient
  :ensure t)

(use-package minions
  :ensure t
  :custom
  (minions-mode-line-lighter "󰍜")
  :bind ("C-c =" . minions-minor-modes-menu)
  :init
  (minions-mode 1))

(use-package goggles
  :ensure t
  :hook ((prog-mode text-mode) . goggles-mode)
  :config
  (setq-default goggles-pulse t))

(use-package posframe
  :ensure t
  :defer t)

(provide 'init-ui)
