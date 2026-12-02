;;; -*- lexical-binding: t; -*-

(setq ns-function-modifier 'hyper
      ring-bell-function 'ignore
      trash-directory "~/.Trash"
      native-comp-driver-options '("-Wl,-w"))

;; GNU ls, for `dired-listing-switches'.
(setq insert-directory-program "gls")

;; Appearance

(defun my-macos-system-appearance ()
  "Return the macOS appearance, `light' or `dark', or nil if unknown."
  (bound-and-true-p ns-system-appearance))

(defun my-macos-follow-system-appearance (appearance)
  "Load the theme for APPEARANCE after the startup theme has loaded.
Before that, `my-modus-themes-init' reads the appearance itself."
  (when (my-theme-background-mode)
    (my-theme-apply-appearance appearance)))

;; emacs-plus patch: https://github.com/d12frosted/homebrew-emacs-plus#system-appearance-change
(when (boundp 'ns-system-appearance-change-functions)
  (setq my-theme-appearance-function #'my-macos-system-appearance)
  (add-hook 'ns-system-appearance-change-functions
            #'my-macos-follow-system-appearance))

(defun my-macos-sync-titlebar (theme)
  "Make every frame's titlebar match the background mode of THEME.
Also update `default-frame-alist' for new frames.  Ignore themes without
a background mode, such as `user'."
  (when-let* ((mode (my-theme-background-mode theme)))
    (let ((params `((ns-transparent-titlebar . t)
                    (ns-appearance . ,mode))))
      (dolist (frame (frame-list))
        (when (eq (framep frame) 'ns)
          (modify-frame-parameters frame params)))
      (pcase-dolist (`(,param . ,value) params)
        (setf (alist-get param default-frame-alist) value)))))

(add-hook 'enable-theme-functions #'my-macos-sync-titlebar)

(use-package exec-path-from-shell
  :disabled t
  :ensure t
  :config
  (setq exec-path-from-shell-arguments nil
        exec-path-from-shell-variables (append exec-path-from-shell-variables
                                               (list "GOPATH" "DOTFILES")))
  (exec-path-from-shell-initialize))

;; Dictionary.app integration

(defun my-dict-app-lookup-word (word)
  "Lookup WORD in macOS's Dictionary.app."
  (interactive "sWord: ")
  (start-process "dictionary.app" nil "open"
                 (url-encode-url (concat "dict://" word))))

(defun my-dict-app-lookup-word-at-point ()
  "Query macOS's Dictionary.App using the current word at point."
  (interactive)
  (when-let* ((word (word-at-point t)))
    (my-dict-app-lookup-word word)))

(with-eval-after-load 'embark
  (bind-key "f" #'my-dict-app-lookup-word-at-point embark-identifier-map))

;; Rectangle app helpers

(defconst my-rectangle-actions
  (list "left-half" "right-half" "center-half" "top-half" "bottom-half"
        "top-left" "top-right" "bottom-left" "bottom-right"
        "first-third" "center-third" "last-third"
        "first-two-thirds" "last-two-thirds"
        "maximize" "almost-maximize" "maximize-height"
        "smaller" "larger" "center" "restore"
        "next-display" "previous-display"
        "move-left" "move-right" "move-up" "move-down"
        "first-fourth" "second-fourth" "third-fourth" "last-fourth"
        "first-three-fourths" "last-three-fourths"
        "top-left-sixth" "top-center-sixth" "top-right-sixth"
        "bottom-left-sixth" "bottom-center-sixth" "bottom-right-sixth"
        "specified" "reverse-all"
        "top-left-ninth" "top-center-ninth" "top-right-ninth"
        "middle-left-ninth" "middle-center-ninth" "middle-right-ninth"
        "bottom-left-ninth" "bottom-center-ninth" "bottom-right-ninth"
        "top-left-third" "top-right-third"
        "bottom-left-third" "bottom-right-third"
        "top-left-eighth" "top-center-left-eighth" "top-center-right-eighth"
        "top-right-eighth" "bottom-left-eighth" "bottom-center-left-eighth"
        "bottom-center-right-eighth" "bottom-right-eighth"
        "tile-all" "cascade-all"))

(defun my-rectangle-exec-action (name)
  "Execute Rectangle app action NAME using the open command. NAME
 must be one the values in `my-rectangle-app-actions'."
  (interactive (list (completing-read "Action: " my-rectangle-actions)))
  (call-process
   "open" nil 0 nil "-g" (format "rectangle://execute-action?name=%s" name)))

(dolist (action my-rectangle-actions)
  (defalias (intern (format "my-rectangle-exec-action--%s" action))
    (lambda ()
      (interactive)
      (my-rectangle-exec-action action))
    (format "Execute Rectangle app action `%s'" action)))

(defun my-rectangle-set-up-transient ()
  "Set up the rectangle transient"
  (transient-define-prefix my-rectangle-dispatch ()
    "Rectangle app dispatcher"
    [["Halves"
      ("l" "left half" my-rectangle-exec-action--left-half)
      ("r" "right half" my-rectangle-exec-action--right-half)
      ("c" "center half" my-rectangle-exec-action--center-half)
      ("th" "top half" my-rectangle-exec-action--top-half)
      ("bh" "bottom half" my-rectangle-exec-action--bottom-half)]
     ["Corners"
      ("tl" "top left" my-rectangle-exec-action--top-left)
      ("tr" "top right" my-rectangle-exec-action--top-right)
      ("bl" "bottom left" my-rectangle-exec-action--bottom-left)
      ("br" "bottom right" my-rectangle-exec-action--bottom-right)]
     ["Thirds"
      ("3l" "first third" my-rectangle-exec-action--first-third)
      ("3c" "center third" my-rectangle-exec-action--center-third)
      ("3r" "last third" my-rectangle-exec-action--last-third)
      ("," "first two thirds" my-rectangle-exec-action--first-two-thirds)
      ("." "last two thirds" my-rectangle-exec-action--last-two-thirds)]
     ["Edges"
      ("el" "move left" my-rectangle-exec-action--move-left)
      ("er" "move right" my-rectangle-exec-action--move-right)
      ("eu" "move up" my-rectangle-exec-action--move-up)
      ("ed" "move down" my-rectangle-exec-action--move-down)]
     ["Size"
      ("m" "maximise" my-rectangle-exec-action--maximize)
      ("a" "almost maximise" my-rectangle-exec-action--almost-maximize)
      ("u" "maximise height" my-rectangle-exec-action--maximize-height)
      ("-" "smaller" my-rectangle-exec-action--smaller)
      ("+" "larger" my-rectangle-exec-action--larger)
      ("=" "center" my-rectangle-exec-action--center)
      ("v" "restore" my-rectangle-exec-action--restore)]])
  (bind-key "s-f" #'my-rectangle-dispatch))

(add-hook 'elpaca-after-init-hook #'my-rectangle-set-up-transient)

(provide 'init-macos)
