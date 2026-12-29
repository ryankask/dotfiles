;;; themegen.el --- Derive Prot's themes for other software  -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ryan Kaskel

;; Author: Ryan Kaskel <dev@ryankaskel.com>
;; Keywords: tools, tools, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Derive themes for other software using the Modus, Ef and Doric
;; colour palettes registered with modus-themes.

;;; Code:

(require 'cl-lib)
(require 'modus-themes)
(require 'ef-themes)
(require 'doric-themes)

(defvar themegen-all-themes
  (modus-themes-get-all-known-themes)
  "Modus themes and their registered derivatives.")

(defvar themegen--select-theme-history nil
  "Theme selection history")

(defun themegen--select-theme (&optional prompt)
  "Prompt the user for `themegen-all-themes'."
  (intern
   (completing-read
    (or prompt "Select theme: ")
    themegen-all-themes
    nil t nil
    'themegen--select-theme-history)))

(defun themegen--get-theme-color (palette keys)
  "Return the first literal string or resolvable colour in KEYS from PALETTE."
  (cl-some (lambda (key)
             (if (stringp key)
                 key
               (let ((color (modus-themes-retrieve-palette-value key palette)))
                 (unless (eq color 'unspecified) color))))
           keys))

(defun themegen--build-theme-values (theme map)
  "Use MAP to translate the values of Prot's emacs THEME to an alist
of theme keys and values suitable for another application.

Modus loads THEME's palette on demand without enabling the theme.

Entries in MAP can use a conditional format:
  (\"key\" :dark (bg-main) :light (fg-main))
This selects different palette keys depending on whether the theme
has a dark or light background."
  (let* ((palette (or (modus-themes-get-theme-palette theme nil :with-user-palette)
                      (error "No palette found for theme `%s'" theme)))
         (dark-p (modus-themes-color-dark-p
                  (modus-themes-retrieve-palette-value 'bg-main palette))))
    (mapcar
     (pcase-lambda (`(,conf-key . ,theme-keys))
       (let ((keys (if (memq :dark theme-keys)
                       (plist-get theme-keys (if dark-p :dark :light))
                     theme-keys)))
         (cons conf-key (or (themegen--get-theme-color palette keys) 'unspecified))))
     map)))

(defun themegen--format-config (theme map config-format)
  "Generate a config string for THEME using translation MAP and
formatted with CONFIG-FORMAT.

CONFIG-FORMAT is a function that takes a key and value and returns a
 string formatted for an app's theming configuration."
  (let ((items (themegen--build-theme-values theme map)))
    (with-temp-buffer
      (pcase-dolist (`(,key . ,value) items)
        (when (not (eq value 'unspecified))
          (insert (funcall config-format key value))))
      (buffer-string))))

;; Kitty

(defvar themegen-kitty-themes-dir
  "~/Projects/dotfiles/.config/kitty/themes"
  "Default directory to store generated kitty themes.")

(defvar themegen-kitty-theme-metadata
  "## author: Ryan Kaskel\n## license: GNU GPLv3\n## blurb: Powered by Protesilaos Stavrou's emacs themes"
  "Default metadata for kitty themes")

(defvar themegen-kitty-colors-alist
  '(("background" bg-main)
    ("foreground" fg-main)
    ("cursor" cursor)
    ("cursor_text_color" bg-main)
    ("url_color" blue)
    ("active_border_color" fg-dim)
    ("inactive_border_color" bg-dim)
    ("bell_border_color" yellow-cooler)
    ;; ("active_tab_foreground" green)
    ;; ("active_tab_background" bg-dim)
    ;; ("inactive_tab_foreground" fg-dim)
    ;; ("inactive_tab_background" bg-main)
    ("selection_foreground" bg-main)
    ("selection_background" fg-main)
    ("macos_titlebar_color" "background")
    ;; black
    ("color0" :dark (bg-main) :light (fg-main))
    ;; light black
    ("color8" :dark (bg-dim) :light (fg-dim))
    ;; red
    ("color1" red)
    ;; light red
    ("color9" red-warmer)
    ;; green
    ("color2" green)
    ;; light green
    ("color10" green-warmer)
    ;; yellow
    ("color3" yellow)
    ;; light yellow
    ("color11" yellow-cooler)
    ;; blue
    ("color4" blue)
    ;; light blue
    ("color12" blue-warmer)
    ;; magenta
    ("color5" magenta)
    ;; light magenta
    ("color13" magenta-cooler)
    ;; cyan
    ("color6" cyan)
    ;; light cyan
    ("color14" cyan-cooler)
    ;; white
    ("color7" :dark (fg-dim) :light (bg-dim))
    ;; bright white
    ("color15" :dark (fg-main) :light (bg-main)))
  "Map kitty theme keys to the colours of the Modus, Ef and Doric theme palettes.")

(defun themegen--format-kitty-config (theme)
  "Generate a partial config file string for kitty with the appropriate
items for THEME."
  (themegen--format-config
   theme
   themegen-kitty-colors-alist
   (lambda (key value) (format "%s %s\n" key value))))

(defun themegen--save-kitty-theme-file (theme &optional dir)
  "Save the converted THEME to DIR. If DIR is nil,
 `themegen-kitty-themes-dir' is used."
  (write-region
   (format
    "%s\n\n%s"
    themegen-kitty-theme-metadata
    (themegen--format-kitty-config theme))
   nil
   (expand-file-name (format "%s.conf" theme) (or dir themegen-kitty-themes-dir))))

(defun themegen--generate-kitty-rc-set-colors-args (theme)
  "Generate a list of color options to send to kitty's `set-colors'
remote control command."
  (delq nil
        (mapcar
         (pcase-lambda (`(,key . ,color))
           (unless (or (eq color 'unspecified)
                       (equal color "background"))
             (format "%s=%s" key color)))
         (themegen--build-theme-values theme themegen-kitty-colors-alist))))

(defun themegen-generate-kitty-themes ()
  "Generate kitty theme files for all themes available in the
 Modus, Ef and Doric collections."
  (interactive)
  (dolist (theme themegen-all-themes)
    (themegen--save-kitty-theme-file theme)))

;; fzf

(defvar themegen-fzf-colors-alist
  '(("fg" fg-main)
    ("bg" bg-main)
    ("hl" accent-0)
    ("fg+" fg-main)
    ("bg+" bg-completion)
    ("hl+" accent-0)
    ("info" fg-prompt)
    ("border" border)
    ("prompt" fg-prompt)
    ("pointer" fg-prompt)
    ("marker" fg-prompt)
    ("spinner" comment)
    ("header" fg-dim)
    ("gutter" "-1"))
  "Map of fzf color keys to the colours of the Modus, Ef and Doric theme palettes.")

(defun themegen-generate-fzf-color-option (theme &optional copy-to-clipboard)
  "Generate an FZF --color option for THEME."
  (interactive (list (themegen--select-theme) current-prefix-arg))
  (let* ((value (themegen--format-config
                 theme
                 themegen-fzf-colors-alist
                 (lambda (key value) (format "%s:%s," key value))))
         (option (format "--color=%s" (string-trim-right value ","))))
    (if copy-to-clipboard
        (gui-set-selection 'CLIPBOARD option)
      option)))

(defvar themegen-fzf-rc-file-path (expand-file-name "~/.zshrc")
  "Path to shell rc file that contains the `FZF_DEFAULT_OPTS'
export.")

(defun themegen--find-fzf-default-opts-export ()
  "Find and return the `FZF_DEFAULT_OPTS' export in the current
buffer."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "export FZF_DEFAULT_OPTS=\\\"\\(?:[^\"]\\|\n\\)+\\\"" nil t)
      (match-string-no-properties 0))))

(defun themegen--extract-fzf-default-opts-export (&optional file)
  "Find and return the full shell export of `FZF_DEFAULT_OPTS'."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (or file themegen-fzf-rc-file-path)))
    (themegen--find-fzf-default-opts-export)))

(defvar themegen--fzf-color-option-regexp
  "\\(--color=\\(?:[a-z+]+:\\(?:#[A-Za-z0-9]\\{6\\}\\|-1\\)+,?\\)+\\)"
  "Regular expression to find the FZF color option in a string.")

(defun themegen--replace-fzf-color-option (export theme)
  "Replace the --color option in EXPORT with the value for THEME."
  (let ((option (themegen-generate-fzf-color-option theme)))
    (with-temp-buffer
      (insert export)
      (goto-char (point-min))
      (when (re-search-forward themegen--fzf-color-option-regexp nil t)
        (replace-match option)
        (buffer-string)))))

(defun themegen-set-fzf-default-opts-color-option (theme &optional file)
  "Replace the --color option for the exported FZF_DEFAULT_OPTS
 environment variable in FILE withe value for THEME."
  (interactive
   (list
    (themegen--select-theme)
    (read-file-name "zshrc:" "~/" nil t ".zshrc")))
  (let ((option (themegen-generate-fzf-color-option theme))
        (rc (expand-file-name (or file "~/.zshrc"))))
    (with-temp-buffer
      (insert-file-contents rc nil nil nil t)
      (goto-char (point-min))
      (when (re-search-forward themegen--fzf-color-option-regexp nil t)
        (replace-match option)
        (write-file rc)
        (revert-buffer t t)
        (themegen--find-fzf-default-opts-export)))))

;; Activation

(defvar themegen-kitty-socket "unix:/tmp/kitty"
  "Path to a kitty socket")

(defvar themegen-kitty-command-buffer-name " *kitty-command*"
  "Name of the buffer associated with kitty command processes")

(defun themegen--run-kitty-command (&rest args)
  (apply #'start-process
         `("kitty-cmd" ,themegen-kitty-command-buffer-name
           "kitty" "@" "--to" ,themegen-kitty-socket ,@args)))

(defun themegen-activate-kitty-theme (theme &optional save-conf no-export-fzf-opts)
  "Activate THEME using kitty's remote control feature. If SAVE-CONF
is non-nil, it will use Kitty's theme selection mechanism to save
the theme for future sessions. Otherwise, the theme will only be
active for the current session.

If NO-EXPORT-FZF-OPTS is non-nil, `FZF_DEFAULT_OPTS' won't be
 exported in the active kitty window."
  (interactive (list (themegen--select-theme) (y-or-n-p "Save? ") nil))
  (if save-conf
      (themegen--run-kitty-command "kitten" "themes" (symbol-name theme))
    (apply #'themegen--run-kitty-command
           `("set-colors" "--all" "--configured"
             ,@(themegen--generate-kitty-rc-set-colors-args theme))))
  (when-let* (((not no-export-fzf-opts))
              (export (if save-conf
                          (themegen-set-fzf-default-opts-color-option theme)
                        (themegen--replace-fzf-color-option
                         (themegen--extract-fzf-default-opts-export)
                         theme))))
    (themegen--run-kitty-command "send-text" (concat export ""))))

;; Pi

(require 'json)

(defvar themegen-pi-themes-dir
  (expand-file-name "~/.pi/agent/themes/")
  "Directory where generated Pi themes are written.")

(defvar themegen-pi-themes themegen-all-themes
  "Modus, Ef, and Doric themes exported for Pi.")

(defvar themegen-pi-schema-url
  "https://pi.dev/schemas/theme.schema.json"
  "Schema URL written into generated Pi themes.")

(defconst themegen-pi-modus-colors-alist
  '(("accent" accent-0)
    ("border" border)
    ("borderAccent" accent-0)
    ("borderMuted" bg-inactive bg-dim)
    ("success" prose-done green info)
    ("error" err red)
    ("warning" warning yellow-warmer)
    ("muted" fg-dim comment)
    ("dim" fg-dim)
    ("text" fg-main)
    ("thinkingText" fg-dim comment)

    ("selectedBg" bg-active bg-completion)
    ("userMessageBg" bg-alt bg-dim)
    ("userMessageText" fg-main)
    ("customMessageBg" bg-completion bg-alt bg-dim)
    ("customMessageText" fg-main)
    ("customMessageLabel" accent-1 accent-0)
    ("toolPendingBg" bg-warning bg-hl-line bg-dim)
    ("toolSuccessBg" bg-info bg-hl-line bg-dim)
    ("toolErrorBg" bg-err bg-hl-line bg-dim)
    ("toolTitle" fg-main)
    ("toolOutput" fg-dim comment)

    ("mdHeading" rainbow-0 accent-0)
    ("mdLink" fg-link blue)
    ("mdLinkUrl" fg-dim)
    ("mdCode" fg-prose-code constant cyan)
    ("mdCodeBlock" fg-main)
    ("mdCodeBlockBorder" border)
    ("mdQuote" fg-dim)
    ("mdQuoteBorder" border)
    ("mdHr" border)
    ("mdListBullet" fg-dim)

    ("toolDiffAdded" fg-added green)
    ("toolDiffRemoved" fg-removed red)
    ("toolDiffContext" fg-dim)

    ("syntaxComment" comment)
    ("syntaxKeyword" keyword)
    ("syntaxFunction" fnname)
    ("syntaxVariable" variable)
    ("syntaxString" string)
    ("syntaxNumber" constant number)
    ("syntaxType" type)
    ("syntaxOperator" operator)
    ("syntaxPunctuation" punctuation)

    ("thinkingOff" fg-dim)
    ("thinkingMinimal" border)
    ("thinkingLow" blue)
    ("thinkingMedium" cyan)
    ("thinkingHigh" magenta)
    ("thinkingXhigh" red-warmer)
    ("thinkingMax" red-intense red-warmer)
    ("bashMode" success green warning))
  "Map Pi colors to Modus, Ef and Doric palette entries.")

(defun themegen--format-pi-config (theme)
  "Return the JSON Pi theme for THEME."
  (let* ((palette (or (modus-themes-get-theme-palette theme)
                      (error "No palette found for theme `%s'" theme)))
         (get (lambda (keys)
                (or (themegen--get-theme-color palette keys)
                    (error "No usable Pi color for %S in theme `%s'" keys theme))))
         (color-map (mapcar (lambda (entry)
                              (cons (car entry) (funcall get (cdr entry))))
                            themegen-pi-modus-colors-alist))
         (object
          `(("$schema" . ,themegen-pi-schema-url)
            ("name" . ,(symbol-name theme))
            ("colors" . ,color-map)
            ("export"
             . (("pageBg" . ,(funcall get '(bg-main)))
                ("cardBg" . ,(funcall get '(bg-alt bg-dim)))
                ("infoBg" . ,(funcall get '(bg-warning bg-hl-line bg-dim))))))))
    (let ((json-encoding-pretty-print t))
      (concat (json-encode object) "\n"))))

(defun themegen--save-pi-theme-file (theme &optional dir)
  "Write THEME's Pi JSON file to DIR."
  (let ((directory (file-name-as-directory
                    (expand-file-name (or dir themegen-pi-themes-dir)))))
    (make-directory directory t)
    (write-region
     (themegen--format-pi-config theme)
     nil
     (expand-file-name (format "%s.json" theme) directory)
     nil
     'silent)))

(defun themegen--select-pi-theme (&optional prompt)
  "Prompt for a theme among `themegen-pi-themes'."
  (intern
   (completing-read
    (or prompt "Select Pi theme: ")
    themegen-pi-themes
    nil t nil
    'themegen--select-theme-history)))

(defun themegen-generate-pi-themes ()
  "Generate Pi JSON themes for Modus, Ef, and Doric."
  (interactive)
  (dolist (theme themegen-pi-themes)
    (themegen--save-pi-theme-file theme))
  (message "Generated %d Pi themes in %s"
           (length themegen-pi-themes)
           (expand-file-name themegen-pi-themes-dir)))

(defun themegen-generate-pi-theme (theme)
  "Generate one selected Pi THEME."
  (interactive (list (themegen--select-pi-theme)))
  (themegen--save-pi-theme-file theme)
  (message "Generated Pi theme `%s' in %s"
           theme
           (expand-file-name themegen-pi-themes-dir)))

(defun themegen-check-pi-themes ()
  "Check that all generated Pi themes are present and valid JSON."
  (interactive)
  (let ((directory (file-name-as-directory
                    (expand-file-name themegen-pi-themes-dir)))
        (errors nil))
    (dolist (theme themegen-pi-themes)
      (let ((file (expand-file-name (format "%s.json" theme) directory)))
        (cond
         ((not (file-readable-p file))
          (push (format "%s: missing file" theme) errors))
         (t
          (condition-case err
              (let* ((json-object-type 'alist)
                     (json-array-type 'list)
                     (json-key-type 'string)
                     (data (json-read-file file))
                     (colors (cdr (assoc "colors" data)))
                     (expected (mapcar #'car themegen-pi-modus-colors-alist))
                     (missing (cl-set-difference
                               expected
                               (mapcar #'car colors)
                               :test #'string=)))
                (when missing
                  (push (format "%s: missing colors %S" theme missing) errors)))
            (error
             (push (format "%s: %s" theme (error-message-string err)) errors)))))))
    (if errors
        (error "Pi theme checks failed:\n%s"
               (mapconcat #'identity (nreverse errors) "\n"))
      (message "Checked %d Pi themes in %s"
               (length themegen-pi-themes)
               directory))))

(provide 'themegen)
;;; themegen.el ends here
