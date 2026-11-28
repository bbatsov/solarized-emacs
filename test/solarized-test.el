;;; solarized-test.el --- Tests for solarized-theme  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Buttercup test suite for the Solarized theme family.
;;
;; Face assertions read directly from the `theme-face' property rather than
;; going through `face-attribute' - in batch mode, faces aren't recomputed to
;; reflect theme specs, so `face-attribute' would miss what the theme sets.
;; `theme-face' is the source of truth.

;;; Code:

(require 'buttercup)
(require 'solarized)
(require 'solarized-palettes)
(require 'seq)
(require 'solarized-face-audit
         (expand-file-name
          "solarized-face-audit.el"
          (file-name-directory
           (or load-file-name buffer-file-name default-directory))))


;; Make the theme files loadable from the project root.
(defconst solarized-test--root
  (expand-file-name
   ".." (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "Project root, used to find the theme sources.")

(add-to-list 'custom-theme-load-path solarized-test--root)

(defconst solarized-test--variants
  '(solarized-dark
    solarized-light
    solarized-dark-high-contrast
    solarized-light-high-contrast
    solarized-gruvbox-dark
    solarized-gruvbox-light
    solarized-selenized-black
    solarized-selenized-dark
    solarized-selenized-light
    solarized-selenized-white
    solarized-wombat-dark
    solarized-zenburn
    solarized-everforest-dark
    solarized-everforest-light
    solarized-flexoki-dark
    solarized-flexoki-light
    solarized-kanagawa-wave
    solarized-kanagawa-dragon
    solarized-kanagawa-lotus
    solarized-nightfox
    solarized-dayfox
    solarized-dawnfox
    solarized-duskfox
    solarized-nordfox
    solarized-terafox
    solarized-carbonfox
    solarized-carbon-dark
    solarized-carbon-light
    solarized-apple-dark
    solarized-apple-light)
  "Every variant the package ships.")

(defconst solarized-test--palettes
  '((solarized-dark                 . solarized-dark-color-palette-alist)
    (solarized-light                . solarized-light-color-palette-alist)
    (solarized-dark-high-contrast   . solarized-dark-high-contrast-palette-alist)
    (solarized-light-high-contrast  . solarized-light-high-contrast-palette-alist)
    (solarized-gruvbox-dark         . solarized-gruvbox-dark-color-palette-alist)
    (solarized-gruvbox-light        . solarized-gruvbox-light-color-palette-alist)
    (solarized-selenized-black      . solarized-selenized-black-color-palette-alist)
    (solarized-selenized-dark       . solarized-selenized-dark-color-palette-alist)
    (solarized-selenized-light      . solarized-selenized-light-color-palette-alist)
    (solarized-selenized-white      . solarized-selenized-white-color-palette-alist)
    (solarized-zenburn              . solarized-zenburn-color-palette-alist)
    (solarized-everforest-dark      . solarized-everforest-dark-color-palette-alist)
    (solarized-everforest-light     . solarized-everforest-light-color-palette-alist)
    (solarized-flexoki-dark         . solarized-flexoki-dark-color-palette-alist)
    (solarized-flexoki-light        . solarized-flexoki-light-color-palette-alist)
    (solarized-kanagawa-wave        . solarized-kanagawa-wave-color-palette-alist)
    (solarized-kanagawa-dragon      . solarized-kanagawa-dragon-color-palette-alist)
    (solarized-kanagawa-lotus       . solarized-kanagawa-lotus-color-palette-alist)
    (solarized-nightfox             . solarized-nightfox-color-palette-alist)
    (solarized-dayfox               . solarized-dayfox-color-palette-alist)
    (solarized-dawnfox              . solarized-dawnfox-color-palette-alist)
    (solarized-duskfox              . solarized-duskfox-color-palette-alist)
    (solarized-nordfox              . solarized-nordfox-color-palette-alist)
    (solarized-terafox              . solarized-terafox-color-palette-alist)
    (solarized-carbonfox            . solarized-carbonfox-color-palette-alist)
    (solarized-carbon-dark          . solarized-carbon-dark-color-palette-alist)
    (solarized-carbon-light         . solarized-carbon-light-color-palette-alist)
    (solarized-apple-dark           . solarized-apple-dark-color-palette-alist)
    (solarized-apple-light          . solarized-apple-light-color-palette-alist))
  "Variants that draw on a named palette, and the variable holding it.
`solarized-wombat-dark' is absent on purpose: it passes its colors inline
to `solarized-with-color-variables-with-palette' rather than naming an
alist, so there is nothing here to point at.  Note also that the two
high-contrast variables break the `-color-palette-alist' naming the
others use.")

(defun solarized-test--reload (variant)
  "Disable any active Solarized theme and (re-)load VARIANT."
  (dolist (v solarized-test--variants)
    (when (custom-theme-enabled-p v)
      (disable-theme v))
    (put v 'theme-settings nil)
    (setq custom-known-themes (delq v custom-known-themes)))
  (load-theme variant t))

(defun solarized-test--face-attr (face variant attr)
  "Return ATTR from FACE's theme-face spec for VARIANT, or nil."
  (let* ((theme-face (get face 'theme-face))
         (entry      (assoc variant theme-face))
         (specs      (cadr entry))
         (first      (car specs))
         (props      (cadr first)))
    (plist-get props attr)))

(defun solarized-test--hex-p (color)
  "Return non-nil if COLOR is a six-digit hex string."
  (and (stringp color) (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" color)))

(defun solarized-test--luminance (hex)
  "Return the WCAG relative luminance of the color HEX."
  (let ((channels (mapcar
                   (lambda (offset)
                     (let ((v (/ (string-to-number
                                  (substring hex offset (+ offset 2)) 16)
                                 255.0)))
                       (if (<= v 0.04045) (/ v 12.92)
                         (expt (/ (+ v 0.055) 1.055) 2.4))))
                   '(1 3 5))))
    (+ (* 0.2126 (nth 0 channels))
       (* 0.7152 (nth 1 channels))
       (* 0.0722 (nth 2 channels)))))

(defun solarized-test--contrast (a b)
  "Return the WCAG contrast ratio between the colors A and B."
  (let* ((la (solarized-test--luminance a))
         (lb (solarized-test--luminance b))
         (lighter (max la lb)) (darker (min la lb)))
    (/ (+ lighter 0.05) (+ darker 0.05))))

(defun solarized-test--file-text (name)
  "Return the text of NAME, relative to the project root."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name solarized-test--root))
    (buffer-string)))

;;; Theme loading

(describe "theme loading"
  (after-each
    (dolist (v solarized-test--variants)
      (when (custom-theme-enabled-p v)
        (disable-theme v))))

  (dolist (variant solarized-test--variants)
    (it (format "loads %s and gives it a background" variant)
      (expect (solarized-test--reload variant) :to-be-truthy)
      (expect (custom-theme-enabled-p variant) :to-be-truthy)
      (expect (solarized-test--hex-p
               (solarized-test--face-attr 'default variant :background))
              :to-be-truthy))))

;;; Palette integrity

(describe "color palettes"
  (it "define the same keys in every named palette"
    (let ((reference (sort (mapcar #'car (symbol-value
                                          (cdr (car solarized-test--palettes))))
                           #'string<)))
      (dolist (entry solarized-test--palettes)
        (expect (cons (car entry)
                      (sort (mapcar #'car (symbol-value (cdr entry))) #'string<))
                :to-equal (cons (car entry) reference)))))

  (it "hold hex color values"
    (dolist (entry solarized-test--palettes)
      (dolist (pair (symbol-value (cdr entry)))
        (expect (solarized-test--hex-p (cdr pair)) :to-be-truthy)))))

;;; Color conversion
;;
;; The suite runs in batch, where `color-name-to-rgb' rounds to the few
;; colors a terminal frame has (#284b54 comes back as pure blue).

(describe "color conversion"
  (it "reads hex colors and color names whatever the frame"
    (expect (solarized-color-name-to-rgb "#284b54")
            :to-equal (list (/ #x2828 65535.0) (/ #x4b4b 65535.0) (/ #x5454 65535.0)))
    (expect (solarized-color-name-to-rgb "gray20") :to-equal '(0.2 0.2 0.2))
    (expect (solarized-color-name-to-rgb "Light Slate Gray")
            :to-equal (solarized-color-name-to-rgb "lightslategray")))

  (it "signals an error for something that is not a color"
    (expect (solarized-color-name-to-rgb "#28b54") :to-throw 'error)))

;;; Line color

(defun solarized-test--forget-theme (theme)
  "Remove every trace of THEME, a theme the test defined itself."
  (when (custom-theme-enabled-p theme)
    (disable-theme theme))
  (mapatoms (lambda (sym)
              (when (get sym 'theme-face)
                (put sym 'theme-face (assq-delete-all theme (get sym 'theme-face))))))
  (put theme 'theme-settings nil)
  (setq custom-known-themes (delq theme custom-known-themes)))

(describe "line color (s-line)"
  (after-each
    (dolist (v solarized-test--variants)
      (when (custom-theme-enabled-p v)
        (disable-theme v))))

  (it "follows the palette rather than staying Solarized cyan"
    (let-alist solarized-gruvbox-dark-color-palette-alist
      (solarized-test--reload 'solarized-gruvbox-dark)
      (expect (solarized-test--face-attr 'vertical-border 'solarized-gruvbox-dark :foreground)
              :to-equal (solarized-color-blend .base01 .base02 0.35 2))))

  (it "uses the palette's own s-line entry when it has one"
    (unwind-protect
        (progn
          (eval `(progn
                   (deftheme solarized-test-s-line)
                   (solarized-with-color-variables 'dark 'solarized-test-s-line
                     ',(cons '(s-line . "#123456") solarized-dark-color-palette-alist)))
                t)
          (enable-theme 'solarized-test-s-line)
          (expect (solarized-test--face-attr 'vertical-border 'solarized-test-s-line :foreground)
                  :to-equal "#123456"))
      (solarized-test--forget-theme 'solarized-test-s-line))))

;;; Syntax highlighting has to be readable on the background
;;
;; This is the contrast that matters most and is measured least: whether the
;; code you are looking at reads against the buffer behind it.  Comments sit
;; lowest by design, so the floor is set just under them rather than at a
;; WCAG grade the palette was never aiming for.

(defconst solarized-test--syntax-floor 2.4
  "Contrast the core syntax faces must reach against their own background.")

(defconst solarized-test--syntax-floor-overrides
  '((solarized-everforest-light . 2.1)   ; its yellow, used for types and warnings
    (solarized-flexoki-light    . 1.95)) ; its comments, at 2.0
  "Variants whose upstream palette sits under `solarized-test--syntax-floor'.
Each floor is set just under what the palette measures, so it still catches
a change that makes the variant less readable than its source.")

(defconst solarized-test--core-syntax-faces
  '(font-lock-comment-face font-lock-string-face font-lock-keyword-face
    font-lock-function-name-face font-lock-variable-name-face
    font-lock-type-face font-lock-constant-face font-lock-builtin-face
    font-lock-doc-face minibuffer-prompt link error warning success)
  "The faces a user reads all day, whatever else the theme covers.")

(describe "core syntax contrast"
  (after-each
    (dolist (v solarized-test--variants)
      (when (custom-theme-enabled-p v)
        (disable-theme v))))

  (dolist (variant solarized-test--variants)
    (it (format "keeps the core faces readable in %s" variant)
      (solarized-test--reload variant)
      (let ((bg (solarized-test--face-attr 'default variant :background))
            (floor (alist-get variant solarized-test--syntax-floor-overrides
                              solarized-test--syntax-floor))
            (illegible '()))
        (dolist (face solarized-test--core-syntax-faces)
          (let ((fg (solarized-test--face-attr face variant :foreground)))
            (when (and (solarized-test--hex-p fg)
                       (< (solarized-test--contrast fg bg) floor))
              (push (list face (solarized-test--contrast fg bg)) illegible))))
        (expect illegible :to-equal '())))))

;;; Faces that inherit have to inherit something readable

(describe "tabbar"
  (after-each
    (dolist (v solarized-test--variants)
      (when (custom-theme-enabled-p v)
        (disable-theme v))))

  ;; `tabbar-unselected' takes its foreground from `tabbar-default' and only
  ;; overrides the background, so a foreground chosen to match
  ;; `tabbar-default''s own background left every unselected tab label
  ;; unreadable.
  (dolist (variant solarized-test--variants)
    (it (format "gives unselected tabs a readable label in %s" variant)
      (solarized-test--reload variant)
      (let ((fg (solarized-test--face-attr 'tabbar-default variant :foreground))
            (bg (solarized-test--face-attr 'tabbar-unselected variant :background)))
        (expect (solarized-test--contrast fg bg) :to-be-greater-than 3.0)))))

;;; Built-in face coverage

(defconst solarized-test--built-in-faces
  '(;; Popular third-party packages, kept free of off-palette colors.
    ;; "eldev audit-faces" checks them in full.
    (helm helm-selection helm-match helm-source-header helm-visible-mark
          helm-ff-directory helm-ff-dotted-directory helm-buffer-not-saved
          helm-grep-lineno helm-ff-rsync-progress-1)
    (lsp-mode lsp-headerline-breadcrumb-path-error-face
              lsp-headerline-breadcrumb-symbols-warning-face
              lsp-dired-path-error-face lsp-installation-buffer-face)
    (popular-packages magit-diff-our-heading magit-diff-added-indicator
                      company-template-field corfu-indexed corfu-quick1
                      vertico-quick1 flycheck-annotate-error-background
                      markdown-highlighting-face)
    ;; Built-in faces whose defaults hardcode colors from outside the palette.
    (basic help-key-binding nobreak-space nobreak-hyphen separator-line
           tool-bar tty-menu-enabled-face tty-menu-selected-face
           minibuffer-nonselected confusingly-reordered textsec-suspicious
           icon-button widget-single-line-field widget-documentation)
    (customize custom-invalid custom-modified custom-set custom-changed
               custom-themed custom-rogue custom-comment
               custom-variable-obsolete)
    (diff diff-error diff-changed-unspecified)
    (ediff ediff-current-diff-Ancestor ediff-fine-diff-Ancestor
           ediff-even-diff-Ancestor ediff-odd-diff-Ancestor)
    (gnus gnus-cite-1 gnus-cite-11 gnus-server-opened gnus-server-denied
          gnus-server-offline gnus-summary-normal-undownloaded mm-uu-extract)
    (hi-lock hi-aquamarine hi-salmon)
    (org org-column org-column-title org-date-selected org-table-header
         org-clock-overlay org-agenda-restriction-lock org-headline-todo
         org-habit-clear-face org-habit-ready-face org-habit-alert-face
         org-habit-overdue-face org-habit-overdue-future-face)
    (ruler-mode ruler-mode-comment-column ruler-mode-goal-column
                ruler-mode-fringes ruler-mode-margins ruler-mode-pad
                ruler-mode-tab-stop)
    (tabs tab-bar-tab-highlight tab-line-tab-inactive-alternate
          tab-line-close-highlight)
    (whitespace whitespace-missing-newline-at-eof)
    (proced proced-cpu proced-mem proced-pid proced-executable
            proced-memory-high-usage proced-run-status-code)
    (package package-mark-install-line package-mark-delete-line)
    (log-view log-view-file log-view-message)
    (elisp-mode elisp-condition elisp-rx elisp-symbol-role
                elisp-symbol-at-mouse elisp-unknown-call)
    (rcirc rcirc-my-nick rcirc-other-nick rcirc-prompt rcirc-server)
    (rst-mode rst-level-1 rst-level-6)
    (todo-mode todo-done todo-mark todo-search todo-top-priority)
    (window-tool-bar window-tool-bar-button window-tool-bar-button-disabled)
    (misc-built-ins cua-rectangle edebug-disabled-breakpoint edmacro-label
                    ert-test-result-expected ert-test-result-unexpected
                    breakpoint-enabled hexl-ascii-region highlight-changes
                    ibuffer-locked-buffer image-dired-thumb-mark makefile-space
                    markdown-ts-code-block-markup-hidden nxml-glyph table-cell
                    which-func cperl-array-face pulse-highlight-face
                    eww-form-file icomplete-vertical-selected-prefix-indicator-face))
  "Alist of (GROUP . FACES) of built-in faces the theme is expected to cover.")

(describe "built-in face coverage"
  (before-all
    (solarized-test--reload 'solarized-dark))
  (after-all
    (disable-theme 'solarized-dark))

  (dolist (entry solarized-test--built-in-faces)
    (let ((group (car entry))
          (faces (cdr entry)))
      (it (format "themes %s" group)
        (dolist (face faces)
          (expect (assq 'solarized-dark (get face 'theme-face))
                  :to-be-truthy)))))

  ;; A theme spec replaces the face's default spec outright, so anything the
  ;; default relied on has to be restated.
  (it "keeps separator-line a thin rule"
    (expect (solarized-test--face-attr 'separator-line 'solarized-dark :height)
            :to-equal 0.1))

  (it "keeps the selected tty menu item apart from the rest of the menu"
    (expect (solarized-test--face-attr 'tty-menu-selected-face 'solarized-dark :background)
            :not :to-equal
            (solarized-test--face-attr 'tty-menu-enabled-face 'solarized-dark :background))))

;;; The shape of the source

(describe "the source"
  (it "defines each face exactly once"
    (let* ((body (solarized-test--file-text "solarized-faces.el"))
           (start 0) (faces '()) (seen (make-hash-table :test 'equal)) (dupes '()))
      (while (string-match "`(\\([^ ()]+\\) ((,class" body start)
        (push (match-string 1 body) faces)
        (setq start (match-end 0)))
      (dolist (face (nreverse faces))
        (when (gethash face seen) (push face dupes))
        (puthash face t seen))
      (expect (delete-dups dupes) :to-equal '()))))

;;; Package headers

(describe "package headers"
  (it "opens with a summary and a lexical-binding cookie"
    (expect (car (split-string (solarized-test--file-text "solarized-theme.el") "\n"))
            :to-match (rx-to-string '(seq ";;; " (1+ nonl) " --- " (1+ nonl)
                                          "-*- lexical-binding: t" (opt ";") " -*-"))))

  (it "declares the headers a package needs"
    (let ((text (solarized-test--file-text "solarized-theme.el")))
      (dolist (header '("Author" "URL" "Version" "Package-Requires"))
        (expect (string-match-p (concat "^;; " header ": ") text) :not :to-be nil))))

  (it "declares a Package-Requires that reads back as an alist"
    (let* ((text (solarized-test--file-text "solarized-theme.el"))
           (_ (string-match "^;; Package-Requires: \\(.*\\)$" text))
           (deps (car (read-from-string (match-string 1 text)))))
      (expect (assq 'emacs deps) :not :to-be nil))))

;;; Emphasis restraint

(defconst solarized-test--emphatic-faces
  '(;; a boxed mode line with weight is the convention, not excess
    mode-line mode-line-inactive
    ;; the agenda leans on weight, slant and underline to separate the day
    ;; you are on from the ones around it
    org-agenda-date org-agenda-date-today org-agenda-structure)
  "Faces allowed to stack three emphasis attributes.")

(describe "emphasis"
  (after-each
    (dolist (v solarized-test--variants)
      (when (custom-theme-enabled-p v)
        (disable-theme v))))

  (it "rarely stacks three emphasis attributes on one face"
    (solarized-test--reload 'solarized-dark)
    (let ((overwrought '()))
      (mapatoms
       (lambda (sym)
         (when (assoc 'solarized-dark (get sym 'theme-face))
           (when (> (seq-count
                     (lambda (attr) (solarized-test--face-attr sym 'solarized-dark attr))
                     '(:weight :slant :underline :box :overline :strike-through))
                    2)
             (unless (memq sym solarized-test--emphatic-faces)
               (push sym overwrought))))))
      (expect overwrought :to-equal '()))))

;;; Built-in face audit
;;
;; The coverage list above only knows the faces someone thought to put in
;; it.  This reads the `defface' forms of the Emacs running the suite and
;; flags every face that hardcodes a color the theme doesn't override, so a
;; new Emacs release can't quietly bring in faces that ignore the palette.

(defconst solarized-test--unthemed-built-in-faces
  '(;; Colors that stand for themselves: mIRC color codes, the page of a
    ;; document, an X-Face bitmap.
    "\\`[bf]g:erc-color-face" "\\`doc-view-svg-face\\'" "\\`gnus-x-face\\'"
    ;; Games.
    "\\`gomoku-" "\\`mpuz-"
    ;; Libraries with few users left, which aren't worth a palette mapping.
    "\\`antlr-" "\\`cvs-" "\\`ebrowse-" "\\`eieio-custom-"
    "\\`\\(?:emacs\\|etc\\)-authors-" "\\`erts-mode-" "\\`idlwave-"
    "\\`newsticker-" "\\`prolog-" "\\`semantic-" "\\`senator-"
    "\\`show-tabs-" "\\`srecode-" "\\`strokes-" "\\`vcursor\\'" "\\`vera-"
    "\\`verilog-" "\\`vhdl-" "\\`viper-")
  "Regexps matching the built-in faces the theme deliberately leaves alone.")

(describe "built-in face audit"
  (before-all
    (solarized-test--reload 'solarized-dark))
  (after-all
    (disable-theme 'solarized-dark))

  (it "themes every face of Emacs that hardcodes a color"
    (let ((directory (solarized-face-audit-lisp-directory)))
      (unless directory
        (buttercup-skip "The Lisp sources of Emacs are not installed"))
      (let ((faces (solarized-face-audit-scan directory)))
        ;; A scan that finds next to nothing would pass for the wrong reason.
        (expect (length faces) :to-be-greater-than 500)
        (expect (seq-remove
                 (lambda (face)
                   (seq-some (lambda (regexp)
                               (string-match-p regexp (symbol-name face)))
                             solarized-test--unthemed-built-in-faces))
                 (solarized-face-audit-unthemed 'solarized-dark faces))
                :to-equal nil)))))

(provide 'solarized-test)

;;; solarized-test.el ends here
