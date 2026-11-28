;;; solarized-faces.el --- the faces definitions for solarized theme  -*- lexical-binding: t -*-

;; Copyright (C) 2011-2025 Bozhidar Batsov

;; Author: Bozhidar Batsov <bozhidar@batsov.dev>
;; Author: Thomas Frössman <thomasf@jossystem.se>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; the faces definitions for solarized theme

;;; Code:

(defvar solarized-definition
;;; Color palette
  '(
;;; Theme Faces
    (custom-theme-set-faces
     theme-name
;;;; Built-in
;;;;; basic faces
     '(button ((t (:underline t))))
     `(child-frame-border ((,class (:background ,s-line))))
     `(cursor ((,class (:foreground ,base03 :background ,base0
                                    :inverse-video t))))
     `(default ((,class (:foreground ,base0 :background ,base03))))
     `(error ((,class (:foreground ,orange))))
     `(escape-glyph ((,class (:foreground ,violet))))
     `(fringe ((,class (:foreground ,s-fringe-fg :background ,s-fringe-bg))))
     `(header-line
       ((,class (:inverse-video unspecified
                                :overline nil
                                :underline ,s-header-line-underline
                                :foreground ,s-header-line-fg
                                :background ,s-header-line-bg
                                :box (:line-width 2 :color ,s-header-line-bg
                                                  :style nil)))))
     `(highlight ((,class (:background ,base02))))
     `(lazy-highlight ((,class (:foreground ,base03 :background ,yellow
                                            :weight normal))))
     `(link ((,class (:foreground ,yellow :underline t :weight bold))))
     `(link-visited ((,class (:foreground ,yellow :underline t :weight normal))))
     `(match ((,class (:background ,base02 :foreground ,base1 :weight bold))))
     `(menu ((,class (:foreground ,base0 :background ,base03))))
     `(help-key-binding ((,class (:box (:line-width (1 . -1) :color ,s-line :style nil) :background ,base02))))
     `(minibuffer-prompt ((,class (:foreground ,base0))))
     `(minibuffer-nonselected ((,class (:background ,yellow-2bg :foreground ,yellow-2fg :weight bold))))
     `(mode-line
       ((,class (:inverse-video unspecified
                                :overline ,s-mode-line-bg
                                :underline ,s-mode-line-underline
                                :foreground ,s-mode-line-fg
                                :background ,s-mode-line-bg
                                :box (:line-width 1 :color ,s-mode-line-bg
                                                  :style nil)))))
     `(mode-line-buffer-id ((,class (:foreground ,s-mode-line-buffer-id-fg :weight bold))))
     `(mode-line-highlight ((,class (:box (:line-width (-1 . -1) :color ,base01)))))
     `(mode-line-inactive
       ((,class (:inverse-video unspecified
                                :overline ,s-mode-line-inactive-bc
                                :underline ,s-mode-line-underline
                                :foreground ,s-mode-line-inactive-fg
                                :background ,s-mode-line-inactive-bg
                                :box (:line-width 1 :color ,s-mode-line-inactive-bg
                                                  :style nil)))))
     `(region
       ((,class (:extend t
                 :foreground ,base03
                 :background ,base1))))
     `(secondary-selection
       ((,class (:extend t
                         :background ,base02))))
     `(separator-line ((,class (:background ,s-line :height 0.1))))
     `(shadow ((,class (:foreground ,base01))))
     `(success ((,class (:foreground ,green ))))
     `(trailing-whitespace ((,class (:background ,red))))
     `(vertical-border ((,class (:foreground ,s-line))))
     `(warning ((,class (:foreground ,yellow ))))
     `(next-error ((,class (:foreground ,magenta-2fg :background ,magenta-2bg :weight normal))))
     `(confusingly-reordered ((,class (:underline (:style wave :color ,red)))))
     `(homoglyph ((,class (:foreground ,cyan))))
     `(icon-button ((,class (:inherit icon :background ,base02 :foreground ,base1 :box (:line-width (3 . -1) :color ,s-line :style flat-button)))))
     `(nobreak-hyphen ((,class (:foreground ,cyan))))
     `(tool-bar ((,class (:background ,base02 :foreground ,base0))))
     `(tty-menu-disabled-face ((,class (:background ,base02 :foreground ,base01))))
     `(tty-menu-enabled-face ((,class (:background ,base02 :foreground ,base1 :weight bold))))
     `(tty-menu-selected-face ((,class (:background ,base1 :foreground ,base03 :weight bold))))
     `(nobreak-space ((,class (:foreground ,violet :underline t))))
     `(textsec-suspicious ((,class (:foreground ,red :background ,red-1bg))))
     `(emoji-with-derivations ((,class (:background ,base02))))
     `(scroll-bar ((,class (:foreground ,base01 :background ,base02))))



;;;;; ansi-color
     `(ansi-color-black ((,class (:foreground ,base1 :background ,base1))))
     `(ansi-color-red ((,class (:foreground ,red :background ,red))))
     `(ansi-color-green ((,class (:foreground ,green :background ,green))))
     `(ansi-color-yellow ((,class (:foreground ,yellow :background ,yellow))))
     `(ansi-color-blue ((,class (:foreground ,blue :background ,blue))))
     `(ansi-color-magenta ((,class (:foreground ,magenta :background ,magenta))))
     `(ansi-color-cyan ((,class (:foreground ,cyan :background ,cyan))))
     `(ansi-color-bright-black ((,class (:foreground ,base01 :background ,base01))))
     `(ansi-color-bright-red ((,class (:foreground ,red-l :background ,red-l))))
     `(ansi-color-bright-green ((,class (:foreground ,green-l :background ,green-l))))
     `(ansi-color-bright-yellow ((,class (:foreground ,yellow-l :background ,yellow-l))))
     `(ansi-color-bright-blue ((,class (:foreground ,blue-l :background ,blue-l))))
     `(ansi-color-bright-magenta ((,class (:foreground ,magenta-l :background ,magenta-l))))
     `(ansi-color-bright-cyan ((,class (:foreground ,cyan-l :background ,cyan-l))))
     `(ansi-color-white ((,class (:background ,base2 :foreground ,base2))))
     `(ansi-color-bright-white ((,class (:background ,base3 :foreground ,base3))))
;;;;; bookmark
     `(bookmark-face ((,class (:foreground ,yellow :weight bold))))
;;;;; calendar
     `(holiday ((,class (:background ,base02 :foreground ,yellow))))
     `(diary-button ((,class (:foreground ,blue :underline t))))
;;;;; compilation
     `(compilation-column-face ((,class (:foreground ,cyan :underline nil))))
     `(compilation-column-number ((,class (:inherit font-lock-doc-face :foreground ,cyan
                                                    :underline nil))))
     `(compilation-enter-directory-face ((,class (:foreground ,green :underline nil))))
     `(compilation-error ((,class (:inherit error :underline nil))))
     `(compilation-error-face ((,class (:foreground ,red : :underline nil))))
     `(compilation-face ((,class (:foreground ,base0 :underline nil))))
     `(compilation-info ((,class (:foreground ,base01 :underline nil :bold nil))))
     `(compilation-info-face ((,class (:foreground ,blue :underline nil))))
     `(compilation-leave-directory-face ((,class (:foreground ,green :underline nil))))
     `(compilation-line-face ((,class (:foreground ,green :underline nil))))
     `(compilation-line-number ((,class (:foreground ,green :underline nil))))
     `(compilation-warning ((,class (:inherit warning :underline nil))))
     `(compilation-warning-face ((,class (:foreground ,yellow :weight normal :underline nil))))

     `(compilation-mode-line-exit
       ((,class (:foreground unspecified :weight bold))))
     `(compilation-mode-line-fail
       ((,class (:inherit compilation-error :foreground ,red :weight bold))))
     `(compilation-mode-line-run ((,class (:foreground ,orange :weight bold))))
;;;;; completions
     `(completions-annotations ((t (:foreground ,base01))))
     `(completions-common-part ((t (:foreground ,blue))))
;;;;; cua
     `(cua-global-mark ((,class (:background ,yellow :foreground ,base03))))
     `(cua-rectangle ((,class (:inherit region
                                        :background ,magenta :foreground ,base03))))
     `(cua-rectangle-noselect ((,class (:inherit region :background ,base02
                                                 :foreground ,base01))))
;;;;; debbugs
     `(debbugs-gnu-archived ((,class (:inverse-video t))))
     `(debbugs-gnu-done ((,class (:foreground ,base01))))
     `(debbugs-gnu-handled ((,class (:foreground ,green))))
     `(debbugs-gnu-new ((,class (:foreground ,blue))))
     `(debbugs-gnu-pending ((,class (:foreground ,cyan))))
     `(debbugs-gnu-stale ((,class (:foreground ,yellow)))) ;@deprecated0.20
     `(debbugs-gnu-stale-1 ((,class (:foreground ,yellow))))
     `(debbugs-gnu-stale-2 ((,class (:foreground ,yellow-1fg))))
     `(debbugs-gnu-stale-3 ((,class (:foreground ,yellow-2fg))))
     `(debbugs-gnu-stale-4 ((,class (:foreground ,orange-1fg))))
     `(debbugs-gnu-stale-5 ((,class (:foreground ,orange-2fg))))
     `(debbugs-gnu-tagged ((,class (:foreground ,base1 :weight bold))))

;;;;; diary
     `(diary ((,class (:foreground ,yellow))))
;;;;; dired
     `(dired-directory ((,class (:foreground ,blue :weight normal))))
     `(dired-flagged ((,class (:foreground ,red))))
     `(dired-header ((,class (:foreground ,base03 :background ,blue))))
     `(dired-ignored ((,class (:inherit shadow))))
     `(dired-mark ((,class (:foreground ,yellow :weight bold))))
     `(dired-marked ((,class (:foreground ,magenta :weight bold))))
     `(dired-perm-write ((,class (:foreground ,base0 :underline t))))
     `(dired-symlink ((,class (:foreground ,cyan :weight normal :slant italic))))
     `(dired-warning ((,class (:foreground ,orange :underline t))))
     `(dired-broken-symlink ((,class (:foreground ,red :weight bold :underline t))))
;;;;; dired-async
     `(dired-async-message ((,light-class (:background ,yellow-l ))
                            (,dark-class (:background ,yellow ))))
     `(dired-async-mode-message ((,light-class (:background ,red-l))
                                 (,dark-class (:background ,red))))
;;;;; dired-efap
     `(dired-efap-face ((,class (:box nil
                                      :background ,base02
                                      :foreground ,base1
                                      :underline ,s-line
                                      :weight bold))))
;;;;; diredfl
     `(diredfl-autofile-name ((,class (:background ,base02))))
     `(diredfl-compressed-file-name ((,class (:foreground ,violet))))
     `(diredfl-compressed-file-suffix ((,class (:foreground ,violet))))
     `(diredfl-date-time ((,class (:foreground ,base01))))
     `(diredfl-deletion ((,class (:foreground ,red :weight bold))))
     `(diredfl-deletion-file-name ((,class (:foreground ,red))))
     `(diredfl-dir-heading ((,class (:foreground ,base03 :background ,blue :weight bold))))
     `(diredfl-dir-name ((,class (:foreground ,blue))))
     `(diredfl-dir-priv ((,class (:foreground ,blue))))
     `(diredfl-exec-priv ((,class (:foreground ,green))))
     `(diredfl-executable-tag ((,class (:foreground ,green))))
     `(diredfl-file-name ((,class (:foreground ,base0))))
     `(diredfl-file-suffix ((,class (:foreground ,base01))))
     `(diredfl-flag-mark ((,class (:foreground ,yellow :weight bold))))
     `(diredfl-flag-mark-line ((,class (:background ,base02))))
     `(diredfl-ignored-file-name ((,class (:foreground ,base01))))
     `(diredfl-link-priv ((,class (:foreground ,cyan))))
     `(diredfl-no-priv ((,class (:foreground ,base01))))
     `(diredfl-number ((,class (:foreground ,cyan))))
     `(diredfl-other-priv ((,class (:foreground ,violet))))
     `(diredfl-rare-priv ((,class (:foreground ,orange))))
     `(diredfl-read-priv ((,class (:foreground ,green))))
     `(diredfl-symlink ((,class (:foreground ,cyan :slant italic))))
     `(diredfl-tagged-autofile-name ((,class (:background ,base02))))
     `(diredfl-write-priv ((,class (:foreground ,yellow))))
;;;;; display-fill-column-indicator
     `(fill-column-indicator ((,class :foreground ,base02 :weight semilight)))
;;;;; dropdown
     `(dropdown-list-face ((,class (:background ,base02 :foreground ,cyan))))
     `(dropdown-list-selection-face ((,class (:background ,cyan-lc :foreground ,cyan-hc))))
;;;;; ecb
     `(ecb-default-highlight-face ((,class (:background ,blue :foreground ,base03))))
     `(ecb-history-bucket-node-dir-soure-path-face
       ((,class (:inherit ecb-history-bucket-node-face :foreground ,yellow))))
     `(ecb-source-in-directories-buffer-face ((,class (:inherit ecb-directories-general-face
                                                                :foreground ,base0))))
     `(ecb-history-dead-buffer-face ((,class (:inherit ecb-history-general-face
                                                       :foreground ,base01))))
     `(ecb-directory-not-accessible-face ((,class (:inherit ecb-directories-general-face
                                                            :foreground ,base01))))
     `(ecb-bucket-node-face ((,class (:inherit ecb-default-general-face :weight normal
                                               :foreground ,blue))))
     `(ecb-tag-header-face ((,class (:background ,base02))))
     `(ecb-analyse-bucket-element-face ((,class (:inherit ecb-analyse-general-face
                                                          :foreground ,green))))
     `(ecb-directories-general-face ((,class (:inherit ecb-default-general-face :height 1.0))))
     `(ecb-method-non-semantic-face ((,class (:inherit ecb-methods-general-face
                                                       :foreground ,cyan))))
     `(ecb-mode-line-prefix-face ((,class (:foreground ,green))))
     `(ecb-tree-guide-line-face ((,class (:inherit ecb-default-general-face
                                                   :foreground ,base02 :height 1.0))))
;;;;; edmacro
     `(edmacro-label ((,class (:inherit bold :foreground ,blue))))
;;;;; ee
     `(ee-bookmarked ((,class (:foreground ,base1))))
     `(ee-category ((,class (:foreground ,blue))))
     `(ee-link ((,class (:inherit link))))
     `(ee-link-visited ((,class (:inherit link-visited))))
     `(ee-marked ((,class (:foreground ,magenta :weight bold))))
     `(ee-omitted ((,class (:foreground ,base01))))
     `(ee-shadow ((,class (:inherit shadow))))
;;;;; elisp-mode
     `(elisp-condition ((,class (:foreground ,red))))
     `(elisp-major-mode-name ((,class (:foreground ,green))))
     `(elisp-rx ((,class (:foreground ,blue))))
     `(elisp-shorthand-font-lock-face ((,class (:inherit font-lock-keyword-face :foreground ,cyan))))
     `(elisp-symbol-at-mouse ((,class (:background ,base02))))
     `(elisp-symbol-role ((,class (:inherit font-lock-function-call-face :foreground ,blue))))
     `(elisp-symbol-role-definition ((,class (:inherit font-lock-function-name-face :foreground ,blue))))
     `(elisp-unknown-call ((,class (:inherit font-lock-function-call-face :foreground ,cyan))))
     `(elisp-non-local-exit ((,class (:inherit elisp-function :underline (:color ,red)))))
;;;;; enh-ruby-mode
     `(enh-ruby-string-delimiter-face ((,class (:foreground ,yellow))))
     `(enh-ruby-heredoc-delimiter-face ((,class (:inherit enh-ruby-string-delimiter-face))))
     `(enh-ruby-regexp-delimiter-face ((,class (:inherit enh-ruby-string-delimiter-face))))
     `(enh-ruby-op-face ((,class (:foreground ,base0))))
     `(erm-syn-errline ((,class (:inherit flymake-errline))))
     `(erm-syn-warnline ((,class (:inherit flymake-warnline))))
;;;;; grep
     `(grep-context-face ((,class (:foreground ,base0))))
     `(grep-error-face ((,class (:foreground ,red :weight bold :underline t))))
     `(grep-hit-face ((,class (:foreground ,blue))))
     `(grep-match-face ((,class (:foreground ,orange :weight bold))))
;;;;; ibuffer
     `(ibuffer-locked-buffer ((,class (:foreground ,base01))))
;;;;; isearch
     `(isearch ((,class (:foreground ,base03 :background ,magenta :weight normal))))
     `(isearch-fail ((,class (:foreground ,red :background ,base03 :bold t))))
     `(isearch-group-1 ((,class (:background ,cyan-1bg :foreground ,cyan-1fg))))
     `(isearch-group-2 ((,class (:background ,blue-1bg :foreground ,blue-1fg))))
;;;;; man
     `(Man-overstrike ((,class (:foreground ,blue :weight bold))))
     `(Man-reverse ((,class (:foreground ,orange))))
     `(Man-underline ((,class (:foreground ,green :underline t))))

;;;;; pulse
     `(pulse-highlight-start-face ((,light-class
                                    (:background ,(solarized-color-blend yellow base03 0.4)))
                                   (,dark-class (:background ,(solarized-color-blend cyan base03 0.4)))))
     `(pulse-highlight-face ((,class (:background ,base02 :extend t))))
;;;;; wid-edit
     `(widget-field ((,class (:background ,base02))))
     `(widget-button-pressed ((,class (:foreground ,red))))
     `(widget-documentation ((,class (:foreground ,base01 :slant italic))))
     `(widget-single-line-field ((,class (:background ,base02))))
;;;;; font lock
     `(font-lock-builtin-face ((,class (:foreground ,base0 :weight ,s-maybe-bold
                                                    :slant ,s-maybe-italic))))
     `(font-lock-comment-delimiter-face
       ((,class (:foreground ,base01 :slant ,s-maybe-italic))))
     `(font-lock-comment-face ((,class (:foreground ,base01))))
     `(font-lock-constant-face ((,class (:foreground ,blue :weight bold))))
     `(font-lock-number-face ((,class (:foreground ,(if solarized-highlight-numbers violet 'unspecified)))))
     `(font-lock-doc-face ((,class (:foreground ,(if solarized-distinct-doc-face violet cyan)
                                                :slant ,s-maybe-italic))))
     `(font-lock-function-name-face ((,class (:foreground ,blue))))
     `(font-lock-keyword-face ((,class (:foreground ,green :weight ,s-maybe-bold))))
     `(font-lock-negation-char-face ((,class (:foreground ,yellow :weight bold))))
     `(font-lock-preprocessor-face ((,class (:foreground ,blue))))
     `(font-lock-regexp-grouping-construct ((,class (:foreground ,yellow :weight bold))))
     `(font-lock-regexp-grouping-backslash ((,class (:foreground ,green :weight bold))))
     `(font-lock-string-face ((,class (:foreground ,cyan))))
     `(font-lock-type-face ((,class (:foreground ,yellow))))
     `(font-lock-variable-name-face ((,class (:foreground ,blue))))
     `(font-lock-warning-face ((,class (:inherit error :weight bold))))
     `(c-annotation-face ((,class (:inherit font-lock-constant-face))))
;;;;; icomplete
     `(icomplete-vertical-selected-prefix-indicator-face ((,class (:foreground ,blue :weight bold))))
     `(icomplete-vertical-unselected-prefix-indicator-face ((,class (:foreground ,base01))))
;;;;; eww
     `(eww-form-file ((,class (:foreground ,base0 :background ,base02
                               :box (:line-width -1 :color ,base01)))))
     `(eww-form-checkbox ((,class (:foreground ,blue :weight bold))))
     `(eww-form-select ((,class (:foreground ,base0 :background ,base02
                                             :box (:line-width -1 :color ,s-line)))))
     `(eww-form-submit ((,class (:foreground ,base0 :background ,base02
                                             :box (:line-width -1 :color ,base01)))))
     `(eww-form-text ((,class (:foreground ,base0 :background ,base02
                                           :box (:line-width -1 :color ,s-line)))))
     `(eww-form-textarea ((,class (:foreground ,base0 :background ,base02))))
     `(eww-invalid-certificate ((,class (:foreground ,red :weight bold))))
     `(eww-valid-certificate ((,class (:foreground ,green :weight bold))))
;;;;; proced
     `(proced-cpu ((,class (:foreground ,magenta :weight bold))))
     `(proced-emacs-pid ((,class (:foreground ,magenta))))
     `(proced-executable ((,class (:foreground ,blue))))
     `(proced-interruptible-sleep-status-code ((,class (:foreground ,base01))))
     `(proced-mem ((,class (:foreground ,magenta))))
     `(proced-memory-high-usage ((,class (:foreground ,red))))
     `(proced-memory-low-usage ((,class (:foreground ,green))))
     `(proced-memory-medium-usage ((,class (:foreground ,yellow))))
     `(proced-pgrp ((,class (:foreground ,cyan))))
     `(proced-pid ((,class (:foreground ,cyan))))
     `(proced-ppid ((,class (:foreground ,cyan))))
     `(proced-run-status-code ((,class (:foreground ,green))))
     `(proced-sess ((,class (:foreground ,cyan))))
     `(proced-session-leader-pid ((,class (:foreground ,cyan :underline t))))
     `(proced-time-colon ((,class (:foreground ,base01))))
     `(proced-uninterruptible-sleep-status-code ((,class (:foreground ,red))))
;;;;; edebug
     `(edebug-disabled-breakpoint ((,class (:background ,green-1bg :extend t))))
;;;;; ert / testcover
     `(ert-test-result-expected ((,class (:foreground ,base03 :background ,green))))
     `(ert-test-result-unexpected ((,class (:foreground ,base03 :background ,red))))
     `(testcover-1value ((,class (:background ,blue-1bg))))
     `(testcover-nohits ((,class (:background ,red-1bg))))
;;;;; gdb
     `(breakpoint-disabled ((,class (:foreground ,base01))))
     `(breakpoint-enabled ((,class (:foreground ,red :weight bold))))
;;;;; hexl
     `(hexl-ascii-region ((,class (:foreground ,base0 :background ,base02))))
;;;;; image-dired
     `(image-dired-thumb-flagged ((,class (:foreground ,base03 :background ,red))))
     `(image-dired-thumb-header-file-size ((,class (:foreground ,cyan))))
     `(image-dired-thumb-mark ((,class (:foreground ,orange))))
;;;;; make-mode
     `(makefile-makepp-perl ((,class (:background ,base02))))
     `(makefile-space ((,class (:background ,red))))
;;;;; markdown-ts-mode
     `(markdown-ts-code-block-markup-hidden ((,class (:background ,base02 :extend t))))
     `(markdown-ts-hard-line-break-space ((,class (:background ,base02))))
;;;;; nxml-mode
     `(nxml-glyph ((,class (:foreground ,base0 :background ,base02))))
;;;;; package
     `(package-mark-delete-line ((,class (:background ,red-1bg :extend t))))
     `(package-mark-install-line ((,class (:background ,green-1bg :extend t))))
;;;;; rcirc
     `(rcirc-bright-nick ((,class (:foreground ,cyan))))
     `(rcirc-my-nick ((,class (:foreground ,blue))))
     `(rcirc-nick-in-message ((,class (:foreground ,yellow))))
     `(rcirc-other-nick ((,class (:foreground ,cyan))))
     `(rcirc-prompt ((,class (:foreground ,cyan))))
     `(rcirc-server ((,class (:foreground ,base01))))
     `(rcirc-server-prefix ((,class (:foreground ,base01))))
;;;;; todo-mode
     `(todo-archived-only ((,class (:foreground ,base01))))
     `(todo-button ((,class (:background ,base02))))
     `(todo-category-string ((,class (:foreground ,blue))))
     `(todo-comment ((,class (:foreground ,base01))))
     `(todo-diary-expired ((,class (:foreground ,base00))))
     `(todo-done ((,class (:foreground ,base01))))
     `(todo-done-sep ((,class (:foreground ,base01))))
     `(todo-mark ((,class (:foreground ,orange :weight bold))))
     `(todo-nondiary ((,class (:foreground ,green))))
     `(todo-prefix-string ((,class (:foreground ,cyan))))
     `(todo-search ((,class (:foreground ,base0 :background ,base02))))
     `(todo-sorted-column ((,class (:foreground ,base0 :background ,base02))))
     `(todo-top-priority ((,class (:foreground ,orange))))
;;;;; log-view
     `(log-view-file ((,class (:foreground ,blue :weight bold :extend t))))
     `(log-view-message ((,class (:foreground ,magenta :weight bold :extend t))))
;;;;; re-builder
     `(reb-match-0 ((,class (:foreground ,base03 :background ,blue))))
     `(reb-match-1 ((,class (:foreground ,base03 :background ,cyan))))
     `(reb-match-2 ((,class (:foreground ,base03 :background ,magenta))))
     `(reb-match-3 ((,class (:foreground ,base03 :background ,orange))))
;;;;; shr
     `(shr-mark ((,class (:foreground ,base03 :background ,yellow))))
     `(shr-selected-link ((,class (:foreground ,orange :underline t))))
;;;;; sieve
     `(sieve-action-commands ((,class (:foreground ,blue))))
     `(sieve-control-commands ((,class (:foreground ,magenta))))
     `(sieve-tagged-arguments ((,class (:foreground ,orange))))
     `(sieve-test-commands ((,class (:foreground ,cyan))))
;;;; Third-party
;;;;; ace-jump-mode
     `(ace-jump-face-background
       ((,class (:foreground ,base01 :background ,base03
                             :inverse-video nil))))
     `(ace-jump-face-foreground
       ((,class (:foreground ,red :background ,base03 :inverse-video nil :weight bold))))
;;;;; all-the-icons, all-the-icons-dired, spaceline-all-the-icons
     `(spaceline-all-the-icons-info-face ((,class (:foreground ,blue))))
     `(spaceline-all-the-icons-sunrise-face ((,class (:foreground ,yellow))))
     `(spaceline-all-the-icons-sunset-face ((,class (:foreground ,orange))))
     `(all-the-icons-red ((,class (:foreground ,red))))
     `(all-the-icons-lred ((,class (:foreground ,red-lc))))
     `(all-the-icons-dred ((,class (:foreground ,red-hc))))
     `(all-the-icons-red-alt ((,class (:foreground ,red))))
     `(all-the-icons-green ((,class (:foreground ,green))))
     `(all-the-icons-lgreen ((,class (:foreground ,green-lc))))
     `(all-the-icons-dgreen ((,class (:foreground ,green-hc))))
     `(all-the-icons-yellow ((,class (:foreground ,yellow))))
     `(all-the-icons-lyellow ((,class (:foreground ,yellow-lc))))
     `(all-the-icons-dyellow ((,class (:foreground ,yellow-hc))))
     `(all-the-icons-blue ((,class (:foreground ,blue))))
     `(all-the-icons-blue-alt ((,class (:foreground ,blue))))
     `(all-the-icons-lblue ((,class (:foreground ,blue-lc))))
     `(all-the-icons-dblue ((,class (:foreground ,blue-hc))))
     `(all-the-icons-maroon ((,class (:foreground ,magenta-d))))
     `(all-the-icons-lmaroon ((,class (:foreground ,magenta-d))))
     `(all-the-icons-dmaroon ((,class (:foreground ,magenta-d))))
     `(all-the-icons-purple ((,class (:foreground ,violet))))
     `(all-the-icons-lpurple ((,class (:foreground ,violet-lc))))
     `(all-the-icons-dpurple ((,class (:foreground ,violet-hc))))
     `(all-the-icons-orange ((,class (:foreground ,orange))))
     `(all-the-icons-lorange ((,class (:foreground ,orange-lc))))
     `(all-the-icons-dorange ((,class (:foreground ,orange-hc))))
     `(all-the-icons-cyan ((,class (:foreground ,cyan))))
     `(all-the-icons-cyan-alt ((,class (:foreground ,cyan))))
     `(all-the-icons-lcyan ((,class (:foreground ,cyan-lc))))
     `(all-the-icons-dcyan ((,class (:foreground ,cyan-hc))))
     `(all-the-icons-pink ((,class (:foreground ,magenta))))
     `(all-the-icons-lpink ((,class (:foreground ,magenta-lc))))
     `(all-the-icons-dpink ((,class (:foreground ,magenta-hc))))
     `(all-the-icons-silver ((,class (:foreground ,base0))))
     `(all-the-icons-lsilver ((,class (:foreground ,base01))))
     `(all-the-icons-dsilver ((,class (:foreground ,base1))))
;;;;; android-mode
     `(android-mode-debug-face ((,class (:foreground ,green))))
     `(android-mode-error-face ((,class (:foreground ,orange :weight bold))))
     `(android-mode-info-face ((,class (:foreground ,base0))))
     `(android-mode-verbose-face ((,class (:foreground ,base01))))
     `(android-mode-warning-face ((,class (:foreground ,yellow))))
;;;;; anzu-mode
     `(anzu-mode-line ((,class (:foreground ,yellow :weight bold))))
     `(anzu-mode-line-no-match ((,class (:foreground ,red :weight bold))))
     `(anzu-match-1 ((,class (:foreground ,base03 :background ,green))))
     `(anzu-match-2 ((,class (:foreground ,base03 :background ,orange))))
     `(anzu-match-3 ((,class (:foreground ,base03 :background ,blue))))
     `(anzu-replace-highlight ((,class (:foreground ,base03 :background ,red))))
     `(anzu-replace-to ((,class (:foreground ,base03 :background ,green :weight bold))))
;;;;; asciidoc-mode
     `(asciidoc-document-title-face ((,class (:foreground ,blue :weight bold
                                                     ,@(when solarized-scale-markdown-headlines
                                                         (list :height solarized-height-plus-4))))))
     `(asciidoc-title-1-face ((,class (:foreground ,blue :weight bold
                                               ,@(when solarized-scale-markdown-headlines
                                                   (list :height solarized-height-plus-3))))))
     `(asciidoc-title-2-face ((,class (:foreground ,blue :weight bold
                                               ,@(when solarized-scale-markdown-headlines
                                                   (list :height solarized-height-plus-2))))))
     `(asciidoc-title-3-face ((,class (:foreground ,blue :weight bold
                                               ,@(when solarized-scale-markdown-headlines
                                                   (list :height solarized-height-plus-1))))))
     `(asciidoc-title-4-face ((,class (:foreground ,blue :weight bold))))
     `(asciidoc-title-5-face ((,class (:foreground ,blue :weight bold))))
     `(asciidoc-markup-face ((,class (:foreground ,base01))))
     `(asciidoc-code-face ((,class (:inherit fixed-pitch :foreground ,base01))))
     `(asciidoc-link-face ((,class (:foreground ,yellow))))
     `(asciidoc-link-mouse-face ((,class (:background ,base02))))
     `(asciidoc-url-face ((,class (:foreground ,base01))))
     `(asciidoc-cross-reference-face ((,class (:foreground ,yellow :underline t))))
     `(asciidoc-anchor-face ((,class (:foreground ,cyan))))
     `(asciidoc-superscript-face ((,class (:height 0.8))))
     `(asciidoc-subscript-face ((,class (:height 0.8))))
     `(asciidoc-metadata-key-face ((,class (:inherit font-lock-comment-face))))
     `(asciidoc-metadata-value-face ((,class (:inherit default))))
     `(asciidoc-footnote-marker-face ((,class (:foreground ,base01))))
     `(asciidoc-footnote-text-face ((,class (:inherit default))))
     `(asciidoc-highlight-face ((,class (:foreground ,base03 :background ,yellow))))
     `(asciidoc-strike-through-face ((,class (:strike-through t))))
     `(asciidoc-underline-face ((,class (:underline t))))
     `(asciidoc-overline-face ((,class (:overline t))))
     `(asciidoc-admonition-note-label-face ((,class (:foreground ,blue :weight bold))))
     `(asciidoc-admonition-note-face ((,class (:background ,s-diff-C-bg :extend t))))
     `(asciidoc-admonition-tip-label-face ((,class (:foreground ,green :weight bold))))
     `(asciidoc-admonition-tip-face ((,class (:background ,s-diff-B-bg :extend t))))
     `(asciidoc-admonition-important-label-face ((,class (:foreground ,violet :weight bold))))
     `(asciidoc-admonition-important-face ((,class (:background ,base02 :extend t))))
     `(asciidoc-admonition-caution-label-face ((,class (:foreground ,yellow :weight bold))))
     `(asciidoc-admonition-caution-face ((,class (:background ,base02 :extend t))))
     `(asciidoc-admonition-warning-label-face ((,class (:foreground ,red :weight bold))))
     `(asciidoc-admonition-warning-face ((,class (:background ,s-diff-A-bg :extend t))))
;;;;; auctex
     `(font-latex-bold-face ((,class (:inherit bold :foreground ,base1))))
     `(font-latex-doctex-documentation-face ((,class (:background unspecified))))
     `(font-latex-doctex-preprocessor-face ((,class
                                             (:inherit (font-latex-doctex-documentation-face
                                                        font-lock-builtin-face
                                                        font-lock-preprocessor-face)))))
     `(font-latex-italic-face ((,class (:inherit italic :foreground ,base1))))
     `(font-latex-math-face ((,class (:foreground ,violet))))
     `(font-latex-sectioning-0-face ((,class (:inherit font-latex-sectioning-1-face
                                                       :height ,solarized-height-plus-1))))
     `(font-latex-sectioning-1-face ((,class (:inherit font-latex-sectioning-2-face
                                                       :height ,solarized-height-plus-1))))
     `(font-latex-sectioning-2-face ((,class (:inherit font-latex-sectioning-3-face
                                                       :height ,solarized-height-plus-1))))
     `(font-latex-sectioning-3-face ((,class (:inherit font-latex-sectioning-4-face
                                                       :height ,solarized-height-plus-1))))
     `(font-latex-sectioning-4-face ((,class (:inherit font-latex-sectioning-5-face
                                                       :height ,solarized-height-plus-1))))
     `(font-latex-sectioning-5-face ((,class (:inherit ,s-variable-pitch :foreground ,yellow
                                                       :weight bold))))
     `(font-latex-sedate-face ((,class (:foreground ,base1))))
     `(font-latex-slide-title-face ((,class (:inherit (,s-variable-pitch font-lock-type-face)
                                                      :weight bold :height ,solarized-height-plus-3))))
     `(font-latex-string-face ((,class (:foreground ,cyan))))
     `(font-latex-subscript-face ((,class (:height ,solarized-height-minus-1))))
     `(font-latex-superscript-face ((,class (:height ,solarized-height-minus-1))))
     `(font-latex-verbatim-face ((,class (:inherit fixed-pitch :foreground ,base0
                                                   :slant italic))))
     `(font-latex-warning-face ((,class (:inherit bold :foreground ,orange))))
;;;;; auto-complete
     `(ac-candidate-face ((,class (:background ,base02 :foreground ,cyan))))
     `(ac-selection-face ((,class (:background ,cyan-lc :foreground ,cyan-hc))))
     `(ac-candidate-mouse-face ((,class (:background ,cyan-hc :foreground ,cyan-lc))))
     `(ac-completion-face ((,class (:foreground ,base1 :underline t))))
     `(ac-gtags-candidate-face ((,class (:background ,base02 :foreground ,blue))))
     `(ac-gtags-selection-face ((,class (:background ,blue-lc :foreground ,blue-hc))))
     `(ac-yasnippet-candidate-face ((,class (:background ,base02 :foreground ,yellow))))
     `(ac-yasnippet-selection-face ((,class (:background ,yellow-lc :foreground ,yellow-hc))))
;;;;; auto-dim-other-buffers
     `(auto-dim-other-buffers-face ((,class (:background ,base02))))
;;;;; auto-highlight-symbol
     `(ahs-definition-face ((,class (:foreground ,magenta :background unspecified
                                                 :slant normal))))
     `(ahs-definition-face-unfocused ((,class (:foreground ,magenta :background unspecified
                                                           :slant normal))))
     `(ahs-edit-mode-face ((,class (:foreground ,base03 :background ,magenta))))
     `(ahs-face ((,class (:foreground ,magenta :background unspecified))))
     `(ahs-face-unfocused ((,class (:foreground ,magenta :background unspecified))))
     `(ahs-plugin-bod-face ((,class (:foreground ,magenta :background unspecified ))))
     `(ahs-plugin-default-face ((,class (:foreground ,magenta :background unspecified))))
     `(ahs-plugin-default-face-unfocused ((,class (:foreground ,magenta :background unspecified))))
     `(ahs-plugin-whole-buffer-face ((,class (:foreground ,magenta  :background unspecified))))
     `(ahs-warning-face ((,class (:foreground ,red :weight bold))))
;;;;; avy-mode
     `(avy-lead-face ((,class (:inherit isearch))))
     `(avy-lead-face-0 ((,class (:inherit isearch :background ,violet))))
     `(avy-lead-face-1 ((,class (:inherit isearch :background ,orange))))
     `(avy-lead-face-2 ((,class (:inherit isearch :background ,cyan))))
     `(avy-background-face ((,class (:background ,base02 :foreground ,base0 :extend t))))
     `(avy-goto-char-timer-face ((,class (:inherit isearch))))
;;;;; bm
     `(bm-face ((,class (:overline ,base0))))
     `(bm-fringe-face ((,class (:overline ,base0))))
     `(bm-fringe-persistent-face ((,class (:overline ,base0))))
     `(bm-persistent-face ((,class (:overline ,base0))))
;;;;; breadcrumb
     `(breadcrumb-face ((,class (:foreground ,base01))))
     `(breadcrumb-imenu-leaf-face ((,class (:foreground ,blue :weight bold))))
     `(breadcrumb-imenu-crumbs-face ((,class (:foreground ,base01))))
     `(breadcrumb-imenu-base-face ((,class (:foreground ,base01 :weight bold))))
     `(breadcrumb-project-leaf-face ((,class (:foreground ,base1 :weight bold))))
     `(breadcrumb-project-crumbs-face ((,class (:foreground ,base01))))
     `(breadcrumb-project-base-face ((,class (:foreground ,base01 :weight bold))))
;;;;; calfw
     `(cfw:face-day-title ((,class (:background ,base02))))
     `(cfw:face-annotation ((,class (:inherit cfw:face-day-title :foreground ,yellow))))
     `(cfw:face-default-content ((,class (:foreground ,green))))
     `(cfw:face-default-day ((,class (:inherit cfw:face-day-title :weight bold))))
     `(cfw:face-disable ((,class (:inherit cfw:face-day-title
                                           :foreground ,base01))))
     `(cfw:face-grid ((,class (:foreground ,base01))))
     `(cfw:face-header ((,class (:foreground ,blue-hc :background ,blue-lc :weight bold))))
     `(cfw:face-holiday ((,class (:background nil :foreground ,red :weight bold))))
     `(cfw:face-periods ((,class (:foreground ,magenta))))
     `(cfw:face-select ((,class (:background ,magenta-lc :foreground ,magenta-hc))))
     `(cfw:face-saturday ((,class (:foreground ,cyan-hc :background ,cyan-lc))))
     `(cfw:face-sunday ((,class (:foreground ,red-hc :background ,red-lc :weight bold))))
     `(cfw:face-title ((,class (:inherit ,s-variable-pitch :foreground ,yellow
                                         :weight bold :height ,solarized-height-plus-4))))
     `(cfw:face-today ((,class (:weight bold :background ,base02 :foreground nil))))
     `(cfw:face-today-title ((,class (:background ,yellow-lc
                                                  :foreground ,yellow-hc :weight bold))))
     `(cfw:face-toolbar ((,class (:background ,base02 :foreground ,base0))))
     `(cfw:face-toolbar-button-off ((,class (:background ,yellow-lc :foreground ,yellow-hc
                                                         :weight bold))))
     `(cfw:face-toolbar-button-on ((,class (:background ,yellow-hc :foreground ,yellow-lc
                                                        :weight bold))))
;;;;; cider
     `(cider-result-overlay-face ((t (:background unspecified))))
     `(cider-enlightened-face ((t (:box (:color ,magenta :line-width -1)))))
     `(cider-enlightened-local-face ((t (:weight bold :foreground ,green-l))))
     `(cider-deprecated-face ((t (:underline (:color ,yellow)))))
     `(cider-instrumented-face ((t (:box (:color ,red-l :line-width -1)))))
     `(cider-traced-face ((t (:box (:color ,cyan :line-width -1)))))
     `(cider-fringe-good-face ((t (:foreground ,green-l))))
     `(cider-fringe-bad-face ((t (:foreground ,red))))
     `(cider-fringe-stale-face ((t (:foreground ,yellow))))
     `(cider-reader-conditional-face ((t (:foreground ,base01))))
     `(cider-error-highlight-face ((t (:underline (:style wave :color ,red)))))
     `(cider-warning-highlight-face ((t (:underline (:style wave :color ,yellow)))))
     `(cider-debug-prompt-face ((t (:foreground ,magenta :weight bold))))
     `(cider-stacktrace-error-class-face ((t (:foreground ,red :weight bold))))
     `(cider-stacktrace-error-message-face ((t (:foreground ,base0 :slant italic))))
     `(cider-stacktrace-face ((t (:foreground ,base0))))
     `(cider-stacktrace-fn-face ((t (:foreground ,blue))))
     `(cider-stacktrace-ns-face ((t (:foreground ,base01))))
     `(cider-stacktrace-filter-active-face ((t (:foreground ,cyan :underline t))))
     `(cider-stacktrace-filter-inactive-face ((t (:foreground ,base01))))
     `(nrepl-message-1-face ((t (:foreground ,blue))))
     `(nrepl-message-2-face ((t (:foreground ,violet))))
     `(nrepl-message-3-face ((t (:foreground ,cyan))))
     `(nrepl-message-4-face ((t (:foreground ,orange))))
     `(nrepl-message-5-face ((t (:foreground ,green))))
     `(nrepl-message-6-face ((t (:foreground ,yellow))))
     `(nrepl-message-7-face ((t (:foreground ,red))))
     `(nrepl-message-8-face ((t (:foreground ,magenta))))
;;;;; cider-repl-mode
     `(cider-repl-err-output-face ((t (:inherit ,font-lock-warning-face :underline nil))))
     `(cider-repl-prompt-face ((t (:foreground ,blue :weight bold))))
     `(cider-repl-input-face ((t (:weight bold))))
     `(cider-repl-result-face ((t (:foreground ,green))))
     `(cider-repl-stdout-face ((t (:foreground ,base0))))
     `(cider-repl-stderr-face ((t (:foreground ,red))))
;;;;; cider-test-mode
     `(cider-test-failure-face ((t (:foreground ,orange :weight bold :underline t))))
     `(cider-test-error-face ((t (:foreground ,red :weight bold :underline t))))
     `(cider-test-success-face ((t (:foreground ,green :weight bold :underline t))))
;;;;; clojure-mode
     `(clojure-keyword-face ((,class (:foreground ,cyan))))
     `(clojure-character-face ((,class (:inherit font-lock-string-face))))
     `(clojure-discard-face ((,class (:inherit font-lock-comment-face))))
;;;;; coffee
     `(coffee-mode-class-name ((,class (:foreground ,yellow :weight bold))))
     `(coffee-mode-function-param ((,class (:foreground ,violet :slant italic))))
;;;;; column-enforce-mode
     `(column-enforce-face ((,class (:background unspecified :foreground ,magenta
                                                 :inverse-video unspecified))))
;;;;; col-highlight
     `(col-highlight ((,class (:background ,base02))))
;;;;; company-box
     `(company-box-scrollbar ((,class (:background ,base01))))
;;;;; company-mode
     `(company-echo ((,class nil)))
     `(company-echo-common ((,class (:background ,red))))
     `(company-preview ((,class (:background ,base02 :foreground ,base1))))
     `(company-preview-common ((,class (:foreground ,base1))))
     `(company-preview-search ((,class (:foreground ,magenta))))
     `(company-scrollbar-bg ((,class (:background ,base02 :foreground ,cyan))))
     `(company-scrollbar-fg ((,class (:foreground ,base03 :background ,base0))))
     `(company-template-field ((,class (:background ,yellow :foreground ,base02))))
     `(company-tooltip ((,class (:foreground ,base1 :background ,base02))))
     `(company-tooltip-annotation ((,class (:foreground ,cyan))))
     `(company-tooltip-annotation-selection ((,class (:foreground ,cyan))))
     `(company-tooltip-common ((,class (:foreground ,base0))))
     `(company-tooltip-common-selection ((,class (:weight bold))))
     `(company-tooltip-mouse ((,class (:background ,cyan-2bg :foreground ,cyan-2fg))))
     `(company-tooltip-search ((,class (:foreground ,magenta))))
     `(company-tooltip-search-selection ((,class (:foreground ,magenta :weight bold))))
     `(company-tooltip-selection ((,class (:weight bold))))
;;;;; completion-preview
     `(completion-preview ((,class (:foreground ,base01))))
     `(completion-preview-common ((,class (:foreground ,base00))))
     `(completion-preview-exact ((,class (:foreground ,base00 :underline t))))
;;;;; copilot
     `(copilot-overlay-face ((,class (:foreground ,base01 :slant italic))))
;;;;; corfu
     `(corfu-default ((,class (:foreground ,base1 :background ,base02))))
     `(corfu-current ((,class (:inherit corfu-default :weight bold :inverse-video t))))
     `(corfu-bar ((,class (:background ,base0))))
     `(corfu-border ((,class (:background ,base02))))
     `(corfu-annotations ((,class (:foreground ,base01))))
     `(corfu-deprecated ((,class (:foreground ,base01 :strike-through t))))
     `(corfu-echo ((,class (:foreground ,base01))))
     `(corfu-popupinfo ((,class (:foreground ,base0 :background ,base02))))
     `(corfu-quick1 ((,class (:foreground ,magenta :weight bold))))
     `(corfu-quick2 ((,class (:foreground ,cyan :weight bold))))
     `(corfu-indexed ((,class (:foreground ,base01 :height 0.75))))
;;;;; consult
     `(consult-preview-insertion ((,class (:background ,base02))))
     `(consult-preview-line ((,class (:background ,base02))))
     `(consult-preview-match ((,class (:inherit match))))
     `(consult-file ((,class (:foreground ,blue))))
     `(consult-bookmark ((,class (:foreground ,cyan))))
     `(consult-buffer ((,class (:foreground ,base0))))
     `(consult-line-number ((,class (:foreground ,base01))))
     `(consult-line-number-prefix ((,class (:foreground ,base01))))
     `(consult-line-number-wrapped ((,class (:foreground ,orange :weight bold))))
     `(consult-grep-context ((,class (:foreground ,base01))))
     `(consult-highlight-match ((,class (:foreground ,magenta :weight bold))))
     `(consult-highlight-mark ((,class (:foreground ,magenta :weight bold))))
     `(consult-async-running ((,class (:foreground ,yellow))))
     `(consult-async-finished ((,class (:foreground ,green))))
     `(consult-async-failed ((,class (:foreground ,red))))
     `(consult-async-split ((,class (:foreground ,magenta))))
     `(consult-key ((,class (:foreground ,green))))
     `(consult-narrow-indicator ((,class (:foreground ,cyan))))
;;;;; cperl-mode
     `(cperl-array-face ((,class (:background unspecified :foreground ,blue))))
     `(cperl-hash-face ((,class (:background unspecified :foreground ,blue))))
     `(cperl-nonoverridable-face ((,class (:foreground ,base0 :weight bold))))
;;;;; cscope
     `(cscope-file-face ((,class (:foreground ,green :weight bold))))
     `(cscope-function-face ((,class (:foreground ,blue))))
     `(cscope-line-number-face ((,class (:foreground ,yellow))))
     `(cscope-line-face ((,class (:foreground ,base0))))
     `(cscope-mouse-face ((,class (:background ,blue :foreground ,base0))))
;;;;; ctable
     `(ctbl:face-cell-select ((,class (:background ,base02 :foreground ,base1
                                                   :underline ,base1 :weight bold))))
     `(ctbl:face-continue-bar ((,class (:background ,base02 :foreground ,yellow))))
     `(ctbl:face-row-select ((,class (:background ,base02 :foreground ,base0
                                                  :underline t))))
;;;;; custom
     `(custom-face-tag ((,class (:inherit ,s-variable-pitch :height ,solarized-height-plus-3
                                          :foreground ,violet :weight normal))))
     `(custom-variable-tag ((,class (:inherit ,s-variable-pitch
                                              :foreground ,cyan :height ,solarized-height-plus-3))))
     `(custom-comment-tag ((,class (:foreground ,base01))))
     `(custom-group-tag ((,class (:inherit ,s-variable-pitch :foreground ,blue :height ,solarized-height-plus-3))))
     `(custom-group-tag-1 ((,class (:inherit ,s-variable-pitch :foreground ,red :height ,solarized-height-plus-3))))
     `(custom-state ((,class (:foreground ,green))))
     `(custom-button ((,class (:background ,base02 :foreground ,base1
                                           :box (:line-width 2 :style released-button)))))
     `(custom-button-mouse ((,class (:background ,base01 :foreground ,base02
                                                 :box (:line-width 2 :style released-button)))))
     `(custom-button-pressed ((,class (:background ,base01 :foreground ,base1
                                                   :box (:line-width 2 :style pressed-button)))))
     `(custom-button-unraised ((,class (:inherit underline))))
     `(custom-button-pressed-unraised ((,class (:inherit custom-button-unraised :foreground ,magenta))))
     `(custom-changed ((,class (:background ,blue-1bg :foreground ,blue-1fg))))
     `(custom-comment ((,class (:background ,base02 :foreground ,base01))))
     `(custom-invalid ((,class (:background ,red-1bg :foreground ,red-1fg :weight bold))))
     `(custom-modified ((,class (:background ,blue-1bg :foreground ,blue-1fg))))
     `(custom-rogue ((,class (:background ,magenta-1bg :foreground ,magenta-1fg))))
     `(custom-set ((,class (:background ,base02 :foreground ,blue))))
     `(custom-themed ((,class (:background ,blue-1bg :foreground ,blue-1fg))))
     `(custom-variable-obsolete ((,class (:foreground ,base01 :strike-through t))))
;;;;; deadgrep
     `(deadgrep-filename-face ((,class (:foreground ,base01 :underline t))))
     `(deadgrep-match-face ((,class (:background ,base02 :foreground ,base1))))
     `(deadgrep-meta-face ((,class (:inherit font-lock-comment-face))))
     `(deadgrep-regexp-metachar-face ((,class (:inherit font-lock-constant-face))))
     `(deadgrep-search-term-face ((,class (:inherit font-lock-variable-name-face))))
;;;;; dictionary
     `(dictionary-word-entry-face ((,class (:foreground ,blue :weight bold))))
     `(dictionary-word-definition-face ((,class (:inherit default))))
     `(dictionary-reference-face ((,class (:inherit link))))
     `(dictionary-button-face ((,class (:inherit link))))
;;;;; diff
     `(diff-added ((,class (:background ,s-diff-B-bg :foreground ,s-diff-B-fg))))
     `(diff-changed ((t nil)))
     `(diff-changed-unspecified ((,class (:background ,s-diff-C-bg :foreground ,s-diff-C-fg :extend t))))
     `(diff-error ((,class (:background ,red-2bg :foreground ,red-2fg :weight bold))))
     `(diff-removed ((,class (:background ,s-diff-A-bg :foreground ,s-diff-A-fg))))
     `(diff-refine-added ((,class (:background ,s-diff-fine-B-bg :foreground ,s-diff-fine-B-fg))))
     `(diff-refine-changed ((,class (:background ,s-diff-fine-C-bg :foreground ,s-diff-fine-C-fg))))
     `(diff-refine-removed ((,class (:background ,s-diff-fine-A-bg :foreground ,s-diff-fine-A-fg))))
     `(diff-header ((t (:background ,s-diff-heading-bg))))
     `(diff-file-header
       ((,class (:background ,base03 :foreground ,base0 :weight bold))))
     `(diff-context ((,class :foreground ,s-diff-context-fg)))
     `(diff-indicator-added ((t (:foreground ,s-diffstat-added-fg))))
     `(diff-indicator-changed ((t (:foreground ,s-diffstat-changed-fg))))
     `(diff-indicator-removed ((t (:foreground ,s-diffstat-removed-fg))))
;;;;; diff-hl
     `(diff-hl-change ((,class (:background ,s-diff-C-bg :foreground ,s-diff-C-fg))))
     `(diff-hl-delete ((,class (:background ,s-diff-A-bg :foreground ,s-diff-A-fg))))
     `(diff-hl-insert ((,class (:background ,s-diff-B-bg :foreground ,s-diff-B-fg))))
     `(diff-hl-reverted-hunk-highlight ((,class (:background ,s-diff-Ancestor-bg :foreground ,s-diff-Ancestor-fg))))
;;;;; ediff
     `(ediff-even-diff-A ((t (:background ,base02))))
     `(ediff-even-diff-Ancestor ((t (:background ,base02))))
     `(ediff-even-diff-B ((t (:background ,base02))))
     `(ediff-even-diff-C ((t (:background ,base02))))
     `(ediff-odd-diff-A ((t (:background ,base02))))
     `(ediff-odd-diff-Ancestor ((t (:background ,base02))))
     `(ediff-odd-diff-B ((t (:background ,base02))))
     `(ediff-odd-diff-C ((t (:background ,base02))))
     `(ediff-current-diff-A ((,class (:background ,s-diff-A-bg :foreground ,s-diff-A-fg))))
     `(ediff-current-diff-Ancestor ((,class (:background ,s-diff-Ancestor-bg :foreground ,s-diff-Ancestor-fg))))
     `(ediff-current-diff-B ((,class (:background ,s-diff-B-bg :foreground ,s-diff-B-fg))))
     `(ediff-current-diff-C ((,class (:background ,s-diff-C-bg :foreground ,s-diff-C-fg))))
     `(ediff-fine-diff-A ((,class (:background ,s-diff-fine-A-bg :foreground ,s-diff-fine-A-fg))))
     `(ediff-fine-diff-Ancestor ((,class (:background ,s-diff-fine-Ancestor-bg :foreground ,s-diff-fine-Ancestor-fg))))
     `(ediff-fine-diff-B ((,class (:background ,s-diff-fine-B-bg :foreground ,s-diff-fine-B-fg))))
     `(ediff-fine-diff-C ((,class (:background ,s-diff-fine-C-bg :foreground ,s-diff-fine-C-fg))))
;;;;; smerge
     `(smerge-base ((,class (:background ,s-diff-Ancestor-bg :foreground ,s-diff-Ancestor-fg))))
     `(smerge-lower ((,class (:background ,s-diff-B-bg :foreground ,s-diff-B-fg))))
     `(smerge-markers ((t (:background ,s-diff-heading-bg))))
     `(smerge-refined-added ((,class (:background ,s-diff-fine-B-bg :foreground ,s-diff-fine-B-fg))))
     `(smerge-refined-changed ((,class (:background ,s-diff-fine-C-bg :foreground ,s-diff-fine-C-fg))))
     `(smerge-refined-removed ((,class (:background ,s-diff-fine-A-bg :foreground ,s-diff-fine-A-fg))))
     `(smerge-upper ((,class (:background ,s-diff-A-bg :foreground ,s-diff-A-fg))))
;;;;; edts
     `(edts-face-error-line
       ((,(append '((supports :underline (:style line))) light-class)
         (:underline (:style line :color ,red-l) :inherit unspecified))
        (,(append '((supports :underline (:style line))) dark-class)
         (:underline (:style line :color ,red) :inherit unspecified))
        (,class (:foreground ,red-hc :background ,red-lc :weight bold :underline t))))
     `(edts-face-warning-line
       ((,(append '((supports :underline (:style line))) light-class)
         (:underline (:style line :color ,yellow-l) :inherit unspecified))
        (,(append '((supports :underline (:style line))) dark-class)
         (:underline (:style line :color ,yellow) :inherit unspecified))
        (,class (:foreground ,yellow-hc :background ,yellow-lc :weight bold :underline t))))
     `(edts-face-error-fringe-bitmap
       ((,light-class (:foreground ,red-l :background unspecified :weight bold))
        (,dark-class (:foreground ,red :background unspecified :weight bold))))
     `(edts-face-warning-fringe-bitmap
       ((,light-class (:foreground ,yellow-l :background unspecified :weight bold))
        (,dark-class (:foreground ,yellow :background unspecified :weight bold))))
     `(edts-face-error-mode-line
       ((,light-class (:background ,red-l :foreground unspecified))
        (,dark-class (:background ,red :foreground unspecified))))
     `(edts-face-warning-mode-line
       ((,light-class (:background ,yellow-l :foreground unspecified))
        (,dark-class (:background ,yellow :foreground unspecified))))
;;;;; eglot
     `(eglot-highlight-symbol-face ((,class (:inherit bold :background ,base02))))
     `(eglot-diagnostic-tag-unnecessary-face ((,class (:foreground ,base01 :underline (:style wave :color ,yellow)))))
     `(eglot-diagnostic-tag-deprecated-face ((,class (:foreground ,base01 :strike-through ,base01))))
     `(eglot-mode-line ((,class (:foreground ,base0 :weight bold))))
     `(eglot-inlay-hint-face ((,class (:foreground ,base01 :height 0.9))))
     `(eglot-type-hint-face ((,class (:inherit eglot-inlay-hint-face :foreground ,cyan))))
     `(eglot-parameter-hint-face ((,class (:inherit eglot-inlay-hint-face :foreground ,yellow))))
;;;;; easy-kill
     `(easy-kill-selection ((,class (:background ,base02 :extend t))))
     `(easy-kill-origin ((,class (:foreground ,base03 :background ,red))))
;;;;; elfeed
     `(elfeed-search-date-face ((,class (:foreground ,base01))))
     `(elfeed-search-feed-face ((,class (:foreground ,base01))))
     `(elfeed-search-filter-face ((,class (:foreground ,green))))
     `(elfeed-search-last-update-face ((,class (:foreground ,cyan))))
     `(elfeed-search-marked-face ((,class (:foreground ,magenta :weight bold))))
     `(elfeed-search-separator-face ((,class (:foreground ,base01))))
     `(elfeed-search-tag-face ((,class (:foreground ,base0))))
     `(elfeed-search-title-face ((,class (:foreground ,base01))))
     `(elfeed-search-unread-count-face ((,class (:foreground ,base01))))
     `(elfeed-search-unread-title-face ((,class (:foreground ,base1 :weight bold))))
     `(elfeed-log-date-face ((,class (:foreground ,base01))))
     `(elfeed-log-debug-level-face ((,class (:foreground ,green))))
     `(elfeed-log-info-level-face ((,class (:foreground ,blue))))
     `(elfeed-log-warn-level-face ((,class (:foreground ,yellow))))
     `(elfeed-log-error-level-face ((,class (:foreground ,red))))
     `(elfeed-show-author-face ((,class (:foreground ,green))))
     `(elfeed-show-date-face ((,class (:foreground ,base01))))
     `(elfeed-show-feed-face ((,class (:foreground ,cyan))))
     `(elfeed-show-header-face ((,class (:foreground ,base01))))
     `(elfeed-show-tags-face ((,class (:foreground ,violet))))
     `(elfeed-show-title-face ((,class (:foreground ,base1 :weight bold))))

;;;;; elscreen
     `(elscreen-tab-background-face ((,class (:background ,base03))))
     `(elscreen-tab-current-screen-face ((,class (:background ,base1 :foreground ,base03)) (t (:underline t))))
     `(elscreen-tab-other-screen-face ((,class (:background ,base02 :foreground ,base01))))
     `(elscreen-tab-control-face ((,class (:background ,base03 :foreground ,base0))))
;;;;; embark
     `(embark-keybinding ((,class (:foreground ,green :weight bold))))
     `(embark-keybinding-repeat ((,class (:foreground ,orange :weight bold))))
     `(embark-target ((,class (:foreground ,magenta :weight bold))))
     `(embark-selected ((,class (:inherit match))))
     `(embark-keymap ((,class (:foreground ,base01 :slant italic))))
     `(embark-collect-candidate ((,class (:foreground ,base0))))
     `(embark-collect-annotation ((,class (:foreground ,base01))))
     `(embark-collect-group-title ((,class (:foreground ,blue :weight bold))))
     `(embark-collect-group-separator ((,class (:foreground ,base01))))
     `(embark-verbose-indicator-title ((,class (:foreground ,blue :weight bold))))
     `(embark-verbose-indicator-documentation ((,class (:foreground ,base01 :slant italic))))
     `(embark-verbose-indicator-shadowed ((,class (:foreground ,base01))))
;;;;; epa
     `(epa-mark ((,class (:foreground ,magenta :weight bold))))
     `(epa-string ((,class (:foreground ,violet))))
     `(epa-validity-disabled ((,class (:inverse-video t :slant italic))))
     `(epa-validity-high ((,class (:weight bold))))
     `(epa-validity-low ((,class (:slant italic))))
     `(epa-validity-medium ((,class (:slant italic))))
     `(epa-field-body ((,class (:foreground ,cyan :slant italic))))
     `(epa-field-name ((,class (:foreground ,blue :weight bold))))
;;;;; epc
     `(epc:face-title ((,class (:foreground ,blue :background ,base03
                                            :weight normal :underline nil))))
;;;;; erc
     `(erc-action-face ((,class (:inherit erc-default-face))))
     `(erc-bold-face ((,class (:weight bold))))
     `(erc-current-nick-face ((,class (:foreground ,blue :weight bold))))
     `(erc-dangerous-host-face ((,class (:inherit font-lock-warning-face))))
     `(erc-default-face ((,class (:foreground ,base0))))
     `(erc-highlight-face ((,class (:inherit erc-default-face
                                             :background ,base02))))
     `(erc-direct-msg-face ((,class (:inherit erc-default-face))))
     `(erc-error-face ((,class (:inherit font-lock-warning-face))))
     `(erc-fool-face ((,class (:inherit erc-default-face))))
     `(erc-input-face ((,class (:foreground ,yellow))))
     `(erc-keyword-face ((,class (:foreground ,blue :weight bold))))
     `(erc-nick-default-face ((,class (:foreground ,yellow :weight bold))))
     `(erc-my-nick-face ((,class (:foreground ,red :weight bold))))
     `(erc-nick-msg-face ((,class (:inherit erc-default-face))))
     `(erc-notice-face ((,class (:foreground ,green))))
     `(erc-pal-face ((,class (:foreground ,orange :weight bold))))
     `(erc-prompt-face ((,class (:foreground ,orange :background ,base03 :weight bold))))
     `(erc-timestamp-face ((,class (:foreground ,green))))
     `(erc-underline-face ((t (:underline t))))
     `(erc-fill-wrap-merge-indicator-face ((,class (:foreground ,base01))))
     `(erc-header-line ((,class (:foreground ,base0 :background ,base02))))
     `(erc-inverse-face ((,class (:foreground ,base03 :background ,base0))))
     `(erc-keep-place-indicator-arrow ((,class (:foreground ,green))))
     `(erc-keep-place-indicator-line ((,class (:underline (:style wave :color ,green)))))
;;;;; eros
     `(eros-result-overlay-face ((t (:background unspecified))))
;;;;; eshell
     `(eshell-prompt ((,class (:foreground ,yellow :weight bold))))
     `(eshell-ls-archive ((,class (:foreground ,red :weight bold))))
     `(eshell-ls-backup ((,class (:inherit font-lock-comment-face))))
     `(eshell-ls-clutter ((,class (:inherit font-lock-comment-face))))
     `(eshell-ls-directory ((,class (:foreground ,blue :weight bold))))
     `(eshell-ls-executable ((,class (:foreground ,red :weight bold))))
     `(eshell-ls-unreadable ((,class (:foreground ,base0))))
     `(eshell-ls-missing ((,class (:inherit font-lock-warning-face))))
     `(eshell-ls-product ((,class (:inherit font-lock-doc-face))))
     `(eshell-ls-special ((,class (:foreground ,yellow :weight bold))))
     `(eshell-ls-symlink ((,class (:foreground ,cyan :weight bold))))
     `(eshell-ls-readonly ((,class (:foreground ,base01))))
;;;;; evil-search-highlight-persist
     `(evil-search-highlight-persist-highlight-face ((,light-class (:background ,green-lc))
                                                     (,dark-class (:background ,violet-lc))))
;;;;; fic
     `(fic-author-face ((,class (:background ,base03 :foreground ,orange
                                             :underline t :slant italic))))
     `(fic-face ((,class (:background ,base03 :foreground ,orange
                                      :weight normal :slant italic))))
     `(font-lock-fic-face ((,class (:background ,base03 :foreground ,orange
                                                :weight normal :slant italic))))
;;;;; fixmee
     `(fixmee-notice-face ((,class (:background nil :foreground ,base1
                                                :underline nil :slant italic :weight bold))))

;;;;; flx
     `(flx-highlight-face ((,class (:foreground ,blue
                                                :weight normal :underline nil))))
;;;;; flycheck
     `(flycheck-error
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,red) :inherit unspecified))
        (,class (:foreground ,red-hc :background ,red-lc :weight bold :underline t))))
     `(flycheck-warning
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,yellow) :inherit unspecified))
        (,class (:foreground ,yellow-hc :background ,yellow-lc :weight bold :underline t))))
     `(flycheck-info
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,(if solarized-emphasize-indicators
                                              blue base03)) :inherit unspecified))
        (,class (:foreground ,blue-hc :background ,blue-lc :weight bold :underline t))))
     `(flycheck-fringe-error
       ((,class (:foreground ,(if solarized-emphasize-indicators
                                  red-hc red)
                             :background ,(if solarized-emphasize-indicators
                                              red-lc s-fringe-bg) :weight bold))))
     `(flycheck-fringe-warning
       ((,class (:foreground ,(if solarized-emphasize-indicators
                                  yellow-hc yellow)
                             :background ,(if solarized-emphasize-indicators
                                              yellow-lc s-fringe-bg) :weight bold))))
     `(flycheck-fringe-info
       ((,class (:foreground ,(if solarized-emphasize-indicators
                                  blue-hc base01)
                             :background ,(if solarized-emphasize-indicators
                                              blue-lc s-fringe-bg) :weight bold))))
     `(flycheck-annotate-error-background ((,class (:background ,s-diff-A-bg :extend t))))
     `(flycheck-annotate-warning-background ((,class (:background ,yellow-1bg :extend t))))
     `(flycheck-annotate-info-background ((,class (:background ,blue-1bg :extend t))))
;;;;; flymake
     `(flymake-error
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,red) :inherit unspecified))
        (,class (:foreground ,red-hc :background ,red-lc :weight bold :underline t))))
     `(flymake-warning
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,yellow) :inherit unspecified))
        (,class (:foreground ,yellow-hc :background ,yellow-lc :weight bold :underline t))))
     `(flymake-note
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,(if solarized-emphasize-indicators
                                              blue base03)) :inherit unspecified))
        (,class (:foreground ,blue-hc :background ,blue-lc :weight bold :underline t))))
     `(flymake-errline
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,red) :inherit unspecified
                     :foreground unspecified :background unspecified))
        (,class (:foreground ,red-hc :background ,red-lc :weight bold :underline t))))
     `(flymake-infoline
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,green) :inherit unspecified
                     :foreground unspecified :background unspecified))
        (,class (:foreground ,green-hc :background ,green-lc))))
     `(flymake-warnline
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,yellow) :inherit unspecified
                     :foreground unspecified :background unspecified))
        (,class (:foreground ,yellow-hc :background ,yellow-lc :weight bold :underline t))))
;;;;; flyspell
     `(flyspell-duplicate
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,yellow) :inherit unspecified))
        (,class (:foreground ,yellow :weight bold :underline t))))
     `(flyspell-incorrect
       ((,(append '((supports :underline (:style wave))) class)
         (:underline (:style wave :color ,red) :inherit unspecified))
        (,class (:foreground ,red :weight bold :underline t))))
;;;;; fold-this
     `(fold-this-overlay ((,class (:inherit default :foreground ,violet))))
;;;;; form-feed
     `(form-feed-line
       ((,class (:strike-through ,s-line))))
;;;;; erlang
     `(erlang-font-lock-exported-function-name-face ((,class (:inherit font-lock-function-name-face :weight bold))))
     `(erlang-edoc-heading ((,class (:foreground ,orange :weight bold))))
     `(erlang-edoc-tag ((,class (:foreground ,base01))))
     `(erlang-edoc-macro ((,class (:inherit font-lock-preprocessor-face))))
     `(erlang-edoc-verbatim ((,class (:foreground ,green))))
     `(erlang-edoc-todo ((,class (:inherit hl-todo))))
;;;;; git-commit
     `(git-commit-comment-action  ((,class (:foreground ,base0  :weight bold))))
     `(git-commit-comment-branch ; obsolete
       ((,class (:foreground ,blue :weight bold))))
     `(git-commit-comment-branch-local
       ((,class (:foreground ,blue :weight bold))))
     `(git-commit-comment-branch-remote
       ((,class (:foreground ,green :weight bold))))
     `(git-commit-comment-heading ((,class (:foreground ,yellow :weight bold))))
;;;;; git-gutter
     `(git-gutter:added
       ((,class (:weight normal
                         :foreground ,(if solarized-emphasize-indicators
                                          green s-fringe-fg)
                         :background ,s-fringe-bg))))
     `(git-gutter:deleted
       ((,class (:weight normal
                         :foreground ,(if solarized-emphasize-indicators
                                          red s-fringe-fg)
                         :background ,s-fringe-bg))))
     `(git-gutter:modified
       ((,class (:weight normal
                         :foreground ,(if solarized-emphasize-indicators
                                          blue s-fringe-fg)
                         :background ,s-fringe-bg))))
     `(git-gutter:unchanged
       ((,class (:weight normal
                         :foreground ,(if solarized-emphasize-indicators
                                          base01 s-fringe-fg)
                         :background ,s-fringe-bg))))
     `(git-gutter:separator ((,class (:foreground ,s-line :weight bold))))
;;;;; git-gutter-fr
     `(git-gutter-fr:added ((,class (:foreground ,green  :weight bold))))
     `(git-gutter-fr:deleted ((,class (:foreground ,red :weight bold))))
     `(git-gutter-fr:modified ((,class (:foreground ,blue :weight bold))))
;;;;; git-gutter+ and git-gutter+-fr
     `(git-gutter+-added ((,class (:background ,green :foreground ,base03
                                               :weight bold))))
     `(git-gutter+-deleted ((,class (:background ,red :foreground ,base03
                                                 :weight bold))))
     `(git-gutter+-modified ((,class (:background ,blue :foreground ,base03
                                                  :weight bold))))
     `(git-gutter+-unchanged ((,class (:background ,base02
                                                   :foreground ,base03
                                                   :weight bold))))
     `(git-gutter-fr+-added ((,class (:foreground ,green :weight bold))))
     `(git-gutter-fr+-deleted ((,class (:foreground ,red :weight bold))))
     `(git-gutter-fr+-modified ((,class (:foreground ,blue :weight bold))))
;;;;; git-rebase
     `(git-rebase-hash ((,class (:foreground ,base01))))
;;;;; git-timemachine
     `(git-timemachine-minibuffer-author-face ((,class (:foreground ,orange))))
     `(git-timemachine-minibuffer-detail-face ((,class (:foreground ,yellow))))
     `(git-timemachine-commit ((,class (:foreground ,orange :weight bold))))
;;;;; gnus
     `(gnus-group-mail-1 ((,class (:weight bold :inherit gnus-group-mail-1-empty))))
     `(gnus-group-mail-1-empty ((,class (:inherit gnus-group-news-1-empty))))
     `(gnus-group-mail-2 ((,class (:weight bold :inherit gnus-group-mail-2-empty))))
     `(gnus-group-mail-2-empty ((,class (:inherit gnus-group-news-2-empty))))
     `(gnus-group-mail-3 ((,class (:weight bold :inherit gnus-group-mail-3-empty))))
     `(gnus-group-mail-3-empty ((,class (:inherit gnus-group-news-3-empty))))
     `(gnus-group-mail-low ((,class (:weight bold :inherit gnus-group-mail-low-empty))))
     `(gnus-group-mail-low-empty ((,class (:inherit gnus-group-news-low-empty))))
     `(gnus-group-news-1 ((,class (:weight bold :inherit gnus-group-news-1-empty))))
     `(gnus-group-news-2 ((,class (:weight bold :inherit gnus-group-news-2-empty))))
     `(gnus-group-news-3 ((,class (:weight bold :inherit gnus-group-news-3-empty))))
     `(gnus-group-news-4 ((,class (:weight bold :inherit gnus-group-news-4-empty))))
     `(gnus-group-news-5 ((,class (:weight bold :inherit gnus-group-news-5-empty))))
     `(gnus-group-news-6 ((,class (:weight bold :inherit gnus-group-news-6-empty))))
     `(gnus-group-news-low ((,class (:weight bold :inherit gnus-group-news-low-empty))))
     `(gnus-header-content ((,class (:inherit message-header-other))))
     `(gnus-header-from ((,class (:inherit message-header-other))))
     `(gnus-header-name ((,class (:inherit message-header-name))))
     `(gnus-header-newsgroups ((,class (:inherit message-header-other))))
     `(gnus-header-subject ((,class (:inherit message-header-subject))))
     `(gnus-summary-cancelled ((,class (:foreground ,orange))))
     `(gnus-summary-high-ancient ((,class (:foreground ,blue :weight bold))))
     `(gnus-summary-high-read ((,class (:foreground ,green :weight bold))))
     `(gnus-summary-high-ticked ((,class (:foreground ,orange :weight bold))))
     `(gnus-summary-high-unread ((,class (:foreground ,base0 :weight bold))))
     `(gnus-summary-low-ancient ((,class (:foreground ,blue))))
     `(gnus-summary-low-read ((t (:foreground ,green))))
     `(gnus-summary-low-ticked ((,class (:foreground ,orange))))
     `(gnus-summary-low-unread ((,class (:foreground ,base0))))
     `(gnus-summary-normal-ancient ((,class (:foreground ,blue))))
     `(gnus-summary-normal-read ((,class (:foreground ,green))))
     `(gnus-summary-normal-ticked ((,class (:foreground ,orange))))
     `(gnus-summary-normal-unread ((,class (:foreground ,base0))))
     `(gnus-summary-selected ((,class (:foreground ,yellow :weight bold))))
     `(gnus-cite-1 ((,class (:foreground ,blue))))
     `(gnus-cite-2 ((,class (:foreground ,blue))))
     `(gnus-cite-3 ((,class (:foreground ,blue))))
     `(gnus-cite-4 ((,class (:foreground ,green))))
     `(gnus-cite-5 ((,class (:foreground ,green))))
     `(gnus-cite-6 ((,class (:foreground ,green))))
     `(gnus-cite-7 ((,class (:foreground ,red))))
     `(gnus-cite-8 ((,class (:foreground ,red))))
     `(gnus-cite-9 ((,class (:foreground ,red))))
     `(gnus-cite-10 ((,class (:foreground ,yellow))))
     `(gnus-cite-11 ((,class (:foreground ,yellow))))
     `(gnus-group-news-1-empty ((,class (:foreground ,yellow))))
     `(gnus-group-news-2-empty ((,class (:foreground ,green))))
     `(gnus-group-news-3-empty ((,class (:foreground ,green))))
     `(gnus-group-news-4-empty ((,class (:foreground ,blue))))
     `(gnus-group-news-5-empty ((,class (:foreground ,blue))))
     `(gnus-group-news-6-empty ((,class (:foreground ,blue-lc))))
     `(gnus-group-news-low-empty ((,class (:foreground ,base01))))
     `(gnus-signature ((,class (:foreground ,yellow))))
     `(gnus-x-face ((,class (:background ,base0 :foreground ,base03))))
     `(gnus-emphasis-highlight-words ((,class (:foreground ,base03 :background ,yellow))))
     `(gnus-server-agent ((,class (:foreground ,cyan :weight bold))))
     `(gnus-server-closed ((,class (:foreground ,base01 :slant italic))))
     `(gnus-server-cloud ((,class (:foreground ,cyan :weight bold))))
     `(gnus-server-cloud-host ((,class (:foreground ,base03 :background ,cyan))))
     `(gnus-server-denied ((,class (:foreground ,red :weight bold))))
     `(gnus-server-offline ((,class (:foreground ,yellow :weight bold))))
     `(gnus-server-opened ((,class (:foreground ,green :weight bold))))
     `(gnus-splash ((,class (:foreground ,base01))))
     `(gnus-summary-normal-undownloaded ((,class (:foreground ,base00))))
     `(mm-command-output ((,class (:foreground ,green))))
     `(mm-uu-extract ((,class (:foreground ,base0 :background ,base02 :extend t))))
     `(spam ((,class (:foreground ,base01))))
;;;;; go-direx
     `(go-direx-header ((,class (:foreground ,blue))))
     `(go-direx-label ((,class (:foreground ,green))))
     `(go-direx-package ((,class (:foreground ,base1 :weight bold))))
;;;;; go-guru
     `(go-guru-hl-identifier-face ((,class (:foreground ,magenta))))
;;;;; go-mode
     `(go-coverage-0 ((,class (:foreground ,orange))))
     `(go-coverage-1 ((,class (:foreground ,(solarized-color-blend blue yellow (/ 2.0 6))))))
     `(go-coverage-2 ((,class (:foreground ,(solarized-color-blend blue yellow (/ 3.0 6))))))
     `(go-coverage-3 ((,class (:foreground ,(solarized-color-blend blue yellow (/ 4.0 6))))))
     `(go-coverage-4 ((,class (:foreground ,(solarized-color-blend blue yellow (/ 5.0 6))))))
     `(go-coverage-5 ((,class (:foreground ,blue))))
     `(go-coverage-6 ((,class (:foreground ,(solarized-color-blend cyan blue (/ 2.0 6))))))
     `(go-coverage-7 ((,class (:foreground ,(solarized-color-blend cyan blue (/ 3.0 6))))))
     `(go-coverage-8 ((,class (:foreground ,(solarized-color-blend cyan blue (/ 4.0 6))))))
     `(go-coverage-9 ((,class (:foreground ,(solarized-color-blend cyan blue (/ 5.0 6))))))
     `(go-coverage-10 ((,class (:foreground ,cyan))))
     `(go-coverage-covered ((,class (:foreground ,green))))
     `(go-coverage-untracked ((,class (:foreground ,base01))))
;;;;; gptel
     `(gptel-context-highlight-face ((,class (:background ,base02 :extend t))))
     `(gptel-context-deletion-face ((,class (:background ,s-diff-A-bg :extend t))))
     `(gptel-rewrite-highlight-face ((,class (:background ,s-diff-C-bg :extend t))))
     `(gptel-response-highlight ((,class (:background ,s-diff-heading-bg :extend t))))
     `(gptel-response-fringe-highlight ((,class (:foreground ,orange))))
;;;;; guide-key
     `(guide-key/highlight-command-face ((,class (:foreground ,blue))))
     `(guide-key/key-face ((,class (:foreground ,base01))))
     `(guide-key/prefix-command-face ((,class (:foreground ,green))))
;;;;; haskell-mode
     `(haskell-keyword-face ((,class (:inherit font-lock-keyword-face))))
     `(haskell-type-face ((,class (:inherit font-lock-type-face))))
     `(haskell-constructor-face ((,class (:inherit font-lock-type-face))))
     `(haskell-definition-face ((,class (:inherit font-lock-function-name-face))))
     `(haskell-operator-face ((,class (:inherit font-lock-variable-name-face))))
     `(haskell-pragma-face ((,class (:inherit font-lock-preprocessor-face))))
     `(haskell-quasi-quote-face ((,class (:inherit font-lock-string-face))))
     `(haskell-literate-comment-face ((,class (:inherit font-lock-comment-face))))
     `(haskell-hole-face ((,class (:foreground ,yellow :weight bold))))
     `(haskell-error-face ((,class (:underline (:style wave :color ,red)))))
     `(haskell-warning-face ((,class (:underline (:style wave :color ,yellow)))))
     `(haskell-interactive-face-prompt ((,class (:foreground ,blue :weight bold))))
     `(haskell-interactive-face-prompt-cont ((,class (:foreground ,cyan))))
     `(haskell-interactive-face-compile-error ((,class (:foreground ,red :weight bold))))
     `(haskell-interactive-face-compile-warning ((,class (:foreground ,yellow :weight bold))))
     `(haskell-interactive-face-result ((,class (:foreground ,green))))
     `(haskell-interactive-face-garbage ((,class (:foreground ,base01))))
;;;;; helm
     ;; These probably needs tweaking.
     `(helm-apt-deinstalled ((,class (:foreground ,base01))))
     `(helm-apt-installed ((,class (:foreground ,green))))
     `(helm-bookmark-directory ((,class (:inherit helm-ff-directory))))
     `(helm-bookmark-file ((,class (:foreground ,base0))))
     `(helm-bookmark-gnus ((,class (:foreground ,cyan))))
     `(helm-bookmark-info ((,class (:foreground ,green))))
     `(helm-bookmark-man ((,class (:foreground ,violet))))
     `(helm-bookmark-w3m ((,class (:foreground ,yellow))))
     `(helm-bookmarks-su ((,class (:foreground ,orange))))
     `(helm-buffer-not-saved ((,class (:foreground ,orange))))
     `(helm-buffer-saved-out ((,class (:foreground ,red :background ,base03
                                                   :inverse-video t))))
     `(helm-buffer-size ((,class (:foreground ,base01))))
     `(helm-candidate-number ((,class (:background ,base02 :foreground ,base1
                                                   :bold t))))
     `(helm-ff-dotted-directory ((,class (:foreground ,base03 :background ,base01))))
     `(helm-ff-directory ((,class (:background ,base03  :foreground ,blue))))
     `(helm-ff-executable ((,class (:foreground ,green))))
     `(helm-ff-socket ((,class (:foreground ,magenta))))
     `(helm-ff-pipe ((,class (:foreground ,yellow))))
     `(helm-ff-suid ((,class (:foreground ,base03 :background ,red))))
     `(helm-ff-file ((,class (:background ,base03 :foreground ,base0))))
     `(helm-ff-backup-file ((,class (:foreground ,base01))))
     `(helm-ff-invalid-symlink ((,class (:background ,base03 :foreground ,orange
                                                     :slant italic))))
     `(helm-ff-prefix ((,class (:background ,yellow :foreground ,base03))))
     `(helm-ff-symlink ((,class (:foreground ,cyan))))
     `(helm-grep-file ((,class (:foreground ,cyan :underline t))))
     `(helm-grep-finish ((,class (:foreground ,green))))
     `(helm-grep-lineno ((,class (:foreground ,orange))))
     `(helm-grep-match ((,class (:inherit match))))
     `(helm-grep-running ((,class (:foreground ,red))))
     `(helm-header ((,class (:inherit header-line))))
     `(helm-header-line-left-margin ((,class (:inherit header-line))))
     `(helm-lisp-completion-info ((,class (:foreground ,base0))))
     `(helm-lisp-show-completion ((,class (:foreground ,yellow  :background ,base02
                                                       :bold t))))
     `(helm-M-x-key ((,class (:foreground ,orange :underline t))))
     `(helm-moccur-buffer ((,class (:foreground ,cyan :underline t))))
     `(helm-match ((,class (:inherit match))))
     `(helm-selection ((,class (:background ,base02 :underline t))))
     `(helm-selection-line ((,class (:background ,base02 :foreground ,base1
                                                 :underline nil))))
     `(helm-separator ((,class (:foreground ,red))))
     `(helm-source-header ((,class (:background ,blue-lc :foreground ,base03
                                                :underline nil))))
     `(helm-time-zone-current ((,class (:foreground ,green))))
     `(helm-time-zone-home ((,class (:foreground ,red))))
     `(helm-visible-mark ((,class (:background ,base03 :foreground ,magenta :bold t))))
     `(helm-M-x-short-doc ((,class (:foreground ,base01))))
     `(helm-bookmark-addressbook ((,class (:foreground ,orange))))
     `(helm-bookmark-file-not-found ((,class (:foreground ,base01))))
     `(helm-buffer-archive ((,class (:foreground ,yellow))))
     `(helm-buffer-directory ((,class (:foreground ,blue :weight bold))))
     `(helm-buffer-process ((,class (:foreground ,cyan))))
     `(helm-buffer-renamed-out ((,class (:foreground ,green))))
     `(helm-delete-async-message ((,class (:foreground ,yellow))))
     `(helm-eshell-prompts-buffer-name ((,class (:foreground ,green))))
     `(helm-eshell-prompts-promptidx ((,class (:foreground ,cyan))))
     `(helm-etags-file ((,class (:foreground ,yellow))))
     `(helm-fd-finish ((,class (:foreground ,green))))
     `(helm-ff-denied ((,class (:foreground ,red))))
     `(helm-ff-dotted-symlink-directory ((,class (:foreground ,base01 :slant italic))))
     `(helm-ff-file-extension ((,class (:foreground ,magenta))))
     `(helm-ff-rsync-progress-1 ((,class (:foreground ,base03 :background ,cyan))))
     `(helm-ff-rsync-progress-2 ((,class (:foreground ,base03 :background ,orange))))
     `(helm-ff-rsync-progress-3 ((,class (:foreground ,base03 :background ,base00))))
     `(helm-ff-rsync-progress-svg ((,class (:foreground ,base0 :background ,base02))))
     `(helm-history-remote ((,class (:foreground ,orange))))
     `(helm-indirect-buffer ((,class (:foreground ,base01 :slant italic))))
     `(helm-locate-finish ((,class (:foreground ,green))))
     `(helm-mode-prefix ((,class (:foreground ,base03 :background ,red))))
     `(helm-no-file-buffer-modified ((,class (:foreground ,orange))))
     `(helm-resume-need-update ((,class (:foreground ,base03 :background ,red))))
     `(helm-tooltip ((,class (:foreground ,base0 :background ,base02))))
     `(helm-ucs-char ((,class (:foreground ,yellow))))
     `(helm-dim-prompt ((,class (:foreground ,base01))))
     `(helm-prefarg ((,class (:foreground ,green))))
;;;;; helm-css-scss
     `(helm-css-scss-selector-depth-face-1 ((,class (:foreground ,base0))))
     `(helm-css-scss-selector-depth-face-2 ((,class (:foreground ,blue))))
     `(helm-css-scss-selector-depth-face-3 ((,class (:foreground ,cyan))))
     `(helm-css-scss-selector-depth-face-4 ((,class (:foreground ,green))))
     `(helm-css-scss-selector-depth-face-5 ((,class (:foreground ,yellow))))
     `(helm-css-scss-selector-depth-face-6 ((,class (:foreground ,violet))))
     `(helm-css-scss-target-line-face ((,class (:background unspecified :foreground ,magenta))))
;;;;; helm-go-package
     `(helm-source-go-package-godoc-description ((,class (:foreground ,base01))))
;;;;; helm-swoop
     `(helm-swoop-target-line-face ((,class (:foreground unspecified :background ,base02))))
     `(helm-swoop-target-line-block-face ((,class (:foreground unspecified :background ,base02))))
     `(helm-swoop-target-word-face ((,class (:foreground ,magenta :background unspecified))))
;;;;; hi-lock-mode
     `(hi-yellow ((,class (:foreground ,(solarized-color-blend yellow base1 0.5)
                                       :background,(solarized-color-blend yellow base03 0.15)))))
     `(hi-pink ((,class (:foreground ,(solarized-color-blend magenta base1 0.5)
                                     :background,(solarized-color-blend magenta base03 0.15)))))
     `(hi-green ((,class (:foreground ,(solarized-color-blend green base1 0.5)
                                      :background,(solarized-color-blend green base03 0.15)))))
     `(hi-blue ((,class (:foreground ,(solarized-color-blend blue base1 0.5)
                                     :background,(solarized-color-blend blue base03 0.15)))))
     `(hi-black-b ((,class (:foreground ,base1
                                        :background ,base03
                                        :weight bold))))
     `(hi-blue-b ((,class (:weight bold
                                   :foreground ,(solarized-color-blend cyan base1 0.7)
                                   :background ,(solarized-color-blend cyan base03 0.2)))))
     `(hi-green-b ((,class (:weight bold
                                    :foreground ,(solarized-color-blend green base1 0.7)
                                    :background ,(solarized-color-blend green base03 0.2)))))
     `(hi-red-b ((,class (:weight bold
                                  :foreground ,(solarized-color-blend red base1 0.7)
                                  :background ,(solarized-color-blend red base03 0.2)))))
     `(hi-black-hb ((,class (:weight bold
                                     :foreground ,base1
                                     :background ,base02))))
     `(hi-aquamarine ((,class (:foreground ,base03 :background ,cyan))))
     `(hi-salmon ((,class (:foreground ,base03 :background ,orange))))
;;;;; highlight-changes
     `(highlight-changes ((,class (:foreground ,orange))))
     `(highlight-changes-delete ((,class (:foreground ,red :underline t))))
;;;;; highlight-indentation
     `(highlight-indentation-face ((,class (:background ,base02))))
     `(highlight-indentation-current-column-face((,class (:background ,base02))))
;;;;; highlight-numbers
     `(highlight-numbers-number ((,class (:inherit font-lock-number-face))))
;;;;; highlight-symbol
     `(highlight-symbol-face ((,class (:foreground ,magenta))))
;;;;; hl-line-mode
     `(hl-line
       ((,class (:extend t
                 :background ,base02))))
     `(hl-line-face
       ((,class (:extend t
                 :background ,base02))))
;;;;; hl-todo
     `(hl-todo ((,class (:foreground ,orange :weight bold))))
     `(hl-todo-flymake-type ((,class (:foreground ,orange :weight bold))))
;;;;; hydra
     `(hydra-face-red ((,class (:foreground ,base1 :weight bold))))
     `(hydra-face-blue ((,class (:foreground ,blue))))
     `(hydra-face-amaranth ((,class (:foreground ,orange))))
     `(hydra-face-pink ((,class (:foreground ,magenta))))
     `(hydra-face-teal ((,class (:foreground ,cyan))))
;;;;; ido-mode
     `(ido-first-match ((,class (:foreground ,yellow :weight normal))))
     `(ido-only-match ((,class (:foreground ,base03 :background ,yellow :weight normal))))
     `(ido-subdir ((,class (:foreground ,blue))))
     `(ido-incomplete-regexp ((,class (:foreground ,red :weight bold ))))
     `(ido-indicator ((,class (:background ,red :foreground ,base03 :width condensed))))
     `(ido-virtual ((,class (:foreground ,cyan))))
;;;;; iedit-mode
     `(iedit-occurrence ((,class (:background ,base03 :foreground ,magenta :bold t))))
;;;;; imenu-list
     `(imenu-list-entry-face-0 ((,class (:inherit font-lock-type-face))))
     `(imenu-list-entry-face-1 ((,class (:inherit font-lock-function-name-face))))
     `(imenu-list-entry-face-2 ((,class (:inherit font-lock-variable-name-face))))
     `(imenu-list-entry-face-3 ((,class (:inherit font-lock-string-face))))
;;;;; inf-ruby
     `(inf-ruby-result-overlay-face ((t (:background unspecified))))
;;;;; info
     `(info-title-1 ((,class (:foreground ,base1 :weight bold))))
     `(info-title-2 ((,class (:foreground ,base1 :weight bold))))
     `(info-title-3 ((,class (:weight bold))))
     `(info-title-4 ((,class (:weight bold))))
     `(info-node ((,class (:foreground ,base1 :slant italic :weight bold))))
     `(info-header-node ((,class (:inherit info-node))))
     `(info-header-xref ((,class (:inherit info-xref))))
     `(info-index-match ((,class (:inherit match))))
     `(info-menu-header ((,class (:inherit ,s-variable-pitch :weight bold))))
     `(info-menu-star ((,class (:foreground ,orange))))
     `(info-xref ((,class (:inherit link))))
     `(info-xref-visited ((,class (:inherit (link-visited info-xref)))))
;;;;; info+
     `(info-file
       ((,class (:foreground ,yellow :background ,base02))))
     `(info-menu
       ((,class (:foreground ,violet :background ,base02))))
     `(info-single-quote
       ((,class (:foreground ,cyan :inherit font-lock-string-face))))
     `(info-quoted-name
       ((,class (:foreground ,orange :inherit font-lock-string-face))))
     `(info-string
       ((,class (:foreground ,blue :inherit font-lock-string-face))))
     `(info-command-ref-item
       ((,class (:foreground ,green :background ,base02))))
     `(info-constant-ref-item
       ((,class (:foreground ,red :background ,base02))))
     `(info-function-ref-item
       ((,class (:foreground ,cyan :background ,base02))))
     `(info-macro-ref-item
       ((,class (:foreground ,green :background ,base02))))
     `(info-reference-item
       ((,class (:background ,base02))))
     `(info-special-form-ref-item
       ((,class (:foreground ,magenta :background ,base02))))
     `(info-syntax-class-item
       ((,class (:foreground ,magenta :background ,base02))))
     `(info-user-option-ref-item
       ((,class (:foreground ,orange :background ,base02))))
;;;;; ivy
     `(ivy-confirm-face ((,class (:foreground ,green))))
     `(ivy-current-match ((,class (:weight bold :background ,base02 :underline t))))
     `(ivy-match-required-face ((,class (:foreground ,red))))
     `(ivy-minibuffer-match-face-1 ((,class (:foreground ,base1))))
     `(ivy-minibuffer-match-face-2 ((,class (:foreground ,yellow))))
     `(ivy-minibuffer-match-face-3 ((,class (:foreground ,yellow))))
     `(ivy-minibuffer-match-face-4 ((,class (:foreground ,yellow))))
     `(ivy-remote ((,class (:foreground ,blue))))
     `(ivy-cursor ((,class (:background ,base0 :foreground ,base03))))
;;;;; jabber
     `(jabber-activity-face ((,class (:weight bold :foreground ,red))))
     `(jabber-activity-personal-face ((,class (:weight bold :foreground ,blue))))
     `(jabber-chat-error ((,class (:weight bold :foreground ,red))))
     `(jabber-chat-prompt-foreign ((,class (:weight bold :foreground ,red))))
     `(jabber-chat-prompt-local ((,class (:weight bold :foreground ,blue))))
     `(jabber-chat-prompt-system ((,class (:weight bold :foreground ,green))))
     `(jabber-chat-text-foreign ((,class (:foreground ,base1))))
     `(jabber-chat-text-local ((,class (:foreground ,base0))))
     `(jabber-chat-rare-time-face ((,class (:underline t :foreground ,green))))
     `(jabber-roster-user-away ((,class (:slant italic :foreground ,green))))
     `(jabber-roster-user-chatty ((,class (:weight bold :foreground ,orange))))
     `(jabber-roster-user-dnd ((,class (:slant italic :foreground ,red))))
     `(jabber-roster-user-error ((,class (:weight light :slant italic :foreground ,red))))
     `(jabber-roster-user-offline ((,class (:foreground ,base01))))
     `(jabber-roster-user-online ((,class (:weight bold :foreground ,blue))))
     `(jabber-roster-user-xa ((,class (:slant italic :foreground ,magenta))))
;;;;; jedi
     `(jedi:highlight-function-argument ((,class (:inherit bold))))
;;;;; jinx
     `(jinx-misspelled ((,class (:underline (:style wave :color ,red)))))
     `(jinx-highlight ((,class (:inherit isearch))))
     `(jinx-save ((,class (:foreground ,orange :weight bold))))
     `(jinx-key ((,class (:foreground ,blue :weight bold))))
     `(jinx-annotation ((,class (:foreground ,base01))))
;;;;; js2-mode
     `(js2-error ((,class (:foreground ,red))))
     `(js2-external-variable ((,class (:foreground ,orange))))
     `(js2-function-param ((,class (:foreground ,green))))
     `(js2-instance-member ((,class (:foreground ,magenta))))
     `(js2-jsdoc-html-tag-delimiter ((,class (:foreground ,cyan))))
     `(js2-jsdoc-html-tag-name ((,class (:foreground ,orange))))
     `(js2-jsdoc-tag ((,class (:foreground ,cyan))))
     `(js2-jsdoc-type ((,class (:foreground ,blue))))
     `(js2-jsdoc-value ((,class (:foreground ,violet))))
     `(js2-magic-paren ((,class (:underline t))))
     `(js2-private-function-call ((,class (:foreground ,yellow))))
     `(js2-private-member ((,class (:foreground ,blue))))
     `(js2-warning ((,class (:underline ,orange))))
;;;;; js3-mode
     `(js3-error ((,class (:foreground ,red))))
     `(js3-external-variable ((,class (:foreground ,orange))))
     `(js3-function-param ((,class (:foreground ,green))))
     `(js3-instance-member ((,class (:foreground ,magenta))))
     `(js3-jsdoc-html-tag-delimiter ((,class (:foreground ,cyan))))
     `(js3-jsdoc-html-tag-name ((,class (:foreground ,orange))))
     `(js3-jsdoc-tag ((,class (:foreground ,cyan))))
     `(js3-jsdoc-type ((,class (:foreground ,blue))))
     `(js3-jsdoc-value ((,class (:foreground ,violet))))
     `(js3-magic-paren ((,class (:underline t))))
     `(js3-private-function-call ((,class (:foreground ,yellow))))
     `(js3-private-member ((,class (:foreground ,blue))))
     `(js3-warning ((,class (:underline ,orange))))
;;;;; keycast
     `(keycast-key ((,class (:foreground ,base03 :background ,blue :weight bold))))
     `(keycast-command ((,class (:weight bold))))
;;;;; langtool
     `(langtool-errline ((,(append '((supports :underline (:style wave))) class)
                          (:underline (:style wave :color ,green) :inherit unspecified))
                         (,class (:foreground ,red :weight bold :underline t))))
     `(langtool-correction-face ((,class (:inherit default :weight bold))))
;;;;; ledger-mode
     `(ledger-font-payee-uncleared-face ((t (:foreground ,red))))
     `(ledger-font-payee-cleared-face ((t (:foreground ,green :weight normal))))
     `(ledger-font-xact-highlight-face ((t (:background ,base02))))
     `(ledger-font-pending-face ((t (:foreground ,yellow weight: normal))))
     `(ledger-font-other-face ((t (:foreground ,base0))))
     `(ledger-font-posting-account-face ((t (:foreground ,cyan))))
     `(ledger-font-posting-account-cleared-face ((t (:foreground ,base0))))
     `(ledger-font-posting-account-pending-face ((t (:foreground ,yellow))))
     `(ledger-font-posting-amount-face ((t (:foreground ,yellow))))
     `(ledger-occur-narrowed-face ((t (:foreground ,base3 :invisible t))))
     `(ledger-occur-xact-face ((t (:background ,base02))))
     `(ledger-font-comment-face ((t (:foreground ,base01))))
     `(ledger-font-reconciler-uncleared-face ((t (:foreground ,red :weight bold))))
     `(ledger-font-reconciler-cleared-face ((t (:foreground ,base0 :weight normal))))
     `(ledger-font-reconciler-pending-face ((t (:foreground ,yellow :weight normal))))
     `(ledger-font-report-clickable-face ((t (:foreground ,yellow :weight normal))))
;;;;; linum-mode
     `(linum ((,class (:weight extra-light :underline nil :foreground ,s-fringe-fg :background ,s-fringe-bg))))
     `(linum-relative-current-face ((,class (:inherit linum))))
;;;;; display-line-number-mode
     `(line-number ((,class (:weight extra-light :underline nil :foreground ,s-fringe-fg :background ,s-fringe-bg))))
     `(line-number-minor-tick ((,class (:inherit line-number :weight normal))))
     `(line-number-major-tick ((,class (:inherit line-number-minor-tick :weight bold))))
     `(line-number-current-line ((,class (:inherit line-number :background ,base03 :foreground ,base0))))
;;;;; llama
     `(llama-deleted-argument ((,class (:box (:line-width (-1 . -1) :color ,red :style nil)))))
;;;;; lsp-mode
     `(lsp-headerline-breadcrumb-path-error-face ((,class (:inherit lsp-headerline-breadcrumb-path-face :underline (:style wave :color ,red)))))
     `(lsp-headerline-breadcrumb-path-warning-face ((,class (:inherit lsp-headerline-breadcrumb-path-face :underline (:style wave :color ,yellow)))))
     `(lsp-headerline-breadcrumb-path-info-face ((,class (:inherit lsp-headerline-breadcrumb-path-face :underline (:style wave :color ,blue)))))
     `(lsp-headerline-breadcrumb-path-hint-face ((,class (:inherit lsp-headerline-breadcrumb-path-face :underline (:style wave :color ,cyan)))))
     `(lsp-headerline-breadcrumb-symbols-error-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-face :underline (:style wave :color ,red)))))
     `(lsp-headerline-breadcrumb-symbols-warning-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-face :underline (:style wave :color ,yellow)))))
     `(lsp-headerline-breadcrumb-symbols-info-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-face :underline (:style wave :color ,blue)))))
     `(lsp-headerline-breadcrumb-symbols-hint-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-face :underline (:style wave :color ,cyan)))))
     `(lsp-installation-buffer-face ((,class (:foreground ,blue))))
     `(lsp-installation-finished-buffer-face ((,class (:foreground ,green))))
     `(lsp-modeline-code-actions-preferred-face ((,class (:foreground ,yellow :weight bold))))
     `(lsp-dired-path-error-face ((,class (:underline (:style wave :color ,red)))))
     `(lsp-dired-path-hint-face ((,class (:underline (:style wave :color ,green)))))
     `(lsp-dired-path-info-face ((,class (:underline (:style wave :color ,cyan)))))
     `(lsp-dired-path-warning-face ((,class (:underline (:style wave :color ,yellow)))))
;;;;; lsp-ui
     `(lsp-ui-doc-background ((,class (:background ,base03))))
     `(lsp-ui-doc-header ((,class (:background ,yellow-1bg :foreground ,yellow-1fg))))
     `(lsp-ui-doc-url ((,class (:inherit link))))
     `(lsp-ui-sideline-code-action ((,class (:foreground ,yellow-1fg :background ,yellow-1bg :weight normal))))
     `(lsp-ui-sideline-current-symbol ((,class (:foreground ,magenta :weight normal))))
     `(lsp-ui-sideline-global ((,class (:underline ,s-line))))
     `(lsp-ui-sideline-symbol ((,class (:foreground ,base1 :background ,base02))))
     `(lsp-ui-peek-filename ((,class (:foreground ,blue))))
     `(lsp-ui-peek-footer ((,class (:inherit lsp-ui-peek-header))))
     `(lsp-ui-peek-header ((,class (:background ,base02 :foreground ,base1 :weight bold))))
     `(lsp-ui-peek-highlight ((,class (:background ,base02 :box (:line-width -1 :color ,magenta)))))
     `(lsp-ui-peek-line-number ((,class (:foreground ,base01))))
     `(lsp-ui-peek-list ((,class (:background ,base02))))
     `(lsp-ui-peek-peek ((,class (:background ,base03))))
     `(lsp-ui-peek-selection ((,class (:background ,base1 :foreground ,base03 :weight bold))))
;;;;; lusty-explorer
     `(lusty-directory-face ((,class (:inherit dired-directory))))
     `(lusty-file-face ((,class nil)))
     `(lusty-match-face ((,class (:inherit ido-first-match))))
     `(lusty-slash-face ((,class (:foreground ,cyan :weight bold))))
;;;;; lv
     `(lv-separator ((,class (:background ,s-line))))
;;;;; macrostep
     `(macrostep-expansion-highlight-face ((,class (:background ,base02))))
;;;;; magit
;;;;;; headings and diffs
     `(magit-section-highlight
       ((t (:extend t
            :background ,base02))))
     `(magit-section-heading             ((t (:foreground ,yellow :weight bold))))
     `(magit-section-heading-selection   ((t (:foreground ,orange :weight bold))))
     `(magit-diff-file-heading           ((t (:weight bold))))
     `(magit-diff-file-heading-highlight
       ((t (:extend t
            :background ,base02))))
     `(magit-diff-file-heading-selection
       ((t (:extend t
            :background ,base02
            :foreground ,orange))))
     `(magit-diff-hunk-heading
       ((t (:extend t
            :background ,yellow-1bg
            :foreground ,yellow-1fg))))
     `(magit-diff-hunk-heading-highlight
       ((t (:extend t
            :background ,yellow-2bg
            :foreground ,yellow-2fg))))
     `(magit-diff-hunk-heading-selection
       ((t (:extend t
            :background ,(solarized-color-blend yellow base02 0.1)
            :foreground ,orange
            :weight bold))))
     `(magit-diff-lines-heading
       ((t (:extend t
            :background ,orange
            :foreground ,base3))))
     `(magit-diff-context-highlight
       ((t (:extend t
            :background ,base02
            :foreground ,base1))))
     `(magit-diff-added
       ((,class (:extend t
                 :background ,green-1bg
                 :foreground ,green-1fg))))
     `(magit-diff-added-highlight
       ((,class (:extend t
                 :background ,green-1bg
                 :foreground ,green-1fg))))
     `(magit-diff-base
       ((,class (:extend t
                 :background ,yellow-1bg
                 :foreground ,yellow-1fg))))
     `(magit-diff-base-highlight
       ((,class (:extend t
                 :background ,yellow-1bg
                 :foreground ,yellow-1fg))))
     `(magit-diff-conflict-heading ((,class (:inherit magit-diff-hunk-heading))))
     `(magit-diff-context          ((,class (:foreground ,base0))))
     `(magit-diff-removed
       ((,class (:extend t
                 :background ,red-1bg
                 :foreground ,red-1fg))))
     `(magit-diff-removed-highlight
       ((,class (:extend t
                 :background ,red-1bg
                 :foreground ,red-1fg))))
     `(magit-diffstat-added   ((t (:foreground ,s-diffstat-added-fg))))
     `(magit-diffstat-removed ((t (:foreground ,s-diffstat-removed-fg))))
     `(magit-diff-added-indicator ((,class (:foreground ,green))))
     `(magit-diff-removed-indicator ((,class (:foreground ,red))))
     `(magit-diff-our-heading ((,class (:background ,s-diff-A-bg :foreground ,s-diff-A-fg :extend t))))
     `(magit-diff-their-heading ((,class (:background ,s-diff-B-bg :foreground ,s-diff-B-fg :extend t))))
     `(magit-diff-base-heading ((,class (:background ,s-diff-Ancestor-bg :foreground ,s-diff-Ancestor-fg :extend t))))
     `(magit-diff-base-indicator ((,class (:foreground ,yellow))))
;;;;;; process
     `(magit-process-ok    ((t (:foreground ,green :weight bold))))
     `(magit-process-ng    ((t (:foreground ,red   :weight bold))))
;;;;;; log
     `(magit-log-author    ((t (:foreground ,base01 :weight bold))))
     `(magit-log-date      ((t (:foreground ,base01))))
     `(magit-log-graph     ((t (:foreground ,base1))))
;;;;;; sequence
     `(magit-sequence-pick ((t (:foreground ,yellow-d))))
     `(magit-sequence-stop ((t (:foreground ,green))))
     `(magit-sequence-part ((t (:foreground ,yellow))))
     `(magit-sequence-head ((t (:foreground ,blue))))
     `(magit-sequence-drop ((t (:foreground ,red))))
     `(magit-sequence-done ((t (:foreground ,base01))))
     `(magit-sequence-onto ((t (:foreground ,base01))))
;;;;;; bisect
     `(magit-bisect-good ((t (:foreground ,green))))
     `(magit-bisect-skip ((t (:foreground ,yellow))))
     `(magit-bisect-bad  ((t (:foreground ,red))))
;;;;;; blame
     `(magit-blame-highlight
       ((t (:extend t
            :background ,base02))))
     `(magit-blame-heading
       ((t (:extend t
            :background ,base02
            :box (:color ,base02 :line-width 2)))))
     `(magit-blame-summary   ((t (:foreground ,base0))))
     `(magit-blame-hash      ((t (:foreground ,violet))))
     `(magit-blame-name      ((t (:foreground ,violet))))
     `(magit-blame-date      ((t (:foreground ,violet))))
;;;;;; references etc.
     `(magit-dimmed         ((t (:foreground ,base01))))
     `(magit-hash           ((t (:foreground ,base01))))
     `(magit-tag            ((t (:foreground ,cyan   :weight bold))))
     `(magit-branch-remote  ((t (:foreground ,green  :weight bold))))
     `(magit-branch-local   ((t (:foreground ,blue   :weight bold))))
     `(magit-head           ((t (:foreground ,blue   :weight bold))))
     `(magit-refname        ((t (:background ,base02 :foreground ,base01 :weight bold))))
     `(magit-refname-stash  ((t (:background ,base02 :foreground ,base01 :weight bold))))
     `(magit-refname-wip    ((t (:background ,base02 :foreground ,base01 :weight bold))))
     `(magit-signature-good      ((t (:foreground ,green))))
     `(magit-signature-bad       ((t (:foreground ,red))))
     `(magit-signature-untrusted ((t (:foreground ,yellow))))
     `(magit-cherry-unmatched    ((t (:foreground ,cyan))))
     `(magit-cherry-equivalent   ((t (:foreground ,magenta))))
     `(magit-reflog-commit       ((t (:foreground ,green))))
     `(magit-reflog-amend        ((t (:foreground ,magenta))))
     `(magit-reflog-merge        ((t (:foreground ,green))))
     `(magit-reflog-checkout     ((t (:foreground ,blue))))
     `(magit-reflog-reset        ((t (:foreground ,red))))
     `(magit-reflog-rebase       ((t (:foreground ,magenta))))
     `(magit-reflog-cherry-pick  ((t (:foreground ,green))))
     `(magit-reflog-remote       ((t (:foreground ,cyan))))
     `(magit-reflog-other        ((t (:foreground ,cyan))))
     `(magit-signature-error     ((t (:foreground ,red :weight bold))))
     `(magit-signature-expired   ((t (:foreground ,yellow))))
     `(magit-signature-revoked   ((t (:foreground ,red))))
;;;;; magit-popup
     `(magit-popup-heading             ((t (:foreground ,yellow  :weight bold))))
     `(magit-popup-key                 ((t (:foreground ,base1   :weight bold))))
     `(magit-popup-argument            ((t (:foreground ,cyan    :weight bold))))
     `(magit-popup-disabled-argument   ((t (:foreground ,base01  :weight normal))))
     `(magit-popup-option-value        ((t (:foreground ,cyan    :weight bold))))
;;;;; marginalia
     `(marginalia-key ((,class (:foreground ,green))))
     `(marginalia-type ((,class (:foreground ,cyan))))
     `(marginalia-char ((,class (:foreground ,yellow))))
     `(marginalia-lighter ((,class (:foreground ,base01))))
     `(marginalia-on ((,class (:foreground ,green :weight bold))))
     `(marginalia-off ((,class (:foreground ,base01))))
     `(marginalia-documentation ((,class (:foreground ,base01 :slant italic))))
     `(marginalia-value ((,class (:foreground ,base0))))
     `(marginalia-null ((,class (:foreground ,base01))))
     `(marginalia-true ((,class (:foreground ,green))))
     `(marginalia-date ((,class (:foreground ,blue))))
     `(marginalia-file-name ((,class (:foreground ,base0))))
     `(marginalia-file-priv-dir ((,class (:foreground ,blue :weight bold))))
     `(marginalia-file-priv-exec ((,class (:foreground ,green))))
     `(marginalia-file-priv-link ((,class (:foreground ,cyan))))
     `(marginalia-file-priv-read ((,class (:foreground ,yellow))))
     `(marginalia-file-priv-write ((,class (:foreground ,red))))
     `(marginalia-file-priv-other ((,class (:foreground ,magenta))))
     `(marginalia-file-priv-rare ((,class (:foreground ,orange))))
     `(marginalia-file-priv-no ((,class (:foreground ,base01))))
     `(marginalia-size ((,class (:foreground ,base01))))
     `(marginalia-number ((,class (:foreground ,base0))))
     `(marginalia-file-owner ((,class (:foreground ,base01))))
     `(marginalia-modified ((,class (:foreground ,yellow))))
     `(marginalia-function ((,class (:foreground ,blue))))
     `(marginalia-symbol ((,class (:foreground ,cyan))))
     `(marginalia-list ((,class (:foreground ,base0))))
     `(marginalia-mode ((,class (:foreground ,green))))
     `(marginalia-version ((,class (:foreground ,base01))))
     `(marginalia-archive ((,class (:foreground ,yellow))))
     `(marginalia-installed ((,class (:foreground ,green))))
     `(marginalia-string ((,class (:foreground ,green))))
;;;;; markdown-mode
     `(markdown-blockquote-face ((,class (:inherit font-lock-doc-face))))
     `(markdown-bold-face ((,class (:inherit bold))))
     `(markdown-code-face ((,class (:inherit fixed-pitch :foreground ,base01
                                             :background unspecified))))
     `(markdown-comment-face ((,class (:foreground ,base01 :strike-through t))))
     `(markdown-footnote-face ((,class (:inherit default))))
     `(markdown-header-delimiter-face ((,class (:foreground ,base01))))
     `(markdown-header-face ((,class (:foreground ,blue))))
     `(markdown-header-face-1 ((,class (:inherit markdown-header-face
                                                 ,@(when solarized-scale-markdown-headlines
                                                     (list :height solarized-height-plus-4))))))
     `(markdown-header-face-2 ((,class (:inherit markdown-header-face
                                                 ,@(when solarized-scale-markdown-headlines
                                                     (list :height solarized-height-plus-3))))))
     `(markdown-header-face-3 ((,class (:inherit markdown-header-face
                                                 ,@(when solarized-scale-markdown-headlines
                                                     (list :height solarized-height-plus-2))))))
     `(markdown-header-face-4 ((,class (:inherit markdown-header-face
                                                 ,@(when solarized-scale-markdown-headlines
                                                     (list :height solarized-height-plus-1))))))
     `(markdown-header-face-5 ((,class (:inherit markdown-header-face))))
     `(markdown-header-face-6 ((,class (:inherit markdown-header-face))))
     `(markdown-header-rule-face ((,class (:foreground ,base01))))
     `(markdown-inline-code-face ((,class (:foreground ,base01))))
     `(markdown-italic-face ((,class (:inherit italic))))
     `(markdown-language-keyword-face ((,class (:inherit default))))
     `(markdown-line-break-face ((,class (:inherit default :underline t))))
     `(markdown-link-face ((,class (:inherit default :foreground ,yellow))))
     `(markdown-link-title-face ((,class (:inherit font-lock-comment-face))))
     `(markdown-list-face ((,class (:inherit font-lock-builtin-face))))
     `(markdown-math-face ((,class (:inherit font-lock-string-face))))
     `(markdown-metadata-key-face ((,class (:inherit font-lock-comment-face))))
     `(markdown-metadata-value-face ((,class (:inherit default))))
     `(markdown-missing-link-face ((,class (:inherit font-lock-warning-face))))
     `(markdown-pre-face ((,class (:foreground ,base01))))
     `(markdown-reference-face ((,class (:inherit default :foreground ,base01))))
     `(markdown-url-face ((,class (:foreground ,base01))))
     `(markdown-highlighting-face ((,class (:background ,base02 :foreground ,yellow))))
;;;;; message-mode
     `(message-header-name ((,class (:foreground ,base01))))
     `(message-header-other ((,class (:foreground ,base0 :weight normal))))
     `(message-header-to ((,class (:foreground ,base0 :weight normal))))
     `(message-header-cc ((,class (:foreground ,base0 :weight normal))))
     `(message-header-newsgroups ((,class (:foreground ,yellow :weight bold))))
     `(message-header-subject ((,class (:foreground ,cyan :weight normal))))
     `(message-header-xheader ((,class (:foreground ,cyan))))
     `(message-mml ((,class (:foreground ,yellow :weight bold))))
     `(message-separator ((,class (:foreground ,base01 :slant italic))))
     `(message-cited-text-1 ((,class (:foreground ,base01))))
     `(message-cited-text-2 ((,class (:foreground ,green))))
     `(message-cited-text-3 ((,class (:foreground ,cyan))))
     `(message-cited-text-4 ((,class (:foreground ,base01))))
;;;;; mew
     `(mew-face-header-subject ((,class (:foreground ,orange))))
     `(mew-face-header-from ((,class (:foreground ,yellow))))
     `(mew-face-header-date ((,class (:foreground ,green))))
     `(mew-face-header-to ((,class (:foreground ,red))))
     `(mew-face-header-key ((,class (:foreground ,green))))
     `(mew-face-header-private ((,class (:foreground ,green))))
     `(mew-face-header-important ((,class (:foreground ,blue))))
     `(mew-face-header-marginal ((,class (:foreground ,base0 :weight bold))))
     `(mew-face-header-warning ((,class (:foreground ,red))))
     `(mew-face-header-xmew ((,class (:foreground ,green))))
     `(mew-face-header-xmew-bad ((,class (:foreground ,red))))
     `(mew-face-body-url ((,class (:foreground ,orange))))
     `(mew-face-body-comment ((,class (:foreground ,base0 :slant italic))))
     `(mew-face-body-cite1 ((,class (:foreground ,green))))
     `(mew-face-body-cite2 ((,class (:foreground ,blue))))
     `(mew-face-body-cite3 ((,class (:foreground ,orange))))
     `(mew-face-body-cite4 ((,class (:foreground ,yellow))))
     `(mew-face-body-cite5 ((,class (:foreground ,red))))
     `(mew-face-mark-review ((,class (:foreground ,blue))))
     `(mew-face-mark-escape ((,class (:foreground ,green))))
     `(mew-face-mark-delete ((,class (:foreground ,red))))
     `(mew-face-mark-unlink ((,class (:foreground ,yellow))))
     `(mew-face-mark-refile ((,class (:foreground ,green))))
     `(mew-face-mark-unread ((,class (:foreground ,red))))
     `(mew-face-eof-message ((,class (:foreground ,green))))
     `(mew-face-eof-part ((,class (:foreground ,yellow))))
;;;;; mic-paren
     `(paren-face-match
       ((,class (:foreground ,magenta :background unspecified
                             :weight ,s-maybe-bold))))
     `(paren-face-mismatch
       ((,class (:foreground ,base02 :background ,red
                             :weight ,s-maybe-bold))))
     `(paren-face-no-match
       ((,class (:foreground ,base02 :background ,red
                             :weight ,s-maybe-bold))))
;;;;; mingus
     `(mingus-directory-face ((,class (:foreground ,blue))))
     `(mingus-pausing-face ((,class (:foreground ,magenta))))
     `(mingus-playing-face ((,class (:foreground ,cyan))))
     `(mingus-playlist-face ((,class (:foreground ,cyan ))))
     `(mingus-song-file-face ((,class (:foreground ,yellow))))
     `(mingus-stopped-face ((,class (:foreground ,red))))
;;;;; mistty
     `(mistty-fringe-face ((,class (:foreground ,base01))))
;;;;; moccur
     `(moccur-current-line-face ((,class (:underline t))))
     `(moccur-edit-done-face ((,class
                               (:foreground ,base01
                                            :background ,base03
                                            :slant italic))))
     `(moccur-edit-face
       ((,class (:background ,yellow :foreground ,base03))))
     `(moccur-edit-file-face ((,class (:background ,base02))))
     `(moccur-edit-reject-face ((,class (:foreground ,red))))
     `(moccur-face ((,class (:background ,base02 :foreground ,base1
                                         :weight bold))))
     `(search-buffers-face ((,class (:background ,base02 :foreground ,base1
                                                 :weight bold))))
     `(search-buffers-header-face ((,class (:background ,base02 :foreground ,yellow
                                                        :weight bold))))
;;;;; mu4e
     `(mu4e-cited-1-face ((,class (:foreground ,green :slant italic :weight normal))))
     `(mu4e-cited-2-face ((,class (:foreground ,blue :slant italic :weight normal))))
     `(mu4e-cited-3-face ((,class (:foreground ,orange :slant italic :weight normal))))
     `(mu4e-cited-4-face ((,class (:foreground ,yellow :slant italic :weight normal))))
     `(mu4e-cited-5-face ((,class (:foreground ,cyan :slant italic :weight normal))))
     `(mu4e-cited-6-face ((,class (:foreground ,green :slant italic :weight normal))))
     `(mu4e-cited-7-face ((,class (:foreground ,blue :slant italic :weight normal))))
     `(mu4e-flagged-face ((,class (:foreground ,blue :weight normal))))
     `(mu4e-unread-face ((,class (:foreground ,green :weight normal))))
     `(mu4e-view-url-number-face ((,class (:foreground ,yellow :weight normal))))
     `(mu4e-warning-face ((,class (:foreground ,red :slant normal :weight bold))))
     `(mu4e-header-highlight-face
       ((,class (:extend t
                 :inherit unspecified
                 :foreground unspecified :background ,base02
                 :underline unspecified  :weight unspecified))))
     `(mu4e-view-contact-face ((,class (:foreground ,base0  :weight normal))))
     `(mu4e-view-header-key-face ((,class (:inherit message-header-name :weight normal))))
     `(mu4e-view-header-value-face ((,class (:foreground ,cyan :weight normal :slant normal))))
     `(mu4e-view-link-face ((,class (:inherit link))))
     `(mu4e-view-special-header-value-face ((,class (:foreground ,blue :weight normal :underline nil))))
;;;;; multiple-cursors
     `(mc/cursor-face ((,class (:inherit cursor :inverse-video nil))))
;;;;; mumamo
     `(mumamo-background-chunk-submode1 ((,class (:background ,base02))))
;;;;; nav
     `(nav-face-heading ((,class (:foreground ,yellow))))
     `(nav-face-button-num ((,class (:foreground ,cyan))))
     `(nav-face-dir ((,class (:foreground ,green))))
     `(nav-face-hdir ((,class (:foreground ,red))))
     `(nav-face-file ((,class (:foreground ,base0))))
     `(nav-face-hfile ((,class (:foreground ,red))))
;;;;; nav-flash
     ;; `(nav-flash-face ((,class (:background ,base02))))
     `(nav-flash-face ((,light-class (:foreground ,(solarized-color-blend yellow base1 0.2)
                                                  :background ,(solarized-color-blend yellow base03 0.2)))
                       (,dark-class (:foreground ,(solarized-color-blend cyan base1 0.1)
                                                 :background ,(solarized-color-blend cyan base03 0.3)))))
;;;;; navi2ch
     `(navi2ch-list-category-face ((,class (:foreground ,blue ))))
     `(navi2ch-list-add-board-name-face ((,class (:foreground ,yellow))))
     `(navi2ch-list-board-name-face ((,class (:foreground ,blue))))
     `(navi2ch-list-change-board-name-face ((,class (:foreground ,green :weight bold))))
     `(navi2ch-bm-unread-face ((,class (:foreground ,green))))
     `(navi2ch-bm-view-face ((,class (:foreground ,yellow))))
     `(navi2ch-bm-cache-face ((,class (:foreground ,blue))))
     `(navi2ch-bm-update-face ((,class (:foreground ,orange))))
     `(navi2ch-bm-down-face ((,class (:foreground ,base1))))
     `(navi2ch-bm-mark-face ((,class (:foreground ,red))))
     `(navi2ch-bm-new-unread-face ((,class (:foreground ,green))))
     `(navi2ch-bm-new-view-face ((,class (:foreground ,yellow))))
     `(navi2ch-bm-new-cache-face ((,class (:foreground ,blue))))
     `(navi2ch-bm-new-update-face ((,class (:foreground ,orange))))
     `(navi2ch-bm-new-mark-face ((,class (:foreground ,red))))
     `(navi2ch-bm-updated-unread-face ((,class (:foreground ,green))))
     `(navi2ch-bm-updated-view-face ((,class (:foreground ,yellow))))
     `(navi2ch-bm-updated-cache-face ((,class (:foreground ,blue))))
     `(navi2ch-bm-updated-update-face ((,class (:foreground ,orange))))
     `(navi2ch-bm-updated-navi2ch-bm-updated-mark-facemark-face ((,class (:foreground ,red))))
     `(navi2ch-bm-seen-unread-face ((,class (:foreground ,green))))
     `(navi2ch-bm-seen-view-face ((,class (:foreground ,yellow))))
     `(navi2ch-bm-seen-cache-face ((,class (:foreground ,blue))))
     `(navi2ch-bm-seen-update-face ((,class (:foreground ,orange))))
     `(navi2ch-bm-seen-mark-face ((,class (:foreground ,red))))
     `(navi2ch-article-header-face ((,class (:foreground ,base1))))
     `(navi2ch-article-header-contents-face ((,class (:foreground ,blue))))
     `(navi2ch-article-header-fusianasan-face ((,class (:foreground ,blue :underline t))))
     `(navi2ch-article-link-face ((,class (:weight bold))))
     `(navi2ch-article-url-face ((,class (:weight bold))))
     `(navi2ch-article-citation-face ((,class (:foreground ,yellow))))
     `(navi2ch-article-auto-decode-face ((,class (:foreground ,base03))))
     `(navi2ch-article-message-separator-face ((,class (:foreground ,green))))
     `(navi2ch-splash-screen-face ((,class (:foreground ,cyan))))
     `(navi2ch-message-link-face ((,class (:weight bold))))
     `(navi2ch-message-url-face ((,class (:weight bold))))
     `(navi2ch-message-citation-face ((,class (:foreground ,magenta))))
;;;;; neotree
     `(neo-banner-face ((,class (:foreground ,base01))))
     `(neo-header-face ((,class (:foreground ,blue))))
     `(neo-root-dir-face ((,class (:foreground ,base1 :weight bold))))
     `(neo-dir-link-face ((,class (:foreground ,blue))))
     `(neo-file-link-face ((,class (:foreground ,base0))))
     `(neo-expand-btn-face ((,class (:foreground ,base01))))
;;;;; notmuch
     `(notmuch-message-summary-face ((,class (:inherit highlight))))
     `(notmuch-search-date ((,class (:inherit default))))
     `(notmuch-search-count ((,class (:inherit default))))
     `(notmuch-search-subject ((,class (:inherit default))))
     `(notmuch-search-matching-authors ((,class (:inherit default))))
     `(notmuch-search-non-matching-authors ((,class (:inherit shadow))))
     `(notmuch-tag-face ((,class (:foreground ,yellow))))
     `(notmuch-tag-unread ((,class (:foreground ,magenta))))
     `(notmuch-search-flagged-face ((,class (:foreground ,blue))))
     `(notmuch-search-unread-face ((,class (:weight bold))))
     `(notmuch-tree-match-author-face ((,class (:foreground ,blue))))
     `(notmuch-tree-match-date-face ((,class (:foreground ,yellow))))
     `(notmuch-tree-match-tag-face ((,class (:foreground ,cyan))))
     `(notmuch-tree-no-match-face ((,class (:inherit font-lock-comment-face))))
;;;;; orderless
     `(orderless-match-face-0 ((,class (:foreground ,blue))))
     `(orderless-match-face-1 ((,class (:foreground ,magenta))))
     `(orderless-match-face-2 ((,class (:foreground ,yellow))))
     `(orderless-match-face-3 ((,class (:foreground ,green))))
;;;;; org-mode
     `(org-agenda-structure
       ((,class (:foreground ,base1 :background ,base02
                             :weight bold :slant normal :inverse-video nil :height ,solarized-height-plus-1
                             :underline nil
                             :box (:line-width 2 :color ,base03)))))
     `(org-agenda-calendar-event ((,class (:foreground ,base1))))
     `(org-agenda-calendar-sexp ((,class (:foreground ,base0 :slant italic))))
     `(org-agenda-date
       ((,class (:foreground ,base01 :background ,base03 :weight normal
                             :box (:line-width 2 :color ,base03)
                             :inverse-video nil :overline nil :slant normal :height 1.0))))
     `(org-agenda-date-weekend
       ((,class (:inherit org-agenda-date :inverse-video nil :background unspecified
                          :foreground ,base01 :weight unspecified
                          :underline nil :overline nil :box unspecified))))
     `(org-agenda-date-today
       ((,class (:inherit org-agenda-date :inverse-video t :weight bold
                          :underline unspecified :overline nil :box unspecified
                          :foreground ,blue :background ,base03))))
     `(org-agenda-done ((,class (:foreground ,base01 :slant italic))))
     `(org-archived ((,class (:foreground ,base01 :weight normal))))
     `(org-block ((,class nil)))
     `(org-block-begin-line ((,class (:inherit org-meta-line :underline t))))
     `(org-block-end-line ((,class (:inherit org-meta-line :overline t))))
     `(org-checkbox ((,class (:background ,base03 :foreground ,base0
                                          :box (:line-width 1 :style released-button)))))
     `(org-code ((,class (:foreground ,base01))))
     `(org-date ((,class (:foreground ,blue :underline t))))
     `(org-done ((,class (:weight bold :foreground ,green))))
     `(org-ellipsis ((,class (:foreground ,base01))))
     `(org-formula ((,class (:foreground ,yellow))))
     `(org-headline-done ((,class (:foreground ,green))))
     `(org-hide ((,class (:foreground ,base03))))
     `(org-level-1 ((,class (:inherit ,s-variable-pitch :foreground ,orange
                                      ,@(when solarized-scale-org-headlines
                                          (list :height solarized-height-plus-4))))))
     `(org-level-2 ((,class (:inherit ,s-variable-pitch :foreground ,green
                                      ,@(when solarized-scale-org-headlines
                                          (list :height solarized-height-plus-3))))))
     `(org-level-3 ((,class (:inherit ,s-variable-pitch :foreground ,blue
                                      ,@(when solarized-scale-org-headlines
                                          (list :height solarized-height-plus-2))))))
     `(org-level-4 ((,class (:inherit ,s-variable-pitch :foreground ,yellow
                                      ,@(when solarized-scale-org-headlines
                                          (list :height solarized-height-plus-1))))))
     `(org-level-5 ((,class (:inherit ,s-variable-pitch
                                      :foreground ,cyan))))
     `(org-level-6 ((,class (:inherit ,s-variable-pitch
                                      :foreground ,green))))
     `(org-level-7 ((,class (:inherit ,s-variable-pitch
                                      :foreground ,red))))
     `(org-level-8 ((,class (:inherit ,s-variable-pitch
                                      :foreground ,blue))))
     `(org-link ((,class (:inherit link))))
     `(org-meta-line ((,class (:foreground ,base01 :slant italic))))
     `(org-macro ((,class (:foreground ,s-base1))))
     `(org-sexp-date ((,class (:foreground ,violet))))
     `(org-scheduled ((,class (:foreground ,green))))
     `(org-scheduled-previously ((,class (:foreground ,cyan))))
     `(org-scheduled-today ((,class (:foreground ,blue :weight normal))))
     `(org-special-keyword ((,class (:foreground ,base01 :weight bold))))
     `(org-table ((,class (:foreground ,green))))
     `(org-tag ((,class (:weight bold))))
     `(org-time-grid ((,class (:foreground ,base01))))
     `(org-todo ((,class (:foreground ,cyan :weight bold))))
     `(org-upcoming-deadline ((,class (:foreground ,yellow  :weight normal :underline nil))))
     `(org-warning ((,class (:foreground ,orange :weight normal :underline nil))))
     ;; org-habit
     ;; (clear=blue, ready=green, alert=yellow, overdue=red. future=lower contrast)
     `(org-habit-clear-face ((,class (:background ,blue-lc :foreground ,blue-hc))))
     `(org-habit-clear-future-face ((,class (:background ,blue-lc))))
     `(org-habit-ready-face ((,class (:background ,green-lc :foreground ,green))))
     `(org-habit-ready-future-face ((,class (:background ,green-lc))))
     `(org-habit-alert-face ((,class (:background ,yellow :foreground ,yellow-lc))))
     `(org-habit-alert-future-face ((,class (:background ,yellow-lc))))
     `(org-habit-overdue-face ((,class (:background ,red :foreground ,red-lc))))
     `(org-habit-overdue-future-face ((,class (:background ,red-lc))))
     ;; latest additions
     `(org-agenda-dimmed-todo-face ((,class (:foreground ,base01))))
     `(org-agenda-restriction-lock ((,class (:background ,yellow))))
     `(org-clock-overlay ((,class (:background ,base02))))
     `(org-column ((,class (:background ,base02 :strike-through nil
                                        :underline nil :slant normal :weight normal :inherit default))))
     `(org-column-title ((,class (:background ,base02 :underline t :weight bold))))
     `(org-date-selected ((,class (:foreground ,red :inverse-video t))))
     `(org-document-info ((,class (:foreground ,base0))))
     `(org-document-title ((,class (:foreground ,base1  :weight bold :height ,solarized-height-plus-4))))
     `(org-drawer ((,class (:foreground ,cyan))))
     `(org-footnote ((,class (:foreground ,magenta :underline t))))
     `(org-latex-and-export-specials ((,class (:foreground ,orange))))
     `(org-mode-line-clock-overrun ((,class (:inherit mode-line :background ,red))))
     `(org-dispatcher-highlight ((,class (:background ,base02 :foreground ,yellow :weight bold))))
     `(org-headline-todo ((,class (:foreground ,cyan :weight bold))))
     `(org-latex-and-related ((,class (:foreground ,yellow-hc))))
     `(org-table-header ((,class (:inherit org-table :background ,base02 :foreground ,base1 :weight bold))))
     `(org-beamer-tag ((,class (:box (:line-width 1 :color ,base01)))))
;;;;; outline
     `(outline-1 ((,class (:inherit ,s-variable-pitch :foreground ,orange
                                    ,@(and solarized-scale-outline-headlines
                                           (list :height solarized-height-plus-4))))))
     `(outline-2 ((,class (:inherit ,s-variable-pitch :foreground ,green
                                    ,@(and solarized-scale-outline-headlines
                                           (list :height solarized-height-plus-3))))))
     `(outline-3 ((,class (:inherit ,s-variable-pitch :foreground ,blue
                                    ,@(and solarized-scale-outline-headlines
                                           (list :height solarized-height-plus-2))))))
     `(outline-4 ((,class (:inherit ,s-variable-pitch :foreground ,yellow
                                    ,@(when solarized-scale-outline-headlines
                                        (list :height solarized-height-plus-1))))))
     `(outline-5 ((,class (:inherit ,s-variable-pitch :foreground ,cyan))))
     `(outline-6 ((,class (:inherit ,s-variable-pitch :foreground ,green))))
     `(outline-7 ((,class (:inherit ,s-variable-pitch :foreground ,red))))
     `(outline-8 ((,class (:inherit ,s-variable-pitch :foreground ,blue))))
;;;;; outline-minor-faces
     `(outline-minor-0
       ((,class (:extend t
                 :weight bold
                 :background ,base02))))
     `(outline-minor-1
       ((,class (:extend t
                 :inherit (outline-minor-0 outline-1)
                 :background ,(solarized-color-blend base03 yellow .9)))))
;;;;; paren-face
     `(paren-face  ((,class (:foreground ,base01))))
;;;;; perspective
     `(persp-selected-face ((,class (:foreground ,yellow))))
;;;;; pophint
     `(pophint:tip-face ((,class (:background ,magenta :foreground ,base03))))
     `(pophint:match-face ((,class (:background ,blue :foreground ,base03))))
     `(pophint:pos-tip-face ((,class (:background ,base02 :foreground ,base0))))
;;;;; popup
     `(popup-face ((,class (:background ,base02 :foreground ,base0))))
     `(popup-isearch-match ((,class (:background ,yellow :foreground ,base03))))
     `(popup-menu-face ((,class (:background ,base02 :foreground ,base0))))
     `(popup-menu-mouse-face ((,class (:background ,blue :foreground ,base03))))
     `(popup-menu-selection-face ((,class (:background ,magenta :foreground ,base03))))
     `(popup-scroll-bar-background-face ((,class (:background ,base01))))
     `(popup-scroll-bar-foreground-face ((,class (:background ,base1))))
     `(popup-tip-face ((,class (:background ,base02 :foreground ,base0))))
;;;;; powerline
     `(powerline-active1 ((,class ,(if solarized-high-contrast-mode-line
                                       `(:background ,base00 :foreground ,base03)
                                     `(:background ,base03 :foreground ,base00)))))
     `(powerline-active2 ((,class ,(if solarized-high-contrast-mode-line
                                       `(:background ,base01 :foreground ,base03)
                                     `(:background ,base02 :foreground ,base00)))))
     `(powerline-inactive1 ((,class ,(if solarized-high-contrast-mode-line
                                         `(:background ,base03 :foreground ,base1)
                                       `(:background ,base02 :foreground ,base01)))))
     `(powerline-inactive2 ((,class ,(if solarized-high-contrast-mode-line
                                         `(:background ,base02 :foreground ,base1)
                                       `(:background ,base03 :foreground ,base01)))))
;;;;; pretty-mode
     `(pretty-mode-symbol-face  ((,class (:foreground ,yellow :weight normal))))
;;;;; prodigy
     `(prodigy-green-face ((,class (:foreground ,green))))
     `(prodigy-red-face ((,class (:foreground ,orange))))
     `(prodigy-yellow-face ((,class (:foreground ,yellow))))
     `(prodigy-line-face ((,class (:background ,base02))))
;;;;; rainbow-blocks
     `(rainbow-blocks-depth-1-face ((,class (:foreground ,cyan))))
     `(rainbow-blocks-depth-2-face ((,class (:foreground ,yellow))))
     `(rainbow-blocks-depth-3-face ((,class (:foreground ,blue))))
     `(rainbow-blocks-depth-4-face ((,class (:foreground ,violet))))
     `(rainbow-blocks-depth-5-face ((,class (:foreground ,green))))
     `(rainbow-blocks-depth-6-face ((,class (:foreground ,yellow))))
     `(rainbow-blocks-depth-7-face ((,class (:foreground ,blue))))
     `(rainbow-blocks-depth-8-face ((,class (:foreground ,violet))))
     `(rainbow-blocks-depth-9-face ((,class (:foreground ,green))))
     `(rainbow-blocks-unmatched-face ((,class (:foreground ,red))))
;;;;; rainbow-delimiters
     `(rainbow-delimiters-depth-1-face ((,class (:foreground ,cyan))))
     `(rainbow-delimiters-depth-2-face ((,class (:foreground ,yellow))))
     `(rainbow-delimiters-depth-3-face ((,class (:foreground ,blue))))
     `(rainbow-delimiters-depth-4-face ((,class (:foreground ,violet))))
     `(rainbow-delimiters-depth-5-face ((,class (:foreground ,green))))
     `(rainbow-delimiters-depth-6-face ((,class (:foreground ,yellow))))
     `(rainbow-delimiters-depth-7-face ((,class (:foreground ,blue))))
     `(rainbow-delimiters-depth-8-face ((,class (:foreground ,violet))))
     `(rainbow-delimiters-depth-9-face ((,class (:foreground ,green))))
     `(rainbow-delimiters-depth-10-face ((,class (:foreground ,yellow))))
     `(rainbow-delimiters-depth-11-face ((,class (:foreground ,blue))))
     `(rainbow-delimiters-depth-12-face ((,class (:foreground ,violet))))
     `(rainbow-delimiters-unmatched-face
       ((,class (:foreground ,base0 :background ,base03 :inverse-video t))))
;;;;; rpm-mode
     `(rpm-spec-dir-face ((,class (:foreground ,green))))
     `(rpm-spec-doc-face ((,class (:foreground ,green))))
     `(rpm-spec-ghost-face ((,class (:foreground ,red))))
     `(rpm-spec-macro-face ((,class (:foreground ,yellow))))
     `(rpm-spec-obsolete-tag-face ((,class (:foreground ,red))))
     `(rpm-spec-package-face ((,class (:foreground ,red))))
     `(rpm-spec-section-face ((,class (:foreground ,yellow))))
     `(rpm-spec-tag-face ((,class (:foreground ,blue))))
     `(rpm-spec-var-face ((,class (:foreground ,red))))
;;;;; rst-mode
     `(rst-level-1 ((,class (:inherit org-level-1))))
     `(rst-level-2 ((,class (:inherit org-level-2))))
     `(rst-level-3 ((,class (:inherit org-level-3))))
     `(rst-level-4 ((,class (:inherit org-level-4))))
     `(rst-level-5 ((,class (:inherit org-level-5))))
     `(rst-level-6 ((,class (:inherit org-level-6))))
;;;;; ruler-mode
     `(ruler-mode-default ((,class (:inherit default :foreground ,base01 :background ,base02))))
     `(ruler-mode-pad ((,class (:inherit ruler-mode-default :background ,base03))))
     `(ruler-mode-margins ((,class (:inherit ruler-mode-default :foreground ,base1))))
     `(ruler-mode-fringes ((,class (:inherit ruler-mode-default :foreground ,green))))
     `(ruler-mode-column-number ((,class (:inherit ruler-mode-default :foreground ,base0))))
     `(ruler-mode-fill-column ((,class (:inherit ruler-mode-default :foreground ,red))))
     `(ruler-mode-comment-column ((,class (:inherit ruler-mode-default :foreground ,green))))
     `(ruler-mode-goal-column ((,class (:inherit ruler-mode-default :foreground ,cyan))))
     `(ruler-mode-tab-stop ((,class (:inherit ruler-mode-default :foreground ,violet))))
     `(ruler-mode-current-column ((,class (:inherit ruler-mode-default :foreground ,yellow :weight bold))))
;;;;; selectrum-mode
     `(selectrum-current-candidate ((,class (:weight bold :background ,base02 :underline t))))
     `(selectrum-primary-highlight ((,class (:foreground ,yellow))))
     `(selectrum-secondary-highlight ((,class (:foreground ,blue))))
;;;;; sh-mode
     `(sh-quoted-exec ((,class (:foreground ,violet :weight bold))))
     `(sh-escaped-newline ((,class (:foreground ,yellow :weight bold))))
     `(sh-heredoc ((,class (:foreground ,yellow :weight bold))))
;;;;; show-paren
     `(show-paren-match
       ((,class (:foreground ,magenta :background unspecified
                             :weight ,s-maybe-bold))))
     `(show-paren-mismatch
       ((,class (:foreground ,base02 :background ,red
                             :weight ,s-maybe-bold))))
     `(blink-matching-paren-offscreen ((,class (:inherit show-paren-match))))
;;;;; skewer-mode
     `(skewer-error-face ((,class (:foreground ,orange :underline nil))))
     `(skewer-repl-log-face ((,class (:foreground ,violet))))
;;;;; slime
     `(slime-repl-inputed-output-face ((,class (:foreground ,red))))
;;;;; smart-mode-line
     ;; use (setq sml/theme nil) to enable Solarized for sml
     `(sml/filename ((,class (:foreground ,base1 :weight bold))))
     `(sml/prefix ((,class (:foreground unspecified))))
     `(sml/git ((,class (:foreground unspecified))))
     `(sml/process ((,class (:weight bold))))
     `(sml/sudo ((,class  (:foreground ,orange :weight bold))))
     `(sml/read-only ((,class (:foreground ,cyan))))
     `(sml/outside-modified ((,class (:foreground , cyan))))
     `(sml/modified ((,class (:foreground ,cyan))))
     `(sml/vc-edited ((,class (:foreground ,green))))
     `(sml/charging ((,class (:foreground ,base1))))
     `(sml/discharging ((,class (:foreground ,base1 :weight bold))))
;;;;; solaire
     `(solaire-default-face ((,class (:inherit default :background ,(solarized-color-blend base02 base03 0.5)))))
     `(solaire-minibuffer-face ((,class (:inherit default :background ,(solarized-color-blend base02 base03 0.5)))))
     `(solaire-line-number-face ((,class (:inherit (line-number solaire-default-face) :background ,(solarized-color-blend base02 base03 0.5)))))
     `(solaire-hl-line-face ((,class (:inherit hl-line :background ,(solarized-color-blend base02 base03 0.95)))))
     `(solaire-org-hide-face ((,class (:inherit org-hide :background ,(solarized-color-blend base02 base03 0.5)))))
     `(solaire-mode-line-face ((,class (:inherit default :background ,s-mode-line-bg))))
     `(solaire-mode-line-inactive-face ((,class (:inherit default :background ,s-mode-line-inactive-bg))))
;;;;; smartparens
     `(sp-pair-overlay-face ((,class (:background ,base02))))
     `(sp-wrap-overlay-face ((,class (:background ,base02))))
     `(sp-wrap-tag-overlay-face ((,class (:background ,base02))))
     `(sp-show-pair-enclosing ((,class (:inherit highlight))))
     `(sp-show-pair-match-face
       ((,class (:background unspecified :foreground ,magenta
                             :weight ,s-maybe-bold))))
     `(sp-show-pair-mismatch-face
       ((,class (:foreground ,base02 :background ,red
                             :weight ,s-maybe-bold))))
     `(sp-wrap-overlay-closing-pair ((,class (:foreground ,red :weight bold))))
     `(sp-wrap-overlay-opening-pair ((,class (:foreground ,green :weight bold))))
;;;;; spaceline
     `(spaceline-highlight-face ((,class (:foreground ,base1 :background ,yellow-lc))))
     `(spaceline-flycheck-error ((,class (:foreground ,red))))
     `(spaceline-flycheck-warning ((,class (:foreground ,yellow))))
     `(spaceline-flycheck-info ((,class (:foreground ,cyan))))
;;;;; speedbar
     `(speedbar-button-face ((,class (:inherit ,s-variable-pitch
                                               :foreground ,base01))))
     `(speedbar-directory-face ((,class (:inherit ,s-variable-pitch :foreground ,blue))))
     `(speedbar-file-face ((,class (:inherit ,s-variable-pitch :foreground ,base0))))
     `(speedbar-highlight-face ((,class (:inherit ,s-variable-pitch :background ,base02))))
     `(speedbar-selected-face ((,class (:inherit ,s-variable-pitch
                                                 :foreground ,yellow :underline t))))
     `(speedbar-separator-face ((,class (:inherit ,s-variable-pitch
                                                  :background ,blue :foreground ,base03
                                                  :overline ,cyan-lc))))
     `(speedbar-tag-face ((,class (:inherit ,s-variable-pitch :foreground ,green))))
;;;;; stripe-buffer
     `(stripe-highlight ((,class (:background ,base02))))
;;;;; structured-haskell
     `(shm-current-face ((,class (:background ,base02))))
     `(shm-quarantine-face ((,class (:background ,base01))))
;;;;; swiper
     `(swiper-line-face ((,class (:background ,base02))))
     `(swiper-match-face-1 ((,class (:weight bold :foreground ,base1))))
     `(swiper-match-face-2 ((,class (:weight bold :foreground ,yellow))))
     `(swiper-match-face-3 ((,class (:weight bold :foreground ,yellow))))
     `(swiper-match-face-4 ((,class (:weight bold :foreground ,yellow))))
;;;;; swoop
     `(swoop-face-header-format-line ((,class (:foreground ,yellow :weight bold
                                                           :height unspecified))))
     `(swoop-face-line-buffer-name ((,class (:background ,base02 :foreground ,base1
                                                         :weight bold :height unspecified))))
     `(swoop-face-line-number ((,class (:foreground ,base01))))
     `(swoop-face-target-line ((,class (:background ,base02 :foreground unspecified))))
     `(swoop-face-target-words ((,class (:background unspecified :foreground ,magenta))))
;;;;; sx (WIP)
     `(sx-custom-button ((,class (:background ,base02 :foreground ,base1
                                              :box (:line-width 2 :style released-button :height 0.9)))))
     `(sx-question-list-answers ((,class (:inherit sx-question-list-parent :foreground ,green :height 1.0))))
     `(sx-question-list-answers-accepted ((,class (:inherit sx-question-list-answers :weight bold :underline t))))
     `(sx-question-list-bounty ((,class (:foreground ,cyan))))
     `(sx-question-list-date ((,class (:inherit font-lock-comment-face))))
     `(sx-question-list-favorite ((,class (:inherit sx-question-list-score-upvoted))))
     `(sx-question-list-parent ((,class (:inherit default))))
     `(sx-question-list-read-question ((,class (:inherit sx-question-list-parent :height 1.0))))
     `(sx-question-list-score ((,class (:inherit sx-question-list-parent :foreground ,base01 :height 1.0))))
     `(sx-question-list-score-upvoted ((,class (:inherit sx-question-list-score :weight bold))))
     `(sx-question-list-unread-question ((,class (:inherit sx-question-list-read-question :weight bold))))
     `(sx-question-mode-accepted ((,class (:inherit sx-question-mode-title :foreground ,green :height 1.3))))
     `(sx-question-mode-closed ((,class (:inherit font-lock-warning-face :box 2))))
     `(sx-question-mode-closed-reason ((,class (:inherit sx-question-mode-title :box (:line-width 2 :color ,yellow)))))
     ;; TODO: sx-question-mode-content-faceexposes a general problem that's hard to deal with,
     ;; if base02 is used as bg some things are not visible enough.. It might be a good idea to
     ;; introduce yet another special color that goes a little furhter towards netural gray and
     ;; ensures readability as a bg for all solarized faces. If it's possible, that is.
     `(sx-question-mode-content-face ((,class (:background unspecified))))
     `(sx-question-mode-date ((,class (:inherit font-lock-string-face))))
     `(sx-question-mode-header ((,class (:inherit message-header-name :weight normal))))
     `(sx-question-mode-kbd-tag ((,class (:box (:line-width 3 :style released-button :color ,base02) :weight semibold :height 0.9))))
     `(sx-question-mode-score ((,class nil)))
     `(sx-question-mode-score-downvoted ((,class (:inherit (font-lock-warning-face sx-question-mode-score)))))
     `(sx-question-mode-score-upvoted ((,class (:inherit (font-lock-function-name-face sx-question-mode-score) :weight bold))))
     `(sx-question-mode-sub-sup-tag ((,class (:height 0.7))))
     `(sx-question-mode-title ((,class (:inherit default :weight bold))))
     `(sx-question-mode-title-comments ((,class (:inherit sx-question-mode-title))))
     `(sx-tag ((,class (:foreground ,base0))))
     `(sx-user-accept-rate ((,class nil)))
     `(sx-user-name ((,class (:inherit font-lock-builtin-face))))
     `(sx-user-reputation ((,class (:inherit font-lock-comment-face))))

;;;;; syslog-mode
     `(syslog-ip ((,class (:background unspecified
                                       :foreground ,green
                                       :underline nil
                                       :weight normal
                                       :slant normal))))
     `(syslog-hour ((,class (:background unspecified
                                         :foreground ,yellow))))
     `(syslog-error ((,class (:background unspecified
                                          :foreground ,orange
                                          :weight bold))))
     `(syslog-warn ((,class (:background unspecified
                                         :foreground ,yellow
                                         :weight bold))))
     `(syslog-info ((,class (:background unspecified
                                         :foreground ,blue
                                         :weight bold))))
     `(syslog-debug ((,class (:background unspecified
                                          :foreground ,cyan
                                          :weight bold))))
     `(syslog-su ((,class (:background unspecified
                                       :foreground ,violet
                                       :weight normal))))
;;;;;; headings
     `(sr-active-path-face ((,class (:background ,blue :foreground ,base03
                                                 :height ,solarized-height-plus-1  :weight bold))))
     `(sr-editing-path-face ((,class (:background ,yellow :foreground ,base03
                                                  :weight bold :height ,solarized-height-plus-1))))
     `(sr-highlight-path-face ((,class (:background ,green :foreground ,base03
                                                    :weight bold :height ,solarized-height-plus-1))))
     `(sr-passive-path-face ((,class (:background ,base01 :foreground ,base03
                                                  :weight bold :height ,solarized-height-plus-1))))
;;;;;; marked
     `(sr-marked-dir-face ((,class (:inherit dired-marked))))
     `(sr-marked-file-face ((,class (:inherit dired-marked))))
     `(sr-alt-marked-dir-face ((,class (:background ,magenta :foreground ,base03
                                                    :weight bold))))
     `(sr-alt-marked-file-face ((,class (:background ,magenta :foreground ,base03
                                                     :weight bold))))
;;;;;; fstat
     `(sr-directory-face ((,class (:inherit dired-directory :weight normal))))
     `(sr-symlink-directory-face ((,class (:inherit dired-directory
                                                    :slant italic :weight normal))))
     `(sr-symlink-face ((,class (:inherit dired-symlink :slant italic :weight normal))))
     `(sr-broken-link-face ((,class (:inherit dired-warning :slant italic :weight normal))))
;;;;;; file types
     `(sr-compressed-face ((,class (:foreground ,base0))))
     `(sr-encrypted-face ((,class (:foreground ,base0))))
     `(sr-log-face ((,class (:foreground ,base0))))
     `(sr-packaged-face ((,class (:foreground ,base0))))
     `(sr-html-face ((,class (:foreground ,base0))))
     `(sr-xml-face ((,class (:foreground ,base0))))
;;;;;; misc
     `(sr-clex-hotchar-face ((,class (:background ,red  :foreground ,base03
                                                  :weight bold))))
;;;;; tab-bar
     `(tab-bar ((t (:background ,base03 :foreground ,base0))))
     `(tab-bar-tab ((t (:background ,base03 :foreground ,base1))))
     `(tab-bar-tab-highlight ((,class (:background ,base02 :foreground ,base1 :underline t))))
     `(tab-bar-tab-inactive ((t (:background ,base02 :foreground ,base01))))
     `(tab-line-close-highlight ((,class (:foreground ,red))))
;;;;; tabbar
     `(tabbar-default ((,class (:foreground ,base0 :background ,base03))))
     `(tabbar-highlight ((,class (:underline t))))
     `(tabbar-button ((,class (:foreground ,base3 :background ,base03))))
     `(tabbar-button-highlight ((,class (:inherit 'tabbar-button :inverse-video t))))
     `(tabbar-modified ((,class (:inherit tabbar-button :foreground ,blue :weight light :slant italic))))
     `(tabbar-unselected ((,class (:inherit tabbar-default :background ,base02 :slant italic :underline nil :box (:line-width 1 :color ,base03)))))
     `(tabbar-unselected-modified ((,class (:inherit tabbar-modified :background ,base02 :underline nil :box (:line-width 1 :color ,base03)))))
     `(tabbar-selected ((,class (:inherit tabbar-default :foreground ,base3 :background ,base03 :weight bold :underline nil :box (:line-width 1 :color ,base03)))))
     `(tabbar-selected-modified ((,class (:inherit tabbar-selected :foreground ,blue :underline nil :box (:line-width 1 :color ,base03)))))
;;;;; tab-line
     `(tab-line ((t (:background ,base03 :foreground ,base0))))
     `(tab-line-highlight ((,class (:underline t))))
     `(tab-line-tab ((t (:background ,base03 :foreground ,base1))))
     `(tab-line-tab-current ((,class (:inherit tab-line-tab :underline nil))))
     `(tab-line-tab-inactive ((,class (:inherit tab-line-tab :background ,base02 :foreground ,base01))))
     `(tab-line-tab-inactive-alternate ((,class (:inherit tab-line-tab-inactive))))
     `(tab-line-tab-modified ((,class (:inherit tab-line-tab :foreground ,blue))))
;;;;; centaur-tabs
   `(centaur-tabs-default ((t (:background ,base03 :foreground ,base0 :box nil))))
   `(centaur-tabs-selected ((t (:background ,base03 :foreground ,base1 :box nil))))
   `(centaur-tabs-unselected ((t (:background ,base02 :foreground ,base01 :box nil))))
   `(centaur-tabs-selected-modified ((t (:background ,base03 :foreground ,orange :box nil))))
   `(centaur-tabs-unselected-modified ((t (:background ,base02 :foreground ,orange :box nil))))
   `(centaur-tabs-active-bar-face ((t (:background ,yellow :box nil))))
   `(centaur-tabs-modified-marker-selected ((t (:inherit 'centaur-tabs-selected-modified :foreground ,yellow :box nil))))
   `(centaur-tabs-modified-marker-unselected ((t (:inherit 'centaur-tabs-unselected-modified :foreground ,yellow :box nil))))
;;;;; table
     `(table-cell ((,class (:foreground ,base0 :background ,base02))))
;;;;; term
     `(term ((t ( :background ,base03 :foreground ,base0))))
     `(term-color-black ((t (:foreground ,base02 :background ,base02))))
     `(term-color-bright-black ((t (:foreground ,base01 :background ,base01))))
     `(term-color-red ((t (:foreground ,red :background ,red))))
     `(term-color-green ((t (:foreground ,green :background ,green))))
     `(term-color-yellow ((t (:foreground ,yellow :background ,yellow))))
     `(term-color-blue ((t (:foreground ,blue :background ,blue))))
     `(term-color-magenta ((t (:foreground ,magenta :background ,magenta))))
     `(term-color-cyan ((t (:foreground ,cyan :background ,cyan))))
     `(term-color-white ((t (:foreground ,base2 :background ,base2))))
;;;;; terraform-mode
     `(terraform-resource-name-face ((,class (:foreground ,green))))
     `(terraform-resource-type-face ((,class (:foreground ,yellow))))
     `(terraform-builtin-face ((,class (:inherit font-lock-builtin-face))))
;;;;; todotxt
     `(todotxt-priority-a-face ((,class (:foreground ,orange))))
     `(todotxt-priority-b-face ((,class (:foreground ,yellow))))
     `(todotxt-priority-c-face ((,class (:foreground ,violet))))
;;;;; tooltip
     ;; NOTE: This setting has no effect on the os widgets for me
     ;; zencoding uses this or setting x-gtk-use-system-tooltips nil
     `(tooltip ((,class (:background ,yellow-1bg :foreground ,yellow-1fg
                                       :inherit ,s-variable-pitch))))
;;;;; transient
     `(transient-heading             ((t (:foreground ,yellow  :weight bold))))
     `(transient-key                 ((t (:foreground ,base1   :weight bold))))
     `(transient-key-stay            ((t (:inherit transient-key :foreground ,green))))
     `(transient-key-return          ((t (:inherit transient-key :foreground ,cyan))))
     `(transient-key-exit            ((t (:inherit transient-key :foreground ,yellow))))
     `(transient-key-recurse         ((t (:inherit transient-key :foreground ,blue))))
     `(transient-key-stack           ((t (:inherit transient-key :foreground ,blue))))
     `(transient-key-noop            ((t (:inherit transient-key :foreground ,base01 :weight normal))))
     `(transient-higher-level        ((t (:box (:line-width (-1 . -1) :color ,s-line)))))
     `(transient-argument            ((t (:foreground ,cyan    :weight bold))))
     `(transient-value               ((t (:foreground ,cyan    :weight bold))))
     `(transient-inactive-argument   ((t (:foreground ,base01  :weight normal))))
     `(transient-inactive-value      ((t (:foreground ,base01  :weight normal))))
     `(transient-unreachable         ((t (:foreground ,base01  :weight normal))))
     `(transient-unreachable-key     ((t (:foreground ,base01  :weight normal))))
     `(transient-enabled-suffix      ((t (:foreground ,s-base3
                                                      :background ,green
                                                      :weight bold))))
     `(transient-disabled-suffix     ((t (:foreground ,s-base3
                                                      :background ,red
                                                      :weight bold))))
     `(transient-nonstandard-key
       ((t (:underline nil :background ,(solarized-color-blend yellow-l s-base3 0.2)))))
     `(transient-mismatched-key
       ((t (:underline nil :background ,(solarized-color-blend red-l s-base3 0.2)))))
     `(transient-separator           ((t (:extend t
                                                  :background ,s-line))))
     `(transient-amaranth ((,class (:foreground ,red))))
     `(transient-blue ((,class (:foreground ,blue))))
     `(transient-pink ((,class (:foreground ,magenta))))
     `(transient-purple ((,class (:foreground ,magenta))))
     `(transient-red ((,class (:foreground ,red))))
     `(transient-teal ((,class (:foreground ,cyan))))
;;;;; treemacs
     `(treemacs-fringe-indicator-face ((,class (:foreground ,base01))))
     `(treemacs-marked-file-face ((,class (:background ,base02 :foreground ,yellow :weight bold))))
     `(treemacs-on-success-pulse-face ((,class (:background ,green-1bg :extend t))))
     `(treemacs-on-failure-pulse-face ((,class (:background ,red-1bg :extend t))))
     `(treemacs-peek-mode-indicator-face ((,class (:background ,green))))


;;;;; tuareg
     `(tuareg-font-lock-governing-face ((,class (:foreground ,magenta :weight bold))))
     `(tuareg-font-lock-multistage-face ((,class (:foreground ,blue :background ,base02
                                                              :weight bold))))
     `(tuareg-font-lock-operator-face ((,class (:foreground ,base1))))
     `(tuareg-font-lock-error-face ((,class (:foreground ,yellow :background ,red
                                                         :weight bold))))
     `(tuareg-font-lock-interactive-output-face ((,class (:foreground ,cyan))))
     `(tuareg-font-lock-interactive-error-face ((,class (:foreground ,red))))
;;;;; undo-tree
     `(undo-tree-visualizer-default-face
       ((,class (:foreground ,base01 :background ,base03))))
     `(undo-tree-visualizer-unmodified-face ((,class (:foreground ,green))))
     `(undo-tree-visualizer-current-face ((,class (:foreground ,blue :inverse-video t))))
     `(undo-tree-visualizer-active-branch-face
       ((,class (:foreground ,base1 :background ,base03 :weight bold))))
     `(undo-tree-visualizer-register-face ((,class (:foreground ,yellow))))
;;;;; vertico
     `(vertico-current ((,class (:weight bold :background ,base02 :underline t))))
     `(vertico-group-title ((,class (:foreground ,base01 :weight bold))))
     `(vertico-group-separator ((,class (:foreground ,base01 :strike-through t))))
     `(vertico-multiline ((,class (:foreground ,base01))))
     `(vertico-quick1 ((,class (:foreground ,base03 :background ,blue :weight bold))))
     `(vertico-quick2 ((,class (:foreground ,base03 :background ,magenta :weight bold))))
;;;;; volatile highlights
     `(vhl/default-face ((,class (:background ,green-lc :foreground ,green-hc))))
;;;;; vundo
     `(vundo-node ((,class (:foreground ,base01))))
     `(vundo-stem ((,class (:foreground ,base01))))
     `(vundo-branch-stem ((,class (:foreground ,base00))))
     `(vundo-highlight ((,class (:foreground ,blue :weight bold))))
     `(vundo-saved ((,class (:foreground ,green))))
     `(vundo-last-saved ((,class (:foreground ,green :weight bold))))
     `(vundo-diff-highlight ((,class (:foreground ,orange :weight bold))))
;;;;; w3m
     `(w3m-anchor ((,class (:inherit link))))
     `(w3m-arrived-anchor ((,class (:inherit link-visited))))
     `(w3m-form ((,class (:background ,base03 :foreground ,base0))))
     `(w3m-header-line-location-title
       ((,class (:background ,base02 :foreground ,yellow))))
     `(w3m-header-line-location-content
       ((,class (:background ,base02 :foreground ,base0))))
     `(w3m-bold ((,class (:foreground ,base1 :weight bold))))
     `(w3m-image-anchor ((,class (:background ,base03 :foreground ,cyan :inherit link))))
     `(w3m-image ((,class (:background ,base03 :foreground ,cyan))))
     `(w3m-lnum-minibuffer-prompt ((,class (:foreground ,base1))))
     `(w3m-lnum-match ((,class (:background ,base02))))
     `(w3m-lnum ((,class (:underline nil :bold nil :foreground ,red))))
     `(w3m-session-select ((,class (:foreground ,base0))))
     `(w3m-session-selected ((,class (:foreground ,base1 :bold t :underline t))))
     `(w3m-tab-background ((,class (:background ,base03 :foreground ,base0))))
     `(w3m-tab-selected-background
       ((,class (:background ,base03 :foreground ,base0))))
     `(w3m-tab-mouse ((,class (:background ,base02 :foreground ,yellow))))
     `(w3m-tab-selected ((,class (:background ,base02 :foreground ,base1
                                              :bold t))))
     `(w3m-tab-unselected ((,class (:background ,base02 :foreground ,base0))))
     `(w3m-tab-selected-retrieving ((,class (:background ,base02 :foreground ,red))))
     `(w3m-tab-unselected-retrieving
       ((,class (:background ,base02 :foreground ,orange))))
     `(w3m-tab-unselected-unseen ((,class (:background ,base02 :foreground ,violet))))
;;;;; wanderlust
     `(wl-highlight-folder-few-face ((,class (:foreground ,red))))
     `(wl-highlight-folder-many-face ((,class (:foreground ,red))))
     `(wl-highlight-folder-path-face ((,class (:foreground ,orange))))
     `(wl-highlight-folder-unread-face ((,class (:foreground ,blue))))
     `(wl-highlight-folder-zero-face ((,class (:foreground ,base0))))
     `(wl-highlight-folder-unknown-face ((,class (:foreground ,blue))))
     `(wl-highlight-message-citation-header ((,class (:foreground ,red))))
     `(wl-highlight-message-cited-text-1 ((,class (:foreground ,red))))
     `(wl-highlight-message-cited-text-2 ((,class (:foreground ,green))))
     `(wl-highlight-message-cited-text-3 ((,class (:foreground ,blue))))
     `(wl-highlight-message-cited-text-4 ((,class (:foreground ,blue))))
     `(wl-highlight-message-header-contents-face ((,class (:foreground ,green))))
     `(wl-highlight-message-headers-face ((,class (:foreground ,red))))
     `(wl-highlight-message-important-header-contents ((,class (:foreground ,green))))
     `(wl-highlight-message-header-contents ((,class (:foreground ,green))))
     `(wl-highlight-message-important-header-contents2 ((,class (:foreground ,green))))
     `(wl-highlight-message-signature ((,class (:foreground ,green))))
     `(wl-highlight-message-unimportant-header-contents ((,class (:foreground ,base0))))
     `(wl-highlight-summary-answered-face ((,class (:foreground ,blue))))
     `(wl-highlight-summary-disposed-face ((,class (:foreground ,base0 :slant italic))))
     `(wl-highlight-summary-new-face ((,class (:foreground ,blue))))
     `(wl-highlight-summary-normal-face ((,class (:foreground ,base0))))
     `(wl-highlight-summary-thread-top-face ((,class (:foreground ,yellow))))
     `(wl-highlight-thread-indent-face ((,class (:foreground ,magenta))))
     `(wl-highlight-summary-refiled-face ((,class (:foreground ,base0))))
     `(wl-highlight-summary-displaying-face ((,class (:underline t :weight bold))))
;;;;; web-mode
     `(web-mode-builtin-face ((,class (:inherit font-lock-builtin-face))))
     `(web-mode-comment-face ((,class (:foreground ,base01))))
     `(web-mode-constant-face ((,class (:foreground ,blue :weight bold))))
     `(web-mode-current-element-highlight-face ((,class
                                                 (:underline unspecified :weight unspecified
                                                             :background ,base02))))
     `(web-mode-css-at-rule-face ((,class (:foreground ,violet :slant italic))))
     `(web-mode-css-pseudo-class-face ((,class (:foreground ,green :slant italic))))
     `(web-mode-doctype-face ((,class (:foreground ,base01
                                                   :slant italic :weight bold))))
     `(web-mode-folded-face ((,class (:underline t))))
     `(web-mode-function-name-face ((,class (:foreground ,blue))))
     `(web-mode-html-attr-name-face ((,class (:foreground ,blue :slant normal))))
     `(web-mode-html-attr-value-face ((,class (:foreground ,cyan :slant italic))))
     `(web-mode-html-tag-face ((,class (:foreground ,green))))
     `(web-mode-keyword-face ((,class (:foreground ,yellow :weight normal))))
     `(web-mode-preprocessor-face ((,class (:foreground ,yellow :slant normal :weight unspecified))))
     `(web-mode-string-face ((,class (:foreground ,cyan))))
     `(web-mode-type-face ((,class (:foreground ,yellow))))
     `(web-mode-variable-name-face ((,class (:foreground ,base0))))
     `(web-mode-warning-face ((,class (:inherit font-lock-warning-face))))
     `(web-mode-block-attr-name-face ((,class (:inherit web-mode-html-attr-name-face))))
     `(web-mode-block-attr-value-face ((,class (:inherit web-mode-html-attr-value-face))))
     `(web-mode-block-comment-face ((,class (:inherit web-mode-comment-face))))
     `(web-mode-block-control-face ((,class (:foreground ,base0))))
     `(web-mode-block-face ((,class (:background unspecified))))
     `(web-mode-block-string-face ((,class (:inherit web-mode-string-face))))
     `(web-mode-comment-keyword-face ((,class (:box 1 :weight bold))))
     `(web-mode-css-color-face ((,class (:inherit font-lock-builtin-face))))
     `(web-mode-css-function-face ((,class (:inherit font-lock-builtin-face))))
     `(web-mode-css-priority-face ((,class (:inherit font-lock-builtin-face))))
     `(web-mode-css-property-name-face ((,class (:inherit font-lock-variable-name-face))))
     `(web-mode-css-selector-face ((,class (:inherit font-lock-keyword-face))))
     `(web-mode-css-string-face ((,class (:inherit web-mode-string-face))))
     `(web-mode-javascript-string-face ((,class (:inherit web-mode-string-face))))
     `(web-mode-json-context-face ((,class (:foreground ,violet))))
     `(web-mode-json-key-face ((,class (:foreground ,violet))))
     `(web-mode-json-string-face ((,class (:inherit web-mode-string-face))))
     `(web-mode-param-name-face ((,class (:foreground ,base0))))
     `(web-mode-part-comment-face ((,class (:inherit web-mode-comment-face))))
     `(web-mode-part-face ((,class (:inherit web-mode-block-face))))
     `(web-mode-part-string-face ((,class (:inherit web-mode-string-face))))
     `(web-mode-symbol-face ((,class (:foreground ,yellow))))
     `(web-mode-whitespace-face ((,class (:background ,red))))
     `(web-mode-html-tag-bracket-face ((,class (:foreground ,base01))))
     `(web-mode-block-delimiter-face ((,class (:foreground ,base01 :bold t))))
     `(web-mode-css-comment-face ((,class (:inherit web-mode-comment-face))))
     `(web-mode-css-variable-face ((,class (:inherit web-mode-variable-name-face :slant italic))))
     `(web-mode-error-face ((,class (:background ,red))))
     `(web-mode-function-call-face ((,class (:inherit font-lock-function-name-face))))
     `(web-mode-html-attr-custom-face ((,class (:inherit web-mode-html-attr-name-face))))
     `(web-mode-html-attr-engine-face ((,class (:inherit web-mode-html-attr-custom-face))))
     `(web-mode-html-attr-equal-face ((,class (:inherit web-mode-html-attr-name-face))))
     `(web-mode-html-tag-custom-face ((,class (:inherit web-mode-html-tag-face))))
     `(web-mode-javascript-comment-face ((,class (:inherit web-mode-comment-face))))
     `(web-mode-json-comment-face ((,class (:inherit web-mode-comment-face))))
;;;;; weather-metno
     `(weather-metno-date ((,class (:foreground ,yellow :height ,solarized-height-plus-3))))
     `(weather-metno-date-range ((,class (:foreground ,blue))))
     `(weather-metno-entry ((,class (:foreground ,cyan))))
     `(weather-metno-footer ((,class (:inherit font-lock-comment-face))))
     `(weather-metno-header ((,class (:inherit header-line))))
;;;;; weechat
     `(weechat-error-face ((,class (:inherit error))))
     `(weechat-highlight-face ((,class (:foreground ,base0 :weight bold))))
     `(weechat-nick-self-face ((,class (:foreground ,base01 :weight unspecified))))
     `(weechat-prompt-face ((,class (:inherit minibuffer-prompt))))
     `(weechat-time-face ((,class (:foreground ,base01))))
;;;;; wgrep
     `(wgrep-delete-face ((,class (:background unspecified :foreground ,blue))))
     `(wgrep-done-face ((,class (:foreground ,green))))
     `(wgrep-face ((,class (:background unspecified :foreground ,blue))))
     `(wgrep-file-face ((,class (:background unspecified :foreground ,magenta))))
     `(wgrep-reject-face ((,class (:foreground ,red :weight unspecified))))
;;;;; which-func-mode
     `(which-func ((,class (:foreground ,green))))
;;;;; which-key-mode
     `(which-key-command-description-face ((,class (:foreground ,base0))))
     `(which-key-group-description-face ((,class (:foreground ,cyan))))
     `(which-key-key-face ((,class (:bold t))))
     `(which-key-separator-face ((,class (:foreground ,base01))))
     `(which-key-note-face ((,class (:foreground ,base01))))
     `(which-key-special-key-face ((,class (:foreground ,yellow :weight bold))))
     `(which-key-highlighted-command-face ((,class (:foreground ,blue :weight bold))))
     `(which-key-docstring-face ((,class (:foreground ,base01 :slant italic))))
     `(which-key-local-map-description-face ((,class (:foreground ,cyan))))
;;;;; whitespace-mode
     `(whitespace-space ((,class (:background unspecified :foreground ,base01
                                              :inverse-video unspecified :slant italic))))
     `(whitespace-hspace ((,class (:background unspecified :foreground ,base1
                                               :inverse-video unspecified))))
     `(whitespace-tab ((,class (:background unspecified :foreground ,red
                                            :inverse-video t))))
     `(whitespace-newline ((,class(:background unspecified :foreground ,base01
                                               :inverse-video unspecified))))
     `(whitespace-trailing ((,class (:background unspecified :foreground ,orange-lc
                                                 :inverse-video t))))
     `(whitespace-line ((,class (:background unspecified :foreground ,magenta
                                             :inverse-video unspecified))))
     `(whitespace-space-before-tab ((,class (:background ,red-lc :foreground unspecified
                                                         :inverse-video unspecified))))
     `(whitespace-indentation ((,class (:background unspecified :foreground ,yellow
                                                    :inverse-video unspecified :weight bold))))
     `(whitespace-empty ((,class (:background unspecified :foreground ,red-lc
                                              :inverse-video t))))
     `(whitespace-space-after-tab ((,class (:background unspecified :foreground ,orange
                                                        :inverse-video t :weight bold))))
     `(whitespace-missing-newline-at-eof ((,class (:foreground ,base03 :background ,yellow))))
     `(whitespace-big-indent ((,class (:foreground ,orange :background ,base02))))
;;;;; window-divider-mode
     `(window-divider ((,class (:foreground ,s-mode-line-bg))))
     `(window-divider-first-pixel ((,class (:foreground ,s-mode-line-bg))))
     `(window-divider-last-pixel ((,class (:foreground ,s-mode-line-bg))))
;;;;; window-number-mode
     `(window-number-face ((,class (:foreground ,green))))
;;;;; window-tool-bar-mode
     `(window-tool-bar-button ((,class (:inherit tab-line))) )
     `(window-tool-bar-button-hover ((,class (:background ,base02 :foreground ,base1))))
     `(window-tool-bar-button-disabled ((,class (:background ,red-1bg :foreground ,base0))))
     `(window-tool-bar-button-checked ((,class (:foreground ,base0 :background ,base02
                                                :box (:line-width -1 :style pressed-button)))))
     `(window-tool-bar-button-checked-hover ((,class (:foreground ,base0 :background ,base02
                                                      :box (:line-width -1 :style pressed-button)))))
;;;;; woman
     `(woman-bold ((,class (:inherit Man-overstrike))))
     `(woman-italic ((,class (:inherit Man-underline))))
;;;;; yascroll
     `(yascroll:thumb-text-area
       ((,class (:foreground ,base01 :background ,base01))))
     `(yascroll:thumb-fringe
       ((,class (:foreground ,base01 :background ,base01))))
;;;;; yasnippet
     `(yas-field-highlight-face ((,class (:inherit secondary-selection))))
;;;;; zencoding
     `(zencoding-preview-input ((,class (:background ,base02 :box ,base1))))
;;;;; ztree
     `(ztreep-arrow-face ((,class (:foreground ,base01))))
     `(ztreep-diff-header-face ((,class (:foreground ,base01 :weight bold :height 1.2))))
     `(ztreep-diff-header-small-face ((,class (:foreground ,base01 :weight bold))))
     `(ztreep-diff-model-add-face ((,class (:foreground ,blue))))
     `(ztreep-diff-model-diff-face ((,class (:foreground ,red))))
     `(ztreep-diff-model-normal-face ((,class (:foreground ,base0))))
     `(ztreep-expand-sign-face ((,class (:foreground ,base01))))
     `(ztreep-header-face ((,class (:foreground ,base01 :weight bold :height 1.2))))
     `(ztreep-leaf-face ((,class (:foreground  ,base0))))
     `(ztreep-node-face ((,class (:foreground ,blue)))))
;;; Theme Variables
    (custom-theme-set-variables
     theme-name
;;;;; ansi-colors
     `(ansi-color-names-vector
       [,base02 ,red ,green ,yellow ,blue ,magenta ,cyan ,base00])
;;;;; compilation
     `(compilation-message-face 'default)
;;;;; cua
     `(cua-normal-cursor-color ,base0)
     `(cua-read-only-cursor-color ,green)
     `(cua-global-mark-cursor-color ,cyan)
     `(cua-overwrite-cursor-color ,yellow)
;;;;; fill-column-indicator
     `(fci-rule-color ,base02)
;;;;; nrepl-client
     `(nrepl-message-colors
       '(,red ,orange ,yellow ,green-d ,green-l
              ,blue-d ,cyan ,magenta ,violet))
;;;;; highlight-changes
     `(highlight-changes-colors '(,magenta ,violet))
;;;;; highlight-parentheses
     `(hl-paren-colors '(,cyan ,yellow ,blue ,violet ,green))
;;;;; highlight-symbol
     `(highlight-symbol-foreground-color ,base1)
     `(highlight-symbol-colors
       '(,@(mapcar
            (lambda (color) (solarized-color-blend color base03 0.25))
            `(,yellow ,cyan ,red ,violet ,green ,orange ,blue))))
;;;;; highlight-tail
     `(highlight-tail-colors
       '((,base02 . 0) (,green-lc . 20) (,cyan-lc . 30) (,blue-lc . 50)
         (,yellow-lc . 60) (,orange-lc . 70) (,magenta-lc . 85) (,base02 . 100)))
;;;;; hl-anything
     `(hl-fg-colors '(,base03 ,base03 ,base03 ,base03 ,base03 ,base03
                              ,base03 ,base03))
     `(hl-bg-colors '(,yellow-lc ,orange-lc ,red-lc ,magenta-lc
                                 ,violet-lc ,blue-lc ,cyan-lc ,green-lc))
;;;;; lsp-mode
     `(lsp-diagnostics-attributes
       '((unnecessary :foreground ,base01)
         (deprecated :strike-through t)))
;;;;; lsp-ui
     `(lsp-ui-doc-border ,base1)
     `(lsp-ui-imenu-colors '(,cyan ,blue ,green))
;;;;; pos-tip
     `(pos-tip-foreground-color ,base1)
     `(pos-tip-background-color ,base02)
;;;;; smartrep
     `(smartrep-mode-line-active-bg (solarized-color-blend ,green ,s-mode-line-bg 0.2))
;;;;; vc
     `(vc-annotate-background-mode nil)
     `(vc-annotate-color-map
       '((20 . ,red)
         (40 . ,(solarized-color-blend yellow red (/ 2.0 4)))
         (60 . ,(solarized-color-blend yellow red (/ 3.0 4)))
         (80 . ,yellow)
         (100 . ,(solarized-color-blend green yellow (/ 2.0 6)))
         (120 . ,(solarized-color-blend green yellow (/ 3.0 6)))
         (140 . ,(solarized-color-blend green yellow (/ 4.0 6)))
         (160 . ,(solarized-color-blend green yellow (/ 5.0 6)))
         (180 . ,green)
         (200 . ,(solarized-color-blend cyan green (/ 2.0 6)))
         (220 . ,(solarized-color-blend cyan green (/ 3.0 6)))
         (240 . ,(solarized-color-blend cyan green (/ 4.0 6)))
         (260 . ,(solarized-color-blend cyan green (/ 5.0 6)))
         (280 . ,cyan)
         (300 . ,(solarized-color-blend blue cyan (/ 2.0 5)))
         (320 . ,(solarized-color-blend blue cyan (/ 3.0 5)))
         (340 . ,(solarized-color-blend blue cyan (/ 4.0 5)))
         (360 . ,blue)))
     `(vc-annotate-very-old-color nil)
     `(vc-annotate-background nil)
;;;;; weechat
     `(weechat-color-list
       '(unspecified ,base03 ,base02
                     ,red-d ,red
                     ,green-d ,green
                     ,yellow-d ,yellow
                     ,blue-d ,blue
                     ,magenta-d ,magenta
                     ,cyan-d ,cyan
                     ,base0 ,base00))
;;;;; xterm-color
     `(xterm-color-names [,base02 ,red ,green ,yellow
                                  ,blue ,magenta ,cyan ,base2])
     `(xterm-color-names-bright [,base03 ,orange ,base01 ,base00
                                         ,base0 ,violet ,base1 ,base3]))))

(provide 'solarized-faces)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; solarized-faces.el ends here
