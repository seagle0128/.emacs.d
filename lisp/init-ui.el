;; init-ui.el --- Better lookings and appearances.	-*- lexical-binding: t -*-

;; Copyright (C) 2006-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; URL: https://github.com/seagle0128/.emacs.d

;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.
;;

;;; Commentary:
;;
;; Visual (UI) configurations for better lookings and appearances.
;;

;;; Code:

(eval-when-compile
  (require 'init-const)
  (require 'init-custom))

;; Optimization
(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

(setq fast-but-imprecise-scrolling t)
(setq redisplay-skip-fontification-on-input t)

;; Disable Bidirectional Text Scanning
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; Inhibit resizing frame
(setq frame-inhibit-implied-resize t
      frame-resize-pixelwise t)

;; Initial frame
(setq initial-frame-alist '((top . 0.5)
                            (left . 0.5)
                            (width . 0.7)
                            (height . 0.85)
                            (fullscreen)))

;; Logo
(setq fancy-splash-image centaur-logo)

;; Title
(setq frame-title-format '("Centaur Emacs - %b")
      icon-title-format frame-title-format)

(when (or sys/mac-ns-p sys/mac-port-p)
  (add-hook 'server-after-make-frame-hook
            (lambda ()
              (if (display-graphic-p)
                  (menu-bar-mode 1)
                (menu-bar-mode -1))))

  (defun refresh-ns-appearance ()
    "Safely refresh frame parameter `ns-appearance' to match background mode."
    (interactive)
    (let ((bg (frame-parameter nil 'background-mode)))
      (set-frame-parameter nil 'ns-appearance bg)
      (setf (alist-get 'ns-appearance default-frame-alist) bg)))

  ;; Hook up appearance refresh to theme changes
  (add-hook 'after-load-theme-hook #'refresh-ns-appearance)

  (with-eval-after-load 'auto-dark
    (dolist (hook '(auto-dark-dark-mode-hook auto-dark-light-mode-hook))
      (add-hook hook #'refresh-ns-appearance))))

;; Theme
(if (centaur-compatible-theme-p centaur-theme)
    ;; Excellent themes
    (use-package doom-themes
      :functions (centaur-compatible-theme-p
                  centaur-load-theme
                  doom-themes-visual-bell-config
                  refresh-ns-appearance)
      :init (centaur-load-theme centaur-theme t)
      :config (doom-themes-visual-bell-config))
  (progn
    (message "The current theme `%s' may be incompatible" centaur-theme)
    (centaur-load-theme centaur-theme t)))

;; Make certain buffers grossly incandescent
(use-package solaire-mode
  :commands solaire-global-mode
  :init (solaire-global-mode 1)
  :config (add-to-list 'solaire-mode-remap-alist
                       '(ghostel-default . solaire-default-face)))

;; Mode-line
(use-package doom-modeline
  :custom
  (doom-modeline-icon centaur-icon)
  (doom-modeline-minor-modes t)
  (doom-modeline-project-name nil)
  :hook after-init
  :bind (:map doom-modeline-mode-map
         ("C-<f6>" . doom-modeline-hydra/body))
  :pretty-hydra
  ((:title (pretty-hydra-title "Mode Line" 'sucicon "nf-custom-emacs" :face 'nerd-icons-purple)
    :color amaranth :quit-key ("q" "C-g"))
   ("Icon"
    (("i e" (setq doom-modeline-icon (not doom-modeline-icon))
      "enable icons" :toggle doom-modeline-icon)
     ("i u" (setq doom-modeline-unicode-fallback (not doom-modeline-unicode-fallback))
      "unicode fallback" :toggle doom-modeline-unicode-fallback)
     ("i m" (setq doom-modeline-major-mode-icon (not doom-modeline-major-mode-icon))
      "major mode" :toggle doom-modeline-major-mode-icon)
     ("i c" (setq doom-modeline-major-mode-color-icon (not doom-modeline-major-mode-color-icon))
      "colorful major mode" :toggle doom-modeline-major-mode-color-icon)
     ("i o" (setq doom-modeline-buffer-modification-icon (not doom-modeline-buffer-modification-icon))
      "modification" :toggle doom-modeline-buffer-modification-icon)
     ("i s" (setq doom-modeline-buffer-state-icon (not doom-modeline-buffer-state-icon))
      "buffer state" :toggle doom-modeline-buffer-state-icon)
     ("i l" (setq doom-modeline-lsp-icon (not doom-modeline-lsp-icon))
      "lsp" :toggle doom-modeline-lsp-icon)
     ("i t" (setq doom-modeline-time-icon (not doom-modeline-time-icon))
      "time" :toggle doom-modeline-time-icon)
     ("i V" (setq doom-modeline-modal-modern-icon (not doom-modeline-modal-modern-icon))
      "modern modal" :toggle doom-modeline-modal-modern-icon)
     ("i v" (setq doom-modeline-modal-icon (not doom-modeline-modal-icon))
      "modal" :toggle doom-modeline-modal-icon))
    "Segment"
    (("g h" (setq doom-modeline-hud (not doom-modeline-hud))
      "hud" :toggle doom-modeline-hud)
     ("g m" (setq doom-modeline-minor-modes (not doom-modeline-minor-modes))
      "minor modes" :toggle doom-modeline-minor-modes)
     ("g C" (setq doom-modeline-enable-code-point (not doom-modeline-enable-code-point))
      "code point" :toggle doom-modeline-enable-code-point)
     ("g c" (setq doom-modeline-enable-word-count (not doom-modeline-enable-word-count))
      "word count" :toggle doom-modeline-enable-word-count)
     ("g e" (setq doom-modeline-buffer-encoding (not doom-modeline-buffer-encoding))
      "encoding" :toggle doom-modeline-buffer-encoding)
     ("g i" (setq doom-modeline-indent-info (not doom-modeline-indent-info))
      "indent" :toggle doom-modeline-indent-info)
     ("g j" (setq doom-modeline-jupyter (not doom-modeline-jupyter))
      "indent" :toggle doom-modeline-jupyter)
     ("g x" (setq doom-modeline-display-misc-in-all-mode-lines (not doom-modeline-display-misc-in-all-mode-lines))
      "misc info" :toggle doom-modeline-display-misc-in-all-mode-lines)
     ("g l" (setq doom-modeline-lsp (not doom-modeline-lsp))
      "lsp" :toggle doom-modeline-lsp)
     ("g L" (setq doom-modeline-lsp-progress (not doom-modeline-lsp-progress))
      "lsp process" :toggle doom-modeline-lsp-progress)
     ("g m" (setq doom-modeline-modal (not doom-modeline-modal))
      "modal" :toggle doom-modeline-modal)
     ("g p" (setq doom-modeline-project-name (not doom-modeline-project-name))
      "project" :toggle doom-modeline-project-name)
     ("g P" (setq doom-modeline-persp-name (not doom-modeline-persp-name))
      "perspective" :toggle doom-modeline-persp-name)
     ("g w" (setq doom-modeline-workspace-name (not doom-modeline-workspace-name))
      "workspace" :toggle doom-modeline-workspace-name)
     ("g s" (setq doom-modeline-spell (not doom-modeline-spell))
      "spell" :toggle doom-modeline-spell)
     ("g b" (setq doom-modeline-battery (not doom-modeline-battery))
      "battery" :toggle doom-modeline-battery)
     ("g g" (setq doom-modeline-github (not doom-modeline-github))
      "github" :toggle doom-modeline-github)
     ("g n" (setq doom-modeline-gnus (not doom-modeline-gnus))
      "gnus" :toggle doom-modeline-gnus)
     ("g u" (setq doom-modeline-mu4e (not doom-modeline-mu4e))
      "mu4e" :toggle doom-modeline-mu4e)
     ("g r" (setq doom-modeline-irc (not doom-modeline-irc))
      "irc" :toggle doom-modeline-irc)
     ("g R" (setq doom-modeline-irc-buffers (not doom-modeline-irc-buffers))
      "irc buffers" :toggle doom-modeline-irc-buffers)
     ("g t" (setq doom-modeline-time (not doom-modeline-time))
      "time" :toggle doom-modeline-time)
     ("g v" (setq doom-modeline-env-version (not doom-modeline-env-version))
      "version" :toggle doom-modeline-env-version))
    "Style"
    (("y a" (setq doom-modeline-buffer-file-name-style 'auto)
      "auto"
      :toggle (eq doom-modeline-buffer-file-name-style 'auto))
     ("y b" (setq doom-modeline-buffer-file-name-style 'buffer-name)
      "buffer name"
      :toggle (eq doom-modeline-buffer-file-name-style 'buffer-name))
     ("y f" (setq doom-modeline-buffer-file-name-style 'file-name)
      "file name"
      :toggle (eq doom-modeline-buffer-file-name-style 'file-name))
     ("y p" (setq doom-modeline-buffer-file-name-style 'file-name-with-project)
      "file name with project"
      :toggle (eq doom-modeline-buffer-file-name-style 'file-name-with-project))
     ("y tu" (setq doom-modeline-buffer-file-name-style 'truncate-upto-project)
      "truncate upto project"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-upto-project))
     ("y tf" (setq doom-modeline-buffer-file-name-style 'truncate-from-project)
      "truncate from project"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-from-project))
     ("y tw" (setq doom-modeline-buffer-file-name-style 'truncate-with-project)
      "truncate with project"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-with-project))
     ("y te" (setq doom-modeline-buffer-file-name-style 'truncate-except-project)
      "truncate except project"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-except-project))
     ("y tr" (setq doom-modeline-buffer-file-name-style 'truncate-upto-root)
      "truncate upto root"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-upto-root))
     ("y ta" (setq doom-modeline-buffer-file-name-style 'truncate-all)
      "truncate all"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-all))
     ("y tn" (setq doom-modeline-buffer-file-name-style 'truncate-nil)
      "truncate none"
      :toggle (eq doom-modeline-buffer-file-name-style 'truncate-nil))
     ("y rf" (setq doom-modeline-buffer-file-name-style 'relative-from-project)
      "relative from project"
      :toggle (eq doom-modeline-buffer-file-name-style 'relative-from-project))
     ("y rt" (setq doom-modeline-buffer-file-name-style 'relative-to-project)
      "relative to project"
      :toggle (eq doom-modeline-buffer-file-name-style 'relative-to-project)))
    "Check"
    (("c a" (setq doom-modeline-check 'auto)
      "auto" :toggle (eq doom-modeline-check 'auto))
     ("c f" (setq doom-modeline-check 'full)
      "full" :toggle (eq doom-modeline-check 'full))
     ("c s" (setq doom-modeline-check 'simple)
      "simple" :toggle (eq doom-modeline-check 'simple))
     ("c d" (setq doom-modeline-check nil)
      "disable" :toggle (eq doom-modeline-check nil)))
    "Project"
    (("p a" (setq doom-modeline-project-detection 'auto)
      "auto" :toggle (eq doom-modeline-project-detection 'auto))
     ("p f" (setq doom-modeline-project-detection 'ffip)
      "ffip" :toggle (eq doom-modeline-project-detection 'ffip))
     ("p i" (setq doom-modeline-project-detection 'projectile)
      "projectile" :toggle (eq doom-modeline-project-detection 'projectile))
     ("p p" (setq doom-modeline-project-detection 'project)
      "project" :toggle (eq doom-modeline-project-detection 'project))
     ("p d" (setq doom-modeline-project-detection nil)
      "disable" :toggle (eq doom-modeline-project-detection nil)))
    "Misc"
    (("x n" (progn
              (message "Fetching GitHub notifications...")
              (run-with-timer 300 nil #'doom-modeline--github-fetch-notifications)
              (browse-url "https://github.com/notifications"))
      "github notifications" :exit t)
     ("x e" (and (bound-and-true-p flymake-mode)
                 (flymake-show-diagnostics-buffer))
      "list errors" :exit t)
     ("x p" (if (bound-and-true-p grip-mode)
                (grip-browse-preview)
              (message "Not in preview"))
      "browse preview" :exit t)
     ("x i" (set-from-minibuffer 'doom-modeline-number-limit)
      "set notification limit" :exit t)
     ("x w" (set-from-minibuffer 'doom-modeline-window-width-limit)
      "set window width limit" :exit t)
     ("x h" (set-from-minibuffer 'doom-modeline-height)
      "set height" :exit t)
     ("x b" (set-from-minibuffer 'doom-modeline-bar-width)
      "set bar width" :exit t)
     ("x u" (set-from-minibuffer 'doom-modeline-hud-width)
      "set hud width" :exit t)
     ("x g" (set-from-minibuffer 'doom-modeline-github-interval)
      "set github interval" :exit t)
     ("x p" (set-from-minibuffer 'doom-modeline-project-name)
      "set project name" :exit t)
     ("x n" (set-from-minibuffer 'doom-modeline-gnus-timer)
      "set gnus interval" :exit t)))))

;; Hide mode-line in some modes
(if (fboundp 'mode-line-invisible-mode)
    ;; Built into Emacs 31+
    (use-package mode-line-invisible
      :ensure nil
      :hook ((eshell-mode
              ghostel-mode shell-mode term-mode
              embark-collect-mode pdf-annot-list-mode)))
  ;; Fall back to the hide-mode-line package
  (use-package hide-mode-line
    :hook ((eshell-mode
            ghostel-mode shell-mode term-mode
            embark-collect-mode pdf-annot-list-mode))))

;; Hide minor-modes lighters
(if (boundp 'mode-line-collapse-minor-modes)
    ;; Built into Emacs 31+
    (setq mode-line-collapse-minor-modes '(not markdown-ts-code-block-in-context-mode
                                               markdown-ts-in-table-mode))
  ;; A minor-mode menu for mode-line
  (use-package minions
    :custom (minions-prominent-modes '(markdown-ts-code-block-in-context-mode
                                       markdown-ts-in-table-mode))
    :hook after-init))

;; Icons
(use-package nerd-icons
  :commands nerd-icons-install-fonts
  :functions font-available-p
  :config
  ;; Install nerd fonts automatically ONLY in GUI
  ;; On macOS, use "brew install font-symbols-only-nerd-font"
  (when (and (display-graphic-p)
             (not (font-available-p nerd-icons-font-family)))
    (if sys/win32p
        (message "Please run `nerd-icons-install-fonts' to download and install fonts manually!")
      (nerd-icons-install-fonts t))))

;; Show line numbers
(use-package display-line-numbers
  :ensure nil
  :hook ((prog-mode
          conf-mode toml-ts-mode
          yaml-mode yaml-ts-mode)
         . display-line-numbers-mode)
  :init (setq display-line-numbers-width-start t))

;; Suppress GUI features
(setq use-file-dialog nil
      use-dialog-box nil
      inhibit-startup-screen t
      inhibit-startup-echo-area-message user-login-name
      inhibit-default-init t
      initial-scratch-message nil)
(unless (daemonp)
  (advice-add #'display-startup-echo-area-message :override #'ignore))

;; Display dividers between windows
(setq window-divider-default-places t
      window-divider-default-bottom-width 1
      window-divider-default-right-width 1)
(add-hook 'window-setup-hook #'window-divider-mode)

;; Easily adjust the font size in all frames
(use-package default-text-scale
  :hook (after-init . default-text-scale-mode)
  :bind (:map default-text-scale-mode-map
         ("s-="   . default-text-scale-increase)
         ("s--"   . default-text-scale-decrease)
         ("s-0"   . default-text-scale-reset)
         ("C-s-=" . default-text-scale-increase)
         ("C-s--" . default-text-scale-decrease)
         ("C-s-0" . default-text-scale-reset)))

;; Display time
(use-package time
  :init (setq display-time-default-load-average nil
              display-time-format "%H:%M"))

;; Scrolling
;; Scroll one line at a time (less "jumpy" than defaults)
(setq hscroll-step 1
      hscroll-margin 2
      scroll-step 1
      scroll-margin 0
      scroll-conservatively 100000
      scroll-preserve-screen-position t
      auto-window-vscroll nil
      ;; mouse
      mouse-wheel-scroll-amount-horizontal 1
      mouse-wheel-progressive-speed nil)

;; Smooth Scroll
(when emacs/>=29p
  (use-package ultra-scroll
    :custom
    (scroll-conservatively 3)
    (scroll-margin 0)
    :hook window-setup))

;; Use fixed pitch where it's sensible
(use-package mixed-pitch)

;; Display ugly ^L page breaks as tidy horizontal lines
(use-package page-break-lines
  :hook (after-init . global-page-break-lines-mode)
  :config (dolist (mode '(dashboard-mode emacs-news-mode))
            (add-to-list 'page-break-lines-modes mode)))

;; Display transient in the child frame
(use-package transient-posframe
  :functions childframe-completion-workable-p
  :commands transient-posframe-mode
  :custom
  (transient-mode-line-format nil)
  (transient-posframe-border-width posframe-border-width)
  (transient-posframe-parameters '((left-fringe . 8) (right-fringe . 8)))
  (transient-posframe-poshandler #'posframe-poshandler-frame-center)
  :custom-face
  (transient-posframe-border ((t (:inherit posframe-border :background unspecified))))
  :hook ((after-init server-after-make-frame)
         .
         (lambda ()
           "Display transient in the child frame if applicable."
           (if (childframe-completion-workable-p)
               (transient-posframe-mode 1)
             (transient-posframe-mode -1)))))

;; For macOS
(with-no-warnings
  (when sys/macp
    ;; Render thinner fonts
    (setq ns-use-thin-smoothing t)
    ;; Don't open a file in a new frame
    (setq ns-pop-up-frames nil)))

;; Ligatures support
(unless centaur-prettify-symbols-alist
  (use-package composite
    :ensure nil
    :init (defvar composition-ligature-table (make-char-table nil))
    :hook ((prog-mode
            conf-mode nxml-mode markdown-mode markdown-ts-mode help-mode
            eshell-mode ghostel-mode shell-mode term-mode)
           .
           (lambda ()
             (setq-local composition-function-table composition-ligature-table)))
    :config
    ;; support ligatures, some toned down to prevent hang
    (let ((alist
           '((33  . ".\\(?:\\(==\\|[!=]\\)[!=]?\\)")
             (35  . ".\\(?:\\(###?\\|_(\\|[(:=?[_{]\\)[#(:=?[_{]?\\)")
             (36  . ".\\(?:\\(>\\)>?\\)")
             (37  . ".\\(?:\\(%\\)%?\\)")
             (38  . ".\\(?:\\(&\\)&?\\)")
             (42  . ".\\(?:\\(\\*\\*\\|[*>]\\)[*>]?\\)")
             ;; (42 . ".\\(?:\\(\\*\\*\\|[*/>]\\).?\\)")
             (43  . ".\\(?:\\([>]\\)>?\\)")
             ;; (43 . ".\\(?:\\(\\+\\+\\|[+>]\\).?\\)")
             (45  . ".\\(?:\\(-[->]\\|<<\\|>>\\|[-<>|~]\\)[-<>|~]?\\)")
             ;; (46 . ".\\(?:\\(\\.[.<]\\|[-.=]\\)[-.<=]?\\)")
             (46  . ".\\(?:\\(\\.<\\|[-=]\\)[-<=]?\\)")
             (47  . ".\\(?:\\(//\\|==\\|[=>]\\)[/=>]?\\)")
             ;; (47 . ".\\(?:\\(//\\|==\\|[*/=>]\\).?\\)")
             (48  . ".\\(?:x[a-zA-Z]\\)")
             (58  . ".\\(?:\\(::\\|[:<=>]\\)[:<=>]?\\)")
             (59  . ".\\(?:\\(;\\);?\\)")
             (60  . ".\\(?:\\(!--\\|\\$>\\|\\*>\\|\\+>\\|-[-<>|]\\|/>\\|<[-<=]\\|=[<>|]\\|==>?\\||>\\||||?\\|~[>~]\\|[$*+/:<=>|~-]\\)[$*+/:<=>|~-]?\\)")
             (61  . ".\\(?:\\(!=\\|/=\\|:=\\|<<\\|=[=>]\\|>>\\|[=>]\\)[=<>]?\\)")
             (62  . ".\\(?:\\(->\\|=>\\|>[-=>]\\|[-:=>]\\)[-:=>]?\\)")
             (63  . ".\\(?:\\([.:=?]\\)[.:=?]?\\)")
             (91  . ".\\(?:\\(|\\)[]|]?\\)")
             ;; (92 . ".\\(?:\\([\\n]\\)[\\]?\\)")
             (94  . ".\\(?:\\(=\\)=?\\)")
             (95  . ".\\(?:\\(|_\\|[_]\\)_?\\)")
             (119 . ".\\(?:\\(ww\\)w?\\)")
             (123 . ".\\(?:\\(|\\)[|}]?\\)")
             (124 . ".\\(?:\\(->\\|=>\\||[-=>]\\||||*>\\|[]=>|}-]\\).?\\)")
             (126 . ".\\(?:\\(~>\\|[-=>@~]\\)[-=>@~]?\\)"))))
      (dolist (char-regexp alist)
        (set-char-table-range composition-ligature-table (car char-regexp)
                              `([,(cdr char-regexp) 0 font-shape-gstring]))))
    (set-char-table-parent composition-ligature-table composition-function-table)))

(provide 'init-ui)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-ui.el ends here
