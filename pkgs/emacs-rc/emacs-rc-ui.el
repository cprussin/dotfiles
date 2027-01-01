;;; emacs-rc-ui.el --- Configuration for ui elements  -*- lexical-binding: t -*-
;;;
;;; Commentary:
;;;
;;; Configuration for various ui elements -- theme, bars, etc.
;;;
;;; Code:

(eval-when-compile (require 'use-package))

(use-package emacs-rc-keybindings
  :demand
  :commands general-define-key)

(define-fringe-bitmap 'tilde [#b00000000
                              #b00000000
                              #b00000000
                              #b01110001
                              #b11011011
                              #b10001110
                              #b00000000
                              #b00000000])

(setq x-gtk-use-system-tooltips nil
      inhibit-startup-screen t
      inhibit-startup-message t
      scroll-conservatively 101
      scroll-margin 6)

(setq-default indicate-empty-lines t
              fringe-indicator-alist '((empty-line . tilde)))

(use-package frame
  :config (add-to-list 'default-frame-alist
                       '(font . "monospace-10")))

(use-package menu-bar
  :config (menu-bar-mode -1))

(use-package tool-bar
  :config (tool-bar-mode -1))

(use-package scroll-bar
  :config (scroll-bar-mode -1))

(use-package powerline
  :config (setq powerline-height 25))

;; powerline-evil is gone from nixpkgs as of 26.11 (its upstream repository
;; was deleted), so the two pieces of it used below live here.  The faces keep
;; its names, which the theme below sets.
(defvar evil-state)
(defvar evil-visual-selection)
(declare-function evil-visual-state-p "evil-states")

(dolist (state '(normal insert visual operator replace motion emacs))
  (custom-declare-face (intern (format "powerline-evil-%s-face" state))
                       '((t (:inherit mode-line)))
                       (format "Powerline face for evil %s state." state)
                       :group 'powerline))

(defun emacs-rc-powerline-evil-face ()
  "The powerline face for the current evil state."
  (let ((face (intern (format "powerline-evil-%s-face" evil-state))))
    (if (facep face) face 'powerline-active1)))

(defun emacs-rc-powerline-evil-tag ()
  "The current evil state's name, as the mode line shows it."
  (concat " "
          (upcase (symbol-name evil-state))
          (when (evil-visual-state-p)
            (pcase evil-visual-selection
              ('block " BLOCK")
              ('line " LINE")))
          " "))

(use-package emacs-rc-powerline-evil
  :no-require
  :demand
  :after (powerline evil)
  :config
  (setq-default mode-line-format
                '("%e"
                  (:eval
                   (let* ((active (powerline-selected-window-active))
                          (mode-line (if active 'mode-line 'mode-line-inactive))
                          (face1 (if active 'powerline-active1 'powerline-inactive1))
                          (face2 (if active 'powerline-active2 'powerline-inactive2))
                          (evil-face (if active (emacs-rc-powerline-evil-face) 'powerline-inactive1))
                          (separator-left (intern (format "powerline-%s-%s"
                                                          (powerline-current-separator)
                                                          (car powerline-default-separator-dir))))
                          (separator-right (intern (format "powerline-%s-%s"
                                                           (powerline-current-separator)
                                                           (cdr powerline-default-separator-dir))))
                          (lhs (append (list (powerline-hud face2 face1)
                                             (powerline-vc face2 'l)
                                             (powerline-buffer-id face2 'l)
                                             (powerline-raw " " face2)
                                             (funcall separator-left mode-line face1)
                                             (powerline-raw mode-line-position face1 'l))))
                          (rhs (append (when evil-mode
                                         (list (powerline-raw (emacs-rc-powerline-evil-tag) evil-face 'l)
                                               (powerline-raw " " evil-face)
                                               (powerline-raw " " face1)))
                                       (list (powerline-major-mode face1 'l)
                                             (powerline-raw " " face1)
                                             (funcall separator-right face1 face2)
                                             (powerline-minor-modes face2 'l)))))
                     (concat (powerline-render lhs)
                             (powerline-fill face1 (powerline-width rhs))
                             (powerline-render rhs)))))))

(defmacro emacs-rc-solarized-with-fixes (variant)
  "Define `solarized-VARIANT-with-fixes', solarized's VARIANT with fixes."
  (let ((theme-name (intern (format "solarized-%s-with-fixes" variant)))
        (palette (intern (format "solarized-%s-color-palette-alist" variant))))
    `(progn
       (deftheme ,theme-name)
       (solarized-with-color-variables
         ',variant
         ',theme-name
         ,palette
         '(

           (custom-theme-set-faces
            theme-name

            ;; Make popups more visible
            `(tooltip ((t (:background ,base3 :foreground ,base01))))
            `(company-tooltip ((t (:background ,base3 :foreground ,base01))))
            `(company-tooltip-selection ((t (:background ,base01 :foreground ,base3))))
            `(company-scrollbar-bg ((,class (:background ,base2))))
            `(company-scrollbar-fg ((,class (:foreground ,base3 :background ,base00))))
            `(company-tooltip-common ((,class (:foreground ,magenta))))

            ;; Make org-mode tags look like tags
            `(org-tag ((t (:foreground ,violet :box t :height 0.8))))
            `(org-headline-done ((t (:strike-through t :foreground ,base01))))
            `(org-checkbox ((t (:box nil :foreground ,blue))))

            ;; Fix colors on modeline
            `(powerline-evil-normal-face ((t (:weight bold :inherit 'menu))))
            `(powerline-evil-insert-face ((t (:weight bold :inherit 'region))))
            `(powerline-evil-visual-face ((t (:weight bold :inherit 'lazy-highlight))))
            `(powerline-evil-operator-face ((t (:weight bold :inherit 'menu))))
            `(powerline-evil-replace-face ((t (:weight bold :inherit 'isearch))))
            `(powerline-evil-motion-face ((t (:weight bold :inherit 'menu))))
            `(powerline-evil-emacs-face ((t (:weight bold :inherit 'menu))))

            ;; Don't override shell colors
            `(comint-highlight-prompt (())))

           (custom-theme-set-variables
            theme-name
            ;; Fix pos-tip popup colors
            `(pos-tip-foreground-color ,base01)
            `(pos-tip-background-color ,base3)))))))

(use-package emacs-rc-custom)

(use-package solarized-theme
  :demand
  :commands solarized-color-blend
  :config
  (setq x-underline-at-descent-line t)
  (use-package solarized-palettes)
  (emacs-rc-solarized-with-fixes dark)
  (emacs-rc-solarized-with-fixes light)

  (defun emacs-rc-follow-color-theme (&rest _)
    "Enable the solarized variant `emacs-rc-color-theme-link' names."
    (let* ((name-file (and emacs-rc-color-theme-link
                           (expand-file-name "name" emacs-rc-color-theme-link)))
           (name (and name-file
                      (file-readable-p name-file)
                      (with-temp-buffer
                        (insert-file-contents name-file)
                        (string-trim (buffer-string)))))
           (theme (if (equal name "solarized/light")
                      'solarized-light-with-fixes
                    'solarized-dark-with-fixes)))
      (unless (memq theme custom-enabled-themes)
        (mapc #'disable-theme custom-enabled-themes)
        (enable-theme theme)
        (when (fboundp 'powerline-reset) (powerline-reset)))))

  (emacs-rc-follow-color-theme)

  ;; The follower swaps the link by renaming over it, which a watch on the
  ;; directory sees.
  (when (and emacs-rc-color-theme-link
             (file-directory-p (file-name-directory emacs-rc-color-theme-link)))
    (require 'filenotify)
    (file-notify-add-watch (file-name-directory emacs-rc-color-theme-link)
                           '(change)
                           #'emacs-rc-follow-color-theme)))

(use-package display-line-numbers
  :config
  (defvar display-line-numbers-exempt-modes
    '(vterm-mode eshell-mode shell-mode term-mode ansi-term-mode pdf-view-mode))

  (defun display-line-numbers--turn-on ()
    "Turn on line numbers except for certain major modes.
Exempt major modes are defined in `display-line-numbers-exempt-modes'."
    (unless (or (minibufferp)
                (member major-mode display-line-numbers-exempt-modes))
      (display-line-numbers-mode)))

  (global-display-line-numbers-mode))

(use-package zoom-frm
  :after general
  :general ("C-+" #'zoom-frm-in
            "C--" #'zoom-frm-out
            "C-*" #'zoom-frm-unzoom))

(use-package mode-icons
  :demand
  :commands mode-icons-mode
  :after undo-tree
  :config (mode-icons-mode))

(use-package unicode-fonts
  :demand
  :commands unicode-fonts-setup
  :config (unicode-fonts-setup))

(use-package undo-tree
  :demand
  :commands global-undo-tree-mode
  :delight
  :after delight general
  :config
  (setq undo-tree-visualizer-timestamps t
        undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo")))
  (global-undo-tree-mode)
  :general (edit-menu-def "t" '(undo-tree-visualize
                                :which-key "undo/redo tree")))

(use-package good-scroll
  :commands good-scroll-mode
  :config (good-scroll-mode))

(use-package delight)

(provide 'emacs-rc-ui)
;;; emacs-rc-ui.el ends here
