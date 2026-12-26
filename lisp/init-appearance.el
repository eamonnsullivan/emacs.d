;;; init-appearance.el --- Appearance customisation initialisation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Eamonn Sullivan <me@eamonnsullivan.co.uk>

;; Author: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Maintainer: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Created: 2017-01-02
;; Version: 0.1
;; Package-Requires: ((emacs "31.0"))
;; Keywords: appearance, theme, faces, convenience
;; URL: https://github.com/eamonnsullivan/init-appearance

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file provides initialisation and configuration for appearance customisation
;; in Emacs, including themes, faces, and visual enhancements.

;;; Licence:

;; This programme is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public Licence as published by
;; the Free Software Foundation, either version 3 of the Licence, or
;; (at your option) any later version.

;; This programme is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public Licence for more details.

;; You should have received a copy of the GNU General Public Licence
;; along with this programme.  If not, see <https://www.gnu.org/licenses/>.

(use-package fontaine
  :straight t
  :config
  (setopt fontaine-latest-state-file (locate-user-emacs-file "fontaine-latest-state.eld")
        fontaine-presets
        '((small
           :default-family "Aporetic Serif Mono"
           :default-height 80
           :variable-pitch-family "Aporetic Sans")
          (regular) ; like this it uses all the fallback values and is named `regular'
          (medium
           :default-weight semilight
           :default-height 115
           :bold-weight extrabold)
          (large
           :inherit medium
           :default-height 150)
          (presentation
           :default-height 180)
          (t
           ;; I keep all properties for didactic purposes, but most can be
           ;; omitted.  See the fontaine manual for the technicalities:
           ;; <https://protesilaos.com/emacs/fontaine>.
           :default-family "Aporetic Sans Mono"
           :default-weight regular
           :default-height 100

           :fixed-pitch-family nil ; falls back to :default-family
           :fixed-pitch-weight nil ; falls back to :default-weight
           :fixed-pitch-height 1.0

           :fixed-pitch-serif-family nil ; falls back to :default-family
           :fixed-pitch-serif-weight nil ; falls back to :default-weight
           :fixed-pitch-serif-height 1.0

           :variable-pitch-family "Aporetic Serif"
           :variable-pitch-weight nil
           :variable-pitch-height 1.0

           :mode-line-active-family nil ; falls back to :default-family
           :mode-line-active-weight nil ; falls back to :default-weight
           :mode-line-active-height 0.9

           :mode-line-inactive-family nil ; falls back to :default-family
           :mode-line-inactive-weight nil ; falls back to :default-weight
           :mode-line-inactive-height 0.9

           :header-line-family nil ; falls back to :default-family
           :header-line-weight nil ; falls back to :default-weight
           :header-line-height 0.9

           :line-number-family nil ; falls back to :default-family
           :line-number-weight nil ; falls back to :default-weight
           :line-number-height 0.9

           :tab-bar-family nil ; falls back to :default-family
           :tab-bar-weight nil ; falls back to :default-weight
           :tab-bar-height 1.0

           :tab-line-family nil ; falls back to :default-family
           :tab-line-weight nil ; falls back to :default-weight
           :tab-line-height 1.0

           :bold-family nil ; use whatever the underlying face has
           :bold-weight bold

           :italic-family nil
           :italic-slant italic

           :line-spacing nil)))
  ;; Set the last preset or fall back to desired style from `fontaine-presets'
  ;; (the `regular' in this case).
  (fontaine-set-preset (or (fontaine-restore-latest-preset) 'large))

  ;; Persist the latest font preset when closing/starting Emacs and
  ;; while switching between themes.
  (fontaine-mode 1))

;; current faves
;; The themes are highly customisable.  Read the manual:
;; <https://protesilaos.com/emacs/modus-themes>.
(use-package modus-themes
  :straight
  (modus-themes :type git :host github :repo "protesilaos/modus-themes" :branch "main")
  :ensure t
  :demand t
  :config
  (setopt modus-themes-custom-auto-reload nil
        ;; modus-themes-to-toggle '(modus-operandi modus-vivendi)
        modus-themes-to-toggle '(modus-operandi-tinted modus-vivendi-tinted)
        ;; modus-themes-to-toggle '(modus-operandi-deuteranopia modus-vivendi-deuteranopia)
        ;; modus-themes-to-toggle '(modus-operandi-tritanopia modus-vivendi-tritanopia)
        modus-themes-to-rotate modus-themes-items
        modus-themes-mixed-fonts t
        modus-themes-variable-pitch-ui t
        modus-themes-italic-constructs t
        modus-themes-bold-constructs t
        modus-themes-completions '((t . (bold)))
        modus-themes-prompts '(bold)
        modus-themes-common-palette-overrides nil
        modus-themes-headings
        '((agenda-structure . (variable-pitch light 2.2))
          (agenda-date . (variable-pitch regular 1.3))
          (t . (regular 1.15)))))

;; The themes are customisable.  Read the manual:
;; <https://protesilaos.com/emacs/ef-themes>.
(use-package ef-themes
  :straight
  (ef-themes :type git :host github :repo "protesilaos/ef-themes" :branch "main")
  :ensure t
  :demand t
  :config
  (setopt ef-themes-variable-pitch-ui t
        ef-themes-mixed-fonts t
        ef-themes-take-over-modus-themes-mode t
        ef-themes-to-rotate ef-themes-items
        ef-themes-headings ; read the manual's entry of the doc string
        '((0 . (variable-pitch light 1.9))
          (1 . (variable-pitch light 1.8))
          (2 . (variable-pitch regular 1.7))
          (3 . (variable-pitch regular 1.6))
          (4 . (variable-pitch regular 1.5))
          (5 . (variable-pitch 1.4)) ; absence of weight means `bold'
          (6 . (variable-pitch 1.3))
          (7 . (variable-pitch 1.2))
          (agenda-date . (semilight 1.5))
          (agenda-structure . (variable-pitch light 1.9))
          (t . (variable-pitch 1.1)))))

(use-package circadian
  :straight t
  :ensure t
  :config
  (require 'eds-appearance)
  ;; Numeric times are relative delays to `run-at-time', not timestamps.
  ;; Workaround for https://github.com/guidoschmidt/circadian.el/issues/42,
  ;; so we might be able to unwind when that is fixed.
  (advice-add 'circadian-encode-time :filter-return
              #'eds-appearance-circadian-absolute-time)
  (setopt circadian-themes '((:sunrise . (ef-cyprus
                                          ef-spring
                                          ef-light
                                          ef-frost
                                          ef-duo-light
                                          ef-deuteranopia-light
                                          ef-eagle
                                          ef-kassio
                                          ef-arcadia
                                          ef-tritanopia-light))
                             ("13:00" . (ef-maris-light
                                         ef-arbutus
                                         ef-day
                                         ef-kassio
                                         ef-summer
                                         ef-elea-light
                                         ef-melissa-light
                                         ef-trio-light
                                         ef-reverie
                                         ef-orange
                                         ef-halloween-light
                                         ef-reverie))
                             (:sunset . (ef-rosa
                                         ef-elea-dark
                                         ef-maris-dark
                                         ef-melissa-dark
                                         ef-trio-dark
                                         ef-tritanopia-dark
                                         ef-fig
                                         ef-dream
                                         ef-autumn
                                         ef-atlantis
                                         ef-halloween-dark
                                         ef-cherie
                                         ef-deuteranopia-dark))
                             ("22:00" . (ef-winter
                                         ef-autumn
                                         ef-night
                                         ef-duo-dark
                                         ef-symbiosis
                                         ef-owl
                                         ef-bio
                                         ef-dark))))
  (eds-appearance-circadian-setup))


(defun disable-all-themes ()
  (interactive)
  (mapc #'disable-theme custom-enabled-themes))

(defun my-appearance-settings (&rest frame)
  "Apply my preferences on graphical appearance."
  (interactive "P")
  (progn
    (message "my-appearance-settings running.")
    (transient-mark-mode t)
    (when (window-system)
      (toggle-scroll-bar -1)
      (tool-bar-mode -1))
    (line-number-mode t)
    (display-time-mode t)
    (menu-bar-mode t)
    (setopt display-time-24hr-format t)

    (if (not (find-font (font-spec :name "Aporetic Sans Mono")))
        (message "Font Aporetic Sans Mono not found, using default font settings"))
    (eds-appearance-circadian-setup)))

(global-set-key (kbd "C-<f5>") 'modus-themes-load-random-dark)
(global-set-key (kbd "C-<f6>") 'modus-themes-load-random-light)

(provide 'init-appearance)
;;; init-appearance.el ends here
