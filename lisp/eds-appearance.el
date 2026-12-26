;;; eds-appearance.el --- Appearance compatibility helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Configure Circadian and keep its timestamps compatible with timer APIs.

;;; Code:

(require 'solar)

(declare-function circadian-setup "circadian")

(defun eds-appearance-circadian-setup ()
  "Set calendar location, then start Circadian theme switching.
Circadian omits `:sunrise' and `:sunset' when location is unset.  Set
location here so setup does not depend on init module load order."
  (setopt calendar-latitude 51.5
          calendar-longitude -0.12
          calendar-location-name "London, England")
  (circadian-setup))

(defun eds-appearance-circadian-absolute-time (time)
  "Return Circadian timestamp TIME in an unambiguous absolute-time format.
`run-at-time' treats numeric timestamps as relative delays.  Convert
`circadian-encode-time' results to lists, including on Emacs versions
where `encode-time' returns an integer."
  (time-convert time 'list))

(provide 'eds-appearance)
;;; eds-appearance.el ends here
