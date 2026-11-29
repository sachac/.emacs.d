;;; sacha-appearance.el ---  -*- lexical-binding: t -*-

;; Author: Sacha Chua <sacha@sacha-p52>
;; URL: https://sachachua.com/dotemacs

;;; License:
;;
;; This file is not part of GNU Emacs.
;;
;; This is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:
;;
;; Related EmacsConfig sections:
;;
;; - Display
;;   <dotemacs:display>
;;
;; - Set up a color scheme
;;   <dotemacs:set-up-a-light-on-dark-color-scheme>
;;
;; - Highlight the active modeline using colours from modus-themes
;;   <dotemacs:highlight-the-active-modeline-using-colours-from-modus-themes>
;;
;; - Quickly adding face properties to regions
;;   <dotemacs:face-text>
;;
;; - Highlight the current line while still being able to easily
;;   customize/describe underlying faces
;;   <dotemacs:highlight-line-mode>
;;
;; - Change Org Mode TODO keyword color based on the state and the current
;;   Modus theme
;;   <dotemacs:sacha-org-todo-set-keyword-faces>
;;
;;; Code:



;;;###autoload
(defun sanityinc/adjust-opacity (frame incr)
  (let* ((oldalpha (or (frame-parameter frame 'alpha) 100))
	 (newalpha (+ incr oldalpha)))
    (when (and (<= frame-alpha-lower-limit newalpha) (>= 100 newalpha))
      (modify-frame-parameters frame (list (cons 'alpha newalpha))))))

;;;###autoload
(defun sacha-setup-color-theme ()
  (interactive)
  (when (display-graphic-p)
    (load-theme (car modus-themes-to-toggle) t)))

;;;###autoload
(defun sacha-update-active-mode-line-colors ()
	(set-face-attribute
	 'mode-line nil
	 :foreground (modus-themes-get-color-value 'fg-mode-line-active)
	 :background (modus-themes-get-color-value 'bg-blue-subtle)))

;;;###autoload
(defun sacha-add-face-text-property (start end attribute value)
	(interactive
	 (let ((attribute (intern
										 (completing-read
											"Attribute: "
											(mapcar (lambda (o) (symbol-name (car o)))
															face-attribute-name-alist)))))
		 (list (point)
					 (mark)
					 attribute
					 (read-face-attribute '(()) attribute))))
	(add-face-text-property start end (list attribute value)))

;;;###autoload
  (defun sacha-face-text-larger (start end)
          (interactive "r")
          (add-face-text-property
           start end
           (list :height (floor (+ 50 (car (alist-get :height (get-text-property start 'face) '(100))))))))
;;;###autoload
  (defun sacha-face-text-smaller (start end)
          (interactive "r")
          (add-face-text-property
           start end
           (list :height (floor (- (car (alist-get :height (get-text-property start 'face) '(100))) 50)))))

(defun sacha-suggest-other-faces (func &rest args)
"Disable `hl-line-mode' when choosing a face."
(if hl-line-mode
    (progn
      (hl-line-mode -1)
      (prog1 (apply func args)
	(hl-line-mode 1)))
  (apply func args)))

;;;###autoload
(defun sacha-org-todo-set-keyword-faces ()
	(setq org-todo-keyword-faces
				`(("TODO" . (:foreground ,(modus-themes-get-color-value 'blue-warmer) :weight bold))
					("DONE" . (:foreground ,(modus-themes-get-color-value 'green-warmer) :weight bold))
					("WAITING" . (:foreground ,(modus-themes-get-color-value 'red-warmer) :weight bold))
					("SOMEDAY" . (:foreground ,(modus-themes-get-color-value 'fg-dim) :weight bold))))
	(when (derived-mode-p 'org-mode)
		(font-lock-fontify-buffer)))

(provide 'sacha-appearance)
;;; sacha-appearance.el ends here
