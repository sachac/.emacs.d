;;; sacha-spookfox.el ---  -*- lexical-binding: t -*-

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
;; - Find and click on a link
;;   <dotemacs:web-spookfox-find-and-click-on-a-link>
;;
;; - Find current page in the buffer
;;   <dotemacs:web-spookfox-find-current-page-in-the-buffer>
;;
;; - Link to current webpage from Spookfox
;;   <dotemacs:web-spookfox-link-to-current-webpage-from-spookfox>
;;
;; - Link to currently-selected text using Spookfox
;;   <dotemacs:spookfox-fragment>
;;
;; - Running the current Org Mode Babel Javascript block from Emacs using
;;   Spookfox
;;   <dotemacs:spookfox-babel>
;;
;; - Using Spookfox to scroll Firefox up and down from Emacs
;;   <dotemacs:spookfox-scroll>
;;
;; - Emacs and Spookfox: org-capture the current tab from Firefox or a link
;;   from the page
;;   <dotemacs:spookfox-insert-url>
;;
;; - Interact with Google Gemini web interface through Spookfox
;;   <dotemacs:inactive-infrequent-things-chatgpt-ai-and-large-language-models-interact-with-google-gemini-web-interface-through-spookfox>
;;
;;; Code:



;;;###autoload
(defun sacha-spookfox-click (text)
  "Look for a link or button matching TEXT and click it."
  (interactive "MText: ")
	(let* ((sanitized (replace-regexp-in-string "[^A-Za-z0-9]" "" (downcase text)))
				 (check
					(format
					 "?.toLowerCase().replace(/[^A-Za-z0-9]+/g, '').match(%s)"
					 (json-encode sanitized)))
				 (search (format "function isVisible(el) { var top = el.offsetTop;
  var left = el.offsetLeft;
  var width = el.offsetWidth;
  var height = el.offsetHeight;

  while(el.offsetParent) {
    el = el.offsetParent;
    top += el.offsetTop;
    left += el.offsetLeft;
  }

  return (
    top < (window.pageYOffset + window.innerHeight) &&
    left < (window.pageXOffset + window.innerWidth) &&
    (top + height) > window.pageYOffset &&
    (left + width) > window.pageXOffset
  );
} [...document.querySelectorAll('a, button')].find((o) => {
return (o.textContent%s || o.alt%s) && isVisible(o)
})?.click();
" check check)))
		(kill-new search)
		(spookfox-js-injection-eval-in-active-tab
		 search
		 t)))


;;;###autoload
(defun sacha-spookfox-find-link ()
  "Look for the current link in the buffer.
If not found, report the error and stay at the current position."
  (interactive)
	(let ((pos (point))
				(url (spookfox-js-injection-eval-in-active-tab "window.location.href" t)))
		(goto-char (point-min))
		(unless (re-search-forward (regexp-quote url) nil t)
			(goto-char pos)
			(error "%s not found" url))))

;;;###autoload
(defun sacha-org-spookfox-complete ()
	(spookfox-js-injection-eval-in-active-tab "window.location.href" t))

;;;###autoload
(defun sacha-spookfox-link-to-fragment ()
	(interactive)
	(let ((url
				 (spookfox-js-injection-eval-in-active-tab "window.location.href + '#:~:text=' + encodeURIComponent(window.getSelection().toString())" t)))
		(when (called-interactively-p 'any)
			(insert url))
		url))

(eval-when-compile (require 'ob))
;;;###autoload
(defun sacha-org-babel-execute:js-spookfox (old-fn body params)
	"Maybe execute Spookfox."
	(if (assq :spookfox params)
			(spookfox-js-injection-eval-in-active-tab
			 body t)
			;; (org-babel-result-cond (cdr (assq :result-params params))
			;; 	(spookfox-js-injection-eval-in-active-tab
			;; 	 body t))
		(funcall old-fn body params)))

;;;###autoload
(defun sacha-spookfox-eval-org-block ()
	(interactive)
	(let ((block (org-element-context)))
		(when (and (eq (org-element-type block) 'src-block)
							 (string= (org-element-property :language block) "js"))
			(spookfox-js-injection-eval-in-active-tab
			 (nth 2 (org-src--contents-area block))
			 t))))

;;;###autoload
(defun sacha-spookfox-send-region (start end)
	(interactive "r")
	(spookfox-js-injection-eval-in-active-tab (buffer-substring start end) t))

;;;###autoload
(defun sacha-spookfox-send-buffer ()
	(interactive)
	(sacha-spookfox-send-region (point-min) (point-max)))

;;;###autoload
(defun sacha-spookfox-send-line ()
	(interactive)
	(sacha-spookfox-send-region (line-beginning-position) (line-end-position)))

;;;###autoload
(defun sacha-spookfox-send-last-expression ()
	(interactive)
	(sacha-spookfox-send-region (save-excursion (nodejs-repl--beginning-of-expression)) (point)))

(defvar-keymap sacha-js-spookfox-minor-mode-map
	:doc "Send parts of the buffer to Spookfox."
	"C-x C-e" 'sacha-spookfox-send-last-expression
	"C-c C-j" 'sacha-spookfox-send-line
	"C-c C-r" 'sacha-spookfox-send-region
	"C-c C-c" 'sacha-spookfox-send-buffer)

(define-minor-mode sacha-js-spookfox-minor-mode "Send code to Spookfox.")

;;;###autoload
(defun org-babel-edit-prep:js (info)
	(when (assq :spookfox (nth 2 info))
		(sacha-js-spookfox-minor-mode 1)))

;;;###autoload
(defun sacha-spookfox-scroll-down ()
	(interactive)
 	(spookfox-js-injection-eval-in-active-tab "window.scrollBy(0, document.documentElement.clientHeight);" t))

;;;###autoload
(defun sacha-spookfox-scroll-up ()
	(interactive)
 	(spookfox-js-injection-eval-in-active-tab "window.scrollBy(0, -document.documentElement.clientHeight);"))

(eval-when-compile (require 'phony))
(with-eval-after-load 'phony
	(phony-defun web-down ("web" "down")
		(sacha-spookfox-scroll-down))
	(phony-defun web-up ("web" "up")
		(sacha-spookfox-scroll-up)))

;;;###autoload
(defun sacha-spookfox-background-tab (url &rest args)
	"Open URL as a background tab."
	(if spookfox--connected-clients
			(spookfox-tabs--request (cl-first spookfox--connected-clients) "OPEN_TAB" `(:url ,url))
		(browse-url url)))

;;;###autoload
(defun sacha-spookfox-get-links ()
	(seq-uniq
 	 (spookfox-eval-js-in-active-tab "[...(document.querySelector('[data-testid=post-container]')?.parentElement || document).querySelectorAll('a')].map(a => a.href).filter(a => a && (!window.location.host.match(/reddit/) || !a.match(/redd\.?it/)) && !a.match(window.location.host))" t)))

;;;###autoload
(defun sacha-spookfox-complete-link (&optional prompt)
	(completing-read
	 (or prompt "Link: ")
	 (sacha-presorted-completion-table
		(sacha-spookfox-get-links))))

;;;###autoload
(defun sacha-spookfox-insert-link-from-page (link)
	(interactive (list (sacha-spookfox-complete-link)))
	(insert (org-link-make-string link (sacha-page-title link))))

;;;###autoload
(defun sacha-spookfox-open-link-from-page (link)
	(interactive (list (sacha-spookfox-complete-link)))
	(sacha-spookfox-background-tab link))

;;;###autoload
(defun sacha-spookfox-insert-link-to-tab ()
	(interactive)
	(let ((tab (spookfox-request-active-tab)))
		(insert (org-link-make-string
						 (plist-get tab :url)
						 (plist-get tab :title)))))

;;;###autoload
(defun sacha-spookfox-insert-url ()
	(interactive)
	(insert (spookfox-js-injection-eval-in-active-tab "window.location.href" t)))
;;;###autoload
(defun sacha-spookfox-insert-org-link ()
	(interactive)
	(insert (apply #'org-link-make-string
								 (append (spookfox-js-injection-eval-in-active-tab "[window.location.href, document.title]" t) nil))))

;;;###autoload
(defun sacha-spookfox-ai-replace-with-code ()
  (interactive)
  (erase-buffer)
  (insert (learn-lang-spookfox-ai-get-latest-code)))

;;;###autoload
(defun sacha-spookfox-ai-ediff-with-code ()
  (interactive)
  (with-current-buffer (get-buffer-create "*ai*")
    (erase-buffer)
    (insert (learn-lang-spookfox-ai-get-latest-code)))
  (ediff-buffers (current-buffer) (get-buffer-create "*ai*")))

(provide 'sacha-spookfox)
;;; sacha-spookfox.el ends here
