;;; sacha-whisper.el ---  -*- lexical-binding: t -*-

;; Author: Sacha Chua <sacha@sachachua.com>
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
;; - Using whisper.el to convert speech to text and save it to the currently clocked task in Org Mode or elsewhere
;;   https://sachachua.com/dotemacs#multimedia-whisper
;;
;; - Queuing multiple transcriptions with whisper.el speech recognition
;;   https://sachachua.com/dotemacs#writing-and-editing-speech-recognition-queue-multiple-transcriptions-with-whisper-el-speech-recognition
;;
;; - Switch task
;;   https://sachachua.com/dotemacs#writing-and-editing-speech-recognition-switch-task
;;
;; - Scratch that
;;   https://sachachua.com/dotemacs#writing-and-editing-speech-recognition-scratch-that
;;
;; - Expanding yasnippets by voice in Emacs and other applications
;;   https://sachachua.com/dotemacs#writing-and-editing-speech-recognition-expanding-yasnippet-by-voice
;;
;;; Code:



;; [[file:../Sacha.org::#multimedia-whisper][Using whisper.el to convert speech to text and save it to the currently clocked task in Org Mode or elsewhere:8]]
(defcustom sacha-whisper-mode 'all
	"Type of recognition."
	:type '(choice
					(const :tag "Commands and dictation" 'all)
					(const :tag "Commands only, no insertion" 'commands)
					(const :tag "Only dictation, ignore most commands" 'dictation-focus)
					(const :tag "Sleep" 'sleep))
	:group 'sacha)

(defvar sacha-whisper-last-annotation nil "Last annotation so we can skip duplicates.")
(defvar sacha-whisper-skip-annotation nil)
(defvar sacha-whisper-target-markers nil "List of markers to send text to.")
(defvar sacha-whisper-one-sentence-per-line t "Non-nil means split text onto separate lines.")

(defun sacha-whisper-process-commands (text)
	"Process commands unless set otherwise."
	(if (member sacha-whisper-mode '(dictation-focus sleep))
			text
		(and text (speech-input-commands-process (speech-input-phony-process text)))))

(defvar sacha-whisper-mode-indicator "" "Indicates `sacha-whisper-mode' or `sacha-whisper-sleep'.
Add to mode line with
(add-to-list 'mode-line-front-space '(:eval sacha-whisper-mode-indicator))")

(defvar sacha-whisper-mode-indicators
	'((all . "✓")
		(commands . "📋")
		(dictation . "👂")
		(dictation-focus . "💬")
		(kebab . "-"))
	"Indicators.")

(defvar sacha-whisper-sleep nil "Non-nil means ignore most of the input.")

(defvar sacha-whisper-mode-changes (make-ring 5)
	"A ring of the form ((timestamp mode sleep) ...).
This helps figure out whether a text event
was started when it was sleeping, in command mode,
or in dictation mode.")

(defun sacha-whisper-effective-mode-at-timestamp (timestamp-seconds)
  "Return the effective state at TIMESTAMP-SECONDS."
	(or
	 (unless (ring-empty-p sacha-whisper-mode-changes)
		 (if timestamp-seconds
				 (seq-find (lambda (o)
										 (< (car o) timestamp-seconds))
									 (ring-elements sacha-whisper-mode-changes))
			 (ring-ref sacha-whisper-mode-changes 0)))
	 (list nil sacha-whisper-mode sacha-whisper-sleep)))

(defun sacha-whisper-set-filter-mode (type sleep)
	"Set the filter mode to TYPE and the sleep mode to SLEEP."
	(when type (setq sacha-whisper-mode type))
	(setq sacha-whisper-sleep sleep)
	(setq sacha-whisper-mode-indicator
				(if sacha-whisper-sleep
						"💤"
					(alist-get sacha-whisper-mode sacha-whisper-mode-indicators)))
	(ring-insert sacha-whisper-mode-changes (list (* (float-time) 1000.0) type sleep)))

(defun sacha-whisper-filter-mode (text)
	"Discard, process, or modify TEXT based on `sacha-whisper-mode'.

These commands get processed regardless of the mode:
- continuous: use voice activity detection
- manual: rely on the keyboard shortcut to indicate the start and stop of speech
- wake up / dictation: process both dictation and commands
- commands / drive: process only commands
- dictation focus: treat all speech as dictation except for these essential commands, which you can dictate by prepending \"insert\"
- kebab / skewer: put dashes between words and don't break onto lines.
- over: toggle between listening for things and listening only for essential commands
- sleep / all done: listen only for essential commands

\"chat\" at the start ignores the rest of the utterance.
\"over\" and \"scratch that\" gets processed at the end of any utterance.
\"panic\" kills OBS.
"
	(let* ((state (and text
										 (sacha-whisper-effective-mode-at-timestamp
											(get-text-property 0 'start_ts text))))
				 (mode (elt state 1))
				 (sleep (elt state 2)))
		(when text
			(pcase (sacha-phony-parser--sanitize text)
				("continuous"
				 (speech-input-vad-start)
				 (setq text nil))
				("manual"
				 (speech-input-vad-stop)
				 (setq text nil))
				((or "wake up" "dictation")
				 (sacha-whisper-set-filter-mode 'all nil)
				 (setq text nil))
				((or "commands" "drive")
				 (sacha-whisper-audio-feedback "command mode")
				 (sacha-whisper-set-filter-mode 'commands nil)
				 (setq text nil))
				((or "only dictation" "dictation focus")
				 (sacha-whisper-audio-feedback "dictation focus")
				 (sacha-whisper-set-filter-mode 'dictation-focus nil)
				 (setq text nil))
				((or "kebab" "skewer")
				 (sacha-whisper-audio-feedback "kebab mode")
				 (sacha-whisper-set-filter-mode 'kebab nil)
				 (setq text nil))
				("panic"
				 (sacha-obs-panic))
				("over"
				 (sacha-whisper-set-filter-mode nil (not sacha-whisper-sleep))
				 (setq text nil)
				 (if sacha-whisper-sleep
						 (sacha-whisper-audio-feedback "bye")
					 (sacha-whisper-audio-feedback "hi")))
				((or "sleep" "all done")
				 (sacha-whisper-set-filter-mode nil t)
				 (setq text nil))
				(_
				 (cond
					((string-match "\\`\\(so\\|anyway\\)?[\\.?! ]*chat\\>" text)
					 (setq text nil))
					((string-match "\\<\\(scratch that\\)[\\.?! ]*$" text)
					 (setq text nil))
					((string-match "\\<\\(over\\)[\\.?! ]*$" text)
					 (sacha-whisper-set-filter-mode nil (not sacha-whisper-sleep))
					 (setq text
								 (if sacha-whisper-sleep
										 nil
									 (replace-match "" nil nil text 1)))
					 (if sacha-whisper-sleep
							 (sacha-whisper-audio-feedback "bye")
						 (sacha-whisper-audio-feedback "hi")))))))
		(when sleep
			(setq text nil)) ;; Filter based on sleep or commands
		(when (eq mode 'commands)
			(unless (and text
									 (or (phony-parser--parse-utterance text)
											 (speech-input-commands-find text)))
				(setq text nil))))
	text)

(defvar sacha-whisper-voice-region-overlay nil "Overlay highlighting current speech context.")
(defvar sacha-whisper-voice-region-show-overlay t "Non-nil means highlight current speech context.")
(eval-when-compile (require 'modus-themes))
(defun sacha-whisper-custom-faces (&rest _)
  (modus-themes-with-colors
    (custom-set-faces
     `(sacha-whisper-voice-region-face ((,c :underline (:color ,border :style line)))))))

(defface sacha-whisper-voice-region-face '((t))
	"Face for current dictated region.")

;;;###autoload
(defun sacha-whisper-insert (text)
	"Insert TEXT at point, or at `sacha-whisper-target-markers'."
	(let ((markers
				 (cond
					((null sacha-whisper-target-markers)
					 (list whisper--marker)) ; current point where whisper was started
					((listp sacha-whisper-target-markers)
					 sacha-whisper-target-markers)
					((markerp sacha-whisper-target-markers)
					 (list sacha-whisper-target-markers))))
				(orig-marker (point-marker))
				(orig-buffer (current-buffer)))
		(when text
			(when sacha-whisper-target-markers
				(setq sacha-whisper-target-markers
							(seq-filter #'marker-buffer sacha-whisper-target-markers))
				(unless sacha-whisper-target-markers (sacha-whisper-clear-markers)))
			(when (eq sacha-whisper-mode 'kebab)
				(setq text
							(replace-regexp-in-string
							 "-$" ""
							 (downcase (replace-regexp-in-string "[,\\. ]+" "-" text)))))
			(mapcar (lambda (marker)
								(with-current-buffer (or (and marker (marker-buffer marker)) (current-buffer))
									(save-restriction
										(widen)
										(when (and marker
															 (marker-position marker)
															 (marker-buffer marker))
											(goto-char marker))
										(when (and (derived-mode-p 'org-mode) (org-at-drawer-p))
											(insert "\n"))
										;; I want to change the overlay if we move to a different point or if we move to a different buffer.
										(when (and sacha-whisper-voice-region-show-overlay
															 (not
																(and (overlayp sacha-whisper-voice-region-overlay)
																		 (equal (overlay-buffer sacha-whisper-voice-region-overlay)
																						(current-buffer))
																		 (<=
																			(overlay-start sacha-whisper-voice-region-overlay) (point))
																		 (>=
																			(overlay-end sacha-whisper-voice-region-overlay) (point))
																		 )))
											(when (overlayp sacha-whisper-voice-region-overlay)
												(delete-overlay sacha-whisper-voice-region-overlay))
											(setq sacha-whisper-voice-region-overlay
														(make-overlay (point) (point) nil nil t))
											(overlay-put sacha-whisper-voice-region-overlay
																	 'voice-region t)
											(overlay-put sacha-whisper-voice-region-overlay
																	 'face
																	 'sacha-whisper-voice-region-face))
										(when (and sacha-whisper-one-sentence-per-line
															 (not (eq sacha-whisper-mode 'kebab))
															 (not (looking-back "^\\(\\**\\| *-*\\| *;+ *\\) *\\|\"\\|;; *" (line-beginning-position))))
											(if (and (derived-mode-p 'org-mode)
															 (org-element-lineage (org-element-context) '(item plain-list)))
													(unless (<= (save-excursion
																				(skip-chars-backward " \t\n")
																				(point))
																			(or (org-element-contents-begin (org-element-context))
																					most-positive-fixnum))
														(org-return))
												(comment-indent-new-line)))
										(if (and sacha-whisper-one-sentence-per-line
														 (not (eq sacha-whisper-mode 'kebab)))
												(seq-map-indexed
												 (lambda (line i)
													 (when (> i 0)
														 (if (and (derived-mode-p 'org-mode)
																			(org-element-lineage (org-element-context) '(item plain-list)))
																 (org-return)
															 (comment-indent-new-line)))
													 (insert line))
												 (split-string
													(with-temp-buffer
														(insert text)
														(goto-char (point-min))
														(let ((fill-column most-positive-fixnum))
															(fill-paragraph-semlf))
														(buffer-string))
													"\n"))
											(whisper--insert-text
											 (concat
												(if (looking-back "[ \t\n]\\|^")
														""
													" ")
												text)))
										(when (and sacha-whisper-voice-region-show-overlay
															 (overlayp sacha-whisper-voice-region-overlay))
											(overlay-put sacha-whisper-voice-region-overlay
																	 'evaporate
																	 t))
										(when (and
													 marker
													 (marker-position marker)
													 (marker-buffer marker))
											(move-marker marker (point))) ;; Move the marker forward here
										)))
							markers)
			(when sacha-whisper-target-markers
				(goto-char orig-marker)
				(set-marker orig-marker nil))
			nil)))
;; Using whisper.el to convert speech to text and save it to the currently clocked task in Org Mode or elsewhere:8 ends here

;; [[file:../Sacha.org::#writing-and-editing-speech-recognition-queue-multiple-transcriptions-with-whisper-el-speech-recognition][Queuing multiple transcriptions with whisper.el speech recognition:1]]
(defvar sacha-whisper--queue nil)
;;;###autoload
(defun sacha-whisper-continue (&optional arg)
	"Send what we've got so far for transcription and then continue recording.
Call with \\[universal-argument] to signal that we can stop."
	(interactive "P")
	(require 'whisper)
	(if arg
			(sacha-whisper-done)
		(setq whisper--marker (point-marker) whisper--point-buffer (current-buffer))
		(when (process-live-p whisper--recording-process)
			;; queue only if the last one is not asking for the same file
			(unless
					(string=
					 (plist-get
						(car
						 (last sacha-whisper--queue))
						:file)
					 whisper--temp-file)
				(add-to-list
				 'sacha-whisper--queue
				 (list :file whisper--temp-file
							 :buffer
							 (format "*result: %s*" (file-name-base whisper--temp-file)))
				 t))
			;; Remove the sentinel; handle results ourselves
			(set-process-sentinel whisper--recording-process
														(lambda (process event)
															(sacha-whisper-process-queue)))
			(interrupt-process whisper--recording-process))
		(run-hooks 'whisper-before-transcription-hook)
		(whisper--setup-mode-line :show 'recording)
		(whisper--record-audio)))

;;;###autoload
(defun sacha-whisper-discard ()
 "Ignore the previous recording."
	(interactive)
	(when (process-live-p whisper--recording-process)
		;; Remove the sentinel; handle results ourselves
		(set-process-sentinel whisper--recording-process
													(lambda (process event)
														(when (file-exists-p whisper--temp-file)
															(delete-file whisper--temp-file))
														(sacha-whisper-process-queue)))
		(interrupt-process whisper--recording-process)))

;;;###autoload
(defun sacha-whisper-discard-and-continue ()
 "Ignore the previous recording and continue."
	(interactive)
	(if (process-live-p whisper--recording-process)
			(progn
				;; Remove the sentinel; handle results ourselves
				(set-process-sentinel whisper--recording-process
															(lambda (process event)
																(sacha-whisper-process-queue)
																(sacha-whisper-continue)))
				(interrupt-process whisper--recording-process))
		(sacha-whisper-continue)))

;;;###autoload
(defun sacha-whisper-done ()
	(interactive)
	(when (process-live-p whisper--recording-process)
		(add-to-list
		 'sacha-whisper--queue
		 (list :file whisper--temp-file
					 :buffer
					 (format "*result: %s*" (file-name-base whisper--temp-file)))
		 t)
		;; Remove the sentinel; handle results ourselves
		(set-process-sentinel whisper--recording-process
													(lambda (process event)
														(sacha-whisper-process-queue)))
		(whisper--setup-mode-line :hide 'recording)
		(interrupt-process whisper--recording-process)))

;;;###autoload
(defun sacha-whisper-process-queue-result ()
	"Process the first part of the queue that already has results."
	(while (plist-get (car sacha-whisper--queue) :results)
		(let ((o (pop sacha-whisper--queue)))
			(unless sacha-whisper-target-markers
				(setq whisper--marker (point-marker)
							whisper--point-buffer (current-buffer)))
			(with-current-buffer (plist-get o :buffer)
				(erase-buffer)
				(insert (plist-get o :results)))
			;; Only works with my fork: https://github.com/sachac/whisper.el/tree/whisper-insert-text-at-point-function
			(whisper--handle-transcription-output nil (plist-get o :buffer)))))

;;;###autoload
(defun sacha-whisper-process-queue ()
	(let (o)
		(while (setq o (seq-find (lambda (o) (and (plist-get o :file)
																							(not (plist-get o :process))
																							(not (plist-get o :results))))
														 sacha-whisper--queue))
			(let* ((headers (list "Content-Type: multipart/form-data"))
						 (params (list (concat "file=@"
																	 (plist-get o :file))
													 "temperature=0.0"
													 "temperature_inc=0.2"
													 "response_format=json"
													 (concat "model=" whisper-model)
													 (concat "language=" whisper-language)))
						 (url (format sacha-whisper-url-format whisper-server-host whisper-server-port))
						 (command `("curl" "-s"
												,url
												,@(mapcan (lambda (h) (list "-H" h)) headers)
												,@(mapcan (lambda (p) (list "-F" p)) params))))
				(with-current-buffer (get-buffer-create (plist-get o :buffer))
					(erase-buffer))
				(plist-put
				 o :process
				 (make-process
					:name "whisper-curl"
					:command command
					:buffer (plist-get o :buffer)
					:coding 'utf-8
					:sentinel
					(lambda (process event)
						(with-current-buffer (process-buffer process)
							(let ((current sacha-whisper--queue-item))
								(when (and (get-buffer (plist-get current :buffer))
													 (string-equal "finished\n" event))
									(with-current-buffer (plist-get current :buffer)
										(goto-char (point-min))
										(plist-put current :results
															 (or
																(condition-case nil
																		(gethash "text" (json-parse-buffer))
																	(error ""))
																"(error)"))))))
						(sacha-whisper-process-queue-result))))
				(plist-put o :command (string-join command " "))
				(with-current-buffer (process-buffer (plist-get o :process))
					(setq-local sacha-whisper--queue-item o)
					(setq-local whisper--temp-file (plist-get o :file))
					(whisper--store-process-info (current-buffer)))))))
(defvar-local sacha-whisper--queue-item nil)

;;;###autoload
(defun sacha-whisper-reprocess-queue ()
	(interactive)
	(setq whisper--marker (point-marker) whisper--point-buffer (current-buffer))
	(mapc (lambda (o)
					(when (process-live-p (plist-get o :process))
						(kill-process (plist-get o :process)))
					(when (get-buffer (plist-get o :buffer))
						(kill-buffer (plist-get o :buffer)))
					(plist-put o :process nil)
					(plist-put o :results nil))
				sacha-whisper--queue)
	(sacha-whisper-process-queue))

;;;###autoload
(defun sacha-whisper-clear-queue ()
	(interactive)
	(mapc (lambda (o)
					(when (process-live-p (plist-get o :process))
						(kill-process (plist-get o :process)))
					(when (get-buffer (plist-get o :buffer))
						(kill-buffer (plist-get o :buffer)))
					(plist-put o :process nil)
					(plist-put o :results nil))
				sacha-whisper--queue)
	(setq sacha-whisper--queue nil))

(defvar-keymap sacha-whisper-simulated-continuous-mode-map
	:doc "Keymap for sacha-minor-mode."
	"S-<f2>" #'sacha-whisper-continue
	)

(define-minor-mode sacha-whisper-simulated-continuous-mode
	"Simulate continuous speech recognition by queuing."
	:lighter "W"
	(if sacha-whisper-simulated-continuous-mode
			(message "Start speaking...")
		(message "All done.")
		(sacha-whisper-done)))

;; Queuing multiple transcriptions with whisper.el speech recognition:1 ends here

;; [[file:../Sacha.org::#writing-and-editing-speech-recognition-switch-task][Switch task:1]]
;;;###autoload
(defmacro sacha-whisper-org-capture (filename function docstring template message)
	"Register FUNCTION to be autoloaded from FILENAME to capture to TEMPLATE.
Display MESSAGE."
	`(defun ,function (text)
			 ,docstring
			 (let ((sacha-org-quick-task t)
						 (screenshot (sacha-screenshot-current-screen)))
				 ;; take a screenshot too
				 (org-capture-string
					(if (get-text-property 0 'file text)
							(format "%s %s %s"
											text
											(org-link-make-string (concat "audio:" (get-text-property 0'file text))
																						"▶️")
											(org-link-make-string (concat "file:" screenshot) "screenshot"))
						(format "%s %s"
										text
										(org-link-make-string (concat "file:" screenshot) "screenshot")))
					,template))
			 (message ,message text)
			 ""))

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-switch-task-to
 "Save the rest of this text to my inbox and clock into it."
 "wi"
 "Switched to: %s")

;;;###autoload
(defun sacha-whisper-start-a-note (text)
	"Create a note in my inbox."
	(sacha-whisper-switch-task-to text)
	(org-clock-goto)
	(org-end-of-subtree)
	(unless (bolp) (insert "\n\n"))
	"")

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-task-today
 "Make a task for today."
 "wT"
 "Today: %s")

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-task-someday
 "Make a task for someday."
 "wt"
 "Someday: %s")

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-note
 "Make a note."
 "wn"
 "Note: %s")

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-task-tomorrow
 "Make a task for tomorrow."
 "w>"
 "Tomorrow: %s")

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-task-next-week
 "Make a task for next-week."
 "ww"
 "Next week: %s")

;;;###autoload
(sacha-whisper-org-capture
 "sacha-whisper"
 sacha-whisper-task-next-month
 "Make a task for next month."
 "wm"
 "Next month: %s")


;; Switch task:1 ends here

;; [[file:../Sacha.org::#writing-and-editing-speech-recognition-scratch-that][Scratch that:1]]
;;;###autoload
(defun sacha-whisper-scratch-that (text)
"Cancel the utterance if I end it with \"scratch that.\""
(when (string-match "^\\(.*\\)\\(?:scratch\\|sketch\\) that\\.? *$" text)
	      (if (= (length (match-string 1 text)) 0)
			      ;; beginning; look backwards and erase the last utterance
			      (let ((pos (point)))
				      (skip-syntax-backward " ")
				      (if (get-text-property (point) 'file)
						      (if (next-single-property-change (point) 'file)
								      (progn
									      (backward-char)
									      (setq pos (point)))
							      (setq pos (point-max)))
					      (backward-char))
				      (when (get-text-property (point) 'file)
					      (kill-region (previous-single-property-change (point) 'file)
											       pos)))
		      (message "Scratched: %s (%s)" (or (match-string 1 text) "")
						       whisper--temp-file))
	      (setq text nil))
      text)
;; Scratch that:1 ends here

;; [[file:../Sacha.org::#writing-and-editing-speech-recognition-expanding-yasnippet-by-voice][Expanding yasnippets by voice in Emacs and other applications:1]]

(declare-function subed-word-data-compare-normalized-string-distance "subed-word-data")

;;;###autoload
(defun sacha-whisper-maybe-expand-snippet (text)
"Add to `whisper-insert-text-at-point'."
(if (and text
	 (string-match
	  "^ok\\(?:ay\\)?[,\\.]? \\(.+\\)" text))
  (let* ((name
	  (downcase
	   (string-trim
	    (replace-regexp-in-string "[,\\.]" "" (match-string 1 text)))))
	 (matching
	  (seq-find (lambda (o)
		      (subed-word-data-compare-normalized-string-distance
		       name
		       (downcase (yas--template-name o))))
		    (yas--all-templates (yas--get-snippet-tables)))))
    (if matching
	(progn
	  (if (frame-focus-state)
	      (progn
		(yas-expand-snippet matching)
		nil)
	    ;; In another application
	    (with-temp-buffer
	      (yas-minor-mode)
	      (yas-expand-snippet matching)
	      (buffer-string))))
      text))
  text))
;; Expanding yasnippets by voice in Emacs and other applications:1 ends here

(provide 'sacha-whisper)
;;; sacha-whisper.el ends here
