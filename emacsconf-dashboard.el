;;; emacsconf-dashboard.el --- Keep track of things  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Sacha Chua

;; Author: Sacha Chua <sacha@sachachua.com>
;; Keywords: comm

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

;;

;;; Code:


;;; Icecast

(defvar emacsconf-dashboard-icecast-stats-url "https://live0.emacsconf.org/emacsconf/status-json.xsl")
(defvar emacsconf-dashboard-icecast-stats nil)
(defvar emacsconf-dashboard-icecast-streams
	'("gen"
		"gen-480p"
		"dev"
		"dev-480p")
	"Streams expected.")
(defface emacsconf-dashboard-dimmed '((t :inherit org-agenda-dimmed-todo-face))
	"Dimmed, doesn't need attention.")

(defun emacsconf-dashboard-stale-p (stats threshold)
	"Check STATS to see if they are within THRESHOLD seconds."
	(not (time-less-p (time-subtract (current-time) (car stats))
										(seconds-to-time (* 2 threshold)))))

(defun emacsconf-dashboard-format-stale (stats threshold rerun)
	"Check STATS to see if they are within THRESHOLD seconds.
RERUN otherwise."
	(cond
	 ((null stats)
		(concat
		 (buttonize (propertize "???" 'face 'compilation-error) rerun) " "))
	 ((emacsconf-dashboard-stale-p stats threshold)
		(concat
		 (buttonize (propertize "OLD" 'face 'compilation-error) rerun) " "))
	 (t "")))

(defvar emacsconf-dashboard-frequency 60)
(defun emacsconf-dashboard-icecast-format-stats ()
	"Format `emacsconf-dashboard-icecast-stats'."
	(concat
	 (emacsconf-dashboard-format-stale
		emacsconf-dashboard-icecast-stats
		emacsconf-dashboard-frequency
		#'emacsconf-dashboard)
	 (if emacsconf-dashboard-icecast-stats
			 (mapconcat
				(lambda (id)
					(if-let* ((entry
								 (seq-find
									(lambda (o)
										(string= (file-name-base (alist-get 'listenurl o))
														 id))
									(cdr emacsconf-dashboard-icecast-stats))))
							(buttonize
							 (format "%s %d/%d"
											 id
											 ;; Icecast's JSON calls this "listeners"
								 (or (alist-get 'listeners entry) (alist-get 'listener entry) 0)
											 (alist-get 'listener_peak entry 0))
							 (lambda (id)
								 (shell-command
									(format "~/bin/focus-or-launch mpv-%s &"
													(shell-quote-argument id)))))
						;; TODO: buttonize
							(propertize id 'font-lock-face 'compilation-error)))
				emacsconf-dashboard-icecast-streams
				", "))
	 ""))

;; (insert (emacsconf-dashboard-icecast-format-stats))

(defvar emacsconf-dashboard-sync t)
(defun emacsconf-dashboard-icecast-stats ()
  "Retrieve stats."
	(interactive)
	(let ((json-array-type 'list)
				(json-object-type 'alist)
				(success-func
				 (cl-function
					(lambda (&key data &allow-other-keys)
						(setq emacsconf-dashboard-icecast-stats
									(cons (current-time)
												(alist-get 'source (alist-get 'icestats data))))))))
		(if emacsconf-dashboard-sync
				(funcall success-func
								 :data
								 (request-response-data
									(request emacsconf-dashboard-icecast-stats-url
										:parser #'json-read
										:sync t)))
			(request emacsconf-dashboard-icecast-stats-url
				:parser #'json-read
				:success success-func))))

;;; YouTube

(defvar emacsconf-dashboard-youtube-live-ids
	'(("test" . "53SxFKpbKDE")
		("test2" . "RGpbXJW-4qE")
		("test-dev" . "wTeZIOLyT7s"))
	"Alist of (label . ID).")
(defvar emacsconf-dashboard-youtube-stats nil "Stats.")

(defun emacsconf-dashboard-youtube-stats ()
  "Fetch YouTube stats."
	(let ((json-array-type 'list)
				(json-object-type 'alist))
		(setq emacsconf-dashboard-youtube-stats
					(cons (current-time)
								(alist-get 'items
													 (request-response-data
														(request
															(format "https://www.googleapis.com/youtube/v3/videos?part=snippet&id=%s&key=%s"
																			(url-hexify-string (mapconcat 'cdr emacsconf-dashboard-youtube-live-ids ","))
																			(url-hexify-string (getenv "GOOGLE_API_KEY")))
															:parser #'json-read
															:sync t)))))))

(defun emacsconf-dashboard-youtube-format-stats ()
	"Format `emacsconf-dashboard-icecast-stats'."
	(concat
	 (emacsconf-dashboard-format-stale
		emacsconf-dashboard-youtube-stats
		emacsconf-dashboard-frequency
		"(emacsconf-dashboard-youtube-stats)")
	 (if emacsconf-dashboard-youtube-stats
			 (mapconcat
				(lambda (row)
					(let* ((entry
									(seq-find
									 (lambda (o)
										 (string= (alist-get 'id o)
															(cdr row)))
									 (cdr emacsconf-dashboard-youtube-stats)))
								 (status (alist-get
													'liveBroadcastContent
													(alist-get 'snippet entry)))
								 (button
									(buttonize
									 (car row)
									 #'browse-url
									 (format "https://studio.youtube.com/video/%s/livestreaming" (cdr row))))
								 (button-face (if (string= status "live")
																	'emacsconf-dashboard-dimmed
																'compilation-error)))
						(add-face-text-property 0 (length button) button-face nil button)
						button))
				emacsconf-dashboard-youtube-live-ids
				", "))
	 ""))

(defvar emacsconf-dashboard-functions
	'(emacsconf-dashboard-icecast-stats
		emacsconf-dashboard-youtube-stats))

(defvar emacsconf-dashboard-events-time-thresholds nil ;; '(5 . 30)
	"Cons cell of (minutes-before and minutes-after) to display.")

(defvar emacsconf-dashboard-event-limit 8 "Number of upcoming events to show.")
(defun emacsconf-dashboard-format-events (&optional time)
	"Return events.
If TIME is used, choose events around that time."
  (let ((events (emacsconf-dashboard-events time)))
		(mapconcat
		 (lambda (o)
			 (let* ((talk (elt o 2))
							(talk-button (buttonize
														(plist-get talk :slug)
														#'emacsconf-go-to-talk
														(plist-get talk :slug)))
							(track-button
							 (buttonize
								(plist-get talk :track-id)
								(lambda (desktop-num)
									(shell-command (format "wmctrl -s %d &" (1- desktop-num))))
								(plist-get (emacsconf-get-track talk) :vnc-workspace)))
							(track-face
							 `(:foreground ,(plist-get (emacsconf-get-track talk) :color))))
				 (dolist (button (list talk-button track-button))
					 (add-face-text-property
						0 (length button)
						track-face
						nil button))
				 (format
					"%s %s %s %s%s"
					(propertize
					 (format-time-string "%H:%M" (elt o 0))
					 'countdown
					 (format-time-string "%FT%T%z" (elt o 0) t)
					 'track-id
					 (plist-get talk :track-id)
					 'font-lock-face
					 (if (time-less-p (elt o 0) (or time (current-time)))
							 'font-lock-comment-face))
					track-button
					talk-button
					(elt o 1)
					(propertize (concat "; " (plist-get talk :speakers))
											'face 'emacsconf-dashboard-dimmed))))
		 (seq-take events emacsconf-dashboard-event-limit)
		 "\n")))

(defun emacsconf-dashboard-events (&optional time)
	"Return events.
If TIME is used, choose events around that time."
	(let ((info (emacsconf-publish-prepare-for-display (emacsconf-get-talk-info)))
				(time (or time (current-time)))
				(start-threshold
				 (and (car emacsconf-dashboard-events-time-thresholds)
							(time-subtract
							 (or time (current-time))
							 (seconds-to-time (* (car emacsconf-dashboard-events-time-thresholds) 60)))))
				(end-threshold
				 (and (cdr emacsconf-dashboard-events-time-thresholds)
							(time-add
							 (or time (current-time))
							 (seconds-to-time (* (car emacsconf-dashboard-events-time-thresholds) 60)))))
				events)
		;; make a list of events
		(mapc
		 (lambda (o)
			 (when (or (string= (plist-get o :qa-type) "live")
								 (plist-get o :live))
				 (push (list (plist-get o :checkin-time)
										 "check in"
										 o)
							 events))
			 (if (plist-get o :video-file)
					 (progn
						 (push (list (plist-get o :start-time)
												 (propertize "play" 'face 'emacsconf-dashboard-dimmed)
												 o)
									 events)
						 (when (plist-get o :qa-time)
							 (push (list (plist-get o :qa-time)
													 (format "%s q&a"
																	 (if (equal (plist-get o :qa-type) "live")
																			 "LIVE"
																		 (plist-get o :qa-type)))
													 o)
										 events)))
				 (push (list (plist-get o :start-time)
										 "LIVE"
										 o)
							 events)))
		 info)
		(setq events (seq-filter (lambda (o)
															 (and
																(or (null start-threshold)
																		(not (time-less-p (car o) start-threshold)))
																(or (null end-threshold)
																		(time-less-p (car o) end-threshold))))
														 events))
		(setq events
					(sort events :key 'car :lessp 'time-less-p :in-place t))))

(defvar emacsconf-dashboard-erc-channels '(("org" . "#emacsconf-org")
												("gen" . "#emacsconf-gen")
												("dev" . "#emacsconf-dev")
												("hal" . "#emacsconf")))
(defvar emacsconf-dashboard-erc-last-messages nil)
(defvar emacsconf-dashboard-erc-alerts nil)

(defvar emacsconf-dashboard-alert-regexp "help\\|sacha\\|sasha\\|not working\\|broken" "Regexp matching attention.")
(defun emacsconf-dashboard-erc-check-messages (string)
	"Save STRING."
	(when (member (buffer-name) (mapcar 'cdr emacsconf-dashboard-erc-channels))
		(let ((current (alist-get (buffer-name) emacsconf-dashboard-erc-last-messages nil nil 'string=))
					(case-fold-search nil))
			(when (string-match emacsconf-dashboard-alert-regexp string)
				(setf (alist-get (buffer-name) emacsconf-dashboard-erc-alerts nil nil 'string=)
							(cons (current-time) string)))
			(setf (alist-get (buffer-name) emacsconf-dashboard-erc-last-messages nil nil 'string=)
						(cons (current-time) string)))))

(with-eval-after-load 'erc
	(add-hook 'erc-insert-pre-hook 'emacsconf-dashboard-erc-check-messages))

(defun emacsconf-dashboard-erc-visit-and-clear (channel)
  "Visit and clear latest message."
  (switch-to-buffer-other-window channel)
	(setf (alist-get channel emacsconf-dashboard-erc-last-messages nil nil 'string=) nil)
	(setf (alist-get channel emacsconf-dashboard-erc-alerts nil nil 'string=) nil))

(defun emacsconf-dashboard-erc-string ()
	"Return links to channels and latest messages."
	(mapconcat
	 (lambda (group)
		 (let* ((current (alist-get (cdr group) emacsconf-dashboard-erc-last-messages nil nil 'string=))
						(alert (alist-get (cdr group) emacsconf-dashboard-erc-alerts nil nil 'string=))
						(button (buttonize
										 (format "#%s" (car group))
										 'emacsconf-dashboard-erc-visit-and-clear
										 (cdr group))))
			 (add-face-text-property
				0 (length button)
				(if alert
						'compilation-warning
					'emacsconf-dashboard-dimmed)
				nil button)
			 (string-trim
				(concat
				 button
				 (if current (concat " " (cdr current)) "")
				 (if alert (propertize (concat " " (cdr alert))
															 'face 'compilation-warning)
					 "")))))
	 emacsconf-dashboard-erc-channels
	 "\n"))







(defvar emacsconf-dashboard-bbb-last-check nil "Last timestamps reviewed.")

(defun emacsconf-dashboard-bbb-string ()
  "Return the status for BigBlueButton."
	(let* ((state (request-response-data
								 (request
									 "https://bbb.emacsverse.org/recording-state.json"
									 :sync t
									 :parser #'json-read
									 )))
				 (messages (reverse (alist-get 'messages state))))
		(mapconcat
		 (lambda (talk)
			 (let* ((workspace-id (emacsconf-dashboard-bbb-get-workspace (plist-get talk :slug)))
							(is-recording
							 (string= "RECORDING"
												(and (plist-get talk :internal-meeting-id)
														 (alist-get
															(intern (plist-get talk :internal-meeting-id))
															(alist-get 'state state)))))
							(message (seq-find
												;; TODO: filter by timestamp
												(lambda (o)
													(and
													 (string=
														(alist-get 'meetingId o)
														(plist-get talk :internal-meeting-id))
													 (> (alist-get 'time o)
															(or (alist-get (alist-get 'meetingId o)
																						 emacsconf-dashboard-bbb-last-check
																						 nil nil #'string=)
																	0))))
												messages))
							(talk-button
							 (buttonize
								(concat
								 (if is-recording
										 "rec "
									 "OFF ")
								 (if workspace-id
										 (format
											"%s: %s"
											workspace-id
											(plist-get talk :slug))
									 (plist-get talk :slug)))
								'emacsconf-dashboard-bbb-focus
								talk))
							(promote-button
							 (when workspace-id
								 (buttonize
									"<<"
									(lambda (slug)
										;; go to the current workspace
										(shell-command
										 (format
											"wmctrl -s %d && ~/bin/swap-xfce-workspaces.sh %d"
											(1- workspace-id)
											(plist-get
											 (emacsconf-get-track (emacsconf-resolve-talk slug))
											 :bbb-workspace)))
										(emacsconf-dashboard))
									(plist-get talk :slug)))))
				 (when (or message (not is-recording))
					 (add-face-text-property
						0 (length talk-button)
						'compilation-error nil
						talk-button))
				 (format
					"%s %s%s %s%s"
					talk-button
					(if (and workspace-id (> workspace-id 5))
							(concat promote-button " ")
						"")
					(plist-get talk :count)
					(plist-get talk :attendees)
					(if message
							(format "\n%s: %s"
											(propertize
											 (format-time-string "%H:%M"
																					 (seconds-to-time (alist-get 'time message)))
											 'face 'compilation-error)
											(alist-get 'message message))
						"")
					)))
		 (emacsconf-bbb-active-talks)
		 "\n")))

(defun emacsconf-dashboard (&optional time)
	"Display the dashboard.
If TIME is set, pretend that is the time."
	(interactive)
	(with-current-buffer (get-buffer-create "*emacsconf*")
		(run-hooks 'emacsconf-dashboard-functions)
		(erase-buffer)
		(setq truncate-lines t)
		(button-mode)
		(visual-line-mode -1)
		(insert
		 "Updated: " (format-time-string "%H:%M:%S") "\n"
		 "IC: " (emacsconf-dashboard-icecast-format-stats) "\n"
		 "YT: " (emacsconf-dashboard-youtube-format-stats) "\n"
		 (emacsconf-dashboard-erc-string) "\n"
		 (emacsconf-dashboard-format-events) "\n"
		 (emacsconf-dashboard-bbb-string)
		 (emacsconf-dashboard-missing-checkins))))

(defun emacsconf-dashboard-bbb-get-workspace (slug)
  "Return the virtual workspace for SLUG."
	(when (listp slug) (setq slug (plist-get slug :slug)))
	(let* ((windows (mapcar (lambda (s)
														(when (string-match "^\\(.+?\\) \\(.+?\\) \\(.+?\\) \\(.+\\)" s)
															(list (match-string 1 s)
																		(match-string 2 s)
																		(match-string 3 s)
																		(match-string 4 s))))
													(split-string (shell-command-to-string "wmctrl -lx") "\n")))
				 (window-id
					(and slug
							 (car
								(seq-find
								 (lambda (o) (and (elt o 2) (string-match (format "\\(bbb\\|pad\\)-%s" (regexp-quote slug)) (elt o 2))))
								 windows)))))
		(when window-id
			(1+
			 (string-to-number
				(elt (split-string (string-trim (shell-command-to-string (format "xprop -id %s _NET_WM_DESKTOP" window-id))) " ")
						 2))))))

;;;###autoload
(defun emacsconf-dashboard-bbb-focus (talk)
  "Jump to the workspace with that BBB session."
  (interactive (list (emacsconf-bbb-complete-active-bbb)))
	(setf (alist-get (plist-get talk :internal-meeting-id) emacsconf-dashboard-bbb-last-check
									 nil nil 'string=)
				(time-to-seconds))
	(when (plist-get talk :slug)
		(when-let* ((workspace (emacsconf-dashboard-bbb-get-workspace (plist-get talk :slug))))
			(shell-command (format "wmctrl -s %d"
														 (1-
															workspace)))))
	(emacsconf-dashboard))

(defvar emacsconf-dashboard-timer nil "Timer.")
(defvar emacsconf-dashboard-timer-interval 60 "Timer interval in seconds.")

;;;###autoload
(defun emacsconf-dashboard-start ()
  "Check dashboard regularly."
  (interactive)
	(unless (timerp emacsconf-dashboard-timer)
		(setq emacsconf-dashboard-timer (run-at-time emacsconf-dashboard-timer-interval emacsconf-dashboard-timer-interval 'emacsconf-dashboard)))
	(emacsconf-dashboard))

;;;###autoload
(defun emacsconf-dashboard-stop ()
  "Stop dashboard."
  (interactive)
	(when (timerp emacsconf-dashboard-timer)
		(cancel-timer emacsconf-dashboard-timer)))

(defun emacsconf-dashboard-missing-checkins (&optional info)
  "Report missing checkins."
	(if-let* ((missing (emacsconf-missing-checkins info)))
			(concat (propertize "Missing checkins: "
													'face 'compilation-error)
							(mapconcat
							 (lambda (o)
								 (buttonize (format "%s (%s in %d)"
																		(plist-get o :slug)
																		(plist-get o :qa-type)
																		(/ (time-to-seconds
																				(time-subtract (plist-get o :live-time)
																											 (current-time)))
																			 60))
														#'emacsconf-go-to-talk
														o))
							 missing
							 ", ")
							"\n"
							)
		""))

(provide 'emacsconf-dashboard)
;;; emacsconf-dashboard.el ends here
