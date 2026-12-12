;;; emacsconf-ical.el ---  ical export  -*- lexical-binding: t; -*-

;; Copyright (C) 2021  Sacha Chua

;; Author: Sacha Chua <sacha@sachachua.com>
;; Keywords: multimedia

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

(defvar emacsconf-ical-public-directory (concat "/ssh:orga@media.emacsconf.org:/var/www/media.emacsconf.org/" emacsconf-year)
  "Directory to post ics files to.")

(defun emacsconf-ical-send-via-email ()
  (interactive)
  (let ((ical-file (expand-file-name
                    (concat (org-entry-get (point) "SLUG") ".ics")
                    (expand-file-name "ics" (file-name-directory emacsconf-org-file))))
        (ical-entry (emacsconf-ical-convert-entry-to-string (format-time-string "%Y%m%dT%H%M%SZ" nil t))))
    (with-temp-file ical-file
      (insert ical-entry))
    (emacsconf-mail-speaker "Calendar entry")
    (mml-attach-file ical-file)))

(defun emacsconf-ical-convert-entry-to-string (&optional updated talk)
  (string-join 
   (list
    "BEGIN:VCALENDAR"
    "VERSION:2.0"
    "PRODID:EmacsConf"
    (concat "X-WR-CALNAME:EmacsConf " emacsconf-year)
    "X-WR-CALNAME:EmacsConf"
    "CALSCALE:GREGORIAN"
    "METHOD:PUBLISH"
    (emacsconf-ical-format-talk (or talk (emacsconf-get-talk-info-for-subtree)) updated)
    "END:VCALENDAR")
   "\r\n"))

(defun emacsconf-ical-fold (s)
	(replace-regexp-in-string
	 "\r\n$" ""
	 (replace-regexp-in-string
		"\n" "\r\n"
		(string-trim
		 (org-icalendar-fold-string
			(org-icalendar-cleanup-string
			 s))))))

(defun emacsconf-ical-format-talk (o &optional updated)
  (string-join
   (delq
    nil
    (list
     "BEGIN:VEVENT"
		 (emacsconf-ical-fold
			(concat "SUMMARY:" (plist-get o :title)
							(emacsconf-surround " - " (plist-get o :speakers) "" "")))
     "ORGANIZER:EmacsConf"
     (concat "LOCATION:" (plist-get (emacsconf-get-track (plist-get o :track)) :watch))
		 (if (plist-get o :uuid)
				 (concat "UID:" (plist-get o :uuid))
			 (concat "UID:" emacsconf-id "-" emacsconf-year "-" (plist-get o :slug)))
     (concat "URL:" (plist-get o :absolute-url))
     (concat "DTSTART:" (format-time-string "%Y%m%dT%H%M%SZ" (plist-get o :start-time) t))
     (concat "DTEND:" (format-time-string "%Y%m%dT%H%M%SZ" (plist-get o :end-time) t))
     (if updated (concat "DTSTAMP:" updated))
			(emacsconf-ical-fold
				(emacsconf-replace-plist-in-string
				 (append o
								 (list
									:year emacsconf-year
									:watch-url (plist-get (emacsconf-get-track (plist-get o :track)) :watch)
									:stream (plist-get (emacsconf-get-track (plist-get o :track)) :stream)
									:bbb-private
									(if (and (plist-get o :backstage)
													 (string= "live" (plist-get o :qa-type)))
											(format "BigBlueButton private link with modcode: %s\n\n" (plist-get o :bbb-backstage))
											"")
									:replay
									(if (plist-get o :video-file) "There is a pre-recorded video for this talk, so it should be available from ${absolute-url} shortly after the talk starts."
										(format "This talk is live. We'll upload it to %s%s by January or so. You can subscribe to emacsconf-discuss for updates: https://lists.gnu.org/mailman/listinfo/emacsconf-discuss"
														emacsconf-media-base-url
														emacsconf-year))
									:speaker-text (emacsconf-surround
																 (if (length= (plist-get o :speakers) 1) "\nSpeaker: " "\nSpeakers: ")
																 (plist-get o :speakers)
																 "" "")))
				 "DESCRIPTION:${absolute-url}${speaker-text}

Times are approximate and may change. Please check the talk webpage for details and other resources.

Watch live using a streaming media player. Some examples:
mpv ${stream}
vlc ${stream}
ffplay ${stream}

or watch using the web-based player: ${watch-url}

${bbb-private}Q&A: ${qa-info}

${replay}

Description:
${markdown}
"))
     "END:VEVENT"))
   "\r\n"))

(defun emacsconf-format-as-ical (emacsconf-info &optional title)
  (require 'ox-icalendar)
  (let ((updated (format-time-string "%Y%m%dT%H%M%SZ" nil t)))
    (string-join 
     (list
      "BEGIN:VCALENDAR"
      "VERSION:2.0"
      (concat "PRODID:" emacsconf-name "-" emacsconf-year (emacsconf-surround "-" title "" ""))
			(concat "X-WR-CALNAME:" emacsconf-name " " emacsconf-year (emacsconf-surround " " title "" ""))
			"CALSCALE:GREGORIAN"
      "METHOD:PUBLISH"
      (mapconcat
			 (lambda (o) (emacsconf-ical-format-talk o updated))
			 (emacsconf-publish-prepare-for-display (emacsconf-filter-talks emacsconf-info))
       "\r\n")
      "END:VCALENDAR")
     "\r\n")))

;;;###autoload
(defun emacsconf-ical-generate-all ()
  (interactive)
  (let* ((emacsconf-talk-info-functions (append emacsconf-talk-info-functions (list 'emacsconf-get-abstract-from-wiki)))
         (info (emacsconf-get-talk-info)))
    (emacsconf-ical-generate-main info)
    (emacsconf-ical-generate-tracks info)))

(defun emacsconf-ical-generate-main (&optional info)
  (with-temp-file (expand-file-name "emacsconf.ics"
                                    (or emacsconf-ical-public-directory
                                        (expand-file-name emacsconf-year emacsconf-directory)))
    (insert (emacsconf-format-as-ical (emacsconf-publish-prepare-for-display (or info (emacsconf-get-talk-info)))))))

(defun emacsconf-ical-generate-tracks (&optional info)
  (interactive)
  (mapc (lambda (entry)
          (let ((track (emacsconf-get-track (car entry))))
            (when track
              (with-temp-file (expand-file-name (format "emacsconf-%s.ics" (plist-get track :id))
                                                (or emacsconf-ical-public-directory
                                                    (expand-file-name emacsconf-year emacsconf-directory)))
                (insert (emacsconf-format-as-ical (cdr entry)
																									(plist-get track :name)))))))
        (seq-group-by (lambda (o) (plist-get o :track)) (emacsconf-publish-prepare-for-display (or info (emacsconf-get-talk-info))))))

(defvar emacsconf-ical-organizer "CN=EmacsConf:mailto:emacsconf-org@gnu.org")

(defun emacsconf-ical-format-checkin-for-talk (o &optional updated)
	"Format the check-in details for talk."
	(setq updated (or updated (format-time-string "%Y%m%dT%H%M%SZ" nil t)))
	(unless (member (plist-get o :qa-type) '("none" "email"))
		(setq o (append
						 (list
							:conf-year emacsconf-year
							:base-url emacsconf-base-url
							:conf-name emacsconf-name
							:checkin-minutes emacsconf-checkin-minutes
							:checkin-time-fmt (emacsconf-timezone-strings-combined (plist-get o :checkin-time) (plist-get o :timezone) "%-I:%M %p")
							:help emacsconf-help-email
							:start-time-fmt (emacsconf-timezone-strings-combined (plist-get o :start-time) (plist-get o :timezone) "%-I:%M %p")
							:live-time-fmt (emacsconf-timezone-strings-combined (plist-get o :live-time) (plist-get o :timezone) "%-I:%M %p")
							:chat (format "%s?join=%s,%s"
														emacsconf-chat-base
														(plist-get o :channel)
														emacsconf-erc-org-channel))
						 o))
		(string-join
		 (delq
			nil
			(list
			 "BEGIN:VEVENT"
			 (emacsconf-ical-fold
				(format "SUMMARY:%s: Check in for %s"
								emacsconf-name
								emacsconf-year
								(plist-get o :title)))
			 (concat "ORGANIZER;" emacsconf-ical-organizer)
			 (concat "LOCATION:" emacsconf-erc-org-channel)
			 (when (plist-get o :email)
				 (mapconcat (lambda (email)
											(string-trim (replace-regexp-in-string
																		"\n" "\r\n"

																		(org-icalendar-fold-string
																		 (concat "ATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION:"
																						 (emacsconf-ical-fold (format "mailto:%s"
																														(car email)
																														(car email))))))))
										(mail-header-parse-addresses (plist-get o :email))
										"\r\n"))
			 (if (plist-get o :uuid)
					 (concat "UID:" (plist-get o :uuid))
				 (concat "UID:" emacsconf-id "-" emacsconf-year "-" (plist-get o :slug)))
			 (concat "URL:" (plist-get o :absolute-url))
			 (concat "DTSTART:" (format-time-string "%Y%m%dT%H%M%SZ" (plist-get o :checkin-time) t))
			 (concat "DTEND:" (format-time-string
												 "%Y%m%dT%H%M%SZ"
												 (or (plist-get o :live-end-time)
														 (time-add
															(plist-get o :checkin-time)
															(seconds-to-time
															 (* 60
																	(+ emacsconf-checkin-minutes
																		 emacsconf-schedule-default-buffer-minutes-for-live-q-and-a)))))
												 t))
			 (if updated (concat "DTSTAMP:" updated))
			 (if updated (format "SEQUENCE:%d" (float-time (date-to-time updated))))
			 (if updated (concat "LAST-MODIFIED:" updated))
			 (emacsconf-ical-fold
				(emacsconf-replace-plist-in-string
				 (append
					(list :checkin-channel emacsconf-erc-checkin-channel)
					o)
				 (cond
					((not (plist-get o :video-time)) ; live talk
					 "DESCRIPTION:Thank you for contributing to ${conf-name} ${conf-year}!

CHECK-IN TIME:
${checkin-time-fmt}

Please check in at least ${checkin-minutes} minutes from your go-live time so that we can help you get settled in. You can check in by joining ${checkin-channel} on Libera.Chat and letting us know you're there. You can use your favorite IRC client or the web chat at ${checkin-chat-url}
(set your nick on the login screen or with the \"/nick YourName\" command)

After we connect, you can go to ${bbb-room-with-code} and get ready to do your live presentation at the following time.

GO-LIVE:
${live-time-fmt}

If you'd like to keep an eye on the questions/conversations outside the BigBlueButton room (totally optional, might be easier if you have a second screen):
${pad-url}
${channel} (${webchat-url})

More details about the process and what to expect: ${base-url}${conf-year}/speakers/
Times may shift slightly. We'll let you know after you check in, and we'll email you if there are big changes or if we move your talk earlier.

If you're having trouble checking in, please contact us at ${help}.
"
					 )
					((string= (plist-get o :qa-type) "live") ; pre-recorded, has BBB Q&A
					 "DESCRIPTION:Thank you for contributing to ${conf-name} ${conf-year}!

CHECK-IN TIME:
${checkin-time-fmt}

Please check in at least ${checkin-minutes} minutes from your go-live time so that we can help you get settled in. You can check in by joining ${checkin-channel} on Libera.Chat and letting us know you're there. You can use your favorite IRC client or the web chat at ${checkin-chat-url}
(set your nick on the login screen or with the \"/nick YourName\" command)

After we connect, you can go to ${qa-backstage-url-direct} and get ready to go live after your talk.

GO-LIVE:
${live-time-fmt}

If you'd like to keep an eye on the questions/conversations outside the BigBlueButton room (totally optional, might be easier if you have a second screen):
${pad-url}
${channel} (${webchat-url})

You have a pre-recorded video, so it will start playing at
${start-time-fmt} on the stream. It is ${video-time} minutes long, and you'll go live after it finishes.

More details about the process and what to expect: ${base-url}${conf-year}/speakers/
Times may shift slightly. We'll let you know after you check in, and we'll email you if there are big changes or if we move your talk earlier.

If you're having trouble checking in, please contact us at ${help}."
					 )
					(t													 ; pre-recorded, IRC or Etherpad
					 "DESCRIPTION:Thank you for contributing to ${conf-name} ${conf-year}!

CHECK-IN TIME:
${checkin-time-fmt}

Please check in at least ${checkin-minutes} minutes from your go-live time so that we can help you get settled in. You can check in by joining ${checkin-channel} on Libera.Chat and letting us know you're there. You can use your favorite IRC client or the web chat at ${checkin-chat-url}
(set your nick on the login screen or with the \"/nick YourName\" command)

After we connect, you can go to ${qa-backstage-url-direct} and get ready to go live.
GO-LIVE:
${live-time-fmt}

If you'd like to keep an eye on the questions/conversations outside the BigBlueButton room (totally optional, might be easier if you have a second screen):
${pad-url}
${channel} (${webchat-url})

You have a pre-recorded video, so it will start playing at
${start-time-fmt} on the stream. It is ${video-time} minutes long, and you'll go live after it finishes.

More details about the process and what to expect: ${base-url}${conf-year}/speakers/
Times may shift slightly. We'll let you know after you check in, and we'll email you if there are big changes or if we move your talk earlier.

If you're having trouble checking in, please contact us at ${help}.
"))
				 ))
			 "END:VEVENT"))
		 "\r\n")))

(defun emacsconf-ical-generate-checkin (talk)
	"Create a backstage iCal file for TALK.
It spans from check-in time to the time of the next talk.
In the body, it includes the Q&A information.
"
	(let ((updated (format-time-string "%Y%m%dT%H%M%SZ" nil t))
				(filename (expand-file-name (concat (plist-get talk :file-prefix) "--backstage--checkin.ics") emacsconf-cache-dir)))
		(write-region
		 (string-join
			(list
       "BEGIN:VCALENDAR"
       "VERSION:2.0"
       (concat "PRODID:-//" emacsconf-name "//" emacsconf-year "//EN")
			 (concat "X-WR-CALNAME:" emacsconf-name " " emacsconf-year (emacsconf-surround " " (plist-get talk :slug) "" ""))
			 "CALSCALE:GREGORIAN"
       "METHOD:REQUEST"
			 (emacsconf-ical-format-checkin-for-talk talk updated)
       "END:VCALENDAR")
			"\r\n")
		 nil
		 filename)
		filename))

;;;###autoload
(defun emacsconf-ical-generate-all-checkins ()
  "Generate all checkin files."
  (interactive)
	(let ((emacsconf-publishing-phase 'conference))
		(mapc (lambda (o)
						(unless (member (plist-get o :qa-type) '("none" "email"))
							(emacsconf-ical-generate-checkin o)))
					(emacsconf-publish-prepare-for-display (emacsconf-get-talk-info)))))

(provide 'emacsconf-ical)
