;;; emacsconf-test.el ---  validation functions  -*- lexical-binding: t; -*-



;; Copyright (C) 2021  Sacha Chua

;; Author: Sacha Chua <sacha@sachachua.com>
;; Keywords:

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

(require 'ert)

(ert-deftest emacsconf-spookfox-all-talks-have-bbb-rooms ()
	"All talks should have BBB rooms."
	(expect (seq-some (lambda (o) (null (plist-get o :bbb-room)))
										(emacsconf-get-talk-info))
					:to-be nil))

(ert-deftest emacsconf-pad-all-talks-should-have-pads ()
	"All talks should have Etherpads."
	(expect (seq-some (lambda (o) (null (emacsconf-pad-get-text (emacsconf-pad-id o))))
										(emacsconf-get-talk-info))
					:to-be nil))


(ert-deftest emacsconf-missing-checkins ()
  "Tests `emacsconf-missing-checkins'."
  (should (equal
					 (emacsconf-slugs (emacsconf-missing-checkins
										`((:slug "future"
														 :status "WAITING_TO_STREAM"
														 :qa-type "live"
														 :checkin-time ,(time-add (current-time) (seconds-to-time (* 45 60))))
											(:slug "still-okay"
														 :status "WAITING_TO_STREAM"
														 :qa-type "live"
														 :checkin-time ,(time-add (current-time) (seconds-to-time (* 10 60))))
											(:slug "checked-in"
														 :status "WAITING_TO_STREAM"
														 :qa-type "live"
														 :check-in ,(time-subtract (current-time) (seconds-to-time (* 10 60)))
														 :checkin-time ,(time-subtract (current-time) (seconds-to-time (* 5 60))))
											(:slug "worry"
														 :qa-type "live"
														 :status "WAITING_TO_STREAM"
														 :checkin-time ,(time-subtract (current-time) (seconds-to-time (* 5 60))))
											(:slug "no-qa"
														 :qa-type "email"
														 :status "WAITING_TO_STREAM"
														 :checkin-time ,(time-subtract (current-time) (seconds-to-time (* 5 60)))))))
					 "worry")))

(ert-deftest emacsconf-dashboard-missing-checkins ()
  "Tests `emacsconf-dashboard-missing-checkins'."
  (should (equal (emacsconf-dashboard-missing-checkins
									`((:slug "future"
													 :status "WAITING_TO_STREAM"
													 :qa-type "live"
													 :checkin-time ,(time-add (current-time) (seconds-to-time (* 45 60))))
										(:slug "still-okay"
													 :status "WAITING_TO_STREAM"
													 :qa-type "live"
													 :checkin-time ,(time-add (current-time) (seconds-to-time (* 10 60))))
										(:slug "checked-in"
													 :status "WAITING_TO_STREAM"
													 :qa-type "live"
													 :check-in ,(time-subtract (current-time) (seconds-to-time (* 10 60)))
													 :checkin-time ,(time-subtract (current-time) (seconds-to-time (* 5 60))))
										(:slug "worry"
													 :qa-type "live"
													 :status "WAITING_TO_STREAM"
													 :live-time ,(time-add (current-time) (seconds-to-time (* 25 60)))
													 :checkin-time ,(time-subtract (current-time) (seconds-to-time (* 5 60))))
										(:slug "no-qa"
													 :qa-type "email"
													 :status "WAITING_TO_STREAM"
													 :checkin-time ,(time-subtract (current-time) (seconds-to-time (* 5 60))))))
								 t)))

(ert-deftest emacsconf-replace-plist-in-string ()
  "Tests `emacsconf-replace-plist-in-string'."
  (should (equal (emacsconf-replace-plist-in-string
									'(:foo
										"value1"
										:bar
										"value2")
									"${foo} has the value ${bar}")
								 "value1 has the value value2"))
	(should (equal (emacsconf-replace-plist-in-string
									'(:foo
										"value1"
										:bar
										"value2")
									"\\foo has the value \\bar"
									'latex)
								 "value1 has the value value2")))

(ert-deftest emacsconf-filter-plist-by-field ()
  "Tests `emacsconf-filter-plist-by-
to our stream.field'."
  (should (equal (emacsconf-filter-plist-by-field
									'(:a 1 :b 2 :c 3)
									'(:a :c))
								 '(:a 1 :c 3))))

(ert-deftest emacsconf-stream-heads-up-event ()
  "Tests `emacsconf-stream-heads-up-event'."
	(let* ((now (date-to-time "2026-12-04 18:00"))
				 (first-test (emacsconf-stream-heads-up-event 5 now '(:a 1 :b 2)))
				 (second-test (emacsconf-stream-heads-up-event '(5 2) now '(:a 1 :b 2))))
		(should
		 (string= (format-time-string
							 "%H:%M"
							 (plist-get (car first-test) :time))
							"17:55"))
		(should
		 (= (plist-get (car first-test) :minutes)
				5))
		(should
		 (string= (format-time-string
							 "%H:%M"
							 (plist-get (car second-test) :time))
							"17:55"))
		(should
		 (= (plist-get (car second-test) :minutes)
				5))
		(should
		 (string= (format-time-string
							 "%H:%M"
							 (plist-get (elt second-test 1) :time))
							"17:58"))
		(should
		 (= (plist-get (elt second-test 1) :minutes)
				2))))

(ert-deftest emacsconf-include-next-talks ()
	(let ((talks (emacsconf-include-next-talks
								(list
								 (list
									:start-time (parse-time-string "2026-12-12 9:00")
									:status "TO_STREAM"
									:slug "test"
									:track "General")
								 (list
									:track "General"
									:status "TO_STREAM"
									:start-time (parse-time-string "2026-12-12 10:00")
									:slug "test2"))
								1)))
		(should
		 (string=
			(plist-get (car (plist-get (car talks) :next-talks)) :slug)
			"test2")
		 )))

(defun emacsconf-test-stream-events (&optional now)
  "Return some test data."
  (let* ((now (or now (current-time)))
				 (emacsconf-stream-before-live-heads-up 1)
				 (emacsconf-stream-before-next-talk-heads-up '(2 1))
				 (emacsconf-checkin-minutes 4)
				 (emacsconf-stream-before-live-confirm-checkin 2)
				 (live1 (time-add now (seconds-to-time (* (+ emacsconf-checkin-minutes 2) 60))))
				 (checkin1 (seconds-to-time (- (time-to-seconds live1) (* emacsconf-checkin-minutes 60))))
				 (confirm1 (seconds-to-time (- (time-to-seconds live1) (* emacsconf-stream-before-live-confirm-checkin 60))))
				 (info
					(list
					 (list
						:checkin-time checkin1
						:confirm-checkin-time confirm1
						:live-time live1
						:start-time live1
						:status "TO_STREAM"
						:slug "sat-hallway"
						:bbb-room-id "https://bbb.emacsverse.org/rooms/emacsconf"
						:speakers "Speakers"
						:qa-type "live"
						:title "First talk"
						:qa-backstage-url "https://example.com/1"
						:track "General")
					 (list
						:track "General"
						:status "TO_STREAM"
						:title "Second talk"
						:speakers "Other speakers"
						:qa-type "live"
						:bbb-room-id "https://bbb.emacsverse.org/rooms/sacha"
						:checkin-time (time-add now (seconds-to-time 420))
						:confirm-checkin-time (time-add now (seconds-to-time 480))
						:live-time (time-add now (seconds-to-time 820))
						:start-time (time-add now (seconds-to-time 820))
						:qa-backstage-url "https://example.com/2"
						:slug "communty")
					 )))
		(emacsconf-stream-events nil nil info)))

(ert-deftest emacsconf-stream-events ()
	(let* ((now (current-time))
				 (events (emacsconf-test-stream-events now))
				 (summary (mapcar (lambda (o)
														(list
														 (time-to-seconds (subtract-time (plist-get o :time) now))
														 (plist-get o :type)
														 (plist-get o :minutes)
														 (plist-get o :slug)

														 ;; (format-time-string "%H:%M" (plist-get o :time))
														 ;; (plist-get o :text)
														 )
														)
													events)))
		(should (equal summary
									 '((60.0 checkin nil "test")
										 (120.0 before-live 1 "test")
										 (420.0 checkin nil "test2")
										 (700.0 before-next 2 "test")
										 (760.0 before-live 1 "test2") (760.0 before-next 1 "test"))))
		events))

(defun emacsconf-test-schedule-reminders ()
  "Test `emacsconf-stream-schedule-reminders'."
	(emacsconf-stream-schedule-reminders (emacsconf-test-stream-events)))

(provide 'emacsconf-test)
