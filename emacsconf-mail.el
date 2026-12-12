;;; emacsconf-mail.el --- Mail merge functions       -*- lexical-binding: t; -*-

;; Copyright (C) 2022  Sacha Chua

;; Author: Sacha Chua <sacha@sachachua.com>
;; Keywords: mail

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

;; The typical communication flow for speakers is:

;; - emacsconf-mail-review
;; - emacsconf-mail-accept-talk
;; - emacsconf-mail-upload-and-backstage-info
;; - emacsconf-mail-acknowledge-upload
;; - emacsconf-mail-captions-for-review
;; - emacsconf-mail-draft-schedule
;; - emacsconf-mail-intro-to-all
;; - emacsconf-mail-checkin-instructions-to-all
;; - emacsconf-mail-template-speakers-thanks-after-conference


;;; Code:

(defun emacsconf-mail-groups (&optional info)
	"Group all the talks by e-mail address."
	(setq info (seq-filter (lambda (o) (plist-get o :email))
												 (emacsconf-filter-talks (or info (emacsconf-get-talk-info)))))
	(seq-group-by (lambda (o) (plist-get o :email)) info))

(defun emacsconf-mail-complete-email-group (&optional info)
  "Return (email . (talk talk))."
  (setq info (emacsconf-filter-talks (or info (emacsconf-get-talk-info))))
	(save-window-excursion
    (let* ((grouped (emacsconf-mail-groups info))
           (talk (emacsconf-resolve-talk (emacsconf-complete-talk-info info)))
           (email (plist-get talk :email)))
      (assoc email grouped))))

(defvar emacsconf-mail-prepare-behavior nil "*Modify behavior for preparing messages.
String: insert into buffer with that name
t: insert into current buffer
'new-message: always create new message.")

(defun emacsconf-mail-update-reply-headers (template _ attrs fields)
	"Update the current reply with TEMPLATE, ATTRS, and FIELDS."
	(when (plist-get template :subject)
		(message-replace-header
		 "Subject"
		 (format "%s (was %s)"
						 (emacsconf-replace-plist-in-string attrs (or (plist-get template :subject) ""))
						 (message-field-value "Subject"))))
	(mapc (lambda (field)
					(when (plist-get template (car field))
						(message-replace-header
						 (cadr field)
						 (concat (emacsconf-replace-plist-in-string attrs (plist-get template (car field)))
										 (if (message-field-value (cadr field))
												 (format
													(if (string= (cadr field) "Subject")
															" (was %s)"
														", %s")
													(message-field-value (cadr field)))
											 "")))))
				fields))

(defun emacsconf-mail-prepare-for-batch-test (template email attrs fields)
	"Put the e-mail in the `emacsconf-mail-batch-test' buffer .
Compose it using TEMPLATE, EMAIL, and ATTRS."
	(with-current-buffer (cond ((eq emacsconf-mail-prepare-behavior t) (current-buffer))
														 ((stringp emacsconf-mail-prepare-behavior) (get-buffer-create emacsconf-mail-prepare-behavior)))
		(save-excursion
			(goto-char (point-max))
			(insert
			 "* " email "\n"
			 (string-join
				(seq-keep (lambda (field)
										(and (plist-get template (car field))
												 (concat (cadr field) ": "
																 (emacsconf-replace-plist-in-string attrs (plist-get template (car field)))
																 "\n")))
									(append '((:subject "Subject")) fields))
				"")
			 (string-trim (emacsconf-replace-plist-in-string attrs (plist-get template :body)))
			 "\n\n"
			 (make-string 50 ?-)
			 "\n"))
		(emacsconf-mail-merge-wrap (point) (point-max))
		(goto-char (point-max))
		(display-buffer (current-buffer))))

(defun emacsconf-mail-uniquify-headers ()
	"Make sure the mail headers contain unique values."
	(mapc (lambda (header)
					(when (message-field-value header)
						(message-replace-header
						 header
						 (string-join (seq-uniq (seq-map #'mail-strip-quoted-names
																							 (message-tokenize-header (message-field-value header)))
																		'string=) ", "))))
				'("To" "Cc" "Bcc" "Mail-Followup-To" "Mail-Reply-To" "Reply-To"))
	;; Set Cc to only e-mail addresses not in To:
	(when (and (message-field-value "To") (message-field-value "Cc"))
		(message-replace-header
		 "Cc"
		 (string-join (seq-difference (message-tokenize-header (message-field-value "Cc"))
																	(message-tokenize-header (message-field-value "To"))
																	'string=)
									", "))))

(defun emacsconf-mail-prepare (template email attrs)
	"Prepare the e-mail following TEMPLATE. Send it to EMAIL.
Use ATTRS to fill in the template.
Behavior is modified by `emacsconf-mail-prepare-behavior'."
	(let ((fields '((:reply-to "Reply-To")
									(:mail-followup-to "Mail-Followup-To")
									(:cc "Cc")
									(:bcc "Bcc"))))
		(unless (plist-get template :bcc) (setq template (append template (list :bcc emacsconf-mail-bcc-email))))
		(if (or (eq emacsconf-mail-prepare-behavior t) (stringp emacsconf-mail-prepare-behavior))
				(emacsconf-mail-prepare-for-batch-test template email attrs fields)
			;; prepare to send the mail
			(if (and (derived-mode-p 'message-mode)
							 (string-match "unsent mail" (buffer-name))
							 (not (eq emacsconf-mail-prepare-behavior 'new-message))
							 ;; is the current message a reply to this e-mail?
							 (string-match (regexp-quote email) (message-field-value "To")))
					;; add to headers
					(emacsconf-mail-update-reply-headers template email attrs fields) 
				;; compose a new message
				(compose-mail
				 email
				 (emacsconf-replace-plist-in-string attrs (or (plist-get template :subject) ""))
				 (seq-keep (lambda (field)
										 (when (plist-get template (car field))
											 (cons
												(cadr field)
												(emacsconf-replace-plist-in-string
												 attrs
												 (plist-get template (car field))))))
									 fields)))
			(message-sort-headers)
			(emacsconf-mail-uniquify-headers)
			(message-goto-body)
			(save-excursion
				(insert (string-trim (emacsconf-replace-plist-in-string attrs (plist-get template :body)))
								"\n\n")
				(goto-char (point-min))
				(emacsconf-mail-merge-wrap))
			(when (plist-get template :log-note)
				(mapc (lambda (talk)
								(emacsconf-mail-log-message-when-sent talk (plist-get template :log-note)))
							(emacsconf-mail-talks email))))))

(defun emacsconf-mail-complete-template-function ()
	"Get a mail template function."
	(intern (completing-read "Function: "
													 (or (when (derived-mode-p 'org-mode)
																 (seq-map #'intern (org-property-values "FUNCTION")))
															 #'help--symbol-completion-table)
													 (lambda (f)
														 (and (commandp f)
																	(string-match "emacsconf-mail" (symbol-name f))))
													 nil nil nil
													 (and (derived-mode-p 'org-mode) (org-entry-get (point) "FUNCTION")))))

(defun emacsconf-mail-template-to-me (template-function)
  "Set up the current template for a talk, but e-mail it only to me."
  (interactive (list (emacsconf-mail-complete-template-function)))
	(call-interactively template-function)
	(message-replace-header "To" user-mail-address))

(defun emacsconf-mail-template-to-volunteer (volunteer)
  "Prompt for a volunteer and e-mail current template to them."
  (interactive (list (with-current-buffer (find-file-noselect emacsconf-org-file))))
  (let ((template (if (org-entry-get (point) "EMAIL_ID")
                      (emacsconf-mail-merge-get-template-from-subtree)
                    (emacsconf-mail-merge-get-template
                     (completing-read "Template: " (org-property-values "EMAIL_ID")))))
        (volunteers (emacsconf-get-volunteer-info))
        (mail-func (plist-get template :function)))
    (funcall mail-func (emacsconf-complete-volunteer) template)))

(defun emacsconf-mail-template-to-tagged-volunteers (tag template)
  "Prompt for TAG and e-mail TEMPLATE to them."
  (interactive (list (read-string "Tag: ")
										 (emacsconf-mail-complete-template-function)))
  (dolist (volunteer (emacsconf-get-volunteer-info tag))
		(funcall template volunteer)))

;; TODO: Figure out how to rewrite this for templates that specify slugs
;; (defun emacsconf-mail-template-to-first-group ()
;;   "Draft the current template for the first group on the list."
;;   (interactive)
;;   (let* ((mail-func (emacsconf-mail-complete-template-function))
;; 				 (filtered-talks (emacsconf-mail-filter-talks-by-template template))
;; 				 (group (car (emacsconf-mail-groups (emacsconf-mail-filter-talks-by-template template)))))
;; 		(if filtered-talks
;; 				(progn
;; 					(funcall mail-func group template)
;; 					(when (plist-get template :log-note)
;; 						(mapc (lambda (talk)
;; 										(emacsconf-mail-log-message-when-sent talk (plist-get template :log-note)))
;; 									(cdr group))))
;; 			(message "All done!"))))

;; (defun emacsconf-mail-template-to-group ()
;;   "Prompt for a speaker and e-mail current template to them."
;;   (interactive)
;;   (let* ((template (if (org-entry-get (point) "EMAIL_ID")
;;                        (emacsconf-mail-merge-get-template-from-subtree)
;;                      (emacsconf-mail-merge-get-template
;;                       (completing-read "Template: " (org-property-values "EMAIL_ID")))))
;;          (mail-func (plist-get template :function))
;; 				 (filtered-talks (emacsconf-mail-filter-talks-by-template template))
;; 				 (group (emacsconf-mail-complete-email-group
;; 								 filtered-talks)))
;; 		(if filtered-talks
;; 				(progn
;; 					(funcall mail-func group template)
;; 					(when (plist-get template :log-note)
;; 						(mapc (lambda (talk)
;; 										(emacsconf-mail-log-message-when-sent talk (plist-get template :log-note)))
;; 									(cdr group))))
;; 			(message "All done!"))))

(defun emacsconf-mail-filter-talks-by-template (template)
	(let ((list (emacsconf-prepare-for-display (emacsconf-filter-talks (emacsconf-get-talk-info)))))
		(when list
			(setq list (emacsconf-filter-talks-by-slugs (plist-get template :slugs) list)))
		(when (and list (stringp (plist-get template :log-note)))
			(setq list (emacsconf-filter-talks-by-logbook (plist-get template :log-note) list)))
		(when list
			(setq list
						(seq-filter
						 (lambda (o) (plist-get o :email))
						 list)))
		list))

(defun emacsconf-mail-template-to-all-groups (&optional arg)
  "Uses the current template to draft messages to all the speakers.
Group by e-mail.  With prefix argument (e.g. \\[universal-argument]),
insert into the current buffer instead of drafting e-mails."
  (interactive "P")
  (let* ((mail-func (emacsconf-mail-complete-template-function))
         (grouped (seq-filter 'car (emacsconf-mail-group-by-email
																		(emacsconf-filter-talks-by-logbook
																		 (symbol-name mail-func)
																		 (emacsconf-get-talk-info)))))
				 (emacsconf-mail-prepare-behavior (if arg t 'new-message)))
		(if grouped
				(mapc (lambda (group)
								(funcall mail-func group)

								(mapc (lambda (talk)
												(emacsconf-mail-log-message-when-sent talk (symbol-name mail-func)))
											(cdr group)))
							grouped)
			(message "All done, maybe!"))))

(defun emacsconf-mail-log-message-when-sent (o message)
  (add-hook 'message-sent-hook
            `(lambda ()
               (save-window-excursion
                 (emacsconf-add-to-talk-logbook
									,(plist-get o :slug)
									,message))
							 (when (match-buffers "*unsent")
								 (switch-to-buffer (car (match-buffers "*unsent")))))
            nil t))

(defun emacsconf-mail-group-by-email (&optional info)
  (seq-group-by
	 (lambda (o) (plist-get o :email))
	 (or info (seq-filter (lambda (o) (and (plist-get o :email)
																				 (not (string= (plist-get o :status) "CANCELLED"))))
												(emacsconf-get-talk-info)))))

;;;###autoload
(defun emacsconf-mail-speaker-from-slug (talk)
	"E-mail the speaker for TALK."
	(interactive (list (emacsconf-complete-talk-info)))
  (compose-mail (plist-get talk :email)))

(defun emacsconf-mail-speaker (&optional subject body talk)
  "Compose a message to the speaker of the current talk."
  (interactive (list nil nil (emacsconf-complete-talk-info)))
  (compose-mail (plist-get talk :email) subject)
  (when body (message-goto-body) (insert body)))

(defun emacsconf-mail-speaker-schedule (&optional subject body)
  (interactive (list (read-string "Subject: ") nil))
  (let ((info (emacsconf-get-talk-info-for-subtree)))
    (emacsconf-mail-speaker subject body)
    (when body (message-goto-body) (insert body))
    (goto-char (point-max))
    (insert (string-join (emacsconf-timezone-strings info) "\n"))))

(defvar emacsconf-submit-email "emacsconf-submit@gnu.org" "E-mail address for submissions.")

(defun emacsconf-mail-speaker-cc-submit (&optional subject body)
  "Compose a message to the speaker of the current talk."
  (interactive)
  (compose-mail (format "%s <%s>" (org-entry-get (point) "NAME") (org-entry-get (point) "EMAIL"))
                subject '(("Reply-To" . emacsconf-submit-email) ("Cc" . emacsconf-submit-email)))
  (message-goto-body)
  (when body (insert body))
  (save-excursion (insert "Please keep " emacsconf-submit-email " in the To: or Cc: when replying. Thank you!")))

(defun emacsconf-mail-show-talk-info ()
  (interactive)
  (let ((email (or (mail-fetch-field "reply-to") (mail-fetch-field "from"))))
    (when (string-match "<\\(\\(\\sw\\|\\s_\\|\\s.\\)+@\\(\\sw\\|\\s_\\|\\s.\\)+\\)>" email)
      (setq email (match-string 1 email)))
    (pop-to-buffer (find-file-noselect emacsconf-org-file))
    (goto-char (point-min))
    (goto-char
     (or (org-find-property "EMAIL" email)
         (org-find-property "NAME"
                            (completing-read "Name: " (delq nil (org-map-entries (lambda () (org-entry-get "NAME"))))))))))





(defun emacsconf-mail-merge-wrap (&optional beg end)
  (interactive "r")
	(unless beg (setq beg (point-min)))
	(unless end (setq end (point-max)))
  (with-undo-amalgamate 
    (save-excursion
			(goto-char beg)
      (while (re-search-forward " *${\\(wrap\\|fill\\)}" end t)
        (replace-match "")
        (fill-paragraph)))))

(defun emacsconf-mail-merge-get-template-from-subtree ()
  (list :subject (org-entry-get-with-inheritance "SUBJECT")
        :cc (org-entry-get-with-inheritance "CC")
        :slugs (org-entry-get-with-inheritance "SLUGS")
        :reply-to (or (org-entry-get-with-inheritance "REPLY_TO") (org-entry-get-with-inheritance "REPLY-TO"))
        :mail-followup-to (or (org-entry-get-with-inheritance "MAIL_FOLLOWUP_TO")
                              (org-entry-get-with-inheritance "MAIL-FOLLOWUP-TO"))
        :body (replace-regexp-in-string "\n *," "\n"
                                        (buffer-substring-no-properties
                                         (progn
                                           (org-back-to-heading)
                                           (org-end-of-meta-data) (point))
                                         (org-end-of-subtree)))
        :function (when (org-entry-get-with-inheritance "FUNCTION")
                    (intern (org-entry-get-with-inheritance "FUNCTION")))
				:log-note (org-entry-get-with-inheritance "LOG_NOTE")))

(defun emacsconf-mail-merge-get-template (id)
  "Return the information for the e-mail template with EMAIL_ID set to ID."
  (save-excursion
    (let ((char (org-find-property "EMAIL_ID" id)))
      (if char
          (progn (goto-char char) (emacsconf-mail-merge-get-template-from-subtree))
        (with-current-buffer
            (find-file-noselect (expand-file-name "organizers-notebook/index.org" (expand-file-name emacsconf-year emacsconf-directory)))
          (setq char (org-find-property "EMAIL_ID" id))
          (if char
              (progn
                (goto-char char)
                (emacsconf-mail-merge-get-template-from-subtree))
            ;; Try the conf.org file
            (with-current-buffer (find-file-noselect emacsconf-org-file)
              (setq char (org-find-property "EMAIL_ID" id))
              (if char
                  (progn
                    (goto-char char)
                    (emacsconf-mail-merge-get-template-from-subtree))
                (error "Could not find template %s" id)))))))))

(defun emacsconf-mail-parse-submission (body)
	"Extract data from EmacsConf submissions in BODY."
	(while (and (listp body) (plist-get (car body) :content))
		(setq body (plist-get (car body) :content)))
	(let* ((data (list :body body))
				 (fields '((:title "^[* ]*Talk title")
									 (:description "^[* ]*Talk description")
									 (:format "^[* ]*Format")
									 (:intro "^[* ]*Introduction for you and your talk")
									 (:name "^[* ]*Speaker name")
									 (:availability "^[* ]*Speaker availability")
									 (:q-and-a "^[* ]*Preferred Q&A approach")
									 (:public "^[* ]*Public contact information")
									 (:private "^[* ]*Private emergency contact information")
									 (:release "^[* ]*Please include this speaker release")))
				 field
				 (field-regexp (mapconcat
												(lambda (o)
													(concat "\\(?:" (cadr o) "\\)"))
												fields "\\|")))
		(with-temp-buffer
			(insert body)
			(goto-char (point-min))
			;; Try to parse it
			(catch 'done
				(while (not (eobp))
					;; skip the field title
					(unless (looking-at field-regexp)
						(unless (re-search-forward field-regexp nil t)
							(throw 'done nil)))
					(goto-char (match-beginning 0))
					(setq field (seq-find (lambda (o)
																	(looking-at (cadr o)))
																fields))
					(when field
						;; get the text between this and the next field
						(re-search-forward "\\(:[ \t\n]+\\|\n\n\\)" nil t)
						(setq data
									(plist-put
									 data
									 (car field)
									 (buffer-substring
										(point)
										(or (and
												 (re-search-forward field-regexp nil t)
												 (goto-char (match-beginning 0))
												 (point))
												(point-max))))))))
			(if (string-match "[0-9]+" (or (plist-get data :format) ""))
					(plist-put data :time (match-string 0 (or (plist-get data :format) ""))))
			data)))

;; Documented in https://sachachua.com/blog/2023/09/emacsconf-capturing-submissions-from-e-mails/
;;;###autoload
(defun emacsconf-mail-add-submission (slug)
	"Add the submission from the current e-mail."
	(interactive "MTalk ID: ")
	(let* ((props (notmuch-show-get-message-properties))
				 (from (or (plist-get (plist-get props :headers) :Reply-To)
									 (plist-get (plist-get props :headers) :From)))
				 (body (plist-get
								(car
								 (plist-get props :body))
								:content))
				 (date (format-time-string "%Y-%m-%d"
																	 (date-to-time (plist-get (plist-get props :headers) :Date))))
				 (to-notify (format-time-string
										 "%Y-%m-%d"
										 (time-add
											(days-to-time emacsconf-review-days)
											(date-to-time (plist-get (plist-get props :headers) :Date)))))
				 (data (emacsconf-mail-parse-submission body)))
		(when (string-match "<\\(.*\\)>" from)
			(setq from (match-string 1 from)))
		(with-current-buffer
				(find-file emacsconf-org-file)
			;;  go to the submissions entry
			(goto-char (org-find-property "CUSTOM_ID" "submissions"))
			(when (org-find-property "CUSTOM_ID" slug)
				(error "Duplicate talk ID")))
		(find-file emacsconf-org-file)
		(delete-other-windows)
		(outline-next-heading)
		(org-insert-heading)
		(insert " " (or (plist-get data :title) "") "\n")
		(org-todo "TO_REVIEW")
		(org-entry-put (point) "CUSTOM_ID" slug)
		(org-entry-put (point) "SLUG" slug)
		(org-entry-put (point) "TRACK" "General")
		(org-entry-put (point) "EMAIL" from)
		(org-entry-put (point) "DATE_SUBMITTED" date)
		(org-entry-put (point) "DATE_TO_NOTIFY" to-notify)
		(when (plist-get data :time)
			(org-entry-put (point) "TIME" (plist-get data :time)))
		(when (plist-get data :availability)
			(org-entry-put (point) "AVAILABILITY"
										 (replace-regexp-in-string "\n+" " "
																							 (plist-get data :availability))))
		(when (plist-get data :public)
			(org-entry-put (point) "PUBLIC_CONTACT"
										 (replace-regexp-in-string "\n+" " "
																							 (plist-get data :public))))
		(when (plist-get data :private)
			(org-entry-put (point) "EMERGENCY"
										 (replace-regexp-in-string "\n+" " "
																							 (plist-get data :private))))
		(when (plist-get data :q-and-a)
			(org-entry-put (point) "Q_AND_A"
										 (replace-regexp-in-string "\n+" " "
																							 (plist-get data :q-and-a))))
		(save-excursion
			(insert (plist-get data :body)))
		(re-search-backward org-drawer-regexp)
		(org-fold-hide-drawer-toggle 'off)
		(org-end-of-meta-data)
		(split-window-below)))

(defun emacsconf-mail-merge-fill (string)
  "Fill in the values for STRING using the properties at point.
Include some other things, too, such as emacsconf-year, title, name, email, url, and duration."
  (let (start (values `(("year" . ,emacsconf-year)
												("title" . ,(org-entry-get (point) "ITEM"))
												("name" . ,(org-entry-get (point) "NAME"))
												("email" . ,(org-entry-get (point) "EMAIL"))
												("url" . ,(format "%s%s/talks/%s" emacsconf-base-url emacsconf-year (org-entry-get (point) "SLUG")))
												("duration" . ,(org-entry-get (point) "TIME")))))
    (while (string-match "\\${\\([-a-zA-Z_]+?\\)}" string start)
      (if (assoc-default (match-string 1 string) values)
          (setq string (replace-match (assoc-default (match-string 1 string) values) t t string))
        (setq string (replace-match (save-match-data (org-entry-get (point) (match-string 1 string))) t t string)))
      (setq start (1+ (match-beginning 0))))
    string))

(defun emacsconf-mail-merge-format-email-address-for-subtree ()
  (if (string-match  "," (org-entry-get (point) "EMAIL"))
      (org-entry-get (point) "EMAIL")
    (format "%s <%s>" (org-entry-get (point) "NAME") (org-entry-get (point) "EMAIL"))))

(defun emacsconf-mail-merge-for-subtree (id note-field)
  (let* ((template (emacsconf-mail-merge-get-template id))
         (body (emacsconf-mail-merge-fill (plist-get template :body)))
         (subject (emacsconf-mail-merge-fill (plist-get template :subject)))
         (note (org-entry-get (point) note-field)))
    (compose-mail (emacsconf-mail-merge-format-email-address-for-subtree)
                  subject
                  `(("Reply-To" . ,(plist-get template :reply-to))
                    ("Mail-Followup-To" . ,(plist-get template :mail-followup-to))
                    ("Cc" . ,(plist-get template :cc))
										("Bcc" . ,(plist-get template :bcc))))
    (message-goto-body)
    (save-excursion 
      (when note (insert "#+NOTE: " note "\n======== Delete above before sending =============\n\n"))
      (insert body))))

(defun emacsconf-mail-merge-check-drafts ()
	"Put all the drafts in one buffer to check."
	(interactive)
	(let (result)
		(mapc (lambda (buffer)
						(when (string-match "unsent" (buffer-name buffer))
							(with-current-buffer buffer
								(add-to-list 'result (buffer-string)))))
					(buffer-list))
		(with-current-buffer (get-buffer-create "*Drafts*")
			(erase-buffer)
			(insert (string-join result "\n-------------------------------------------------------\n"))
			(goto-char (point-min))
			(switch-to-buffer (current-buffer)))))

(defun emacsconf-mail-merge-cancel ()
	"Cancel all the unsent messages."
  (interactive)
  (mapc (lambda (buffer)
          (when (string-match "unsent" (buffer-name buffer))
						(with-current-buffer buffer
							(let ((kill-buffer-query-functions nil)
										(undo-tree-auto-save-history nil))
								(set-buffer-modified-p nil)
								(kill-buffer buffer)))))
        (buffer-list)))

(defun emacsconf-mail-merge-send-all ()
	"Send all the unsent messages."
  (interactive)
  (mapc (lambda (buffer)
          (with-current-buffer buffer
						(message-send-and-exit)))
				(match-buffers "unsent")))

(defun emacsconf-mail-merge-clean-up ()
	"Kill all the sent messages."
  (interactive)
  (mapc (lambda (buffer)
          (when (string-match "^\\*sent mail" (buffer-name buffer))
						(kill-buffer buffer)))
        (buffer-list)))

;;; Notmuch

;;;###autoload
(defun emacsconf-mail-notmuch-search-for-talk (talk)
  "Search for e-mail related to TALK."
  (interactive (list (emacsconf-complete-talk-info))) 
  (notmuch-search
   (concat
    (mapconcat
     (lambda (o)
       (format "from:%s or to:%s" o o))
     (split-string (plist-get talk :email) " *, *")
     " or ")
    ;; " or (" emacsconf-id " and " (plist-get talk :slug) ")"
		)))

;;; Volunteers

(defun emacsconf-mail-volunteers (volunteers)
  (interactive
   (list
    (completing-read-multiple
     "Volunteers: " (emacsconf-volunteer-emails-for-completion))))
  (compose-mail (string-join volunteers ", ")))

(defun emacsconf-mail-core ()
  (interactive)
	(let ((people
				 (seq-remove
					(lambda (o)
						(string= user-mail-address (assoc-default "EMAIL" o 'string=)))
					(emacsconf-get-volunteer-info "core"))))
		(compose-mail
		 (mapconcat (lambda (o) (assoc-default "EMAIL" o 'string=)) people ", "))
		(message-goto-body)
		(insert
		 "Hello, "
		 (string-join (sort (mapcar (lambda (o) (assoc-default "NAME_SHORT" o 'string=)) people)) ", ")
		 "!\n\n")
		(message-goto-subject)))

(defun emacsconf-mail-notmuch-search-for-volunteer (volunteer)
  (interactive
   (list
    (completing-read
     "Volunteer: " (emacsconf-volunteer-emails-for-completion))))
  (let ((email (if (string-match "<\\(.*?\\)>" volunteer) (match-string 1) volunteer)))
    (notmuch-search (format "from:%s or to:%s" email email))))

;;;###autoload
(defun emacsconf-mail-check-for-zzz-before-sending ()
	"Throw an error if the ZZZ todo marker is still in the message.
Good for adding to `message-send-hook'."
	(save-excursion
		(goto-char (point-min))
		(when (re-search-forward "ZZZ\\|\\${" nil t)
			(unless (yes-or-no-p "ZZZ marker found. Send anyway? ")
				(error "ZZZ marker found.")))))

(defun emacsconf-mail-insert-info (talk)
	"Insert mail info for TALK for easy reference.
This includes NAME_SHORT and EMAIL_NOTES."
	(interactive (list (emacsconf-complete-talk-info)))
	(setq talk (emacsconf-resolve-talk talk))
	(let ((info (concat (emacsconf-surround "Hi, " (plist-get talk :speakers-short) "!\n\n" "")
											(emacsconf-surround "--- ZZZ ---\n" (plist-get talk :email-notes) "\n------\n\n" ""))))
		(unless (string= info "")
			(save-excursion (insert info)))))

;;; Templates

;;;###autoload
(defun emacsconf-mail-review (talk)
	"Let the speaker know we've received their proposal."
	(interactive (list (emacsconf-complete-talk-info)))
	(emacsconf-mail-prepare '(:subject "${conf-name} ${year} review: ${title}"
											 :cc "emacsconf-submit@gnu.org"
											 :reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
											 :mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
											 :body "
Hi, ${speakers-short}!

Thanks for submitting your proposal!

We'll wait a week (~ ${notification-date}) in case the other volunteers want to chime in regarding your talk. =)

${signature}
")
						(plist-get talk :email)
						(list
						 :user-email user-mail-address
						 :signature user-full-name
						 :title (plist-get talk :title)
						 :email (plist-get talk :email)
						 :conf-name emacsconf-name
						 :speakers-short (plist-get talk :speakers-short)
						 :year emacsconf-year
						 :notification-date (plist-get talk :date-to-notify))))

(defun emacsconf-mail-send-grouped-acceptance (group &optional arg)
	"Send acceptance letter to speakers.
GROUP is (email . (talk talk talk)).
If called with ARG, insert into current buffer instead of composing or updating a message."
	(interactive (list (emacsconf-mail-complete-email-group
											(seq-filter (lambda (o) (and
																							 (plist-get o :email)
																							 (string= (plist-get o :status) "TO_ACCEPT")))
																	(emacsconf-get-talk-info)))
										 current-prefix-arg))
	(let ((emacsconf-mail-prepare-behavior (if arg t emacsconf-mail-prepare-behavior)))
		(emacsconf-mail-prepare
		 '(:subject "${conf-name} ${year} acceptance${plural}: ${titles}"
								:cc "emacsconf-submit@gnu.org"
								:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
								:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
								:body
								"
Hi, ${speakers-short}!

Looks like all systems are a go for your talk${plural}. Thanks!

${info}
Please feel free to update the wiki with more information or e-mail us
if you'd like help with any changes.${fill}

If you want to get started on your talk early, we have some
instructions at ${base}${year}/prepare/ that might help.
We strongly encourage speakers to prepare talk videos by
${video-target-date} in order to reduce technical risks and make
things flow more smoothly. Plus, we might be able to get it captioned
by volunteers, just like the talks last year.${wrap}

Don't sweat it if you're a few minutes over or under your proposed
time${plural}.  If it looks like a much shorter or longer talk once you
start getting into it, let us know and we might be able to
adjust.${wrap}

${todos}
I'll follow up with the specific schedule for your talk once things
settle down. In the meantime, please let us know if you have any
questions or if there's anything we can do to help out!

${signature}"
								:log-note "emacsconf-mail-send-grouped-acceptance: accepted talk")
		 (plist-get (cadr group) :email)
		 (list
			:base emacsconf-base-url
			:user-email user-mail-address
			:year emacsconf-year
			:signature user-full-name
			:conf-name emacsconf-name
			:email (plist-get (cadr group) :email)
			:titles (mapconcat (lambda (o) (plist-get o :title)) (cdr group) "; ")
			:info
			(mapconcat
			 (lambda (o)
				 (emacsconf-replace-plist-in-string
					(list :title (plist-get o :title)
								:url (concat emacsconf-base-url (plist-get o :url))
								:time (plist-get o :time))
					"  ${title}\n  ${url}\n  ${time} minutes\n"))
			 (cdr group)
			 "\n")
			:todos
			(concat
			 (if (= 1 (length (cdr group))) "Here's a handy TODO you can use if you want:" "Here are handy TODOs you can use if you want:")
			 "\n\n"
			 (mapconcat
				(lambda (o)
					(emacsconf-replace-plist-in-string
					 (list :title (plist-get o :title)
								 :conf-name emacsconf-name
								 :year emacsconf-year
								 :video-target-date (format-time-string "%Y-%m-%d %a" (date-to-time emacsconf-video-target-date))
								 :submit-email emacsconf-submit-email
								 :base emacsconf-base-url
								 :q-and-a (if (emacsconf-schedule-q-and-a-p o) " (+ time afterwards for Q&A)" "")
								 :time (plist-get o :time)
								 :url (plist-get o :url))
					 "** TODO Prepare \"${title}\" for ${conf-name} ${year}
   DEADLINE: <${video-target-date}>
   (feel free to send it in earlier; let us know at ${submit-email} you're running late)
   Reserved time: ${time} minutes${q-and-a}
   Instructions: ${base}${year}/prepare/
   Talk page: ${base}${url}
   (remember to use large text for your video!)
"))
				(cdr group) "\n\n"))
			:plural (if (= 1 (length (cdr group))) "" "s")
			:video-target-date (format-time-string "%Y-%m-%d %a" (date-to-time emacsconf-video-target-date))
			:speakers-short (plist-get (cadr group) :speakers-short)))))

(defun emacsconf-mail-accept-talk (talk)
	"Send acceptance letter."
  (interactive (list (emacsconf-complete-talk-info)))
	(browse-url (concat emacsconf-base-url (plist-get talk :url)))
  (emacsconf-mail-prepare '(:subject "${conf-name} ${year} acceptance: ${title}"
											 :cc "emacsconf-submit@gnu.org"
											 :slugs nil
											 :reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
											 :mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"

											 :body
											 "
Hi, ${speakers-short}!

Looks like all systems are a go for your talk. Thanks for
proposing it! Your talk page is now at ${url} . Please feel free
to update it or e-mail us if you'd like help with any changes.${fill}

If you want to get started on your talk early, we have some
instructions at ${base}${year}/prepare/ that might help.
We strongly encourage speakers to prepare a talk video by
${video-target-date} in order to reduce technical risks and make
things flow more smoothly. Plus, we might be able to get it captioned
by volunteers, just like the talks last year. We'll save ${time} minutes
for your talk, not including time for Q&A. Don't sweat it if
you're a few minutes over or under. If it looks like a much shorter or
longer talk once you start getting into it, let us know and we might
be able to adjust.${wrap}

Here's a handy TODO you can use if you want:

** TODO Prepare \"${title}\" for ${conf-name} ${year}
   DEADLINE: <${video-target-date}>
   (feel free to send it in earlier; let us know at ${submit-email} you're running late)
   Reserved time: ${time} minutes${q-and-a}
   Instructions: ${base}${year}/prepare/
   Talk page: ${url}
   (remember to use large text for your video!)

I'll follow up with the specific schedule for your talk once things
settle down. In the meantime, please let us know if you have any
questions or if there's anything we can do to help out!

${signature}"
											 :function emacsconf-mail-accept-talk
											 :log-note "emacsconf-mail-accept-talk: accepted talk")
						(plist-get talk :email)
						(list
						 :base emacsconf-base-url
						 :user-email user-mail-address
						 :year emacsconf-year
						 :signature user-full-name
						 :conf-name emacsconf-name
						 :title (plist-get talk :title)
						 :email (plist-get talk :email)
						 :time (plist-get talk :time)
						 :submit-email emacsconf-submit-email
						 :video-target-date (format-time-string "%Y-%m-%d %a" (date-to-time emacsconf-video-target-date))
						 :q-and-a (if (emacsconf-schedule-q-and-a-p talk) " (+ time afterwards for Q&A)" "")
						 :speakers-short (plist-get talk :speakers-short)
						 :url (concat emacsconf-base-url (plist-get talk :url))
						 :video-target-date emacsconf-video-target-date)))

(defvar emacsconf-mail-bcc-email "*Extra e-mail address to Bcc for delivery confirmation.")

(defun emacsconf-mail-format-talk-schedule (o &optional old-schedule is-speaker)
	"Format the schedule for O for inclusion in mail messages etc."
	(interactive (list (emacsconf-complete-talk)))
	(when (stringp o)
		(setq o
					(emacsconf-resolve-talk
					 (emacsconf-get-slug-from-string o)
					 (or emacsconf-schedule-draft (emacsconf-get-talk-info)))))
	(let* ((tz (or (plist-get o :timezone) "Etc/UTC"))
				 (result
					(concat
					 (plist-get o :title) "\n"
					 (emacsconf-timezone-strings-combined
						(plist-get o :start-time)
						tz
						"%b %-e %a %-I:%M %#p %Z"))))
    (when old-schedule
      (setq result (format "%s\n(Previous: %s)"
													 result
													 old-schedule)))
		(when (and is-speaker
							 (member (plist-get o :qa-type) '("none" "email")))
			(setq result format "%s\nYou don't have to be there, just letting you know. We'll e-mail you the questions afterwards! =)"))
		(when (and is-speaker (plist-get o :checkin-time))
			(setq result
						(format "%s\nPlease plan to check in by\n%s (or earlier)\nfor GO-LIVE time of approximately\n%s"
										result
										(emacsconf-timezone-strings-combined
										 (plist-get o :checkin-time)
										 tz
										 "%-I:%M %#p %Z")
										(emacsconf-timezone-strings-combined
										 (plist-get o :live-time)
										 tz
										 "%-I:%M %#p %Z"))))
		(when (called-interactively-p 'any)
			(insert result))
		result))

(defun emacsconf-mail-draft-schedule (group &optional arg)
	"Send draft schedule to speakers.
GROUP is (email . (talk talk talk)).
If called with ARG, insert into current buffer instead of composing or updating a message."
  (interactive (list (emacsconf-mail-complete-email-group) current-prefix-arg))
	(let ((emacsconf-mail-prepare-behavior (if arg t emacsconf-mail-prepare-behavior))
				(conf-times
				 (mapconcat (lambda (o)
											(format "%s (%s)"
															(plist-get o :slug)
															(emacsconf-timezone-string o emacsconf-timezone nil t)))
										(cdr group) ","))
				(slug-times
				 (mapconcat (lambda (o)
											(format "%s (%s)"
															(plist-get o :slug)
															(emacsconf-timezone-string o (plist-get o :timezone) nil t)))
										(cdr group) ","))
				(slugs
				 (mapconcat (lambda (o)
											(plist-get o :slug))
										(cdr group) ",")))
		(emacsconf-mail-prepare
		 (list
			:subject
			"${conf-name} ${year} draft schedule FYI: ${slug-times}"
			:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
			:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
			:log-note
			(lambda ()
				(dolist (talk (cdr group))
					(emacsconf-with-talk-heading talk
						(emacsconf-schedule-save-emailed-time)))
				(concat "emacsconf-mail-draft-schedule: " conf-times))
			:filter (lambda (talk)
								(and (plist-get talk :email)
										 (not (string= (plist-get talk :status) "CANCELLED"))))
			:body
			(if (emacsconf-schedule-q-and-a-p (cadr group))
					;; live
					"${email-notes}Hi, ${speakers-short}!

There are so many wonderful talks at ${conf-name} this year! I
think we're going to have a two-track conference again, so I
wanted to run the draft schedule by you in case you had any
comments or requests.

You can see the draft schedule at
${base}${year}/organizers-notebook/?highlight=${slugs}#draft-schedule
.  If you use a Javascript-enabled browser, your talk${plural}
will be highlighted with a thicker black border in the schedule. If I've mentioned your
talk ID${plural} (${slugs}) in the notes that follow, they'll be highlighted with a yellow
background.${wrap}

As of the time I write this e-mail, your tentative schedule is:

${schedule}

${availability-note}${timezone-note}I might also be able to move things around if you want to
attend any conflicting Q&A sessions or if your availability
changes.${wrap}

Things may have changed a little depending on what other speakers
have asked for, and we'll also update the schedule as we get
closer to the conference. I'll let you know if the schedule for
your talk${plural} changes by more than 2 hours, and we'll send
the updated schedule along with check-in instructions before the
conference.${wrap}

We plan to announce the schedule to the general public on
${schedule-announcement-date}, so we'd love to incorporate any schedule
feedback before then. Does this schedule work for you, or would something else be better?${wrap}

In the meantime, good luck working on your presentation${plural}.
Feel free to reach out if you have any questions. Looking forward to ${conf-name} with you!${wrap}

${signature}
"
				;; after the event
				"${email-notes}Hi, ${speakers-short}!

There are so many wonderful talks at ${conf-name} this year! I
think we're going to have a two-track conference again. You've
indicated that you'd like to take questions after the conference,
so that's totally all right. You don't have to make it to the
time your talk is scheduled; this e-mail is just to keep you up
to date. =)

${schedule}

You can see the draft schedule at
${base}${year}/organizers-notebook/?highlight=${slugs}#draft-schedule
.  If you use a Javascript-enabled browser, your talk${plural}
will be highlighted with a thicker black border in the schedule. If I've mentioned your
talk ID${plural} (${slugs}) in the notes that follow, they'll be highlighted with a yellow
background.${wrap}

We'll also update the schedule as we get closer to the
conference, but I'll let you know if things change a lot. Anyway,
that's how things are shaping up.

In the meantime, good luck working on your presentation${plural}.
Looking forward to ${conf-name} with you!

${signature}
"))
		 (plist-get (cadr group) :email)
		 (list
			:schedule-announcement-date emacsconf-schedule-announcement-date
			:slugs slugs
			:email (plist-get (cadr group) :email)
			:base emacsconf-base-url
			:user-email user-mail-address
			:year emacsconf-year
			:signature user-full-name
			:conf-name emacsconf-name
			:slug-times slug-times
			:speakers-short (plist-get (cadr group) :speakers-short)
			:plural (if (= 1 (length (cdr group))) "" "s")
			:email-notes (emacsconf-surround "ZZZ: " (plist-get (cadr group) :email-notes) "\n\n" "")
			:schedule
			(emacsconf-indent-string (mapconcat #'emacsconf-mail-format-talk-schedule
																					(sort (cdr group)
																								:key (lambda (o) (plist-get o :start-time))
																							  :lessp	#'time-less-p)
																					"\n\n")
															 2)
			:availability-note
			(if (delq nil (emacsconf-schedule-get-time-constraint (cadr group)))
					(emacsconf-replace-plist-in-string
					 (list :constraint (emacsconf-schedule-format-time-constraint (cadr group) t (plist-get (cadr group) :timezone)))
					 "I'm using \"${constraint}\" as the availability constraint for you when planning the talks, but since I sometimes mess up encoding these things, could you please doublecheck that this works for you? ")
				"I think you've indicated being available during the conference hours. Thanks for your flexibility. ")
			:timezone-note
			(if (plist-get (cadr group) :timezone)
					(emacsconf-replace-plist-in-string
					 (append
						(list :renamed-timezone (emacsconf-schedule-rename-etc-timezone (plist-get (cadr group) :timezone)))
						(cadr group))
					 "Let me know if you want us to use a different time zone for translating times in future e-mails. ")
				"I don't think I have a time zone noted for you yet. If you want, I can translate times into your local time zone for you in future e-mails. Let me know what you would like. ")))))

;;;###autoload
(defun emacsconf-mail-acknowledge-upload (talk)
	"Acknowledge uploaded files for TALK."
  (interactive (list (emacsconf-complete-talk-info)))
	(emacsconf-mail-prepare
	 '(:subject "${conf-name} ${year}: received uploaded file${plural} for ${title}"
							;; :cc "emacsconf-submit@gnu.org"
							:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
							:log-note "emacsconf-mail-acknowledge-upload"
							:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
							:body
							"Hi, ${speakers-short}!

Just a quick note to let you know that I've downloaded your file${plural} for \"${title}\".
Now we have the following file${plural} starting with ${file-prefix}:

${file-list}

I've added the video to the processing queue. You can see how things are
going backstage at ${backstage-url-with-auth} . I or another captioning
volunteer will work on captioning your talk over the next few weeks.
We'll e-mail again a little closer to the conference with
schedule updates and other useful information. If you want to upload a
new version, you can upload it the same way you did the previous
one.${fill}

Please feel free to e-mail us at ${submit-email} if you need help updating the talk wiki page at ${base}${url} or if you have other questions.

Thank you so much for all the work you put into preparing a talk for ${conf-name} ${year}, and thank you for submitting the prerecorded video before the conference!

${signature}")
	 (plist-get talk :email)
	 (let ((default-directory emacsconf-cache-dir)
				 (files
					(seq-remove
					 (lambda (o)
						 (string-match "--intro\\.\\(webm\\|vtt\\)"
													 o))
					 (directory-files emacsconf-cache-dir
														t (regexp-quote (plist-get talk :file-prefix))))))
		 (list
			:title (plist-get talk :title)
			:conf-name emacsconf-name
			:year emacsconf-year
			:base emacsconf-base-url
			:url (plist-get talk :url)
			:email (plist-get talk :email)
			:submit-email emacsconf-submit-email
			:plural (if (= 1 (length files)) "" "s")
			:file-prefix (plist-get talk :file-prefix)
			:signature user-full-name
			:user-email user-mail-address
			:speakers-short (plist-get talk :speakers-short)
			:backstage-url-with-auth
			(concat
			 (replace-regexp-in-string
				"https://"
				(format "https://%s:%s@"
								emacsconf-backstage-user
								emacsconf-backstage-password)
				emacsconf-media-base-url)
			 emacsconf-year
			 "/backstage/#"
			 (plist-get talk :slug))
			:file-list
			(mapconcat
			 (lambda (file)
				 (concat
					(format "- %s\n  File size: %s, MD5 sum: %s\n"
									(replace-regexp-in-string (plist-get talk :file-prefix)
																						"" (file-name-nondirectory file))
									(file-size-human-readable (file-attribute-size (file-attributes file)))
									(string-trim
									 (shell-command-to-string
										(concat "md5sum " (shell-quote-argument file) " | cut -f 1 -d ' '"))))
					(if (member (file-name-extension file) emacsconf-media-extensions)
							(format "  (around %d minutes long)\n"
											(ceiling
											 (/ (emacsconf-get-file-duration-ms file)
													60000.0)))
						"")))
			 files
			 "\n")))))

;;;###autoload
(defun emacsconf-mail-captions-for-review (talk)
	"E-mail captions for TALK so that the speakers can review them."
  (interactive (list (emacsconf-complete-talk-info
											(seq-filter
											 (lambda (talk)
												 (and (emacsconf-talk-file talk "--main.vtt")
															(file-exists-p (emacsconf-talk-file talk "--main.vtt"))))
											 (emacsconf-get-talk-info)))))
  (unless (plist-get talk :captioner)
    (message "No captioner set for talk.")
    (save-excursion
      (emacsconf-with-talk-heading talk
        (org-set-property "CAPTIONER" (assoc-default "CUSTOM_ID" (emacsconf-complete-volunteer)
                                                     #'string=)))
      (setq talk (emacsconf-search-talk-info (plist-get talk :slug)))))
  (let ((captions (expand-file-name (concat (plist-get talk :file-prefix) "--main.vtt")
                                    emacsconf-cache-dir))
        (captioner-info
         (with-current-buffer (find-file-noselect emacsconf-org-file)
           (org-entry-properties (org-find-property "CUSTOM_ID" (plist-get talk :captioner))))))

    (emacsconf-mail-prepare
		 (list
			:subject "${conf-name} ${year}: Captions for ${title}"
			:to "${email}"
			:cc "${captioner-email}"
			:log-note "emacsconf-mail-captions-for-review"
			:body "${email-notes}Hi ${speakers-short}!

Because you sent in your video before the conference, we were able to
caption it so that more people can find and enjoy your talk.
${captioner-volunteered} I've attached the caption text file in case
you want to review it, suggest any corrections, or use the text in a
blog post or elsewhere. You can look at the attached file or watch
your video with closed captions at ${url} . I've also included the
captions at the end of this e-mail for your convenience.${wrap}

If you want, we can publish your presentation early so that if that you
can refer to it in any posts you want to make online, and people can
check it out and come to the Q&A with more prepared questions. Totally
optional, it's okay to say no, it's okay to say yes. You can see
${media-url} for the talks that have been published so far. For example,
the community talk is almost 1.5 hours, so yeah, that's definitely worth
being able to listen to it in short bursts here and there... For other
talks, it might be nice for people to have time to try out the ideas and
then come to the Q&A for the discussion. It's also okay if you want to
save it as a bit of a surprise.

${chapters-note}Thanks again for your contribution!

${captioner-thanks}${signature}

${captions}
")
     (plist-get talk :email)
     (list
			:email-notes (emacsconf-surround "ZZZ: " (plist-get talk :email-notes) "\n\n" "")
			:conf-name emacsconf-name
      :speakers-short (plist-get talk :speakers-short)
      :year emacsconf-year
      :email (plist-get talk :email)
      :title (plist-get talk :title)
			:media-url (concat emacsconf-media-base-url emacsconf-year "/")
      :captioner (assoc-default "NAME_SHORT" captioner-info)
			:signature user-full-name
      :url
      (format "https://%s:%s@media.emacsconf.org/%s/backstage/#%s"
              emacsconf-backstage-user
              emacsconf-backstage-password
              emacsconf-year
              (plist-get talk :slug))
      :password emacsconf-backstage-password
      :captioner-email (assoc-default "EMAIL" captioner-info)
      :captioner-volunteered
      (if (string= (plist-get talk :captioner) "sachac")
          ""
        (format "%s volunteered to edit the captions for your video. " (assoc-default "NAME_SHORT" captioner-info)))
      :chapters-note
      (if (file-exists-p
           (expand-file-name (concat (plist-get talk :file-prefix) "--main--chapters.vtt")
                             emacsconf-cache-dir))
          "We have some potential chapter headings which you can see as NOTE in the transcript or in the backstage entry for your video. Let me know if you want to tweak those.\n\n"
        "")
      :captioner-thanks
      (if (string= (plist-get talk :captioner) "sachac")
          ""
        (format "%s: Thank you for editing the captions!\n\n" (assoc-default "NAME_SHORT" captioner-info)))
      :captions (mapconcat (lambda (sub) (concat (emacsconf-surround "\nNOTE " (elt sub 4) "\n\n" "") (elt sub 3))) (subed-parse-file captions) "\n")))
    (mml-attach-file captions "text/vtt" "Subtitles" "attachment")))

(defun emacsconf-mail-answers-for-review (talk)
	"E-mail Q&A session for TALK so that the speakers can review them."
  (interactive (list (emacsconf-complete-talk-info
											(seq-filter
											 (lambda (talk)
												 (and (emacsconf-talk-file talk "--answers.vtt")
															(file-exists-p (emacsconf-talk-file talk "--answers.vtt"))
															(not (plist-get talk :qa-public))))
											 (emacsconf-get-talk-info)))))
  (let ((captions (expand-file-name (concat (plist-get talk :file-prefix) "--answers.vtt")
                                    emacsconf-cache-dir))
        (captioner-info
         (with-current-buffer (find-file-noselect emacsconf-org-file)
           (org-entry-properties (org-find-property "CUSTOM_ID" (plist-get talk :captioner))))))
    (emacsconf-mail-prepare
		 (list
			:subject "${conf-name} ${year}: Q&A for ${title}"
			:to "${email}"
			:log-note "emacsconf-mail-answers-for-review"
			:body "${email-notes}Hi ${speakers-short}!

Thank you for speaking at ${conf-name} ${year}! We're working on getting
the Q&A recordings out the door. We noticed you had a long Q&A session
that continued off-stream. Was there anything that would need to be
removed before we can publish the recording? You can review it at ${url}
(video is in --answers.webm, captions are in --answers.vtt). I've also
attached the automatic captions for easy skimming. In the interests of
getting stuff out the door quickly, we haven't edited the Q&A captions
much; it's mostly there so you can remember the conversation and let us
know if we need to trim anything.${wrap}

${signature}

${captions}
")
     (plist-get talk :email)
     (list
			:email-notes (emacsconf-surround "ZZZ: " (plist-get talk :email-notes) "\n\n" "")
			:conf-name emacsconf-name
      :speakers-short (plist-get talk :speakers-short)
      :year emacsconf-year
      :email (plist-get talk :email)
      :title (plist-get talk :title)
			:signature user-full-name
      :url
      (format "https://%s:%s@media.emacsconf.org/%s/backstage/#%s"
              emacsconf-backstage-user
              emacsconf-backstage-password
              emacsconf-year
              (plist-get talk :slug))
      :password emacsconf-backstage-password
      :captions (mapconcat (lambda (sub) (concat (emacsconf-surround "\nNOTE " (elt sub 4) "\n\n" "") (elt sub 3))) (subed-parse-file captions) "\n")))
    (mml-attach-file captions "text/vtt" "Subtitles" "attachment")))

(defun emacsconf-mail-upload-and-backstage-info (group)
	"E-mail upload and backstage access information to GROUP."
  (interactive (list (emacsconf-mail-complete-email-group)))
  (emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: Upload instructions, backstage info"
		:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:log-note "emacsconf-mail-upload-and-backstage-info"
		:body
		"${email-notes}Hi ${name}!

Hope things are going well for you! I got the upload service up and
running so you can upload your video${plural} and other talk
resources (ex: speaker notes, Org files, slides, etc.).  You can access
it at ${upload-url} with the password \"${upload-password}\". After you
upload your file(s), please e-mail me so that I can grab it and start
the conversion/captioning process. Please let me know if you run into
technical issues.${fill}

If you can get your file(s) uploaded by ${video-target-date},
that would give us plenty of time to reencode it, edit captions,
and so on. If life has gotten a bit busier than expected, that's
okay. You can upload it when you can or we can plan to do your
presentation live.
(Late submissions and live presentations are a bit more stressful, but
it'll probably work out.)${fill}

We've also set up ${backstage} as the backstage area where you
can view the videos and resources uploaded so far. You can access
it with the username \"${backstage-user}\" and the password
\"${backstage-password}\".  Please keep the backstage password
and other speakers' talk resources secret. This is a manual
process, so your talk won't immediately show up there once you've
upload it. Once we've processed your talk, you can use the
backstage area to check if your talk has been correctly reencoded
and see the progress on captions. You can also check out other
people's talks. Enjoy!${fill}

Thank you so much for contributing to ${conf-name} ${year}!

${signature}")
   (car group)
   (list
		:email-notes (emacsconf-surround "ZZZ: " (plist-get (cadr group) :email-notes) "\n\n" "")
    :backstage (emacsconf-replace-plist-in-string
								(list :year emacsconf-year)
								"https://media.emacsconf.org/${year}/backstage/")
		:plural (if (= 1 (length (cdr group))) "" "s")
    :backstage-user emacsconf-backstage-user
    :backstage-password emacsconf-backstage-password
		:upload-url
		(concat "https://upload.emacsconf.org/?sid="
						emacsconf-year
						"-"
						emacsconf-upload-password
						"-"
						(mapconcat (lambda (o) (plist-get o :slug)) (cdr group) "-"))
		:upload-password emacsconf-upload-password
		:video-target-date emacsconf-video-target-date
		:name (plist-get (cadr group) :speakers-short)
		:email (car group)
		:user-email user-mail-address
    :signature user-full-name
		:conf-name emacsconf-name
    :year emacsconf-year)))

(defun emacsconf-mail-upload-and-backstage-info-to-waiting-for-prerecs ()
	"Mail upload and backstage information to all speakers who will submit files."
	(interactive)
	(let ((groups (emacsconf-mail-groups (seq-filter (lambda (o)
																			 (or (string= (plist-get o :status) "WAITING_FOR_PREREC")
																					 (string= (plist-get o :status) "TO_CONFIRM")))
																		 (emacsconf-get-talk-info)))))
		(dolist (group groups)
			(emacsconf-mail-upload-and-backstage-info group))))

(defun emacsconf-mail-backstage-info (group)
	"E-mail backstage access information to GROUP."
  (interactive (list (emacsconf-mail-complete-email-group)))
  (emacsconf-mail-prepare
	 (list
		:subject "EmacsConf backstage area with videos and other resources"
		:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:log-note "emacsconf-mail-backstage-info"
		:body
		"Hi ${name}!

You're getting this e-mail because you are a ${role} for ${conf-name} ${year}. (Thanks!)
As a perk, you get early access as the talks come in.${fill}

We've set up ${backstage} as the backstage area where you can view the
videos and resources uploaded so far. You can access it with the
username \"${backstage-user}\" and the password \"${backstage-password}\".
Please keep the backstage password and other speakers' talk resources
secret. ${backstage-use}${fill}

Thank you!

${signature}")
   (car group)
   (list
    :backstage (emacsconf-replace-plist-in-string
								(list :year emacsconf-year)
								"https://media.emacsconf.org/${year}/backstage/")
		:role (or (plist-get (cadr group) :role) "speaker")
		:plural (if (= 1 (length (cdr group))) "" "s")
		:backstage-use
		(cond
		 ((string= (plist-get (cadr group) :role) "volunteer")
			"If you see a talk that you'd like to caption, please let us know and we can reserve it for you. I'll also let people periodically know when more talks come in.")
		 ((string= (plist-get (cadr group) :status) "WAITING_FOR_PREREC")
			"As we add more talks, you can skim through any relevant ones to
see if there are any points you'd like to build on in your talk.
Also, you can get a sense of what we do behind the scenes to try
to get as many talks captioned for broadcast, and what you can do
to make it easier. (A script or a text file with names and
technical terms can be helpful. No need to type out a manual
transcript if you don't start from a script.) After you upload
your talk and we process the files, you can use the backstage
area to check the quality of the reencoded video.")
		 (t
			"You can confirm the quality of your talk's reencoding to make sure everything plays as well as you'd like (and
check the captions after they're edited), and you can watch other
people's talks too."))
    :backstage-user emacsconf-backstage-user
    :backstage-password emacsconf-backstage-password
		:name (plist-get (cadr group) :speakers-short)
		:email (car group)
		:user-email user-mail-address
    :signature user-full-name
		:conf-name emacsconf-name
    :year emacsconf-year)))

(defun emacsconf-mail-backstage-info-to-volunteer (volunteer)
	"E-mail backstage info to captioning volunteers."
	(interactive (list (emacsconf-complete-volunteer)))
	(emacsconf-mail-backstage-info
	 (list
		(assoc-default "EMAIL" volunteer)
		(list :role "volunteer"
					:speakers-short
					(or (assoc-default "NAME" volunteer)
							(assoc-default "NAME_SHORT" volunteer))))))

(defun emacsconf-mail-backstage-info-to-captioning-volunteers ()
	"E-mail backstage info to captioning volunteers."
	(interactive)
	(dolist (volunteer (emacsconf-get-volunteer-info "caption"))
		(emacsconf-mail-backstage-info
		 (list
			(assoc-default "EMAIL" volunteer)
			(list :role "volunteer"
						:speakers-short
						(or (assoc-default "NAME" volunteer)
								(assoc-default "NAME_SHORT" volunteer)))))))

(defun emacsconf-mail-last-minute-activation ()
  "E-mail backstage info to captioning volunteers."
	(interactive)
	(dolist (volunteer (emacsconf-get-volunteer-info "lastmin"))
    (emacsconf-mail-prepare
     (list
      :subject "${conf-name} ${conf-year}: Finishing touches! =)"
		  :reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		  :mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
      :body
      "Hello, ${name-short}!

Home stretch! ${conf-name} ${conf-year} is coming up this weekend.
It looks like we're in pretty good shape, and I'm excited about how things will go.

If you happen to find yourself with some extra time, we'd love it if you
could check out the backstage area for whichever talks you're interested
in. Here's the URL:

   ${backstage-url}

You could watch a talk or two (or more!), see if there are any
video/audio/caption glitches, add a couple of questions or notes to the
Etherpad to get the ball rolling... Whatever you think might help make
${conf-name} smoother and more fun!

No worries if you're busy. =)

Thanks for being part of ${conf-name} ${conf-year}!

${user-signature}")
     (assoc-default "EMAIL" volunteer)
     (list
      :backstage-url (emacsconf-backstage-url)
      :conf-name emacsconf-name
      :conf-year emacsconf-year
      :email (assoc-default "EMAIL" volunteer)
      :user-email user-mail-address
      :user-signature user-full-name
      :name-short (or (assoc-default "NAME" volunteer)
								      (assoc-default "NAME_SHORT" volunteer))))))

(defun emacsconf-mail-template-volunteers-thanks-after-conference ()
  (interactive)
  (let ((groups
         (with-current-buffer (find-file-noselect emacsconf-org-file)
           (org-map-entries (lambda ()
                              (list :name (or (org-entry-get (point) "NAME_SHORT")
                                              (org-entry-get (point) "NAME"))
                                    :email (org-entry-get (point) "EMAIL")
                                    :thanks (org-entry-get (point) "THANKS")
                                    :tags (string-join (org-get-tags) ", ")))
                            "THANKS={.}"))))
    (dolist (volunteer groups)
      (emacsconf-mail-prepare
       (list
        :subject "${conf-name} ${conf-year}: Thank you for volunteering! =)"
		    :reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		    :mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
        :body
        "Hello, ${name}!

${thanks} Hope you can join us again next year!

Best regards,

${user-signature}")
       (plist-get volunteer :email)
       (append volunteer
               (list
                :conf-name emacsconf-name
                :conf-year emacsconf-year
                :user-email user-mail-address
                :user-signature user-full-name))))))

(defun emacsconf-mail-backstage-info-to-speakers-and-captioners ()
  (interactive)
  (let ((template (emacsconf-mail-merge-get-template "upload-and-backstage-info"))
        (speaker-groups
         (seq-uniq
          (mapcar
           (lambda (talk)
             (list
              :name (plist-get talk :speakers-short)
              :email (plist-get talk :email)
              :role "speaker"
              :backstage-use
              "As we add more talks, you can skim through any relevant ones to
see if there are any points you'd like to build on in your talk.
Also, you can get a sense of what we do behind the scenes to try
to get as many talks captioned for broadcast, and what you can do
to make it easier. (A text file with names and technical terms
can be helpful. No need to type out a manual transcript if you
don't start from a script.) After you upload your talk and we
process the files, you can use the backstage area to check the
quality of the reencoded video."))
           (seq-filter (lambda (o) (string= (plist-get o :status) "WAITING_FOR_PREREC"))
                       (emacsconf-filter-talks (emacsconf-get-talk-info))))))
        (volunteer-groups
         (with-current-buffer (find-file-noselect emacsconf-org-file)
           (org-map-entries (lambda ()
                              (list :name (org-entry-get (point) "NAME_SHORT")
                                    :email (org-entry-get (point) "EMAIL")
                                    :role "captioning volunteer"
                                    :backstage-use "If you see a talk that you'd like to caption, you can e-mail me at sacha@sachachua.com and I can reserve it for you."))
                            "captions"))))
    (mapcar (lambda (g) (emacsconf-mail-backstage-info g template))
            (append
             speaker-groups
             (seq-remove (lambda (v) (seq-find (lambda (s) (string= (plist-get s :email)
                                                                    (plist-get v :email)))
                                               speaker-groups))
                         volunteer-groups)))))

(defun emacsconf-mail-intro-to-all (&optional types)
	"Ask speakers to review intros and let them know that check-in info will come soon."
	(interactive)
	(let* ((log-note "sent intro")
				 (talks (emacsconf-filter-talks-by-logbook
								 log-note
								 (emacsconf-active-talks (emacsconf-get-talk-info))))
				 (talk-groups (seq-group-by
											 (lambda (talk)
												 (cond
                          ((plist-get talk :live) 'live-talk)
													((member (plist-get talk :status)
                                   (list "WAITING_FOR_PREREC" "TO_CONFIRM"))
													 'waiting-for-prerec)
													((string= (plist-get talk :qa-type) "live")
													 'live)
													((or (string= (plist-get talk :qa-type) "irc")
															 (string= (plist-get talk :qa-type) "pad"))
													 'pad-or-irc)
													((string= (plist-get talk :qa-type) "none")
													 'after)
													(t (error "Exception for %s" (plist-get talk :slug)))))
											 (seq-filter (lambda (o) (plist-get o :email))
																	 talks)))
				 (base (list :reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
										 :log-note log-note
										 :mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}")))
		(setq types (or types (mapcar 'car talk-groups)))
		(dolist (type types)
			(when (assoc-default type talk-groups)
				(dolist (group (emacsconf-mail-groups (assoc-default type talk-groups)))
					(emacsconf-mail-prepare
					 (append
						base
            (pcase type
                  ('live-talk
							     (list
								    :subject "${conf-name} ${year}: confirming with you, also please check intro pronunciation"
								    :body
								    "${email-notes}Hi, ${name}!

How are you feeling about ${conf-name}? It's coming up in a month.
I wanted to check in with all the speakers in case things have come up.
I have you penciled in for a live talk. In case life
has become unexpectedly busy for you and you're not sure if
you want to do it, let me know and I can adjust the schedule.
No stress. =) ${fill}

Since you're planning to do a live talk, I'll set up a BigBlueButton web
conference room. I plan to bring the web conference server up on Friday
night before the conference, and I'll e-mail you the check-in
information then so that you can test things if you like. If you want to
test things beforehand, let me know what time and date might work for
you and I can set that up.${fill}

Also, could you please take a minute to check if I pronounce your name
correctly in the intro I recorded? It's really easy for me to re-record
the video, so please don't hesitate to correct me! The recording is at ${intro-url} ,
and you can also find it under \"--intro.webm\" in your talk's section
at ${backstage-url-with-credentials} . If it needs tweaking, you can
upload a recording to ${upload-url} (password ${upload-password}) or
e-mail me the corrections.

Best regards,

${signature}"))
							    ('waiting-for-prerec
							     (list
								    :subject "${conf-name} ${year}: please check intro pronunciation"
								    :body
								    "${email-notes}Hi, ${name}!

I'm looking forward to your presentation, especially if you can put together
a recorded video in the next few weeks so we can caption it before it
goes live. =) (No stress!)

Could you please take a minute to check if I pronounce your
name correctly in the intro I recorded? It's really easy for me to re-record
the video, so please don't hesitate to correct me! The recording is at ${intro-url}
, and you can also find it under \"--intro.webm\" in your talk's section
at ${backstage-url-with-credentials} . If it needs tweaking, you can
upload a recording to ${upload-url} (password ${upload-password}) or
e-mail me the corrections.${fill}

Best regards,

${signature}"))
							    ('live
							     (list
								    :subject "${conf-name} ${year}: thanks again for your video, also please check intro pronunciation"
								    :body
								    "${email-notes}Hi, ${name}!

Thanks again for uploading your presentation early! Since you're
planning to do a live Q&A session, I'll set up a BigBlueButton web
conference room. I plan to bring the web conference server up on Friday
night before the conference, and I'll e-mail you the check-in
information then so that you can test things if you like. If you want to
test things beforehand, let me know what time and date might work for
you and I can set that up.${fill}

Also, could you please take a minute to check if I pronounce your name
correctly in the intro I recorded? It's really easy for me to re-record
the video, so please don't hesitate to correct me! The recording is at ${intro-url} ,
and you can also find it under \"--intro.webm\" in your talk's section
at ${backstage-url-with-credentials} . If it needs tweaking, you can
upload a recording to ${upload-url} (password ${upload-password}) or
e-mail me the corrections.

Best regards,

${signature}"))
							    ('pad-or-irc
							     (list
								    :subject "${conf-name} ${year}: thanks again for your video, also please check intro pronunciation"
								    :body
								    "${email-notes}Hi, ${name}!

Thanks again for uploading your presentation early!

Could you please take a minute to check if I pronounce your name
correctly in the intro I recorded? It's really easy for me to re-record
the video, so please don't hesitate to correct me! The recording is at ${intro-url} ,
and you can also find it under \"--intro.webm\" in your talk's section
at ${backstage-url-with-credentials} . If it needs tweaking, you can
upload a recording to ${upload-url} (password ${upload-password}) or
e-mail me the corrections.${fill}

We'll send you check-in instructions on the Friday before the conference
so that you'll be all set.

Best regards,

${signature}"))
							    ('after
							     (list
								    :subject "${conf-name} ${year}: thanks again for your video, please check intro pronunciation"
								    :body
								    "${email-notes}Hi, ${name}!

Thanks again for uploading your presentation early!

Could you please take a minute to check if I pronounce your name
correctly in the intro I recorded? It's really easy for me to re-record
the video, so please don't hesitate to correct me! The recording is at ${intro-url} ,
and you can also find it under \"--intro.webm\" in your talk's section
at ${backstage-url-with-credentials} . If it needs tweaking, you can
upload a recording to ${upload-url} (password ${upload-password}) or
e-mail me the corrections.${fill}

You've indicated that you won't be able to attend the conference
itself. That's cool, we'll collect questions during the conference and
e-mail you afterwards. If I got your preferences wrong, please let me
know if you'd like to handle questions during the conference via
Etherpad, IRC, or a live web conference. We'd love to have you join
us!

Best regards,

${signature}"))
							    (_ (error "Unknown type %s" (symbol-name type)))))
					 (car group)
					 (list
						:email-notes (or (plist-get (car group) :email-notes) "")
						:conf-name emacsconf-name
						:year emacsconf-year
						:name (plist-get (cadr group) :speakers-short)
						:email (car group)
						:user-email user-mail-address
						:signature user-full-name
						:backstage-url-with-credentials
						(mapconcat (lambda (talk)
												 (format "https://%s:%s@media.emacsconf.org/%s/backstage/#%s"
																 emacsconf-backstage-user
																 emacsconf-backstage-password
																 emacsconf-year
																 (plist-get talk :slug)))
											 (cdr group)
											 " , ")
						:upload-url (concat "https://upload.emacsconf.org/?sid="
																emacsconf-upload-password
																"-"
																(mapconcat (lambda (o) (plist-get o :slug)) (cdr group) "-"))
						:upload-password emacsconf-upload-password
						;; :bbb-url
						;; (cond
						;;  ((string= (plist-get (cadr group) :qa-type) "none")
						;; 	"{ZZZ: No BBB URL because Q&A is after the conference}")
						;;  ((null (file-exists-p
						;; 				 (expand-file-name
						;; 					(format "assets/redirects/open/bbb-%s.html" (plist-get (cadr group) :slug))
						;; 					emacsconf-backstage-dir)))
						;; 	(error "Backstage redirect for %s does not exist" (plist-get (cadr group) :slug)))
						;;  ((null (= (length (seq-uniq (mapcar (lambda (o) (plist-get o :bbb-room)) (cdr group)))) 1))
						;; 	(error "Number of rooms for %s speaker: %d"
						;; 				 (plist-get (cadr group) :slug)
						;; 				 (length (seq-uniq (mapcar (lambda (o) (plist-get o :bbb-room)) (cdr group))))))
						;;  (t (emacsconf-backstage-url (plist-get (car (cdr group)) :bbb-backstage))))
						;; :bbb-tips (concat emacsconf-base-url emacsconf-year "/bbb-for-speakers/")
						:intro-url (mapconcat
												(lambda (talk)
													(if (file-exists-p (expand-file-name
																							(emacsconf-talk-file talk "--intro.webm")
																							emacsconf-backstage-dir))
															(format "https://%s:%s@media.emacsconf.org/%s/backstage/%s--intro.webm"
																			emacsconf-backstage-user
																			emacsconf-backstage-password
																			emacsconf-year
																			(plist-get talk :file-prefix))
														(error "No intro file for %s" (plist-get talk :slug))))
												(cdr group)
												" , "))))))))

(defun emacsconf-mail-nonpublic-recordings (&optional info)
  "E-mail speakers for talks that have been uploaded but not published."
  (interactive)
	(let* ((talks
					(emacsconf-filter-talks-by-logbook
					 "emacsconf-mail-nonpublic-recording"
					 (seq-filter
						(lambda (o) (and (plist-get o :video-file)
														 (not (plist-get o :public))
														 (not (string= (plist-get o :qa-type) "email"))))
						(emacsconf-publish-prepare-for-display (or info (emacsconf-get-talk-info)))))
					)
				 (groups (emacsconf-mail-groups talks)))
		(dolist (group groups)
			(emacsconf-mail-prepare
			 (list
				:subject "${conf-name} ${year}: Do you want to publish ${slugs} before the conference?"
				:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
				:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
				:log-note
				"emacsconf-mail-nonpublic-recordings - sent publishing invitation"
				:body
				"Hello, ${speakers-short}!

Two weeks to go until ${conf-name} ${year}! We're looking at a pretty full schedule, so there'll be about ${qa-duration} minutes of on-stream Q&A, but you can continue to answer questions if you like even when the talk moves off-stream.

If you want, we can publish your presentation early so that if that you can refer to it in any posts you want to make online, and people can check it out and come to the Q&A with more prepared questions. Totally optional, it's okay to say no, it's okay to say yes. You can see ${media-url} for the talks that have been published so far. For example, the community talk is almost 1.5 hours, so yeah, that's definitely worth being able to listen to it in short bursts here and there... For other talks, it might be nice for people to have time to try out the ideas and then come to the Q&A for the discussion. It's also okay if you want to save it as a bit of a surprise.

Let me know if you want me to post your presentation at ${urls} online before the conference!

${signature}")
			 (or (plist-get group :email)
					 (plist-get (car (cdr group)) :email))
			 (list
				:year emacsconf-year
				:base-url emacsconf-base-url
				:media-url (format "%s%s/" emacsconf-media-base-url emacsconf-year)
				:conf-name emacsconf-name
				:user-email user-mail-address
				:date (format-time-string "%Y-%m-%d")
				:email (or (plist-get group :email)
									 (plist-get (car (cdr group)) :email))
				:urls (mapconcat (lambda (o) (plist-get o :absolute-url))
												 (cdr group) " and ")
				:qa-duration (let ((durations (sort (seq-uniq (mapcar (lambda (o) (plist-get o :buffer))
																															(cdr group))))))
											 (if (= (length durations) 1)
													 (number-to-string (car durations))
												 (format "%d-%d" (car durations)
																 (car (last durations)))))
				:speakers-short
				(or
				 (plist-get group :speakers-short)
				 (plist-get (car (cdr group)) :speakers-short))
				:signature user-full-name
				:slugs (emacsconf-slugs (cdr group)))))
		talks))

(defun emacsconf-mail-template-mumble (volunteer)
	(interactive (list (emacsconf-complete-volunteer)))
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: Coordinating during EmacsConf: IRC in #emacsconf-org and Mumble voice communication"
		:reply-to "${user-email}, ${email}"
		:mail-followup-to "${user-email}, ${email}"
		:body
		"Hi, ${name-short}!

${email-notes}

We are getting ready for ${conf-name}, which is in a little less than a
week and a half. I really appreciate that you're volunteering to help! A
few other people have also signed on to make this happen, yay. Let's
figure out a good way to coordinate.${wrap}

The #emacsconf-org IRC channel is on libera.chat. This is where people
will ask if they need our help and this is also where speakers might
check in. You can use whichever IRC client you'd like to connect to it;
I use ERC inside Emacs. Alternatively, you can also use the web chat
client at ${chat-url} , which I'll bring up shortly before the
conference.${wrap}

It also helps to have a voice channel so that we can quickly coordinate.
We've used Mumble in the past, and it might be handy again this year. If
you'd like to use it too, you can download a desktop or mobile client
from https://www.mumble.info/downloads/ .  Please set it up to connect
to ${mumble-server}, register your account by right-clicking on your
username and choosing \"Register\", and let me know your username so
that I can add you to the access control lists.

Please feel free to reach out if you have any questions.  Thank you so
much for contributing to ${conf-name} ${year}!

${signature}
")
	 (assoc-default "EMAIL" volunteer)
	 (list
		:email-notes
		(emacsconf-surround
		 "ZZZ: "
		 (replace-regexp-in-string
			":volunteer" ""
			(assoc-default "ALLTAGS" volunteer))
		 "\n\n" "")
		:mumble-server "mumble.emacsconf.org"
		:chat-url "https://chat.emacsconf.org/?join=emacsconf-accessible,emacsconf,emacsconf-gen,emacsconf-dev,emacsconf-org"
		:name-short (assoc-default "NAME_SHORT" volunteer)
		:conf-name emacsconf-name
		:year emacsconf-year
		:email (assoc-default "EMAIL" volunteer)
		:base-url emacsconf-base-url
		:signature user-full-name
		:user-email user-mail-address)))

(defun emacsconf-mail-checkin-instructions-to-all (&optional info)
	"Draft check-in instructions for all speakers."
	(interactive)
	(let* ((talks
					(emacsconf-filter-talks-by-logbook
					 "sent check-in information"
					 (seq-filter (lambda (o) (and (plist-get o :email)
																				(plist-get o :q-and-a)))
											 (emacsconf-publish-prepare-for-display (or info (emacsconf-get-talk-info))))))
				 (by-attendance (seq-group-by (lambda (o) (null (string-match "after\\|none" (plist-get o :qa-type))))
																			talks)))
		(when (assoc-default nil by-attendance)
			(dolist (group (emacsconf-mail-groups (assoc-default nil by-attendance)))
				(emacsconf-mail-checkin-instructions-for-nonattending-speakers group)))
		(dolist (group (emacsconf-mail-groups (assoc-default t by-attendance)))
			(emacsconf-mail-checkin-instructions-for-attending-speakers group))))

(defun emacsconf-mail-schedule-updates ()
  "E-mail general schedule updates."
  (interactive)
  (let* ((log-note (concat "sent schedule as of " (format-time-string "%Y-%m-%d")))
         (talks (emacsconf-filter-talks-by-logbook
                 log-note
                 (emacsconf-rescheduled-talks)))
         (groups (emacsconf-mail-groups talks)))
    (dolist (group groups)
      (emacsconf-mail-interim-schedule-update group log-note))))

(defun emacsconf-mail-interim-schedule-update (group &optional log-note)
	"E-mail a quick update about the schedule."
	(interactive (list
								(let* ((emacsconf-publishing-phase 'conference)
											 (talk (emacsconf-complete-talk-info)))
									(list (plist-get talk :email)
												talk))))
	(let ((summary
				 (mapconcat
					#'emacsconf-schedule-format-difference
					(if (plist-get group :slug)
							(list group)
						(cdr group))
					"; "))
				(checkin-icals
				 (seq-keep
					(lambda (talk)
						(let ((filename (expand-file-name (concat (plist-get talk :file-prefix) "--backstage--checkin.ics") emacsconf-cache-dir)))
							(when (file-exists-p filename)
								filename)))
					(cdr group))))
		(emacsconf-mail-prepare
		 (list
			:subject "${conf-name} ${year}: Schedule update as of ${date}: ${summary}"
			:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
			:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
			:log-note
			(lambda ()
				(dolist (talk (cdr group))
					(emacsconf-with-talk-heading talk
						(emacsconf-schedule-save-emailed-time)))
				(concat "emacsconf-mail-interim-schedule-update" (if log-note (concat ": " log-note) "") " - " summary))
			:body
			"Hello, ${speakers-short}!

I tweaked the schedule a lot to try to squeeze in as much as possible. (Why yes, it's a very Emacs-y approach to conferences... Sorry for the disruption!) If it's okay with you, your new schedule is:

${schedule}

${ical}We're hoping to gradually firm this schedule up, so please let us know if you need to reschedule!

(This isn't the final e-mail with all the check-in information yet. I'll probably send that one this Friday. This is more of a save-the-date / heads-up. =) )

${signature}")
		 (or (plist-get group :email)
				 (plist-get (car (cdr group)) :email))
		 (list
			:year emacsconf-year
			:base-url emacsconf-base-url
			:conf-name emacsconf-name
			:user-email user-mail-address
			:date (format-time-string "%Y-%m-%d")
			:email (or (plist-get group :email)
								 (plist-get (car (cdr group)) :email))
			:speakers-short
			(or
			 (plist-get group :speakers-short)
			 (plist-get (car (cdr group)) :speakers-short))
			:signature user-full-name
			:summary summary
			:ical (if checkin-icals
								(format
								 "I'm experimenting with attaching an iCal so you can get a sense of where you are in the schedule. It's also available at %s in case there have been other updates.\n\n"
								 (mapconcat
									(lambda (filename)
										(emacsconf-backstage-url (file-name-nondirectory filename)))
									checkin-icals))
							"")
			:schedule
			(mapconcat (lambda (talk)
									 (emacsconf-indent-string
										(concat
										 (emacsconf-mail-format-talk-schedule
											talk
											(concat
											 (plist-get talk :emailed-schedule)
											 (format-time-string
												" %Z"
												(plist-get talk :start-time)
												emacsconf-timezone))
											t
											))
										2))
								 (if (plist-get group :slug)
										 (list group)
									 (cdr group))
								 "\n\n")))
		(save-excursion
			(goto-char (point-max))
			(mapc (lambda (file)
							(mml-attach-file file "text/calendar" "Calendar entry as attachment" "attachment"))
						checkin-icals))))

(defun emacsconf-mail-check-in-update (talk-or-group)
	"E-mail day-of schedule updates"
	(interactive (list (emacsconf-complete-talk-info)))
	(let ((groups
         (emacsconf-mail-groups (if (plist-get talk-or-group :slug)
                      (list talk-or-group)
                    talk-or-group))))
		(dolist (group groups)
			(emacsconf-mail-prepare
			 (list
				:subject "${conf-name} ${year}: SCHEDULE UPDATE - new check-in time ${checkin-time}"
				:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
				:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
				:log-note "emacsconf-mail-check-in-update"
				:body
				"${email-notes}Hello, ${speakers-short}!

We tweaked the schedule a bit! Your new check-in information is:

${checkin-info}

Please check in early so that we can deal with scheduling changes
or technical issues, and so that we don't worry too much about
missing speakers (aaah!). You can find the check-in
process at ${base-url}${year}/speakers/ . ${wrap}

If something comes up, please let us know as soon as you can.

Thank you for sharing your time and energy with the ${conf-name}
community!

${signature}

p.s. If you need to cancel, that's okay too, life happens. Let me know
as soon as you can and I'll try to shuffle things around. Thank you!")
			 (car group)
			 (list
				:year emacsconf-year
				:base-url emacsconf-base-url
				:conf-name emacsconf-name
				:user-email user-mail-address
				:email (car group)
				:checkin-time (mapconcat (lambda (o)
																	 (emacsconf-timezone-strings-combined
																		(plist-get o :checkin-time)
																		(plist-get o :timezone)))
																 (cdr group)
																 "; ")
				:emergency emacsconf-emergency-contact
				:plural (if (> (length (cdr group)) 1) "s" "")
				:speakers-short (plist-get (cadr group) :speakers-short)
				:url (mapconcat (lambda (o) (concat emacsconf-base-url (plist-get o :url)))
												(cdr group) " , ")
				:email-notes (emacsconf-surround "ZZZ: " (plist-get (cadr group) :email-notes) "\n\n" "")
				:signature user-full-name
				:checkin-info
				(mapconcat
				 (lambda (o)
					 (emacsconf-replace-plist-in-string
						(append (list :base-url emacsconf-base-url
													:check-in
													(concat
													 "Before "
													 (emacsconf-timezone-strings-combined
														(plist-get o :checkin-time)
														(plist-get o :timezone))
													 "\n  (this is " (plist-get o :checkin-label) ")"
													 "\n")
													:qa-info-speakers
													(cond
													 ((or (plist-get o :live) (null (plist-get o :video-file))) ;; intentionally a live talk
														(concat "Talk & Q&A BigBlueButton room: "
																		(emacsconf-backstage-url (plist-get o :bbb-backstage))))
													 ((string= (plist-get o :qa-type) "none")
														"Q&A: After the event; we'll collect the questions and e-mail them to you")
													 ((string= (plist-get o :qa-type) "live")
														(concat "Q&A BigBlueButton room: "
																		(emacsconf-backstage-url (plist-get o :bbb-backstage))))
													 ((string= (plist-get o :qa-type) "irc")
														(concat "Q&A: On IRC: #" (plist-get o :channel) " ( " (plist-get o :webchat-url) " )"))
													 ((string= (plist-get o :qa-type) "pad")
														(concat "Q&A: On Etherpad"))
													 (t "Q&A: After the event; we'll collect the questions and e-mail them to you"))
													)
										o)
						"- ${title}
  Info and sched: ${base-url}${url}
  Check-in: ${check-in}
  Pad: ${pad-url}
  ${qa-info-speakers}"))
				 (cdr group) "\n\n"))))))

(defun emacsconf-mail-checkin-instructions-for-attending-speakers (group)
  "Send checkin instructions to speakers who will be there.
GROUP is (email . (talk talk))"
  (interactive (list (emacsconf-mail-complete-email-group
                      (emacsconf-filter-talks-by-logbook
											 "sent check-in information"
											 (seq-remove
												(lambda (o)
													(or
                           (string= (plist-get o :status) "CANCELLED")
                           (null (plist-get o :email))
                           (string-match "after" (or (plist-get o :qa-type) ""))))
												(emacsconf-get-talk-info))))))
	(let ((checkin-icals
				 (seq-keep
					(lambda (talk)
						(let ((filename (expand-file-name (concat (plist-get talk :file-prefix) "--backstage--checkin.ics") emacsconf-cache-dir)))
							(when (file-exists-p filename)
								filename)))
					(cdr group))))
		(emacsconf-mail-prepare
		 (list
			:subject "${conf-name} ${year}: Check-in instructions"
			:reply-to "${user-email}"
			:mail-followup-to "${user-email}"
			:log-note
			(lambda ()
				(dolist (talk (cdr group))
					(emacsconf-with-talk-heading talk
						(emacsconf-schedule-save-emailed-time)))
				"emacsconf-mail-checkin-instructions-for-attending-speakers: sent check-in information for people who will be there")
			:body
			"${email-notes}Hello, ${speakers-short}!

We're looking forward to having you join us at ${conf-name}!
Here's your talk page URL and checkin information:

${checkin-info}${bbb-tech-check-note}

Please check in earlyish so that we can deal with scheduling changes
or technical issues, and so that we don't worry too much about
missing speakers (aaah!). You can find the check-in
process at ${base-url}${year}/speakers/ . ${wrap}

${waiting}If something comes up, please let us know as soon as you can.${wrap}

Thank you for sharing your time and energy with the ${conf-name}
community!

${signature}")
		 (car group)
		 (list
			:year emacsconf-year
			:base-url emacsconf-base-url
			:conf-name emacsconf-name
			:user-email user-mail-address
			:email (car group)
			:emergency emacsconf-emergency-contact
			:plural (if (> (length (cdr group)) 1) "s" "")
			:speakers-short (plist-get (cadr group) :speakers-short)
			:url (mapconcat (lambda (o) (concat emacsconf-base-url (plist-get o :url)))
											(cdr group) " , ")
			:email-notes (emacsconf-surround "ZZZ: " (plist-get (cadr group) :email-notes) "\n\n" "")
			:waiting (let ((waiting (seq-remove (lambda (o) (plist-get o :video-file)) (cdr group))))
								 (cond
									((= (length waiting) 0) "")
									((= (length waiting) 1) "If you happen to be able to get a pre-recorded video together, I think we might be able to still manage that.${fill}\n\n")
									(t "If you happen to be able to get your pre-recorded videos together, I think we might be able to still manage them.${fill}\n\n")))
			:signature user-full-name
			:bbb-tech-check-note
			(if (seq-find (lambda (o)
											(or (plist-get o :live)
													(null (plist-get o :video-file))
													(string= (plist-get o :qa-type) "live")))
										(cdr group))
					"\n\nIt might be a good idea to do a tech check to make sure I didn't mess up BigBlueButton. =) Feel free to connect to your BigBlueButton room before the conference using the URL and moderator code above so that you can try your audio, screensharing (optional), webcam (optional), etc. The server is up at the moment and should continue to be up until the conference, so you can do your tech check early if you want.${wrap}"
				"")
			:checkin-info
			(mapconcat
			 (lambda (o)
				 (emacsconf-replace-plist-in-string
					(append (list :base-url emacsconf-base-url
												:checkin-channel emacsconf-erc-checkin-channel
												:checkin-url (plist-get o :checkin-chat-url)
												:check-in
												(concat
												 "Before "
												 (emacsconf-timezone-strings-combined
													(plist-get o :checkin-time)
													(plist-get o :timezone))
												 "\n  (this is " (plist-get o :checkin-label) ")")
												:go-live
												(concat
												 "TO GO LIVE AT "
												 (emacsconf-timezone-strings-combined
													(plist-get o :live-time)
													(plist-get o :timezone)))
												:qa-info-speakers
												(cond
												 ((or (plist-get o :live) (null (plist-get o :video-file)))	;; intentionally a live talk
													(unless (plist-get o :bbb-room) (error "No BBB room for %s" (plist-get o :slug)))
													(concat
													 (plist-get o :bbb-room-with-code)
													 (if (plist-get o :bbb-mod-code)
															 (concat
																"\n"
																"In case it doesn't prefill the moderator code, use this one: "
																(plist-get o :bbb-mod-code))
														 "")))
												 ((string= (plist-get o :qa-type) "none")
													"Q&A: After the event; we'll collect the questions and e-mail them to you")
												 ((string= (plist-get o :qa-type) "live")
													(unless (plist-get o :bbb-room) (error "No BBB room for %s" (plist-get o :slug)))
													(concat
													 (plist-get o :bbb-room-with-code)
													 (if (plist-get o :bbb-mod-code)
															 (concat
																"\n  In case it doesn't prefill the moderator code, use this one: "
																(plist-get o :bbb-mod-code))
														 "")))
												 ((string= (plist-get o :qa-type) "irc")
													(concat "Q&A: On IRC: #" (plist-get o :channel) " ( " (plist-get o :webchat-url) " )"))
												 ((string= (plist-get o :qa-type) "pad")
													(concat "Q&A: On Etherpad"))
												 (t "Q&A: After the event; we'll collect the questions and e-mail them to you")))
									o)
					"- ${title}

  CHECK-IN: ${check-in}
  ${go-live}

  You can check in at ${checkin-channel} on libera.chat using your favorite IRC client or
  ${checkin-url}
  (set your nick on the login screen or with the \"/nick YourName\" command)

  Info and sched: ${base-url}${url}
  Pad: ${pad-url}
  ${qa-info-speakers}"))
			 (cdr group) "\n\n")))
		(save-excursion
			(goto-char (point-max))
			(mapc (lambda (file)
							(mml-attach-file file "text/calendar" "Calendar entry as attachment" "attachment"))
						checkin-icals))))

(defun emacsconf-mail-checkin-instructions-for-nonattending-speakers (group)
  "Send checkin note to speakers who will not be there.
GROUP is (email . (talk talk))"
  (interactive (list (emacsconf-mail-complete-email-group
                      (seq-remove
                       (lambda (o)
                         (or
                          (string= (plist-get o :status) "CANCELLED")
                          (null (plist-get o :email))
                          (null (string-match "after" (or (plist-get o :q-and-a) "")))))
                       (emacsconf-get-talk-info)))))
	 (emacsconf-mail-prepare
		(list
		 :subject "${conf-name} ${year}: Check-in instructions in case you happen to want to join us"
		 :reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		 :mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		 :log-note
			(lambda ()
				(dolist (talk (cdr group))
					(emacsconf-with-talk-heading talk
						(emacsconf-schedule-save-emailed-time)))
				"emacsconf-mail-checkin-instructions-for-nonattending-speakers: sent check-in information for people who will not be there")
		 :body
		 "${email-notes}Hello, ${speakers-short}!

Thank you so much for contributing to ${conf-name} ${year}! We're
looking forward to collecting questions and forwarding them to
you by e-mail after the conference. We'll also post the
prerecording at the time that it gets streamed, so people will be
able to access it at ${url} once it has gone live.${wrap}

If it turns out that you can make it to the conference after all, feel
free to drop us a line at #emacsconf-org and we'll let people know
you're around. You can find the check-in process at
${base-url}${year}/speakers/ .

Thank you again for being part of ${conf-name} ${year}!

Sacha")
    (car group)
    (list
     :year emacsconf-year
     :base-url emacsconf-base-url
     :conf-name emacsconf-name
     :email (car group)
		 :user-email user-mail-address
     :speakers-short (plist-get (cadr group) :speakers-short)
     :url (mapconcat (lambda (o) (concat emacsconf-base-url (plist-get o :url)))
                     (cdr group) " , ")
		 :email-notes (emacsconf-surround "ZZZ: " (plist-get (cadr group) :email-notes) "\n\n" ""))))

(defun emacsconf-mail-template-speakers-thanks-after-conference ()
	(interactive)
	(let* ((log-note "sent thanks to speaker after conference")
				 (groups
					(emacsconf-mail-groups
					 (emacsconf-filter-talks-by-logbook
						log-note
						(seq-filter (lambda (o) (plist-get o :email))
												(emacsconf-publish-prepare-for-display (emacsconf-get-talk-info)))))))
		(dolist (group groups)
			(emacsconf-mail-prepare
			 (list
				:subject "Thanks for speaking at ${conf-name} ${year}!"
				:reply-to "${user-email}"
				:mail-followup-to "${user-email}"
				:log-note (concat "emacsconf-mail-template-speakers-thanks-after-conference" (if log-note (concat " " log-note) ""))
				:body
				"${email-notes}Hi, ${speakers-short}!

Thank you so much for being part of ${conf-name} ${year}! Lots of people
enjoyed it, and I'm sure even more will come across the videos in the
days to follow.

We've added the questions and comments that we've collected from
IRC/BBB/Etherpad to ${talk-urls} . For your convenience, I've also
included them below. You can edit the wiki directly or e-mail me
anything you'd like me to add.${wrap}

Videos are up at:

${video-urls}

Please feel free to check for comments.${wrap}

If you want to reupload the video to your own channel, feel free to do
so. If you like, I can switch our playlist to include your version of
the video instead. That way, it might be easier for you to respond to
comments on videos.

If you would like to share more resources or add more answers to
any of the questions, you can add them to the talk page or reply
to this and we can add them for you.

Thanks again for speaking at ${conf-name} ${year}!

${signature}
----
${feedback}
"
				)
			 (car group)
			 (list
				:email-notes (emacsconf-surround "ZZZ: " (string-join (seq-uniq (seq-map (lambda (talk) (plist-get talk :email-notes)) (cdr group)))
																															", ") "\n\n" "")
				:speakers-short (plist-get (cadr group) :speakers-short)
				:conf-name emacsconf-name
				:year emacsconf-year
				:wiki (concat emacsconf-base-url emacsconf-year "/talks/")
				:talk-urls
				(mapconcat
				 (lambda (talk)
					 (plist-get talk :absolute-url))
				 (cdr group)
				 " , ")
				:video-urls
				(mapconcat
				 (lambda (talk)
					 (concat
						(plist-get talk :title) "\n"
						(emacsconf-surround "YouTube - talk: " (plist-get talk :youtube-url) "\n" "")
						(emacsconf-surround "YouTube - Q&A: " (plist-get talk :qa-youtube-url) "\n" "")
						(emacsconf-surround "Toobnix - talk: " (plist-get talk :toobnix-url) "\n" "")
						(emacsconf-surround "Toobnix - Q&A: " (plist-get talk :qa-toobnix-url) "\n" "")))
				 (cdr group)
				 "\n")
				:signature user-full-name
				:email (car group)
				:user-email user-mail-address
				:feedback
				(mapconcat
				 (lambda (talk)
					 (plist-get talk :absolute-url)
					 (with-temp-buffer
						 (insert (emacsconf-talk-markdown-from-wiki (plist-get talk :slug)))
						 (goto-char (point-min))
						 (re-search-forward "^# Discussion" nil t)
						 (buffer-substring (point) (point-max))))
				 (cdr group)
				 "\n---------------------------\n")
				)))))

(defun emacsconf-mail-template-qa-permission (group)
	"Ask for permission to post more of the Q&A."
	(interactive (list (emacsconf-mail-complete-email-group
                      (seq-filter
                       (lambda (o)
												 (and
													(or
                           (emacsconf-talk-file o "--answers--original.vtt")
													 (emacsconf-talk-file o "--original.vtt"))
													(not (string-match "Asked for permission regarding the rest of the Q&A"
																						 (plist-get o :logbook)))))
                       (emacsconf-get-talk-info)))))
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: May we post the rest of the Q&A?"
		:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:log-note "emacsconf-mail-template-qa-permission: Asked for permission regarding the rest of the Q&A"
		:body
		"${email-notes}Hi, ${speakers-short}!

We're experimenting with a new harvesting workflow for live and
Q&A videos this year to make things more predictable for speakers
and participants. Sometimes people have so much fun chatting
after the talk that they might forget that the recording for the
session Q&A will be posted for other people to learn from.

I've trimmed your online videos to roughly when the host left the
BigBlueButton room. There was lots of great discussion
afterwards, though, so I'd love to include the rest of it if
that's okay with you. To make it easier for you to review that
part or reuse what you shared in the Q&A session, I've included
an automatically-generated transcript for the whole Q&A
session. I've indicated the section that got trimmed out of the
published recording with \"NOTE Start of section to review\" in
the transcript. You can watch the session at ${bbb-recording-url} .

- Option A: We could post the rest of the Q&A as is, which lets
  people listen to the conversation and learn from it

- Option B: We can keep the published Q&A video to just the part
  that the host was in, and either you or I can go over the
  transcript to pull out interesting notes for the summary or for
  other posts

What do you think?

${signature}
----
${transcript}
")
	 (car group)
	 (list
		:email-notes (emacsconf-surround "ZZZ: " (string-join (seq-uniq (seq-map (lambda (talk) (plist-get talk :email-notes)) (cdr group)))
																													", ") "\n\n" "")
		:speakers-short (plist-get (cadr group) :speakers-short)
		:conf-name emacsconf-name
		:year emacsconf-year
		:bbb-recording-url
		(mapconcat
		 (lambda (talk)
			 (plist-get talk :bbb-rec))
		 (cdr group)
		 " , ")
		:signature user-full-name
		:email (car group)
		:transcript
		(mapconcat
		 (lambda (talk)
			 (concat
				(plist-get talk :title) "\n\n"
				(mapconcat
				 (lambda (sub)
					 (concat (emacsconf-surround "\nNOTE " (elt sub 4) "\n\n" "")
									 (elt sub 3)))
				 (subed-parse-file (or (emacsconf-talk-file talk "--answers--original.vtt")
															 (emacsconf-talk-file talk "--original.vtt"))) "\n")))
		 (cdr group)
		 "----")
		:user-email user-mail-address))
	(dolist (talk (cdr group))
		(mml-attach-file (or (emacsconf-talk-file talk "--answers--original.vtt")
												 (emacsconf-talk-file talk "--original.vtt"))
										 "text/vtt"
										 (concat "Automatic captions for " (plist-get talk :title))
										 "attachment")))

(defvar emacsconf-sticker-mailer nil "E-mail address of person who sends out stickers.")

(defun emacsconf-mail-template-mailing-address (group)
	(interactive (list (emacsconf-mail-complete-email-group)))
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: Can we send you a sticker or pin of appreciation?"
		:reply-to "${user-email}, ${sticker-mailer}, ${email}"
		:mail-followup-to "${user-email}, ${sticker-mailer}, ${email}"
		:log-note "emacsconf-mail-template-mailing-address: Asked for mailing address"
		:body
		"${email-notes}Hi, ${speakers-short}!

We have swag again this year, thanks to Corwin
Brust! Would you like a sticker or a pin as a
small token of our appreciation? This is what they
look like:

https://bru.st/i/ecswag.jpg

(It's also part of our Evil Plan: maybe people
will see the sticker or the pin and talk to you
about Emacs! =) )

If you want one, please e-mail your mailing
address and your preference* (sticker or pin) to
corwin@bru.st . We promise to use your address
only for sending it.

(* While supplies last; Corwin thinks there should
be plenty, but just in case, feel free to send us
your second choice too.)

Thank you so much for contributing to ${conf-name} ${year}!

${signature}
")
	 (car group)
	 (list
		:email-notes (emacsconf-surround "ZZZ: " (string-join (seq-uniq (seq-map (lambda (talk) (plist-get talk :email-notes)) (cdr group)))
																													", ") "\n\n" "")
		:speakers-short (plist-get (cadr group) :speakers-short)
		:conf-name emacsconf-name
		:year emacsconf-year
		:email (car group)
		:base-url emacsconf-base-url
		:signature user-full-name
		:user-email user-mail-address
		:sticker-mailer emacsconf-sticker-mailer)))

(defun emacsconf-mail-template-mailing-address-to-all ()
	"Ask for mailing address."
	(interactive)
	(let* ((log-note "asked for mailing address")
				 (groups
					(emacsconf-mail-groups
					 (emacsconf-filter-talks-by-logbook
						log-note
						(seq-filter (lambda (o) (plist-get o :email))
												(emacsconf-publish-prepare-for-display (emacsconf-get-talk-info)))))))
		(dolist (group groups)
			(emacsconf-mail-template-mailing-address group))
		(message "Drafted %d messages" (length groups))))

(defun emacsconf-mail-template-bbb-admin (volunteer)
	(interactive (list (emacsconf-complete-volunteer)))
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: bbb.emacsverse.org admin account"
		:reply-to "${user-email}, ${email}"
		:mail-followup-to "${user-email}, ${email}"
		:body
		"Hi, ${name-short}!

${email-notes}https://bbb.emacsverse.org
E-mail: ${email}
Password: ZZZ

I made you an administrator account so that you can use the top right
drop down - Administrator panel to look at the server rooms. That should
make it easier to see which rooms have people in it, and you can join
the rooms from the list as well.

Thank you so much for helping with ${conf-name} ${year}!

${signature}
")
	 (assoc-default "EMAIL" volunteer)
	 (list
		:email-notes
		(or (assoc-default "EMAIL_NOTES" volunteer #'string=) "")
		:name-short (assoc-default "NAME_SHORT" volunteer)
		:conf-name emacsconf-name
		:year emacsconf-year
		:email (assoc-default "EMAIL" volunteer)
		:base-url emacsconf-base-url
		:signature user-full-name
		:user-email user-mail-address)))

(defun emacsconf-mail-template-hosts-before-conference (volunteer)
  "Hosting process."
	(interactive)
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: Hosting process"
		:body
		"Thank you for volunteering to host sessions at EmacsConf 2026!
I hope these quick notes will help us get off the ground smoothly.
I'll put them at https://pad.emacsconf.org/hosting in case we have any last-minute additions.

Checking in:

- Please check in to #emacsconf-org on libera.chat using your favourite IRC client or https://chat.emacsconf.org/?join=emacsconf,emacsconf-gen,emacsconf-dev,emacsconf-org
- We'll use Mumble for emergency communications, when we need people's attention and we can't reach people by IRC. If that fails, I'm at sacha@sachachua.com
- I plan to be online in #emacsconf-org and Mumble at 7:30 AM UTC-5. You don't have to join that early, but you're welcome to keep me company as I warm up the streams and prepare for takeoff.
- Please use https://pad.emacsconf.org/emacsconf-2026-backstage to call dibs on talks to host

Keeping track of the time:

- https://media.emacsconf.org/2026/backstage should have the latest times under the talk titles. Click on the talk box in the schedule to jump to it. Click on a time to see a basic countdown timer. Note: I don't have any alarms or notifications set up yet.
- https://gist.githubusercontent.com/yantar92/b561cdd7a8403ebf4554e3dad392545d/raw/5f7ce362d56a8731defcdcc0d65025f38578e913/emacsconf-host.el might be an Emacs-y way to keep track of the time.
- I'll also try to put reminders in #emacsconf-org and in BigBlueButton rooms.

Opening URLs:

- You'll probably need the BigBlueButton link, the Etherpad, and IRC. You can get those links from the talk's section in https://media.emacsconf.org/2026/backstage .
- You may want to set pop-up notifications in the BigBlueButton settings.

In case of...:

- Missing speaker or too many issues: That's okay, people can post their questions in the Etherpad and we'll email the speaker afterwards. Let sachac know in #emacsconf-org or Mumble and we can switch the stream to the hallway or the other track.
- Waiting for people to warm up and ask questions: You can thank the speaker, ask questions of your own, make conversation, remind people they can join. If it might be a technical issue, let sachac know.
- Q&A finishing early: That's okay, we can switch to emacsconf-stream-countdown-to-next-talk. Let sachac know.
- Live talk or Q&A running overtime: That's okay. Let people know that they can continue in the BigBlueButton room even when the stream switches to the next talk. Etherpad doesn't have time limits. IRC can have mixed conversations. You can stay with your current Q&A if the next talk is pre-recorded, or you can get ready for the next thing you want to host.
- Private information accidentally shared: Add ! and a text note to the chat so that we can scrub it out of the recording.

Looking forward to your help getting this show on the road!

Sacha")
	 (assoc-default "EMAIL" volunteer)
	 (list
		:conf-name emacsconf-name
		:year emacsconf-year
		)
	 )
  )

(defun emacsconf-mail-template-ask-volunteer-for-mailing-address (volunteer)
	(interactive (list (emacsconf-complete-volunteer)))
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: Thank you! Can we send you a sticker or pin of appreciation?"
		:reply-to "${user-email}, ${sticker-mailer}, ${email}"
		:mail-followup-to "${user-email}, ${sticker-mailer}, ${email}"
		:body
		"Hi, ${name-short}!

${email-notes}

We have swag this year, thanks to Corwin
Brust! Would you like a sticker or a pin as a
small token of our appreciation? This is what they
look like:

https://bru.st/i/ecswag.jpg

(It's also part of our Evil Plan: maybe people
will see the sticker or the pin and talk to you
about Emacs! =) )

If you want one, please e-mail your mailing
address and your preference* (sticker or pin) to
corwin@bru.st . We promise to use your address
only for sending it.

(* While supplies last; Corwin thinks there should
be plenty, but just in case, feel free to send us
your second choice too.)

Thank you so much for contributing to ${conf-name} ${year}!

${signature}
")
	 (assoc-default "EMAIL" volunteer)
	 (list
		:email-notes
		(emacsconf-surround
		 "ZZZ: "
		 (replace-regexp-in-string
			":volunteer" ""
			(assoc-default "ALLTAGS" volunteer))
		 "\n\n" "")
		:name-short (assoc-default "NAME_SHORT" volunteer)
		:conf-name emacsconf-name
		:year emacsconf-year
		:email (assoc-default "EMAIL" volunteer)
		:base-url emacsconf-base-url
		:signature user-full-name
		:user-email user-mail-address
		:sticker-mailer emacsconf-sticker-mailer)))


(defun emacsconf-mail-template-mail-youtube-comments (group)
	"Send more YouTube comments."
	(interactive (list (emacsconf-mail-complete-email-group
                      (seq-filter
                       (lambda (o)
												 (and
													(or
                           (emacsconf-talk-file o "--answers--original.vtt")
													 (emacsconf-talk-file o "--original.vtt"))
													(not (string-match "Asked for permission regarding the rest of the Q&A"
																						 (plist-get o :logbook)))))
                       (emacsconf-get-talk-info)))))
	(emacsconf-mail-prepare
	 (list
		:subject "${conf-name} ${year}: May we post the rest of the Q&A?"
		:reply-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:mail-followup-to "emacsconf-submit@gnu.org, ${email}, ${user-email}"
		:log-note "emacsconf-mail-template-mail-youtube-comments: Asked for permission regarding the rest of the Q&A"
		:body
		"${email-notes}Hi, ${speakers-short}!

We're experimenting with a new harvesting workflow for live and
Q&A videos this year to make things more predictable for speakers
and participants. Sometimes people have so much fun chatting
after the talk that they might forget that the recording for the
session Q&A will be posted for other people to learn from.

I've trimmed your online videos to roughly when the host left the
BigBlueButton room. There was lots of great discussion
afterwards, though, so I'd love to include the rest of it if
that's okay with you. To make it easier for you to review that
part or reuse what you shared in the Q&A session, I've included
an automatically-generated transcript for the whole Q&A
session. I've indicated the section that got trimmed out of the
published recording with \"NOTE Start of section to review\" in
the transcript. You can watch the session at ${bbb-recording-url} .

- Option A: We could post the rest of the Q&A as is, which lets
  people listen to the conversation and learn from it

- Option B: We can keep the published Q&A video to just the part
  that the host was in, and either you or I can go over the
  transcript to pull out interesting notes for the summary or for
  other posts

What do you think?

${signature}
----
${transcript}
")
	 (car group)
	 (list
		:email-notes (emacsconf-surround "ZZZ: " (string-join (seq-uniq (seq-map (lambda (talk) (plist-get talk :email-notes)) (cdr group)))
																													", ") "\n\n" "")
		:speakers-short (plist-get (cadr group) :speakers-short)
		:conf-name emacsconf-name
		:year emacsconf-year
		:bbb-recording-url
		(mapconcat
		 (lambda (talk)
			 (plist-get talk :bbb-rec))
		 (cdr group)
		 " , ")
		:signature user-full-name
		:email (car group)
		:transcript
		(mapconcat
		 (lambda (talk)
			 (concat
				(plist-get talk :title) "\n\n"
				(mapconcat
				 (lambda (sub)
					 (concat (emacsconf-surround "\nNOTE " (elt sub 4) "\n\n" "")
									 (elt sub 3)))
				 (subed-parse-file (or (emacsconf-talk-file talk "--answers--original.vtt")
															 (emacsconf-talk-file talk "--original.vtt"))) "\n")))
		 (cdr group)
		 "----")
		:user-email user-mail-address))
	(dolist (talk (cdr group))
		(mml-attach-file (or (emacsconf-talk-file talk "--answers--original.vtt")
												 (emacsconf-talk-file talk "--original.vtt"))
										 "text/vtt"
										 (concat "Automatic captions for " (plist-get talk :title))
										 "attachment")))

;;; Other mail functions

(defun emacsconf-mail-verify-delivery (subject &optional groups)
	"Verify that the email addresses in GROUPS have all received an email with SUBJECT."
	(interactive (list (read-string "Subject: ")))
	(setq groups (or groups
									 (emacsconf-mail-groups (seq-filter (lambda (o)
																					(and (not (string= (plist-get o :status) "CANCELLED"))
																							 (plist-get o :email)))
																				(emacsconf-get-talk-info)))))
	(let ((missing
				 (seq-keep (lambda (group)
										 (let ((cmd (format "notmuch count to:%s and to:%s and subject:\\\"%s\\\""
																				(shell-quote-argument (car group))
																				(shell-quote-argument emacsconf-mail-bcc-email)
																				subject)))
											 (and (string= "0"
																		 (string-trim
																			(shell-command-to-string
																			 cmd)))
														(car group))))
									 groups)))
		(if missing
				(message "Missing: %s" (string-join missing ", "))
			(message "All good."))))

(defun emacsconf-mail-get-all-email-addresses (talk)
	"Return all the possible e-mail addresses for TALK."
	(split-string
	 (downcase
		(string-join
		 (seq-uniq
			(seq-keep
			 (lambda (field) (plist-get talk field))
			 '(:email :public-email :email-alias)))
		 ","))
	 " *, *"))

(defvar emacsconf-mail-notmuch-tag "emacsconf" "Tag to use when searching the Notmuch database for mail.")

(defun emacsconf-mail-notmuch-last-message-for-talk (talk &optional subject)
	"Return the most recent message from the speakers for TALK.
Limit to SUBJECT if specified."
	(let ((message (json-parse-string
									(shell-command-to-string
									 (format "notmuch search --limit=1 --format=json \"%s%s\""
													 (mapconcat
														(lambda (email) (concat "from:" (shell-quote-argument email)))
														(emacsconf-mail-get-all-email-addresses talk)
														" or ")
													 (emacsconf-surround
														" and "
														(and emacsconf-mail-notmuch-tag (shell-quote-argument emacsconf-mail-notmuch-tag))
														"" "")
													 (emacsconf-surround
														" and subject:"
														(and subject (shell-quote-argument subject)) "" "")))
									:object-type 'alist)))
		(cons `(email . ,(plist-get talk :email))
					(when (> (length message) 0)
						(elt message 0)))))

(defun emacsconf-mail-notmuch-visit-thread-from-summary ()
	"Display the thread from the summary."
	(interactive)
	(let (message-buffer)
		(save-window-excursion
			(setq message-buffer (notmuch-show (tabulated-list-get-id))))
		(display-buffer message-buffer t)))

(defun emacsconf-mail-notmuch-show-latest-messages-from-speakers (groups &optional subject)
	"Verify that the email addresses in GROUPS have e-mailed recently.
When called interactively, pop up a report buffer showing the e-mails
and messages by date, with oldest messages on top.
This minimizes the risk of mail delivery issues and radio silence."
	(interactive (list (emacsconf-mail-groups (seq-filter
															 (lambda (o) (not (string= (plist-get o :status) "CANCELLED")))
															 (emacsconf-get-talk-info)))))
	(let ((results
				 (sort (mapcar
								(lambda (group)
									(emacsconf-mail-notmuch-last-message-for-talk (cadr group) subject))
								groups)
							 (lambda (a b)
								 (< (or (alist-get 'timestamp a) -1)
										(or (alist-get 'timestamp b) -1))))))
		(when (called-interactively-p 'any)
			(with-current-buffer (get-buffer-create "*Mail report*")
				(let ((inhibit-read-only t))
					(erase-buffer))
				(tabulated-list-mode)
				(setq
				 tabulated-list-entries
				 (mapcar
					(lambda (row)
						(list
						 (alist-get 'thread row)
						 (vector
							(alist-get 'email row)
							(or (alist-get 'date_relative row) "")
							(or (alist-get 'subject row) ""))))
					results))
				(setq tabulated-list-format [("Email" 30 t)
																		 ("Date" 10 nil)
																		 ("Subject" 30 t)])
				(local-set-key (kbd "RET") #'emacsconf-mail-notmuch-visit-thread-from-summary)
				(tabulated-list-print)
				(tabulated-list-init-header)
				(pop-to-buffer (current-buffer))))
		results))

(defun emacsconf-mail-talks (email)
	"Return a list of talks matching EMAIL."
	(setq email (downcase (mail-strip-quoted-names email)))
	(seq-filter
	 (lambda (o) (member email (emacsconf-mail-get-all-email-addresses o)))
	 (emacsconf-get-talk-info)))

(defun emacsconf-mail-add-to-logbook (email note)
	"Add to logbook for all matching talks from this speaker."
	(interactive
	 (let* ((email (mail-strip-quoted-names
									(plist-get (plist-get (notmuch-show-get-message-properties) :headers)
														 :From)))
					(talks (emacsconf-mail-talks email)))
		 (list
			email
			(read-string (format "Note for %s: "
													 (mapconcat (lambda (o) (plist-get o :slug))
																			talks", "))))))
	(condition-case e
			(save-window-excursion
				(mapc
				 (lambda (talk)
					 (emacsconf-add-to-talk-logbook talk note))
				 (emacsconf-mail-talks email)))
		(error (message "Error %s" e))))

(defun emacsconf-mail-notmuch-save-attachments-to-cache (talk)
	"Save the attached files to the cache and backstage dir for TALK."
	(interactive (list (emacsconf-complete-talk-info)))
	(with-current-notmuch-show-message
	 (notmuch-foreach-mime-part
		(lambda (part)
			(when (string= (car (mm-handle-disposition part)) "attachment")
				(prin1 part)
				(let* ((filename (or (mail-content-type-get
															(mm-handle-disposition part) 'filename)
														 (mail-content-type-get
															(mm-handle-type part) 'name)))
							 (extra (read-string (concat filename ": ")))
							 (new-filename (concat (plist-get talk :file-prefix)
																		 extra "." (file-name-extension filename))))
					(mm-save-part-to-file
					 part (expand-file-name new-filename emacsconf-cache-dir))
					(mm-save-part-to-file
					 part (expand-file-name new-filename (expand-file-name "cache" emacsconf-res-dir)))
					(mm-save-part-to-file
					 part (expand-file-name new-filename emacsconf-backstage-dir)))))
		(mm-dissect-buffer))))

;;;###autoload
(defun emacsconf-notmuch-submissions ()
	"Search for recent submissions."
	(interactive)
	(notmuch-search (format "to:%s and not subject:\"requires approval\" and not subject:\"moderator request(s) waiting\" and not from:no-reply@netdata.cloud and tag:inbox" emacsconf-submit-email)))

;;;###autoload
(defun emacsconf-notmuch-new-submissions ()
	"Search for recent submissions."
	(interactive)
	(notmuch-search (format "to:%s and not subject:\"requires approval\" and not subject:\"moderator request(s) waiting\" and not from:no-reply@netdata.cloud and not tag:replied and not tag:sent" emacsconf-submit-email)))

(defun emacsconf-notmuch-check-sent (query &optional groups)
	(interactive "MSubject: ")
	(setq groups
				(or groups
						(emacsconf-mail-groups
						 (seq-filter (lambda (o) (plist-get o :email))
												 (emacsconf-publish-prepare-for-display (emacsconf-get-talk-info))))))
	(let* ((files
					(with-temp-buffer
						(notmuch-call-notmuch--helper
						 t
						 (list "search" "--output" "files" (format "\"%s\"" query)))
						(split-string (string-trim (buffer-string)) "\n")))
				 (sent-to
					(cl-loop for f in files
									 collect
									 (with-temp-buffer
										 (insert-file-contents f)
										 (goto-char (point-min))
										 (when (re-search-forward "To: \\(.+\\)" nil t)
											 (match-string 1)))))
				 (missing (seq-difference (mapcar 'car groups)
																	sent-to)))
		(if missing
				(message "Missing: %s" (string-join missing "; "))
			(message "All sent."))))


(provide 'emacsconf-mail)
;;; emacsconf-mail.el ends here
