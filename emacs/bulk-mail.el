;;; -*- lexical-binding: t -*-

;;; bulk-mail.el --- Support for sending bulk mail


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Bulk mail (e.g., trolling for prospective grad students)
;;;

;; An example of a formatted file is: ~/prof/contacts/contacts-edu

;; Then, put the cursor on an email address and call
;;   M-x compose-mail-address-buffer-and-bury
;; repeatedly.  On each iteration, this gives a
;; prepared mail buffer; you still have to explicitly send the mail with
;; C-c C-c (and can do customization before you do).

;; Or, do (compose-all-mail-address-buffer) to make lots of messages.
;; You can send them all with
;;   (setq mew-make-message-hook nil)
;; and then, in the +draft folder,
;;   (while t (mew-summary-reedit) (mew-draft-send-message) (sit-for 5))

;;; Code:

(defvar compose-mail-function 'compose-mail-and-insert
  "Either symbol `compose-mail-and-insert' or a function with the same interface.")
(defvar my-subject nil
  "Subject line for bulk mail to be sent.
Can contain extra header lines, such as Cc:")
(defvar my-message nil
  "Message for bulk mail to be sent.")
(defvar email-address-group-comma-concatenates t
  "If nil, send individual mail.
That is, each address group will consist of just one address.")
(defvar my-honorific nil
  "Honorific for bulk mail to be sent.  Example: \"Councilmember\".")

(defun compose-mail-address-buffer ()
  "Call this repeatedly in a buffer full of email addresses.
Each time it sends mail to one person.
Customize it first to hard-code the message, etc."
  (interactive)
  (if (null my-subject)
      (error "My-subject must be non-nil"))
  (funcall compose-mail-function
	   (get-email-address-group)
	   my-subject my-message))

(defun compose-mail-address-buffer-and-bury ()
  "Call this repeatedly in a buffer full of email addresses.
Each time it sends mail to one person.
Customize it first to hard-code the message, etc."
  (interactive)
  (compose-mail-address-buffer)
  (bury-buffer))

(defun compose-all-mail-address-buffer ()
  "Call this in a buffer full of email addresses to send mail to everyone.
Customize it first to hard-code the message, etc."
  (interactive)
  (while t
    (compose-mail-address-buffer-and-bury)))

(defun get-email-address-group ()
  "This collects all the email addresses in the next group in the buffer.
Point is left after the group.
A group starts after a space and continues until a line does not
end with a comma.  Each line in the group should be indented;
this makes them continuation lines in the email."
  (let* ((group-start (progn
			(re-search-forward "^[ \t]+")
			(point)))
	 (group-end (progn
		      (re-search-forward (if email-address-group-comma-concatenates
					     "[^,]$"
					   "$"))
		      (skip-chars-backward ",\n")
		      (point))))
    (buffer-substring group-start group-end)))

(defun compose-mail-and-insert (addresses subject message &optional other-headers)
  "A wrapper around compose-mail that also inserts the message."
  (compose-mail addresses subject other-headers)
  (goto-char (point-max))
  (insert message))

(defun mail-firstname (address)
  "Return a string representing the first name of the addressee."
  (cond ((string-prefix-p "Juan Pablo Galeotti" address)
	 "Juan Pablo")
	((string-match "^\"?\\([^ ]+\\) " address)
	 (match-string 1 address))
	(t
	 nil)))

(defun mail-lastname (address)
  "Return a string representing the last name of the addressee."
  (and (string-match " \\([^ ]+\\)\"? <" address)
       (match-string 1 address)))

(defun mail-names (fn addresses)
  "Return a string representing the first or last names of the addressees,
depending on the function argument."
  (let* ((names (split-string addresses ">,[ \t\n]+"))
	 (firstnames (mapcar fn names)))
    (cond ((= (length firstnames) 1)
	   (car firstnames))
	  ((= (length firstnames) 2)
	   (concat (car firstnames) " and " (cadr firstnames)))
	  (t
	   (setf (car (last firstnames)) (concat "and " (car (last firstnames))))
	   (mapconcat 'identity firstnames ", ")))))

(defun mail-firstnames (addresses)
  "Return a string representing the first names of the addressees."
  (mail-names #'mail-firstname addresses))
;; (mail-firstnames "Alice Smith <alice@example.org>,\n Bob Jones <bob@example.org>,\n Carol Lee <carol@example.org>")

(defun mail-lastnames (addresses)
  "Return a string representing the last names of the addressees."
  (mail-names #'mail-lastname addresses))
;; (mail-lastnames "Alice Smith <alice@example.org>,\n Bob Jones <bob@example.org>,\n Carol Lee <carol@example.org>")

;; this could be advice around compose-mail-and-insert
(defun compose-mail-and-insert-with-firstname (addresses subject message &optional other-headers)
  "A wrapper around compose-mail that also inserts the message and a first name."
  (let* ((firstname (mail-firstnames addresses)))
    (compose-mail addresses subject other-headers)
    (goto-char (point-max))
    (insert message)
    (search-backward mail-header-separator)
    (forward-line 1)
    (if firstname
	(save-excursion
	  ;; (insert firstname "-\n\n")
	  (insert "Dear " firstname ",\n\n")
	  ))))

(defun compose-mail-and-insert-with-lastname (addresses subject message &optional other-headers)
  "A wrapper around compose-mail that also inserts the message and a first name."
  (let* ((lastname (mail-lastnames addresses)))
    (compose-mail addresses subject other-headers)
    (goto-char (point-max))
    (insert message)
    (search-backward mail-header-separator)
    (forward-line 1)
    (if lastname
	(save-excursion
	  ;; (insert lastname "-\n\n")
	  (insert "Dear " my-honorific " " lastname ",\n\n")
	  ))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Refereeing requests
;;;

(defun ecoop-request-external-review (number)
  (interactive "sPaper number: ")
  (compose-mail nil (concat "ECOOP review request (paper " number ")"))
  (mail-position-on-field "Subject")
  (goto-char (point-max))
  (insert "
Could you help me out with an external review of this ECOOP submission?

  *****

I would like to have the reviews done by January 23.

                     Thanks,

                    -Mike

")
  (ecoop-attach-paper-and-form number))

(defun ecoop-attach-paper-and-form (number)
  (interactive "sPaper number: ")
  (let* ((ecoop-dir "/afs/csail.mit.edu/u/m/mernst/prof/referee/ecoop-2006/")
	 (pdf-file (concat ecoop-dir "papers/ecoop2006-" number ".pdf"))
	 (review-file (concat ecoop-dir "reviews/reviewform" number ".txt")))
    (if (not (file-exists-p pdf-file))
	(error "No file %s" pdf-file))
    (if (not (file-exists-p review-file))
	(error "No file %s" review-file))
    (vm-mime-attach-file
     pdf-file
     "application/pdf" nil (concat "ECOOP paper " number) nil)
    (vm-mime-attach-file
     review-file
     "application/octet-stream" nil (concat "ECOOP review form " number) nil)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Messages and recipients
;;;

(defvar bulk-mail-data-file "~/private/mdedots/bulk-mail-data.el"
  "File of bulk-mail messages and of lists of their recipients.
Each message is a `progn' form, inside `(if nil ...)', that sets
`compose-mail-function', `my-subject', `my-message', and related variables.
To send a message, evaluate its `progn' form, put point in a list of
recipients, and call `compose-mail-address-buffer-and-bury' repeatedly.
Loading the file also sets `bulk-mail-councilmembers'.
The file is not in the public mdedots repository, because it names
recipients.  This file loads it if it exists.")

(load bulk-mail-data-file t t t)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; End
;;;


(provide 'bulk-mail)

;;; bulk-mail.el ends here
