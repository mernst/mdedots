;;; -*- lexical-binding: t -*-

;; This file contains functions that send mail to people asking them to
;; update URLs on webpages that they maintain.

;; Can also do a google query:  link:www.google.com

(require 'util-mde)			; for replace-regexp-noninteractive
(eval-when-compile
  (require 'sendmail)
  (require 'cl-lib)				; for cl-second
  )

;; To process Alta Vista results from a
;;   link:"http://foo.bar.baz/quux"
;; query:

(defun simplify-altavista-results ()
  (interactive)
  (goto-char (point-min))
  (delete-non-matching-lines "<dl><dt><b>")
  (goto-char (point-min))
  (replace-string-noninteractive "</font><font face=helvetica size=-1>" "")
  (goto-char (point-min))
  (replace-regexp-noninteractive "^.*<a href=\"\\(.*\\)\"><b>.*$" "\\1" nil)
  (sort-lines nil (point-min) (point-max)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Descriptors
;;;

;; A Descriptor:
;;   from-address
;;   long-description
;;   short-description
;;   old-url
;;   new-url

;;;
;;; My homepage
;;;

(defvar mde-csail-people-descriptor-1
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "people.csail.mit.edu/people/mernst/"
    "people.csail.mit.edu/mernst/"))

(defvar mde-csail-people-descriptor-2
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "people.csail.mit.edu/~mernst/"
    "people.csail.mit.edu/mernst/"))

(defvar mde-csail-tilde-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "csail.mit.edu/~mernst/"
    "people.csail.mit.edu/mernst/"))

(defvar mde-www-pag-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "www.pag.csail.mit.edu/~mernst/"
    "people.csail.mit.edu/mernst/"))

(defvar mde-pag-lcs-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "pag.lcs.mit.edu/~mernst/"
    "people.csail.mit.edu/mernst/"))


(defvar mde-msr-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "http://www.research.microsoft.com/research/analysts/mernst/"
    "http://sdg.lcs.mit.edu/~mernst/"))

(defvar mde-rice-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "http://www.cs.rice.edu/~mernst/"
    "http://sdg.lcs.mit.edu/~mernst/"))

(defvar mde-theory-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "http://theory.lcs.mit.edu/~mernst/"
    "http://sdg.lcs.mit.edu/~mernst/"))

(defvar mde-washington-descriptor
  '("Michael Ernst <mernst@csail.mit.edu>"
    "my home page"
    "my home page"
    "http://homes.cs.washington.edu/~mernst/"
    "http://sdg.lcs.mit.edu/~mernst/"))

;;;
;;; Other descriptors (not my homepage)
;;;

(defvar fair-theory-descriptor
  '("Michael Ernst <mernst@theory.lcs.mit.edu>"
    "FAIR -- Fairness and Accuracy in Reporting"
    "FAIR"
    "http://theory.lcs.mit.edu/~mernst/fair/"
    "http://www.fair.org/"))

(defvar fair-subdir-descriptor
  '("Michael Ernst <mernst@theory.lcs.mit.edu>"
    "FAIR -- Fairness and Accuracy in Reporting"
    "FAIR"
    "http://www.fair.org/fair/"
    "http://www.fair.org/"))


(defvar cf-web-ai-descriptor
  '("Michael Ernst <mernst@cf-web.org>"
    "CF-WEB -- Online Information About Cystic Fibrosis"
    "CF-WEB"
    "http://www.ai.mit.edu/people/mernst/cf/"
    "http://www.cf-web.org/"))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defun compose-url-mail (email urls descriptor)
  (let ((from-address (cl-first descriptor))
	(long-description (cl-second descriptor))
	(short-description (cl-third descriptor))
	(old-url (cl-fourth descriptor))
	(new-url (cl-fifth descriptor)))
    (compose-mail)
    (insert email)
    (insert "\nFrom: " from-address)
    (let ((multiple-urls (string-match "\n" urls nil 'inhibit-modify)))
      (forward-line 1)
      (end-of-line)
      (if multiple-urls
	  (insert "Outdated URLs")
	(insert "Outdated URL at " urls))
      (forward-line 1)
      (if (looking-at "^BCC:" 'inhibit-modify)
	  (delete-region (point) (progn (forward-line 1) (point))))
      (goto-char (point-max))
      (insert "Dear webmaster,

" (if multiple-urls "Your WWW pages" "Your WWW page") "

  " urls "

" (if multiple-urls "contain links" "contains a link") " to " long-description ".
Thank you for this link.  However, you link to an old URL;
" short-description " has moved.  Please update your files:

  OLD: " old-url "
  NEW: " new-url "

				 Thanks,

				-" from-address))))

;; Testing
;; (compose-url-mail
;;  "mernst@theory.lcs.mit.edu"
;;     "http://www.montana.com/people/butte/fredw/
;;   http://www.montana.com/people/home1/butte/fredw/www/
;;   http://www.montana.com/people/home1/butte/fredw/www/index.htm")
;; (apply 'compose-url-mail (list "mernst@cf-web.org" "http://some.random.url/directory/file.html" mde-msr-descriptor))
;; (apply 'compose-url-mail (list "mernst@cf-web.org" "http://some.random.url/directory/file.html\nhttp://another.random.url/" cf-web-ai-descriptor))

(defun send-url-mail (email-and-url-list descriptor)
  (while email-and-url-list
    (let ((this-email-and-url (car email-and-url-list)))
      (setq email-and-url-list (cdr email-and-url-list))
      (compose-url-mail (cl-first this-email-and-url)
			(cl-second this-email-and-url)
			descriptor)
      (sit-for 2)
      (let ((mail-send-hook nil))
	(mail-send)))))

;; Generic form
;; (send-url-mail email-and-url descriptor)

;; Specific form
;; (send-url-mail email-and-url-cf-web-ai cf-web-ai-descriptor)
;; (send-url-mail email-and-url-fair-theory fair-theory-descriptor)
;; (send-url-mail email-and-url-mde-rice mde-rice-descriptor)
;; (send-url-mail email-and-url-msr mde-msr-descriptor)
;; (send-url-mail email-and-url-mde-theory mde-theory-descriptor)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar outdated-url-data-file "~/private/mdedots/outdated-url-data.el"
  "File that sets the `email-and-url-*' lists, such as `email-and-url-msr'.
Each list is an argument to `send-url-mail'.  Its elements are lists
\(EMAIL URLS), such as
  (\"webmaster@example.org\" \"http://www.example.org/links.html\"),
where URLS is one URL or several URLs separated by newlines.
The file is not in the public mdedots repository, because the lists
name webmasters.  If the file does not exist, the lists are undefined.")

(load outdated-url-data-file t t t)
