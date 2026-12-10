;;; -*- lexical-binding: t -*-

;; This file sets rmail-output-file-alist and sendmail-from-address-alist.
;; Those affect where RMAIL saves messages and what fields it sets in outgoing mail.

(eval-when-compile
  (if (locate-library "vm")
      (require 'vm)
    (message "VM not found while loading rmail-addresses-mde"))
  )

(setq vm-auto-folder-case-fold-search t)

(defvar addr-info-list-1 nil
  "Rules that file mail, and choose my From: address, by correspondent.
Each rule is a list (EMAIL-REGEXP OUTPUT-FILE MY-FROM-ADDRESS), such as
  (\"alice@example\\\\.org\" \"~/corr/alice.mail\" mernst-alum-address).
MY-FROM-ADDRESS is optional.  If MY-FROM-ADDRESS is a symbol, it is
evaluated (to a string).  Earlier rules take precedence.
File `rmail-addresses-mde-data-file' sets this variable.")

(defvar subj-info-list nil
  "Rules that file mail by its Subject: field.
Each rule is a cons (SUBJECT-REGEXP . OUTPUT-FILE), such as
  (\"\\\\bCSE 403\\\\b\" . \"~/class/403/mail.mail\").
These rules take precedence over the rules of `addr-info-list-1'.
File `rmail-addresses-mde-data-file' sets this variable.")

(defvar addr-info-list-2 nil
  "Rules like those of `addr-info-list-1', with a different precedence.
These rules take precedence over the rules of `subj-info-list' and
`addr-info-list-1'.  Later rules in this list take precedence over
earlier ones.
File `rmail-addresses-mde-data-file' sets this variable.")

(defvar rmail-addresses-mde-data-file "~/private/mdedots/rmail-addresses-mde-data.el"
  "File that sets `addr-info-list-1', `subj-info-list', and `addr-info-list-2'.
The file is not in the public mdedots repository, because the rules name
correspondents.  If the file does not exist, the three lists are empty.
The file should set the lists with `setq', not `defvar', so that saving
the file replaces the rules; see `rmail-addresses-mde-reload-data'.")

(load rmail-addresses-mde-data-file t t t)


;; (In Emacs 21, this should perhaps use variable
;; `rmail-automatic-folder-directives' instead.)

;; rmail-output-file-alist is used by `rmail-output-read-rmail-file-name',
;;   which I redefine below.
;; sendmail-from-address-alist is used by `check-from-address'.

(defvar mernst-csail-address "Michael Ernst <mernst@csail.mit.edu>")
(defvar mernst-alum-address "Michael Ernst <mernst@alum.mit.edu>")
(defvar mernst-uwashington-address "Michael Ernst <mernst@u.washington.edu>")
(defvar mernst-cse-address "Michael Ernst <mernst@cs.washington.edu>")
(defvar mernst-mpi-address "Michael Ernst <mernst@mpi-sws.mpg.de>")
(defvar sn-oversight-address "Michael Ernst <sn-oversight@geyer.lcs.mit.edu>")

(defvar correspondent-field-regexp
  "^\\(CC\\|From\\|\\(Apparently-\\)?To\\|\\(X-\\)?Sender\\|Reply-To\\):")

;; Side-effects sendmail-from-address-alist and rmail-output-file-alist
;; (which are dynamically bound).
(defun addr-info-to-rmail (addr-info)
  (let ((addr (cl-first addr-info))
	(output-file (cl-second addr-info)))
    (if output-file
	(push
	 (cons
	  ;; I'm not sure whether this is an efficient
	  ;; regexp; perhaps it's good enough.
	  ;; (concat "^\\(CC\\|From\\|To\\):.*\\(\n.*\\)*" (car addr-file-pair))
	  ;; It was not efficient enough!
	  (concat correspondent-field-regexp ".*\\(\n[ \t].*\\)?\\b" addr)
	  output-file)
	 rmail-output-file-alist))))

;; This is rather inefficient, because vm-auto-folder-alist requires each
;; HEADER-NAME-REGEXP to match exactly one header.  Perhaps make it better
;; later.
;; Example:
;; (setq vm-auto-folder-alist
;;       '(("Sender:" ("owner-j-body@example.org" . "~/mail/J-BODIES"))
;;         ("From:" ("katana@example.com" . "~/mail/ZOCALO"))
;;         ("Sender:" ("owner-honda-perf@example.edu" . "~/mail/HONDA"))))


(defun addr-info-to-vm (addr-info)
  (let ((addr (cl-first addr-info))
	(output-file (cl-second addr-info)))
    (if output-file
	(let ((addr-file-pair (cons addr output-file)))
	  (progn
	    (push (list "Cc:" addr-file-pair) vm-auto-folder-alist)
	    (push (list "From:" addr-file-pair) vm-auto-folder-alist)
	    (push (list "To:" addr-file-pair) vm-auto-folder-alist)
	    (push (list "Apparently-To:" addr-file-pair) vm-auto-folder-alist)
	    ;; Previously commented out for efficiency
	    (push (list "\\(X-\\)?Sender:" addr-file-pair) vm-auto-folder-alist)
	    (push (list "Reply-To::" addr-file-pair) vm-auto-folder-alist)
	    )))))

(defun addr-info-to-sendmail (addr-info)
  (let ((addr (cl-first addr-info))
	(from-addr (cl-third addr-info)))
    (if from-addr
	(push
	 (cons
	  (concat "^\\(CC\\|To\\):.*\\(\n[ \t].*\\)?\\b" addr)
	  ;; (if (symbolp from-addr) (eval from-addr) from-addr)
	  from-addr)
	 sendmail-from-address-alist))))

(defun subj-info-to-rmail (subj-file-pair)
  (let ((subj (car subj-file-pair))
	(output-file (cdr subj-file-pair)))
      (push
       (cons
	(concat "^\\(Subject\\):.*\\(\n[ \t].*\\)?" subj)
	output-file)
       rmail-output-file-alist)))

(defun all-subj-info-to-vm (subj-file-pair-list)
  (push
   (cons "Subject:" subj-file-pair-list)
   vm-auto-folder-alist))


(defun setup-addresses ()
  ;; RMAIL
  (progn
    (setq rmail-output-file-alist '())
    (mapc (function addr-info-to-rmail)
	  addr-info-list-1)
    (setq rmail-output-file-alist (nreverse rmail-output-file-alist))
    (mapc (function subj-info-to-rmail)
	  subj-info-list)
    (mapc (function addr-info-to-rmail)
	  addr-info-list-2))

  ;; VM
  (progn
    (setq vm-auto-folder-alist '())
    (mapc (function addr-info-to-vm)
	  addr-info-list-1)
    (setq vm-auto-folder-alist (nreverse vm-auto-folder-alist))
    (all-subj-info-to-vm subj-info-list)
    (mapc (function addr-info-to-vm)
	  addr-info-list-2))

  ;; Sendmail
  (progn
    (setq sendmail-from-address-alist '())
    (mapc (function addr-info-to-sendmail)
	  addr-info-list-1)
    (setq sendmail-from-address-alist (nreverse sendmail-from-address-alist))
    (mapc (function addr-info-to-sendmail)
	  addr-info-list-2))
  )
(setup-addresses)

(defun rmail-addresses-mde-reload-data ()
  "Reload the rules and apply them, if the current buffer visits the data file.
The data file is `rmail-addresses-mde-data-file'.  This function is on
`after-save-hook', so saving an edit to the rules applies it."
  (when (and buffer-file-name
             (file-equal-p buffer-file-name rmail-addresses-mde-data-file))
    (load rmail-addresses-mde-data-file nil t t)
    (setup-addresses)))
(add-hook 'after-save-hook #'rmail-addresses-mde-reload-data)


(provide 'rmail-addresses-mde)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Read RMAIL output file name
;;;


;; Differs from the original in rmailout.el in that it bounds the search,
;; which may be time-consuming.

(with-eval-after-load "rmailout"
  (defun rmail-output-read-file-name ()
    "Read the file name to use for `rmail-output'.
Set `rmail-default-file' to this name as well as returning it."
    ;; (message "Here I am.")
    (let ((default-file
	   (let ((buf-size (save-excursion
			     (if (eq major-mode 'rmail-summary-mode)
				 (set-buffer rmail-buffer))
			     (- (point-max) (point-min))))
		 answer tail)
	     (setq tail rmail-output-file-alist)
             ;; Suggest a file based on a pattern match.
	     (while (and tail (not answer))
	       (save-excursion
		 (if (> buf-size 20000)
		     (setq answer (find-in-buffer-eval tail))
		   (progn
		     (goto-char (point-min))
		     (if (re-search-forward (car (car tail)) nil t)
			 (setq answer (eval (cdr (car tail))))))))
	       (setq tail (cdr tail)))
             ;; If no suggestion, use same file as last time.
	     (or answer rmail-default-file))))
      (let ((read-file
	     (expand-file-name
	      (read-file-name
	       (concat "Output message to Unix mail file: (default "
		       (file-name-nondirectory default-file)
		       ") ")
	       (file-name-directory default-file)
	       (abbreviate-file-name default-file))
	      (file-name-directory default-file))))
	(setq rmail-default-file
	      (if (file-directory-p read-file)
		  (expand-file-name (file-name-nondirectory default-file)
				    read-file)
		(expand-file-name
		 (or read-file (file-name-nondirectory default-file))
		 (file-name-directory default-file)))))))

  (defun rmail-output-read-rmail-file-name ()
    "Read the file name to use for `rmail-output-to-rmail-file'.
Set `rmail-default-rmail-file' to this name as well as returning it."
    (let ((default-file
	   (let ((buf-size (save-excursion
			     (if (eq major-mode 'rmail-summary-mode)
				 (set-buffer rmail-buffer))
			     (- (point-max) (point-min))))
		 answer tail)
	     (setq tail rmail-output-file-alist)
             ;; Suggest a file based on a pattern match.
	     (while (and tail (not answer))
	       (save-excursion
		 (if (eq major-mode 'rmail-summary-mode)
		     (set-buffer rmail-buffer))
		 (if (> buf-size 20000)
		     (setq answer (find-in-buffer-eval tail))
		   (progn
		     (goto-char (point-min))
		     (if (re-search-forward (car (car tail)) nil t)
			 (setq answer (eval (cdr (car tail)))))))
		 (setq tail (cdr tail))))
             ;; If no suggestions, use same file as last time.
	     (expand-file-name (or answer rmail-default-rmail-file)))))
      (let ((read-file
	     (expand-file-name
	      (read-file-name
	       (concat "Output message to Rmail file: (default "
		       (file-name-nondirectory default-file)
		       ") ")
	       (file-name-directory default-file)
	       (abbreviate-file-name default-file))
	      (file-name-directory default-file))))
	;; If the user enters just a directory,
	;; use the name within that directory chosen by the default.
	(setq rmail-default-rmail-file
	      (if (file-directory-p read-file)
		  (expand-file-name (file-name-nondirectory default-file)
				    read-file)
		read-file))))))


;; Takes argument "tail" to make it as much like the original functions as
;; possible.
(defun find-in-buffer-eval (tail)
  (goto-char (point-min))
  (if (re-search-forward (car (car tail)) (+ (point) 10000) t)
      (eval (cdr (car tail)))
    (progn
      (goto-char (point-max))
      (if (re-search-backward (car (car tail)) (- (point) 10000) t)
	  (eval (cdr (car tail)))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; End of file
;;;

;;; Local Variables:
;;; eval: (add-hook 'after-save-hook #'(lambda () (eval-buffer)) nil 'local)
;;; end:

;;; rmail-addresses-mde.el ends here
