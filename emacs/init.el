;;; -*- lexical-binding: t -*-

;;; .emacs file
;;; Michael D. Ernst

;; Added by Package.el.  This must come before configurations of
;; installed packages.  Don't delete this line.  If you don't want it,
;; just comment it out by adding a semicolon to the start of the line.
;; (package-initialize)

;; So that the main startup file can be byte-compiled, and so that all my
;; Emacs customizations are in a single directory.
;; (Not "~/emacs/dot-emacs" because that fails when run as another user.)
(load (substitute-in-file-name "$HOME/emacs/dot-emacs"))


;;; Everything below was automatically inserted (and should perhaps be
;;; merged into my Emacs initialization files).

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(jdee-server-dir (expand-file-name "~/.emacs.d/jdee-server"))
 '(package-selected-packages
   '(0blayout adaptive-wrap atomic-chrome cargo claude-code dtrt-indent
              eat editorconfig eglot-booster erc faceup flycheck ggtags
              gnu-elpa-keyring-update groovy-mode idlwave kotlin-mode
              lsp-ui magit peg python recompile-on-save rustic
              string-inflection track-changes treemacs treesit-auto
              vterm which-key whisper window-tool-bar yaml-mode
              yasnippet))
 '(package-vc-selected-packages
   '((atomic-chrome :url "https://github.com/KarimAziev/atomic-chrome")))
 '(safe-local-variable-values
   '((eval add-hook 'local-write-file-hooks
           '(lambda nil (tabify (point-min) (point-max))))
     (auto-fill-function)
     (eval add-hook 'after-save-hook #'(lambda nil (eval-buffer)) nil
           'local)))
 '(tramp-password-prompt-regexp "^.*\\([pP]assword\\|passphrase\\|Response\\).*:\0? *"))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
