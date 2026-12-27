;;; early-init.el --- settings needed before packages and the first frame  -*- lexical-binding: t -*-

;;; Commentary:

;; Emacs loads this before package activation and before it draws the
;; first GUI frame, so startup-speed settings go here.

;;; Code:

;; Skip garbage collection during init, then settle on 20 MB.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 20 1024 1024))))

;; Packages live under XDG_DATA_HOME (see base-xdg.el). Set the paths
;; here because startup activates packages before init.el runs.
;; package-quickstart reads one precomputed autoloads file instead of
;; each package's own; package.el refreshes it on install and delete.
;; After upgrading packages some other way: M-x package-quickstart-refresh.
(let ((data-dir (expand-file-name "emacs/"
                                  (or (getenv "XDG_DATA_HOME")
                                      (expand-file-name "~/.local/share")))))
  (setq package-user-dir (expand-file-name "elpa" data-dir)
        package-quickstart t
        package-quickstart-file (expand-file-name "package-quickstart.el"
                                                  data-dir)))

;; Create the first frame without the bars that base-ui.el and
;; base-window.el turn off, so it isn't drawn and then resized.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq frame-inhibit-implied-resize t)

;;; early-init.el ends here
