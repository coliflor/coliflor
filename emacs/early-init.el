;;; early-init.el --- Startup settings that must run before the first frame -*- lexical-binding: t -*-

;; Don't let package.el activate packages behind our back; init.el
;; initializes them explicitly.
(setq package-enable-at-startup nil)

;; Do not resize the frame
(setq frame-inhibit-implied-resize t)

;; Prevent the glimpse of un-styled Emacs by disabling these UI elements early.
(unless (equal system-type 'android)
  (push '(menu-bar-lines . 0) default-frame-alist)
  (push '(tool-bar-lines . 0) default-frame-alist)
  (push '(vertical-scroll-bars) default-frame-alist))

;; Don't use the file dialog
(setq use-file-dialog nil)

;; Disable bar and fringes for early launch; init.el re-enables them.
(setq mode-line-format-original mode-line-format)
(setq mode-line-format nil)
(set-fringe-mode 0)

;;; Garbage collection
;; Emacs triggers GC at ~0.8MB by default, which makes startup slow.
;; Raise the threshold during init and restore it once idle.
(setq gc-cons-threshold-original gc-cons-threshold)
(setq gc-cons-threshold (* 1024 1024 100))

;; Skip file-name handlers during init for faster loads.
(setq file-name-handler-alist-original file-name-handler-alist)
(setq file-name-handler-alist nil)

(run-with-idle-timer
 5 nil
 (lambda ()
   (setq gc-cons-threshold gc-cons-threshold-original)
   (setq file-name-handler-alist file-name-handler-alist-original)
   (setq gc-cons-threshold (* 1024 1024 20))
   (makunbound 'file-name-handler-alist-original)
   (message "gc-cons-threshold and file-name-handler-alist restored")))
