;;; Sets custom user directory
(setq user-emacs-directory "~/.config/emacs")
(add-to-list 'load-path "~/.config/emacs/lisp/")

;;; Extra plugins and config files are stored here
(unless (file-directory-p "~/.config/emacs/plugins/")
  (make-directory "~/.config/emacs/plugins/"))
(add-to-list 'load-path (expand-file-name "~/.config/emacs/plugins"))

;; Removes *scratch* after another buffer has its major mode set, but
;; never while *scratch* itself is being initialized (e.g. by close-all-buffers).
(defun remove-scratch-buffer ()
  (let ((scratch (get-buffer "*scratch*")))
    (when (and scratch
               (not (eq (current-buffer) scratch))
               (buffer-live-p scratch))
      (kill-buffer scratch))))
(add-hook 'after-change-major-mode-hook 'remove-scratch-buffer)

;; Removes *Completions* from buffer after you've opened a file.
(add-hook 'minibuffer-exit-hook
          (lambda ()
            (let ((buffer "*Completions*"))
              (and (get-buffer buffer)
                   (kill-buffer buffer)))))

;; ── macOS modifier keys ─────────────────────────────────────────────
;; NOTE: vanilla Cocoa Emacs reads the `ns-*-modifier` variables, while
;; the emacs-mac / emacs-plus (mac port) build reads `mac-*-modifier`
;; instead. Both are set here so this works regardless of which build
;; you're running; whichever set doesn't apply to your build is simply
;; ignored (unbound variables are fine to `setq` in Emacs Lisp).
;; Right Option = Meta  (all M- keybindings live here)
(setq ns-right-option-modifier 'meta)
(setq mac-right-option-modifier 'meta)
;; Left Option = none (left free for typing special/accented characters)
(setq ns-left-option-modifier 'none)
(setq mac-left-option-modifier 'none)
;; Left Command = none (left free for normal macOS shortcuts)
;; Right Command = Super (`s-`), home of the undo/cut/copy/paste binds below.
;; On Linux both Super keys report as `s-`; there is no left/right split.
(setq ns-command-modifier 'none)
(setq mac-command-modifier 'none)
(setq ns-right-command-modifier 'super)
(setq mac-right-command-modifier 'super)

;;; Set packages to install
;; Package configs
(require 'package)
(setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("melpa" . "https://melpa.org/packages/")))
(package-initialize)

;; update packages list if we are on a new install
(unless package-archive-contents
	(package-refresh-contents))

(setq use-package-always-ensure t)
(setq use-package-verbose nil)

;;; Update pacakges
(use-package auto-package-update
	:defer 0.8
	:config
	(setq auto-package-update-delete-old-versions t)
	(setq auto-package-update-interval 4)
	(setq auto-package-update-hide-results t)
	(auto-package-update-maybe)
	(add-hook 'auto-package-update-before-hook
						(lambda () (message "I will update packages now"))))

;;; Start emacs server if not already running
(use-package server
	:config
	(server-start))

;;; Esup: Emacs StartUp Profiler
;;       - Profile the load time of the Emacs init file
(use-package esup
	:disabled t
	:init
	(setq esup-child-max-depth 0)
	;; Use a hook so the message doesn't get clobbered by other messages.
	(add-hook
	 'emacs-startup-hook
	 (lambda ()
		 (message "Emacs ready in %s with %d garbage collections."
							(format "%.2f seconds"
											(float-time
											 (time-subtract after-init-time before-init-time)))
							gcs-done))))

;;; NeoTree
;; M-x all-the-icons-install-fonts and fc-cache -f -v
(use-package all-the-icons)
(use-package neotree
	:init
	(setq-default neo-show-hidden-files t)
	:config
	(setq all-the-icons-scale-factor 0.7))

;;; General Tweaks
(use-package emacs
	:config
	(setq initial-scratch-message "")    ;; Makes *scratch* empty.
	(setq inhibit-splash-screen t)       ;; I don't care to see the splash screen
	(setq inhibit-startup-buffer-menu t) ;; Don't show *Buffer list*
	(setq use-dialog-box nil)            ;; To disable dialog windows
	(tool-bar-mode -1)                   ;; Disabling the tool bar
	(menu-bar-mode -1)                   ;; Disabling the menu bar
	(setq create-lockfiles nil)          ;; Prevent from writing temporary .# files
	)

;;; exec-path-from-shell
(use-package exec-path-from-shell
  :if (memq window-system '(mac ns))
  :config
  (exec-path-from-shell-initialize))

(use-package scroll-bar
	:ensure nil
	:config
	(scroll-bar-mode 1))

;; Rename Current Buffer File
;; https://stackoverflow.com/questions/384284/how-do-i-rename-an-open-file-in-emacs
(defun rename-current-buffer-file ()
	"Renames current buffer and file it is visiting."
	(interactive)
	(let ((name (buffer-name))
				(filename (buffer-file-name)))
		(if (not (and filename (file-exists-p filename)))
				(error "Buffer '%s' is not visiting a file!" name)
			(let ((new-name (read-file-name "New name: " filename)))
				(if (get-buffer new-name)
						(error "A buffer named '%s' already exists!" new-name)
					(rename-file filename new-name 1)
					(rename-buffer new-name)
					(set-visited-file-name new-name)
					(set-buffer-modified-p nil)
					(message "File '%s' successfully renamed to '%s'"
									 name (file-name-nondirectory new-name)))))))

;; Remove trailing white space upon saving
;; Note: because of a bug in EIN we only delete trailing whitespace
;; when not in EIN mode.
(add-hook 'before-save-hook
					(lambda ()
						(when (not (derived-mode-p 'ein:notebook-multilang-mode))
							(delete-trailing-whitespace))))

;; Auto-wrap at 100 characters
;; (setq-default auto-fill-function 'do-auto-fill)
;; (setq-default fill-column 100)
;; (turn-on-auto-fill)

;; Disable auto-fill-mode in programming mode
(add-hook 'prog-mode-hook (lambda () (auto-fill-mode -1)))

;; Don't ring the bell
(setq ring-bell-function 'ignore)

;; Non-nil means draw block cursor as wide as the glyph under it.
;; For example, if a block cursor is over a tab, it will be drawn as
;; wide as that tab on the display.
(setq x-stretch-cursor t)

;; Check (on save) whether the file edited contains a shebang, if yes,
;; make it executable from
;; http://mbork.pl/2015-01-10_A_few_random_Emacs_tips
(add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p)

(setq-default tab-width 2)

;; Remember point position per file and auto-reload changed files on disk.
(save-place-mode 1)
(global-auto-revert-mode 1)

(setq mode-line-format mode-line-format-original)

;; reformat buffer
(defun indent-buffer ()
	(interactive) (save-excursion
									(indent-region (point-min) (point-max) nil)))

;; Show only one active window when opening multiple files at the same time.
(add-hook 'window-setup-hook 'delete-other-windows)

;; show white spaces at the end of the line
(setq-default show-trailing-whitespace t)

;; Visualize spaces, tabs and newline
;; (add-hook 'prog-mode-hook 'whitespace-mode)

(add-hook 'prog-mode-hook 'display-line-numbers-mode)

;; Globally Change the Default Font
(defvar my-font-size 180)

(set-face-attribute ;; Make mode bar small
 'mode-line nil  :height my-font-size)

(set-face-attribute ;; Set the header bar font
 'header-line nil  :height my-font-size)

(setq default-frame-alist ;; Set default window size and position
			(append '((top . 0) (left . 0) ;; position
								(width . 110) (height . 80))  ;;size
							default-frame-alist))

(set-face-attribute ;; Set the font to size 9 (90/10).
 'default nil :height my-font-size)

(xterm-mouse-mode 1) ;; Enable mouse support in terminal

(setq-default indicate-empty-lines t)

;; Do not use gpg agent when runing in terminal
;;(defadvice epg--start (around advice-epg-disable-agent activate)
;;	(let ((agent (getenv "GPG_AGENT_INFO")))
;;		(setenv "GPG_AGENT_INFO" nil)
;;		ad-do-it
;;		(setenv "GPG_AGENT_INFO" agent)))

;; disable caching
(setq epa-file-cache-passphrase-for-symmetric-encryption nil)
(setq epg-pinentry-mode 'loopback)

(use-package paren
	:defer 0.8
	:config
	;; turn on highlight matching brackets when cursor is on one
	(show-paren-mode t)

	(setq show-paren-delay 0))

(use-package delsel
	:defer 0.8
	:config
	;; Overwrite region selected
	(delete-selection-mode t))

(use-package simple
 	:ensure nil
 	:defer 0.8
 	:config

 	;; Wrap Lines at Word Boundary
 	(global-visual-line-mode 1)

 	;; disable modeline number-mode/column-mode/time
 	(setq line-number-mode nil)
 	(setq column-number-mode nil))

(use-package files
	:ensure nil
	:defer 0.8
	:config
	;; Prevent emacs from creating a bckup file filename~
	(setq make-backup-files nil)

	;; Disable the horrid auto-save
	(setq auto-save-default nil)

	(setq backup-directory-alist `(("." . "~/.saves"))))

(use-package find-file
	:defer 0.8
	:config
	;; Settings for searching
	(setq-default case-fold-search t ;case insensitive searches by default
								search-highlight t)) ;hilit matches when searching

(use-package hl-line
	:defer 0.8
	:config
	;; Highlight the line we are currently on
	(global-hl-line-mode 0))

(use-package vc-hooks
	:ensure nil
	:defer 0.8
	:config
	;; Dont ask to follow symlink in git
	(setq vc-follow-symlinks t))

(use-package fringe
	:ensure nil
	:config
	(set-fringe-mode 10))

;; close all buffers
(defun close-all-buffers ()
  "Kill all buffers, leaving a fresh scratch buffer with the tab line."
  (interactive)
  ;; Create/keep the fallback buffer before killing so the tab line never
  ;; ends up on a hidden internal buffer (where tab-line-mode is suppressed).
  (let ((scratch (get-buffer-create "*scratch*")))
    (dolist (buf (buffer-list))
      (when (and (buffer-live-p buf)
                 (not (eq buf scratch))
                 (not (string-prefix-p " " (buffer-name buf))))
        (ignore-errors (kill-buffer buf))))
    (switch-to-buffer scratch)
    (with-current-buffer scratch
      (unless (derived-mode-p 'lisp-interaction-mode)
        (lisp-interaction-mode))
      (tab-line-mode 1))
    (force-mode-line-update t)))

(use-package time
	:config
	;; disable modeline time
	(setq display-time-mode nil))

;; Header Line (modeline)
;; (defun header-line-render (left right)
;; 	(let* ((available-width (- (window-total-width) (length left) )))
;; 		(format (format "%%s%%%ds" available-width) left right)))

;; (setq-default header-line-format
;; 							'((:eval
;; 								 (header-line-render
;; 									(format-mode-line
;; 									 (list
;; 										(propertize " " 'display '(raise -0.25))
;; 										(propertize " " 'display '(raise -0.30))))
;; 									(format-mode-line
;; 									 (list " %l:%c "))))))

;; disabled
;;(setq header-line-format nil)

;;; Tab line (built-in replacement for centaur-tabs)
(use-package tab-line
	:ensure nil
	:config
	;; Closing a tab kills its buffer (default is bury-buffer).
	(setq tab-line-close-tab-function 'kill-buffer)
	;; Show buffer tabs in every window.
	(global-tab-line-mode 1))

;;; HideShow is a minor mode similar to OutlineMode
(use-package hideshow
	:defer 0.8
	:init
	(add-hook 'prog-mode-hook 'hs-minor-mode))

;;; Async - library for async/thread processing
(use-package async)

;;; S is used by origami, etc and sometimes during Emacs
;; upgrades disappears so we try to install it on its own.
(use-package s :disabled t)

;;; F Modern API for working with files and directories
(use-package f :disabled)

;;; Diminish - Hide the minor modes in the mode line for more room
(use-package diminish
	:defer 0.8
	:init
	(eval-when-compile
		;; Silence missing function warnings
		;;(declare-function diminish "diminish.el")
		)
	:config
	(diminish 'abbrev-mode)
	(diminish 'eldoc-mode)
	(diminish 'auto-revert-mode))

;;; Dash A modern list api for Emacs. No 'cl required.
(use-package dash :disabled t)

;;; Colorize color names in buffersColorize color names in buffers
(use-package rainbow-mode
	:defer 0.8)

;;; Rainbow Delimiters -  have delimiters be colored by their depth
(use-package rainbow-delimiters
	:defer 0.8
	:init
	(eval-when-compile
		;; Silence missing function warnings
		(declare-function rainbow-delimiters-mode "rainbow-delimiters.el"))
	(add-hook 'prog-mode-hook #'rainbow-delimiters-mode))

;;; Beacon-mode: flash the cursor when switching buffers or scrolling
;;              the goal is to make it easy to find the cursor
(use-package beacon
	:disabled t
	:defer 0.8
	:diminish beacon-mode
	:init
	(eval-when-compile
		;; Silence missing function warnings
		(declare-function beacon-mode "beacon.el"))
	:config
	(setq beacon-size 20)
	(beacon-mode t))

(use-package eglot
	:config
	(add-to-list 'eglot-server-programs '((c++-mode c-mode) "clangd"))
	(add-hook 'c-mode-hook 'eglot-ensure))

;;; Clang-format
;; Create clang-format file using google style
;; clang-format -style=google -dump-config > .clang-format
;; clang-format -style=llvm -dump-config > .clang-format
(use-package clang-format :defer 0.8)

;;; Swift editing support
(use-package swift-mode
  :mode "\\.swift\\'"
  :interpreter "swift")

;; PHPs
(use-package php-mode)

;;; Magit
(use-package magit
	:defer 0.8)

;;; Flymake (built-in)
;; Eglot reports diagnostics through Flymake; enable it in programming modes.
(use-package flymake
	:ensure nil
	:hook (prog-mode . flymake-mode))

;;; EmacsSql
(use-package emacsql :defer 0.8)

;;; Org-Mode
(with-eval-after-load 'org
	(setq org-log-done 'time
				org-todo-keywords '((sequence "TODO" "INPROGRESS" "CANCELLED" "DONE")))

	;; open in the same buffer
	(setq org-link-frame-setup '((file . find-file)))
	)

;; (setq org-startup-with-inline-images t)
(setq org-startup-folded t)

;; completions of structure template <s
(use-package org-tempo
	:ensure nil
	:defer 0.8
	:after org)

;; org-protocol intercepts calls from emacsclient to trigger custom actions
(use-package org-protocol
	:ensure nil
	:defer 0.8
	:after org)

(use-package org-ref
	:disabled t
	)
;;; Vlf - handle open very large files
(use-package vlf
	:disabled t
	:defer 0.8
	:config
	(require 'vlf-setup))

;;; Ivy/counsel
(use-package ivy
	:demand
	:diminish ivy-mode
	:custom
	(ivy-count-format "(%d/%d) ")
	(ivy-use-virtual-buffers t)
	(ivy-use-selectable-prompt t)
	;;	:hook
	;;	(ivy-mode . ivy-posframe-mode) ;; see the posframe block below
	:config
	(ivy-mode)
	(setq ivy-use-virtual-buffers t)
	(setq enable-recursive-minibuffers t))

(use-package counsel
	:defer 0.8
	:after ivy
	:diminish counsel-mode
	:config
	(counsel-mode 1)
	;; change default regexes
	(setq ivy-initial-inputs-alist
				'((counsel-minor . "^+")
					(counsel-package . "^+")
					(counsel-org-capture . "")
					(counsel-M-x . "")
					(counsel-describe-function . "")
					(counsel-describe-variable . "")
					(org-refile . "^")
					(org-agenda-refile . "^")
					(org-capture-refile . "^")
					(Man-completion-table . "^")
					(woman . "^"))))

(use-package ivy-rich
	:after ivy
	:custom
	(ivy-virtual-abbreviate 'full
													ivy-rich-switch-buffer-align-virtual-buffer t
													ivy-rich-path-style 'abbrev)
	:config
	(setq ivy-rich-parse-remote-buffer nil)
	(setq ivy-rich-parse-remote-file-path nil)
	;;(ivy-set-display-transformer 'ivy-switch-buffer
	;;														 'ivy-rich-switch-buffer-transformer)
	(ivy-rich-mode 1))

;;; Ivy-posframe
;; https://github.com/tumashu/ivy-posframe/issues/109
(defvar exwm--connection nil)
(defvar exwm-workspace-current-index)

(use-package ivy-posframe
	:after ivy
	:config
	;; custom border width
	(setq ivy-posframe-border-width 10)

 	;; custom define height of post frame per function
	(setq ivy-posframe-height-alist '((find-file . 13)
																		(t         . 13)))
	;; display at `ivy-posframe-style'
	(setq ivy-posframe-display-functions-alist
				'(
					;;(complete-symbol   . ivy-posframe-display-at-frame-center)
					(counsel-M-x           . ivy-posframe-display-at-frame-center)
					(swiper                . ivy-posframe-display-at-frame-center)
					(swiper-isearch        . ivy-posframe-display-at-frame-center)
					(counsel-ibuffer       . ivy-posframe-display-at-frame-center)
					;;(t                   . ivy-posframe-display-at-frame-center)
					(counsel-imenu         . ivy-posframe-display-at-frame-center)
					(counsel-switch-buffer . ivy-posframe-display-at-frame-center)
					(ivy-switch-buffer     . ivy-posframe-display-at-frame-center)
					))
	;; other customizations
	;; (setq ivy-posframe-hide-minibuffer t)
	;; (setq ivy-posframe-min-width 200)
	;; (setq ivy-posframe-width 200)
	;; (setq ivy-posframe-width 400)
	;; (setq ivy-posframe-height 200)
	;; (setq ivy-posframe-border-width 4)
	;; (setq ivy-posframe-parameters
	;;    '((left-fringe . 4)
	;;     (right-fringe . 4)))

	(ivy-posframe-mode 1))

(use-package swiper
	:defer 0.8
	:after ivy)

;;; Flyspell Mode for Spelling Corrections
(use-package flyspell
	:defer 0.8
	:diminish flyspell-mode
	:hook ((text-mode . flyspell-mode)
				 (prog-mode . flyspell-prog-mode)
				 (org-mode . flyspell-mode))
	:init
	(eval-when-compile
		;; Silence missing function warnings
		(declare-function flyspell-goto-next-error "flyspell.el")
		(declare-function flyspell-mode "flyspell.el")
		(declare-function flyspell-prog-mode "flyspell.el"))
	(setq flyspell-issue-welcome-flag nil)
	:config
	(defun flyspell-check-next-highlighted-word ()
		"Custom function to spell check next highlighted word."
		(interactive)
		(flyspell-goto-next-error)
		(ispell-word)))

(use-package flyspell-correct-ivy
	:after flyspell)

(use-package ispell
	:after flyspell
	:config
	(setq-default ispell-program-name "aspell"))

;;; Yaml/json/markdown/asm modes
;; yaml, lua and asm use Emacs's built-in modes; json uses the built-in
;; js-json-mode (already the default for .json), plus .imp associations.
(add-to-list 'auto-mode-alist '("\\.imp\\'" . js-json-mode))
(use-package markdown-mode
	:defer 0.8
	:mode ("\\.md\\'" "\\.markdown\\'"))

;;; Emacs font sizing with Ctrl key and mouse scroll
;; https://stackoverflow.com/questions/2091881/emacs-font-sizing-with-ctrl-key-and-mouse-scroll
(use-package faces
	:ensure nil
	:defer 0.8
	:config
	(defun font-big ()
		(interactive)
		(set-face-attribute 'default nil :height
												(+ (face-attribute 'default :height) 4)))

	(defun font-small ()
		(interactive)
		(set-face-attribute 'default nil :height
												(- (face-attribute 'default :height) 4))))

;;; Delete Word Without Copying to Clipboard/kill-ring
;; http://ergoemacs.org/emacs/emacs_kill-ring.html
(defun my-delete-word (arg)
	"Delete characters forward until encountering the end of a word.
With argument, do this that many times.
This command does not push text to `kill-ring'."
	(interactive "p")
	(delete-region
	 (point)
	 (progn
		 (forward-word arg)
		 (point))))

(defun my-backward-delete-word (arg)
	"Delete characters backward until encountering the beginning of a word.
With argument, do this that many times.
This command does not push text to `kill-ring'."
	(interactive "p")
	(my-delete-word (- arg)))

(defun my-delete-line ()
	"Delete text from current position to end of line char.
This command does not push text to `kill-ring'."
	(interactive)
	(delete-region
	 (point)
	 (progn (end-of-line 1) (point)))
	(delete-char 1))

(defun my-delete-line-backward ()
	"Delete text between the beginning of the line to the cursor position.
This command does not push text to `kill-ring'."
	(interactive)
	(let (p1 p2)
		(setq p1 (point))
		(beginning-of-line 1)
		(setq p2 (point))
		(delete-region p1 p2)))

;;; Evil mode — vim keybindings for normal editing
(use-package evil
  :init
  (setq evil-want-integration t)   ;; required by evil-collection
  (setq evil-want-keybinding nil)  ;; let evil-collection manage keybindings
  (setq evil-want-C-u-scroll t)    ;; C-u scrolls up, like vim
  (setq evil-want-C-i-jump nil)
  (setq evil-respect-visual-line-mode t)
  (setq evil-undo-system 'undo-redo)
  :config
  (evil-mode 1)
  ;; Modes where modal editing gets in the way — use plain emacs bindings there
  (dolist (mode '(custom-mode
									eshell-mode
									term-mode
									magit-status-mode
									neotree-mode))
		(evil-set-initial-state mode 'emacs)))

;; Wires evil bindings into packages that don't ship their own (magit, ivy, etc.)
(use-package evil-collection
	:after evil
	:diminish evil-collection-unimpaired-mode
	:config
	(evil-collection-init))

;; cs"' / ds" / ys$" style surround editing, like vim-surround
(use-package evil-surround
	:after evil
	:config
	(global-evil-surround-mode 1))

;; gcc / gc<motion> to comment out lines, like vim-commentary
(use-package evil-commentary
	:after evil
	:diminish
	:config
	(evil-commentary-mode))

;; Pops up available continuations for any prefix key — makes the M-SPC
;; leader below discoverable instead of something you have to memorize.
;; which-key is built into Emacs 30+.
(require 'which-key)
(setq which-key-idle-delay 0.3)
(which-key-mode 1)

;;; General.el — leader map on M-SPC (right Option = Meta, so this is
;;; right-Option+Space) and s-SPC (Command/Super+Space). All custom
;;; commands live under here, mirroring how Doom Emacs hangs everything
;;; off one free prefix instead of overriding built-in M- bindings like
;;; M-x, M-w, M-v, M-g, M-z, etc.
(use-package general
	:after evil
	:defer 0.8
	:config

	;; Bind the same leader map to both prefixes: Meta+Space on macOS and
	;; Super/Command+Space (reported by Emacs as `s-SPC`).
	(defun my-leader-def (&rest maps)
		"Define leader keys under both M-SPC and s-SPC."
		(dolist (prefix '("M-SPC" "s-SPC"))
			(apply #'general-define-key
						 :states '(normal insert visual emacs motion)
						 :keymaps 'override
						 :prefix prefix
						 maps)))

	(my-leader-def
		;; SPC SPC = M-x, mirroring Doom's "leader, leader" pattern
		"SPC"   'counsel-M-x

		;; ── Files ──────────────────────────────────────────────────────────
		"f"     '(:ignore t :which-key "files")
		"f f"   'counsel-find-file
		"f s"   'save-buffer
		"f r"   'rename-current-buffer-file
		"f R"   'counsel-recentf

		;; ── Buffers ────────────────────────────────────────────────────────
		"b"     '(:ignore t :which-key "buffers")
		"b b"   'counsel-switch-buffer
		"b d"   'kill-current-buffer
		"b i"   'counsel-imenu
		"b I"   'indent-buffer

		;; ── Windows (h/j/k/l match evil's directions) ─────────────────────
		"w"     '(:ignore t :which-key "windows")
		"w h"   'windmove-left
		"w l"   'windmove-right
		"w k"   'windmove-up
		"w j"   'windmove-down
		"w v"   'split-window-right
		"w s"   'split-window-below
		"w d"   'delete-window
		"w o"   'delete-other-windows

		;; ── Search ─────────────────────────────────────────────────────────
		"s"     '(:ignore t :which-key "search")
		"s s"   'swiper-isearch
		"s i"   'counsel-imenu

		;; ── Git ────────────────────────────────────────────────────────────
		"g"     '(:ignore t :which-key "git")
		"g g"   'magit-status

		;; ── Toggles ────────────────────────────────────────────────────────
		"t"     '(:ignore t :which-key "toggle")
		"t l"   'display-line-numbers-mode
		"t w"   'whitespace-mode
		"t n"   'neotree-toggle

		;; ── Code ───────────────────────────────────────────────────────────
		"c"     '(:ignore t :which-key "code")
		"c h"   'clang-format-buffer
		"c i"   'indent-buffer

		;; ── System clipboard ───────────────────────────────────────────────
		"y"     '(:ignore t :which-key "clipboard")
		"y y"   'clipboard-kill-ring-save
		"y p"   'clipboard-yank
		"y d"   'clipboard-kill-region

		;; ── Jump ───────────────────────────────────────────────────────────
		"j"     '(:ignore t :which-key "jump")
		"j l"   'goto-last-point
		"j b"   'beginning-of-line
		"j e"   'end-of-line
		"j p"   'forward-paragraph
		"j o"   'backward-paragraph

		;; ── Undo/Redo ───────────────────────────────────────────────────────────
		"u"     '(:ignore t :which-key "Undo/Redo")
		"u u"   'undo
		"u r"   'undo-redo

		;; ── Quit ───────────────────────────────────────────────────────────
		"q"     '(:ignore t :which-key "quit")
		"q q"   'save-buffers-kill-terminal
	  "q b"   'close-all-buffers
		"q k"   'kill-buffer)

	;; ── Ivy minibuffer ─────────────────────────────────────────────────────
	(general-define-key
	 :keymaps 'ivy-minibuffer-map
	 "M-x"              'keyboard-escape-quit)

	;; ── Font / text scale (mouse chords — no conflict with M- prefix) ─────
	(general-define-key
	 "<C-mouse-5>"      'font-small
	 "<C-mouse-4>"      'font-big
	 "<S-mouse-5>"      'text-scale-decrease
	 "<S-mouse-4>"      'text-scale-increase)

	;; ── Right Command (s-) clipboard / undo shortcuts ─────────────────────
	;; macOS: right Command reports as Super (`s-`). On Linux the
	;; Command-position key reports as C-, so CUA mode handles it below.
	(general-define-key
	 :states '(normal insert visual emacs motion)
	 :keymaps 'override
	 "s-z"              'undo
	 "s-x"              'clipboard-kill-region
	 "s-c"              'clipboard-kill-ring-save
	 "s-v"              'clipboard-yank
	 "s-<"              'undo-redo
	 "s-Z"              'undo-redo)

	;; ── Misc direct binds that don't conflict with defaults ───────────────
	(general-define-key
	 "<C-backspace>"    'my-backward-delete-word)

	;; ── Magit ──────────────────────────────────────────────────────────────
	(general-define-key
	 "C-x g"            'magit-status))

;; Linux: the keyboard's Command-position key reports as C- rather than s-,
;; so use built-in CUA mode for C-z/C-x/C-c/C-v while keeping Emacs prefixes.
(when (eq system-type 'gnu/linux)
  (cua-mode 1))


(defalias 'select-all 'mark-whole-buffer)
(defalias 'exit 'kill-emacs)

;;; goto-last-point
;; https://www.emacswiki.org/emacs/goto-last-point.el

(use-package goto-last-point
	:defer 0.8
	:config (goto-last-point-mode 1))

;;; Company
(use-package company
	:defer 0.8
	:diminish
	:custom
	(company-begin-commands '(self-insert-command))
	(company-idle-delay .1)
	(company-minimum-prefix-length 2)
	(company-show-numbers t)
	(company-tooltip-align-annotations 't)
	:config
	(global-company-mode 1))

(use-package company-box
	:defer 0.8
	:hook (company-mode . company-box-mode))

;;; Hydra
(use-package pretty-hydra
	:defer 0.8)

;;; Imenu-list
(use-package imenu-list
	:defer 0.8
	:config
	(setq imenu-list-idle-update-delay-time 1)

	;; The size of *Ilist* window can be automatically resized every time the *Ilist* buffer is updated
	(setq imenu-list-auto-resize t))

;; in action: http://i.imgur.com/Tt2M0LC.gif
(defun coliflor/imenu-use-package ()
	(add-to-list 'imenu-generic-expression
							 '("Used Packages"
								 "\\(^\\s-*(use-package +\\)\\(\\_<.+\\_>\\)" 2)))
(add-hook 'emacs-lisp-mode-hook #'coliflor/imenu-use-package)

;;; Auto generated variables
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ignored-local-variable-values '((eval progn (outline-minor-mode 1) (hide-body))))
 '(package-selected-packages nil))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
