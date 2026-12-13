;; -*- lexical-binding: t; -*-

(defvar on-termux-p (getenv "TERMUX_VERSION")
  "Non-nil means Emacs is running inside of Termux.")

(unless on-termux-p
  (if (fboundp 'scroll-bar-mode)
      (scroll-bar-mode -1)))         ; Disable visible scrollbar
(unless on-termux-p
  (if (fboundp 'tool-bar-mode)
      (tool-bar-mode -1)))           ; Disable the toolbar
(unless on-termux-p
  (if (fboundp 'set-fringe-mode)
      (set-fringe-mode 10)))         ; Give some breathing room
(tooltip-mode -1)                    ; Disable tooltips
(menu-bar-mode -1)                   ; Disable the menu bar
(global-visual-line-mode t)          ; Enable truncated lines (line wrapping)
(delete-selection-mode 1)            ; You can select text and delete it by typing (in emacs keybindings).

(require 'xdg)

(defvar user-share-emacs-directory
  (expand-file-name "emacs" (xdg-data-home))
  "Directory to redirect cache/dump files.
Elisp packages cache folders/files normally clutter
`user-emacs-directory'. The same goes for some default files like
bookmarks file. In order to prevent that this variable exists.
Most of the stuff will get redirected here.")

(defun expand-file-name-user-share (file)
  "Expand a FILE to `user-share-emacs-directory'."
  (expand-file-name file user-share-emacs-directory))

(setq-default
 bookmark-default-file
 (expand-file-name-user-share "bookmarks")
 auto-save-list-file-prefix
 (expand-file-name-user-share "auto-save-list/.saves-")
 ;; custom settings that emacs autosets
 custom-file
 (expand-file-name-user-share "custom.el")
 ;; moving backup files to trash directory
 backup-directory-alist '((".*" . "~/.local/share/Trash/files"))
 tramp-persistency-file-name
 (expand-file-name-user-share "tramp")
 save-place-file
 (expand-file-name-user-share "places")
 ;; cache from urls (eww)
 url-configuration-directory
 (expand-file-name-user-share "url")
 multisession-directory
 (expand-file-name-user-share "multisession")
 request-storage-directory
 (expand-file-name-user-share "request")
 ielm-history-file-name
 (expand-file-name-user-share "ielm-history.eld"))

(when (and (featurep 'native-compile)
           package-native-compile)
  ;; Set the right directory to store the native compilation cache
  (let ((path (expand-file-name-user-share "eln-cache/")))
    (startup-redirect-eln-cache path))
  (setq native-comp-async-report-warnings-errors nil)
  ;; Silence compiler warnings as they can be disruptive
  ;; (setq-default native-comp-async-report-warnings-errors nil)
  )

(setq-default use-dialog-box nil ; turns off graphical dialog boxes
              use-file-dialog nil
              initial-buffer-choice t ; scratch buffer as a startup buffer
              initial-major-mode 'text-mode ; setting scratch buffer major mode
              initial-scratch-message nil ; scratch buffer message
              inhibit-startup-message nil ; default emacs startup message
              vc-follow-symlinks t ; follow symlinks
              indent-tabs-mode nil ; use spaces instead of tabs for indenting
              tab-width 4 ; it's set by default to 8
              standard-indent 2 ; indenting set to 2
              use-short-answers t ; replace yes-no prompts with y-n
              fast-but-imprecise-scrolling t ; fast scrolling
              inhibit-compacting-font-caches t
              sentence-end-double-space nil ; sentences end with 1 space
              create-lockfiles nil ; no files with ".#"
              make-backup-files nil
              show-paren-when-point-inside-paren t
              show-paren-when-point-in-periphery t
              truncate-string-ellipsis "…"
              uniquify-buffer-name-style 'forward
              kill-buffer-delete-auto-save-files t
              frame-resize-pixelwise t
              hscroll-margin 2
              hscroll-step 1
              scroll-conservatively 10
              scroll-margin 10
              scroll-preserve-screen-position t
              auto-window-vscroll nil
              mouse-wheel-scroll-amount '(1 ((shift) . hscroll))
              mouse-wheel-scroll-amount-horizontal 1
              comment-empty-lines t
              comment-column 0
              url-privacy-level 'paranoid
              electric-pair-skip-self nil
              history-length t
              kill-do-not-save-duplicates t
              scroll-error-top-bottom t
              enable-local-variables :all
              save-interprogram-paste-before-kill t
              shell-command-prompt-show-cwd t
              fill-column 72
              find-library-include-other-files nil
              ffap-machine-p-known 'reject
              reb-re-syntax 'string
              window-combination-resize t
              help-window-select t
              font-use-system-font t
              completions-detailed t
              read-process-output-max
              (or (when (and
                         (file-exists-p "/proc/sys/fs/pipe-max-size")
                         (file-readable-p "/proc/sys/fs/pipe-max-size"))
                    (with-temp-buffer
                      (insert-file-contents-literally
                       "/proc/sys/fs/pipe-max-size")
                      (string-to-number
                       (buffer-substring-no-properties
                        (point-min) (point-max)))))
                  read-process-output-max)
              history-delete-duplicates t
              kill-do-not-save-duplicates t
              imenu-max-item-length nil
              window-state-normalize-buffer-name t
              ielm-dynamic-return 'point)

;; showing init time in scratch buffer
;; (if on-termux-p
;;     (add-hook
;;      'after-init-hook
;;      (lambda ()
;;        (setq initial-scratch-message
;;              (concat "Initialization time: " (emacs-init-time)))))
;;   (setq initial-scratch-message nil))

;; this opens links in android's default apps in termux
(if on-termux-p
    (setq browse-url-browser-function 'browse-url-xdg-open))

;; Some file extensions set for certain modes
(add-to-list 'auto-mode-alist '("\\.rasi\\'" . js-json-mode))
(add-to-list 'auto-mode-alist
             '("\\`\\(README\\|CHANGELOG\\|COPYING\\|LICENSE\\)\\'"
               . text-mode))
(add-to-list 'auto-mode-alist '("PKGBUILD" . sh-mode))
(add-to-list 'auto-mode-alist '(".PKGINFO" . conf-mode))
(add-to-list 'auto-mode-alist '(".BUILDINFO" . conf-mode))
(add-to-list 'auto-mode-alist '("gtkrc" . conf-mode))

;; locking buffers from killing
(with-current-buffer "*scratch*"
  (emacs-lock-mode 'kill))
(with-current-buffer "*Messages*"
  (emacs-lock-mode 'kill))

(defun custom/find-config-file ()
  "Opens config.org file in `user-emacs-directory'."
  (interactive)
  (find-file (expand-file-name "config.org" user-emacs-directory)))

;; make utf-8 the coding system
(set-language-environment "UTF-8")

(defun make-directory-maybe (filename &optional wildcards)
  "Create parent directory if not exists while visiting file."
  (unless (file-exists-p filename)
    (let ((dir (file-name-directory filename)))
      (unless (file-exists-p dir)
        (make-directory dir t)))))
(advice-add 'find-file :before #'make-directory-maybe)
(advice-add 'find-file-other-window :before #'make-directory-maybe)
(advice-add 'find-file-other-tab :before #'make-directory-maybe)
(advice-add 'find-file-other-frame :before #'make-directory-maybe)

;; cleaning whitespace when saving file
(add-hook 'before-save-hook #'delete-trailing-whitespace)

;; removing warning when using some commands
(setq disabled-command-function nil)

(defun launch-test-emacs ()
  "Launches Emacs that only loads test init file."
  (interactive)
  (start-process "emacs-test" nil "emacs" "-Q"
                 "--init-directory" "~/.config/emacs/test"
                 "-l" "~/.config/emacs/test/init.el"))

(blink-cursor-mode -1)

(defun desktop-and-tabs-clear (arg)
  "Clear desktop, close all tabs."
  (interactive "P")
  (if arg
      (emacs-lock-mode 'kill))
  (desktop-clear)
  (let ((inhibit-message t))
    (tab-close-other)
    (if arg
        (setq emacs-lock-mode nil)
      (enlight-open))))

(keymap-global-set "C-x M-k" 'desktop-and-tabs-clear)

(defun indent-dwim ()
  "Indent whole buffer or region."
  (interactive)
  (if (use-region-p)
      (call-interactively 'indent-region)
    (indent-region (point-min) (point-max))))

(keymap-global-set "<remap> <indent-region>" 'indent-dwim)

(global-visual-wrap-prefix-mode t)

(add-hook 'after-init-hook #'editorconfig-mode)

(defun download-file (url destination)
  "Download a file from an URL to a DESTINATION."
  (interactive (let* ((url (read-string "URL: " (ffap-url-at-point)))
                      (filename (file-name-nondirectory url)))
                 (list url
                       (read-file-name "Destination: " default-directory
                                       filename))))
  (if (f-directory-p destination)
      (url-copy-file url (concat destination filename))
    (url-copy-file url destination)))

;; `conf-mode' and other configuration modes are not derived from
;; `prog-mode', so I add its hook manually
(dolist (mode '(yaml-mode
                yaml-ts-mode
                toml-ts-mode
                conf-mode))
  (add-hook (intern (format "%s-hook" mode))
            (lambda () (run-hooks 'prog-mode-hook))))

(setq calendar-week-start-day 1)

(use-package paren
  :custom
  (show-paren-delay 0)
  (show-paren-not-in-comments-or-strings 'on-mismatch)
  :config
  (show-paren-mode 1))

(minibuffer-depth-indicate-mode 1)

(with-eval-after-load 'tramp
  (defun custom/tramp-cleanup-everything ()
    "Flush all connections and kill all remote buffers."
    (interactive)
    (tramp-cleanup-all-connections)
    (tramp-cleanup-all-buffers)))

(setq epg-pinentry-mode 'loopback)

(prettify-special-glyphs-mode)

(repeat-mode 1)

(use-package use-package
  ;; :init (setq use-package-enable-imenu-support t)
  :custom
  (use-package-verbose t)
  (use-package-always-ensure t)
  (use-package-always-defer t) ; packages by default will be lazy loaded, like they will have defer: t
  :config
  ;; Emacs 31.1 broke :custom-face keyword, so I fix it
  ;; https://lists.nongnu.org/archive/html/bug-gnu-emacs/2026-07/msg00498.html
  (when (equal emacs-version "31.1")
    (define-advice use-package-handler/:custom-face
        (:override (name _keyword args rest state)
         emacs-pre-31-behavior)
      "Revert the custom-face keyword regression that Emacs 31.1 introduced."
      (use-package-concat
       (mapcar (lambda (def)
                 (apply #'face-spec-set def))
               args)
       (use-package-process-keywords name rest state)))))

(use-package package
  :custom
  (package-user-dir (expand-file-name-user-share "packages/"))
  (package-gnupghome-dir (expand-file-name-user-share "gpg"))
  (package-archives '(("melpa" . "https://melpa.org/packages/")
                      ("elpa" . "https://elpa.gnu.org/packages/")
                      ("nongnu-elpa" . "https://elpa.nongnu.org/nongnu/")
                      ("jcs-elpa" . "https://jcs-emacs.github.io/jcs-elpa/packages/")))
  (package-async t)
  :init
  (package-initialize)
  (unless package-archive-contents
    (package-refresh-contents)))

(use-package package-vc
  :init
  (declare-function 'package-vc--archives-initialize "package-vc")
  (define-advice package-vc--archives-initialize
      (:around (orig-func &rest args) skip-archive-refresh)
    "Do not refresh the package archives if their contents are non-nil."
    (unless package-archive-contents
      (apply orig-fun args))))

(setq-default require-final-newline 'visit-save)

(defvar custom/not-modified-temporary-file-path (make-temp-file nil)
  "The dumpster file used by `custom/not-modified-when-newline'.
Instead of many temporary files being created, it's just this one.")

(defun custom/not-modified-when-newline ()
  "Mark current buffer as unmodified if the file has a new line difference.
This is meant to not distract the user if `require-final-newline' is set
to `visit' or `visit-save' and working on files that don't have empty
newlines at their end."
  (when (and buffer-file-name
             (memq require-final-newline '(visit visit-save)))
    (let ((inhibit-message t))
      (write-region (point-min) (point-max)
                    custom/not-modified-temporary-file-path))
    (when (string-search
           "No newline at end of file"
           (shell-command-to-string
            (format "diff %s %s"
                    buffer-file-name
                    custom/not-modified-temporary-file-path)))
      (set-buffer-modified-p nil))))

(add-hook 'find-file-hook #'custom/not-modified-when-newline)

(defvar custom/set-date-last-date nil
  "The last timestamp date chosen by `custom/set-date'.")

(defun custom/set-date (date)
  "Set the DATE to be the system date.
Also can run pyrice if the user wants to do so."
  (interactive (list
                ;; it's weird that only org has a good calendar prompt
                ;; function
                (progn
                  (require 'org)
                  (org-read-date t t nil nil
                                 custom/set-date-last-date))))
  (let ((date (format-time-string "%Y-%m-%d %H:%M:%S" date))
        (display-buffer-alist (append
                               `((,(regexp-quote
                                    shell-command-buffer-name-async)
                                  (display-buffer-no-window)))
                               display-buffer-alist)))
    (async-shell-command (format "sudo date -s \"%s\"" date)))
  (setq custom/set-date-last-date date)
  (when (yes-or-no-p "Run pyrice?")
    (let ((command (read-string "What pyrice command to run?: "
                                "pyrice")))
      (start-process-shell-command "pyrice" nil command))))

(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables
               'custom/set-date-last-date))

;; when exiting, emacs will save the current hour to the variable
(add-hook 'kill-emacs-hook (lambda ()
                             (setq custom/set-date-last-date
                                   (take 2 (current-time))))
          -100)

(defun custom/fill-paragraph-dwim (&optional justify region unfill)
  "Fill or un‑fill a paragraph, dispatching on the prefix argument.

* With a single C‑u (or any non‑numeric prefix) the command behaves
  exactly like `fill-paragraph`; the optional JUSTIFY argument is passed
  through.

* With a double C‑u (C‑u C‑u) the command calls `unfill-paragraph`
  on the current paragraph (or on each paragraph in the active region,
  if any).  This is signalled by the numeric value 16 of the prefix
  argument, which Emacs produces after two consecutive C‑u keys.

The function accepts the same arguments as `fill-paragraph` and adds a
third, UNFILL, which is set to non‑nil only when the double‑C‑u prefix is
detected."
  (interactive
   (let ((arg current-prefix-arg))
     (cond
      ((and arg (= (prefix-numeric-value arg) 16))
       (list nil
             (when (region-active-p)
               (list (region-beginning) (region-end)))
             t))                         ; JUSTIFY nil, REGION nil, UNFILL t
      (t (list (if arg 'full) t nil))))) ; JUSTIFY maybe 'full, REGION t
  (if unfill
      (if (and region transient-mark-mode mark-active
               (not (eq (region-beginning) (region-end))))
          (unfill-paragraph nil (region-beginning) (region-end))
        (unfill-paragraph nil))
    (fill-paragraph justify region)))

(global-set-key [remap fill-paragraph] #'custom/fill-paragraph-dwim)

(use-package gcmh
  :demand
  :config
  (add-hook 'after-init-hook #'gcmh-mode 100))

(use-package meow
  :demand
  :custom
  (meow-use-clipboard t)
  ;; when set to 0, it disables numbers popup
  (meow-expand-hint-remove-delay 0)
  :config
  (defvar custom/meow-position-before-append nil
    "The last position before `meow-append' was invoked.")
  (define-advice meow-append (:before (&rest args) forward-char-dwim)
    "Move point 1 character forward if it makes sense to do so.
Also, store the current position in `custom/meow-position-before-append'."
    (setq custom/meow-position-before-append (point))
    (unless (or (region-active-p)
                (= (point) (line-end-position)))
      (forward-char)))
  ;; When I do `meow-append' and immediately then switch back to normal
  ;; mode and do `meow-append' again, the cursor is moving forward. This
  ;; code fixes that.
  (add-hook 'meow-normal-mode-hook
            (lambda ()
              (and (eq last-command 'meow-append)
                   (not (memq (point)
                              (list (line-beginning-position)
                                    custom/meow-position-before-append)))
                   (backward-char))))

  (defun meow-setup ()
    (setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)
    (meow-motion-overwrite-define-key
     '("j" . meow-next)
     '("k" . meow-prev)
     '("<escape>" . ignore)
     '("{" . tab-previous)
     '("}" . tab-next))

    (meow-leader-define-key
     ;; Use SPC (0-9) for digit arguments.
     '("1" . meow-digit-argument)
     '("2" . meow-digit-argument)
     '("3" . meow-digit-argument)
     '("4" . meow-digit-argument)
     '("5" . meow-digit-argument)
     '("6" . meow-digit-argument)
     '("7" . meow-digit-argument)
     '("8" . meow-digit-argument)
     '("9" . meow-digit-argument)
     '("0" . meow-digit-argument)
     '("/" . meow-keypad-describe-key)
     '("?" . meow-cheatsheet))

    (meow-normal-define-key
     '("0" . meow-expand-0)
     '("9" . meow-expand-9)
     '("8" . meow-expand-8)
     '("7" . meow-expand-7)
     '("6" . meow-expand-6)
     '("5" . meow-expand-5)
     '("4" . meow-expand-4)
     '("3" . meow-expand-3)
     '("2" . meow-expand-2)
     '("1" . meow-expand-1)
     '("-" . negative-argument)
     '(";" . meow-reverse)
     '("," . meow-inner-of-thing)
     '("." . meow-bounds-of-thing)
     '("[" . meow-beginning-of-thing)
     '("]" . meow-end-of-thing)
     '("{" . tab-previous)
     '("}" . tab-next)
     '("a" . meow-append)
     '("A" . meow-open-below)
     '("b" . meow-back-word)
     '("B" . meow-back-symbol)
     '("c" . meow-change)
     '("d" . meow-delete)
     '("D" . meow-backward-delete)
     '("e" . meow-next-word)
     '("E" . meow-next-symbol)
     '("f" . meow-find)
     '("g" . meow-cancel-selection)
     '("G" . meow-grab)
     '("h" . meow-left)
     '("H" . meow-left-expand)
     '("i" . meow-insert)
     '("I" . meow-open-above)
     '("j" . meow-next)
     '("J" . meow-next-expand)
     '("k" . meow-prev)
     '("K" . meow-prev-expand)
     '("l" . meow-right)
     '("L" . meow-right-expand)
     '("m" . meow-join)
     '("n" . meow-search)
     ;; '("o" . meow-block)
     ;; '("O" . meow-to-block)
     '("p" . meow-yank)
     '("q" . meow-quit)
     '("Q" . meow-goto-line)
     '("r" . meow-replace)
     '("R" . meow-swap-grab)
     '("s" . meow-kill)
     '("t" . meow-till)
     '("u" . meow-undo)
     '("U" . meow-undo-in-selection)
     '("v" . meow-visit)
     '("w" . meow-mark-word)
     '("W" . meow-mark-symbol)
     '("x" . meow-line)
     ;; '("X" . meow-goto-line)
     '("y" . meow-save)
     '("Y" . meow-sync-grab)
     ;; '("z" . meow-pop-selection)
     '("'" . repeat)
     '("<escape>" . ignore))

    (meow-define-keys 'insert
      '("C-." . meow-keypad)
      '("C-g" . meow-escape-or-normal-modal))
    (add-to-list 'meow-mode-state-list '(helpful-mode . normal))
    (add-to-list 'meow-mode-state-list '(diff-mode . motion)))

  (meow-setup)
  (meow-global-mode 1))

(use-package meow
  :config
  (defun kill-ring-save-visual-line ()
    "Save the region from point to the end of visual line."
    (interactive)
    (let ((end-point (save-excursion
                       (end-of-visual-line)
                       (point))))
      (save-excursion
        (kill-ring-save (point) end-point))))
  (add-to-list 'meow-selection-command-fallback
               '(meow-save . kill-ring-save-visual-line)))

(use-package meow
  :config
  ;; selects nil as the parent keymap so no keys are bound
  (set-keymap-parent messages-buffer-mode-map nil)
  (with-current-buffer "*Messages*"
    (meow--switch-state 'normal))

  (define-advice display-warning (:after (&rest _) meow-setup)
    "Switch the major mode to fundamental and enable meow's normal state."
    (when (cl-find-if (lambda (buffer)
                        (equal (buffer-name buffer) "*Warnings**"))
                      (buffer-list))
      (with-current-buffer "*Warnings*"
      (fundamental-mode)
      (meow--switch-state 'normal)))))

;; (use-package pulse
;;   :config
;;   (defun custom/pulse-line (&rest _)
;;     "Pulse the current line."
;;     (pulse-momentary-highlight-one-line (point)))
;;
;;   (dolist (command '(meow-beginning-of-thing
;;                      meow-end-of-thing
;;                      windmove-up
;;                      windmove-down
;;                      windmove-left
;;                      windmove-right
;;                      other-window
;;                      scroll-up-command
;;                      scroll-down-command
;;                      tab-select
;;                      tab-next
;;                      tab-previous))
;;     (advice-add command :after #'custom/pulse-line)))

(use-package winpulse
  :vc (:url "https://github.com/xenodium/winpulse")
  :hook (after-init . winpulse-mode))

;; Make ESC quit prompts immediately
(keymap-global-set "<escape>" 'keyboard-escape-quit)
(keymap-global-set "C-c f c" 'custom/find-config-file)
(keymap-global-set "C-c f ." 'find-file-at-point)
(keymap-global-set "C-x K" 'kill-current-buffer)
;; I don't like default window management keybindings so I set my own
;; They are inspired by Doom Emacs keybindings
(keymap-global-set "C-c w j" 'windmove-down)
(keymap-global-set "C-c w h" 'windmove-left)
(keymap-global-set "C-c w k" 'windmove-up)
(keymap-global-set "C-c w l" 'windmove-right)
(keymap-global-set "C-c w v" 'split-window-right)
(keymap-global-set "C-c w s" 'split-window-below)
(keymap-global-set "C-c w S" 'window-swap-states)
(keymap-global-set "C-c w c" 'delete-window)
(keymap-global-set "C-c w w" 'other-window)
(keymap-global-set "C-c w q l" 'windmove-delete-right)
(keymap-global-set "C-c w q h" 'windmove-delete-left)
(keymap-global-set "C-c w q j" 'windmove-delete-down)
(keymap-global-set "C-c w q k" 'windmove-delete-up)
(keymap-global-set "M-/" 'hippie-expand)
;; resizing buffer
(keymap-global-set "C-=" 'text-scale-increase)
(keymap-global-set "C-+" 'text-scale-increase)
(keymap-global-set "C--" 'text-scale-decrease)
(keymap-global-set "C-x 4 k" 'other-window-prefix)
(keymap-global-set "C-x B" 'scratch-buffer)
(global-set-key (kbd "<C-wheel-up>") 'text-scale-increase)
(global-set-key (kbd "<C-wheel-down>") 'text-scale-decrease)

(defun execute-extended-command-other-window
    (prefixarg &optional command-name typed)
  "Execute `execute-extended-command' in a new window."
  (interactive
   (let ((execute-extended-command--last-typed nil))
     (list current-prefix-arg
           (read-extended-command))))
  (switch-to-buffer-other-window (current-buffer))
  (with-suppressed-warnings ((interactive-only execute-extended-command))
    (execute-extended-command prefixarg command-name typed)))

(defun execute-extended-command-other-tab
    (prefixarg &optional command-name typed)
  "Execute `execute-extended-command' in a new tab."
  (interactive
   (let ((execute-extended-command--last-typed nil))
     (list current-prefix-arg
           (read-extended-command))))
  (display-buffer-in-new-tab (current-buffer) nil)
  (with-suppressed-warnings ((interactive-only execute-extended-command))
    (execute-extended-command prefixarg command-name typed)))

(keymap-global-set "C-x 4 x" #'execute-extended-command-other-window)
(keymap-global-set "C-x t x" #'execute-extended-command-other-tab)

(defun scratch-buffer-other-window ()
  (interactive)
  (switch-to-buffer-other-window (get-scratch-buffer-create)))

(defun scratch-buffer-other-tab ()
  (interactive)
  (switch-to-buffer-other-tab (get-scratch-buffer-create)))

(keymap-global-set "C-x 4 B" 'scratch-buffer-other-window)
(keymap-global-set "C-x t B" 'scratch-buffer-other-tab)

(use-package expreg
  :bind (:map meow-normal-state-keymap
         ("o" . expreg-expand)
         ("z" . custom/meow-expreg-contract))
  :config
  (remove-hook 'expreg-functions #'expreg--word)
  (remove-hook 'expreg-functions #'expreg--subword)
  (add-hook 'text-mode-hook
            (lambda () (add-hook 'expreg-functions
                                 #'expreg--sentence -100 t)))
  (define-advice expreg-expand (:after nil dont-exchange-dwim)
    "Don't exchange point and mark if it can't expand more"
    (unless (= (expreg--current-depth) 0)
      (exchange-point-and-mark)))

  (defvar custom/meow-expreg-action nil
    "What was the last action done by `custom/meow-expreg-contract'.
If the value is `meow' then it did `meow-pop-selection'.
If the value is `expreg' then it did `expreg-contract'.")

  (defun custom/meow-expreg-contract ()
    "Pop meow's selection if the last action was related to it or
contract the expasion done by expreg if the last action was related to
it."
    (interactive)
    (cond ((memq last-command '(meow-line
                                meow-inner-of-thing
                                meow-bounds-of-thing
                                meow-beginning-of-thing
                                meow-end-of-thing
                                meow-till
                                meow-find
                                meow-next-word
                                meow-back-word
                                meow-mark-word
                                meow-mark-symbol
                                meow-expand-0
                                meow-expand-1
                                meow-expand-2
                                meow-expand-3
                                meow-expand-4
                                meow-expand-5
                                meow-expand-6
                                meow-expand-7
                                meow-expand-8
                                meow-expand-9))
           (meow-pop-selection)
           (setq custom/meow-expreg-action 'meow))

          ((memq last-command '(expreg-expand expreg-contract))
           (expreg-contract)
           (setq custom/meow-expreg-action 'expreg))

          (t (if (eq custom/meow-expreg-action 'meow)
                 (progn (meow-pop-selection)
                        (setq custom/meow-expreg-action 'meow))
               (expreg-contract)
               (setq custom/meow-expreg-action 'expreg))))))

(use-package surround
  :defer nil
  :after meow
  :config
  (keymap-set meow-normal-state-keymap "S" surround-keymap)
  (keymap-set surround-keymap "i" #'surround-insert)
  (keymap-set surround-keymap "m" #'surround-mark)
  (keymap-set surround-keymap "R" #'raise-sexp)
  (keymap-unset surround-keymap "s" t)
  ;; with this, I don't need to press i to be able to insert pairs
  ;; lexical binding needs to be turned on for this to work
  (dolist (pair surround-pairs)
    (let ((left  (car pair))
          (right (cdr pair)))
      (keymap-set surround-keymap left
                  (cons (concat "insert-" left)
                        (lambda () (interactive)
                          (surround-insert left))))
      (unless (string= left right)
        (keymap-set surround-keymap right
                    (cons (concat "insert-" right)
                          (lambda () (interactive)
                            (surround-insert right))))))))

(defvar non-breaking-space-insertion-amount 0
  "The amount of times a non-breaking-space was accidentally inserted.")

(defun custom/non-breaking-space-insertion-notifier (&optional arg)
  "Notify how many times the non-breaking space was accidentally inserted.
With ARG being non-nil, insert the non-breaking space."
  (interactive "P")
  (if arg
      (insert " ")
    (incf non-breaking-space-insertion-amount)
    (message "You accidentally hit the non-breaking space %s %s."
             non-breaking-space-insertion-amount
             (if (> non-breaking-space-insertion-amount 1)
                 "times"
               "time"))
    (insert " ")))

(keymap-global-set " " #'custom/non-breaking-space-insertion-notifier)

(use-package abbrev
  :ensure nil
  :hook (text-mode . abbrev-mode) ; `text-mode' is a parent of `org-mode'
  :bind ("C-x \"" . unexpand-abbrev)
  :config
  (if on-termux-p
      (setq abbrev-file-name
            "~/storage/shared/Sync/backup/abbrev_defs.el")
    (setq abbrev-file-name "~/Sync/backup/abbrev_defs.el")))

(use-package recentf
  :hook ((after-init . recentf-mode)
         (kill-emacs . #'recentf-save-list))
  :bind (("C-c f r" . recentf-open))
  :custom
  (recentf-save-file (expand-file-name-user-share "recentf")) ; location of the file
  (recentf-max-saved-items nil)) ; infinite amount of entries in recentf file

(use-package saveplace
  :hook (after-init . save-place-mode)
  :custom (save-place-limit nil))

(use-package shr
  :custom
  (shr-fill-text nil)
  (shr-max-width nil)
  (shr-bullet "• ")
  (shr-sliced-image-height 0.33))
  :config
  (defun custom/shr-italicize-blockqoute (dom)
    (let ((start (point)))
      (shr-tag-blockquote dom)
      (add-face-text-property start (point) '(:slant italic))))

  (add-to-list 'shr-external-rendering-functions
               '(blockquote . custom/shr-italicize-blockqoute))

  (defun custom/shr-render-hr (_dom)
    (shr-ensure-newline)
    (let ((start (point)))
      (insert " ")
      (let ((ov (make-overlay start (point))))
        (overlay-put ov 'evaporate t)
        (overlay-put ov 'face '(:strike-through t))
        ;; Stretch the single space to the right edge instead of
        ;; inserting many spaces.
        (overlay-put ov 'display '(space :align-to (- right-fringe 2))))
      (insert "\n")))

  (add-to-list 'shr-external-rendering-functions
               '(hr . custom/shr-render-hr)))

(use-package shr-tag-pre-highlight
  :after shr
  :demand
  :config
  (add-to-list 'shr-external-rendering-functions
               '(pre . shr-tag-pre-highlight)))

(use-package eww
  :hook (eww-mode . (lambda ()
                      (setq-local imenu-create-index-function
                                  #'custom/shr-imenu-create-index)))
  :preface
  (defun custom/shr-imenu-create-index ()
    "Create an imenu index of headings for shr related buffers.
The index is built by looking at the `outline-level' text property
on headings. Headings are structured hierarchically with their
parents joined by \"/\" while preserving their text properties.
This function should work in EWW and Elfeed entry buffers."
    (save-excursion
      (goto-char (point-min))
      (let (index-list active-path)
        (while-let ((match (text-property-search-forward 'outline-level)))
          (let* ((level (prop-match-value match))
                 (beg (prop-match-beginning match))
                 (end (prop-match-end match))
                 (heading-text (buffer-substring beg end))
                 ;; Keep only parent headings from active-path (whose
                 ;; level < current level)
                 (parents (let (acc)
                            (dolist (cell active-path)
                              (when (< (car cell) level)
                                (push cell acc)))
                            (nreverse acc))))
            ;; Construct the full hierarchical path string, keeping text
            ;; properties
            (let ((full-name
                   (mapconcat #'cdr (append parents (list (cons
                                                           level
                                                           heading-text)))
                              "/")))
              (push (cons full-name beg) index-list)
              ;; Update active-path to include current heading
              (setq active-path (append parents (list
                                                 (cons level
                                                       heading-text)))))))
        (nreverse index-list))))
  :custom
  (eww-auto-rename-buffer 'title)
  (url-privacy-level '(email lastloc))
  (eww-use-external-browser-for-content-type "\\`\\(video/\\|audio\\)")
  :bind (:map eww-mode-map
         ("C-c C-n" . outline-next-heading)
         ("C-c C-p" . outline-previous-heading)))

(use-package display-line-numbers
  :hook (prog-mode . display-line-numbers-mode)
  :custom (display-line-numbers-type 'relative))

(use-package project
  :custom
  (project-list-file
   (expand-file-name-user-share "projects"))
  (project-switch-use-entire-map t)
  (project-vc-extra-root-markers '(".project")))

(use-package tab-bar
  :init
  (tab-bar-mode 1)
  ;; (advice-add #'tab-new
  ;;             :after
  ;;             (lambda (&rest _) (when (yes-or-no-p "Rename tab? ")
  ;;                                 (call-interactively #'tab-rename))))
  :custom-face
  (tab-bar-tab ((nil (:inherit 'highlight :background unspecified
                      :foreground unspecified))))
  :bind ("C-x t k" . other-tab-prefix)
  :custom
  (tab-bar-show 1)                     ;; hide bar if <= 1 tabs open
  (tab-bar-close-button-show nil)      ;; hide tab close / X button
  (tab-bar-new-button-show nil)        ;; hide tab new / + button
  (tab-bar-tab-hints t)                ;; show tab numbers
  (tab-bar-auto-width-max nil))

(use-package ibuffer
  :bind ("C-x C-b" . ibuffer)
  :custom
  (ibuffer-default-sorting-mode 'filename/process)
  (ibuffer-human-readable-size t))

(use-package ibuffer-project
  :hook (ibuffer-mode . (lambda ()
                          (setq ibuffer-filter-groups
                                (ibuffer-project-generate-filter-groups))))
  :config
  (setq ibuffer-project-root-functions
        (remove '(identity . "Directory") ibuffer-project-root-functions)))

(use-package hl-line
  :hook (after-init . global-hl-line-mode)
  :config
  (define-advice face-at-point (:around (orig-fun &rest args)
                                disable-hl-line-mode)
    "Disable `hl-line-mode' temporarily if it's non-nil."
    (cond
     (global-hl-line-mode
      (progn
        (global-hl-line-mode -1)
        (prog1 (apply orig-fun args)
          (global-hl-line-mode 1))))
     (hl-line-mode
      (progn
        (hl-line-mode -1)
        (prog1 (apply orig-fun args)
          (hl-line-mode 1))))
     (t (apply orig-fun args))))

  ;; https://fediscience.org/@ericsfraga/116279043710841253
  (defun custom/get-visual-line-range ()
    "Identify current visual line (for highlighting mostly).

Use the visual line functions to define the range in the buffer
that should be highlighted when `hl-line-mode' is enabled. By
default, the whole line in the file is highlighted."
    (let (b e)
      (save-excursion
        (beginning-of-visual-line)
        (setq b (point))
        (end-of-visual-line)
        (setq e (point)))
      (cons b e)))
  (setq-default hl-line-range-function #'custom/get-visual-line-range))

(use-package electric
  :hook (prog-mode . electric-indent-local-mode)
  :custom
  (electric-indent-actions '(yank)) ; pasted text will be immediately
                                    ; indented
  :config
  ;; electric-indent-mode is on by default which may be funky in
  ;; non-programming buffers
  (electric-indent-mode -1)
  (electric-pair-mode 1))

(use-package comint
  :ensure nil
  :custom
  (comint-prompt-read-only t)
  (comint-buffer-maximum-size nil)
  (ansi-color-for-comint-mode t)
  (comint-pager "cat")
  :config
  (setq-default comint-scroll-to-bottom-on-input 'this)
  (setenv "MANPAGER" "cat"))

(use-package isearch
  :ensure nil
  :custom
  (isearch-repeat-on-direction-change t)
  (isearch-lazy-count t)
  :bind (:map isearch-mode-map
         ("C-g" . isearch-cancel))) ; instead of `isearch-abort'

(use-package ediff
  :custom
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-keep-variants nil)
  (ediff-make-buffers-readonly-at-startup nil)
  (ediff-show-clashes-only t))

(use-package autorevert
  :init (global-auto-revert-mode 1)
  :custom
  (auto-revert-avoid-polling t)
  (global-auto-revert-non-file-buffers t) ; refreshing buffers without
                                          ; file associated with them
  (auto-revert-check-vc-info t)
  (auto-revert-interval 1))

(use-package enlight
  :hook (enlight-mode . (lambda () (with-current-buffer "*enlight*"
                                     (emacs-lock-mode 'kill))))
  :custom
  (initial-buffer-choice #'enlight)
  (tab-bar-new-tab-choice #'enlight) ;; buffer to show in new tabs
  :config
  (require 'enlight-menu)
  (defun custom/enlight-content ()
    (concat
     (propertize (enlight-center-string
                  enlight-width "Welcome to the Church of Emacs")
                 'face 'enlight-menu-section)
     "\n"
     (enlight-center-string
      enlight-width
      (concat "Startup time: " (emacs-init-time)))
     "\n"
     (enlight-menu
      `(("Org Mode"
         ("Org-Agenda (current day)" (org-agenda nil "a") "a")
         ("Org-Agenda (all ideas)" (org-todo-list "IDEA") "i")
         ("Org-Roam notes" org-roam-node-find "n")
         ("Org-Roam today daily" org-roam-dailies-goto-today "d"))
        ("Other"
         ("Projects" project-switch-project "p"))
        ("Recent files"
         ,@(cl-loop for i from 0 to 4
            with file = (recentf-elements 5)
            collect `(,(let ((string (nth i file)))
                        (if (>= (length string) fill-column)
                            (truncate-string-to-width string fill-column
                             0 nil "...")
                          string))
                      (find-file ,(nth i file))
                      ,(number-to-string (1+ i)))))
        ("Things to remember"
         ("Instead of holding h/l, use letter finding keybindings")
         ("Use t in embark to open directory in vterm")
         ("Use registers for keyboard macros")
         ("Use k in dired to remove a line")
         ("Use C-c c k to kill current compilation")
         ("Use align-regexp for aligning things"))))))
  (setq enlight-content (custom/enlight-content))
  (define-advice enlight (:before (&rest args) update-englight-content)
    "Update `enlight-content'"
    (enlight--update 'enlight-content (custom/enlight-content))))

(use-package ligature
  :unless on-termux-p
  :hook (prog-mode . ligature-mode)
  :config
  (ligature-set-ligatures 't '("www"))
  ;; Enable ligatures in programming modes
  (ligature-set-ligatures
   'prog-mode
   '("--" "---" "==" "===" "!="
     "!==" "=!=" "=:=" "=/=" "<=" ">=" "&&" "&&&" "&=" "++" "+++" "***"
     ";;" "!!" "??" "???" "?:" "?." "?=" "<:" ":<" ":>" ">:" "<:<" "<>"
     "<<<" ">>>" "<<" ">>" "||" "-|" "_|_" "|-" "||-" "|=" "||=" "##"
     "###" "####" "#{" "#[" "]#" "#(" "#?" "#_" "#_(" "#:" "#!" "#=" "^="
     "<$>" "<$" "$>" "<+>" "<+" "+>" "<*>" "<*" "*>" "</" "</>" "/>"
     "<!--" "<#--" "-->" "->" "->>" "<<-" "<-" "<=<" "=<<" "<<=" "<=="
     "<=>" "<==>" "==>" "=>" "=>>" ">=>" ">>=" ">>-" ">-" "-<" "-<<"
     ">->" "<-<" "<-|" "<=|" "|=>" "|->" "<->" "<~~" "<~" "<~>" "~~"
     "~~>" "~>" "~-" "-~" "~@" "[||]" "|]" "[|" "|}" "{|" "[<" ">]" "|>"
     "<|" "||>" "<||" "|||>" "<|||" "<|>" "..." ".." ".=" "..<" ".?" "::"
     ":::" ":=" "::=" ":?" ":?>" "//" "///" "/*" "*/" "/=" "//=" "/=="
     "@_" "__" "???" "<:<" ";;;")))

(use-package hl-todo
  :hook ((org-mode prog-mode) . hl-todo-mode)
  :custom
  (hl-todo-highlight-punctuation ":")
  (hl-todo-keyword-faces
   `(("TODO"       warning bold)
     ("FIXME"      error bold)
     ("HACK"       font-lock-constant-face bold)
     ("REVIEW"     font-lock-keyword-face bold)
     ("NOTE"       success bold)
     ("DEPRECATED" font-lock-doc-face bold))))

(use-package nerd-icons
  :config
  (add-to-list 'nerd-icons-mode-icon-alist
               '(lisp-data-mode nerd-icons-sucicon
                                "nf-custom-scheme"
                                :face nerd-icons-orange))
  (add-to-list 'nerd-icons-extension-icon-alist
               '("rasi" nerd-icons-codicon "nf-cod-settings"
                 :face nerd-icons-dorange))
  (add-to-list 'nerd-icons-extension-icon-alist
               '("asc" nerd-icons-octicon "nf-oct-key"
                 :face nerd-icons-lblue))
  ;; (add-to-list 'nerd-icons-regexp-icon-alist
  ;;              '(".*" nerd-icons-octicon "nf-oct-file_binary"
  ;;                :face nerd-icons-dsilver) t)
  (add-to-list 'nerd-icons-regexp-icon-alist
               '("config$" nerd-icons-codicon "nf-cod-settings"
                 :face nerd-icons-dorange))
  (add-to-list 'nerd-icons-regexp-icon-alist
               '("rc$" nerd-icons-codicon "nf-cod-settings"
                 :face nerd-icons-dorange))
  (setf (alist-get 'eww-mode nerd-icons-mode-icon-alist)
        '(nerd-icons-mdicon "nf-md-web" :face nerd-icons-red)))

(use-package nerd-icons-multimodal
  :vc (:url "https://github.com/abougouffa/nerd-icons-multimodal")
  :init
  (global-nerd-icons-multimodal-mode 1)
  (define-advice wdired-change-to-wdired-mode
      (:before nil nerd-icons-multimodal-disable)
    (if nerd-icons-multimodal-mode
        (nerd-icons-multimodal-mode -1))
    (revert-buffer))
  (dolist (func '(wdired-finish-edit
                  wdired-exit
                  wdired-abort-changes))
    (advice-add func :after
                (lambda ()
                  (unless nerd-icons-multimodal-mode
                    (nerd-icons-multimodal-mode 1))
                  (revert-buffer)))))

(use-package nerd-icons-ibuffer
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

(use-package nerd-icons-completion
  :hook (marginalia-mode . #'nerd-icons-completion-marginalia-setup))

(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :custom
  (doom-modeline-battery t)
  (doom-modeline-buffer-encoding 'nondefault))

(column-number-mode 1)   ; Column number in modeline
(display-battery-mode 1) ; Setting battery percentage in modeline

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode)
  :custom (rainbow-delimiters-max-face-count 5))

(use-package colorful-mode
  :hook ((after-init . global-colorful-mode)
         (prog-mode . colorful-mode))
  :custom (global-colorful-modes
           ;; I don't include `prog-mode' here as I add the mode to the
           ;; `prog-mode-hook' and there are config modes that also run
           ;; this hook but are not derived from `prog-mode'
           '(help-mode fundamental-mode (not special-mode)))
  ;; the default box around the colors causes line to be slightly
  ;; misaligned
  :custom-face (colorful-base ((nil (:box nil)))))

(setq modus-ewal-theme-install-dir
      (when (file-exists-p "~/Projects/modus-ewal-theme/")
        "~/Projects/modus-ewal-theme/"))

(if on-termux-p
    (load-theme 'modus-vivendi t)
  (use-package modus-ewal-theme
    :demand
    :load-path modus-ewal-theme-install-dir
    :init
    (when modus-ewal-theme-install-dir
      (unless (package-installed-p 'modus-themes)
        (package-install 'modus-themes))
      (unless (package-installed-p 'ewal)
        (package-install 'ewal)))
    :config
    (unless (daemonp)
      (load-theme 'modus-ewal t))
    ;; defun will return the function, hence I have the defun in add-hook
    (add-hook 'server-after-make-frame-hook
              (defun custom/modus-ewal-theme-load-once ()
                (and (not (member 'modus-ewal custom-enabled-themes))
                     (load-theme 'modus-ewal t))
                ;; it only needs to be run once, so I remove it
                (remove-hook 'server-after-make-frame-hook
                             #'custom/modus-ewal-theme-load-once)))

    (add-hook 'enable-theme-functions
              (lambda (&rest _)
                (set-face-attribute
                 'modus-themes-button nil
                 :inherit nil)
                ;; A bunch of heading faces will inherit these faces.
                ;; Increasing the size of these will affect other
                ;; heading faces
                (dolist (face '(modus-themes-heading-0
                                modus-themes-heading-1
                                modus-themes-heading-2
                                modus-themes-heading-3
                                modus-themes-heading-4
                                modus-themes-heading-5
                                modus-themes-heading-6
                                modus-themes-heading-7
                                modus-themes-heading-8))
                  (set-face-attribute face nil :height 1.2))))))

(add-to-list 'default-frame-alist '(alpha-background . 95))

(use-package corfu
  :init (global-corfu-mode t)
  :hook ((corfu-mode . corfu-popupinfo-mode)
         (corfu-mode . corfu-echo-mode)
         ;; (org-mode . (lambda () (setq-local corfu-auto t)))
         ;; ((prog-mode ielm-mode org-mode) .
         ;;  (lambda () (setq-local corfu-auto t)))
         )
  :custom
  ;; (corfu-auto t)
  ;; (corfu-auto-prefix 1)
  (corfu-popupinfo-delay nil)
  (corfu-quit-no-match t)
  (global-corfu-minibuffer nil)
  (tab-always-indent 'complete)
  :bind (:map corfu-map
              ("C-j" . corfu-next)
              ("C-k" . corfu-previous)
              ("C-l" . corfu-insert)
              ("<escape>" . corfu-quit)
              ("SPC" . corfu-insert-separator)))

(use-package nerd-icons-corfu
  :hook (corfu-mode . nerd-icons-corfu-setup)
  :preface
  (defun nerd-icons-corfu-setup ()
    (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter)))

(use-package cape
  :init
  ;; The order of the functions matters, the
  ;; first function returning a result wins.  Note that the list of buffer-local
  ;; completion functions takes precedence over the global list.
  (add-hook 'completion-at-point-functions #'cape-elisp-block)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  :custom
  (cape-dabbrev-buffer-function #'cape-text-buffers))

(use-package completion-preview
  :hook (after-init . global-completion-preview-mode)
  :bind (:map completion-preview-active-mode-map
         ("<tab>" . completion-preview-insert))
  :config
  (add-to-list 'completion-preview-commands 'org-self-insert-command)
  (add-to-list 'completion-preview-commands 'org-delete-backward-char))

(use-package vertico
  :init
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)
  :hook (after-init . vertico-mode)
  :bind (:map vertico-map
         ("C-j" . vertico-next)
         ("C-k" . vertico-previous)
         ("C-l" . vertico-exit))
  :custom
  (enable-recursive-minibuffers t)
  ;; `recentf-open' will not have sorted entries
  (vertico-multiform-commands
   '((recentf-open (vertico-sort-function . nil))))
  :config
  (vertico-mode)
  (vertico-mouse-mode t)
  (vertico-multiform-mode))

(use-package vertico-directory
  :after vertico
  :ensure nil
  ;; More convenient directory navigation commands
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("C-l" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word)
              ("C-M-<backspace>" . vertico-directory-up))
  ;; Tidy shadowed file names
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package consult
  :init
  ;; Use `consult-completion-in-region' if Vertico is enabled.
  ;; Otherwise use the default `completion--in-region' function.
  (setq-default completion-in-region-function
                (lambda (&rest args)
                  (apply (if vertico-mode
                             #'consult-completion-in-region
                           #'completion--in-region)
                         args)))
  :bind
  (([remap goto-line] . consult-goto-line)
   ([remap imenu] . consult-imenu)
   ([remap switch-to-buffer] . consult-buffer)
   ([remap project-find-file] . consult-project-buffer)
   ([remap switch-to-buffer-other-window] . consult-buffer-other-window)
   ([remap switch-to-buffer-other-frame] . consult-buffer-other-frame)
   ([remap switch-to-buffer-other-tab] . consult-buffer-other-tab)
   ("M-P" . consult-history)
   ([remap comint-history-isearch-backward-regexp] . consult-history)
   ([remap previous-matching-history-element] . consult-history)
   ([remap eshell-isearch-backward-regexp] . consult-history)
   ([remap yank-pop] . consult-yank-pop)
   ("M-s l" . consult-line)
   ("M-s g" . consult-ripgrep))
  ;; ([remap project-find-regexp] . consult-project-grep))
  :custom
  (consult-async-min-input 0)
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :config
  ;; no org file preview as loading org mode takes few seconds
  (add-to-list 'consult-preview-excluded-files "\\.org\\'")
  ;; adding project source
  (add-to-list 'consult-buffer-sources 'consult-source-project-buffer)
  ;; (meow-normal-define-key '("P" . consult-yank-from-kill-ring))
  (setq consult-source-project-root
        `(:name     "Project Root"
          :narrow   ?r
          :category file
          :face     consult-file
          :history  file-name-history
          :action   ,(lambda (root)
                       (let ((default-directory root))
                        (project-find-file)))
          :items    ,#'consult--project-known-roots))

  (defun consult-project-grep ()
    "Run `consult-grep' in current project or prompted one."
    (interactive)
    (if-let* ((current-project (project-current)))
        (consult-grep (project-root current-project))
      (let ((project-current-directory-override
             (funcall project-prompter)))
        (consult-grep project-current-directory-override))))

  (keymap-set project-prefix-map "f" #'consult-project-buffer)
  (keymap-set project-prefix-map "g" #'consult-project-grep)

  ;; Making project buffer strings to be relative to the project root. It
  ;; lets me match against directory names without typing the
  ;; annotation dispatcher.
  (consult-customize
   consult-source-project-buffer
   :items (lambda ()
            (when-let* ((root (consult--project-root)))
              (consult--buffer-query :sort 'visibility
                                     :directory root
                                     :as
                                     (lambda (buffer)
                                       (cons (if (buffer-file-name buffer)
                                                 (file-relative-name
                                                  (buffer-file-name buffer)
                                                  root)
                                               (buffer-name buffer))
                                             buffer))))))

  ;; Making a new project file source actually gets all the files as the
  ;; default source only looks for the files present in `recentf-list'.
  (defvar custom/consult-source-project-file
    `(:name     "Project File"
      :narrow   ?f
      :category file
      :face     consult-file
      :history  file-name-history
      :state    ,#'consult--file-state
      :sort nil
      :new
      ,(lambda (file)
         (consult--file-action
          (expand-file-name file (consult--project-root))))
      :enabled
      ,(lambda ()
         (and consult-project-function))
      :items
      ,(lambda ()
         (when-let* ((root (consult--project-root))
                     (project (project-current nil root)))
          (mapcar (lambda (file)
                    (cons (file-relative-name file root) file))
           (project-files project)))))
    "Project file source for consult that shows all the files.")

  (defvar custom/consult-source-project-directory
    `(:name     "Project Directory"
      :narrow   ?d
      :category file
      :face     consult-file
      :history  file-name-history
      :state    ,#'consult--file-state
      :sort nil
      :new
      ,(lambda (file)
         (consult--file-action
          (expand-file-name file (consult--project-root))))
      :enabled
      ,(lambda ()
         (and consult-project-function))
      :items
      ,(lambda ()
         (when-let* ((root (consult--project-root))
                     (project (project-current nil root))
                     (directories (delete-dups
                                   (mapcar #'file-name-directory
                                    (project-files project)))))
          (mapcar (lambda (file)
                    (cons (file-relative-name file root) file))
           directories)))))

  ;; making the project roots source invoke `consult-project-buffer'
  (consult-customize
   consult-source-project-root
   :action
   (lambda (root)
     (let ((default-directory root))
       (let ((consult-project-function (lambda (_prompt) root)))
         (consult-buffer consult-project-buffer-sources)))))

  (setq consult-project-buffer-sources
        '(consult-source-project-buffer
          custom/consult-source-project-file
          custom/consult-source-project-directory
          consult-source-project-root)))

(use-package consult-imenu
  :ensure nil
  :after consult
  :config
  ;; adding narrowing that `emacs-lisp-mode' has in imenu to other
  ;; progamming modes
  (add-to-list 'consult-imenu-config
               '(prog-mode
                 :toplevel "Functions"
                 :types
                 ((?f "Functions" font-lock-function-name-face)
                  (?m "Macros" font-lock-function-name-face)
                  (?p "Packages" font-lock-constant-face)
                  (?t "Types" font-lock-type-face)
                  (?v "Variables" font-lock-variable-name-face))))
  ;; that may cause some colliding like in json mode
  (add-to-list 'consult-imenu-config '(json-ts-mode :types nil)))

;; once org loads, org files will be previewable
(use-package org
  :after consult
  :config
  (setq consult-preview-excluded-files
        (remove "\\.org\\'" consult-preview-excluded-files)))

(use-package outline
  :bind
  (:map outline-mode-map
   ([remap imenu] . consult-outline)))

(use-package marginalia
  :after vertico
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :init (marginalia-mode))

(use-package orderless
  :after vertico
  :init
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (setq orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles orderless partial-completion)))))

(use-package prescient
  :custom
  (prescient-filter-method nil)
  (prescient-save-file (expand-file-name-user-share
                        "prescient-save.el"))
  (prescient-history-length most-positive-fixnum)
  :config
  (prescient-persist-mode 1)
  (with-eval-after-load 'completion-preview
    (setq-default completion-preview-sort-function #'prescient-sort)
    (define-advice completion-preview-insert
        (:before (&rest _) add-to-prescient-history)
      "Add the about to be inserted candidate to `prescient--history'."
      (let* ((pre (completion-preview--get 'completion-preview-base))
             (com (completion-preview--get 'completion-preview-common))
             (ind (completion-preview--get 'completion-preview-index))
             (all (completion-preview--get 'completion-preview-suffixes))
             (str (concat pre com (nth ind all))))
        (prescient-remember (substring-no-properties str))))))

(use-package vertico-prescient
  :hook (vertico-mode . vertico-prescient-mode)
  :custom
  (vertico-prescient-enable-filtering nil))

(use-package corfu-prescient
  :hook (corfu-mode . corfu-prescient-mode)
  :custom
  (corfu-prescient-enable-filtering nil))

(use-package savehist
  :init (savehist-mode t)
  :custom
  (savehist-file (expand-file-name-user-share "history"))
  :config
  (setq savehist-additional-variables
        (append savehist-additional-variables
                '(comint-input-ring search-ring regexp-search-ring
                  kill-ring)))
  ;; kill-ring has text properties which can make the savehist file big,
  ;; this code will clean the kill-ring of text properties
  (add-hook 'savehist-save-hook
            (lambda ()
              (setq kill-ring
                    (mapcar #'substring-no-properties
                            (cl-remove-if-not #'stringp kill-ring))))))

(setq completion-ignore-case t)
(setq read-buffer-completion-ignore-case t)
(setq-default case-fold-search t)   ; For general regexp
(setq read-file-name-completion-ignore-case t)
(setq minibuffer-history-case-insensitive-variables t)

(use-package dired
  :ensure nil
  :hook (dired-mode . dired-hide-details-mode)
  :bind (:map dired-mode-map
         ("b" . dired-up-directory)
         ("F" . dired-do-du))
  :custom
  (insert-directory-program "ls")
  (dired-listing-switches "-lvXAh --group-directories-first")
  (dired-switches-in-mode-line 0)
  (dired-kill-when-opening-new-dired-buffer t)
  (image-dired-dir (expand-file-name-user-share "image-dired"))
  (dired-auto-revert-buffer #'dired-directory-changed-p)
  (dired-hide-details-hide-symlink-targets nil)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  (dired-vc-rename-file t)
  (dired-guess-shell-alist-user
   '((".*" "xdg-open")))
  (dired-dwim-target t)
  :config
  (defun dired-do-du (files)
    "Return file size of current or marked FILES file using du."
    (interactive (list (dired-get-marked-files t)))
    (let ((command-output
           (if (length> files 1)
               (shell-command-to-string (format "du -c -h -s -L %s"
                                                (mapconcat
                                                 #'shell-quote-argument
                                                 files " ")))
             (shell-command-to-string (format "du -h -s -L %s"
                                              (shell-quote-argument
                                               (car files)))))))

      (message (string-trim-right command-output "\n"))
      (dired-post-do-command)))

  (when on-termux-p
    (define-advice dired-do-open (:around (old-fun &rest args)
                                  termux-setup)
      "Open the files when running in Termux (by default it doesn't work)."
      (if (getenv "TERMUX_VERSION")
          (let ((files (if (mouse-event-p last-nonmenu-event)
                           (save-excursion
                             (mouse-set-point last-nonmenu-event)
                             (dired-get-marked-files nil args))
                         (dired-get-marked-files nil args))))
            (dolist (file files)
              (call-process shell-command-guess-open nil 0 nil file)))
        (apply old-fun args)))))

(use-package diredfl
  :after dired
  :hook (dired-mode . diredfl-mode)
  :config
  (set-face-attribute 'diredfl-dir-name nil :bold t)
  (add-to-list 'diredfl-compressed-extensions ".chd"))

(use-package wdired
  :custom
  (wdired-allow-to-change-permissions t))

(use-package emacs
  :bind
  ("C-h C-." . describe-at-point-better)
  ("C-h '" . describe-face)
  :config
  (defun describe-at-point-better ()
    "Improved version of `describe-at-point'.
Handles symbols that start or end with a single quote (') correctly."
    (interactive)
    (if-let* ((sym (thing-at-point 'symbol t)))
        (let ((sym (cond
                    ((char-equal ?' (aref sym 0)) ; Starts with '
                     (substring sym 1)) ; Remove leading '
                    ((char-equal ?' (aref sym (1- (length sym)))) ; Ends with '
                     (substring sym 0 -1)) ; Remove trailing '
                    ;; is in org mode and is surrounded by = or ~
                    ((and (or (eq major-mode 'org-mode)
                              (eq major-mode 'org-agenda-mode))
                          (or (and (char-equal ?= (aref sym 0))
                                   (char-equal
                                    ?= (aref sym (1- (length sym)))))
                              (and (char-equal ?~ (aref sym 0))
                                   (char-equal
                                    ?~ (aref sym (1- (length sym)))))))
                     (substring sym 1 -1))
                    (t sym)))) ; No changes needed
          (describe-symbol (intern sym)))
      (message "No symbol found at point!"))))

(use-package which-key
  :unless on-termux-p
  :defer 5
  :custom
  (which-key-side-window-location 'bottom)
  (which-key-sort-order #'which-key-key-order-alpha)
  (which-key-sort-uppercase-first nil)
  (which-key-add-column-padding 1)
  (which-key-max-display-columns nil)
  (which-key-min-display-lines 6)
  (which-key-max-description-length nil)
  (which-key-allow-imprecise-window-fit nil)
  (which-key-separator "  ")
  (which-key-idle-delay 0.5)
  :config
  (which-key-mode 1))

(defun shell-command-help (command)
  "Run a COMMAND with a \"--help\" argument."
  (interactive
   (list (let ((candidates
                (cl-sort (seq-filter (lambda (item)
                                       (not (or (equal item ".")
                                                (equal item ".."))))
                                     (mapcan #'directory-files
                                             (parse-colon-path
                                              (getenv "PATH"))))
                         (lambda (x y)
                           (string< (downcase x) (downcase y))))))
           (completing-read "Command: " candidates nil nil))))
  (shell-command (concat command " --help")))

(keymap-global-set "C-h !" #'shell-command-help)

(use-package elfeed
  :unless on-termux-p
  :hook ((elfeed-search-mode . hl-line-mode)
         (elfeed-show-mode .
                           (lambda ()
                             (setq-local imenu-create-index-function
                                         #'custom/shr-imenu-create-index)
                             (text-scale-set 3))))
  :custom
  (elfeed-use-curl t)
  ;; cache? directory
  (elfeed-db-directory
   (expand-file-name-user-share "elfeed"))
  (elfeed-search-filter "+unread")
  (elfeed-tree-filter "")
  :bind (:map elfeed-search-mode-map
         ("f" . elfeed-search-show-entry)
         :map elfeed-tree-mode-map
         ("u" . outline-up-heading)
         ("f" . outline-forward-same-level)
         ("b" . outline-backward-same-level)))

(use-package elfeed-protocol-freshrss
  :after elfeed
  :demand
  :custom
  (elfeed-protocol-enabled-protocols '(freshrss))
  :config
  (elfeed-protocol-enable)
  (elfeed-protocol-freshrss-register-protocol)
  (setq elfeed-feeds
        (let ((instance-url
               (url-generic-parse-url
                (funcall (plist-get
                          (car (auth-source-search
                                :host "freshrss-instance"))
                          :secret))))
              (login-info (car (auth-source-search :host
                                                   "freshrss-login"))))
          `((,(format "freshrss+https://%s@%s"
               (plist-get login-info :user)
               (url-host instance-url))
             :api-url ,(url-expand-file-name "api/greader.php"
                        instance-url)
             :password ,(plist-get login-info :secret)))))

  ;; not all feeds show up, here is code that AI came up with to fix it
  (defvar custom/elfeed-freshrss-page-size 10000)

  (defun custom/elfeed-freshrss--client-get-contents (auth newer-than url)
    (elfeed-protocol-freshrss--client-make-request
     "GET"
     (concat "/reader/api/0/stream/contents" (or url ""))
     t auth
     `((ot . ,newer-than)
       (r . n)
       (n . ,custom/elfeed-freshrss-page-size))
     nil))

  (advice-add 'elfeed-protocol-freshrss--client-get-contents
              :override #'custom/elfeed-freshrss--client-get-contents)

  ;; Backfill feeds that exist in FreshRSS but still have no entries in
  ;; elfeed.  This also handles feeds added to FreshRSS later.
  (defun custom/elfeed-freshrss--backfill-empty-feeds
      (orig host-url action start callback)
    (deferred:$
     (funcall orig host-url action start callback)
     (deferred:nextc
      it
      (lambda (_)
        (let* ((auth (elfeed-protocol-freshrss-auth host-url))
               (proto-id (plist-get auth :proto-id))
               (subfeeds (plist-get auth :subfeeds))
               (empty nil))
          (maphash
           (lambda (api-id url)
             (unless (elfeed-feed-entries
                      (elfeed-protocol-format-subfeed-id proto-id url))
               (push (concat "/" api-id) empty)))
           subfeeds)
          (when empty
            (elfeed-log 'info
                        "elfeed-protocol-freshrss: backfilling %d feed(s)"
                        (length empty))
            (deferred:parallel
             (mapcar (lambda (subfeed)
                       (elfeed-protocol-freshrss--sync-content
                        auth nil nil subfeed))
                     empty))))))))

  (advice-add 'elfeed-protocol-freshrss--do-update :around
              #'custom/elfeed-freshrss--backfill-empty-feeds)

  ;; run this function once to get all feeds, and then `elfeed-update'
  ;; will update all of them
  (defun custom/elfeed-freshrss-full-refresh ()
    "Reset the FreshRSS crawl mark and refetch the whole stream."
    (interactive)
    ;; `elfeed-protocol-set-db-feed-meta' uses `plist-put' on
    ;; `elfeed-db'.  If the DB has not been loaded yet, that turns
    ;; `elfeed-db' into a plist containing only :protocol-feeds and
    ;; discards the whole database when it is next saved.
    (unless (and (boundp 'elfeed-db) elfeed-db (plist-get elfeed-db :entries))
      (setq elfeed-db nil)
      (elfeed-db-load))
    (let* ((url (car (elfeed-protocol-feed-list)))
           (host-url (elfeed-protocol-url url))
           (proto-id (elfeed-protocol-id "freshrss" host-url)))
      (elfeed-protocol-set-db-feed-meta proto-id :last-crawl-time -1)
      (elfeed-update)))

  ;; Upstream swallows request errors here and returns nil.  The read-state
  ;; sync then treats nil as "no unread items on the server" and removes
  ;; `unread' from every local entry.  Let errors propagate instead.
  (defun custom/elfeed-freshrss--client-get-item-ids (auth include exclude)
    (cl-flet ((normalize (id)
                (cons (plist-get auth :host-url)
                      (elfeed-protocol-freshrss--client-qualify-item-id
                       (cdar id)))))
      (deferred:$
       (elfeed-protocol-freshrss--client-make-request
        "GET"
        "/reader/api/0/stream/items/ids"
        t
        auth
        `((s  . ,(or include elfeed-protocol-freshrss--greader-default-list))
          (xt . ,(or exclude ""))
          (r  . n)
          (n  . 10000))
        nil)
       (deferred:nextc
        it
        (lambda (result)
          (unless (assq 'itemRefs result)
            (error "elfeed-protocol-freshrss: itemRefs missing from response"))
          (mapcar #'normalize (alist-get 'itemRefs result)))))))

  (advice-add 'elfeed-protocol-freshrss--client-get-item-ids
              :override #'custom/elfeed-freshrss--client-get-item-ids))

(use-package embark
  :bind (("C-." . embark-act)
         ("C-;" . embark-dwim)
         (:map vertico-map (("C->" . embark-act-all))))
  :config
  (with-eval-after-load 'meow
    (meow-define-keys 'keypad
      '("C-." . embark-act)))

  (defun delete-file-or-directory (path)
    "Delete file or directory at PATH."
    (interactive "fFile: ")
    (when (yes-or-no-p (format "Delete %s" path))
      (if (file-directory-p path)
          (delete-directory path t)
        (delete-file path))))

  (defun embark-save-filename (file)
    "Save the filename of FILE to the kill ring.
If FILE is a directory, saves the path to the directory."
    (interactive "fFile: ")
    (kill-new (if (file-directory-p file)
                  (file-name-nondirectory (directory-file-name file))
                (file-name-nondirectory file))))

  (defun embark-save-absolute-path (file)
    "Save the absolute path to FILE to the kill ring."
    (interactive "fFile: ")
    (kill-new (expand-file-name file)))

  (defun embark-save-contents (file)
    "Save the contents of the FILE to the kill ring."
    (with-temp-buffer
      (insert-file-contents-literally file)
      (copy-region-as-kill (point-min) (point-max))))

  (defvar-keymap embark-file-save-map
    :doc "Keymap for different ways of saving files to the kill ring."
    :parent nil
    :prefix t
    "n" #'embark-save-filename
    "r" #'embark-save-relative-path
    "a" #'embark-save-absolute-path
    "c" #'embark-save-contents)

  (keymap-unset embark-file-map "W")
  (keymap-set embark-file-map "w" #'embark-file-save-map)

  (defun embark-insert-filename (file)
    "Insert the filename of FILE.
If FILE is a directory, inserts the last directory name."
    (interactive "fFile: ")
    (embark-insert
     (list (if (file-directory-p file)
               (file-name-nondirectory (directory-file-name file))
             (file-name-nondirectory file)))))

  (defun embark-insert-absolute-path (file)
    "Insert the absolute path to FILE."
    (interactive "fFile: ")
    (embark-insert (list (expand-file-name file))))

  (defvar-keymap embark-file-insert-map
    :doc "Keymap for different ways of inserting files."
    :parent nil
    :prefix t
    "n" #'embark-insert-filename
    "r" #'embark-insert-relative-path
    "a" #'embark-insert-absolute-path)

  (keymap-set embark-file-map "d" #'delete-file-or-directory)
  (keymap-set embark-file-map "i" #'embark-file-insert-map)
  (keymap-unset embark-file-map "I"))

(use-package embark-consult
  :after embark)

(use-package magit
  :custom
  (magit-display-buffer-function
   'magit-display-buffer-fullframe-status-topleft-v1)
  (magit-bury-buffer-function 'magit-restore-window-configuration)
  (magit-repository-directories '(("~/.dotfiles" . 0)
                                  ("~/Projects" . 1)))
  (magit-format-file-function #'magit-format-file-nerd-icons)
  (magit-clone-default-directory "~/Projects/")
  (magit-diff-refine-hunk t)
  :preface
  ;; magit binds m to project status command in `project-prefix-map' if
  ;; `magit-bind-magit-project-status' is non-nil but it happens after
  ;; both project and magit are loaded which is not instant
  ;; also, if I'm not in a project, a project prompt will show up
  ;; It doesn't work when you're already in a project.
  (define-advice magit-project-status (:around (orig-fun &rest args)
                                       project-prompt)
    "Choose a project if there's no current project."
    (unless (project-current)
      (let ((project-current-directory-override
             (funcall project-prompter)))
        (apply orig-fun args))))
  (keymap-set project-prefix-map "m" #'magit-project-status)
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands
                 '(magit-project-status "Magit") t)))

(use-package transient
  :custom
  (transient-show-during-minibuffer-read t)
  (transient-history-file
   (expand-file-name-user-share "transient/history.el"))
  (transient-levels-file
   (expand-file-name-user-share "transient/levels.el"))
  (transient-values-file
   (expand-file-name-user-share "transient/values.el"))
  :bind ("C-c w r" . window-resize-transient)
  :config
  (transient-define-prefix window-resize-transient ()
    "Transient for resizing windows."
    [["Change window"
      ("o" "Change window" other-window :transient t)]
     ["Expand"
      ("v" "Vertically" enlarge-window :transient t)
      ("h" "Horizontally" enlarge-window-horizontally :transient t)]
     ["Shrink"
      ("C-v" "Vertically" shrink-window :transient t)
      ("C-h" "Horizontally" shrink-window-horizontally :transient t)]
     ["Quit"
      ("q" "Quit" transient-quit-one)]]))

(use-package org
  :ensure nil
  :bind
  ("C-c n c" . org-capture)
  (:map org-mode-map
   ("C-x n t" . org-toggle-narrow-to-subtree)
   ([remap imenu] . consult-org-heading)
   ([remap org-emphasize] . custom/org-emphasize))
  ;; recalculating the calculations when pressing C-c C-c in a table
  :hook (org-ctrl-c-ctrl-c . (lambda ()
                               (when (org-at-table-p)
                                 (org-table-recalculate))))
  :custom-face
  (org-document-title ((nil (:height 1.7))))
  (org-list-dt ((nil (:weight bold))))
  (org-quote ((nil :slant italic)))
  (org-verse ((nil :slant italic)))
  :custom
  (org-M-RET-may-split-line nil)
  (org-blank-before-new-entry nil) ;; no blank lines when doing M-return
  (org-capture-templates
   '(("t" "Todo" entry (file "agenda/inbox.org")
      "* TODO %?\nSCHEDULED: %^t")
     ("a" "A heading" entry (file "agenda/inbox.org")
      "* %?")))
  (org-confirm-babel-evaluate nil)
  (org-cycle-separator-lines 0)
  (org-display-remote-inline-images 'download)
  (org-fontify-quote-and-verse-blocks t)
  (org-hide-emphasis-markers t)
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  (org-id-locations-file
   (expand-file-name-user-share "org/.org-id-locations"))
  (org-image-actual-width '(300 600))
  (org-indent-mode-turns-on-hiding-stars nil)
  (org-insert-heading-respect-content t)
  (org-link-file-path-type 'relative)
  (org-list-allow-alphabetical t)
  (org-log-done 'time)
  ;; time tamps from headers and etc. get put into :LOGBOOK: drawer
  (org-log-into-drawer t)
  (org-pretty-entities t)
  (org-return-follows-link t)
  (org-startup-folded t)
  (org-startup-indented t) ; use `org-indent-mode' at startup
  (org-startup-with-inline-images t)
  (org-support-shift-select t)
  (org-tags-column 0)
  (org-auto-align-tags nil)
  (org-todo-keywords
   '((sequence
      "TODO(t)"  ; A task that needs doing & is ready to do
      "PROJ(p)"  ; A project, which usually contains other tasks
      "LOOP(r)"  ; A recurring task
      "STRT(s)"  ; A task that is in progress
      "WAIT(w)"  ; Something external is holding up this task
      "HOLD(h)"  ; This task is paused/on hold because of me
      "IDEA(i)"  ; An unconfirmed and unapproved task or notion
      "|"
      "DONE(d)"  ; Task successfully completed
      "KILL(k)") ; Task was cancelled, aborted or is no longer applicable
     (sequence
      "[ ](T)"   ; A task that needs doing
      "[-](S)"   ; Task is in progress
      "[?](W)"   ; Task is being held up or paused
      "|"
      "[X](D)")  ; Task was completed
     (sequence
      "|"
      "OKAY(o)"
      "YES(y)"
      "NO(n)")))
  :config
  ;; opening video files from links in mpv
  (add-to-list 'org-file-apps '("\\.\\(mp4\\|mkv\\)$" . "mpv %s"))
  ;; unfolding header after `consult-org-heading'
  (advice-add 'consult-org-heading :after #'org-fold-show-entry)

  (defvar custom/org-emphasis-alist
    '((?b . "*")
      (?i . "/")
      (?u . "_")
      (?c . "~")
      (?v . "=")
      (?s . "+"))
    "Alist mapping keys to Org mode emphasis markers.
  b: bold, i: italic, u: underline, c: code, v: verbatim, s: strike-through.")

  (defun custom/org-emphasize (&optional char)
    "Insert or change an Org mode emphasis using mnemonic characters.
  If there is an active region, wrap or change its emphasis.
  If there is no region, wrap the word at point or insert marker pairs.
  CHAR selects the emphasis type:

    b   *bold*
    i   /italic/
    u   _underline_
    c   ~code~
    v   =verbatim=
    s   +strike-through+
    SPC remove emphasis"
    (interactive
     "cEmphasis [b]old [i]talic [u]nderline [c]ode [v]erbatim [s]trike SPC remove:")
    (let ((erc org-emphasis-regexp-components))
      (if (eq char ?\s)
          (let ((beg nil) (end nil))
            (if (org-region-active-p)
                (setq beg (region-beginning) end (region-end))
              (save-excursion
                (skip-chars-backward "[:alnum:]_")
                (setq beg (point))
                (skip-chars-forward "[:alnum:]_")
                (setq end (point))))
            (when (and beg end (> end beg))
              (let ((txt (buffer-substring-no-properties beg end)))
                (when (string-match "\\`([*/_~=+])\\(.+?\\)\\1\\'" txt)
                  (delete-region beg end)
                  (insert (match-string 2 txt))))))
        (if-let* ((marker (cdr (assq char custom/org-emphasis-alist))))
            (if (org-region-active-p)
                (let ((beg (region-beginning))
                      (end (copy-marker (region-end)))
                      (string (buffer-substring (region-beginning) (region-end))))
                  (while (and (> (length string) 1)
                              (equal (substring string 0 1) (substring string -1))
                              (assoc (substring string 0 1) org-emphasis-alist))
                    (setq string (substring string 1 -1)))
                  (delete-region beg end)
                  (unless (or (bolp)
                              (string-match (concat "[" (nth 0 erc) "\n]")
                                            (char-to-string (char-before (point)))))
                    (insert " "))
                  (insert marker string marker)
                  (unless (or (eobp)
                              (string-match (concat "[" (nth 1 erc) "\n]")
                                            (char-to-string (char-after (point)))))
                    (save-excursion (backward-char 1) (insert " "))))
              (if-let* ((bounds (bounds-of-thing-at-point 'word)))
                  (save-excursion
                    (goto-char (cdr bounds))
                    (unless (or (eobp)
                                (string-match (concat "[" (nth 1 erc) "\n]")
                                              (char-to-string (char-after (point)))))
                      (insert " "))
                    (insert marker)
                    (goto-char (car bounds))
                    (unless (or (bolp)
                                (string-match (concat "[" (nth 0 erc) "\n]")
                                              (char-to-string (char-before (point)))))
                      (insert " "))
                    (insert marker))
                (insert marker marker)
                (backward-char 1)))
          (user-error "No such emphasis type for character: %c" char))))))

;; it's for html source block syntax highlighting
(use-package htmlize)

(use-package org
  :custom
  (org-babel-load-languages '((emacs-lisp . t) (shell . t) (C . t)))
  (org-babel-default-header-args '((:session . "none")
                                   (:results . "replace")
                                   (:exports . "both")
                                   (:cache . "no")
                                   (:noweb . "no")
                                   (:hlines . "no")
                                   (:tangle . "no")))
  (org-src-content-indentation 0)
  (org-src-preserve-indentation t)
  (org-src-window-setup 'current-window)
  :config
  (advice-add 'org-edit-src-save :before #'whitespace-cleanup)
  ;; This changes the major mode to the tree-sitter one if it's
  ;; available. Probably the more intended way to achieve this would be
  ;; to customize `org-src-lang-modes' but that would require remapping
  ;; every major mode there to tree-sitter mode
  (define-advice org-src-get-lang-mode (:filter-return (mode)
                                        use-ts-mode)
    "Use tree-sitter mode if available."
    (pcase (assoc mode major-mode-remap-alist)
      (`(,mode . ,ts-mode) ts-mode)
      (_ mode))))

(use-package org
  :bind ([remap org-return] . custom/org-good-return)
  :config
  (defun custom/org-good-return ()
    "`org-return' that allows for following links in table."
    (interactive)
    (if (and (org-at-table-p) (org-in-regexp org-link-any-re 1))
        (org-open-at-point)
      (org-return))))

(use-package org
  :config
  (define-advice org-meta-return
      (:around (orig-fun &rest args) insert-dwim)
    "Depending on the context, insert things differently."
    (cond
     ((org-at-item-checkbox-p)
      (org-insert-todo-heading t))
     ((ignore-errors (org-entry-is-todo-p))
      (if (org-at-item-p)
          (apply orig-fun args)
        (org-insert-todo-heading t)))
     ;; we're in a list with ::
     ((ignore-errors (let* ((itemp (org-in-item-p))
                            (struct (save-excursion (goto-char itemp)
                                                    (org-list-struct)))
                            (prevs (org-list-prevs-alist struct))
                            (desc (eq (org-list-get-list-type
                                       itemp struct prevs)
                                      'descriptive)))
                       desc))
      ;; if current item has ::, use default function,
      ;; otherwise insert an item without ::
      (if-let* ((itemp (org-in-item-p))
                (struct (save-excursion (goto-char itemp)
                                        (org-list-struct)))
                (prevs (org-list-prevs-alist struct))
                (desc (nth 5 (seq-find (lambda (item)
                                         (eq itemp (car item)))
                                       struct))))
          (apply orig-fun args)
        (let* ((itemp (org-in-item-p))
               (pos (save-excursion (1+ (progn (end-of-line) (point)))))
               (struct (save-excursion (goto-char itemp)
                                       (org-list-struct)))
               (prevs (org-list-prevs-alist struct)))
          (org-list-insert-item pos struct prevs)
          (end-of-line))))
     (t (apply orig-fun args)))))

(use-package org
  :bind ("C-c n a" . org-agenda)
  :custom-face
  (org-agenda-date-today ((nil (:height 1.3))))
  (org-agenda-date-weekend-today ((nil (:height 1.3))))
  :custom
  (org-agenda-block-separator 8411)
  ;; (org-agenda-category-icon-alist
  ;;  `(("tech" (,(nerd-icons-mdicon "nf-md-laptop" :height 1.5))
  ;;     nil nil :ascent center)
  ;;    ("school" (,(nerd-icons-mdicon "nf-md-school" :height 1.5))
  ;;     nil nil :ascent center)
  ;;    ("personal" (,(nerd-icons-mdicon "nf-md-drama_masks" :height 1.5))
  ;;     nil nil :ascent center)
  ;;    ("content" (,(nerd-icons-faicon "nf-fae-popcorn" :height 1.5))
  ;;     nil nil :ascent center)))
  (org-agenda-columns-add-appointments-to-effort-sum t)
  (org-agenda-custom-commands
   '(("i" "Ideas" todo "IDEA")
     ("n" "Agenda and all TODOs"
      ((agenda "")
       (alltodo "")))))
  (org-agenda-default-appointment-duration 60)
  (org-agenda-files
   `(,(expand-file-name "agenda/agenda.org" org-roam-directory)
     ,(expand-file-name "agenda/inbox.org" org-roam-directory)))
  (org-agenda-hide-tags-regexp ".*")
  (org-agenda-include-all-todo nil)
  (org-agenda-mouse-1-follows-link t)
  (org-agenda-prefix-format
   '((agenda . " %i ")
     (todo . " %i ")
     (tags . "%c %-12:c")
     (search . "%c %-12:c")))
  (org-agenda-skip-deadline-if-done t)
  (org-agenda-skip-scheduled-if-done t)
  (org-agenda-skip-timestamp-if-done t)
  (org-agenda-skip-unavailable-files t)
  (org-agenda-span 7)
  (org-agenda-start-on-weekday nil)
  (org-agenda-use-time-grid nil)
  (org-agenda-window-setup 'current-window)
  (org-agenda-restore-windows-after-quit t)
  (org-archive-location
   (expand-file-name "agenda/agenda-archive.org::" org-roam-directory))
  (org-refile-use-outline-path nil)
  ;; (org-refile-targets '((org-agenda-files :maxlevel . 1)))
  )

(use-package org
  :config
  (defun custom/org-agenda-save-buffers ()
    "Saves opened agenda files."
    (interactive)
    (save-some-buffers t #'org-agenda-file-p)
    (with-current-buffer
     (find-file-noselect
      (replace-regexp-in-string "::.*$" ""
                                org-archive-location) nil nil)
     (save-buffer)))

  ;; automatically save agenda files after some commands
  (dolist (func '(org-agenda-todo
                  org-agenda-schedule
                  org-refile
                  org-agenda-do-date-later
                  org-agenda-do-date-earlier
                  org-archive-subtree
                  org-agenda-refile
                  org-agenda-archive
                  org-agenda-deadline))
    (advice-add func :after
                (lambda (&rest _)
                  (when (called-interactively-p 'any)
                    (custom/org-agenda-save-buffers))))))

(use-package org
  :config
  (add-hook 'org-mode-hook (lambda () (when (org-agenda-file-p)
                                        (setq org-log-done 'time)))
            100))

(use-package org
  :custom
  (org-export-allow-bind-keywords t)
  (org-export-backends '(ascii html latex odt md))
  (org-export-preserve-breaks t)
  (org-export-with-date nil)
  (org-export-with-smart-quotes t)
  (org-export-with-toc nil)
  (org-export-babel-evaluate nil)
  (org-html-validation-link nil)
  ;; html5
  (org-html-doctype "html5")
  (org-html-html5-fancy t)
  (org-html-postamble nil)
  (org-publish-timestamp-directory
   (expand-file-name-user-share "org/timestamps")))

(use-package org
  :init
  (define-minor-mode org-latex-resize-mode
    "Automatic latex resizing."
    :global nil
    (if org-latex-resize-mode
        (add-hook 'text-scale-mode-hook
                  #'custom/org-resize-latex-overlays nil t)
      (remove-hook 'text-scale-mode-hook
                   #'custom/org-resize-latex-overlays t)))
  :hook (org-mode . org-latex-resize-mode)
  :custom
  (org-preview-latex-default-process 'dvisvgm)
  (org-preview-latex-image-directory
   (expand-file-name-user-share "org/lateximg/"))
  (org-latex-to-html-convert-command
   (concat "latexmlc \\='literal:%i\\=' "
           "--profile=math --preload=siunitx.sty 2>/dev/null"))
  :config
  (defun custom/org-resize-latex-overlays ()
    "Rescales all latex preview fragments correctly with the text size
as you zoom text. It's fast, since no image regeneration is required."
    (cl-loop for o in (car (overlay-lists))
             if (eq (overlay-get o 'org-overlay-type) 'org-latex-overlay)
             do (plist-put (cdr (overlay-get o 'display))
                           :scale (expt text-scale-mode-step
                                        text-scale-mode-amount))))
  (plist-put org-format-latex-options :foreground nil)
  (plist-put org-format-latex-options :background nil))

(with-eval-after-load 'org
  (require 'org-tempo)
  (add-to-list 'org-structure-template-alist '("sh" . "src sh"))
  (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
  (add-to-list 'org-structure-template-alist '("cpp" . "src cpp"))
  (add-to-list 'org-structure-template-alist '("html" . "src html"))
  ;; The following prevents <> from auto-pairing when electric-pair-mode is on.
  ;; Otherwise, org-tempo is broken when you try to <s TAB...
  (add-hook 'org-mode-hook #'org-electric-pair-disable-arrow)
  (defun org-electric-pair-disable-arrow ()
    (setq-local electric-pair-inhibit-predicate
                `(lambda (c)
                   (if (char-equal c ?<) t
                     (,electric-pair-inhibit-predicate c))))))

(use-package org-appear
  :after org
  :hook ((org-mode . org-appear-mode)
         (org-appear-mode . org-appear-meow-setup))
  :custom
  (org-appear-trigger 'manual)
  (org-appear-autolinks t)
  :config
  (defun org-appear-meow-setup ()
    (add-hook 'meow-insert-enter-hook #'org-appear-manual-start nil t)
    (add-hook 'meow-insert-exit-hook #'org-appear-manual-stop nil t)))

(use-package org-auto-tangle
  :hook (org-mode . org-auto-tangle-mode))

(use-package org-roam
  :init
  (setq org-roam-v2-ack t)
  (if on-termux-p
      (setq org-roam-directory "~/storage/shared/org-roam")
    (setq org-roam-directory "~/org-roam"))
  :hook (org-roam-find-file . org-roam-set-modified-date-setup)
  :custom
  (org-directory org-roam-directory)
  (org-roam-db-location (expand-file-name
                         "org-roam.db"
                         (concat org-roam-directory "/attachments")))
  (org-roam-dailies-directory "journals/")
  (org-roam-file-exclude-regexp '("attachments/"))
  (org-roam-capture-templates
   '(("d" "default" plain "%?"
      :target (file+head "${slug}.org"
                         "%(org-roam-created-date-property)\n#+title: ${title}\n#+filetags: %^g\n")
      :unnarrowed t)
     ("g" "video game" plain "%?"
      :target (file+head "games/${slug}.org"
                         "%(org-roam-created-date-property)\n#+title: ${title}\n#+filetags: :games:%^g\n#+TODO: DROPPED(d) ENDLESS(e) UNFINISHED(u) UNPLAYED(U) TODO(t) | BEATEN(b) COMPLETED(c) MASTERED(m)\n* Status\n| Region | Rating | Ownership | Achievements |\n* Notes")

      :unnarrowed t)
     ("b" "book" plain "%?"
      :target (file+head "books/${slug}.org"
                         "%(org-roam-created-date-property)\n#+title: ${title}\n#+filetags: :books:\n#+todo: DROPPED(d) UNFINISHED(u) UNREAD(U) TODO(t) | READ(r)\n* Status\n* Notes")
      :unnarrowed t)
     ("a" "animanga" plain "%?"
      :target (file+head "animan/${slug}.org"
                         "%(org-roam-created-date-property)\n#+title: ${title}\n#+filetags: :animan:\n#+TODO: DROPPED(d) UNFINISHED(u) TODO(t) | COMPLETED(c)\n* Anime :anime:\n* Manga :manga:")
      :unnarrowed t)))
  (org-roam-dailies-capture-templates
   '(("d" "default" entry "* %?" :target
      (file+head "%<%Y-%m-%d>.org"
                 "%(org-roam-created-date-property)\n#+title: %<%Y-%m-%d>\n#+filetags: :dailie:\n"))))
  (org-persist-directory
   (expand-file-name-user-share "org/org-persist/"))
  (org-roam-extract-new-file-path "${slug}.org")
  :bind (("C-c n A a" . org-roam-alias-add)
         ("C-c n A r" . org-roam-alias-remove)
         ("C-c n d c" . org-roam-dailies-capture-today)
         ("C-c n d f" . org-roam-dailies-goto-date)
         ("C-c n d t" . org-roam-dailies-goto-today)
         ("C-c n d j" . org-roam-dailies-goto-next-note)
         ("C-c n d k" . org-roam-dailies-goto-previous-note)
         ("C-c n D"   . custom/org-roam-notes-dired)
         ("C-c n f"   . org-roam-node-find)
         ("C-c n i"   . org-roam-node-insert)
         ("C-c n l"   . org-roam-buffer-toggle)
         ("C-c n p"   . org-roam-increment-progress-property)
         ("C-c n r"   . org-roam-ref-add)
         ("C-c n R"   . org-roam-ref-remove)
         ("C-c n t"   . org-roam-tag-add)
         ("C-c n T"   . org-roam-tag-remove)
         ("C-c n e"   . custom/org-roam-extract-subtree)
         :map org-mode-map ("C-c C-S-l" . org-move-file-and-insert-link))
  :preface
  (defun custom/org-roam-notes-dired ()
    "Opens org-roam-directory in `dired'."
    (interactive)
    (dired org-roam-directory))
  (defun org-roam-created-date-property ()
    "Return a property drawer with created date."
    (concat
     ":PROPERTIES:\n"
     ":CREATED_AT: "
     (format-time-string "[%Y-%m-%d %a]")
     "\n:END:"))
  :config
  (org-roam-setup)
  (require 'org-roam-export)
  ;; if the file is dailie then increase buffer's size automatically
  ;; (require 'org-roam-dailies)
  ;; (add-hook 'org-roam-dailies-find-file-hook (lambda () (text-scale-set 3)))
  ;; (add-hook 'find-file-hook (lambda () (if (org-roam-dailies--daily-note-p) (text-scale-set 3))))
  (defun custom/org-add-ids-to-headlines-in-file ()
    "Add ID properties to all headlines in the current file."
    (interactive)
    (org-map-entries 'org-id-get-create))

  (defun org-move-file-and-insert-link (file)
    "Move FILE to attachment directory and link to it."
    (interactive "fFile: ")
    (let ((new-file (concat (expand-file-name "attachments/"
                                              org-roam-directory)
                            (file-name-nondirectory file))))
      (rename-file file new-file 1)
      (org-insert-link nil (format "file:%s" new-file))))

  (defun org-roam-set-modified-date-property ()
    "Update the updated at property in org roam file."
    (save-excursion
      (goto-char (point-min))
      (org-set-property "MODIFIED_AT"
                        (format-time-string "[%Y-%m-%d %a]"))))

  (defun org-roam-set-modified-date-setup ()
    (add-hook 'before-save-hook
              'org-roam-set-modified-date-property nil t))

  (defun custom/org-roam-extract-subtree ()
    "Make a node out of the subtree at point, but ask for a template."
    (interactive)
    (let* ((node-name (org-get-heading))
           (subtree (org-cut-subtree))
           (new-node (org-roam-node-create :title node-name)))
      (org-roam-capture- :node new-node)
      (yank)))

  (define-advice org-roam-node-open (:after (&rest args)
                                     unfold-heading-node)
    "Unfold the heading if it's a node and recenter the window."
    (let ((node (car args)))
      (when (> (org-roam-node-level node) 0)
        (org-fold-show-entry t)
        (org-fold-show-children)
        (recenter-top-bottom (/ (window-height) 2))))))

(use-package consult-org-roam
  :bind ("C-c n g" . consult-org-roam-search)
  :custom (consult-org-roam-grep-func #'consult-ripgrep))

(use-package org-roam-ui
  :custom
  (org-roam-ui-sync-theme t))

(use-package org-roam
  :config
  (defun custom/org-roam-complete-link ()
    "Create a org roam link using completion."
    (concat "roam:" (org-roam-node-title (org-roam-node-read))))

  (org-link-set-parameters "roam" :complete 'org-roam-complete-link)

  (advice-add 'org-insert-link :after #'org-roam-link-replace-all))

(use-package org-roam
  :after hl-line
  :custom-face
  (org-roam-dailies-calendar-note ((nil (:inherit 'hl-line)))))

(use-package org-roam
  :custom
  (org-roam-buffer-postrender-functions
   (list (lambda ()
           (while-let ((property
                        (text-property-search-forward
                         'keymap 'scroll-up-command
                         (lambda (val prop)
                           (eq val (keymap-lookup prop "SPC"))))))
             (keymap-unset (prop-match-value property) "SPC")))
         (lambda ()
           (goto-char (point-min))
           (magit-section-hide-children (magit-current-section))))))

(use-package org-roam
  :config
  (defun custom/org-roam-node-read--annotation (node)
    (if-let* ((node (get-text-property 0 'node node))
              (tags (org-roam-node-tags node)))
        (marginalia--fields
         ((mapconcat (lambda (tag)
                       (propertize (concat "#" tag)
                                   'face 'org-tag))
                     tags " ")
          :format " %s"))))
  (add-to-list 'marginalia-annotators
               '(org-roam-node
                 custom/org-roam-node-read--annotation
                 none)))

(use-package org-roam
  :hook
  (org-roam-find-file .
                      (lambda ()
                        (add-hook 'completion-at-point-functions
                                  (cape-capf-super
                                   'cape-dabbrev
                                   :with 'custom/org-roam-capf)
                                  -100 t)))
  :config
  (with-eval-after-load 'nerd-icons-corfu
    (add-to-list 'nerd-icons-corfu-mapping
                 '(org-roam-node :style "cod" :icon "note"
                   :face nerd-icons-silver)))

  (defvar custom/org-roam-node-title-cache
    (make-hash-table :test 'equal)
    "A hash table containing all of Org Roam nodes.
It's used by `custom/org-roam-capf'.")

  (defun custom/org-roam-refresh-node-cache (&rest _)
    "Refresh the hash tables that are used by `custom/org-roam-capf'."
    (clrhash custom/org-roam-node-title-cache)
    (dolist (node (org-roam-node-list))
      (puthash (org-roam-node-title node) node
               custom/org-roam-node-title-cache)))

  (dolist (function '(org-roam-db-autosync--setup-file-h
                      org-roam-db-autosync--rename-file-a
                      org-roam-db-autosync--delete-file-a
                      org-roam-db-autosync--vc-delete-file-a
                      org-roam-db-sync))
    (advice-add function :after #'custom/org-roam-refresh-node-cache))

  (defun custom/org-roam-capf ()
    "Complete nodes that are not already linked at point."
    (when (and (thing-at-point 'word)
               (not (org-in-src-block-p))
               (not (save-match-data (org-in-regexp org-link-any-re))))
      (let* ((bounds (bounds-of-thing-at-point 'word))
             (current-node (org-roam-node-at-point))
             (current-id (and current-node
                              (org-roam-node-id current-node)))
             (id-links nil))
        ;; Gather all ID links in current buffer
        ;; It's faster to do a regexp search than buffer parsing
        ;; especially with big files
        (save-match-data
          (save-excursion
            (goto-char (point-min))
            (while (re-search-forward org-link-any-re nil t)
              (when-let* ((link (org-element-context))
                          (id-link-p
                           (equal (org-element-property :type link)
                                  "id")))
                (push (org-element-property :path link) id-links)))))
        ;; Filter candidates using node IDs
        (let ((exclude-ids (cons current-id id-links))
              (candidates nil))
          (dolist (node (hash-table-values
                         custom/org-roam-node-title-cache))
            (unless (member (org-roam-node-id node) exclude-ids)
              (push (org-roam-node-title node) candidates)))
          (list (car bounds) (cdr bounds)
                candidates
                :exit-function
                (lambda (str _status)
                  (delete-char (- (length str)))
                  (insert "[[id:"
                          (org-roam-node-id
                           (org-roam-node-from-title-or-alias
                            (substring-no-properties str)))
                          "][" str "]]"))
                :exclusive 'no
                :company-kind (lambda (&rest _args)
                                'org-roam-node)))))))

(use-package org-roam
  :config
  (defun org-increment-progress-property ()
    "Increment value of progress property at point.
It's value needs to be number/anything.
123/124 or 45/? for example."
    (interactive)
    (let* ((orig (org-entry-get (point) "progress"))
           (split (split-string orig "/"))
           (number (string-to-number (car split)))
           (rest (cadr split)))
      (org-set-property "progress" (format "%s/%s" (1+ number) rest))))

  (defun org-roam-increment-progress-property (node)
    "Increment value of progress property of anime or manga NODE."
    (interactive (list
                  (org-roam-node-read
                   nil
                   (lambda (node)
                     (member "animan"
                             (org-roam-node-tags node)))
                   nil t)))
    (save-window-excursion
      (org-roam-node-open node)
      (if (org-entry-get (point) "progress")
          (org-increment-progress-property)
        (consult-org-heading "progress={[^^$]}")
        (org-increment-progress-property))
      (save-buffer)
      (message "Updated %s progress to %s"
               (org-roam-node-title (org-roam-node-at-point))
               (org-entry-get (point) "progress")))))

(use-package org-roam
  :commands (custom/anilist-get-weekly-progress)
  :config
  (defun custom/anilist-get-weekly-progress ()
    "Create a buffer with last month activity on AniList."
    (interactive)
    (let* ((timestamp
            (format-time-string
             "%s"
             (time-subtract (current-time)
                            (days-to-time 7))))
           (query
            (format
             "{\"query\": \"query { Page(page: 1, perPage: 1000) { activities(userId: 6071947, createdAt_greater: %s) { ... on ListActivity { createdAt media { format id title { romaji english native } } progress status type } } } }\"}"
             timestamp))
           (json-array-type 'list)
           (process (process-lines
                     "curl"
                     "-s"
                     "-X" "POST"
                     "--header" "Content-Type: application/json"
                     "--data" query
                     "--url" "https://graphql.anilist.co"))
           (out (json-read-from-string (car process)))
           (buffer (get-buffer-create "*anilist-weekly-progress*")))

      (with-current-buffer buffer
        (goto-char (point-min))

        (let* ((data (alist-get 'data out))
               (page (alist-get 'Page data))
               (activities (alist-get 'activities page)))

          (unless activities
            (kill-buffer buffer)
            (message "There was no activity past week."))

          (when activities
            (unless (string-empty-p (buffer-string))
              (erase-buffer))

            (mapc
             (lambda (item)
               (let* ((media (alist-get 'media item))
                      (raw-format (alist-get 'format media))
                      (format (downcase (or raw-format "")))
                      (titles (alist-get 'title media))
                      (title (or (alist-get 'english titles)
                                 (alist-get 'romaji titles)
                                 (alist-get 'native titles)
                                 "Unknown"))
                      (id (alist-get 'id media))
                      (created (seconds-to-time
                                (alist-get 'createdAt item)))
                      (date (format-time-string "%Y-%m-%d" created))
                      (progress (alist-get 'progress item))
                      (status (alist-get 'status item)))

                 (insert (capitalize format) " ")

                 (insert-text-button
                  title
                  'anilist-type format
                  'anilist-id id
                  'follow-link t
                  'action
                  (lambda (button)
                    (org-roam-open-animanga-node
                     (button-get button 'anilist-type)
                     (button-get button 'anilist-id)
                     t)))

                 (let ((progress-string
                        (when progress
                          (format "at progress %s" progress))))
                   (insert
                    (concat (format " has status \"%s\"" status)
                            (when progress-string
                              (format " %s" progress-string))
                            (format " at date %s\n" date))))))
             activities)

            (switch-to-buffer-other-window buffer))))))

  (defun org-roam-anilist-root-format (type)
    (let* ((hierarchy
            '((anime (tv tv_short movie special ova ona music))
              (manga (manga novel one_shot))))
           (type (if (stringp type)
                     (intern type)
                   type))
           (type (if (eq type 'oneshot)
                     'one_shot
                   type)))
      (symbol-name
       (car
        (seq-find
         (lambda (item)
           (member type (cadr item)))
         hierarchy)))))

  (defun org-roam-open-animanga-node (type id &optional open-in-web)
    "Open node that matches its AniList properties with TYPE and ID.
Opens the AniList entry in a web browser if the node is not found and
OPEN-IN-WEB is non-nil."
    (if-let* ((root-type (org-roam-anilist-root-format type))
              (results
               (org-roam-db-query
                [:select [id properties]
                 :from nodes
                 :join tags
                 :on (= tags:node-id nodes:id)
                 :where (= tags:tag "animan")
                 :group-by nodes:id]))
              (matched-result
               (seq-find
                (lambda (item)
                  (when-let* ((props (nth 1 item))
                              (url (alist-get "ANILIST"
                                              props nil nil
                                              #'equal)))
                    (and (string-search root-type url)
                         (string-search
                          (number-to-string id) url))))
                results)))
        (org-id-open (car matched-result) nil)
      (if open-in-web
          (progn
            (message "%s. %s."
                     "No matching org-roam node found"
                     "Opening the AniList entry in the browser")
            (browse-url (format "https://anilist.co/%s/%s" type id)))
        (message "No matching org-roam node found.")))))

(use-package org-roam
  :commands (custom/org-roam-show-games-closed-with-year)
  :config
  (defun custom/org-roam-get-games-closed-with-year (year)
    "Return the games nodes beaten in the YEAR."
    (let ((games-list))
      (dolist (item (org-roam-db-query
                     [:select [id title file pos]
                      :from nodes
                      :join tags
                      :on tags:node-id := nodes:id
                      :where (= "games" tags:tag)
                      :group-by nodes:id]))
        (let* ((id       (nth 0 item))
               (title    (nth 1 item))
               (file     (nth 2 item))
               (position (nth 3 item)))
          (when-let* ((date (with-temp-buffer
                              (insert-file-contents file)
                              (org-mode)
                              (goto-char position)
                              (when (re-search-forward
                                     (format "CLOSED: \\[%s.*+\\]" year)
                                     nil t)
                                (search-backward "CLOSED")
                                (search-forward "[")
                                (when (equal id (org-roam-node-id
                                                 (org-roam-node-at-point)))
                                  (thing-at-point 'symbol t))))))
            (add-to-list 'games-list (list id title date)))))
      games-list))

  (defun custom/org-roam-show-games-closed-with-year (year)
    "Show the games nodes beaten in the YEAR in a separate buffer."
    (interactive "nEnter a year: ")
    (message "Looking for beaten games...")
    (let* ((buffer-name (format "*org-roam-games-list-%s*" year))
           (buffer (progn
                     (when (get-buffer buffer-name)
                       (kill-buffer buffer-name))
                     (get-buffer-create buffer-name)))
           (data (custom/org-roam-get-games-closed-with-year year))
           (longest-title-length
            (apply #'max (seq-map (lambda (item)
                                    (length (nth 1 item)))
                                  data))))
      (with-current-buffer buffer
        (tabulated-list-mode)
        (setq-local tabulated-list-format
                    `[("Game" ,longest-title-length t)
                      ("Date" ,(/ (window-width) 2) t)]
                    tabulated-list-sort-key
                    (list "Date" t))
        (setq-local tabulated-list-entries
                    (mapcar (lambda (item)
                              `(,(nth 0 item)
                                [,(nth 1 item)
                                 ,(nth 2 item)]))
                            data))
        (tabulated-list-print)
        (tabulated-list-init-header)
        (keymap-local-set "RET" (lambda () (interactive)
                                  (org-id-open (tabulated-list-get-id)
                                               nil))))
      (message "Looking for beaten games... Done")
      (pop-to-buffer buffer))))

(use-package toc-org
  :hook (org-mode . #'toc-org-enable)
  :custom
  (toc-org-max-depth org-indent--deepest-level)
  (toc-org-enable-links-opening t))

(use-package markdown-ts-mode
  ;; it doesn't have any autoload cookies
  :commands (markdown-ts-mode
             markdown-ts-view-mode)
  :init
  ;; The usual markdown-mode will be installed as its a dependency of
  ;; consult-gh, consult-gh will keep using it though as I don't want to
  ;; break it. The tree-sitter mode will be used for the markdown files
  ;; on disk.
  (when (rassoc 'markdown-mode auto-mode-alist)
    (setf (cdr (rassoc 'markdown-mode auto-mode-alist))
          'markdown-ts-mode))
  (with-eval-after-load 'markdown-mode
    (when (rassoc 'markdown-mode auto-mode-alist)
      (setf (cdr (rassoc 'markdown-mode auto-mode-alist))
            'markdown-ts-mode)))
  :custom (markdown-ts-image-max-width 300)
  :custom-face
  (markdown-ts-block-quote ((nil :slant italic)))
  :bind (:map markdown-ts-mode-map
         ("M-RET" . custom/markdown-ts-meta-return)
         :map markdown-ts-code-block-in-context-mode-map
         ("M-RET" . custom/markdown-ts-meta-return)
         :map markdown-ts-in-table-mode-map
         ("M-RET" . custom/markdown-ts-meta-return))
  :config
  (defvar-keymap custom/markdown-ts-navigation-repeat-map
    :doc "Repeat keymap for navigation commands."
    :repeat t
    "n" 'outline-next-heading
    "p" 'outline-previous-heading
    "u" 'outline-up-heading
    "f" 'outline-forward-same-level
    "b" 'outline-backward-same-level)
  (defun custom/markdown-ts-meta-return ()
    "Insert different things depending on context."
    (interactive)
    (cond
     ((markdown-ts--heading-at-point)
      ;; insert a new heading, markdown-ts-mode doesn't have it
      ;; implemented yet.
      (let* ((heading (markdown-ts--heading-at-point))
             (level (markdown-ts--heading-level heading)))
        (goto-char (1- (treesit-node-end (treesit-node-parent heading))))
        (insert "\n")
        (dotimes (i level)
          (insert "#"))
        (insert " ")))
     ((markdown-ts--list-item-at-point)
      ;; This doesn't work the way I want it to. The paragraph right
      ;; after the list item is inside of the item node so the point
      ;; goes to the end of that paragraph.
      ;; (let ((end-pos (treesit-node-end (markdown-ts--list-item-at-point))))
      ;;   (goto-char end-pos)
      ;;   (markdown-ts-insert-list-item))
      (markdown-ts-insert-list-item))
     ((markdown-ts-at-table-p)
      (markdown-ts-table-insert-row))
     (t
      ;; insert a new heading after the section at point
      (let* ((section (markdown-ts--section-at-point))
             (heading (cl-find-if
                       (lambda (child)
                         (equal (treesit-node-type child) "atx_heading"))
                       (treesit-node-children section)))
             (level (markdown-ts--heading-level heading)))
        (goto-char (1- (treesit-node-end section)))
        (insert "\n")
        (dotimes (i level)
          (insert "#"))
        (insert " "))))))

(use-package markdown-ts-mode-x
  :after markdown-ts-mode
  :demand
  :commands (markdown-ts-browse-commonmark-spec
             markdown-ts-browse-gfm-spec
             markdown-ts-convert-file
             markdown-ts-convert
             markdown-ts-toc-clear-and-remove
             markdown-ts-toc-clear
             markdown-ts-toc-insert-template
             markdown-ts-toc-generate)
  :bind (:map markdown-ts-mode-map
         ("C-c C-e" . markdown-ts-convert)))

(use-package compile
  :init (setq-default compile-command nil)
  :hook (compilation-filter . ansi-color-compilation-filter)
  :bind (("C-c s c" . compile)
         ("C-c s r" . recompile)
         ("C-c s k" . kill-compilation))
  :custom
  (compilation-scroll-output 'first-error)
  (compilation-ask-about-save nil)
  (compilation-always-kill t)
  (ansi-color-for-compilation-mode t)
  :config
  (define-advice compilation-start
      (:around (orig-fun &rest args) start-in-comint-mode)
    "Sets compilation arguments to run in `comint-mode'."
    (unless (nth 1 args)
      ;; If the COMINT argument (second argument) is nil, set it to t.
      (setq args (cons (nth 0 args) (cons t (nthcdr 2 args)))))
    (apply orig-fun args)))

(use-package eglot
  :ensure nil
  :bind (("C-c p f" . eglot-code-action-quickfix)
         ("C-c p a" . eglot-code-actions)
         ("C-c p r" . eglot-rename)
         ("C-c p F" . custom/eglot-format-dwim))
  :custom
  (eglot-autoshutdown t)
  (eglot-documentation-renderer #'markdown-ts-view-mode)
  :hook (eglot-managed-mode . (lambda () (eglot-inlay-hints-mode -1)
                                (completion-preview-mode -1)
                                (require 'corfu-auto)
                                (setq-local corfu-auto t)))
  :config
  (defun custom/eglot-format-dwim ()
    "Format region or the buffer."
    (interactive)
    (if (use-region-p)
        (eglot-format (region-beginning) (region-end))
      (eglot-format-buffer))))

(dolist (mode '(css-ts-mode-hook
                python-ts-mode-hook
                bash-ts-mode-hook
                c++-ts-mode-hook
                c-ts-mode-hook
                mhtml-mode-hook
                python-ts-mode-hook))
  (add-hook mode 'eglot-ensure))

;; (use-package lua-mode)
(use-package nix-mode)
(use-package lua-ts-mode
  :custom (lua-ts-indent-offset standard-indent))

(use-package sh-script
  :hook ((bash-ts-mode fish-mode sh-mode) . custom/sh-set-compile-command)
  :preface
  (defun custom/sh-set-compile-command ()
    "The curent buffer gets `compile-command' changed to the following:
- Current file gets an executable permission by using shell chmod, not Emacs `chmod'
- The current file gets executed"
    (if buffer-file-name
        (setq-local compile-command
                    (shell-quote-argument (buffer-file-name)))))
  :custom (sh-basic-offset 2))

(use-package cc-mode
  :hook (c++-ts-mode . (lambda () (run-hooks 'c++-mode-hook)))
  :custom (c-ts-mode-enable-doxygen t)
  :config
  ;; this is for indenting
  (c-set-offset 'comment-intro 0)
  (c-set-offset 'innamespace 0)
  (c-set-offset 'case-label '+)
  (c-set-offset 'access-label 0)
  (c-set-offset 'substatement-open 0)
  (setcdr (assoc 'other c-default-style) "linux"))

(use-package subword
  :hook (after-init . global-subword-mode))

(use-package glasses
  :hook ((typescript-ts-mode
          c-ts-mode c++-ts-mode python-base-mode
          json-ts-mode) . glasses-mode)
  :custom
  (glasses-separator "-")
  (glasses-original-separator nil)
  (glasses-separate-parentheses-p nil))

(use-package inf-lisp
  :custom (inferior-lisp-program "sbcl --noinform"))

(use-package sly
  :custom (sly-mrepl-history-file-name
           (expand-file-name-user-share "sly-mrepl-history"))
  (sly-symbol-completion-mode nil)
  :config
  (defun sly-eval-region-or-buffer ()
    "Evaluate the forms in the active region or the whole current buffer."
    (interactive)
    (if (use-region-p)
        (sly-eval-region (region-beginning) (region-end))
      (sly-eval-buffer)))
  (keymap-set sly-mode-map "C-c C-e" #'sly-eval-region-or-buffer)
  (keymap-set sly-mode-map "C-c C-r" #'sly-restart-inferior-lisp)
  ;; this overrides my previous prompt binding so I remove it
  (with-eval-after-load 'sly-mrepl
    (keymap-unset sly-prefix-map "C-p" t)
    (keymap-set sly-mrepl-mode-map "C-c C-p" #'sly-mrepl-previous-prompt)
    (keymap-set sly-mrepl-mode-map "C-c C-n" #'sly-mrepl-next-prompt)))

(use-package lisp-semantic-hl
  :hook (lisp-mode . lisp-semantic-hl-mode))

(use-package better-calculate-lisp-indent
  :vc (:url "https://codeberg.org/rossabaker/better-calculate-lisp-indent.el")
  ;; there's no nice way of lazy-loading it
  :demand
  :config
  (advice-add #'calculate-lisp-indent
              :override #'better-calculate-lisp-indent))

(defalias 'elisp-mode 'emacs-lisp-mode)
(use-package elisp-mode
  :ensure nil
  :custom (elisp-fontify-semantically t)
  :bind
  (:map emacs-lisp-mode-map
   ("C-c C-c" . custom/elisp-eval-dwim))
  :config
  (defun custom/elisp-eval-dwim ()
    "Evaluate current defun or region if it's active."
    (interactive)
    (if (region-active-p)
        (eval-region (region-beginning) (region-end))
      (eval-defun nil))))

(use-package bug-hunter)

(with-eval-after-load 'elisp-mode
  (defun elisp-version-update ()
    "Update version line to today date."
    (interactive)
    (let ((date (format-time-string "%Y%m%d")))
      (save-excursion
        (goto-char (point-min))
        (when (search-forward ";; Version: " nil t)
          (delete-region (point) (line-end-position))
          (insert date))
        (goto-char (point-min))
        (when (re-search-forward "^(def\\(var\\|const\\).*[0-9]" nil t)
          (delete-backward-char (length (thing-at-point 'symbol t)))
          (insert date)))
      (when (buffer-modified-p)
        (let ((inhibit-message t))
          (if (yes-or-no-p "Save the file?")
              (save-buffer)))
        (message (concat "Version updated to " date)))))
  (keymap-set emacs-lisp-mode-map "C-c C-u" #'elisp-version-update))

(use-package python
  :hook (python-base-mode . (lambda () (if buffer-file-name (setq-local compile-command (concat "python " (shell-quote-argument (buffer-file-name)))))))
  :custom (python-indent-offset 2))

(use-package sgml-mode ;; `html-mode' is defined in sgml-mode package
  :hook ((html-mode . (lambda ()
                        (setq-local electric-pair-inhibit-predicate
                                    `(lambda (c)
                                       (if (char-equal c ?<) t (,electric-pair-inhibit-predicate c))))))
         ;; `sgml-mode' is not derived from `prog-mode', so I add its hook manually
         (sgml-mode . (lambda () (run-hooks 'prog-mode-hook))))
  :config
  (defun html-close-tag ()
    "Closes tag.
The tag is closed if the last typed character was > and if there
were no > before it.
It doesn't close empty tags."
    (when (and (eql last-command-event ?>)
               (not (eql (char-before (1- (point))) ?>)))
      (save-excursion
        (if-let* (;; `sgml-close-tag' does some indenting
                  ;; so I disable indenting
                  (indent-line-function 'ignore)
                  (indent-region-function 'ignore)
                  (tag (save-excursion
                         (when (search-backward "<" nil t)
                           (forward-char)
                           ;; when we have </foo, return nil
                           (and (not (= (following-char) ?/))
                                (current-word))))))
            (unless (member tag html-empty-tag-list)
              (sgml-close-tag))))))
  (add-hook 'html-mode-hook (lambda ()
                              (add-hook 'post-self-insert-hook
                                        'html-close-tag nil t)))

  (defvar html-empty-tag-list
    '("area" "base" "br" "col" "embed" "hr" "img" "input" "keygen"
      "link" "meta" "param" "php" "source" "track" "wbr")
    "List of empty HTML tags."))

(use-package mhtml-mode
  :ensure nil
  :hook (mhtml-ts-mode . (lambda ()
                           (add-hook 'completion-at-point-functions
                                     #'css-completion-at-point
                                     0 t))))

(use-package css-mode
  :custom (css-indent-offset 2))

(unless on-termux-p
  ;; With Emacs 31.1, built-in tree-sitter modes add their language
  ;; grammars, and third-party modes will probably follow suit, so
  ;; there's not much use for setting `treesit-language-source-alist'
  ;; (setq treesit-language-source-alist
  ;;       '((bash "https://github.com/tree-sitter/tree-sitter-bash")
  ;;         (cmake "https://github.com/uyha/tree-sitter-cmake")
  ;;         (c "https://github.com/tree-sitter/tree-sitter-c")
  ;;         (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
  ;;         (css "https://github.com/tree-sitter/tree-sitter-css")
  ;;         (elisp "https://github.com/Wilfred/tree-sitter-elisp")
  ;;         (go "https://github.com/tree-sitter/tree-sitter-go")
  ;;         (html "https://github.com/tree-sitter/tree-sitter-html")
  ;;         (javascript "https://github.com/tree-sitter/tree-sitter-javascript")
  ;;         (json "https://github.com/tree-sitter/tree-sitter-json")
  ;;         (make "https://github.com/alemuller/tree-sitter-make")
  ;;         (markdown "https://github.com/ikatyang/tree-sitter-markdown")
  ;;         (python "https://github.com/tree-sitter/tree-sitter-python")
  ;;         (php "https://github.com/tree-sitter/tree-sitter-php")
  ;;         (toml "https://github.com/tree-sitter-grammars/tree-sitter-toml")
  ;;         (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
  ;;         (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
  ;;         (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua")
  ;;         (yaml "https://github.com/ikatyang/tree-sitter-yaml")))
  (setopt treesit-enabled-modes t
          treesit-auto-install-grammar 'always)
  (add-to-list 'treesit-extra-load-path
               (expand-file-name-user-share "tree-sitter-grammars/"))

(defun custom/treesit-install-all-grammars ()
  "Ensure all tree-sitter grammars are installed.
It loads all available tree-sitter modes libraries it finds to fill
`treesit-language-source-alist' with all available grammars."
  (interactive)
  (let (tree-sitter-modes
        (treesit-auto-install-grammar 'always))
    (mapatoms (lambda (atom)
                (and (symbolp atom)
                     (functionp atom)
                     (string-match "-ts-mode$" (symbol-name atom))
                     (push (find-function-library atom)
                           tree-sitter-modes))))
    (dolist (library (mapcar #'cdr tree-sitter-modes))
      (let ((library (ignore-errors
                       (if (file-regular-p library)
                           (intern (file-name-base library))
                         (intern library)))))
        (when library
          (unless (featurep library)
            (require library))))))
  (mapc (lambda (grammar-entry)
          (message "Checking if %s grammar is instealled."
                   (car grammar-entry))
          (treesit-ensure-installed (car grammar-entry)))
        treesit-language-source-alist)
  (message "Done checking all of the grammars."))

(dolist (list '((js-mode . typescript-ts-mode)
                (javascript-mode . typescript-ts-mode)))
  (add-to-list 'major-mode-remap-alist list))
)

(use-package autoinsert
  :hook (prog-mode . auto-insert-mode)
  :custom
  (auto-insert-directory
   (expand-file-name "templates/" user-emacs-directory))
  (auto-insert-query nil)
  :config
  (add-to-list 'auto-insert-alist
               '(bash-ts-mode nil"#!/usr/bin/env bash\n\n"))
  (add-to-list 'auto-insert-alist
               '(sh-mode nil "#!/usr/bin/env bash\n\n"))
  (add-to-list 'auto-insert-alist
               '(fish-mode nil "#!/usr/bin/env fish\n\n"))
  (add-to-list 'auto-insert-alist
               '(python-ts-mode nil "#!/usr/bin/env python\n\n"))
  (add-to-list 'auto-insert-alist '(c++-ts-mode . "cpp.cpp"))
  (add-to-list 'auto-insert-alist '(c++-mode . "cpp.cpp"))
  (add-to-list 'auto-insert-alist '(c-ts-mode nil "int main() {\nreturn 0;\n}"))
  (add-to-list 'auto-insert-alist
               '(perl-mode nil "#!/usr/bin/env perl\n\n"))
  (add-to-list 'auto-insert-alist
               '(("\\.user.js\\'" . "JavaScript userscript")
                 nil
                 "// ==UserScript==" \n
                 "// @name         " (read-string "Name: ") \n
                 "// @version      " (format-time-string "%Y.%m.%d") \n
                 "// @description  " (read-string "Description: ") \n
                 "// @author       "
                 (concat user-full-name
                         (if (string= user-full-name "")
                             user-mail-address
                           (concat " (" user-mail-address ")"))) \n
                 "// @match        " (read-string "URL: " "https://") \n
                 "// ==/UserScript==" \n \n
                 "(function() {" \n
                 "'use strict';" \n -
                 "})();" '(beginning-of-line) '(delete-char 2))))

(add-hook 'prog-mode-hook
          (lambda ()
            (add-hook
             'after-save-hook
             'executable-make-buffer-file-executable-if-script-p
             nil t)))

(use-package display-fill-column-indicator
  :hook (prog-mode . display-fill-column-indicator-mode))

(keymap-global-set "C-c s t" 'term)
(keymap-global-set "C-c s s" 'shell)
(setq explicit-shell-file-name "/bin/bash"
      async-shell-command-buffer 'new-buffer)

(define-advice shell-command (:around (orig-fun &rest args)
                              apply-ansi-colors)
  "Apply ANSI colors to the output buffer."
  (let ((buffer-name (or (nth 1 args)
                         shell-command-buffer-name)))
    (prog1 (apply orig-fun args)
      (when (and (not (equal buffer-name t))
                 (get-buffer buffer-name))
        (with-current-buffer buffer-name
          (ansi-color-apply-on-region (point-min) (point-max)))))))

(use-package fish-mode
  :custom (fish-indent-offset 2))

(use-package eshell
  :hook (eshell-mode . (lambda () (setq-local outline-regexp
                                              eshell-prompt-regexp)))
  :bind (("C-c s e" . eshell)
         :map eshell-mode-map
         ("C-d" . eshell-quit-or-delete-char)
         ("M-g i" . consult-outline))
  :custom
  (eshell-directory-name
   (expand-file-name "eshell" user-emacs-directory))
  ;; your profile for eshell; like a bashrc for eshell
  (eshell-rc-script
   (expand-file-name "profile" eshell-directory-name))
  ;; sets an aliases file for the eshell
  (eshell-aliases-file
   (expand-file-name "aliases" eshell-directory-name))
  (eshell-history-file-name
   (expand-file-name-user-share "eshell-history"))
  (eshell-last-dir-ring-file-name
   (expand-file-name-user-share "eshell-lastdir"))
  (eshell-history-size 5000)
  (eshell-buffer-maximum-lines 5000)
  (eshell-hist-ignoredups t)
  (eshell-scroll-to-bottom-on-input nil)
  (eshell-destroy-buffer-when-process-dies t)
  (eshell-banner-message "")
  :config
  (add-to-list 'meow-mode-state-list '(eshell-mode . insert))
  (defun eshell-quit-or-delete-char (arg)
    (interactive "p")
    (if (and (eolp) (looking-back eshell-prompt-regexp))
        (eshell-life-is-too-much)
      (delete-forward-char arg))))

(use-package eshell-syntax-highlighting
  :hook (eshell-mode . eshell-syntax-highlighting-mode))

(use-package eat
  :hook (eshell-load . eat-eshell-mode))

(use-package ghostel
  :unless on-termux-p
  :init
  (setq ghostel-module-auto-install 'download)
  ;; embark setup
  (with-eval-after-load 'embark
    (defun ghostel-dir (directory)
      "Spawn ghostel in specified DIRECTORY."
      (interactive "D")
      (let ((default-directory directory))
        (ghostel)))
    (keymap-set embark-file-map "t" 'ghostel-dir))
  :hook (ghostel-mode . mode-line-invisible-mode)
  (ghostel-mode . ghostel-meow-setup)
  (ghostel-mode . (lambda () (setq-local global-hl-line-mode nil)))
  :bind (("C-c s v" . ghostel)
         :map ghostel-mode-map
         ("C-c C-p" . ghostel-previous-prompt)
         ("C-c C-n" . ghostel-next-prompt))
  :custom (ghostel-shell shell-file-name)
  :config
  (add-to-list 'meow-mode-state-list '(ghostel-mode . insert))
  (defun ghostel-meow-setup ()
    (add-hook 'meow-normal-mode-hook
              (lambda ()
                (when (eq major-mode 'ghostel-mode)
                  (unless (equal ghostel--input-mode 'emacs)
                    (ghostel-emacs-mode)
                    (hl-line-mode 1))))
              nil t)
    (add-hook 'meow-insert-mode-hook
              (lambda ()
                (when (eq major-mode 'ghostel-mode)
                  (when (equal ghostel--input-mode 'emacs)
                    (ghostel-semi-char-mode)
                    (hl-line-mode -1))))
              nil t)))

(use-package sudo-edit
  :bind ("C-x C-S-f" . sudo-edit-find-file))

(use-package reverso
  :init
  (add-to-list 'savehist-additional-variables 'reverso--source-value)
  (add-to-list 'savehist-additional-variables 'reverso--target-value)
  :bind
  ("C-c r" . reverso)
  :config
  (add-to-list 'meow-mode-state-list '(reverso-result-mode . normal))
  (set-keymap-parent reverso-result-mode-map nil))

(use-package org
  :bind
  (:map org-mode-map
   ("C-x n r" . custom/org-reverso-grammar-subtree))
  :preface
  (defun custom/org-reverso-grammar-subtree ()
    "Check grammar in a narrowed subtree."
    (interactive)
    (org-narrow-to-subtree)
    (org-fold-show-all)
    (reverso-grammar-buffer)))

(use-package olivetti
  :unless on-termux-p
  :hook
  (olivetti-mode-on . (lambda () (text-scale-increase 2)))
  (olivetti-mode-off . (lambda () (text-scale-increase 0))))

;; (defun custom/switch-to-buffer-other-window-for-alist (window)
;;   "Kind of `switch-to-buffer-other-window' but can be used in
;; `display-buffer-alist' with body-function parameter."
;;   (select-window window))

(setq display-buffer-alist
      '(("*Calendar*"
         (display-buffer--maybe-at-bottom)
         (dedicated . t))
        ("^CAPTURE"
         (display-buffer--maybe-at-bottom)
         (window-height . 12))
        (" \\*Agenda Commands\\*"
         (display-buffer--maybe-at-bottom)
         (window-parameters . ((mode-line-format . none))))
        ("\\*Org Select\\*"
         (display-buffer--maybe-at-bottom)
         (window-parameters . ((mode-line-format . none))))
        ("\\*Org Links\\*"
         (display-buffer-no-window)
         (allow-no-window . t))
        ("\\*Select Link\\*"
         (display-buffer--maybe-at-bottom)
         (window-parameters . ((mode-line-format . none))))
        ("\\*Org todo\\*"
         (display-buffer--maybe-at-bottom)
         (window-parameters . ((mode-line-format . none))))
        ("\\*Org Babel Results\\*"
         (display-buffer--maybe-at-bottom))
        ("\\*org-roam\\*"
         (display-buffer-in-direction)
         (dedicated . t)
         (direction . right)
         (window-width . 0.33)
         (window-height . fit-window-to-buffer))

        ("\\*compilation\\*"
         (display-buffer--maybe-at-bottom)
         ;; (display-buffer-below-selected)
         (window-height . 0.25)
         (dedicated . t)
        ;; (body-function . select-window)
         )
        ("\\*Compile-log\\*"
         (display-buffer--maybe-at-bottom)
         (window-height . 12)
         (body-function . select-window))

        ("\\*which-key\\*"
         (window-parameters . ((mode-line-format . none))))

        ("\\*\\(Messages\\|Backtrace\\|Warnings\\|Package-Lint\\)\\*"
         (display-buffer--maybe-at-bottom)
         (window-height . 0.25)
         (dedicated . t)
         (body-function . select-window))
        ;; ("\\*Async Shell Command\\*"
        ;;  (display-buffer--maybe-at-bottom)
        ;;  (window-height . 12)
        ;;  (dedicated . t)
        ;;  (body-function . select-window))
        )

      switch-to-buffer-obey-display-actions t ; `switch-to-buffer' will respect `display-buffer-alist'
      switch-to-buffer-in-dedicated-window t) ; `switch-to-buffer' will work on dedicated window

(defun window-delete-popup-frame (&rest _)
  "Kill selected selected frame if it has parameter `window-popup-frame'.
Use this function via a hook."
  (when (frame-parameter nil 'window-popup-frame)
    (delete-frame)))

(defmacro window-define-with-popup-frame (command)
  "Define interactive function which calls COMMAND in a new frame.
Make the new frame have the `window-popup-frame' parameter."
  `(defun ,(intern (format "window-popup-%s" command)) ()
     ,(format "Run `%s' in a popup frame with `window-popup-frame' parameter.
Also see `window-delete-popup-frame'." command)
     (interactive)
     (let ((frame (make-frame '((window-popup-frame . t)
                                (name . "window-popup-frame")))))
       (select-frame frame)
       (switch-to-buffer " window-hidden-buffer-for-popup-frame")
       (condition-case nil
           (call-interactively ',command)
         ((quit error user-error)
          (delete-frame frame))))))

(define-generic-mode m3u-mode      ; name of the mode to create
  '("#")                           ; comments start with '#'
  nil                              ; keywords (none in this case)
  ;; highlight #EXTINF as keyword, it doesn't work, because lines
  ;; starting with '#' are treated as comments
  '(("^#EXTINF" . 'font-lock-keyword-face)
    ;; highlight file extensions as strings
    ("\\.[A-Za-z0-9_]*$" . 'font-lock-string-face))
  '("\\.m3u\\'" "\\.m3u8\\'")      ; files for which to activate this mode
  '((lambda () (setq mode-name "M3U"))) ; other functions to call
  "A mode for M3U playlist files") ; doc string for this mode

(with-eval-after-load 'nerd-icons
  (add-to-list 'nerd-icons-mode-icon-alist
               '(m3u-mode nerd-icons-mdicon
                          "nf-md-playlist_music_outline"
                          :face nerd-icons-dred)))

(use-package gptel
  :bind (("C-c a a" . gptel-agent)
         ("C-c a m" . gptel-menu)
         ("C-c a o" . gptel)
         ("C-c a p" . gptel-preset)
         ("C-c a r" . gptel-rewrite)
         ("C-c a s" . gptel-send))
  :custom
  (gptel-default-mode #'org-mode)
  (gptel-model 'gemini-3.5-flash-lite)
  (gptel-track-media t)
  :config
  (setq-default gptel-expert-commands t)
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "* ")
  (setf (alist-get 'org-mode gptel-response-prefix-alist)
        "* Assistant response\n")

  (setq gptel-backend
        (gptel-make-gemini "gemini"
          :key (gptel-api-key-from-auth-source
                "generativelanguage.googleapis.com")
          :models '(gemini-3.6-flash
                    gemini-3.8-flash
                    gemini-3.5-flash-lite
                    gemini-flash-latest)))

  (gptel-make-openai "mistral"
    :host "api.mistral.ai"
    :endpoint "/v1/chat/completions"
    :protocol "https"
    :key (gptel-api-key-from-auth-source "api.mistral.ai")
    :models '("mistral-small"))

  (gptel-make-openai "openrouter"
    :host "openrouter.ai"
    :endpoint "/api/v1/chat/completions"
    :protocol "https"
    :key (gptel-api-key-from-auth-source "openrouter.ai")
    :models '("openrouter/free"))

  (defun custom/gptel-send-dwim ()
    "Send the prompt if the point is possibly at the end of the buffer."
    (interactive)
    (unless (string-match "[aA-zZ]"
                          (buffer-substring-no-properties
                           (point) (point-max)))
      (gptel-send)
      t))
  (keymap-set gptel-mode-map "C-c RET" #'custom/gptel-send-dwim)

  (defvar custom/gptel-enable-hook nil
    "The hook that runs when entering `gptel-mode'.")
  (add-hook 'gptel-mode-hook (lambda ()
                               (when gptel-mode
                                 (run-hooks 'custom/gptel-enable-hook))))
  (add-hook 'custom/gptel-enable-hook
            (lambda ()
              (add-hook 'org-ctrl-c-ctrl-c-hook
                        #'custom/gptel-send-dwim -100 t)))
  (add-hook 'custom/gptel-enable-hook
            (lambda ()
              (unless (buffer-file-name)
                (emacs-lock-mode)
                (add-hook 'after-save-hook
                          (lambda ()
                            (emacs-lock-mode -1))
                          nil t))))

  ;; aligning tables in the responses
  (defun custom/gptel-align-org-tables (beginning end)
    "Align tables from beginning to end.
Meant to be used in `gptel-post-response-functions'."
    (when (eq major-mode 'org-mode)
      (save-excursion
        (narrow-to-region beginning end)
        (goto-char beginning)
        (while (re-search-forward org-table-line-regexp nil t)
          (org-table-align)
          (goto-char (org-table-end)))
        (widen))))

  (add-hook 'gptel-post-response-functions
            #'custom/gptel-align-org-tables)

  ;; this is experimental code that uses pandoc for converting the
  ;; markdown to org as the default conversion is wonky at times
  (defun custom/gptel--convert-markdown->org (str)
    "Convert STR from Markdown to Org using pandoc."
    (with-temp-buffer
      (insert str)
      (call-process-region
       (point-min) (point-max) "pandoc" t
       (current-buffer) nil
       "-f" "markdown" "-t" "org" "--lua-filter"
       (expand-file-name "pandoc-org-filter-no-custom-ids.lua"
                         user-emacs-directory) "--wrap"
       "preserve")
      (buffer-substring-no-properties
       (point-min)
       (let ((end (point-max)))
         (if (eq 10 (progn (goto-char end) (char-before)))
             (1- end)
           end)))))

  (defun custom/gptel-converter (start-marker)
    "Custom converter to replace gptel--stream-convert-markdown->org.
START-MARKER is the buffer marker where the stream begins."
    ;; Return the closure that gptel expects
    (lambda (str)
      (gptel--convert-markdown->org str)))

  (when (executable-find "pandoc")
    (advice-add 'gptel--convert-markdown->org :override
                #'custom/gptel--convert-markdown->org)
    (advice-add 'gptel--stream-convert-markdown->org :override
                #'custom/gptel-converter)))

  ;; tool and reasoning blocks won't be processed as org syntax
  (with-eval-after-load 'org
    (add-to-list 'org-protecting-blocks "tool")
    (add-to-list 'org-protecting-blocks "reasoning"))

;; loading gptel and turning it on if an org buffer has the gptel
;; properties
(use-package org
  :hook (org-mode . (lambda ()
                      (when (save-excursion
                              (beginning-of-buffer)
                              (any (lambda (property)
                                     (org-entry-get (point) property))
                                   '("GPTEL_MODEL" "GPTEL_BACKEND"
                                     "GPTEL_SYSTEM" "GPTEL_TOOLS"
                                     "GPTEL_BOUNDS")))
                        (unless (featurep 'gptel)
                          (require 'gptel))
                        (gptel-mode 1)))))

(use-package gptel-agent
  :after gptel
  :demand
  :config (gptel-agent-update))

(use-package agent-shell
  :bind (:map agent-shell-mode-map
         ("RET" . newline)
         ("C-<return>" . agent-shell-submit))
  :custom (agent-shell-session-restore-verbosity 'first-last)
  :config
  (defvar custom/agent-shell-dot-subdir-directory
    (expand-file-name-user-share "agent-shell")
    "The directory path that will sotre agent-shell cached content.")

  (defun custom/agent-shell-dot-subdir-function (subdir)
    (file-name-concat custom/agent-shell-dot-subdir-directory
                      (file-truename subdir)))

  (setq agent-shell-dot-subdir-function
        #'custom/agent-shell-dot-subdir-function)
  (use-package meow
    :config
    (add-to-list 'meow-mode-state-list
                 '(agent-shell-viewport-view-mode . motion))))

(use-package agent-shell-consult
  :vc (:url "https://github.com/Gleek/agent-shell-consult")
  :after agent-shell
  :custom
  (agent-shell-consult-session-agents
   '(agent-shell-opencode-make-agent-config
     agent-shell-antigravity-make-agent-config)))

(use-package consult-gh
  :init
  (setq consult-gh-preview-major-mode 'org-mode)
  :custom
  (consult-gh-default-clone-directory "~/Projects/")
  (consult-gh-maxnum 100)
  :config
  (keymap-set consult-gh-topics-edit-mode-map "C-c C-c"
              #'consult-gh-ctrl-c-ctrl-c)
  (keymap-set consult-gh-topics-edit-mode-map "C-c C-k"
              #'consult-gh-topics-cancel)
  (dolist (map '(consult-gh-pr-view-mode-map
                 consult-gh-run-view-mode-map
                 consult-gh-misc-view-mode-map
                 consult-gh-repo-view-mode-map
                 consult-gh-issue-view-mode-map
                 consult-gh-commit-view-mode-map))
    (keymap-set (eval map) "C-c C-&"
                #'consult-gh-topics-open-in-browser))

  (dolist (map '(consult-gh-pr-view-mode-map
                 consult-gh-issue-view-mode-map))
    (keymap-set (eval map) "C-c C-+"
                #'consult-gh-topics-comment-create))

  (defun custom/consult-gh-revert (&optional ignore-auto noconfirm)
    "The `revert-buffer-function' for consult-gh topics."
    (ignore ignore-auto)
    (if noconfirm
        (consult-gh-refresh-view)
      (when (yes-or-no-p "Refresh the current topic?")
        (consult-gh-refresh-view))))
  (dolist (hook '(consult-gh-pr-view-mode-hook
                  consult-gh-run-view-mode-hook
                  consult-gh-misc-view-mode-hook
                  consult-gh-repo-view-mode-hook
                  consult-gh-issue-view-mode-hook
                  consult-gh-commit-view-mode-hook))
    (add-hook hook (lambda ()
                     (setq-local revert-buffer-function
                                 #'custom/consult-gh-revert)))))

(use-package consult-gh-transient
  :ensure nil
  :after consult-gh
  :demand
  :custom
  (consult-gh-default-interactive-command #'consult-gh-transient))

(use-package consult-gh-embark
  :after consult-gh
  :demand
  :config
  (consult-gh-embark-mode 1))

(use-package grep
  :custom (grep-use-headings t))

(use-package wgrep
  :bind (:map grep-mode-map
         ("C-x C-q" . wgrep-change-to-wgrep-mode))
  :custom (wgrep-auto-save-buffer t))

(setq mb-transient-install-dir
      (when (file-exists-p "~/Projects/emacs-mb-transient/")
        "~/Projects/emacs-mb-transient/"))
(setq mb-search-install-dir
      (when (file-exists-p "~/Projects/emacs-mb-search/")
        "~/Projects/emacs-mb-search/"))

(unless on-termux-p
  (use-package mb-transient
    :init
    (window-define-with-popup-frame mb-transient)
    (define-advice window-popup-mb-transient
        (:after nil remove-mode-line)
      (modify-frame-parameters nil '((width . 54)))
      (set-window-parameter nil 'mode-line-format 'none))
    :load-path mb-transient-install-dir
    :hook (mb-transient-exit . window-delete-popup-frame)
    :commands (mb-transient)
    :config
    (add-to-list 'vertico-multiform-commands
                 '(mb-transient--search (vertico-sort-function . nil))))

  (use-package mb-search
    :load-path mb-search-install-dir
    :commands (mb-search-annotation
               mb-search-area
               mb-search-artist
               mb-search-cdstub
               mb-search-event
               mb-search-instrument
               mb-search-label
               mb-search-place
               mb-search-recording
               mb-search-release
               mb-search-release-group
               mb-search-series
               mb-search-tag
               mb-search-url
               mb-search-work)
    :config
    (with-eval-after-load 'vertico
      (dolist (func '(mb-search-annotation
                      mb-search-area
                      mb-search-artist
                      mb-search-cdstub
                      mb-search-event
                      mb-search-instrument
                      mb-search-label
                      mb-search-place
                      mb-search-recording
                      mb-search-release
                      mb-search-release-group
                      mb-search-series
                      mb-search-tag
                      mb-search-url
                      mb-search-work))
        (add-to-list 'vertico-multiform-commands
                     `(,func (vertico-sort-function . nil)))))))

(use-package typst-ts-mode
  :hook (typst-ts-mode . (lambda () (run-hooks 'prog-mode-hook)))
  :init (add-to-list
         'treesit-language-source-alist
         '(typst . ("https://github.com/Ziqi-Yang/tree-sitter-typst")))
  :custom
  (typst-ts-indent-offset standard-indent)
  :bind (:map typst-ts-mode-map
         ("C-c C-x C-f" . custom/typst-emphasize))
  :config
  (add-to-list 'major-mode-remap-alist '(typst-mode . typst-ts-mode))
  (add-to-list 'display-buffer-alist '("\\*typst-ts-compilation\\*"
                                       (display-buffer--maybe-at-bottom)
                                       (window-height . 0.25)
                                       (dedicated . t)))
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 `((typst-ts-mode) .
                   ,(eglot-alternatives `("tinymist"
                                          "typst-lsp"
                                          ,typst-ts-lsp-download-path)))))
  (add-hook 'typst-ts-mode #'eglot-ensure)

  (defun custom/typst-emphasize (&optional char)
    "Insert or change a Typst markup emphasis using mnemonic characters.
If there is an active region, wrap or change its emphasis.
If there is no region, wrap the word at point or insert marker pairs.
CHAR selects the emphasis type:

  b   *bold*
  i   _italic_
  c   `code`
  s   #strike
  m   $math$
  SPC remove emphasis"
    (interactive
     "cTypst emphasis [b]old [i]talic [c]ode [s]trike [m]ath SPC remove:")
    (let ((typst-emphasis-alist
           '((?b . "*")
             (?i . "_")
             (?c . "`")
             (?s . "#strike")
             (?m . "$"))))
      (if (eq char ?\s)
          (let ((beg nil) (end nil))
            (if (use-region-p)
                (setq beg (region-beginning) end (region-end))
              (save-excursion
                (skip-chars-backward "[:alnum:]_-")
                (setq beg (point))
                (skip-chars-forward "[:alnum:]_-")
                (setq end (point))))
            (when (and beg end (> end beg))
              (let ((txt (buffer-substring-no-properties beg end)))
                (cond
                 ((string-match "\\`\\([*_`$]\\)\\(.+?\\)\\1\\'" txt)
                  (delete-region beg end)
                  (insert (match-string 2 txt)))
                 ((string-match "\\`#strike\\((.+?)\\|\\[(.+?)\\]\\)\\'" txt)
                  (delete-region beg end)
                  (insert (or (match-string 2 txt) (match-string 1 txt))))))))
        (if-let* ((marker (cdr (assq char typst-emphasis-alist))))
            (if (use-region-p)
                (let ((beg (region-beginning))
                      (end (copy-marker (region-end)))
                      (string (buffer-substring (region-beginning) (region-end))))
                  (while (and (> (length string) 1)
                              (let ((m (substring string 0 1)))
                                (and (equal m (substring string -1))
                                     (rassq m typst-emphasis-alist))))
                    (setq string (substring string 1 -1)))
                  (delete-region beg end)
                  (if (equal marker "#strike")
                      (insert "#strike[" string "]")
                    (insert marker string marker)))
              (if-let* ((bounds (bounds-of-thing-at-point 'word)))
                  (save-excursion
                    (goto-char (cdr bounds))
                    (if (equal marker "#strike")
                        (progn
                          (goto-char (car bounds))
                          (insert "#strike[")
                          (goto-char (cdr bounds))
                          (insert "]"))
                      (insert marker)
                      (goto-char (car bounds))
                      (insert marker)))
                (if (equal marker "#strike")
                    (progn
                      (insert "#strike[]")
                      (backward-char 1))
                  (insert marker marker)
                  (backward-char 1))))
          (user-error "No such Typst emphasis type for character: %c"
                      char))))))

(use-package typst-preview
  :after typst-ts-mode
  :demand
  :bind (:map typst-ts-mode-map
         ("C-c C-p" . typst-preview-mode)))

(use-package typst-overlay
  :hook (typst-ts-mode . typst-overlay-mode))
