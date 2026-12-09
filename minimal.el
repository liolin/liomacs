;;; init.el --- liomacs  -*- lexical-binding: t; -*-

(use-package emacs
  :ensure nil
  :bind
  (("M-o" . other-window)
   ("M-j" . duplicate-dwim)
   ("M-g r" . recentf)
   ("M-s g" . grep)
   ("M-s f" . find-name-dired)
   ("C-x C-b" . ibuffer)
   ("RET" . newline-and-indent)
   ("C-z" . nil)
   ("C-x C-z" . nil)
   ("C-x C-k RET" . nil)
   ("<f5>" . display-line-numbers-mode))
  :custom
  (ad-redefinition-action 'accept)
  (column-number-mode nil) ;; maybe enable?
  (line-number-mode nil)
  (completion-ignore-case t)
  (completions-detailed t)
  (completions-format 'one-column)
  (delete-by-moving-to-trash t)
  (display-line-numbers-width 3)
  (display-line-numbers-widen t)
  (delete-selection-mode 1)
  (enable-recursive minibuffers t)
  (find-ls-option '("-exec ls -ldh {} +" . "-ldh"))  ; find-dired results with human readable sizes
  (frame-resize-pixelwise t)
  (global-auto-revert-non-file-buffers t)
  (help-window-select t)
  (history-length 300)
  (inhibit-startup-message t)
  (initial-scratch-message "")
  (ispell-dictionary "en_US")
  (kill-do-not-save-duplicates t)
  (create-lockfiles nil)   ; No backup files
  (make-backup-files nil)  ; No backup files
  (backup-inhibited t)     ; No backup files
  (pixel-scroll-precision-mode t)
  (pixel-scroll-precision-use-momentum nil)
  (ring-bell-function 'ignore)
  (read-answer-short t)
  (recentf-max-saved-items 300)
  (recentf-max-menu-items 15)
  (recentf-auto-cleanup (if (daemonp) 300 'never))
  (recentf-exclude (list "^/\\(?:ssh\\|su\\|sudo\\)?:"))
  (remote-file-name-inhibit-delete-by-moving-to-trash t)
  (remote-file-name-inhibit-auto-save t)
  (resize-mini-windows 'grow-only)
  (ring-bell-function #'ignore)
  (savehist-save-minibuffer-history t)
  (savehist-additional-variables
   '(kill-ring                            ; clipboard
     register-alist                       ; macros
     mark-ring global-mark-ring           ; marks
     search-ring regexp-search-ring))     ; searches
  (save-place-file (expand-file-name "saveplace" user-emacs-directory))
  (save-place-limit 600)
  (set-mark-command-repeat-pop t) ; So we can use C-u C-SPC C-SPC C-SPC... instead of C-u C-SPC C-u C-SPC...
  (split-width-threshold 170)     ; TODO: Do I want this: So vertical splits are preferred
  (split-height-threshold nil)    ; TODO: Do I want this
  (shr-use-colors nil)
  (switch-to-buffer-obey-display-actions t)
  (indent-tabs-mode nil)
  (tab-always-indent 'complete)
  (tab-width 4)
  (tab-bar-close-button-show nil)
  (tab-bar-new-button-show nil)
  (tab-bar-tab-hints nil)
  (treesit-font-lock-level 4)
  (truncate-lines t)
  (undo-limit (* 13 160000))
  (undo-strong-limit (* 13 240000))
  (undo-outer-limit (* 13 24000000))
  (use-dialog-box nil)
  (use-file-dialog nil)
  (use-short-answers nil)
  (visible-bell nil)
  (window-combination-resize t)
  (window-resize-pixelwise nil)
  (xref-search-program 'ripgrep)
  (grep-command "rg -nS --no-heading ")
  (grep-find-ignored-directories
   '("SCCS" "RCS" "CVS" "MCVS" ".src" ".svn" ".git" ".hg" ".bzr" "_MTN" "_darcs" "{arch}" "node_modules" "build" "dist"))
  (show-trailing-whitespace t)

  :config
  ;; Thanks to Thanos Apollo.
  ;; https://thanosapollo.org/posts/use-emacs-everywhere/
  (defun thanos/wtype-text (text)
    "Process TEXT for wtype, handling newlines properly."
    (let* ((has-final-newline (string-match-p "\n$" text))
           (lines (split-string text "\n"))
           (last-idx (1- (length lines))))
      (string-join
       (cl-loop for line in lines
                for i from 0
                collect (cond
                         ;; Last line without final newline
                         ((and (= i last-idx) (not has-final-newline))
                          (format "wtype -s 350 \"%s\""
                                  (replace-regexp-in-string "\"" "\\\\\"" line)))
                         ;; Any other line
                         (t
                          (format "wtype -s 350 \"%s\" && wtype -k Return"
                                  (replace-regexp-in-string "\"" "\\\\\"" line)))))
       " && ")))

  (defun thanos/type ()
    "Launch a temporary frame with a clean buffer for typing."
    (interactive)
    (let ((frame (make-frame '((name . "emacs-float")
                               (fullscreen . 0)
                               (undecorated . t)
                               (width . 70)
                               (height . 20))))
          (buf (get-buffer-create "emacs-float")))
      (select-frame frame)
      (switch-to-buffer buf)
      (erase-buffer)
      (org-mode)
      (setq-local header-line-format
                  (format " %s to insert text or %s to cancel."
                          (propertize "C-c C-c" 'face 'help-key-binding)
                          (propertize "C-c C-k" 'face 'help-key-binding)))
      (local-set-key (kbd "C-c C-k")
                     (lambda () (interactive)
                       (kill-new (buffer-string))
                       (delete-frame)))
      (local-set-key (kbd "C-c C-c")
                     (lambda () (interactive)
                       (start-process-shell-command
                        "wtype" nil
                        (thanos/wtype-text (buffer-string)))
                       (delete-frame)))))

  (require 'ansi-color)
  (defun liomacs/display-ansi-colors ()
    "Renders ANSI escape color codes in current buffer."
    (interactive)
    (ansi-color-apply-on-region (point-min) (point-max)))

  ;; Makes everything accept utf-8 as default, so buffers with tsx and so
  ;; won't ask for encoding (because undecided-unix) every single keystroke
  (modify-coding-system-alist 'file "" 'utf-8)

  ;; Save manual customizations to other file than init.el
  (setq custom-file (locate-user-emacs-file "custom-vars.el"))
  (load custom-file 'noerror 'nomessage)

  (setq display-line-numbers-type 'visual)
  (add-hook 'prog-mode-hook #'display-line-numbers-mode)
  (add-hook 'text-mode-hook #'display-line-numbers-mode)

  ;; Add option "d" to whenever using C-x s or C-x C-c, allowing a quick preview
  ;; of the diff of what you're asked to save.
  (add-to-list 'save-some-buffers-action-alist
               (list "d"
                     (lambda (buffer) (diff-buffer-with-file (buffer-file-name buffer)))
                     "show diff between the buffer and its file"))

  ;; On Terminal: changes the vertical separator to a full vertical line
  ;;              and truncation symbol to a right arrow
  (set-display-table-slot standard-display-table 'vertical-border ?\u2502)
  (set-display-table-slot standard-display-table 'truncation ?\u2192)

  ;; Runs 'private.el' after Emacs inits
  (add-hook 'after-init-hook
            (lambda ()
              (let ((private-file (expand-file-name "private.el" user-emacs-directory)))
                (when (file-exists-p private-file)
                  (load private-file)))))

  (add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
  (require 'dispatcher)

  ;; Add MELPA
  (require 'package)
  (setq package-native-compile t)
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
  (add-to-list 'package-archives '("nongnu" . "https://elpa.nongnu.org/nongnu") t)
  (package-initialize)

  :init
  (set-window-margins (selected-window) 2 0)

  (toggle-frame-maximized)
  (select-frame-set-input-focus (selected-frame))
  (global-auto-revert-mode 1)
  (recentf-mode 1)
  (repeat-mode 1)
  (savehist-mode 1)
  (save-place-mode 1)
  (winner-mode)
  (xterm-mouse-mode 1)
  (file-name-shadow-mode 1) ; allows us to type a new path without having to delete the current one

  (with-current-buffer (get-buffer-create "*scratch*")
    (insert (format ";;
;; Loading time : %s
;; Packages     : %s
;;
"
                    (emacs-init-time)
                    (number-to-string (length package-activated-list))))))


(use-package evil
  :ensure t
  :custom
  (evil-want-integration t)
  (evil-want-keybinding nil)
  (evil-want-C-u-scroll t)
  (evil-want-C-i-jump t)
  :config
  (evil-define-key 'normal org-mode-map (kbd "<tab>") #'org-cycle)
  (evil-mode 1))
