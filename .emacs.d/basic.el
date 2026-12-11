;; -*- lexical-binding: nil; -*-

;; This file is supposed to be for basic editing-related settings
;; that I would like whenever using Emacs on any machine.


(setopt inhibit-startup-screen t)
(setopt menu-bar-mode nil)
(setopt tool-bar-mode nil)

(setopt mouse-wheel-progressive-speed nil)
(setopt mouse-wheel-scroll-amount '(3 ((shift) . 1) ((control))))
(setopt scroll-conservatively 1000)

(setopt column-number-mode t)
(setopt indent-tabs-mode nil)
(setopt make-backup-files nil)
(setopt markdown-enable-math t)
(setopt require-final-newline t)
(setopt ring-bell-function 'ignore)
(setopt save-interprogram-paste-before-kill t)
(setopt sentence-end-double-space nil)
(setopt show-paren-mode t)
(setopt show-trailing-whitespace t)
(setopt vc-follow-symlinks t)
(setopt isearch-lazy-count t)

;; I forgot why I needed to put these lines. Probably because Windows
;; is stupid and doesn't use UTF-8 by default.
(set-language-environment "UTF-8")
(set-default-coding-systems 'utf-8)

;; This does not seem to actually obey what's in ~/.editorconfig a lot
;; of the time. I'm not sure why.
(editorconfig-mode 1)

;; Make C-w work like in Bash: kill back to the previous whitespace.
;; With an active region, kill the region instead (Emacs's usual C-w).
;; To get the old behavior of Emacs's C-w, you can use C-x C-x C-w
;; (i.e., activate the region between point and the last mark, then kill
;; it). This code and some of this comment was written by Claude Opus
;; 5.5.
(defun my-unix-word-rubout ()
  "Kill back to the previous whitespace, like C-w in Bash."
  (interactive)
  (let ((end (point)))
    (skip-chars-backward " \t\n\r")   ; 1. back over any whitespace
    (skip-chars-backward "^ \t\n\r")  ; 2. back over the word (^ = "not")
    (kill-region end (point))))

(defun my-kill-region-or-word-rubout ()
  (interactive)
  (if (use-region-p)
      (kill-region (region-beginning) (region-end))
    (my-unix-word-rubout)))

(global-set-key (kbd "C-w") #'my-kill-region-or-word-rubout)

;; hunspell provides better spelling suggestions in my opinion.
;; To get hunspell on Windows, first install
;; msys2 (https://www.msys2.org/), then follow the instructions
;; in this answer https://emacs.stackexchange.com/a/45752/31094
;; to get hunspell installed via msys2 (the instructions
;; are for aspell but it's very similar). Once hunspell is
;; installed, the configuration below should automatically work.
;; Also it is kind of bizarre that Emacs (which in all other areas
;; eschews the Unix philosophy) is the one that needs
;; an external program to do spell checking, whereas Vim comes
;; with its own (very excellent -- way better than hunspell)
;; spell checker.
(let ((spell-program-location (if (eq system-type 'windows-nt)
                                  "C:/msys64/mingw64/bin/hunspell.exe"
                                  "/usr/bin/hunspell")))
    (when (file-exists-p spell-program-location)
        (setopt ispell-program-name spell-program-location)
        (setenv "DICTIONARY" "en_US")))

(add-hook 'text-mode-hook 'flyspell-mode)
(add-hook 'text-mode-hook 'word-wrap-whitespace-mode)
(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)
(add-hook 'prog-mode-hook 'flyspell-prog-mode)

;; Emacs already binds C-; to flyspell-auto-correct-previous-word.
;; However, in my experience this command has a couple of bugs:
;; 1. Sometimes it shifts the screen as if I had typed C-l or something.
;; 2. It often misses misspelled words (that actually have a red squiggly
;;    underline) that are closer to point and tries to fix words farther
;;    away from point.
;; 3. Possibly related to the bug in (1), if I have multiple copies of
;;    the same buffer (at different locations) open in different panes,
;;    then the pane that I am not in will also be shifted.
;; I may eventually need to roll my own elisp code to get the behavior I
;; want (basically Vim's insert-mode C-x C-s), but I did notice while
;; playing around that flyspell mode has this other command to look
;; backwards to fix a spelling mistake, so I'll be trying it for now.
(eval-after-load "flyspell"
    '(define-key flyspell-mode-map (kbd "C-;")
         'flyspell-check-previous-highlighted-word))
