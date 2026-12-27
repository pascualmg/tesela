;;; pictures.el --- Draw the pictures of the README -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Loaded by `doc/pictures' in a graphical Emacs with no configuration.  It runs
;; the examples of the README one after another and photographs each window.

;;; Code:

(require 'readme)
(require 'tesela)
(require 'tesela-honeycomb)

(defconst pictures-directory (file-name-directory load-file-name)
  "Where the pictures go.")

(defun pictures-say (format-string &rest arguments)
  "Write to the terminal FORMAT-STRING with ARGUMENTS."
  (princ (concat (apply #'format format-string arguments) "\n") #'external-debugging-output))

(defun pictures-shoot (name show)
  "Photograph what the function SHOW leaves in the window as NAME.png."
  (message nil)
  (switch-to-buffer "*scratch*")
  (delete-other-windows)
  (set-face-background 'default (tesela-honeycomb-color 'background))
  (funcall show)
  (delete-other-windows)
  (setq mode-line-format nil)
  (goto-char (point-min))
  (redisplay t)
  (sit-for 1)
  (pcase-let ((`(,wide . ,high) (window-text-pixel-size))
              (`(,left ,top . ,_) (window-inside-pixel-edges))
              (file (expand-file-name (concat name ".png") pictures-directory)))
    (with-temp-buffer
      (unless (eq 0 (call-process "scrot" nil t nil "-o" "-a"
                                  (format "%d,%d,%d,%d" left top wide high) file))
        (error "Scrot could not draw %s, %S: %s" name (list left top wide high) (buffer-string)))))
  (pictures-say "doc/%s.png" name))

(defun pictures-draw ()
  "Draw them all, and end Emacs."
  (condition-case problem
      (let ((examples (readme-examples)))
        (pictures-shoot "honeycomb" (lambda () (readme-run (nth 0 examples))))
        (pictures-shoot "map" (lambda () (readme-run (nth 1 examples))))
        (pictures-shoot "cards" (lambda ()
                                  (set-face-background 'default (tesela-color 'background))
                                  (readme-run (nth 3 examples))
                                  (goto-char (point-max))
                                  (when (bolp) (delete-char -1))))
        (pictures-shoot "indicators"
                        (lambda ()
                          (load (expand-file-name "shop.el" pictures-directory) nil t)
                          (shop-numbers 1240))))
    (error (pictures-say "pictures: %S" problem) (kill-emacs 1)))
  (kill-emacs 0))

(declare-function shop-numbers "shop")

(setq inhibit-startup-screen t frame-resize-pixelwise t ring-bell-function #'ignore)
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(fringe-mode 0)
(blink-cursor-mode -1)
(setq-default cursor-type nil)
(setq split-width-threshold nil)
(set-frame-position nil 0 0)
(set-frame-size nil 1280 1280 t)
(run-with-timer 1 nil #'pictures-draw)

(provide 'pictures)
;;; pictures.el ends here
