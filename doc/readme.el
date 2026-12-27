;;; readme.el --- The examples of the README, taken from it -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The README is the only place where its examples are written.  The tests run
;; them from there, and so does what draws its pictures.

;;; Code:

(defconst readme-root
  (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "Where the README is.")

(defun readme-examples ()
  "Return the examples of the README that need tesela, in order, as strings."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "README.md" readme-root))
    (let (found)
      (while (re-search-forward "^```elisp\n\\((require 'tesela\\(?:.\\|\n\\)*?\\)```$" nil t)
        (push (match-string-no-properties 1) found))
      (nreverse found))))

(defun readme-run (example)
  "Evaluate EXAMPLE, a string, as somebody who pastes it in a buffer would."
  (with-temp-buffer
    (insert example)
    (eval-buffer)))

(provide 'readme)
;;; readme.el ends here
