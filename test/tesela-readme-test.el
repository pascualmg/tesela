;;; tesela-readme-test.el --- The examples of the README work -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Each example is read from the README and run as somebody who pastes it would.

;;; Code:

(require 'ert)
(load (expand-file-name "../doc/readme" (file-name-directory (or load-file-name buffer-file-name))) nil t)
(declare-function readme-examples "readme")
(declare-function readme-run "readme")

(ert-deftest tesela-readme-test-every-example-shows-something ()
  "It does in the buffer it opens, and leaves alone the one it is pasted in."
  (let ((examples (readme-examples)))
    (should (= 5 (length examples)))
    (dolist (example examples)
      (string-match "(pop-to-buffer \"\\([^\"]+\\)\")" example)
      (let ((name (match-string 1 example)))
        (with-temp-buffer
          (insert example)
          (eval-buffer)
          (should (equal example (buffer-string))))
        (with-current-buffer name
          (should (> (buffer-size) 0))
          (goto-char (point-min))
          (should (or (eq 'image (car-safe (get-text-property (point) 'display)))
                      (search-forward "web" nil t))))
        (kill-buffer name)))))

(ert-deftest tesela-readme-test-its-pictures-exist ()
  "Every picture it shows is there, and there is none that it does not show."
  (let* ((directory (file-name-directory (locate-library "tesela.el")))
         (shown (with-temp-buffer
                  (insert-file-contents (expand-file-name "README.md" directory))
                  (let (found)
                    (while (re-search-forward "](doc/\\([a-z]+\\.png\\))" nil t)
                      (push (match-string 1) found))
                    (sort found #'string<)))))
    (should (equal shown (directory-files (expand-file-name "doc" directory) nil "\\.png\\'")))))

(provide 'tesela-readme-test)
;;; tesela-readme-test.el ends here
