;;; tesela-test.el --- Tests for tesela.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests of the pieces, their two outputs and the rule of what is not known.
;; All the data is invented.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lisp-mnt)
(require 'tesela)

(defun tesela-test--within-p (string tree)
  "Return non-nil when STRING is part of any string of TREE."
  (cond ((stringp tree) (string-search string tree))
        ((consp tree) (or (tesela-test--within-p string (car tree))
                          (tesela-test--within-p string (cdr tree))))))

(defun tesela-test--plain (node &optional width)
  "Return the text of NODE, WIDTH columns wide, without its faces."
  (substring-no-properties (tesela-text node width)))

(defun tesela-test--colour (string position)
  "Return the foreground colour of the character of STRING at POSITION."
  (plist-get (get-text-property position 'face string) :foreground))

;;;; The tree

(ert-deftest tesela-test-version-is-that-of-the-header ()
  "The variable and the header say the same version."
  (should (equal tesela-version
                 (with-temp-buffer
                   (insert-file-contents (locate-library "tesela.el"))
                   (lm-version)))))

(ert-deftest tesela-test-a-node-is-type-properties-and-children ()
  (let ((node '(row (:label "a" :value "b") (child (:x 1)))))
    (should (eq 'row (tesela-type node)))
    (should (equal "a" (plist-get (tesela-props node) :label)))
    (should (equal '((child (:x 1))) (tesela-children node)))))

(ert-deftest tesela-test-a-role-gives-its-colour ()
  (should (equal (cdr (assq 'ok tesela-palette)) (tesela-color 'ok)))
  ;; one that is not there is that of the text
  (should (equal (tesela-color 'text) (tesela-color 'no-such-role)))
  (should (equal "#000000" (tesela-color 'ok '((ok . "#000000"))))))

(ert-deftest tesela-test-an-action-needs-a-key ()
  (should (tesela-validate '(button (:text "x" :key "r" :action ignore))))
  (should-error (tesela-validate '(button (:text "x" :action ignore))))
  ;; in a child too
  (should-error (tesela-validate '(card (:title "t") (button (:text "x" :action ignore))))))

;;;; What is not known

(ert-deftest tesela-test-nil-is-not-known ()
  (should (equal "?" (tesela-show nil)))
  (should (equal "412" (tesela-show "412")))
  (should (equal "7" (tesela-show 7)))
  (should (eq 'faint (tesela-role nil 'ok)))
  (should (eq 'ok (tesela-role "x" 'ok)))
  (should-not (tesela-known-p nil))
  (should (tesela-known-p 0)))

(ert-deftest tesela-test-not-known-is-said-in-both-outputs ()
  (dolist (node '((row (:label "disk" :value nil)) (bar (:label "disk" :pct nil))
                  (chip (:text nil :state ok)) (spark (:values nil))))
    (should (string-search "?" (tesela-test--plain node 24)))
    (let ((drawing (plist-get (tesela-svg node 200) :svg)))
      (should (tesela-test--within-p "?" drawing))
      ;; and never in the colour of what is well
      (should-not (tesela-test--within-p (tesela-color 'ok) drawing)))))

(ert-deftest tesela-test-a-chip-with-no-text-does-not-take-its-state ()
  (let ((known (tesela-text '(chip (:text "up to date" :state ok))))
        (unknown (tesela-text '(chip (:text nil :state error)))))
    (should (string-search "up to date" known))
    (should (equal (tesela-color 'ok) (tesela-test--colour known 1)))
    (should (equal (tesela-color 'faint) (tesela-test--colour unknown 1))))
  (let ((drawing (plist-get (tesela-svg '(chip (:text nil :state error)) 100) :svg)))
    (should (tesela-test--within-p (tesela-color 'faint) drawing))
    (should-not (tesela-test--within-p (tesela-color 'error) drawing))))

;;;; The pieces, as text

(ert-deftest tesela-test-bar ()
  (let ((half (tesela-test--plain '(bar (:pct 50)) 24)))
    (should (string-search "50%" half))
    (should (<= (abs (- (cl-count ?█ half) (cl-count ?░ half))) 1)))
  ;; it does not go out of 0 to 100
  (should (string-search " 100%" (tesela-test--plain '(bar (:pct 150)) 24)))
  (should (string-search " 0%" (tesela-test--plain '(bar (:pct -5)) 24)))
  ;; 90 used is bad, and 90 done is good
  (should (equal (tesela-color 'error)
                 (tesela-test--colour (tesela-text '(bar (:pct 90 :mode usage)) 24) 0)))
  (should (equal (tesela-color 'ok)
                 (tesela-test--colour (tesela-text '(bar (:pct 90 :mode progress)) 24) 0))))

(ert-deftest tesela-test-spark-and-button ()
  (should (equal "▁█▄" (tesela-test--plain '(spark (:values (0 7 3))))))
  (should (equal "[r restart]" (tesela-test--plain '(button (:text "restart" :key "r"))))))

(ert-deftest tesela-test-a-card-is-a-box-of-its-width ()
  "Every line is as wide as asked, whatever goes in it."
  (let ((node '(card (:title "a web server with a very long name" :state ok)
                     (row (:label "requests" :value "412"))
                     (group () (chip (:text "restart pending" :state warning))
                            (chip (:text "certificate expiring" :state warning))
                            (chip (:text "3 errors" :state error)))
                     (bar (:label "disk" :pct 73))
                     (spark (:values (1 4 2 6 3)))
                     (button (:text "restart" :key "r" :action ignore)))))
    (dolist (width '(20 28 34 48 60))
      (let ((lines (split-string (tesela-test--plain node width) "\n")))
        (should (string-prefix-p "╭─ a web" (car lines)))
        (should (string-prefix-p "╰" (car (last lines))))
        (dolist (line lines)
          (should (= width (string-width line))))))
    (should (string-search "412" (tesela-test--plain node 34)))
    (should (string-search "73%" (tesela-test--plain node 34)))))

(ert-deftest tesela-test-the-focus-changes-the-border ()
  (should (equal (tesela-color 'focus)
                 (tesela-test--colour (tesela-text '(card (:title "t" :focus t)) 20) 0)))
  (should (equal (tesela-color 'border)
                 (tesela-test--colour (tesela-text '(card (:title "t")) 20) 0))))

;;;; The pieces, drawn

(ert-deftest tesela-test-a-drawn-card-has-its-buttons-as-zones ()
  (let ((region (tesela-svg '(card (:title "web" :focus t)
                                   (bar (:label "disk" :pct 63))
                                   (group () (button (:text "restart" :key "r" :action restart))))
                            340)))
    (should (tesela-test--within-p "web" (plist-get region :svg)))
    (should (tesela-test--within-p "63%" (plist-get region :svg)))
    (should (integerp (plist-get region :height)))
    (should (= 1 (length (plist-get region :zones))))))

(ert-deftest tesela-test-a-button-can-be-pressed-as-text-too ()
  (let* ((pressed nil)
         (node (list 'card '(:title "web")
                     (list 'button (list :text "restart" :key "r" :action (lambda () (setq pressed t)))))))
    (with-temp-buffer
      (insert (tesela-text node 40))
      (goto-char (point-min))
      (forward-button 1)
      (should (looking-at-p (regexp-quote "[r restart]")))
      (push-button)
      (should pressed))))

(ert-deftest tesela-test-a-card-that-is-off-cannot-be-pressed ()
  "Not in its drawing nor in its text, and nothing in it is in green."
  (let* ((node '(card (:title "web" :state faint :off t)
                     (bar (:label "disk" :pct nil))
                     (button (:text "restart" :key "r" :action restart))))
         (region (tesela-svg node 340)))
    (should-not (plist-get region :zones))
    (should-not (tesela-test--within-p (tesela-color 'ok) (plist-get region :svg)))
    (with-temp-buffer
      (insert (tesela-text node 40))
      (should (string-search "[r restart]" (buffer-string)))
      (should-not (next-button (point-min))))))

(ert-deftest tesela-test-a-group-goes-on-in-the-next-line ()
  (let ((node '(card (:title "x")
                     (group () (chip (:text "restart pending" :state warning))
                            (chip (:text "certificate expiring" :state warning))
                            (chip (:text "3 errors" :state error))))))
    (should (> (tesela-height node 200) (tesela-height node 700)))
    (should (= (tesela-height node 200) (plist-get (tesela-svg node 200) :height)))))

(ert-deftest tesela-test-the-image-is-made-by-hand-and-used-again ()
  (tesela-clear-cache)
  (let* ((node '(row (:label "x" :value "1")))
         (image (tesela-image node 200)))
    (should (eq 'image (car image)))
    (should (eq 'svg (plist-get (cdr image) :type)))
    (should (= 1 (plist-get (cdr image) :scale)))
    ;; the very same object, or Emacs would keep a copy for each repaint
    (should (eq image (tesela-image node 200)))
    (should-not (eq image (tesela-image '(row (:value "2")) 200)))))

(ert-deftest tesela-test-a-hot-spot-is-not-the-prefix-of-a-key ()
  "The name of each one is a string, or its click would not be a <mouse-1>."
  (tesela-clear-cache)
  (pcase-dolist (`(,_ ,name . ,_)
                 (plist-get (cdr (tesela-image '(button (:text "restart" :key "r" :action restart)))) :map))
    (should (stringp name))))

(ert-deftest tesela-test-the-cache-does-not-grow-for-ever ()
  (tesela-clear-cache)
  (let ((tesela-cache-limit 8))
    (dotimes (n 60)
      (tesela-image (list 'row (list :value (number-to-string n))) 200))
    (should (<= (hash-table-count tesela--cache) (1+ tesela-cache-limit)))))

;;;; The grid

(defmacro tesela-test--on-a-screen (&rest body)
  "Run BODY in an empty buffer as if there were a screen that draws images."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'tesela-graphic-p) #'always))
     (with-temp-buffer
       (tesela-clear-cache)
       ,@body)))

(ert-deftest tesela-test-a-card-changes-in-its-place ()
  (tesela-test--on-a-screen
    (tesela-grid '((a . (bar (:label "d" :pct 10))) (b . (bar (:label "d" :pct 20)))) 300)
    (should (= 2 (length tesela-grid--cards)))
    (let ((image (get-text-property (point-min) 'display))
          (other (plist-get (tesela-grid--card 'b) :start)))
      (should (eq 'image (car image)))
      (should (= 100 (plist-get (cdr image) :ascent)))
      (should (tesela-grid-update 'a '(bar (:label "d" :pct 90))))
      (should-not (eq image (get-text-property (point-min) 'display)))
      (should (equal '(bar (:label "d" :pct 90)) (plist-get (tesela-grid--card 'a) :node)))
      (should (equal other (plist-get (tesela-grid--card 'b) :start))))
    ;; the same again is no change
    (should-not (tesela-grid-update 'a '(bar (:label "d" :pct 90))))))

(ert-deftest tesela-test-a-row-is-of-one-height ()
  "A card that grows when its data arrives makes the others of its row as tall."
  (tesela-test--on-a-screen
    (tesela-grid '((a . (card (:title "a") (row (:value "…"))))
                   (b . (card (:title "b") (row (:value "…")))))
                 300 nil nil 2)
    (cl-flet ((height (id) (plist-get (tesela-grid--card id) :min-height)))
      (let ((before (height 'a)))
        (tesela-grid-update
         'a '(card (:title "a") (row (:value "one")) (row (:value "two")) (row (:value "three"))
                   (button (:key "r" :text "restart"))))
        (should (> (height 'a) before))
        (should (= (height 'a) (height 'b)))))))

(ert-deftest tesela-test-repainting-does-not-pile-images-up ()
  (tesela-test--on-a-screen
    (let ((tesela-cache-limit 32))
      (tesela-grid '((a . (bar (:label "d" :pct 0)))) 300)
      (dotimes (n 60)
        (tesela-grid-update 'a (list 'bar (list :label "d" :pct n))))
      (should (<= (hash-table-count tesela--cache) (1+ tesela-cache-limit))))))

(ert-deftest tesela-test-in-a-terminal-the-grid-is-text ()
  (with-temp-buffer
    (tesela-clear-cache)
    (tesela-grid '((a . (card (:title "one") (bar (:label "disk" :pct 10))))
                   (b . (card (:title "two") (bar (:label "disk" :pct 90)))))
                 300 nil nil 2)
    ;; both in the same row
    (should (string-match-p "one.*two" (car (split-string (buffer-string) "\n"))))
    (should (string-search "90%" (buffer-string)))
    (should (tesela-grid-update 'a '(card (:title "one") (bar (:label "disk" :pct 44)))))
    (should (string-search "44%" (buffer-string)))))

(provide 'tesela-test)
;;; tesela-test.el ends here
