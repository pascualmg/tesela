;;; tesela-honeycomb-test.el --- Tests for tesela-honeycomb.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The honeycomb pieces must be pure (the same SVG in batch and in a window) and
;; safe (data cannot inject markup), and each click area must be the same in the
;; SVG and in the zones.  All the data is invented.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tesela-honeycomb)
(require 'xml)

(defconst tesela-honeycomb-test--cells
  '((:id "web" :name "web" :icon web :sub "slow" :role warning)
    (:id "api" :name "api" :icon api :sub "ready" :role ok)
    (:id "auth" :name "auth" :icon auth :sub "off" :role faint)
    (:id "db" :name "db" :icon db :sub "no data")
    (:id "queue" :name "queue" :icon queue :sub "restarting" :role warning)
    (:id "mail" :name "mail" :icon mail :sub "off" :role faint)
    (:id "worker" :name "worker" :icon worker :sub "ready" :role ok))
  "Seven invented cells.")

(defun tesela-honeycomb-test--comb (&optional focus)
  "Return the comb of the seven cells, with FOCUS or with the first one in focus."
  (tesela-honeycomb-comb tesela-honeycomb-test--cells (or focus "web")))

(defun tesela-honeycomb-test--zone (id region)
  "Return the zone of REGION whose :id is ID."
  (seq-find (lambda (zone) (equal id (plist-get zone :id))) (plist-get region :zones)))

(defun tesela-honeycomb-test--count (part string)
  "Return how many times PART is in STRING."
  (1- (length (split-string string (regexp-quote part)))))

(defun tesela-honeycomb-test--inside-p (poly box)
  "Return non-nil when every corner of POLY is inside BOX."
  (pcase-let ((`(,x ,y ,w ,h) box))
    (cl-loop for (px py) on poly by #'cddr
             always (and (<= x px (+ x w)) (<= y py (+ y h))))))

;;;; Text and colours

(ert-deftest tesela-honeycomb-test-escape-never-signals ()
  "What is drawn comes from outside: a log, a status, a name.  A character XML
has no place for comes out as the replacement character, and the rest as it
was: nothing that arrives can stop the picture from being made."
  (dolist (nasty (list "\e[31mred\e[0m" "a\0b" "bell\a" "page\f" "\uFFFE"
                       (string 97 (unibyte-char-to-multibyte 200) 98)
                       (unibyte-string 97 200 98)))
    (let ((escaped (tesela-honeycomb-escape nasty)))
      (should (stringp escaped))
      (should (string-search "\uFFFD" escaped))
      (should-not (string-match-p "[\0-\10\13\14\16-\37]" escaped))))
  ;; what XML does take is left alone
  (should (equal "tab\there\nline\rreturn" (tesela-honeycomb-escape "tab\there\nline\rreturn")))
  (should (equal "año «ñ» 日本 😀" (tesela-honeycomb-escape "año «ñ» 日本 😀")))
  (should (equal "\uFFFD[31mred\uFFFD[0m &lt;b&gt;" (tesela-honeycomb-escape "\e[31mred\e[0m <b>")))
  (should (equal "42" (tesela-honeycomb-escape 42))))

(ert-deftest tesela-honeycomb-test-data-cannot-inject-markup ()
  (let ((content (plist-get (tesela-honeycomb-comb
                             '((:id "\"><b>" :name "<script>x()</script>" :sub "a\0<i>" :icon web)) nil)
                            :content)))
    (dolist (markup '("<script>" "<b>" "<i>"))
      (should-not (string-search markup content)))
    (should (string-search "&lt;script&gt;" content))
    (should (string-search "a\uFFFD&lt;i&gt;" content))))

(ert-deftest tesela-honeycomb-test-unknown-role-is-loud-not-black ()
  "A role missing from the palette shows in a loud colour, so a typo is seen.
Black on a dark board hid it."
  (should (equal tesela-honeycomb-missing-colour (tesela-honeycomb-color 'no-such-role)))
  (should-not (equal "#000000" (tesela-honeycomb-color 'no-such-role)))
  (should (equal "none" (tesela-honeycomb-color 'none)))
  (should (equal "#123456" (tesela-honeycomb-color "#123456")))
  ;; every role of the default palette has a colour of its own
  (dolist (pair tesela-honeycomb-palette)
    (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (tesela-honeycomb-color (car pair))))))

(ert-deftest tesela-honeycomb-test-a-text-of-wide-letters-is-wider ()
  "The width of a text goes by its letters, not by how many there are."
  (cl-flet ((width (text &optional bold) (tesela-honeycomb-text-width text 14 bold)))
    (should (> (width "mmm") (* 2 (width "iii"))))
    (should (> (width "map" t) (width "map")))
    (should (> (width "日本") (width "ab")))
    (should (zerop (width "")))
    (should (= (* 2 (width "map")) (tesela-honeycomb-text-width "map" 28)))))

;;;; The pieces

(ert-deftest tesela-honeycomb-test-icons ()
  (dolist (icon (tesela-honeycomb-icon-names))
    (should (tesela-honeycomb-icon-p icon))
    (should (string-match-p "<\\(path\\|rect\\|ellipse\\|circle\\)" (tesela-honeycomb-icon icon 0 0))))
  (should (memq 'db (tesela-honeycomb-icon-names)))
  (should-not (tesela-honeycomb-icon-p 'no-such-icon))
  ;; an unknown icon draws nothing rather than failing
  (should (stringp (tesela-honeycomb-icon 'no-such-icon 0 0))))

(ert-deftest tesela-honeycomb-test-a-fill-is-an-opaque-hexagon ()
  (let ((fill (tesela-honeycomb-fill 100 100 90 'background)))
    (should (string-prefix-p "<path d=\"M" fill))
    (should (string-search (tesela-honeycomb-color 'background) fill))
    (should-not (string-search "fill-opacity" fill))))

(ert-deftest tesela-honeycomb-test-a-pending-arrow-is-dashed ()
  (let ((pending (tesela-honeycomb-arrow 0 0 100 0 'warning t))
        (settled (tesela-honeycomb-arrow 0 0 100 0 'ok nil)))
    (should (string-search "stroke-dasharray" pending))
    (should-not (string-search "stroke-dasharray" settled))
    (dolist (arrow (list pending settled))
      (should (string-search "<path" arrow)))))

(ert-deftest tesela-honeycomb-test-a-box-never-says-well-what-it-does-not-know ()
  (let ((known (tesela-honeycomb-box 0 0 200 90 "web" 'ok '(("Running" . ok))))
        (unknown (tesela-honeycomb-box 0 0 200 90 "web")))
    (should (string-search ">web<" known))
    (should (string-search ">Running<" known))
    (should (string-search (tesela-honeycomb-color 'ok) known))
    (should (string-search (format "r=\"5\" fill=\"%s\"" (tesela-honeycomb-color 'faint)) unknown))
    (should-not (string-search (tesela-honeycomb-color 'ok) unknown))))

(ert-deftest tesela-honeycomb-test-the-focus-is-a-light-border ()
  "The state tints the whole cell, and the focus is a brighter border."
  (cl-flet ((cell (focus) (car (tesela-honeycomb-cell
                                '(:id "web" :name "web" :icon web :sub "ready" :role ok :tint ok
                                  :cx 300 :cy 300)
                                focus))))
    (dolist (focus '(nil t))
      (should (string-search (format "fill=\"%s\" fill-opacity" (tesela-honeycomb-color 'ok)) (cell focus))))
    (should (string-search (format "stroke=\"%s\"" (tesela-honeycomb-color 'text)) (cell t)))
    (should-not (string-search (format "stroke=\"%s\"" (tesela-honeycomb-color 'text)) (cell nil)))))

(ert-deftest tesela-honeycomb-test-a-cell-has-a-dot-for-each-check ()
  "The ones that pass are lit and the others hollow; one asleep shows none."
  (cl-flet ((cell (role) (car (tesela-honeycomb-cell
                               (list :id "web" :name "web" :sub "slow" :role role
                                     :checks '(t t nil t nil t) :cx 300 :cy 300)
                               nil))))
    (should (= 4 (tesela-honeycomb-test--count
                  (format "r=\"3.2\" fill=\"%s\"" (tesela-honeycomb-color 'ok)) (cell 'warning))))
    (should (= 2 (tesela-honeycomb-test--count "r=\"3.2\" fill=\"none\"" (cell 'warning))))
    (should-not (string-search "r=\"3.2\"" (cell 'faint)))))

(ert-deftest tesela-honeycomb-test-a-cell-takes-a-drawing-of-the-caller ()
  (should (string-search "<g transform=\"translate(30 40)\"><circle r=\"9\"/></g>"
                         (car (tesela-honeycomb-cell '(:id "a" :name "a" :cx 30 :cy 40
                                                       :extra "<circle r=\"9\"/>")
                                                     nil)))))

;;;; The honeycomb

(ert-deftest tesela-honeycomb-test-the-same-data-draws-the-same ()
  (should (equal (tesela-honeycomb-test--comb) (tesela-honeycomb-test--comb)))
  (should-not (equal (tesela-honeycomb-test--comb "web") (tesela-honeycomb-test--comb "api"))))

(ert-deftest tesela-honeycomb-test-it-is-xml ()
  "Each region is a document that can be parsed."
  (dolist (region (list (tesela-honeycomb-test--comb)
                        (tesela-honeycomb-header "A <title>" '("one & two" "three") nil 'error)
                        (tesela-honeycomb-footer '(:phrase "3 & 4" :caption "<ok>")
                                                 '(("RET" . "open") ("q" "quit" :action quit :button t)))))
    (with-temp-buffer
      (insert (tesela-honeycomb-svg region 600 'background))
      (should (eq 'svg (caar (xml-parse-region (point-min) (point-max))))))))

(ert-deftest tesela-honeycomb-test-a-click-area-is-in-the-drawing-and-in-the-zones ()
  (let* ((region (tesela-honeycomb-test--comb))
         (zone (tesela-honeycomb-test--zone "queue" region)))
    (should (string-search "data-id=\"queue\" data-action=\"open\"" (plist-get region :content)))
    (should (eq 'open (plist-get zone :action)))
    (should (= 12 (length (plist-get zone :poly))))
    (should (equal (mapcar (lambda (cell) (plist-get cell :id)) tesela-honeycomb-test--cells)
                   (mapcar (lambda (zone) (plist-get zone :id)) (plist-get region :zones))))))

(ert-deftest tesela-honeycomb-test-the-comb-is-as-large-as-its-cells ()
  "However many there are, all of them are inside the box."
  (dolist (count '(1 2 7 8 19 30))
    (let ((region (tesela-honeycomb-comb
                   (cl-loop for i below count collect (list :id (format "%d" i) :name "x")) nil)))
      (should (= count (length (plist-get region :zones))))
      (dolist (zone (plist-get region :zones))
        (should (tesela-honeycomb-test--inside-p (plist-get zone :poly) (plist-get region :box)))))))

(ert-deftest tesela-honeycomb-test-neighbours ()
  "The arrows of the keyboard go to the cell that is on that side."
  (let ((places (tesela-honeycomb-positions 7 0 0)))
    (cl-flet ((beside (index direction) (nth (tesela-honeycomb-neighbor places index direction) places)))
      (pcase-dolist (`(,direction ,axis ,sign) '((left car -1) (right car 1) (up cdr -1) (down cdr 1)))
        (should (> (* sign (funcall axis (beside 0 direction))) 0)))
      ;; and back
      (should (= 0 (tesela-honeycomb-neighbor places (tesela-honeycomb-neighbor places 0 'right) 'left))))
    (should-not (tesela-honeycomb-neighbor places (tesela-honeycomb-neighbor places 0 'right) 'right))
    (should-error (tesela-honeycomb-neighbor places 0 'sideways))))

(ert-deftest tesela-honeycomb-test-a-pixel-finds-its-zone ()
  "What is under the pointer is found at any size of the image."
  (let* ((region (tesela-honeycomb-test--comb)) (zones (plist-get region :zones)))
    (pcase-let ((`(,x ,y . ,_) (plist-get region :box)))
      (dolist (scale '(0.5 1.0 1.6))
        (dolist (zone zones)
          (let* ((poly (plist-get zone :poly))
                 (cx (/ (+ (nth 0 poly) (nth 6 poly)) 2.0)) (cy (/ (+ (nth 1 poly) (nth 7 poly)) 2.0)))
            (should (eq zone (tesela-honeycomb-zone-at zones x y scale (* scale (- cx x)) (* scale (- cy y)))))))
        (should-not (tesela-honeycomb-zone-at zones x y scale 0 0))))))

(ert-deftest tesela-honeycomb-test-an-image-has-its-hot-spots-in-pixels ()
  (pcase-let* ((region (tesela-honeycomb-test--comb))
               (`(,_ ,_ ,w ,h) (plist-get region :box))
               (`(,image ,_ ,_ ,width ,height) (tesela-honeycomb-image region 0.5 'background))
               (map (plist-get (cdr image) :map)))
    (should (eq 'svg (plist-get (cdr image) :type)))
    (should (equal (list (round (* 0.5 w)) (round (* 0.5 h))) (list width height)))
    (should (= 7 (length map)))
    (pcase-dolist (`((poly . ,points) ,id ,_) map)
      (should (stringp id))
      (should (tesela-honeycomb-test--inside-p (append points nil) (list 0 0 width height))))))

;;;; The header

(ert-deftest tesela-honeycomb-test-the-header-takes-a-role ()
  "A warning can shout in red; with none the title is as the text."
  (let ((loud (plist-get (tesela-honeycomb-header "Careful" "s" nil 'error) :content))
        (plain (plist-get (tesela-honeycomb-header "Shop" "s") :content)))
    (should (string-search (tesela-honeycomb-color 'error) loud))
    (should (string-search (tesela-honeycomb-color 'text) plain))
    (should-not (string-search (tesela-honeycomb-color 'error) plain))))

(ert-deftest tesela-honeycomb-test-the-header-is-as-wide-as-asked ()
  "A subtitle given in pieces wraps, and no piece of it is lost or split."
  (should (equal '(0 0 1200 110) (plist-get (tesela-honeycomb-header "t" "s") :box)))
  (let* ((pieces '("services 12" "running 7" "not ready 1" "failed 2" "stopped 1" "off 1" "sources 3"))
         (wide (tesela-honeycomb-header "t" pieces nil nil 2500))
         (narrow (tesela-honeycomb-header "t" pieces nil nil 420)))
    (should (equal '(0 0 2500 110) (plist-get wide :box)))
    (should (string-search "services 12 · running 7" (plist-get wide :content)))
    (should (= 420 (nth 2 (plist-get narrow :box))))
    (should (> (nth 3 (plist-get narrow :box)) 110))
    (dolist (piece pieces)
      (should (string-search piece (plist-get narrow :content)))))
  ;; a title too long is cut, never drawn outside
  (let ((content (plist-get (tesela-honeycomb-header (make-string 80 ?m) "s" nil nil 400) :content)))
    (should (string-search "…" content))
    (should-not (string-search (make-string 80 ?m) content))))

;;;; The footer

(defun tesela-honeycomb-test--keys (count)
  "Return COUNT keys of a footer that can be pressed, every other one a button."
  (cl-loop for i from 1 to count
           collect (list (format "k%d" i) (format "word%d" i)
                         :action (intern (format "act%d" i)) :button (cl-evenp i))))

(ert-deftest tesela-honeycomb-test-a-key-with-an-action-can-be-pressed ()
  "A plain hint stays quiet, and a button is drawn in a box of its own.
The :id of a zone is a string: Emacs takes a symbol for the prefix of a key."
  (let* ((region (tesela-honeycomb-footer nil '(("arrows" . "move") ("g" "refresh" :action refresh)
                                                ("a" "add" :action add :button t))))
         (zones (plist-get region :zones)))
    (should (equal '(refresh add) (mapcar (lambda (zone) (plist-get zone :action)) zones)))
    (should (equal '("refresh" "add") (mapcar (lambda (zone) (plist-get zone :id)) zones)))
    (should (string-search ">move<" (plist-get region :content)))
    ;; three key caps, and only one box
    (should (= 1 (tesela-honeycomb-test--count "height=\"34\"" (plist-get region :content))))))

(ert-deftest tesela-honeycomb-test-every-word-is-inside-its-button ()
  "Whatever its letters, a word ends short of the border of its button.
Reckoned by how many letters it had, «map» touched it."
  (dolist (word '("map" "mmmmmm" "WWW" "illicit" "indicators" "日本語"))
    (let* ((region (tesela-honeycomb-footer nil (list (list "i" word :action 'act :button t))))
           (content (plist-get region :content))
           (poly (plist-get (car (plist-get region :zones)) :poly)))
      (string-match (format "<text x=\"\\([0-9.]+\\)\"[^>]*text-anchor=\"middle\"[^>]*>%s<" word) content)
      (let ((middle (string-to-number (match-string 1 content)))
            (half (/ (tesela-honeycomb-text-width word 14 t) 2)))
        (should (<= (+ middle half 8) (nth 2 poly)))
        ;; nor does it touch the key
        (should (>= (- middle half) (+ (nth 0 poly) 9 (tesela-honeycomb--key-width "i"))))))))

(ert-deftest tesela-honeycomb-test-the-legend-wraps-inside-its-box ()
  "At any width every key is drawn, and pressed, inside the box of the footer."
  (dolist (width '(300 500 800 1200 2500))
    (let ((region (tesela-honeycomb-footer nil (tesela-honeycomb-test--keys 9) nil nil width)))
      (should (= 9 (length (plist-get region :zones))))
      (dotimes (i 9)
        (should (string-search (format ">word%d<" (1+ i)) (plist-get region :content))))
      (dolist (box (list (plist-get region :box) (plist-get region :keys-box)))
        (should (= width (nth 2 box)))
        (dolist (zone (plist-get region :zones))
          (should (tesela-honeycomb-test--inside-p (plist-get zone :poly) box))))
      ;; no two of them share a point
      (cl-loop for (a . others) on (mapcar (lambda (zone) (plist-get zone :poly)) (plist-get region :zones))
               do (dolist (b others)
                    (should (or (/= (nth 1 a) (nth 1 b)) (< (nth 2 a) (nth 0 b))))))))
  ;; in one line when there is room, and in more when there is not
  (should (equal '(0 748 2500 52) (plist-get (tesela-honeycomb-footer
                                              nil (tesela-honeycomb-test--keys 9) nil nil 2500)
                                             :keys-box)))
  (should (> (nth 3 (plist-get (tesela-honeycomb-footer nil (tesela-honeycomb-test--keys 9) nil nil 500)
                               :keys-box))
             52)))

(ert-deftest tesela-honeycomb-test-a-plain-hint-wraps-too ()
  (let ((content (plist-get (tesela-honeycomb-footer
                             nil (cl-loop for i from 1 to 12 collect (cons (format "k%d" i) "word"))
                             nil nil 500)
                            :content))
        (from 0))
    (while (string-match "<text x=\"\\([0-9.]+\\)\"" content from)
      (should (< (string-to-number (match-string 1 content)) (- 500 48)))
      (setq from (match-end 0)))))

(ert-deftest tesela-honeycomb-test-the-bubble-ends-where-the-width-does ()
  (dolist (width '(600 1200 2000))
    (should (string-search (format "x=\"48\" y=\"662\" width=\"%s\"" (- width 96))
                           (plist-get (tesela-honeycomb-footer '(:phrase "hello") nil nil nil width)
                                      :content)))))

(ert-deftest tesela-honeycomb-test-the-figure-is-of-the-caller ()
  "There is none unless one is given, and it is drawn as it is."
  (let ((figure "<circle data-mark=\"x\"/>"))
    (should-not (string-search "<path" (plist-get (tesela-honeycomb-footer '(:phrase "x") nil) :content)))
    (let ((content (plist-get (tesela-honeycomb-footer '(:phrase "3 running") nil nil figure) :content)))
      (should (string-search figure content))
      (should (string-search "3 running" content)))))

(provide 'tesela-honeycomb-test)
;;; tesela-honeycomb-test.el ends here
