;;; tesela-kpi-test.el --- Tests for tesela-kpi.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; What an indicator says must be true whatever arrives (what is not known is
;; never a zero, a colour never goes alone), and what is drawn must be readable
;; at any width: no text out of its piece, cut, or on top of another.  To see
;; that without a screen, the tests read the SVG back and measure every text with
;; the widths the layer itself uses, which are those of the widest font there may
;; be.  All the data is invented.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'xml)
(require 'tesela-kpi)

;;;; Invented data

(defconst tesela-kpi-test--covered
  '(:id "covered" :label "Lines the tests run" :short "Covered" :value 32.6 :unit "%" :max 100
    :target 40 :better up :history (("2026-12-20" . 29.8) ("2026-12-27" . 32.6))
    :note "6,520 of 20,000")
  "An indicator with all there can be.")

(defconst tesela-kpi-test--green
  '(:id "green" :label "Projects in green" :format pips :value 3 :max 4 :better up
    :parts ((:id "web" :label "web" :state ok) (:label "api" :state ok) (:label "search" :state ok)
            (:id "orders" :label "orders" :state error :note "4 failing")))
  "How many out of how many.")

(defconst tesela-kpi-test--comb
  '((:id "web" :label "web" :value 64 :unit "%" :target 60 :note "350 tests")
    (:id "api" :label "api" :value 48 :unit "%" :target 60 :note "420 tests")
    (:id "auth" :label "warehouse-stock-tracker" :value 83 :unit "%" :target 80)
    (:id "search" :label "search" :value 0 :unit "%" :target 60 :better up
     :history (("2026-12-20" . 25) ("2026-12-27" . 0)))
    (:id "mail" :label "mail" :value nil :unit "%" :target 60 :note "not measured")
    (:id "pay" :label "payments" :value 100 :unit "%" :target 100)
    (:id "stock" :label "stock" :value 7.4 :unit "%"))
  "Several of the same, one not known.")

(defconst tesela-kpi-test--faults
  '((:id "f.api" :label "api" :value 4 :better down) (:id "f.none" :label "mail" :value nil)
    (:id "f.web" :label "web" :value 9 :better down :target 3 :note "2 of them urgent")
    (:id "f.pay" :label "payments" :value 0 :better down))
  "A ranking that comes out of order.")

(defconst tesela-kpi-test--trend
  '(:id "trend" :label "All the shop" :value 41.5 :unit "%" :target 60 :better up
    :history (("2026-10-04" . 18) ("2026-11-01" . 21) ("2026-11-29" . 33.5) ("2026-12-27" . 41.5)))
  "One with a long history.")

(defconst tesela-kpi-test--board
  (list :title "The shop, in numbers" :subtitle "Measured 3 hours ago"
        :indicators (list tesela-kpi-test--covered tesela-kpi-test--green
                          '(:id "push" :label "Minutes from a push to an answer" :value 7.5 :unit "min"
                            :better down :target 8 :history (("2026-12-20" . 9) ("2026-12-27" . 7.5)))
                          '(:id "none" :label "Pages with no accessibility fault" :value nil :unit "%"
                            :target 90 :note "not measured yet"))
        :sections
        (list (list :title "By service" :format 'honey :indicators tesela-kpi-test--comb)
              (list :title "Known faults" :format 'ranking :indicators tesela-kpi-test--faults)
              (list :title "In green" :format 'pips :indicators (list tesela-kpi-test--green))
              (list :title "In time" :format 'trend
                    :indicators (list tesela-kpi-test--trend
                                      '(:id "one" :label "Mutations noticed" :value 71 :unit "%" :history nil)))
              (list :title "At a glance" :format 'strip
                    :indicators (list tesela-kpi-test--covered tesela-kpi-test--green))
              (list :title "In tiles" :format 'tile :indicators tesela-kpi-test--comb)))
  "A board with the six formats.")

(defconst tesela-kpi-test--awkward
  (list :title "A board whose title is longer than what there is room for in a telephone"
        :indicators
        (list '(:id "a" :label "Percentage of the endpoints whose contract is verified by an automatic test"
                :value 99.97 :unit "%" :target 100 :better up :state warning
                :history (("2025-12-20" . 98.1) ("2026-12-27" . 99.97))
                :note "a note that is long enough to need more than one line, and then some more")
              '(:id "b" :label "Requests" :value 123456789 :unit "requests/s" :better up
                :history (("2026-12-27T10:00:00" . 100000000) ("2026-12-27T16:20:00" . 123456789)))
              '(:id "c" :label "Balance" :value -42.5 :unit "€" :better up :target 0
                :history (("2026-12-20" . 10) ("2026-12-27" . -42.5)))
              (list :id "d" :label "Many of many" :format 'pips
                    :parts (append (make-list 26 '(:label "one" :state ok))
                                   '((:label "payments-reconciliation-worker" :state error
                                      :note "cannot reach the database of the other side")
                                     (:label "mail" :state warning :note "slow") (:label "search")))))
        :sections
        (list (list :title "A section whose title does not fit in a line when there is only one column"
                    :format 'honey
                    :indicators '((:id "h1" :label "over" :value 250 :unit "%" :target 300 :better down)
                                  (:id "h2" :label "under" :value -20 :unit "%" :target -5)
                                  (:id "h3" :label "no full" :value 123456 :unit "files")
                                  (:id "h4" :label "日本語のサービス" :value 50 :unit "%" :state error)
                                  (:id "h5" :label "a<b>&\"c\"" :value 99.97 :unit "%" :target 100
                                   :better up :history (("2026-12-20" . 99.9) ("2026-12-27" . 99.97)))))
              (list :title "Ranking" :format 'ranking
                    :indicators '((:id "r1" :label "warehouse-stock-tracker-legacy" :value 123456
                                   :unit "files" :target 200000
                                   :note "a note that says what it has to say in more words than it needs")
                                  (:id "r2" :label "payments" :value 0.4 :unit "files" :target 5)
                                  (:id "r3" :label "negative" :value -5)))
              (list :title "Trends" :format 'trend
                    :indicators
                    (list '(:id "t1" :label "With holes" :value nil :target 5 :better up
                            :history (("2026-01-01" . 3) ("2026-02-01" . nil) ("2026-03-01" . 4)
                                      ("2026-04-01" . 2) ("2026-12-01" . nil)))
                          (list :id "t2" :label "Many" :value 1000 :unit "requests" :target 1001
                                :history (cl-loop for i from 1 to 60
                                                  collect (cons (+ 1735686000 (* i 604800))
                                                                (if (= i 60) 1000 (+ 900 (mod (* i 37) 80))))))
                          '(:id "t3" :label "Below zero" :value -3 :unit "°C" :target -10 :better down
                            :history (("2026-12-20" . 4) ("2026-12-27" . -3)))
                          '(:id "t4" :label "Never" :value nil :history nil :note "not measured")
                          '(:id "t5" :label "Undated" :value 5 :history ((nil . 1) (nil . 9) (nil . 5)))
                          '(:id "t6" :label "Flat" :value 5 :history (("2026-12-20" . 5) ("2026-12-27" . 5)))))
              (list :title "Strip" :format 'strip
                    :indicators '((:id "s1" :label "Percentage of the endpoints" :value 99.97 :unit "%"
                                   :history (("2026-12-20" . 98.1) ("2026-12-27" . 99.97)))
                                  (:id "s2" :label "R" :value 123456789 :unit "requests/s" :better up
                                   :history (("2026-12-20" . 1) ("2026-12-27" . 123456789)))
                                  (:id "s3" :label "notifications" :value nil)))))
  "A board with all that is hard to draw.")

(defconst tesela-kpi-test--light
  '((background . "#f7f7fb") (cell . "#ffffff") (cell2 . "#fffffe") (line . "#c9cdd8")
    (text . "#1c1f27") (mid . "#565d6d") (faint . "#6b7281") (focus . "#6b4fd8")
    (warning . "#a86400") (ok . "#2f7d3b") (error . "#c23b3a"))
  "A palette whose colours are all different from those of the other two layers.")

(defconst tesela-kpi-test--widths '(360 390 600 768 1024 1280 1920 2560 5120)
  "From a telephone to an ultrawide screen.")

;;;; Reading a drawing back

(defun tesela-kpi-test--tree (region)
  "Return the drawing of REGION as the tree of its elements."
  (with-temp-buffer
    (insert (tesela-honeycomb-svg region))
    (car (xml-parse-region (point-min) (point-max)))))

(defun tesela-kpi-test--walk (node x y piece call)
  "Go through NODE, whose origin is at X,Y, and CALL each element below it.
CALL gets the element, where its origin is and PIECE, the box it is in: that of
the nearest group that has a frame."
  (when (consp node)
    (let ((move (xml-get-attribute-or-nil node 'transform)))
      (when (and move (string-match "translate(\\([-0-9.]+\\) \\([-0-9.]+\\))" move))
        (setq x (+ x (string-to-number (match-string 1 move)))
              y (+ y (string-to-number (match-string 2 move)))))
      (let ((frame (seq-find (lambda (child) (and (consp child) (eq 'rect (car child))
                                                  (equal "12" (xml-get-attribute child 'rx))))
                             (xml-node-children node))))
        (when frame
          (setq piece (list x y (+ x (tesela-kpi-test--number frame 'x 0) (tesela-kpi-test--number frame 'width 0))
                            (+ y (tesela-kpi-test--number frame 'y 0) (tesela-kpi-test--number frame 'height 0))))))
      (funcall call node x y piece)
      (dolist (child (xml-node-children node)) (tesela-kpi-test--walk child x y piece call)))))

(defun tesela-kpi-test--number (node attribute missing)
  "Return ATTRIBUTE of NODE as a number, or MISSING when it does not have it."
  (let ((value (xml-get-attribute-or-nil node attribute)))
    (if value (string-to-number value) missing)))

(defun tesela-kpi-test--said (node)
  "Return all the text there is in NODE."
  (if (stringp node) node (mapconcat #'tesela-kpi-test--said (xml-node-children node) "")))

(defun tesela-kpi-test--text-wide (node size bold)
  "Return how wide the text of NODE is, SIZE high and BOLD unless it says otherwise."
  (let ((size (tesela-kpi-test--number node 'font-size size))
        (bold (if (xml-get-attribute-or-nil node 'font-weight)
                  (> (tesela-kpi-test--number node 'font-weight 400) 500) bold)))
    (apply #'+ (tesela-kpi-test--number node 'dx 0)
           (mapcar (lambda (child) (if (stringp child) (tesela-honeycomb-text-width child size bold)
                                     (tesela-kpi-test--text-wide child size bold)))
                   (xml-node-children node)))))

(defun tesela-kpi-test--texts (region)
  "Return the texts of REGION, each as (TEXT LEFT TOP RIGHT BOTTOM PIECE)."
  (let (texts)
    (tesela-kpi-test--walk
     (tesela-kpi-test--tree region) 0 0 nil
     (lambda (node x y piece)
       (when (eq 'text (car node))
         (let* ((size (tesela-kpi-test--number node 'font-size 0))
                (wide (tesela-kpi-test--text-wide node size nil))
                (x (+ x (tesela-kpi-test--number node 'x 0)
                      (pcase (xml-get-attribute node 'text-anchor)
                        ("middle" (/ wide -2.0)) ("end" (- wide)) (_ 0))))
                (y (+ y (tesela-kpi-test--number node 'y 0))))
           (push (list (tesela-kpi-test--said node) x (- y (* 0.74 size)) (+ x wide) (+ y (* 0.2 size)) piece)
                 texts)))))
    (nreverse texts)))

(defun tesela-kpi-test--trouble (region)
  "Return what cannot be read in REGION: texts that leave their piece or collide."
  (pcase-let ((texts (tesela-kpi-test--texts region))
              (`(,_ ,_ ,width ,height) (plist-get region :box))
              (trouble nil))
    (cl-loop for ((text left top right bottom piece) . rest) on texts
             for (from up to down) = (or piece (list 0 0 width height))
             do (when (or (< left (- from 0.5)) (> right (+ to 0.5)) (< top (- up 0.5)) (> bottom (+ down 0.5)))
                  (push (list 'out text) trouble))
             (pcase-dolist (`(,other ,left* ,top* ,right* ,bottom* . ,_) rest)
               (when (and (< left* (- right 0.5)) (< left (- right* 0.5))
                          (< top* (- bottom 0.5)) (< top (- bottom* 0.5)))
                 (push (list 'over text other) trouble))))
    trouble))

(defun tesela-kpi-test--say (region)
  "Return all that is written in REGION, a line for each text."
  (mapconcat #'car (tesela-kpi-test--texts region) "\n"))

(defun tesela-kpi-test--shapes (region)
  "Return every element of REGION that is not text, with its attributes."
  (let (shapes)
    (tesela-kpi-test--walk (tesela-kpi-test--tree region) 0 0 nil
                           (lambda (node x y _)
                             (when (memq (car node) '(path circle rect))
                               (push (append (list (car node) (cons 'at (cons x y))) (cadr node)) shapes))))
    (nreverse shapes)))

(defun tesela-kpi-test--filled (region role &optional opacity)
  "Return the paths of REGION filled in ROLE, solid ones unless with OPACITY."
  (seq-filter (lambda (shape)
                (and (eq 'path (car shape))
                     (equal (tesela-honeycomb-color role (tesela-kpi-palette)) (alist-get 'fill shape))
                     (equal opacity (alist-get 'fill-opacity shape))))
              (tesela-kpi-test--shapes region)))

(defun tesela-kpi-test--start (shape)
  "Return the (X . Y) where the path SHAPE begins, in the units of its region."
  (let ((at (alist-get 'at shape)) (d (alist-get 'd shape)))
    (string-match "\\`M\\([-0-9.]+\\) \\([-0-9.]+\\)" d)
    (cons (+ (car at) (string-to-number (match-string 1 d))) (+ (cdr at) (string-to-number (match-string 2 d))))))

(defun tesela-kpi-test--plain (text)
  "Return TEXT without its properties."
  (substring-no-properties text))

(defmacro tesela-kpi-test--same-zones (name shown &rest data)
  "Check that NAME draws the zones that it writes as buttons, those in SHOWN.
DATA is what both of its functions are called with, before the width."
  (declare (indent 2))
  `(let* ((region (,(intern (format "tesela-kpi-%s" name)) ,@data 700))
          (text (,(intern (format "tesela-kpi-%s-text" name)) ,@data 70))
          (pair (lambda (zone) (format "%s %s" (plist-get zone :id) (plist-get zone :action))))
          (zones (sort (mapcar pair (plist-get region :zones)) #'string<))
          drawn written)
     (tesela-kpi-test--walk (tesela-kpi-test--tree region) 0 0 nil
                            (lambda (node _x _y _piece)
                              (when-let* ((id (xml-get-attribute-or-nil node 'data-id)))
                                (push (format "%s %s" id (xml-get-attribute node 'data-action)) drawn))))
     (with-temp-buffer
       (insert text)
       (let ((button (next-button (point-min) t)))
         (while button
           (push (funcall pair (button-get button 'tesela-kpi-zone)) written)
           (setq button (next-button (button-start button))))))
     (should (equal zones (sort (copy-sequence ,shown) #'string<)))
     (should (equal zones (sort drawn #'string<)))
     (should (equal zones (sort written #'string<)))))

;;;; What can be read

(ert-deftest tesela-kpi-test-nothing-is-cut-and-nothing-is-on-top ()
  "At any width, every text is inside its piece and none is on another."
  (dolist (board (list tesela-kpi-test--board tesela-kpi-test--awkward))
    (dolist (width tesela-kpi-test--widths)
      (let ((region (tesela-kpi-board board width)))
        (should (equal (list width nil) (list width (tesela-kpi-test--trouble region))))
        (should (= width (nth 2 (plist-get region :box))))))))

(ert-deftest tesela-kpi-test-the-names-are-whole ()
  "Nothing that is given is left out at any width: no ellipsis, and all is there."
  (dolist (width tesela-kpi-test--widths)
    (let ((said (tesela-kpi-test--say (tesela-kpi-board tesela-kpi-test--board width))))
      (should-not (string-search "…" said))
      (dolist (word '("The shop, in numbers" "Lines the tests run" "Minutes from a push to an answer"
                      "warehouse-stock-tracker" "payments" "2 of them urgent" "6,520 of 20,000"
                      "orders: 4 failing" "first measure" "target 40%"))
        (should (string-search (replace-regexp-in-string "[ \n]" "" word)
                               (replace-regexp-in-string "[ \n\u00a0]" "" said)))))))

(ert-deftest tesela-kpi-test-a-name-that-is-too-long-says-it-was-cut ()
  "A name with no room for it is parted and ends in an ellipsis, inside its cell."
  (let* ((kpi (list :id "x" :label (make-string 90 ?w) :value 50 :unit "%"))
         (region (tesela-kpi-honey (list kpi) 200)))
    (should (string-search "…" (tesela-kpi-test--say region)))
    (should-not (tesela-kpi-test--trouble region))
    ;; and the whole of it comes up over the cell
    (should (string-search (make-string 90 ?w) (plist-get (car (plist-get region :zones)) :help)))))

(ert-deftest tesela-kpi-test-a-word-is-parted-only-when-it-does-not-fit ()
  "Text goes to the next line at its spaces and after its hyphens."
  (should (equal '("one two" "three") (tesela-kpi--wrap "one two three" 50 10 nil)))
  (should (equal '("warehouse-" "stock-tracker") (tesela-kpi--wrap "warehouse-stock-tracker" 85 10 nil)))
  (should-not (tesela-kpi--wrap "incomprehensibilities" 50 10 nil))
  (should (< 1 (length (tesela-kpi--wrap "incomprehensibilities" 50 10 nil t))))
  (should (equal "incomprehensibilities"
                 (string-join (tesela-kpi--wrap "incomprehensibilities" 50 10 nil t) ""))))

;;;; What is not known

(ert-deftest tesela-kpi-test-the-unknown-is-never-a-zero ()
  "An unknown value is «?» in every format, in both outputs, and nothing is filled."
  (dolist (value (list nil "7" 0.0e+NaN 1.0e+INF -1.0e+INF 'x))
    (let ((kpi (list :id "a" :label "web" :value value :unit "%" :max 100 :better 'up)))
      (should-not (tesela-kpi-value kpi))
      (should-not (tesela-kpi-level kpi))
      (dolist (region (list (tesela-kpi-tile kpi 300) (tesela-kpi-honey (list kpi) 300)
                            (tesela-kpi-ranking (list kpi) 300) (tesela-kpi-trend kpi 300)
                            (tesela-kpi-strip (list kpi) 300)))
        (should (string-search "?" (tesela-kpi-test--say region)))
        (should-not (string-match-p "[0-9]" (tesela-kpi-test--say region)))
        (should-not (string-search "tesela-honey" (plist-get region :content)))
        (should-not (tesela-kpi-test--filled region 'accent)))
      (dolist (text (list (tesela-kpi-tile-text kpi 60) (tesela-kpi-honey-text (list kpi) 60)
                          (tesela-kpi-ranking-text (list kpi) 60) (tesela-kpi-trend-text kpi 60)
                          (tesela-kpi-strip-text (list kpi) 60)))
        (should (string-search "?" text))
        (should-not (string-match-p "[0-9█░]" text))))))

(ert-deftest tesela-kpi-test-a-zero-is-not-unknown ()
  "Zero is a number: it is written, and what is dashed is only the unknown."
  (let ((zero '(:label "web" :value 0 :unit "%")) (unknown '(:label "web" :value nil :unit "%")))
    (should (string-search "0" (tesela-kpi-test--say (tesela-kpi-honey (list zero) 300))))
    (should-not (string-search "tesela-honey" (plist-get (tesela-kpi-honey (list zero) 300) :content)))
    (should-not (string-search "dasharray" (plist-get (tesela-kpi-honey (list zero) 300) :content)))
    (should (string-search "dasharray" (plist-get (tesela-kpi-honey (list unknown) 300) :content)))))

(ert-deftest tesela-kpi-test-the-unknown-is-in-no-count ()
  "A part whose state is not known is drawn, and is in neither of the two numbers."
  (let ((kpi '(:label "In green" :parts ((:label "a" :state ok) (:label "b" :state ok)
                                         (:label "c" :state error) (:label "d") (:label "e" :state nil)))))
    (should (= 2 (tesela-kpi-value kpi)))
    (should (= 3 (tesela-kpi-full kpi)))
    (should (equal "2\u00a0of\u00a03" (tesela-kpi-figure kpi)))
    (should (string-search "2of 3" (tesela-kpi-test--say (tesela-kpi-pips kpi 300))))
    ;; the two that are not known are named, with a question mark
    (should (string-search "d: ?" (tesela-kpi-test--say (tesela-kpi-pips kpi 300))))
    (should (string-search "e: ?" (tesela-kpi-test--plain (tesela-kpi-pips-text kpi 60)))))
  ;; when not one of them is known, nor is how many are right: it is not a zero
  (let ((kpi '(:label "In green" :parts ((:label "a") (:label "b")))))
    (should-not (tesela-kpi-value kpi))
    (should (equal "?" (tesela-kpi-figure kpi)))
    (should-not (string-match-p "[0-9]" (tesela-kpi-test--say (tesela-kpi-pips kpi 300)))))
  ;; what the one that measures says goes before what can be counted
  (should (equal "7\u00a0of\u00a08"
                 (tesela-kpi-figure '(:value 7 :max 8 :parts ((:label "a" :state ok) (:label "b")))))))

(ert-deftest tesela-kpi-test-how-many-with-no-parts ()
  "How many out of how many is said without its parts too, and none is made up."
  (let ((region (tesela-kpi-pips '(:label "In green" :value 7 :max 8) 300)))
    (should (string-search "7of 8" (tesela-kpi-test--say region)))
    (should-not (tesela-kpi-test--filled region 'ok "1")))
  (dolist (text (list (tesela-kpi-pips-text '(:label "x" :value 7 :max 8) 60)
                      ;; in a strip too, that has all sorts
                      (tesela-kpi-strip-text '((:label "x" :value 7 :max 8 :format pips)) 60)))
    (should (string-search "7 of 8" (string-replace "\u00a0" " " text)))))

;;;; How it is written

(ert-deftest tesela-kpi-test-the-numbers ()
  "A number is short, has its thousands parted and never loses what it says."
  (pcase-dolist (`(,value . ,text)
                 '((0 . "0") (7 . "7") (7.0 . "7") (32.64 . "32.6") (99.5 . "99.5") (100.4 . "100")
                   (1284 . "1,284") (6520 . "6,520") (20000 . "20,000") (128000 . "128K")
                   (99999.7 . "100K") (999999 . "1M") (1200000 . "1.2M") (4210000 . "4.21M")
                   (123456789 . "123M") (2500000000 . "2.5G") (-42.5 . "−42.5") (-1284 . "−1,284")
                   (0.042 . "0.042") (0.5 . "0.5") (0.0004 . "<0.001") (nil . "?")))
    (should (equal (cons value text) (cons value (tesela-kpi-number value))))))

(ert-deftest tesela-kpi-test-a-number-is-not-rounded-to-a-mark-it-is-not-at ()
  "What is almost full, or almost at its target, is not written as if it were."
  (should (equal "99.97%" (tesela-kpi-figure '(:value 99.97 :unit "%"))))
  (should (equal "99.99%" (tesela-kpi-figure '(:value 99.9999 :unit "%"))))
  (should (equal "39.98%" (tesela-kpi-figure '(:value 39.98 :unit "%" :target 40))))
  (should (equal "40%" (tesela-kpi-figure '(:value 39.98 :unit "%"))))
  (should (equal "100%" (tesela-kpi-figure '(:value 100 :unit "%")))))

(ert-deftest tesela-kpi-test-better-and-worse-are-words ()
  "A change has its arrow, its sign and a word: the colour is never alone."
  (pcase-dolist (`(,better ,from ,to ,sign ,word ,role)
                 '((up 8 11 "▲ +3" "better" ok) (up 11 8 "▼ −3" "worse" error)
                   (down 8 11 "▲ +3" "worse" error) (down 11 8 "▼ −3" "better" ok)))
    (let* ((kpi (list :label "x" :value to :better better
                      :history (list (cons "2026-12-20" from) (cons "2026-12-27" to))))
           (say (concat (substring sign 2) " " word))
           (text (tesela-kpi-tile-text kpi 60)))
      (dolist (region (list (tesela-kpi-tile kpi 300) (tesela-kpi-trend kpi 300)
                            (tesela-kpi-strip (list kpi) 300)
                            (tesela-kpi-honey (list (append '(:unit "%") kpi)) 300)))
        (should (string-search say (tesela-kpi-test--say region)))
        (should (tesela-kpi-test--filled region role)))
      (should (string-search (concat sign " " word) text))
      (should (equal (tesela-color role (tesela-kpi-palette))
                     (plist-get (get-text-property (string-search sign text) 'face text) :foreground)))))
  ;; with nobody saying which way is good, there is a sign and no judgement
  (let ((say (tesela-kpi-say '(:label "x" :value 11 :history (("2026-12-20" . 8) ("2026-12-27" . 11))))))
    (should (string-search "+3 since 20" say))
    (should-not (string-match-p "better\\|worse" say)))
  (should (string-search "no change" (tesela-kpi-say '(:label "x" :value 29.8 :better up
                                                       :history (("2026-12-20" . 29.8) ("2026-12-27" . 29.8)))))))

(ert-deftest tesela-kpi-test-the-measures ()
  "The value is the last of the history, whether or not it comes in it."
  (cl-flet ((values (&rest kpi) (mapcar #'cdr (tesela-kpi-measures kpi))))
    (should (equal '(29.8 32.6) (values :value 32.6 :history '(("2026-12-20" . 29.8) ("2026-12-27" . 32.6)))))
    ;; out of order
    (should (equal '(29.8 32.6) (values :value 32.6 :history '(("2026-12-27" . 32.6) ("2026-12-20" . 29.8)))))
    ;; one that ends before: the value came after it
    (should (equal '(29.8 32.6) (values :value 32.6 :history '(("2026-12-20" . 29.8)))))
    ;; the last one is of the day it was measured, and was rounded in another way
    (should (equal '(29.8 32.6) (values :value 32.6 :at "2026-12-27T16:20:00+01:00"
                                       :history '(("2026-12-20" . 29.8) ("2026-12-27" . 32.58)))))
    ;; one worth the same on another day is another measure: nothing changed since then
    (should (equal '(29.8 32.6 32.6) (values :value 32.6 :at "2026-12-27T16:20:00+01:00"
                                            :history '(("2026-12-13" . 29.8) ("2026-12-20" . 32.6)))))
    ;; two of the same day are two when they say their hours
    (should (equal '(29.8 32.6) (values :value 32.6 :at "2026-12-27T16:20:00+01:00"
                                       :history '(("2026-12-27T09:00:00+01:00" . 29.8)))))
    ;; not knowing it now is the last thing that is known of it
    (should (equal '(29.8 nil) (values :value nil :history '(("2026-12-20" . 29.8)))))
    (should (equal '(32.6) (values :value 32.6))))
  (should-not (tesela-kpi-change '(:value nil :better up :history (("2026-12-20" . 29.8)))))
  (should-not (tesela-kpi-change '(:value 29.8)))
  ;; one that was not known in between is not what it is compared with
  (should (= 2 (plist-get (tesela-kpi-change '(:value 10 :history (("2026-12-13" . 8) ("2026-12-20" . nil)
                                                                   ("2026-12-27" . 10))))
                          :by)))
  ;; what the machine leaves over is not a change
  (should (eq 'same (plist-get (tesela-kpi-change (list :value (+ 0.1 0.2) :better 'up :history '((nil . 0.3)))) :so))))

(ert-deftest tesela-kpi-test-the-first-measure ()
  "With one measure there is a dot and it is said: no line, and no change made up."
  (dolist (kpi '((:label "x" :value 71 :unit "%" :history nil)
                 (:label "x" :value 71 :unit "%" :history (("2026-12-27" . 71)))))
    (let ((region (tesela-kpi-trend kpi 400)))
      (should (string-search "first measure" (tesela-kpi-test--say region)))
      (should (= 1 (seq-count (lambda (shape) (equal "4.6" (alist-get 'r shape)))
                              (tesela-kpi-test--shapes region))))
      (should-not (seq-some (lambda (shape)
                              (equal (tesela-honeycomb-color 'accent (tesela-kpi-palette))
                                     (alist-get 'stroke shape)))
                            (tesela-kpi-test--shapes region))))
    (should (string-search "first measure" (tesela-kpi-test--say (tesela-kpi-tile kpi 300))))
    (should (string-search "first measure" (tesela-kpi-trend-text kpi 60))))
  ;; one that keeps no history does not say so
  (should-not (string-search "first" (tesela-kpi-test--say (tesela-kpi-tile '(:label "x" :value 71) 300)))))

(ert-deftest tesela-kpi-test-the-dates ()
  "A day is short; the year is said when it is another and the hour within a day."
  (cl-flet ((day (when beside) (string-replace "\u00a0" " " (tesela-kpi--day (tesela-kpi--time when) (tesela-kpi--time beside)))))
    (should (equal "20 Dec" (day "2026-12-20" "2026-12-27")))
    (should (equal "20 Dec 2025" (day "2025-12-20" "2026-12-27")))
    (should (equal "09:05" (day "2026-12-27T09:05:00" "2026-12-27T16:20:00")))
    ;; a date with no hour does not say it was at midnight
    (should (equal "27 Dec" (day "2026-12-27" "2026-12-27T16:20:00"))))
  (should-not (tesela-kpi--time "yesterday"))
  (should-not (tesela-kpi--time nil)))

(ert-deftest tesela-kpi-test-the-words-can-be-others ()
  "Every word it writes can be replaced, and how its numbers are written too."
  (let* ((tesela-kpi-words '((better . "mejor") (since . "desde el %s") (hour . "desde las %s") (target . "objetivo %s")
                             (of . "%s de %s") (percent . "%s %%") (number . "1.234,5")
                             (months . "ene feb mar abr may jun jul ago sep oct nov dic")))
         (region (tesela-kpi-board tesela-kpi-test--board 900))
         (said (string-replace "\u00a0" " " (tesela-kpi-test--say region))))
    (dolist (words '("+2,8 mejordesde el 20 dic" "objetivo 40 %" "3de 4"))
      (should (string-search words said)))
    (should (equal "6.520" (tesela-kpi-number 6520)))
    ;; an hour is not said like a day
    (should (string-search "desde las 09:05"
                           (tesela-kpi-say '(:label "x" :value 2 :history (("2026-12-27T09:05:00" . 1)
                                                                         ("2026-12-27T16:20:00" . 2))))))
    ;; one that is missing is said in English
    (should (string-search "first measure" said))))

;;;; Honey

(defun tesela-kpi-test--level (value &rest more)
  "Return how high the honey of a cell with VALUE is, from 0 to 1, or nil.
MORE is the rest of its data."
  (let* ((region (tesela-kpi-honey (list (append (list :label "x" :value value :unit "%") more)) 300))
         (honey (car (or (tesela-kpi-test--filled region 'accent ".3")
                         (tesela-kpi-test--filled region 'accent ".4")))))
    (when honey
      ;; the wall of a cell of radius 97, from its rounded top to its rounded bottom
      (let ((half (* 0.955 97)) (middle (cddr (assq 'at honey))))
        (/ (- half (- (cdr (tesela-kpi-test--start honey)) middle)) (* 2 half))))))

(ert-deftest tesela-kpi-test-the-level-is-a-height ()
  "The honey is as high as the value says, half way up when it is the half."
  (dolist (value '(10 25 50 75 90))
    (should (< (abs (- (/ value 100.0) (tesela-kpi-test--level value))) 0.02)))
  (should-not (tesela-kpi-test--level 0))
  ;; of a :max of its own
  (should (< (abs (- 0.5 (tesela-kpi-test--level 4 :max 8))) 0.02))
  ;; what goes over it is full, and what goes under it is empty
  (should (= (tesela-kpi-test--level 100) (tesela-kpi-test--level 250)))
  (should-not (tesela-kpi-test--level -20))
  ;; one that cannot be full has no level: only its number
  (let ((region (tesela-kpi-honey '((:label "x" :value 12 :unit "files")) 300)))
    (should-not (string-search "tesela-honey" (plist-get region :content)))
    (should (string-search "12files" (tesela-kpi-test--say region)))))

(ert-deftest tesela-kpi-test-the-target-has-its-mark ()
  "The notches are at the height of the target, on both walls, and it says when it is reached."
  (cl-flet ((notch (target)
              (let ((shape (seq-find (lambda (shape) (string-match-p "\\`M[-0-9.]+ [-0-9.]+h[0-9.]+M" (or (alist-get 'd shape) "")))
                                     (tesela-kpi-test--shapes
                                      (tesela-kpi-honey (list (list :label "x" :value 10 :unit "%" :target target)) 300)))))
                (and shape (- (cdr (tesela-kpi-test--start shape)) (cddr (assq 'at shape)))))))
    (should (< (abs (notch 50)) 0.5))
    (should (< (notch 80) (notch 50) (notch 20)))
    (should-not (notch nil)))
  (let ((reached '(:label "x" :value 64 :unit "%" :target 60)) (not-yet '(:label "x" :value 40 :unit "%" :target 60)))
    (should (tesela-kpi-reached-p reached))
    (should-not (tesela-kpi-reached-p not-yet))
    (should (tesela-kpi-reached-p '(:value 7 :target 8 :better down)))
    (should-not (tesela-kpi-reached-p '(:value nil :target 8 :better down)))
    ;; the tick is a shape, and in text a sign; in a small cell there is only the tick
    (cl-flet ((ticks (kpi count) (seq-count (lambda (shape)
                                              (equal (tesela-honeycomb-color 'ok (tesela-kpi-palette))
                                                     (alist-get 'stroke shape)))
                                            (tesela-kpi-test--shapes
                                             (tesela-kpi-honey (make-list count kpi) 334)))))
      (dolist (count '(1 7))
        (should (= count (ticks reached count)))
        (should (= 0 (ticks not-yet count)))))
    (should (string-search "✓ target 60%" (tesela-kpi-honey-text (list reached) 70)))
    (should-not (string-search "✓" (tesela-kpi-honey-text (list not-yet) 70)))))

(ert-deftest tesela-kpi-test-a-comb-for-each-width ()
  "The cells are whole hexagons in rows that fit, as large as they can be."
  (dolist (count '(1 2 3 4 5 7 11 19 30))
    (dolist (width '(300 334 760 2500))
      (let* ((kpis (cl-loop for i below count collect (list :id (format "k%d" i) :label (format "k%d" i) :value i :unit "%")))
             (region (tesela-kpi-honey kpis width))
             (zones (plist-get region :zones)))
        (should (= count (length zones)))
        (pcase-let ((`(,_ ,_ ,_ ,height) (plist-get region :box)))
          (dolist (zone zones)
            (cl-loop for (x y) on (plist-get zone :poly) by #'cddr
                     do (should (<= 0 x width)) (should (<= 0 y height)))))
        ;; no cell is on another: the middle of each is in its own zone alone
        (dolist (zone zones)
          (let* ((poly (plist-get zone :poly))
                 (x (/ (cl-loop for (x _) on poly by #'cddr sum x) 6.0))
                 (y (/ (cl-loop for (_ y) on poly by #'cddr sum y) 6.0)))
            (should (= 1 (seq-count (lambda (other) (tesela-honeycomb--inside (plist-get other :poly) x y)) zones))))))))
  ;; several are a comb and not a row, however wide it is
  (should (< 1 (length (cddr (tesela-kpi--comb tesela-kpi-test--comb 3000)))))
  ;; in a telephone the names of the cells still fit whole
  (should-not (string-search "…" (tesela-kpi-test--say (tesela-kpi-honey tesela-kpi-test--comb 304)))))

;;;; The other formats

(ert-deftest tesela-kpi-test-the-ranking ()
  "It is in order, its bars begin together and have one scale, and the unknown goes last."
  (dolist (width '(600 260))
    (let* ((region (tesela-kpi-ranking tesela-kpi-test--faults width))
           (bars (tesela-kpi-test--filled region 'accent))
           (long (mapcar (lambda (bar) (string-match "h\\([0-9.]+\\)q\\([0-9.]+\\)" (alist-get 'd bar))
                           (+ (string-to-number (match-string 1 (alist-get 'd bar)))
                              (string-to-number (match-string 2 (alist-get 'd bar)))))
                         bars)))
      (should (equal '("f.web" "f.api" "f.pay" "f.none")
                     (mapcar (lambda (zone) (plist-get zone :id)) (plist-get region :zones))))
      ;; neither the zero nor the unknown has a bar
      (should (= 2 (length bars)))
      (should (= (car (tesela-kpi-test--start (car bars))) (car (tesela-kpi-test--start (cadr bars)))))
      (should (< (abs (- (/ 9 4.0) (/ (car long) (cadr long)))) 0.02))))
  (let ((lines (split-string (tesela-kpi-test--plain (tesela-kpi-ranking-text tesela-kpi-test--faults 80)) "\n")))
    (should (equal '("web" "api" "payments" "mail")
                   (mapcar (lambda (line) (car (split-string line " "))) lines)))
    (should (= 1 (length (delete-dups (mapcar (lambda (line) (string-match "[0-9?]\\(  \\|\\'\\)" line 20)) lines))))))
  ;; percentages are out of a hundred, not out of the largest
  (should (= 100 (tesela-kpi--top '((:value 20 :unit "%") (:value 40 :unit "%"))))))

(ert-deftest tesela-kpi-test-the-states-differ-without-colour ()
  "With all its colours taken away, each state is still another drawing."
  (let ((shapes (mapcar (lambda (state)
                          (replace-regexp-in-string
                           "#[0-9a-f]\\{6\\}" "" (car (tesela-kpi--pip (list :label "x" :state state) 0 0 nil (tesela-kpi-palette)))))
                        '(ok warning error nil))))
    (should (= 4 (length (delete-dups shapes)))))
  (should (= 4 (length (delete-dups (mapcar #'tesela-kpi--sign '(ok warning error nil)))))))

(ert-deftest tesela-kpi-test-the-failing-ones-are-named ()
  "Each part is a hexagon, and those that are not right say which they are and why."
  (let ((region (tesela-kpi-pips tesela-kpi-test--green 300)))
    (should (= 3 (length (tesela-kpi-test--filled region 'ok "1"))))
    (should (string-search "orders: 4 failing" (tesela-kpi-test--say region)))
    (should-not (string-search "search" (tesela-kpi-test--say region)))
    ;; but every one says its name to the pointer
    (should (string-search "<title>search</title>" (plist-get region :content))))
  ;; the ones in error go first
  (should (string-match-p "db: down.*mail: slow"
                          (tesela-kpi-say '(:label "x" :parts ((:label "mail" :state warning :note "slow")
                                                              (:label "web" :state ok)
                                                              (:label "db" :state error :note "down")))))))

(ert-deftest tesela-kpi-test-the-line-in-time ()
  "A measure is where its date says, and the line is cut where nothing is known."
  (cl-flet ((dots (kpi) (cl-loop for shape in (tesela-kpi-test--shapes (tesela-kpi-trend kpi 700))
                                 when (equal "10" (alist-get 'r shape))
                                 collect (string-to-number (alist-get 'cx shape))))
            (lines (kpi) (seq-filter (lambda (shape)
                                       (equal (tesela-honeycomb-color 'accent (tesela-kpi-palette)) (alist-get 'stroke shape)))
                                     (tesela-kpi-test--shapes (tesela-kpi-trend kpi 700)))))
    (pcase-let ((`(,a ,b ,c) (dots '(:label "x" :value 3 :history (("2026-12-01" . 1) ("2026-12-02" . 2) ("2026-12-11" . 3))))))
      (should (< (abs (- 0.1 (/ (- b a) (- c a)))) 0.01)))
    (let ((holes '(:label "x" :value 5 :history (("2026-12-01" . 1) ("2026-12-02" . 2) ("2026-12-03" . nil)
                                                 ("2026-12-04" . 4) ("2026-12-05" . 5)))))
      (should (= 4 (length (dots holes))))
      (should (= 2 (length (lines holes)))))
    ;; one that is not known now keeps its line, and what is written is that it is not known
    (let ((gone '(:label "x" :value nil :history (("2026-12-01" . 1) ("2026-12-02" . 2)))))
      (should (= 1 (length (lines gone))))
      (should (string-search "?" (tesela-kpi-test--say (tesela-kpi-trend gone 700))))))
  ;; the target is a dashed line with its name
  (let ((region (tesela-kpi-trend tesela-kpi-test--trend 700)))
    (should (= 1 (seq-count (lambda (shape) (alist-get 'stroke-dasharray shape)) (tesela-kpi-test--shapes region))))
    (should (string-search "target 60%" (tesela-kpi-test--say region)))
    (should (string-search "41.5%" (tesela-kpi-test--say region)))))

(ert-deftest tesela-kpi-test-the-axis ()
  "The axis is of round numbers, holds every value and begins at zero when it can."
  (pcase-dolist (`(,values ,low ,high) '(((18 41.5 60) 0 60) ((0 0.4) 0 0.4) ((980 1000 990) 980 1000)
                                         ((-3 4 -10) -10 5) ((12 40) 0 40) ((1 2 9) 0 10)))
    (pcase-let ((`(,from ,to ,step) (tesela-kpi--scale values)))
      (should (< (abs (- low from)) 1e-6))
      (should (< (abs (- high to)) 1e-6))
      (should (<= 2 (/ (- to from) step) 6))))
  (should (= 0 (car (tesela-kpi--scale '(71) t))))
  (dolist (value '(0 5 -5 1e9 0.0004))
    (should (= 3 (length (tesela-kpi--scale (list value)))))))

(ert-deftest tesela-kpi-test-the-strip-goes-on-in-more-rows ()
  "A strip is a row while it fits; its pieces line up, and none is wider than it should."
  (let ((kpis (make-list 4 tesela-kpi-test--covered)))
    (cl-flet ((rows (width) (length (delete-dups (mapcar (lambda (zone) (nth 1 (plist-get zone :poly)))
                                                         (plist-get (tesela-kpi-strip kpis width) :zones))))))
      (should (= 1 (rows 1280)))
      (should (= 2 (rows 390)))
      (should (= 4 (rows 200))))
    (dolist (zone (plist-get (tesela-kpi-strip kpis 3000) :zones))
      (should (<= (- (nth 2 (plist-get zone :poly)) (nth 0 (plist-get zone :poly))) 340)))))

(ert-deftest tesela-kpi-test-a-board-in-a-telephone-is-one-column ()
  "With no room for two, everything goes one thing under another; with it, not."
  (cl-flet ((lefts (width)
              (delete-dups
               (cl-loop for shape in (tesela-kpi-test--shapes (tesela-kpi-board tesela-kpi-test--board width))
                        when (and (eq 'rect (car shape)) (equal "12" (alist-get 'rx shape))
                                  (> (string-to-number (alist-get 'width shape)) 200))
                        collect (cadr (assq 'at shape))))))
    (should (= 1 (length (lefts 390))))
    (should (< 3 (length (lefts 1280))))))

(ert-deftest tesela-kpi-test-the-columns-end-at-the-edge ()
  "Whatever the width, the pieces of a row are whole numbers and fill it."
  (dolist (width '(361 1000 1279))
    (let ((cells (tesela-kpi--columns width '(1 2 1) 16)))
      (should (= 0 (caar cells)))
      (should (= width (+ (car (nth 2 cells)) (cdr (nth 2 cells)))))
      (cl-loop for ((x . wide) (next . _)) on cells while next
               do (should (= next (+ x wide 16)))))))

;;;; What goes for all of them

(ert-deftest tesela-kpi-test-only-the-colours-of-the-palette ()
  "Not a colour comes from the pieces: they are all of the palette that is given."
  (let ((colours (mapcar #'cdr (tesela-kpi-palette tesela-kpi-test--light))) (start 0)
        (svg (plist-get (tesela-kpi-board tesela-kpi-test--board 1280 "web" tesela-kpi-test--light) :content))
        (text (tesela-kpi-board-text tesela-kpi-test--board 80 "web" tesela-kpi-test--light)))
    (while (string-match "\\(?:fill\\|stroke\\)=\"\\([^\"]*\\)\"" svg start)
      (setq start (match-end 0))
      (should (member (match-string 1 svg) (cons "none" colours))))
    (dotimes (i (length text))
      (when-let* ((face (get-text-property i 'face text)))
        (should (member (plist-get face :foreground) colours))))))

(ert-deftest tesela-kpi-test-the-palettes-of-the-other-layers-serve ()
  "Each role is found by the name it has in the palette of either layer."
  (let ((base (tesela-kpi-palette tesela-palette)) (comb (tesela-kpi-palette tesela-honeycomb-palette)))
    (should (equal "#111827" (alist-get 'panel base)))
    (should (equal "#38bdf8" (alist-get 'accent base)))
    (should (equal (alist-get 'cell2 tesela-honeycomb-palette) (alist-get 'panel comb)))
    (should (equal (alist-get 'focus tesela-honeycomb-palette) (alist-get 'accent comb)))
    (dolist (names tesela-kpi--roles)
      (should (alist-get (car names) base))
      (should (alist-get (car names) comb)))
    ;; one that is already whole is left as it is
    (should (eq base (tesela-kpi-palette base)))))

(ert-deftest tesela-kpi-test-all-that-is-given-is-escaped ()
  "No data can put marks of its own in the drawing, wherever it goes."
  (let* ((bad "<script>x</script>\"'&\e")
         (kpi (list :id bad :label bad :value 5 :max 10 :unit bad :note bad :target 7 :better 'up :action 'kpi
                    :history (list (cons "2026-12-20" 3) (cons "2026-12-27" 5))))
         (many (list :id bad :label bad :parts (list (list :id bad :label bad :state 'error :note bad))))
         (board (list :title bad :subtitle bad :indicators (list kpi (append '(:format pips) many))
                      :sections (mapcar (lambda (format) (list :title bad :format format :indicators (list kpi)))
                                        '(tile honey ranking pips trend strip)))))
    (dolist (width '(360 1280))
      (let ((region (tesela-kpi-board board width)))
        (should-not (string-match-p "<script\\|\e" (plist-get region :content)))
        ;; and it is still a drawing that can be read
        (should (tesela-kpi-test--tree region))
        (should (seq-some (lambda (zone) (equal bad (plist-get zone :id))) (plist-get region :zones)))))))

(ert-deftest tesela-kpi-test-the-same-zones-in-both ()
  "What can be pressed in the drawing can be pressed in the text, and is the same."
  (tesela-kpi-test--same-zones tile '("covered kpi") tesela-kpi-test--covered)
  (tesela-kpi-test--same-zones pips '("green kpi" "web kpi" "orders kpi") tesela-kpi-test--green)
  (tesela-kpi-test--same-zones trend '("trend kpi") tesela-kpi-test--trend)
  (tesela-kpi-test--same-zones honey '("web kpi" "api kpi" "auth kpi" "search kpi" "mail kpi" "pay kpi" "stock kpi")
    tesela-kpi-test--comb)
  (tesela-kpi-test--same-zones ranking '("f.web kpi" "f.api kpi" "f.pay kpi" "f.none kpi") tesela-kpi-test--faults)
  (tesela-kpi-test--same-zones strip '("covered kpi" "x see") (list tesela-kpi-test--covered '(:id "x" :label "x" :action see)))
  (tesela-kpi-test--same-zones board
      '("a kpi" "b kpi" "c kpi" "p kpi")
    (list :title "x" :indicators '((:id "a" :label "a" :value 1) (:label "nobody" :value 1)
                                   (:id "b" :label "b" :format pips :parts ((:id "p" :label "p" :state ok))))
          :sections '((:title "s" :format honey :indicators ((:id "c" :label "c" :value 1))) (:title "empty" :format trend)))))

(ert-deftest tesela-kpi-test-the-inner-zone-goes-first ()
  "A part is over the piece it is in: pressing it is pressing the part."
  (let* ((region (tesela-kpi-pips tesela-kpi-test--green 300))
         (part (seq-find (lambda (zone) (equal "orders" (plist-get zone :id))) (plist-get region :zones)))
         (x (/ (cl-loop for (x _) on (plist-get part :poly) by #'cddr sum x) 6.0))
         (y (/ (cl-loop for (_ y) on (plist-get part :poly) by #'cddr sum y) 6.0)))
    (should (equal "orders" (plist-get (tesela-honeycomb-zone-at (plist-get region :zones) 0 0 1 x y) :id)))
    (should (equal "green" (plist-get (tesela-honeycomb-zone-at (plist-get region :zones) 0 0 1 20 20) :id)))))

(ert-deftest tesela-kpi-test-pressing-a-button-tells-its-zone ()
  "A button of the text calls what the program says, with the zone it stands for."
  (let* (pressed (tesela-kpi-press-function (lambda (zone) (setq pressed zone))))
    (with-temp-buffer
      (insert (tesela-kpi-tile-text tesela-kpi-test--covered 60))
      (push-button (point-min)))
    (should (equal '(:id "covered" :action kpi) pressed))))

(ert-deftest tesela-kpi-test-what-it-says-comes-up ()
  "The pointer over a piece brings up all that is known of it, in both and on the web."
  (let* ((region (tesela-kpi-honey (list tesela-kpi-test--covered) 300))
         (say "Lines the tests run: 32.6% · +2.8 better since 20\u00a0Dec · target 40% · 6,520 of 20,000"))
    (should (equal say (tesela-kpi-say tesela-kpi-test--covered)))
    (should (equal say (plist-get (car (plist-get region :zones)) :help)))
    (should (string-search (concat "<title>" say "</title>") (plist-get region :content)))
    (should (equal say (plist-get (nth 2 (car (plist-get (cdr (car (tesela-honeycomb-image region 1))) :map))) 'help-echo)))))

(ert-deftest tesela-kpi-test-the-one-in-focus-is-seen ()
  "The piece in focus is drawn in another way, and only that one."
  (dolist (draw (list (lambda (focus) (tesela-kpi-honey tesela-kpi-test--comb 700 focus))
                      (lambda (focus) (tesela-kpi-ranking tesela-kpi-test--comb 700 focus))
                      (lambda (focus) (tesela-kpi-strip tesela-kpi-test--comb 700 focus))
                      (lambda (focus) (tesela-kpi-board (list :indicators tesela-kpi-test--comb) 700 focus))))
    (should-not (equal (funcall draw nil) (funcall draw "api")))
    (should-not (equal (funcall draw "web") (funcall draw "api")))
    (should (equal (funcall draw nil) (funcall draw "nobody"))))
  ;; its walls are in the colour of the text
  (let ((walls (format "stroke=\"%s\" stroke-width=\"3\"" (tesela-honeycomb-color 'text))))
    (cl-flet ((lit (focus) (string-search walls (plist-get (tesela-kpi-honey tesela-kpi-test--comb 700 focus)
                                                           :content))))
      (should (lit "api"))
      (should-not (lit nil))))
  (should-not (equal-including-properties (tesela-kpi-honey-text tesela-kpi-test--comb 70)
                                          (tesela-kpi-honey-text tesela-kpi-test--comb 70 "api"))))

(ert-deftest tesela-kpi-test-the-text-keeps-to-its-columns ()
  "No line of the text is longer than it should, from a narrow window to a wide one."
  (dolist (columns '(44 60 80 120 200))
    (dolist (line (split-string (tesela-kpi-board-text tesela-kpi-test--board columns) "\n"))
      (should (<= (string-width line) columns)))))

(ert-deftest tesela-kpi-test-an-empty-board-is-a-board ()
  "With nothing to show there is nothing drawn, and nothing breaks."
  (dolist (board '(nil (:title "Nothing") (:sections ((:title "Empty" :format honey)))))
    (should (tesela-kpi-test--tree (tesela-kpi-board board 390)))
    (should (stringp (tesela-kpi-board-text board 60)))))

(provide 'tesela-kpi-test)
;;; tesela-kpi-test.el ends here
