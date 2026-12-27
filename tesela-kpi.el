;;; tesela-kpi.el --- Indicators and boards of them, one SVG source -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pascual Muñoz Galián

;; Author: Pascual Muñoz Galián <info@pascualmg.dev>
;; Maintainer: Pascual Muñoz Galián <info@pascualmg.dev>
;; URL: https://github.com/pascualmg/tesela
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of tesela.  See tesela.el for the full license notice; it
;; is free software under the GNU General Public License, version 3 or later.

;;; Commentary:

;; Indicators, in the forms a dashboard needs: a tile with the number and how it
;; has changed, honey (a hexagon that fills up to its percentage), a ranking, how
;; many out of how many, a line in time, a strip of small tiles to go over
;; something else, and a board that holds any of them.
;;
;; An indicator is data, a plist:
;;
;;   (:id "covered" :label "Lines the tests run" :short "Covered"
;;    :value 32.6 :unit "%" :max 100 :target 40 :better up
;;    :history (("2026-12-20" . 29.8) ("2026-12-27" . 32.6))
;;    :note "6,520 of 20,000")
;;
;; :label names it and :short is a shorter name for a small place.  :value is a
;; number, or nil when it is not known.  :max is the value of a full one (100 when
;; the :unit is «%»), :target the one to get to and :better, `up' or `down', which
;; way is good.  :history has every measure, the present one included, as (WHEN .
;; VALUE), WHEN being an ISO date or a Lisp time, and :at is when the present one
;; was taken.  :state is `ok', `warning' or `error', and :parts, for how many out
;; of how many, a list of (:label :state :note).  With an :id it can be pressed,
;; and :action says what for; so can a part.
;;
;; Each format is two pure functions.  One returns a region, like those of
;; tesela-honeycomb: the same SVG in batch, in a window and on a web page, with
;; its click areas.  Its twin, with «-text» at the end, returns the same in text,
;; with a button where the drawing has a click area.
;;
;; Four rules hold in all of them:
;;
;;  - what is not known is drawn as not known, never as zero, and no count
;;    includes it;
;;  - every magnitude is of one hue, `accent'; `ok', `warning' and `error' are
;;    for states, and always go with an icon or a word;
;;  - the number is always written, whatever the drawing says of it;
;;  - a piece asks for roles, never for a colour, and escapes all it is given.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tesela)
(require 'tesela-honeycomb)

;;;; The words

(defconst tesela-kpi--english
  '((better . "better") (worse . "worse") (same . "no change") (since . "since %s")
    (hour . "since %s") (first . "first measure") (target . "target %s") (reached . "reached")
    (of . "%s of %s") (percent . "%s%%")
    (months . "Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec")
    (number . "1,234.5"))
  "The words this layer writes by itself.
`hour' is said instead of `since' when what follows is an hour and not a day.
The months go in order.  `number' shows how a number is written: its second
character parts the thousands and its last but one the decimals.")

(defvar tesela-kpi-words nil
  "Words that replace those of `tesela-kpi--english', to speak another language.
An alist with the same keys; whatever is missing is said in English.")

(defun tesela-kpi--word (key &rest arguments)
  "Return the word KEY, formatted with ARGUMENTS."
  (apply #'format (or (cdr (assq key tesela-kpi-words)) (cdr (assq key tesela-kpi--english)))
         arguments))

;;;; What an indicator says

(defun tesela-kpi--finite (value)
  "Return VALUE when it is a number that can be drawn, else nil."
  (and (numberp value) (= value value) (< -1.0e+INF value 1.0e+INF) value))

(defun tesela-kpi--states (kpi)
  "Return the states of the parts of KPI that are known."
  (delq nil (mapcar (lambda (part) (car (memq (plist-get part :state) '(ok warning error))))
                    (plist-get kpi :parts))))

(defun tesela-kpi-value (kpi)
  "Return the value of KPI, or nil when it is not known.
One that brings parts and no value is worth as many as are `ok', and is not
known when none of its parts is."
  (if (and (plist-get kpi :parts) (not (plist-member kpi :value)))
      (let ((states (tesela-kpi--states kpi)))
        (and states (seq-count (lambda (state) (eq 'ok state)) states)))
    (tesela-kpi--finite (plist-get kpi :value))))

(defun tesela-kpi-full (kpi)
  "Return the value KPI would have if it were full, or nil when it has none.
With parts and no :max it is how many parts have a state that is known: one that
is not known is not counted."
  (let ((most (tesela-kpi--finite (plist-get kpi :max))))
    (cond ((and most (> most 0)) most)
          ((plist-get kpi :parts) (length (tesela-kpi--states kpi)))
          ((equal "%" (plist-get kpi :unit)) 100))))

(defun tesela-kpi--share (kpi value)
  "Return which part of a full KPI is VALUE, from 0 to 1, or nil if not known."
  (let ((full (tesela-kpi-full kpi))
        (value (tesela-kpi--finite value)))
    (and full (> full 0) value (min 1.0 (max 0.0 (/ value (float full)))))))

(defun tesela-kpi-level (kpi)
  "Return how full KPI is, from 0 to 1, or nil when that cannot be told."
  (tesela-kpi--share kpi (tesela-kpi-value kpi)))

(defun tesela-kpi--target (kpi)
  "Return the target of KPI, or nil when it has none."
  (tesela-kpi--finite (plist-get kpi :target)))

(defun tesela-kpi-reached-p (kpi)
  "Return non-nil when KPI has got to its target."
  (let ((value (tesela-kpi-value kpi))
        (target (tesela-kpi--target kpi)))
    (and value target (if (eq 'down (plist-get kpi :better)) (<= value target) (>= value target)))))

(defun tesela-kpi--time (when)
  "Return WHEN, an ISO date or a Lisp time, in seconds, or nil when it is neither."
  (cond ((null when) nil)
        ((stringp when)
         (and (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" when)
              (ignore-errors (float-time (date-to-time when)))))
        (t (ignore-errors (float-time when)))))

(defun tesela-kpi--present-p (measure kpi)
  "Return non-nil when MEASURE, of the history of KPI, is its present value.
Their dates say so when both have one, whatever the two are worth: they may have
been rounded each in its way.  When they do not, it is when they are worth the
same."
  (let* ((value (tesela-kpi-value kpi)) (at (plist-get kpi :at)) (when (car measure))
         (now (tesela-kpi--time at)) (then (tesela-kpi--time when)))
    (cond ((and now then) (or (>= then now)
                              ;; a day with no hour is all of that day
                              (and (stringp at) (stringp when) (string-prefix-p when at))))
          ((and value (cdr measure)) (= value (cdr measure)))
          (t (eq value (cdr measure))))))

(defun tesela-kpi-measures (kpi)
  "Return every measure of KPI, the oldest first, as a list of (SECONDS . VALUE).
SECONDS is nil when it is not known when, and VALUE when it is not known how
much.  The last one is the value of KPI: a history that does not end with it is
taken to be what came before."
  (let* ((history (mapcar (lambda (measure) (cons (car measure) (tesela-kpi--finite (cdr measure))))
                          (plist-get kpi :history)))
         (history (if (seq-every-p (lambda (measure) (tesela-kpi--time (car measure))) history)
                      (seq-sort-by (lambda (measure) (tesela-kpi--time (car measure))) #'< history)
                    history))
         (last (car (last history)))
         (present (and last (tesela-kpi--present-p last kpi))))
    (append (mapcar (lambda (measure) (cons (tesela-kpi--time (car measure)) (cdr measure)))
                    (if present (butlast history) history))
            (list (cons (tesela-kpi--time (if present (car last) (plist-get kpi :at)))
                        (tesela-kpi-value kpi))))))

(defun tesela-kpi-change (kpi)
  "Return how KPI has changed since the measure before, or nil if there is none.
It is (:by NUMBER :since SECONDS :so HOW), and HOW is `better', `worse', `same'
or nil, when KPI does not say which way is good."
  (let* ((value (tesela-kpi-value kpi))
         (before (and value (car (last (seq-filter #'cdr (butlast (tesela-kpi-measures kpi)))))))
         (by (and before (- value (cdr before))))
         (better (plist-get kpi :better)))
    (when before
      (when (< (abs by) (* 1e-9 (max 1 (abs value)))) (setq by 0))
      (list :by by :since (car before)
            :so (cond ((zerop by) 'same)
                      ((not (memq better '(up down))) nil)
                      ((eq (> by 0) (eq better 'up)) 'better)
                      (t 'worse))))))

(defun tesela-kpi--first-p (kpi)
  "Return non-nil when KPI keeps a history and its value is the first of it."
  (and (plist-member kpi :history) (tesela-kpi-value kpi)
       (= 1 (length (seq-filter #'cdr (tesela-kpi-measures kpi))))))

;;;; How it is written

(defun tesela-kpi--digits (size decimals)
  "Return SIZE, zero or more, in figures: DECIMALS at most, and none from 100 on.
One under 1 keeps two figures, so that it is not taken for a zero."
  (let ((text (cond ((>= size 100) (format "%.0f" size))
                    ((< 0 size 0.001) "0.001")
                    ((and (< 0 size 1) (< decimals 3)) (format "%.2g" size))
                    (t (format (format "%%.%df" decimals) size)))))
    (if (string-search "." text) (replace-regexp-in-string "\\.?0+\\'" "" text) text)))

(defun tesela-kpi-number (value &optional decimals)
  "Return VALUE as it is written: 1,284, 32.6, 128K or 4.2M; «?» if not known.
A number under a hundred has DECIMALS at most, one by default."
  (let ((value (tesela-kpi--finite value)))
    (if (null value)
        tesela-unknown
      (pcase-let* ((size (abs value))
                   (`(,_ ,unit ,letter)
                    (or (seq-find (lambda (scale) (>= size (car scale)))
                                  '((999.5e9 1e12 "T") (999.5e6 1e9 "G") (999.5e3 1e6 "M")
                                    (99999.5 1e3 "K")))
                        '(0 1 "")))
                   (short (/ size (float unit)))
                   (text (tesela-kpi--digits
                          short (if (and (> unit 1) (< short 10)) 2 (or decimals 1))))
                   (style (tesela-kpi--word 'number))
                   (`(,whole ,decimal) (split-string text "\\.")))
        (while (string-match "\\`[0-9]+\\([0-9]\\{3\\}\\)\\(?:\\'\\|[^0-9]\\)" whole)
          (setq whole (concat (substring whole 0 (match-beginning 1)) (substring style 1 2)
                              (substring whole (match-beginning 1)))))
        (concat (if (< value 0) "−" "") (if (< 0 size 0.001) "<" "") whole
                (if decimal (concat (substring style -2 -1) decimal) "") letter)))))

(defun tesela-kpi--exact (kpi)
  "Return the value of KPI in figures, never rounded to a mark it is not at.
A 99.97 is not written 100, nor a 39.98 as the 40 it had to get to."
  (let* ((value (tesela-kpi-value kpi))
         (text (tesela-kpi-number value)))
    (if (and value
             (seq-some (lambda (mark) (and mark (/= mark value) (equal text (tesela-kpi-number mark))))
                       (list (tesela-kpi-full kpi) (tesela-kpi--target kpi))))
        ;; cut at the second decimal: what is left over of a float is not a decimal
        (tesela-kpi-number (/ (truncate (+ (* value 100) (if (< value 0) -1e-6 1e-6))) 100.0) 2)
      text)))

(defun tesela-kpi--unit (kpi)
  "Return what goes after the number of KPI, or nil: its unit, or «of» how many.
It is how many when KPI has parts, and when its :format is `pips'."
  (let ((unit (plist-get kpi :unit)) (full (tesela-kpi-full kpi)))
    (cond ((null (tesela-kpi-value kpi)) nil)
          ((and full (or (plist-get kpi :parts) (eq 'pips (plist-get kpi :format))))
           (string-trim (tesela-kpi--word 'of "" (tesela-kpi-number full))))
          ((not (equal unit "")) unit))))

(defun tesela-kpi--with-unit (number unit)
  "Return NUMBER, in figures, and UNIT after it, in one piece."
  (cond ((null unit) number)
        ((equal unit "%") (tesela-kpi--word 'percent number))
        (t (string-replace " " "\u00a0" (format "%s %s" number unit)))))

(defun tesela-kpi-figure (kpi)
  "Return what KPI is at, as it is written: «32.6%», «7 of 8» or «?»."
  (tesela-kpi--with-unit (tesela-kpi--exact kpi) (tesela-kpi--unit kpi)))

(defun tesela-kpi--day (seconds &optional beside)
  "Return the day of SECONDS as it is written, short: «20 Dec».
The hour is said instead when BESIDE is of that very day, and the year is added
when it is not that of BESIDE."
  (pcase-let ((`(,_ ,minute ,hour ,day ,month ,year . ,_) (decode-time seconds))
              (`(,_ ,_ ,_ ,day* ,month* ,year* . ,_) (and beside (decode-time beside))))
    (if (and (equal (list day month year) (list day* month* year*))
             ;; midnight is a date that came with no hour
             (/= 0 (+ hour minute)))
        (format "%02d:%02d" hour minute)
      (concat (format "%d\u00a0%s" day
                      (nth (1- month) (split-string (tesela-kpi--word 'months))))
              (if (and beside (/= year year*)) (format "\u00a0%d" year) "")))))

(defun tesela-kpi--change-words (kpi)
  "Return the words for how KPI has changed: (ARROW ROLE WHAT SINCE), or nil.
ARROW is `up', `down' or `same', and nil for a first measure.  WHAT has the sign
and says whether it is better or worse, so neither is left to the colour alone."
  (if-let* ((change (tesela-kpi-change kpi)))
      (let ((by (plist-get change :by))
            (so (plist-get change :so))
            (since (plist-get change :since)))
        (list (cond ((> by 0) 'up) ((< by 0) 'down) (t 'same))
              (pcase so ('better 'ok) ('worse 'error) (_ 'mid))
              (if (eq so 'same)
                  (tesela-kpi--word 'same)
                (concat (if (> by 0) "+" "") (tesela-kpi-number by)
                        (if so (concat " " (tesela-kpi--word so)) "")))
              (when since
                (let ((day (tesela-kpi--day since (car (car (last (tesela-kpi-measures kpi)))))))
                  (tesela-kpi--word (if (string-search ":" day) 'hour 'since) day)))))
    (and (tesela-kpi--first-p kpi) (list nil 'mid (tesela-kpi--word 'first) nil))))

(defun tesela-kpi--target-words (kpi)
  "Return the words for the target of KPI, or nil when it has none."
  (when-let* ((target (tesela-kpi--target kpi)))
    (tesela-kpi--word 'target (tesela-kpi--with-unit (tesela-kpi-number target)
                                                     (and (not (plist-get kpi :parts))
                                                          (not (equal "" (plist-get kpi :unit)))
                                                          (plist-get kpi :unit))))))

(defun tesela-kpi--name (kpi &optional short)
  "Return the name of KPI, or of a part of one; the SHORT one if it has it."
  (format "%s" (or (and short (plist-get kpi :short)) (plist-get kpi :label) (plist-get kpi :id)
                   tesela-unknown)))

(defun tesela-kpi--part-words (part)
  "Return what is said of PART: its name and its note, or that it is not known."
  (let ((note (or (plist-get part :note)
                  (and (not (memq (plist-get part :state) '(ok warning error))) tesela-unknown))))
    (concat (tesela-kpi--name part) (if note (format ": %s" note) ""))))

(defun tesela-kpi--failing (kpi)
  "Return the parts of KPI that are not `ok', the ones in error first."
  (seq-sort-by (lambda (part) (pcase (plist-get part :state) ('error 0) ('warning 1) (_ 2))) #'<
               (seq-remove (lambda (part) (eq 'ok (plist-get part :state)))
                           (plist-get kpi :parts))))

(defun tesela-kpi-say (kpi)
  "Return all that is known of KPI as one line of text.
It is what comes up over its drawing."
  (pcase-let ((`(,_ ,_ ,what ,since) (tesela-kpi--change-words kpi))
              (target (tesela-kpi--target-words kpi)))
    (string-join
     (delq nil
           (append (list (format "%s: %s" (tesela-kpi--name kpi) (tesela-kpi-figure kpi))
                         (and what (string-join (delq nil (list what since)) " "))
                         (and target (if (tesela-kpi-reached-p kpi)
                                         (concat target ", " (tesela-kpi--word 'reached))
                                       target)))
                   (mapcar #'tesela-kpi--part-words (tesela-kpi--failing kpi))
                   (list (plist-get kpi :note))))
     " · ")))

;;;; Colours

(defconst tesela-kpi--roles
  '((background) (panel cell2 cell) (border line) (text) (mid neutral faint) (faint mid)
    (accent focus) (ok) (warning) (error))
  "The roles this layer asks for, each with the names it may go by in a palette.
So the palettes of the other two layers serve as they are.")

(defun tesela-kpi-palette (&optional palette)
  "Return PALETTE with a colour for each role of `tesela-kpi--roles'.
A role PALETTE does not have is looked up in it by its other names, and then in
`tesela-honeycomb-palette'."
  (if (seq-every-p (lambda (names) (assq (car names) palette)) tesela-kpi--roles)
      palette
    (cl-flet ((colour (names from) (seq-some (lambda (name) (cdr (assq name from))) names)))
      (append (mapcar (lambda (names)
                        (cons (car names)
                              (or (colour names palette) (colour names tesela-honeycomb-palette)
                                  tesela-honeycomb-missing-colour)))
                      tesela-kpi--roles)
              palette))))

;;;; Text that fits

(defun tesela-kpi--head (text room size bold tail)
  "Return as much of the beginning of TEXT as fits in ROOM with TAIL after it.
SIZE and BOLD are those of the text, and there is one character at least."
  (let ((end (length text)))
    (while (and (> end 1)
                (> (tesela-honeycomb-text-width (concat (substring text 0 end) tail) size bold) room))
      (setq end (1- end)))
    (substring text 0 end)))

(defun tesela-kpi--wrap (text room size bold &optional anyhow)
  "Return TEXT in lines no wider than ROOM at SIZE, or nil if a word does not fit.
A word may be parted after a hyphen, a low line or a slash; ANYHOW, wherever its
line ends.  BOLD is the weight."
  (cl-flet ((fits (text) (<= (tesela-honeycomb-text-width (string-trim-right text) size bold) room)))
    (let ((start 0) (line "") words lines)
      (while (string-match "[^ _/-]*[ _/-]+\\|[^ _/-]+" text start)
        (push (match-string 0 text) words)
        (setq start (match-end 0)))
      (setq words (nreverse words))
      (catch 'too-wide
        (while words
          (let ((word (pop words)))
            (cond ((fits (concat line word)) (setq line (concat line word)))
                  ((and (fits word) (not (string-empty-p line)))
                   (push line lines) (setq line word))
                  ((not anyhow) (throw 'too-wide nil))
                  ((not (string-empty-p line)) (push line lines) (setq line "") (push word words))
                  (t (let ((head (tesela-kpi--head word room size bold "")))
                       (push head lines)
                       (unless (equal head word) (push (substring word (length head)) words)))))))
        (mapcar #'string-trim-right (nreverse (if (string-empty-p line) lines (cons line lines))))))))

(defun tesela-kpi--whole (text room sizes most &optional bold)
  "Return (SIZE . LINES), TEXT whole in MOST lines at most, or nil if it is more.
It takes the first of SIZES at which it does.  BOLD is the weight.  ROOM is how
wide a line may be, or a function that says it: it is called with how many lines
there are and at which size."
  (cl-loop for size in sizes
           thereis (cl-loop for count from 1 to most
                            for lines = (tesela-kpi--wrap
                                         text (if (functionp room) (funcall room count size) room)
                                         size bold)
                            when (and lines (<= (length lines) count))
                            return (cons size lines))))

(defun tesela-kpi--fit (text room sizes most &optional bold)
  "Return (SIZE . LINES): TEXT in MOST lines at most, none wider than ROOM.
It is `tesela-kpi--whole' if it fits.  If not, at the last of SIZES, words that
are too long are parted and what is left over goes out, with an ellipsis.  BOLD
is the weight."
  (let ((text (string-trim (replace-regexp-in-string "[\0-\37]+" " " (format "%s" text)))))
    (or (tesela-kpi--whole text room sizes most bold)
        (let* ((size (car (last sizes)))
               (room (if (functionp room) (funcall room most size) room))
               (lines (tesela-kpi--wrap text room size bold t))
               (kept (seq-take lines most)))
          (when (nthcdr most lines)
            (let ((last (string-join (nthcdr (1- most) lines) " ")))
              (setcar (last kept)
                      (concat (string-trim-right (tesela-kpi--head last room size bold "…")) "…"))))
          (cons size kept)))))

(defun tesela-kpi--leading (size)
  "Return the distance between two lines of text of SIZE."
  (round (* 1.28 size)))

(defun tesela-kpi--below (fitted)
  "Return how much the lines of FITTED take below the first one."
  (* (max 0 (1- (length (cdr fitted)))) (tesela-kpi--leading (car fitted))))

(defun tesela-kpi--text (x y text size role weight palette &optional anchor)
  "Return TEXT at X,Y with SIZE, ROLE, WEIGHT and ANCHOR, and colours of PALETTE."
  (tesela-honeycomb-text x y text size role weight nil anchor nil palette))

(defun tesela-kpi--lines (x y fitted role weight palette &optional anchor)
  "Return the text FITTED, as `tesela-kpi--fit' gives it, its first line at X,Y.
ROLE, WEIGHT and ANCHOR are its looks, and PALETTE has the colours."
  (cl-loop for line in (cdr fitted) for i from 0
           concat (tesela-kpi--text x (+ y (* i (tesela-kpi--leading (car fitted)))) line
                                    (car fitted) role weight palette anchor)))

;;;; Small marks: a different shape for each state

(defun tesela-kpi--stroke (path role width palette &optional more)
  "Return PATH stroked in ROLE, WIDTH wide, with the colours of PALETTE.
MORE is what else the element says."
  (format (concat "<path d=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"%s\""
                  " stroke-linecap=\"round\" stroke-linejoin=\"round\"%s/>")
          path (tesela-honeycomb-color role palette) width (or more "")))

(defun tesela-kpi--mark (state x y palette &optional role)
  "Return the icon of STATE centred at X,Y, in a box of 12 units.
A tick for `ok', a cross for `error', an exclamation mark for `warning' and a
question mark for what is not known: they are told apart without the colour.  It
is drawn in ROLE instead of its own when given.  PALETTE has the colours."
  (cl-flet ((stroke (width path &rest numbers)
              (tesela-kpi--stroke (apply #'format path numbers) (or role state) width palette)))
    (pcase state
      ('ok (stroke 2.2 "M%.1f %.1fl3.2 3.4 6.4 -7.4" (- x 4.8) (+ y 0.6)))
      ('error (stroke 2.2 "M%.1f %.1fl7.8 7.8M%.1f %.1fl-7.8 7.8"
                      (- x 3.9) (- y 3.9) (+ x 3.9) (- y 3.9)))
      ('warning (stroke 2.4 "M%.1f %.1fv5.6M%.1f %.1fv.1" x (- y 4.8) x (+ y 4.8)))
      (_ (tesela-kpi--text x (+ y 4.4) tesela-unknown 12 (or role 'faint) 600 palette "middle")))))

(defun tesela-kpi--arrow (way x y role palette)
  "Return an arrow that points WAY, `up' or `down', centred at X,Y; or a dash.
ROLE is its colour in PALETTE."
  (format "<path d=\"%s\" fill=\"%s\"/>"
          (pcase way
            ('up (format "M%.1f %.1fl4.8 8h-9.6Z" x (- y 4.2)))
            ('down (format "M%.1f %.1fl4.8 -8h-9.6Z" x (+ y 4.2)))
            (_ (format "M%.1f %.1fh8v2.4h-8Z" (- x 4) (- y 1.2))))
          (tesela-honeycomb-color role palette)))

;;;; Putting pieces together

(defun tesela-kpi--region (width height content &optional zones)
  "Return the region WIDTH by HEIGHT that draws CONTENT and has ZONES."
  (list :content content :box (list 0 0 width (ceiling height)) :zones zones))

(defun tesela-kpi--height (region)
  "Return the height of REGION."
  (nth 3 (plist-get region :box)))

(defun tesela-kpi--join (width height placed)
  "Return the region WIDTH by HEIGHT that holds PLACED, a list of (X Y REGION)."
  (tesela-kpi--region
   width height
   (mapconcat (pcase-lambda (`(,x ,y ,region))
                (format "<g transform=\"translate(%d %d)\">%s</g>" (round x) (round y)
                        (plist-get region :content)))
              placed "")
   (mapcan (pcase-lambda (`(,x ,y ,region))
             (mapcar (lambda (zone)
                       (plist-put (copy-sequence zone) :poly
                                  (cl-loop for (zx zy) on (plist-get zone :poly) by #'cddr
                                           append (list (+ zx (round x)) (+ zy (round y))))))
                     (plist-get region :zones)))
           placed)))

(defun tesela-kpi--corners (x y width height)
  "Return the corners of the box at X,Y of WIDTH by HEIGHT, as a zone has them."
  (mapcar #'round (list x y (+ x width) y (+ x width) (+ y height) x (+ y height))))

(defun tesela-kpi--pressable (kpi say content poly)
  "Return (SVG . ZONES) for CONTENT, the drawing of KPI, that fills POLY.
SAY comes up over it.  When KPI has an :id it can be pressed."
  (let ((id (plist-get kpi :id))
        (action (or (plist-get kpi :action) 'kpi)))
    (cons (format "<g%s><title>%s</title>%s</g>"
                  (if id
                      (format " data-id=\"%s\" data-action=\"%s\""
                              (tesela-honeycomb-escape id) (tesela-honeycomb-escape action))
                    "")
                  (tesela-honeycomb-escape say) content)
          (and id (list (list :id (format "%s" id) :action action :poly poly :help say))))))

(defun tesela-kpi--focused-p (kpi focus)
  "Return non-nil when KPI is the one that has the id FOCUS."
  (and focus (plist-get kpi :id) (equal (format "%s" focus) (format "%s" (plist-get kpi :id)))))

(defun tesela-kpi--frame (width height focused palette)
  "Return the box of a piece, WIDTH by HEIGHT, brighter when FOCUSED, in PALETTE."
  (let ((edge (if focused 1.2 0.6)))
    (tesela-honeycomb-rect edge edge (- width edge edge) (- height edge edge) 12 'panel
                           (if focused 'text 'border) (if focused 2.4 1.2) 1 palette)))

(defun tesela-kpi--boxed (kpi width height content zones focus palette)
  "Return the region of CONTENT, the drawing of KPI, in a box WIDTH by HEIGHT.
ZONES are those of what is inside, FOCUS is the id in focus and PALETTE has the
colours."
  (let* ((height (ceiling height))
         (whole (tesela-kpi--pressable
                 kpi (tesela-kpi-say kpi)
                 (concat (tesela-kpi--frame width height (tesela-kpi--focused-p kpi focus) palette)
                         content)
                 (tesela-kpi--corners 0 0 width height))))
    ;; the first zone under the pointer is the one that counts: the inner ones go first
    (tesela-kpi--region width height (car whole) (append zones (cdr whole)))))

(defun tesela-kpi--framed (region height palette &optional top)
  "Return REGION in a box of its own, HEIGHT tall at least, in PALETTE.
There are 16 units of air on each side, and it goes in the middle unless TOP."
  (let* ((width (+ 32 (nth 2 (plist-get region :box))))
         (tall (max height (+ 32 (tesela-kpi--height region)))))
    (tesela-kpi--join width tall
                      (list (list 0 0 (tesela-kpi--region
                                       width tall (tesela-kpi--frame width tall nil palette)))
                            (list 16 (if top 16 (/ (- tall (tesela-kpi--height region)) 2)) region)))))

(defun tesela-kpi--columns (width spans gap)
  "Return where the pieces of a row go, a list of (X . WIDE), to fill WIDTH.
SPANS is how many columns each one takes and GAP the air between two of them.
They are whole numbers, and the last one ends just at WIDTH."
  (let ((step (/ (+ width gap) (float (apply #'+ spans)))) (before 0))
    (mapcar (lambda (span)
              (let ((x (round (* step before))))
                (setq before (+ before span))
                (cons x (- (round (* step before)) gap x))))
            spans)))

(defun tesela-kpi--grid (kpis width least gap height draw &optional most)
  "Return the region of KPIS in columns that fill WIDTH.
A column is LEAST wide at least, and MOST at most when that is given.  DRAW is
called with an indicator, a width and the least height.  Those of a row are as
tall as the tallest of them, GAP is the air between two and HEIGHT how tall they
are at least when they all go in one row."
  (let* ((fit (max 1 (floor (+ width gap) (+ least gap))))
         (rows (max 1 (ceiling (length kpis) (float fit))))
         ;; as many in each row: five go in three and two, not in four and one
         (columns (max 1 (ceiling (length kpis) (float rows))))
         (cells (tesela-kpi--columns (if most (min width (- (* columns (+ most gap)) gap)) width)
                                     (make-list columns 1) gap))
         (y 0) placed)
    (dolist (row (seq-partition kpis columns))
      (let ((tall (apply #'max (if (= rows 1) height 0)
                         (cl-loop for kpi in row for (_ . wide) in cells
                                  collect (tesela-kpi--height (funcall draw kpi wide 0))))))
        (cl-loop for kpi in row for (x . wide) in cells
                 do (push (list x y (funcall draw kpi wide tall)) placed))
        (setq y (+ y tall gap))))
    (tesela-kpi--join width (max 0 (- y gap)) (nreverse placed))))

;;;; What several formats share

(defun tesela-kpi--figure-width (kpi size)
  "Return how wide the number of KPI is, SIZE high, with its unit after it."
  (+ (tesela-honeycomb-text-width (tesela-kpi--exact kpi) size t)
     (if-let* ((unit (tesela-kpi--unit kpi)))
         (+ (* 0.12 size) (tesela-honeycomb-text-width unit (* 0.54 size) t))
       0)))

(defun tesela-kpi--figure-size (kpi room sizes)
  "Return the first of SIZES at which the number of KPI fits in ROOM, or the last."
  (or (seq-find (lambda (size) (<= (tesela-kpi--figure-width kpi size) room)) sizes)
      (car (last sizes))))

(defun tesela-kpi--figure (kpi x y size palette &optional anchor)
  "Return the number of KPI at X,Y, SIZE high, with its unit smaller after it.
ANCHOR is where X falls in it and PALETTE has the colours."
  (let ((unit (tesela-kpi--unit kpi)))
    (format (concat "<text x=\"%.1f\" y=\"%.1f\" font-family=\"%s\" font-size=\"%s\""
                    " font-weight=\"650\" fill=\"%s\" text-anchor=\"%s\">%s%s</text>")
            x y tesela-honeycomb-sans size
            (tesela-honeycomb-color (if (tesela-kpi-value kpi) 'text 'faint) palette)
            (or anchor "start") (tesela-honeycomb-escape (tesela-kpi--exact kpi))
            (if unit
                (format "<tspan dx=\"%.1f\" font-size=\"%.1f\" font-weight=\"500\">%s</tspan>"
                        (* 0.12 size) (* 0.54 size) (tesela-honeycomb-escape unit))
              ""))))

(defun tesela-kpi--change (kpi x y room palette)
  "Return (SVG . LINES) for how KPI has changed, its first line at X,Y.
It is an arrow, the change with its sign, whether that is better or worse, and
since when, in one line when ROOM allows and in two when not.  LINES is how
many, zero when there is nothing to say.  PALETTE has the colours."
  (pcase-let ((`(,arrow ,role ,what ,since) (tesela-kpi--change-words kpi)))
    (if (null what)
        (cons "" 0)
      (let* ((start (if arrow (+ x 15) x))
             (wide (+ (- start x) (tesela-honeycomb-text-width (concat what " ") 12.5 t)))
             (two (and since (> (+ wide (tesela-honeycomb-text-width since 12.5)) room)))
             (line (tesela-kpi--text start y what 12.5 role 600 palette)))
        (cons (concat (if arrow (tesela-kpi--arrow arrow (+ x 5) (- y 4.4) role palette) "")
                      (cond ((null since) line)
                            (two (concat line (tesela-kpi--text x (+ y 17) since 12.5 'mid 400
                                                                         palette)))
                            ;; in the same line it goes on from wherever the first ended
                            (t (string-replace
                                "</text>"
                                (format (concat "<tspan dx=\"5\" font-weight=\"400\" fill=\"%s\">%s"
                                                "</tspan></text>")
                                        (tesela-honeycomb-color 'mid palette)
                                        (tesela-honeycomb-escape since))
                                line))))
              (if two 2 1))))))

(defun tesela-kpi--title (kpi x y room sizes role palette &optional short)
  "Return (SVG . BELOW), the name of KPI from X,Y on in lines no wider than ROOM.
The mark of its state goes before it.  BELOW is how much it takes under Y, SIZES
and ROLE are its looks and PALETTE has the colours.  With SHORT it is the short
name, if it has it."
  (let* ((state (plist-get kpi :state))
         (move (if state 18 0))
         (name (tesela-kpi--fit (tesela-kpi--name kpi short) (- room move) sizes 5)))
    (cons (concat (if state (tesela-kpi--mark state (+ x 6) (- y 4.6) palette) "")
                  (tesela-kpi--lines (+ x move) y name role 500 palette))
          (tesela-kpi--below name))))

(defun tesela-kpi--places (measures)
  "Return where each of MEASURES goes along the way from first to last, 0 to 1.
By its date when they all have one, and one after another when they do not."
  (let* ((times (mapcar #'car measures))
         (dated (seq-every-p #'identity times))
         (from (and dated (car times)))
         (span (if dated (- (car (last times)) from) 0)))
    (cl-loop for time in times for i from 0
             collect (cond ((null (cdr measures)) 1.0)
                           ((> span 0) (/ (- time from) (float span)))
                           (t (/ i (float (1- (length measures)))))))))

(defun tesela-kpi--way (points)
  "Return the path through POINTS, a list of (X . Y) or nil: it is cut at each nil."
  (let (going (path ""))
    (dolist (point points path)
      (when point
        (setq path (concat path (format "%s%.1f %.1f" (if going "L" "M") (car point) (cdr point)))))
      (setq going point))))

(defun tesela-kpi--dot (point palette)
  "Return the dot at POINT, an (X . Y), with a ring of the ground under it.
PALETTE has the colours."
  (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"4.6\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2\"/>"
          (car point) (cdr point) (tesela-honeycomb-color 'accent palette)
          (tesela-honeycomb-color 'panel palette)))

(defun tesela-kpi--spark (kpi x y width height palette)
  "Return the shape of the history of KPI in the box at X,Y, WIDTH by HEIGHT.
Only its last measure is marked.  PALETTE has the colours."
  (let* ((measures (tesela-kpi-measures kpi))
         (known (delq nil (mapcar #'cdr measures)))
         (low (apply #'min known))
         (span (- (apply #'max known) low))
         (points (cl-loop for (_ . value) in measures for place in (tesela-kpi--places measures)
                          collect (and value
                                       (cons (+ x 5 (* place (- width 12)))
                                             (+ y 6 (* (- height 12)
                                                       (if (zerop span) 0.5
                                                         (- 1 (/ (- value low) (float span)))))))))))
    (concat (tesela-kpi--stroke (tesela-kpi--way points) 'mid 2 palette)
            (if-let* ((last (car (last points)))) (tesela-kpi--dot last palette) ""))))

(defun tesela-kpi--legend (kpis width y palette)
  "Return what the mark of the target means in KPIS, centred in WIDTH at Y.
It has the number when it is the same for all of them.  PALETTE has the colours."
  (let* ((words (delete-dups (delq nil (mapcar #'tesela-kpi--target-words kpis))))
         (say (if (cdr words) (string-trim (tesela-kpi--word 'target "")) (car words)))
         (x (/ (- width 18 (tesela-honeycomb-text-width say 12)) 2.0)))
    (concat (tesela-kpi--stroke (format "M%.1f %.1fh10" x (- y 4)) 'text 2.4 palette)
            (tesela-kpi--text (+ x 17) y say 12 'mid 400 palette))))

;;;; The tile, and how many out of how many

(defconst tesela-kpi--sin60 0.8660254037844386 "Half the width of a hexagon of radius one.")

(defun tesela-kpi--pip (part x y focus palette)
  "Return (SVG . ZONES) for PART, one of many, as a small hexagon at X,Y.
FOCUS is the id in focus and PALETTE has the colours."
  (let* ((state (car (memq (plist-get part :state) '(ok warning error))))
         (ok (eq state 'ok))
         (path (tesela-honeycomb-hex-path x y (if ok 11.6 11) 2.4)))
    (tesela-kpi--pressable
     part (tesela-kpi--part-words part)
     (concat (format "<path d=\"%s\" fill=\"%s\" fill-opacity=\"%s\"%s/>" path
                     (tesela-honeycomb-color (or state 'panel) palette) (if ok 1 0.16)
                     (cond ((tesela-kpi--focused-p part focus)
                            (format " stroke=\"%s\" stroke-width=\"2.4\""
                                    (tesela-honeycomb-color 'text palette)))
                           (ok "")
                           (t (format " stroke=\"%s\" stroke-width=\"1.6\"%s"
                                      (tesela-honeycomb-color (or state 'faint) palette)
                                      (if state "" " stroke-dasharray=\"3 2.4\"")))))
             (tesela-kpi--mark state x y palette (and ok 'panel)))
     (cl-loop for (px . py) in (tesela-honeycomb--pts x y 12.5)
              append (list (round px) (round py))))))

(defun tesela-kpi--parts (kpi x y room focus palette)
  "Return (SVG HEIGHT ZONES) for the parts of KPI from X,Y on, ROOM wide.
There is a hexagon for each, and those that are not `ok' are named below.  FOCUS
is the id in focus and PALETTE has the colours."
  (let* ((parts (plist-get kpi :parts))
         (row (if (<= (* 23 (length parts)) room) (length parts) (max 1 (floor (- room 12) 23))))
         (below (+ y 12 (* 20 (1- (ceiling (length parts) (float row)))) 14))
         (svg "") zones)
    (cl-loop for part in parts for i from 0
             for (drawn . zone) = (tesela-kpi--pip
                                   part (+ x 11 (* 23 (mod i row)) (if (cl-oddp (/ i row)) 11.5 0))
                                   (+ y 12 (* 20 (/ i row))) focus palette)
             do (setq svg (concat svg drawn) zones (append zones zone)))
    (dolist (part (tesela-kpi--failing kpi))
      (let ((fitted (tesela-kpi--fit (tesela-kpi--part-words part) (- room 18) '(12.5 12) 8)))
        (setq below (+ below 18)
              svg (concat svg (tesela-kpi--mark (plist-get part :state) (+ x 6) (- below 4.4) palette)
                          (tesela-kpi--lines (+ x 18) below fitted 'text 400 palette))
              below (+ below (tesela-kpi--below fitted)))))
    (list svg (- below y) zones)))

(defun tesela-kpi-tile (kpi width &optional focus palette height)
  "Return the region of KPI as a tile WIDTH wide.
It has the label, the number, how it has changed since the measure before, the
shape of its history from two measures on, its target and its note; and when KPI
has parts, a hexagon for each.  FOCUS is the id in focus, PALETTE maps the roles
to colours and HEIGHT is the least height."
  (let* ((palette (tesela-kpi-palette palette))
         (x 16) (room (- width 32))
         (reached (tesela-kpi-reached-p kpi))
         (label (tesela-kpi--title kpi x 27 room '(13.5 13 12) 'mid palette))
         (y (+ 27 (cdr label) 40))
         (size (tesela-kpi--figure-size kpi room '(34 30 26 22 18 14)))
         (left (- room (tesela-kpi--figure-width kpi size) 16))
         (svg (car label)) zones)
    (cl-flet ((add (piece) (setq svg (concat svg piece))))
      (add (tesela-kpi--figure kpi x y size palette))
      (when (cdr (seq-filter #'cdr (tesela-kpi-measures kpi)))
        (if (>= left 64)
            (let ((wide (min left 130)))
              (add (tesela-kpi--spark kpi (- (+ x room) wide) (- y 31) wide 36 palette)))
          (add (tesela-kpi--spark kpi (- x 2) (+ y 9) (+ room 4) 32 palette))
          (setq y (+ y 35))))
      (setq y (+ y 6))
      (when (plist-get kpi :parts)
        (pcase-let ((`(,drawn ,tall ,inner) (tesela-kpi--parts kpi x (+ y 8) room focus palette)))
          (add drawn)
          (setq y (+ y 8 tall) zones inner)))
      (pcase-let ((`(,change . ,lines) (tesela-kpi--change kpi x (+ y 18) room palette)))
        (add change)
        (setq y (+ y (* 18 lines))))
      (when-let* ((target (tesela-kpi--target-words kpi)))
        (setq y (+ y 18))
        (when reached (add (tesela-kpi--mark 'ok (+ x 5) (- y 4.4) palette)))
        (add (tesela-kpi--lines (if reached (+ x 15) x) y
                                (tesela-kpi--fit target (- room 15) '(12.5 11) 1) 'mid 500 palette)))
      (when-let* ((note (plist-get kpi :note))
                  (fitted (tesela-kpi--fit note room '(12.5 12) 8)))
        (setq y (+ y 18))
        (add (tesela-kpi--lines x y fitted 'faint 400 palette))
        (setq y (+ y (tesela-kpi--below fitted)))))
    (tesela-kpi--boxed kpi width (max (+ y 16) (or height 0)) svg zones focus palette)))

(defun tesela-kpi-pips (kpi width &optional focus palette height)
  "Return the region of KPI as how many out of how many, WIDTH wide.
There is a small hexagon for each of its :parts, with its state, and those that
are not `ok' are named.  FOCUS is the id in focus, PALETTE maps the roles to
colours and HEIGHT is the least height."
  (tesela-kpi-tile (append '(:format pips) kpi) width focus palette height))

;;;; Honey: a hexagon that fills up to its percentage

(defun tesela-kpi--wall (radius)
  "Return the right wall of a hexagon of RADIUS, from its top to its bottom.
Its corners are rounded.  It is a list of (DX . DY) from the centre: how far the
wall is at each height."
  (let ((corners (list (cons (- tesela-kpi--sin60) -0.5) (cons 0 -1.0) (cons tesela-kpi--sin60 -0.5)
                       (cons tesela-kpi--sin60 0.5) (cons 0 1.0) (cons (- tesela-kpi--sin60) 0.5))))
    (cl-flet ((mix (a b part) (cons (+ (* (- 1 part) (car a)) (* part (car b)))
                                    (+ (* (- 1 part) (cdr a)) (* part (cdr b))))))
      (cl-loop for (before corner after) on corners while after
               for from = (mix corner before 0.12) for to = (mix corner after 0.12)
               ;; of the corner at the top and of the one at the bottom, the right half
               for start = (if (= -1.0 (cdr corner)) 0.5 0)
               for end = (if (= 1.0 (cdr corner)) 0.5 1)
               append (cl-loop for i from 0 to 4
                               for part = (+ start (* (- end start) (/ i 4.0)))
                               for point = (mix (mix from corner part) (mix corner to part) part)
                               collect (cons (* radius (car point)) (* radius (cdr point))))))))

(defun tesela-kpi--reach (wall dy)
  "Return how far from the middle WALL is at the height DY."
  (or (cl-loop for ((x0 . y0) (x1 . y1)) on wall while y1
               when (and (<= y0 dy y1) (< y0 y1))
               return (+ x0 (* (- x1 x0) (/ (- dy y0) (float (- y1 y0))))))
      0.0))

(defun tesela-kpi--rise (wall share)
  "Return the height at which a cell of WALL is full up to SHARE, from 0 to 1."
  (let ((top (cdar wall)) (bottom (cdr (car (last wall)))))
    (- bottom (* share (- bottom top)))))

(defun tesela-kpi--honey (wall level covered tilt palette)
  "Return the honey of a cell of WALL that is full up to LEVEL, from 0 to 1.
Its surface is a slow wave that dies at the walls: there it is just at LEVEL.
COVERED is a list of (DY SIZE WIDTH), the lines of text in the middle: the edge
of the honey does not cross them out, and is left out when little of it would be
seen beside them.  TILT, 1 or -1, is which way the wave goes
and PALETTE has the colours."
  (let* ((dy (tesela-kpi--rise wall level))
         (reach (tesela-kpi--reach wall dy))
         (below (seq-filter (lambda (point) (> (cdr point) dy)) wall))
         (clear (cl-loop for (at size width) in covered
                         when (< (- at size) dy (+ at (* 0.5 size)))
                         maximize (+ 5 (/ width 2.0)))))
    (cl-flet* ((surface (tilt)
                 (cl-loop for i from 0 to 16 for part = (/ i 16.0)
                          collect (cons (* reach (- (* 2 part) 1))
                                        (+ dy (* tilt (min 3.0 (* 0.06 reach)) (sin (* float-pi part))
                                                 (sin (* 2.5 float-pi part)))))))
               (body (tilt opacity)
                 (format "<path d=\"%sZ\" fill=\"%s\" fill-opacity=\"%s\"/>"
                         (tesela-kpi--way
                          (append (surface tilt) below
                                  (mapcar (lambda (point) (cons (- (car point)) (cdr point)))
                                          (reverse below))))
                         (tesela-honeycomb-color 'accent palette) opacity)))
      (cond ((<= level 0) "")
            ((>= level 1) (format "<g class=\"tesela-honey\">%s</g>" (body tilt ".4")))
            (t (concat "<g class=\"tesela-honey\">" (body (- tilt) ".16") (body tilt ".3")
                       (if (and clear (< (- reach clear) (* 0.2 (cdr (car (last wall)))))) ""
                         (tesela-kpi--stroke
                          (tesela-kpi--way
                           (mapcar (lambda (point) (and (>= (abs (car point)) (or clear 0)) point))
                                   (surface tilt)))
                          'accent 2.4 palette))
                       "</g>"))))))

(defun tesela-kpi--vessel (kpi radius covered tilt focus palette)
  "Return the hexagon of KPI, of RADIUS about 0,0, with its honey and its target.
COVERED and TILT are those of `tesela-kpi--honey', FOCUS is the id in focus and
PALETTE has the colours.  The walls of one that is not known are dashed."
  (let ((wall (tesela-kpi--wall radius))
        (level (tesela-kpi-level kpi))
        (target (tesela-kpi--share kpi (tesela-kpi--target kpi)))
        (known (tesela-kpi-value kpi))
        (focused (tesela-kpi--focused-p kpi focus)))
    (concat
     (tesela-honeycomb-fill 0 0 radius 'panel palette)
     (if level (tesela-kpi--honey wall level covered tilt palette) "")
     (tesela-kpi--stroke (tesela-honeycomb-hex-path 0 0 radius (* 0.12 radius))
                         (cond (focused 'text) (known 'border) (t 'faint)) (if focused 3 1.4) palette
                         (if known "" " stroke-dasharray=\"5 5\""))
     (if (null target) ""
       (let* ((dy (tesela-kpi--rise wall target))
              (reach (tesela-kpi--reach wall dy))
              (long (max 6 (* 0.15 radius))))
         (tesela-kpi--stroke (format "M%.1f %.1fh%.1fM%.1f %.1fh%.1f"
                                     (- reach) dy long reach dy (- long))
                             'text 2.4 palette))))))

(defun tesela-kpi--name-at (radius)
  "Return how far below the middle of a cell of RADIUS its name is."
  (+ 9 (* 0.11 radius)))

(defun tesela-kpi--cell-name (kpi radius fit &optional sizes)
  "Return the name of KPI as it goes in a cell of RADIUS, as (SIZE . LINES).
FIT is what fits it, `tesela-kpi--fit' or `tesela-kpi--whole', at the first of
SIZES it can; those of the cell when not given."
  (let ((wall (tesela-kpi--wall radius))
        (small (< radius 76)))
    (funcall fit (tesela-kpi--name kpi)
             (lambda (lines size)
               (* 2 (- (tesela-kpi--reach wall (+ (tesela-kpi--name-at radius)
                                                  (* (1- lines) (tesela-kpi--leading size))))
                       (* 0.08 radius))))
             (or sizes (if small '(13 12 11 10) '(15 14 13 12 11 10))) (if small 3 2) t)))

(defun tesela-kpi--cell (kpi radius sizes tilt focus palette)
  "Return the region of KPI as a cell of RADIUS about 0,0 that fills with honey.
SIZES is (NUMBERS NAMES), the sizes at which its number and its name may go.
TILT is that of the wave, FOCUS the id in focus and PALETTE has the colours."
  (let* ((wall (tesela-kpi--wall radius))
         (state (plist-get kpi :state))
         (reached (tesela-kpi-reached-p kpi))
         (size (tesela-kpi--figure-size kpi (* 1.45 radius) (car sizes)))
         (name (tesela-kpi--cell-name kpi radius #'tesela-kpi--fit (cadr sizes)))
         (small (if (< radius 76) 11 11.5))
         (y (tesela-kpi--name-at radius))
         (words "") covered)
    (cl-labels ((room (dy) (* 2 (- (tesela-kpi--reach wall dy) (* 0.09 radius))))
                (say (text dy size role weight &optional mark)
                  ;; a line in the middle, with what goes before it
                  (let* ((wide (+ (if mark 16 0) (tesela-honeycomb-text-width text size (> weight 500))))
                         (x (if mark (+ 16 (/ wide -2.0)) 0)))
                    (push (list dy size wide) covered)
                    (setq words (concat words (if mark (funcall mark (- x 10) (- dy (* 0.35 size))) "")
                                        (tesela-kpi--text x dy text size role weight palette
                                                          (if mark "start" "middle")))))))
      (push (list (* -0.04 radius) size (tesela-kpi--figure-width kpi size)) covered)
      (dolist (line (cdr name))
        (say line y (car name) 'text 600)
        (setq y (+ y (tesela-kpi--leading (car name)))))
      ;; how it has changed, and its note, where there is room for them whole
      (pcase-let ((`(,arrow ,role ,what ,_) (tesela-kpi--change-words kpi)))
        (when (and arrow (<= y (* 0.72 radius))
                   (<= (+ 16 (tesela-honeycomb-text-width what small t)) (room y)))
          (say what y small 'text 600 (lambda (x y) (tesela-kpi--arrow arrow x y role palette)))
          (setq y (+ y 15))))
      (when-let* ((note (plist-get kpi :note)))
        (cl-loop for count from 1 to 2
                 for lines = (tesela-kpi--wrap note (room (+ y (* 14 (1- count)))) small nil)
                 when (and lines (<= (length lines) count) (<= (+ y (* 14 (1- count))) (* 0.78 radius)))
                 return (dolist (line lines) (say line y small 'text 400) (setq y (+ y 14)))))
      ;; at the top, that something is wrong; or what it had to get to, and if it has
      (let ((target (tesela-kpi--target-words kpi)) (top (* -0.58 radius))
            (tick (lambda (x y) (tesela-kpi--mark 'ok x y palette))))
        (cond ((or (memq state '(warning error))
                   (and (null target) state))
               (push (list top 12 14) covered)
               (setq words (concat words (tesela-kpi--mark state 0 (- top 5) palette))))
              ((and target (<= (+ 16 (tesela-honeycomb-text-width target small)) (room (- top 9))))
               (say target top small 'text 400 (and reached tick)))
              (reached (push (list top 12 14) covered)
                       (setq words (concat words (funcall tick 0 (- top 5)))))))
      (let ((drawn
             (tesela-kpi--pressable
              kpi (tesela-kpi-say kpi)
              (concat
               (tesela-kpi--vessel kpi radius covered tilt focus palette)
               (tesela-kpi--figure kpi 0 (* -0.04 radius) size palette "middle")
               words)
              (tesela-honeycomb--poly 0 0 radius))))
        (tesela-kpi--region 0 0 (car drawn) (cdr drawn))))))

(defconst tesela-kpi--pitch 1.835 "From a cell to the next one of its row, for a radius of one.")
(defconst tesela-kpi--rank 1.589 "From a row of cells to the next one, for a radius of one.")

(defun tesela-kpi--comb-rows (count columns narrow)
  "Return the rows of a comb of COUNT cells, as a list of (CELLS . OFFSET).
A row of COLUMNS and one with a cell fewer go in turns, the second kind half a
cell inside, and first when NARROW.  OFFSET is where the first cell of a row is,
in cells; those of a row that is not full go in its middle."
  (let (rows)
    (while (> count 0)
      (let* ((most (if narrow (max 1 (1- columns)) columns))
             (cells (min count most)))
        (push (cons cells (+ (/ (- most cells) 2) (if narrow 0.5 0))) rows)
        (setq count (- count cells) narrow (not narrow))))
    (nreverse rows)))

(defun tesela-kpi--comb (kpis width)
  "Return (RADIUS WIDE . ROWS), the best comb for KPIS in WIDTH.
WIDE is how many cells wide it is and ROWS are as in `tesela-kpi--comb-rows',
their offsets from its left.  The cells are as large as they can, up to those
of the house, while the comb is not too tall, and one row of many is not a comb.
But before all that come cells that can be read and hold their names whole."
  (let ((count (length kpis)) broken best most)
    (cl-flet ((broken (radius)
                ;; how many names do not fit whole: it is the same for many combs
                (or (alist-get radius broken)
                    (setf (alist-get radius broken)
                          (seq-count (lambda (kpi)
                                       (not (tesela-kpi--cell-name kpi radius #'tesela-kpi--whole)))
                                     kpis)))))
      (dotimes (i (* 2 (1+ count)))
        (let* ((rows (tesela-kpi--comb-rows count (1+ (/ i 2)) (cl-oddp i)))
               (left (apply #'min (mapcar #'cdr rows)))
               (wide (- (cl-loop for (cells . at) in rows maximize (+ cells at)) left))
               (radius (min 97.0 (/ (- width 8) (* tesela-kpi--pitch wide))))
               (tall (* radius (+ 2 (* tesela-kpi--rank (1- (length rows))))))
               (worth (- radius
                         (if (< radius 52) 1000000 (* 10000 (broken radius)))
                         (max 0 (- tall 560))
                         (if (and (> count 2) (null (cdr rows))) 2 0)
                         (* 0.2 (length rows))
                         ;; rows that are not all centred
                         (if (cl-loop for (cells . at) in rows
                                      always (= wide (+ cells (* 2 (- at left)))))
                             0 0.1))))
          (when (or (null most) (> worth most))
            (setq most worth
                  best (cons radius
                             (cons wide (mapcar (lambda (row) (cons (car row) (- (cdr row) left)))
                                                rows))))))))
    best))

(defun tesela-kpi-honey (kpis width &optional focus palette)
  "Return the region of KPIS as a comb WIDTH wide, whose cells fill with honey.
The height of the honey is how full each one is and the notches in the walls,
where its target is.  The number is always written: one that is not known has a
dashed cell and no honey, and one that has no :max no honey either.  FOCUS is
the id in focus and PALETTE maps the roles to colours."
  (pcase-let* ((palette (tesela-kpi-palette palette))
               (`(,radius ,wide . ,rows) (tesela-kpi--comb kpis width))
               (step (* radius tesela-kpi--pitch))
               (left (+ (/ (- width (* wide step)) 2.0) (/ step 2)))
               ;; one size for all the numbers, and one for the names but the very long
               (numbers (mapcar (lambda (size) (round (* size radius)))
                                '(0.43 0.38 0.33 0.28 0.23 0.18)))
               (number (apply #'min (mapcar (lambda (kpi)
                                              (tesela-kpi--figure-size kpi (* 1.45 radius) numbers))
                                            kpis)))
               (numbers (seq-filter (lambda (size) (<= size (max (nth 2 numbers) number))) numbers))
               (name (apply #'min (mapcar (lambda (kpi)
                                            (car (tesela-kpi--cell-name kpi radius #'tesela-kpi--fit)))
                                          kpis)))
               (sizes (seq-filter (lambda (size) (<= size (max 12 name))) '(15 14 13 12 11 10)))
               (rest kpis)
               (placed nil))
    (cl-loop for (cells . at) in rows for i from 0
             do (dotimes (j cells)
                  (push (list (+ left (* step (+ at j))) (+ radius 3 (* i radius tesela-kpi--rank))
                              (tesela-kpi--cell (pop rest) radius (list numbers sizes)
                                                (if (cl-evenp (+ i j)) 1 -1) focus palette))
                        placed)))
    (let ((tall (+ 6 (* radius (+ 2 (* tesela-kpi--rank (1- (length rows))))))))
      ;; a small cell has no room to say what its notches mean
      (when (and (< radius 76) (seq-some #'tesela-kpi--target kpis))
        (push (list 0 0 (tesela-kpi--region
                         width 0 (tesela-kpi--legend kpis width (+ tall 20) palette)))
              placed)
        (setq tall (+ tall 28)))
      (tesela-kpi--join width tall (nreverse placed)))))

;;;; The ranking

(defun tesela-kpi--ranked (kpis)
  "Return KPIS, the largest value first and those not known last."
  (append (seq-sort-by #'tesela-kpi-value #'> (seq-filter #'tesela-kpi-value kpis))
          (seq-remove #'tesela-kpi-value kpis)))

(defun tesela-kpi--top (kpis)
  "Return the value whose bar is the longest there can be, in a ranking of KPIS.
It is that of a full one when they all have the same, and the largest when not."
  (let ((full (delete-dups (mapcar #'tesela-kpi-full kpis))))
    (if (and (car full) (null (cdr full))) (car full)
      (apply #'max 0 (delq nil (append (mapcar #'tesela-kpi-value kpis)
                                       (mapcar #'tesela-kpi--target kpis)))))))

(defun tesela-kpi--row (kpi width start room top focus palette)
  "Return the region of KPI as a row of a ranking WIDTH wide.
Its bar begins at START and has ROOM for a value of TOP; when START is not after
the name, the bar goes below it.  FOCUS is the id in focus and PALETTE has the
colours."
  (let* ((beside (> start 10))
         (side (if beside (- start 22) (- width 20)))
         (name (tesela-kpi--title kpi 10 21 side '(14 13 12) 'text palette))
         (note (and (plist-get kpi :note)
                    (tesela-kpi--fit (plist-get kpi :note) side '(12 11.5) 8)))
         (value (tesela-kpi-value kpi))
         (target (tesela-kpi--target kpi))
         (after (+ 21 (cdr name)))
         (bottom (if note (+ after 17 (tesela-kpi--below note)) after))
         (middle (if beside 16 (+ bottom 17)))
         (height (if beside (+ bottom 11) (+ middle 15)))
         (long (lambda (value) (if (> top 0) (* room (min 1.0 (max 0.0 (/ value (float top))))) 0)))
         (bar (if value (funcall long value) 0))
         (figure (tesela-kpi-figure kpi))
         (whole
          (tesela-kpi--pressable
           kpi (tesela-kpi-say kpi)
           (concat
            (tesela-honeycomb-rect 0 0 width height 8 (if (tesela-kpi--focused-p kpi focus) 'text 'none)
                                   nil nil 0.12 palette)
            (car name)
            (if note (tesela-kpi--lines 10 (+ after 17) note 'faint 400 palette) "")
            (if (<= bar 0) ""
              (let ((round (min 4 (/ bar 2.0))))
                (format (concat "<path d=\"M%.1f %.1fh%.1fq%.1f 0 %.1f %.1fv%.1fq0 %.1f -%.1f %.1f"
                                "h-%.1fZ\" fill=\"%s\"/>")
                        start (- middle 7) (- bar round) round round round (- 14 round round)
                        round round round (- bar round) (tesela-honeycomb-color 'accent palette))))
            (tesela-kpi--stroke (format "M%.1f %.1fv22" start (- middle 11)) 'border 1.2 palette)
            (tesela-kpi--text (+ start 8 (max bar (if target (+ 2 (funcall long target)) 0)))
                              (+ middle 5) figure 14 (if value 'text 'faint) 650 palette)
            (if (null target) ""
              (tesela-kpi--stroke (format "M%.1f %.1fv20" (+ start (funcall long target)) (- middle 10))
                                  'text 2.4 palette)))
           (tesela-kpi--corners 0 0 width height))))
    (tesela-kpi--region width height (car whole) (cdr whole))))

(defun tesela-kpi-ranking (kpis width &optional focus palette)
  "Return the region of KPIS as a ranking WIDTH wide, the largest value first.
There is a row for each, with its name, a bar and its number.  All the bars
begin at the same line and have the same scale; one that is not known has no bar
and goes last.  When WIDTH leaves no room for a bar beside the names it goes
below them.  FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let* ((palette (tesela-kpi-palette palette))
         (top (tesela-kpi--top kpis))
         (names (cl-loop for kpi in kpis
                         maximize (max (+ (if (plist-get kpi :state) 18 0)
                                          (tesela-honeycomb-text-width (tesela-kpi--name kpi) 14))
                                       ;; a note may take two lines: it does not widen the names
                                       (min (* 0.3 width) (tesela-honeycomb-text-width
                                                           (or (plist-get kpi :note) "") 12)))))
         (figures (cl-loop for kpi in kpis
                           maximize (tesela-honeycomb-text-width (tesela-kpi-figure kpi) 14 t)))
         (start (if (<= names (* 0.42 width)) (+ 24 names) 10))
         (room (max 0 (- width start figures 20)))
         (y 0) placed)
    (dolist (kpi (tesela-kpi--ranked kpis))
      (let ((row (tesela-kpi--row kpi width start room top focus palette)))
        (push (list 0 y row) placed)
        (setq y (+ y (tesela-kpi--height row)))))
    (when (seq-some #'tesela-kpi--target kpis)
      (push (list 0 0 (tesela-kpi--region
                       width 0 (tesela-kpi--legend kpis width (+ y 20) palette)))
            placed)
      (setq y (+ y 26)))
    (tesela-kpi--join width y (nreverse placed))))

;;;; The line in time

(defun tesela-kpi--scale (values &optional zero)
  "Return (LOW HIGH STEP), the axis for VALUES: round numbers, and few of them.
It begins at zero, unless that would leave the line flat at the top and ZERO is
nil."
  (let* ((low (apply #'min values)) (high (apply #'max values))
         (low (if (and (>= low 0) (or zero (<= low (* 0.7 high)))) 0 low))
         (high (if (> high low) high (+ low (if (zerop low) 1 (* 0.1 (abs low))))))
         (rough (/ (- high low) 3.0))
         (unit (expt 10.0 (floor (log rough 10))))
         (step (* unit (seq-find (lambda (n) (>= (* n unit) (* 0.999 rough))) '(1 2 2.5 5 10) 10))))
    (list (* step (floor (+ 1e-9 (/ low step)))) (* step (ceiling (- (/ high step) 1e-9))) step)))

(defun tesela-kpi--runs (points)
  "Return POINTS parted at each nil, without the nils: a list of lists."
  (let (runs run)
    (dolist (point points)
      (if point (push point run)
        (when run (push (nreverse run) runs))
        (setq run nil)))
    (nreverse (if run (cons (nreverse run) runs) runs))))

(defun tesela-kpi--dates (measures xs)
  "Return the dates to write under MEASURES, that are at XS: (X ANCHOR DATE) each.
The last one is always there, the first when there is room for both, and then
those between that leave air."
  (let* ((dated (cl-loop for (seconds . _) in measures for x in xs
                         when seconds collect (cons x seconds)))
         (first (car dated)) (last (car (last dated)))
         kept)
    (dolist (measure (delete-dups (append (list last first) (cdr (butlast dated)))))
      (when measure
        (let* ((date (tesela-kpi--day (cdr measure)
                                      (and (cdr dated) (cdr (if (eq measure last) first last)))))
               (wide (tesela-honeycomb-text-width date 11))
               (anchor (cond ((eq measure last) "end") ((eq measure first) "start") (t "middle")))
               (from (- (car measure) (pcase anchor ("end" wide) ("start" 0) (_ (/ wide 2.0))))))
          (unless (seq-some (lambda (other) (and (< from (+ (cadr other) 16))
                                                 (< (car other) (+ from wide 16))))
                            kept)
            (push (list from (+ from wide) (car measure) anchor date) kept)))))
    (mapcar #'cddr kept)))

(defun tesela-kpi--line (kpi points bottom palette)
  "Return the line of KPI through POINTS, over the ground at BOTTOM.
A point is (X Y SECONDS . VALUE), or nil where the measure is not known: there
the line is cut.  With a BOTTOM, what is under the line is filled, thinly.
Each measure says what it was to the pointer, in a circle larger than its dot.
PALETTE has the colours."
  (let ((accent (tesela-honeycomb-color 'accent palette))
        (end (car (last points))))
    (concat
     (mapconcat
      (lambda (run)
        (let ((way (tesela-kpi--way (mapcar (lambda (point) (cons (car point) (cadr point))) run))))
          (if (null (cdr run)) ""
            (concat (if bottom
                        (format "<path d=\"%sL%.1f %.1fL%.1f %.1fZ\" fill=\"%s\" fill-opacity=\".1\"/>"
                                way (caar (last run)) bottom (caar run) bottom accent)
                      "")
                    (tesela-kpi--stroke way 'accent 2.2 palette)))))
      (tesela-kpi--runs points) "")
     (mapconcat
      (pcase-lambda (`(,x ,y ,seconds . ,value))
        (concat (format (concat "<g><title>%s</title><circle cx=\"%.1f\" cy=\"%.1f\" r=\"10\""
                                " fill-opacity=\"0\"/>")
                        (tesela-honeycomb-escape
                         (concat (if seconds (concat (tesela-kpi--day seconds) ": ") "")
                                 (tesela-kpi-figure (plist-put (copy-sequence kpi) :value value))))
                        x y)
                (if (or (equal x (car end)) (> (length points) 24)) ""
                  (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"2.6\" fill=\"%s\"/>" x y accent))
                "</g>"))
      (delq nil (copy-sequence points)) "")
     (if end (tesela-kpi--dot (cons (car end) (cadr end)) palette) ""))))

(defun tesela-kpi--plot (kpi measures known top right bottom palette)
  "Return MEASURES of KPI drawn between TOP, RIGHT and BOTTOM.
KNOWN are the values that are known, one at least.  After RIGHT go the last
value and the name of the target.  PALETTE has the colours."
  (pcase-let* ((target (tesela-kpi--target kpi))
               (`(,low ,high ,step)
                (tesela-kpi--scale (if target (cons target known) known)
                                   (= (apply #'min known) (apply #'max known))))
               (ticks (cl-loop for i from 0 to (round (/ (- high low) step))
                               collect (+ low (* i step))))
               (left (+ 24 (cl-loop for tick in ticks
                                    maximize (tesela-honeycomb-text-width (tesela-kpi-number tick 2) 11))))
               (up (lambda (value)
                     (- bottom (* (- bottom top) (/ (- value low) (float (- high low)))))))
               (xs (mapcar (lambda (place) (+ left 5 (* place (- right left 10))))
                           (tesela-kpi--places measures)))
               (points (cl-loop for measure in measures for x in xs
                                collect (and (cdr measure)
                                             (append (list x (funcall up (cdr measure))) measure))))
               (end (or (cadr (car (last points))) (/ (+ top bottom) 2.0))))
    (concat
     (mapconcat (lambda (tick)
                  (let ((y (funcall up tick)))
                    (concat (format "<path d=\"M%.1f %.1fH%.1f\" stroke=\"%s\" stroke-width=\"1\"/>"
                                    left y right (tesela-honeycomb-color 'border palette))
                            (tesela-kpi--text (- left 8) (+ y 4) (tesela-kpi-number tick 2)
                                              11 'faint 400 palette "end"))))
                ticks "")
     (if (null target) ""
       (let ((y (funcall up target)))
         (concat (tesela-kpi--stroke (format "M%.1f %.1fH%.1f" left y right) 'mid 1.5 palette
                                     " stroke-dasharray=\"6 5\"")
                 ;; its name is at its end, and makes room for the last value
                 (tesela-kpi--text (+ right 12)
                                   (+ 4 (cond ((>= (abs (- y end)) 19) y)
                                              ((<= y end) (- end 19))
                                              (t (+ end 19))))
                                   (tesela-kpi--target-words kpi) 12 'mid 500 palette))))
     (tesela-kpi--line kpi points (and (zerop low) bottom) palette)
     (tesela-kpi--text (+ right 12) (+ end 5.5) (tesela-kpi-figure kpi) 16
                       (if (tesela-kpi-value kpi) 'text 'faint) 650 palette)
     (mapconcat (pcase-lambda (`(,x ,anchor ,date))
                  (tesela-kpi--text x (+ bottom 18) date 11 'faint 400 palette anchor))
                (tesela-kpi--dates measures xs) ""))))

(defun tesela-kpi-trend (kpi width &optional focus palette height)
  "Return the region of KPI as a line in time, WIDTH wide.
Its last value is written at the end of the line, and its target is a thin
dashed one.  Where a measure is not known the line is cut.  A single measure is
a dot and the words «first measure»: there is no line to draw yet.  FOCUS is the
id in focus, PALETTE maps the roles to colours and HEIGHT is the least height."
  (let* ((palette (tesela-kpi-palette palette))
         (kpi (if (plist-member kpi :history) kpi (append kpi '(:history nil))))
         (measures (tesela-kpi-measures kpi))
         (known (delq nil (mapcar #'cdr measures)))
         (room (- width 32))
         (label (tesela-kpi--title kpi 16 27 room '(13.5 13 12) 'mid palette))
         (y (+ 27 (cdr label)))
         (change (tesela-kpi--change kpi 16 (+ y 20) room palette))
         (note (and (plist-get kpi :note)
                    (tesela-kpi--fit (plist-get kpi :note) room '(12.5 12) 8)))
         (foot (+ 38 (if note (+ 20 (tesela-kpi--below note)) 0)))
         (top (+ y 26 (* 18 (cdr change))))
         (tall (max (+ top (if (< width 480) 118 150) foot) (or height 0)))
         (bottom (- tall foot))
         (gutter (+ 14 (max (tesela-honeycomb-text-width (tesela-kpi-figure kpi) 16 t)
                            (tesela-honeycomb-text-width (or (tesela-kpi--target-words kpi) "") 12 t)))))
    (tesela-kpi--boxed
     kpi width tall
     (concat (car label) (car change)
             (if known
                 (tesela-kpi--plot kpi measures known top (- width 16 gutter) bottom palette)
               (tesela-kpi--figure kpi (/ width 2.0) (+ 10 (/ (+ top bottom) 2.0)) 34 palette
                                   "middle"))
             (if note (tesela-kpi--lines 16 (+ bottom 42) note 'faint 400 palette) ""))
     nil focus palette)))

;;;; The strip

(defconst tesela-kpi--figure-sizes '(22 19 16 14) "The sizes of the number of a small tile.")

(defun tesela-kpi--small-room (kpi width)
  "Return (X . ROOM), where the text of KPI goes in a small tile WIDTH wide.
One that can be full has a little cell before it."
  (let ((x (if (tesela-kpi-full kpi) 60 14)))
    (cons x (- width x 12))))

(defun tesela-kpi--small-beside-p (kpi width)
  "Return non-nil when how KPI has changed fits beside its number.
WIDTH is that of its small tile."
  (let ((room (cdr (tesela-kpi--small-room kpi width)))
        (words (tesela-kpi--change-words kpi)))
    (or (null (car words))
        (<= (+ (tesela-kpi--figure-width
                kpi (tesela-kpi--figure-size kpi room tesela-kpi--figure-sizes))
               29 (tesela-honeycomb-text-width (nth 2 words) 12 t))
            room))))

(defun tesela-kpi--small (kpi width height beside focus palette)
  "Return the region of KPI as a small tile, WIDTH wide and HEIGHT tall at least.
How it has changed goes after its number when BESIDE, and below when not.  FOCUS
is the id in focus and PALETTE has the colours."
  (pcase-let* ((`(,x . ,room) (tesela-kpi--small-room kpi width))
               (`(,arrow ,role ,what . ,_) (tesela-kpi--change-words kpi))
               (name (tesela-kpi--title kpi x 22 room '(12.5 12 11) 'mid palette t))
               (size (tesela-kpi--figure-size kpi room tesela-kpi--figure-sizes))
               (y (+ 47 (cdr name)))
               (tall (max height (+ y (if (and arrow (not beside)) 32 14)))))
    (tesela-kpi--boxed
     kpi width tall
     (concat
      (if (tesela-kpi-full kpi)
          (format "<g transform=\"translate(32 %.1f)\">%s</g>" (/ tall 2.0)
                  (tesela-kpi--vessel kpi 21 nil 1 nil palette))
        "")
      (car name)
      (tesela-kpi--figure kpi x y size palette)
      (if (null arrow) ""
        (let ((x (if beside (+ x 14 (tesela-kpi--figure-width kpi size)) x))
              (y (if beside (- y 1) (+ y 18))))
          (concat (tesela-kpi--arrow arrow (+ x 5) (- y 4.2) role palette)
                  (tesela-kpi--text (+ x 15) y what 12 role 600 palette)))))
     nil focus palette)))

(defun tesela-kpi-strip (kpis width &optional focus palette)
  "Return the region of KPIS as a strip of small tiles WIDTH wide, in a row.
It goes on in more rows when they do not fit.  It is made to be put above
something else.  FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let ((palette (tesela-kpi-palette palette)) below)
    (tesela-kpi--grid kpis width 164 10 0
                      (lambda (kpi wide tall)
                        ;; all in the same way, so that they line up
                        (unless below
                          (setq below (if (seq-every-p
                                           (lambda (kpi) (tesela-kpi--small-beside-p kpi wide)) kpis)
                                          'no 'yes)))
                        (tesela-kpi--small kpi wide tall (eq below 'no) focus palette))
                      340)))

;;;; The board

(defun tesela-kpi--piece (kpi width height focus palette)
  "Return the region of KPI in its own :format, WIDTH wide and HEIGHT at least.
FOCUS is the id in focus and PALETTE has the colours."
  (pcase (plist-get kpi :format)
    ('pips (tesela-kpi-pips kpi width focus palette height))
    ('trend (tesela-kpi-trend kpi width focus palette height))
    ('honey (tesela-kpi--framed (tesela-kpi-honey (list kpi) (- width 32) focus palette)
                                height palette))
    ('ranking (tesela-kpi--framed (tesela-kpi-ranking (list kpi) (- width 32) focus palette)
                                  height palette t))
    (_ (tesela-kpi-tile kpi width focus palette height))))

(defun tesela-kpi--least (format)
  "Return how wide a piece of FORMAT is at least, when there are several in a row."
  (pcase format ('trend 300) ('pips 228) (_ 200)))

(defun tesela-kpi--section (section width height gap focus palette)
  "Return the region of SECTION, its title over its pieces, WIDTH wide.
It is HEIGHT tall at least, and GAP is the air between two pieces.  FOCUS is the
id in focus and PALETTE has the colours."
  (let* ((format (plist-get section :format))
         (kpis (plist-get section :indicators))
         (title (and (plist-get section :title)
                     (tesela-kpi--fit (plist-get section :title) (- width 4) '(15 14 13) 5 t)))
         (top (if title (+ 32 (tesela-kpi--below title)) 0))
         (height (max 0 (- height top)))
         (pieces
          (pcase format
            ('honey (tesela-kpi--framed (tesela-kpi-honey kpis (- width 32) focus palette)
                                        height palette))
            ('ranking (tesela-kpi--framed (tesela-kpi-ranking kpis (- width 32) focus palette)
                                          height palette t))
            ('strip (tesela-kpi-strip kpis width focus palette))
            (_ (tesela-kpi--grid kpis width (tesela-kpi--least format) gap height
                                 (lambda (kpi wide tall)
                                   (tesela-kpi--piece (append (list :format format) kpi)
                                                      wide tall focus palette)))))))
    (tesela-kpi--join
     width (+ top (tesela-kpi--height pieces))
     (list (list 0 0 (tesela-kpi--region
                      width top (if title (tesela-kpi--lines 2 18 title 'text 600 palette) "")))
           (list 0 top pieces)))))

(defun tesela-kpi--span (section)
  "Return how many columns of a board SECTION asks for."
  (let ((count (length (plist-get section :indicators))))
    (max 1 (ceiling (- (/ (pcase (plist-get section :format)
                            ;; two rows of cells of the largest size
                            ('honey (+ 32 (* 178 (/ (1+ count) 2))))
                            ('ranking 1)
                            ('strip (* 180 count))
                            (format (* (+ 16 (tesela-kpi--least format)) count)))
                          400.0)
                       0.35)))))

(defun tesela-kpi--pack (sections width gap)
  "Return SECTIONS in rows WIDTH wide, GAP apart: lists of (SECTION X . WIDE).
There are no more columns than they ask for, and those of a row take all of it."
  (let* ((spans (mapcar #'tesela-kpi--span sections))
         (columns (min (max 1 (floor (+ width gap) (+ 360 gap))) (apply #'+ 0 spans)))
         (used 0) row rows)
    (cl-loop for section in sections for span in spans
             for asked = (min span columns)
             do (when (> (+ used asked) columns)
                  (push (nreverse row) rows)
                  (setq row nil used 0))
             (push (cons section asked) row)
             (setq used (+ used asked)))
    (when row (push (nreverse row) rows))
    (mapcar (lambda (row)
              (cl-mapcar (lambda (cell place) (cons (car cell) place))
                         row (tesela-kpi--columns width (mapcar #'cdr row) gap)))
            (nreverse rows))))

(defun tesela-kpi-board (board width &optional focus palette)
  "Return the region of BOARD, WIDTH wide.
BOARD is (:title :subtitle :indicators :sections), and any can be missing.
Its :indicators go in a row at the top, each in its own :format, a tile when it
says none; a section is (:title :format :indicators) and all its pieces have its
format: `tile', `honey', `ranking', `pips', `trend' or `strip'.  On a narrow
WIDTH everything goes in one column.  FOCUS is the id in focus and PALETTE maps
the roles to colours."
  (let* ((palette (tesela-kpi-palette palette))
         (margin (if (< width 600) 12 24))
         (gap (if (< width 600) 12 16))
         (room (- width margin margin))
         (kpis (plist-get board :indicators))
         (sections (seq-filter (lambda (section) (plist-get section :indicators))
                               (plist-get board :sections)))
         (y margin) placed)
    (cl-flet ((add (x region) (push (list (+ margin x) y region) placed)))
      (when (plist-get board :title)
        (let* ((title (tesela-kpi--fit (plist-get board :title) room '(26 23 20 17) 4 t))
               (subtitle (and (plist-get board :subtitle)
                              (tesela-kpi--fit (plist-get board :subtitle) room '(14 13) 8)))
               (below (+ 24 (tesela-kpi--below title))))
          (add 0 (tesela-kpi--region
                  room 0 (concat (tesela-kpi--lines 2 24 title 'text 650 palette)
                                 (if subtitle
                                     (tesela-kpi--lines 2 (+ below 22) subtitle 'mid 400 palette)
                                   ""))))
          (setq y (+ y below (if subtitle (+ 22 (tesela-kpi--below subtitle)) 0) 20))))
      (when kpis
        (let* ((least (cl-loop for kpi in kpis
                               maximize (tesela-kpi--least (plist-get kpi :format))))
               (row (tesela-kpi--grid kpis room least gap 0
                                     (lambda (kpi wide tall)
                                       (tesela-kpi--piece kpi wide tall focus palette)))))
          (add 0 row)
          (setq y (+ y (tesela-kpi--height row) gap 6))))
      (dolist (row (tesela-kpi--pack sections room gap))
        (cl-flet ((draw (cell tall)
                    (tesela-kpi--section (car cell) (cddr cell) tall gap focus palette)))
          (let ((tall (apply #'max (mapcar (lambda (cell) (tesela-kpi--height (draw cell 0))) row))))
            (dolist (cell row) (add (cadr cell) (draw cell tall)))
            (setq y (+ y tall gap 6))))))
    (tesela-kpi--join width (+ y (- margin gap 6)) (nreverse placed))))

;;;; The same in text

(defvar tesela-kpi-press-function #'ignore
  "What pressing a button of the text does: it is called with its zone.
The zone is (:id ID :action ACTION), like those of the drawing.")

(defun tesela-kpi--press (button)
  "Tell `tesela-kpi-press-function' that BUTTON has been pressed."
  (funcall tesela-kpi-press-function (button-get button 'tesela-kpi-zone)))

(defun tesela-kpi--button (text kpi role focus palette)
  "Return TEXT in ROLE, as a button when KPI, or the part it is, can be pressed.
FOCUS is the id in focus and PALETTE has the colours."
  (let ((id (plist-get kpi :id))
        (face (list :foreground (tesela-color role palette) :weight 'bold)))
    (if (null id)
        (propertize text 'face face)
      (make-text-button (copy-sequence text) nil
                        'face (append (if (tesela-kpi--focused-p kpi focus) '(:inverse-video t))
                                      face '(:underline t))
                        'follow-link t 'help-echo (tesela-kpi-say kpi)
                        'action #'tesela-kpi--press
                        'tesela-kpi-zone (list :id (format "%s" id)
                                               :action (or (plist-get kpi :action) 'kpi))))))

(defun tesela-kpi--sign (state)
  "Return the character that stands for STATE in text."
  (pcase state ('ok "✓") ('warning "!") ('error "✗") (_ tesela-unknown)))

(defun tesela-kpi--fill (text columns &optional used)
  "Return TEXT in lines of COLUMNS, parted at its spaces, two columns inside.
When it fits after the USED columns of the line it follows, it goes on there."
  (if (and used (<= (+ used 2 (string-width text)) columns))
      (concat "  " text)
    (let ((line "") lines)
      (dolist (word (split-string text " " t))
        (if (and (not (string-empty-p line)) (> (+ 3 (string-width line) (string-width word)) columns))
            (setq lines (cons line lines) line word)
          (setq line (if (string-empty-p line) word (concat line " " word)))))
      (mapconcat (lambda (line) (concat "\n  " line)) (nreverse (cons line lines)) ""))))

(defun tesela-kpi--text-change (kpi palette &optional short)
  "Return how KPI has changed, in text, or nil; without since when if SHORT.
PALETTE has the colours."
  (pcase-let ((`(,arrow ,role ,what ,since) (tesela-kpi--change-words kpi)))
    (when what
      (concat (tesela--ink (concat (pcase arrow ('up "▲ ") ('down "▼ ") ('same "= ") (_ "")) what)
                           role palette (and arrow t))
              (if (and since (not short)) (tesela--ink (concat " " since) 'mid palette) "")))))

(defun tesela-kpi--text-details (kpi columns palette &optional used)
  "Return what there is to say of KPI besides its number, or an empty string.
It goes in lines of COLUMNS below that of the number, or in that same line when
it fits after the USED columns of it.  PALETTE has the colours."
  (let* ((target (tesela-kpi--target-words kpi))
         (details (delq nil (list (tesela-kpi--text-change kpi palette)
                                  (and target
                                       (concat (if (tesela-kpi-reached-p kpi)
                                                   (tesela--ink (concat (tesela-kpi--sign 'ok) " ")
                                                                'ok palette t)
                                                 "")
                                               (tesela--ink target 'mid palette)))
                                  (and (plist-get kpi :note)
                                       (tesela--ink (plist-get kpi :note) 'faint palette))))))
    (concat
     (mapconcat (lambda (part)
                  (concat "\n  " (tesela-kpi--text-state part palette)
                          " " (tesela--ink (tesela-kpi--part-words part) 'text palette)))
                (tesela-kpi--failing kpi) "")
     (if details (tesela-kpi--fill (string-join details " · ") columns used) ""))))

(defun tesela-kpi--text-state (kpi palette)
  "Return the sign of the state of KPI, or of a part, in its colour in PALETTE."
  (let ((state (plist-get kpi :state)))
    (tesela--ink (tesela-kpi--sign state) (or state 'faint) palette t)))

(defun tesela-kpi--text-figure (kpi palette)
  "Return the number of KPI in text, with the colours of PALETTE."
  (tesela--ink (tesela-kpi-figure kpi) (if (tesela-kpi-value kpi) 'text 'faint) palette t))

(defun tesela-kpi--text-head (kpi columns after focus palette)
  "Return the name of KPI and its number in text, with AFTER behind it.
The number goes in the next line when they do not fit in one of COLUMNS.  FOCUS
is the id in focus and PALETTE has the colours."
  (let ((name (tesela-kpi--button (tesela-kpi--name kpi) kpi 'text focus palette))
        (rest (concat "  " (tesela-kpi--text-figure kpi palette) after)))
    (concat name (if (> (+ (string-width name) (string-width rest)) columns) "\n" "") rest)))

(defun tesela-kpi--text-spark (kpi palette)
  "Return the history of KPI as a character for each measure, the last thirty.
There is none for less than two.  PALETTE has the colours."
  (let* ((measures (mapcar #'cdr (tesela-kpi-measures kpi)))
         (known (delq nil (copy-sequence measures))))
    (if (null (cdr known)) ""
      (let ((low (apply #'min known)) (high (apply #'max known)))
        (concat "  " (tesela--ink
                      (mapconcat (lambda (value)
                                   (cond ((null value) tesela-unknown)
                                         ((= low high) "▄")
                                         (t (let ((share (/ (- value low) (float (- high low)))))
                                              (string (aref tesela--blocks (round (* 7 share))))))))
                                 (last measures 30) "")
                      'accent palette))))))

(defun tesela-kpi-tile-text (kpi columns &optional focus palette)
  "Return KPI in text, in lines of COLUMNS: the twin of `tesela-kpi-tile'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let ((palette (tesela-kpi-palette palette)))
    (concat (if (plist-get kpi :state) (concat (tesela-kpi--text-state kpi palette) " ") "")
            (tesela-kpi--text-head kpi (- columns 2) (tesela-kpi--text-spark kpi palette) focus palette)
            (if (plist-get kpi :parts)
                (concat "\n  "
                        (mapconcat (lambda (part)
                                     (let ((state (plist-get part :state)))
                                       (tesela-kpi--button (tesela-kpi--sign state) part
                                                           (or state 'faint) focus palette)))
                                   (plist-get kpi :parts) " "))
              "")
            (tesela-kpi--text-details kpi columns palette))))

(defun tesela-kpi-pips-text (kpi columns &optional focus palette)
  "Return KPI in text, in lines of COLUMNS: the twin of `tesela-kpi-pips'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (tesela-kpi-tile-text (append '(:format pips) kpi) columns focus palette))

(defun tesela-kpi-trend-text (kpi columns &optional focus palette)
  "Return KPI in text, in lines of COLUMNS: the twin of `tesela-kpi-trend'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let* ((palette (tesela-kpi-palette palette))
         (kpi (if (plist-member kpi :history) kpi (append kpi '(:history nil))))
         (times (delq nil (mapcar #'car (tesela-kpi-measures kpi)))))
    (concat (if (plist-get kpi :state) (concat (tesela-kpi--text-state kpi palette) " ") "")
            (tesela-kpi--text-head
             kpi (- columns 2)
             (concat (tesela-kpi--text-spark kpi palette)
                     (if (null (cdr times)) ""
                       (let ((first (car times)) (last (car (last times))))
                         (tesela--ink (format "  %s – %s" (tesela-kpi--day first last)
                                              (tesela-kpi--day last first))
                                      'faint palette))))
             focus palette)
            (tesela-kpi--text-details kpi columns palette))))

(defun tesela-kpi--text-rows (kpis columns share focus palette)
  "Return KPIS in text, in lines of COLUMNS, each with a bar as long as its SHARE.
SHARE is called with an indicator and a value, and returns from 0 to 1 or nil.
FOCUS is the id in focus and PALETTE has the colours."
  (let* ((names (apply #'max (mapcar (lambda (kpi) (string-width (tesela-kpi--name kpi))) kpis)))
         (figures (apply #'max (mapcar (lambda (kpi) (string-width (tesela-kpi-figure kpi))) kpis)))
         (room (- columns names figures 4))
         (beside (>= room 8))
         (cells (max 8 (min 24 (if beside room (- columns figures 6))))))
    (mapconcat
     (lambda (kpi)
       (let* ((level (funcall share kpi (tesela-kpi-value kpi)))
              (target (funcall share kpi (tesela-kpi--target kpi)))
              (full (if level (round (* cells level)) 0))
              (mark (and target (min (1- cells) (floor (* cells target)))))
              (bar (cl-loop for i below cells
                            concat (cond ((eql i mark) (tesela--ink "┃" 'text palette))
                                         ((< i full) (tesela--ink "█" 'accent palette))
                                         (t (tesela--ink (if level "░" " ") 'border palette)))))
              (name (tesela-kpi--name kpi)))
         (concat (tesela-kpi--button name kpi 'text focus palette)
                 (if beside (make-string (+ 2 (- names (string-width name))) ?\s) "\n  ")
                 bar (make-string (+ 2 (- figures (string-width (tesela-kpi-figure kpi)))) ?\s)
                 (tesela-kpi--text-figure kpi palette)
                 (if (plist-get kpi :state) (concat " " (tesela-kpi--text-state kpi palette)) "")
                 (tesela-kpi--text-details
                  kpi columns palette
                  (and beside (+ names cells figures (if (plist-get kpi :state) 6 4)))))))
     kpis "\n")))

(defun tesela-kpi-honey-text (kpis columns &optional focus palette)
  "Return KPIS in text, in lines of COLUMNS: the twin of `tesela-kpi-honey'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (tesela-kpi--text-rows kpis columns #'tesela-kpi--share focus (tesela-kpi-palette palette)))

(defun tesela-kpi-ranking-text (kpis columns &optional focus palette)
  "Return KPIS in text, in lines of COLUMNS: the twin of `tesela-kpi-ranking'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let ((top (float (tesela-kpi--top kpis))))
    (tesela-kpi--text-rows (tesela-kpi--ranked kpis) columns
                           (lambda (_ value) (and value (> top 0) (min 1.0 (max 0.0 (/ value top)))))
                           focus (tesela-kpi-palette palette))))

(defun tesela-kpi-strip-text (kpis columns &optional focus palette)
  "Return KPIS in text, in lines of COLUMNS: the twin of `tesela-kpi-strip'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let ((palette (tesela-kpi-palette palette)) (line "") lines)
    (dolist (kpi kpis)
      (let ((piece (string-join
                    (delq nil (list (and (plist-get kpi :state) (tesela-kpi--text-state kpi palette))
                                    (tesela-kpi--button (tesela-kpi--name kpi t) kpi 'mid focus palette)
                                    (tesela-kpi--text-figure kpi palette)
                                    (tesela-kpi--text-change kpi palette t)))
                    " ")))
        (cond ((string-empty-p line) (setq line piece))
              ((<= (+ (string-width line) 3 (string-width piece)) columns)
               (setq line (concat line "   " piece)))
              (t (push line lines) (setq line piece)))))
    (string-join (nreverse (cons line lines)) "\n")))

(defun tesela-kpi-board-text (board columns &optional focus palette)
  "Return BOARD in text, in lines of COLUMNS: the twin of `tesela-kpi-board'.
FOCUS is the id in focus and PALETTE maps the roles to colours."
  (let ((palette (tesela-kpi-palette palette)))
    (cl-flet ((write (format kpis)
                (pcase format
                  ('honey (tesela-kpi-honey-text kpis columns focus palette))
                  ('ranking (tesela-kpi-ranking-text kpis columns focus palette))
                  ('strip (tesela-kpi-strip-text kpis columns focus palette))
                  (_ (mapconcat (lambda (kpi)
                                  (funcall (pcase format
                                             ('pips #'tesela-kpi-pips-text)
                                             ('trend #'tesela-kpi-trend-text)
                                             (_ #'tesela-kpi-tile-text))
                                           kpi columns focus palette))
                                kpis "\n")))))
      (string-join
       (delq nil
             (append
              (list (when-let* ((title (plist-get board :title)))
                      (concat (tesela--ink title 'text palette t)
                              (if-let* ((subtitle (plist-get board :subtitle)))
                                  (concat "\n" (tesela--ink subtitle 'mid palette))
                                "")))
                    (when-let* ((kpis (plist-get board :indicators)))
                      (mapconcat (lambda (kpi) (write (plist-get kpi :format) (list kpi))) kpis "\n")))
              (mapcar (lambda (section)
                        (when-let* ((kpis (plist-get section :indicators)))
                          (concat (if-let* ((title (plist-get section :title)))
                                      (concat (tesela--ink title 'text palette t) "\n")
                                    "")
                                  (write (plist-get section :format) kpis))))
                      (plist-get board :sections))))
       "\n\n"))))

(provide 'tesela-kpi)
;;; tesela-kpi.el ends here
