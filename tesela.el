;;; tesela.el --- Pieces for panels, in SVG or in text -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pascual Muñoz Galián

;; Author: Pascual Muñoz Galián <info@pascualmg.dev>
;; Maintainer: Pascual Muñoz Galián <info@pascualmg.dev>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: faces, tools
;; URL: https://github.com/pascualmg/tesela
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A screen is a tree of data, like the HTML of a web component, and this
;; library paints it one of two ways: a crisp SVG when the display can show
;; one, or text with buttons when it cannot (in a terminal, for one).  Both carry
;; the same information and the same actions.
;;
;; A piece asks only for ROLES (`background' `border' `text' `faint' `ok'
;; `warning' `error' `accent' `focus'), so each program brings its own palette
;; and the pieces need not know it.
;;
;; `tesela-grid' puts several of these trees in a buffer and `tesela-grid-update'
;; changes one of them in its place.  Two optional files draw other things:
;; tesela-honeycomb.el, status boards and service maps, and tesela-kpi.el,
;; indicators.

;;; Code:

(require 'cl-lib)
(require 'svg)

(defconst tesela-version "0.1.0"
  "The version of tesela.")

;;;; The tree

;; A screen is a tree.  A node is (TYPE PROPS . CHILDREN): a symbol naming the
;; piece, a plist of data, and its children (other nodes).  For example:
;;   (card (:title "web" :state ok)
;;     (row (:label "requests" :value "1.2k/s"))
;;     (bar (:label "cpu" :pct 38)))

(defsubst tesela-type (node) "The piece name of NODE." (car node))
(defsubst tesela-props (node) "The data plist of NODE." (cadr node))
(defsubst tesela-children (node) "The children of NODE." (cddr node))

;;;; The palette, by roles

;; Pieces ask for a ROLE, never a colour; each program brings its own palette.

(defgroup tesela nil
  "Pieces for panels, in SVG or in text."
  :group 'faces)

(defconst tesela-roles
  '(background panel border text faint ok warning error accent focus)
  "The roles a piece may ask for.  A palette gives a colour to each.")

(defcustom tesela-palette
  '((background . "#0b0f14") (panel . "#111827") (border . "#334155") (text . "#e2e8f0")
    (faint . "#64748b") (ok . "#a3e635") (warning . "#fbbf24") (error . "#f87171")
    (accent . "#38bdf8") (focus . "#38bdf8"))
  "The colour of each role.  Override it, or build one from the theme faces."
  :type '(alist :key-type symbol :value-type color)
  :group 'tesela)

(defun tesela-color (role &optional palette)
  "Return the colour of ROLE in PALETTE (or `tesela-palette'); text if unknown."
  (let ((p (or palette tesela-palette)))
    (or (cdr (assq role p)) (cdr (assq 'text p)) "#ffffff")))

;;;; The unknown

;; What is nil is unknown: it shows as «?» in the `faint' role, never in a
;; colour that would claim it is fine.  Both outputs go through here.

(defconst tesela-unknown "?"
  "What a piece shows for a value it does not know.")

(defun tesela-known-p (value)
  "Return non-nil when VALUE is known (not nil)."
  (not (null value)))

(defun tesela-show (value)
  "Return the text of VALUE, or `tesela-unknown' when it is unknown."
  (if (null value) tesela-unknown (format "%s" value)))

(defun tesela-role (value role)
  "Return ROLE when VALUE is known, or `faint' when it is unknown."
  (if (null value) 'faint role))

;;;; Validation

(defun tesela-validate (node)
  "Check NODE and its children; signal if any has `:action' without `:key'.
Return t when every piece is right."
  (let ((props (tesela-props node)))
    (when (and (plist-get props :action) (not (plist-get props :key)))
      (error "The piece %s has an action but no key" (tesela-type node))))
  (dolist (child (tesela-children node))
    (when (consp child) (tesela-validate child)))
  t)

;;;; Shared helpers for both outputs

(defun tesela--ink (text role &optional palette bold)
  "Return TEXT in the colour of ROLE from PALETTE, bold when BOLD."
  (propertize text 'face (list :foreground (tesela-color role palette)
                               :weight (if bold 'bold 'normal))))

(defun tesela--fill (text width)
  "Return TEXT padded with spaces up to display width WIDTH, never cut."
  (concat text (make-string (max 0 (- width (string-width text))) ?\s)))

(defconst tesela--blocks "▁▂▃▄▅▆▇█"
  "The eight heights a sparkline value may take, from low to high.")

(defun tesela--bar-role (pct mode)
  "Return the role for a bar at PCT percent in MODE (`usage' or `progress').
A usage bar greens up empty and reds up full; a `progress' bar, the other way."
  (if (eq mode 'progress)
      (if (< pct 35) 'warning 'ok)
    (cond ((< pct 60) 'ok) ((< pct 85) 'warning) (t 'error))))

;;;; The pieces, in text

;; The seven pieces, each asking for roles, not colours.  Every value goes through
;; `tesela-show'/`tesela-role', so the unknown shows as "?" in `faint'.
;; `tesela-svg' (the other output) is next.

(defun tesela-text (node &optional width palette)
  "Return the text of NODE, WIDTH columns wide, with PALETTE."
  (pcase (tesela-type node)
    ('row (tesela--text-row node palette))
    ('chip (tesela--text-chip node palette))
    ('bar (tesela--text-bar node width palette))
    ('spark (tesela--text-spark node palette))
    ('button (tesela--text-button node palette))
    ('group (mapconcat (lambda (child) (tesela-text child width palette))
                       (tesela-children node) " "))
    ('card (tesela--text-card node width palette))
    (other (error "Cannot draw %s in text" other))))

(defun tesela--text-row (node palette)
  "Return the `row' NODE: a label and a value, with PALETTE."
  (let* ((props (tesela-props node))
         (label (plist-get props :label))
         (value (plist-get props :value))
         (role (or (plist-get props :role) 'text)))
    (concat (if label (concat (tesela--ink (format "%s" label) 'faint palette) "  ") "")
            (tesela--ink (tesela-show value) (tesela-role value role) palette))))

(defun tesela--text-chip (node palette)
  "Return the `chip' NODE: a small badge in its `:state' role, with PALETTE."
  (let* ((props (tesela-props node))
         (text (plist-get props :text))
         (state (plist-get props :state)))
    (if (null text)
        (tesela--ink " ? " 'faint palette)
      (tesela--ink (concat " " (format "%s" text) " ") (or state 'text) palette t))))

(defun tesela--text-bar (node width palette)
  "Return the `bar' NODE: a bar WIDTH wide filled to `:pct', with PALETTE."
  (let* ((props (tesela-props node))
         (label (plist-get props :label))
         (pct (plist-get props :pct))
         (mode (or (plist-get props :mode) 'usage))
         (head (if label
                   (concat (tesela--ink (format "%s" label) 'faint palette) " ")
                 "")))
    (if (null pct)
        (concat head (tesela--ink "?" 'faint palette))
      (let* ((pct (min 100 (max 0 (round pct))))
             (long (max 4 (- (or width 24) (string-width head) 5)))
             (full (round (* long (/ pct 100.0))))
             (role (tesela--bar-role pct mode)))
        (concat head
                (tesela--ink (make-string full ?█) role palette)
                (tesela--ink (make-string (- long full) ?░) 'border palette)
                (tesela--ink (format " %3d%%" pct) role palette))))))

(defun tesela--text-spark (node palette)
  "Return the `spark' NODE: a sparkline of `:values' (0 to 7), with PALETTE."
  (let* ((props (tesela-props node))
         (values (plist-get props :values))
         (role (or (plist-get props :role) 'accent)))
    (if (null values)
        (tesela--ink "?" 'faint palette)
      (tesela--ink
       (mapconcat (lambda (v) (string (aref tesela--blocks
                                            (min 7 (max 0 (round (or v 0)))))))
                  values "")
       role palette))))

(defvar tesela--off nil
  "Non-nil while what is inside a card that is `:off' is written.")

(defun tesela--text-button (node palette)
  "Return the `button' NODE: «[key text]» in the `accent' role, with PALETTE.
With an `:action' it is a button of Emacs, for the pointer and for RET, unless
the card it is in is `:off'."
  (let* ((props (tesela-props node))
         (key (plist-get props :key))
         (action (plist-get props :action))
         (role (if tesela--off 'faint (or (plist-get props :role) 'accent)))
         (text (tesela--ink (format "[%s%s]" (if key (format "%s " key) "")
                                    (or (plist-get props :text) ""))
                            role palette t)))
    (if (and action (not tesela--off))
        (make-text-button text nil 'face (get-text-property 0 'face text) 'follow-link t
                          'action (lambda (_) (when (functionp action) (funcall action))))
      text)))

(defun tesela--text-card (node width palette)
  "Return the `card' NODE as a box WIDTH wide holding its children, PALETTE.
The title takes the `:state' role and the border the `focus' role when
`:focus', else `border'; a title or row too wide is cut with «…»."
  (let* ((props (tesela-props node))
         (tesela--off (plist-get props :off))
         (width (or width 34))
         (title (format "%s" (or (plist-get props :title) "")))
         (state (or (plist-get props :state) 'text))
         (edge (if (plist-get props :focus) 'focus 'border))
         (border (lambda (s) (tesela--ink s edge palette)))
         (title (truncate-string-to-width title (max 1 (- width 6)) nil nil "…"))
         (head (concat (funcall border "╭─ ") (tesela--ink title state palette t) " "))
         (body '()))
    (dolist (child (tesela-children node))
      (dolist (line (split-string (tesela-text child (- width 3) palette) "\n"))
        (push (concat (funcall border "│ ")
                      (tesela--fill
                       (truncate-string-to-width line (max 1 (- width 3)) nil nil "…")
                       (- width 3))
                      (funcall border "│"))
              body)))
    (string-join
     (append
      (list (concat head
                    (funcall border (concat (make-string
                                             (max 0 (- width 1 (string-width head))) ?─)
                                            "╮"))))
      (nreverse body)
      (list (funcall border (concat "╰" (make-string (- width 2) ?─) "╯"))))
     "\n")))

;;;; The pieces, in SVG

;; The same pieces drawn with svg.el, following the role palette.  Each one
;; draws into a shared SVG at a point; a `card' stacks its children and a
;; `group' lays small pieces (chips, buttons) left to right on one row.  Every
;; piece takes the same fixed row height, so measuring is `tesela--svg-height'.

(defcustom tesela-font "Hack, DejaVu Sans Mono, monospace"
  "The fonts the cards are drawn with, as a CSS list: monospace ones.
The pieces reckon that each character is 7.8 wide."
  :type 'string :group 'tesela)

(defconst tesela--heights
  '((row . 20) (bar . 24) (spark . 26) (chip . 24) (button . 30) (group . 30))
  "The row height each piece takes when stacked in a card.")

(defun tesela--svg-height (node)
  "Return the row height NODE takes when stacked."
  (or (cdr (assq (tesela-type node) tesela--heights)) 20))

(defun tesela--svg-text (svg x y txt role palette &rest more)
  "Draw TXT at X,Y on SVG in ROLE's colour from PALETTE; MORE overrides.
Never passes an attribute twice, which `svg-text' refuses."
  (unless (plist-member more :font-size) (setq more (plist-put more :font-size 13)))
  (apply #'svg-text svg (format "%s" txt) :x x :y y
         :fill (tesela-color role palette) :font-family tesela-font more))

(defun tesela--svg-row (svg x y node palette)
  "Draw the `row' NODE at X,Y on SVG with PALETTE."
  (let* ((props (tesela-props node))
         (label (plist-get props :label))
         (value (plist-get props :value))
         (role (or (plist-get props :role) 'text)))
    (when label (tesela--svg-text svg x (+ y 4) label 'faint palette))
    (tesela--svg-text svg (if label (+ x 92) x) (+ y 4)
                      (tesela-show value) (tesela-role value role) palette)))

(defun tesela--svg-chip (svg x y node palette)
  "Draw the `chip' NODE at X,Y on SVG with PALETTE; return its width.
A nil `:text' is unknown: a grey «?», never in the state colour."
  (let* ((props (tesela-props node))
         (text (plist-get props :text))
         (role (if (null text) 'faint (or (plist-get props :state) 'text)))
         (txt (tesela-show text))
         (wide (+ 14 (* 7.8 (length txt)))))
    (svg-rectangle svg x (- y 13) wide 19 :rx 9.5
                   :fill (tesela-color role palette) :fill-opacity 0.14
                   :stroke (tesela-color role palette) :stroke-opacity 0.6)
    (tesela--svg-text svg (+ x 7) (+ y 1) txt role palette :font-size 12)
    wide))

(defun tesela--svg-bar (svg x y width node palette)
  "Draw the `bar' NODE at X,Y, WIDTH wide, on SVG with PALETTE.
A nil `:pct' is unknown: an empty track and «?» in `faint', never green."
  (let* ((props (tesela-props node))
         (label (plist-get props :label))
         (pct (plist-get props :pct))
         (mode (or (plist-get props :mode) 'usage))
         (p (and pct (min 100 (max 0 (round pct)))))
         (role (and p (tesela--bar-role p mode)))
         (xb (+ x 74)) (track (max 8 (- width 74 46))))
    (when label (tesela--svg-text svg x (+ y 4) label 'faint palette))
    (svg-rectangle svg xb (- y 4) track 8 :rx 4 :fill (tesela-color 'border palette))
    (when p
      (svg-rectangle svg xb (- y 4) (max 8 (* track (/ p 100.0))) 8 :rx 4
                     :fill (tesela-color role palette)))
    (tesela--svg-text svg (+ xb track 8) (+ y 4)
                      (if p (format "%d%%" p) "?") (if p 'text 'faint) palette)))

(defun tesela--svg-spark (svg x y node palette)
  "Draw the `spark' NODE at X,Y on SVG with PALETTE.
A nil `:values' is unknown: a grey «?»."
  (let* ((props (tesela-props node))
         (values (plist-get props :values))
         (limit (float (or (plist-get props :limit) 7))))
    (when (plist-get props :label)
      (tesela--svg-text svg x (+ y 4) (plist-get props :label) 'faint palette))
    (if (null values)
        (tesela--svg-text svg (+ x 74) (+ y 4) "?" 'faint palette)
      (cl-loop for v in values for i from 0
               for frac = (min 1.0 (/ (float (or v 0)) limit))
               for h = (+ 3 (* 15 frac))
               do (svg-rectangle svg (+ x 74 (* i 12)) (- y 10) 8 18 :rx 1.5
                                 :fill (tesela-color 'border palette))
               do (svg-rectangle svg (+ x 74 (* i 12)) (- (+ y 8) h) 8 h :rx 1.5
                                 :fill (tesela-color (if (> frac 0.8) 'warning 'accent)
                                                     palette))))))

(defun tesela--svg-button (svg x y node palette off)
  "Draw the `button' NODE at X,Y on SVG with PALETTE, greyed when OFF.
Return (WIDTH . ZONE), where ZONE is nil when it is off or has no action."
  (let* ((props (tesela-props node))
         (text (format "%s" (or (plist-get props :text) "")))
         (key (plist-get props :key))
         (action (plist-get props :action))
         (role (or (plist-get props :role) 'accent))
         (wide (+ 46 (* 7.8 (length text)))))
    (svg-rectangle svg x (- y 15) wide 24 :rx 6
                   :fill (tesela-color (if off 'border role) palette)
                   :fill-opacity (if off 1.0 0.18)
                   :stroke (tesela-color (if off 'border role) palette))
    (tesela--svg-text svg (+ x 8) (+ y 2) (format "[%s]" (or key "·"))
                      (if off 'faint role) palette :font-weight "bold")
    (tesela--svg-text svg (+ x 38) (+ y 2) text (if off 'faint 'text) palette)
    (cons wide (and action (not off)
                    (list (cons 'rect (cons (cons (round x) (round (- y 15)))
                                            (cons (round (+ x wide)) (round (+ y 9)))))
                          action (list 'pointer 'hand 'help-echo text))))))

(defun tesela--chip-width (node)
  "Return the pixel width of the `chip' NODE."
  (+ 14 (* 7.8 (length (tesela-show (plist-get (tesela-props node) :text))))))

(defun tesela--button-width (node)
  "Return the pixel width of the `button' NODE."
  (+ 46 (* 7.8 (length (format "%s" (or (plist-get (tesela-props node) :text) ""))))))

(defun tesela--piece-width (node)
  "Return the inline pixel width of a chip or button NODE, or 0."
  (pcase (tesela-type node)
    ('chip (tesela--chip-width node))
    ('button (tesela--button-width node))
    (_ 0)))

(defun tesela--group-rows (children width)
  "Split CHILDREN into rows that each fit in WIDTH; return a list of rows.
Each row is a list of (CHILD . X), the child and its x offset from the left,
so a group of chips or buttons wraps instead of running past the edge."
  (let ((cx 4) (sep 8) (row '()) (rows '()))
    (dolist (child children)
      (let ((w (tesela--piece-width child)))
        (when (and row (> (+ cx w) width))
          (push (nreverse row) rows) (setq row nil cx 4))
        (push (cons child cx) row)
        (setq cx (+ cx w sep))))
    (when row (push (nreverse row) rows))
    (nreverse rows)))

(defun tesela--group-row-height (children)
  "Return the height of one row of CHILDREN: taller when it holds a button."
  (if (seq-some (lambda (h) (eq (tesela-type h) 'button)) children) 30 26))

(defun tesela--svg-height-of (node width)
  "Return the row height NODE takes when stacked in WIDTH pixels.
A `group' grows by how many rows its children wrap into."
  (if (eq (tesela-type node) 'group)
      (* (max 1 (length (tesela--group-rows (tesela-children node) width)))
         (tesela--group-row-height (tesela-children node)))
    (tesela--svg-height node)))

(defun tesela--svg-group (svg x y width node palette off)
  "Draw the `group' NODE onto SVG at X,Y, wrapping its children to fit WIDTH.
PALETTE maps the roles to colours and OFF dims the group when non-nil.
Return (:height H :zones Z); only chips and buttons go in a group."
  (let* ((children (tesela-children node))
         (rows (tesela--group-rows children width))
         (fh (tesela--group-row-height children))
         (zones '()) (fy y))
    (dolist (row rows)
      (dolist (pair row)
        (let ((child (car pair)) (hx (+ x (cdr pair))))
          (pcase (tesela-type child)
            ('chip (tesela--svg-chip svg hx (+ fy 17) child palette))
            ('button (let ((r (tesela--svg-button svg hx (+ fy 20) child palette off)))
                       (when (cdr r) (push (cdr r) zones)))))))
      (setq fy (+ fy fh)))
    (list :height (* (max 1 (length rows)) fh) :zones (nreverse zones))))

(defun tesela--svg-piece (svg x y width node palette off)
  "Draw NODE at X,Y within WIDTH on SVG with PALETTE; OFF greys its buttons.
Return (:height H :zones Z)."
  (pcase (tesela-type node)
    ('row (tesela--svg-row svg x (+ y 14) node palette) (list :height 20 :zones nil))
    ('bar (tesela--svg-bar svg x (+ y 14) width node palette) (list :height 24 :zones nil))
    ('spark (tesela--svg-spark svg x (+ y 14) node palette) (list :height 26 :zones nil))
    ('chip (tesela--svg-chip svg (+ x 4) (+ y 16) node palette) (list :height 24 :zones nil))
    ('button (let ((r (tesela--svg-button svg (+ x 4) (+ y 20) node palette off)))
               (list :height 30 :zones (and (cdr r) (list (cdr r))))))
    ('group (tesela--svg-group svg x y width node palette off))
    ('card (tesela--svg-card-at svg x y width node palette))
    (other (error "Cannot draw %s in SVG" other))))

(defun tesela-height (node &optional width)
  "Return the natural pixel height of NODE drawn WIDTH wide."
  (let ((width (or width 340)))
    (if (eq (tesela-type node) 'card)
        (+ 44 (apply #'+ (mapcar (lambda (h) (tesela--svg-height-of h (- width 32)))
                                 (tesela-children node)))
           12)
      (+ 8 (tesela--svg-height-of node (- width 32))))))

(defun tesela--svg-card-at (svg x0 y0 width node palette &optional min-height)
  "Draw the `card' NODE as a box at X0,Y0, WIDTH wide, on SVG with PALETTE.
The border takes `focus' when `:focus', else `border'; the status dot and, in
the `filled' style, the header band, take `:state'.  Buttons grey out when
`:off'.  The box is at least MIN-HEIGHT tall, so a row of cards can line up.
Return (:height H :zones Z)."
  (let* ((props (tesela-props node))
         (style (or (plist-get props :style) 'line))
         (focus (plist-get props :focus))
         (state (or (plist-get props :state) 'border))
         (title (plist-get props :title))
         (off (plist-get props :off))
         (x (+ x0 16)) (wide (- width 32))
         (children (tesela-children node))
         (height (max (or min-height 0)
                      (tesela-height node width)))
         (zones '()))
    (svg-rectangle svg x0 y0 width height :rx 10 :fill (tesela-color 'panel palette)
                   :stroke (tesela-color (if focus 'focus 'border) palette)
                   :stroke-width (if focus 2.5 1))
    (when (eq style 'filled)
      (svg-rectangle svg (+ x0 1) (+ y0 1) (- width 2) 42 :rx 9
                     :fill (tesela-color state palette) :fill-opacity 0.13))
    (svg-circle svg (+ x 5) (+ y0 24) 5 :fill (tesela-color state palette))
    (when title
      (tesela--svg-text svg (+ x 18) (+ y0 29) title 'text palette
                        :font-size 16 :font-weight "bold"))
    (let ((cy (+ y0 44)))
      (dolist (child children)
        (let ((r (tesela--svg-piece svg x cy wide child palette off)))
          (setq zones (append zones (plist-get r :zones))
                cy (+ cy (plist-get r :height))))))
    (list :height height :zones zones)))

(defun tesela--scale-zones (zones k)
  "Return ZONES with each rect area's coordinates multiplied by K."
  (mapcar (lambda (zone)
            (let ((area (nth 0 zone)))
              (if (eq (car area) 'rect)
                  (cons (cons 'rect
                              (cons (cons (round (* k (car (cadr area))))
                                          (round (* k (cdr (cadr area)))))
                                    (cons (round (* k (car (cddr area))))
                                          (round (* k (cdr (cddr area)))))))
                        (cdr zone))
                zone)))
          zones))

(defun tesela-svg (node &optional width palette scale min-height)
  "Return (:svg DOM :zones ZONES :height H) for NODE, WIDTH pixels wide, PALETTE.
SCALE grows the whole drawing (a viewBox, so the font grows too), MIN-HEIGHT
is a floor for a card's height.  ZONES is a list of clickable areas, scaled
to match, ready for the image `:map'."
  (let* ((width (or width 340))
         (k (or scale 1.0))
         (height (max (or min-height 0) (tesela-height node width)))
         (svg (if (= k 1.0)
                  (svg-create width height)
                (svg-create (round (* width k)) (round (* height k))
                            :viewBox (format "0 0 %d %d" width height))))
         (r (if (eq (tesela-type node) 'card)
                (tesela--svg-card-at svg 0 0 width node palette height)
              (tesela--svg-piece svg 0 0 width node palette
                                 (plist-get (tesela-props node) :off))))
         (zones (if (= k 1.0) (plist-get r :zones)
                  (tesela--scale-zones (plist-get r :zones) k))))
    (list :svg svg :zones zones :height (round (* (plist-get r :height) k)))))

;;;; Painting: choose SVG or text

(defun tesela-graphic-p ()
  "Return non-nil when this display can show an SVG."
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun tesela-paint (node &optional width palette)
  "Paint NODE WIDTH wide with PALETTE: an SVG if the display can, else text.
Both show the same information."
  (tesela-validate node)
  (if (tesela-graphic-p)
      (tesela-svg node width palette)
    (tesela-text node width palette)))

;;;; The image, by hand, and its cache

;; An SVG becomes an image built by hand: never `create-image' with `:map',
;; which draws it once more to measure it and never frees that copy (a leak of
;; megabytes a paint).  The same object comes back while the card does not
;; change, so Emacs does not pile up a copy of each repaint.

(defcustom tesela-cache-limit 64
  "How many drawn cards to keep before forgetting them all."
  :type 'integer :group 'tesela)

(defcustom tesela-memory-limit (* 400 1024 1024)
  "Bytes the image cache may take before it is cleared whole."
  :type 'integer :group 'tesela)

(defvar tesela--cache (make-hash-table :test 'equal)
  "Drawn cards, each (IMAGE . ZONES), keyed by (NODE WIDTH PALETTE).")

(defun tesela-clear-cache ()
  "Forget every drawn card."
  (clrhash tesela--cache))

(defun tesela--map (zones)
  "Return the `:map' of an image whose places to press are ZONES.
What names each one there is a string: Emacs takes a symbol for the prefix of a
key, and the click would never get to who has <mouse-1>."
  (mapcar (lambda (zone) (cons (car zone) (cons "button" (cddr zone)))) zones))

(defun tesela--draw (node width palette &optional scale min-height)
  "Return (IMAGE . ZONES) for NODE, WIDTH wide, SCALE big, with PALETTE.
MIN-HEIGHT floors the card height.  The image is built by hand with `:scale'
1 and `:ascent' 100, so cards in a row line up by their top."
  (let ((key (list node width palette scale min-height)))
    (or (gethash key tesela--cache)
        (let* ((r (tesela-svg node width palette scale min-height))
               (data (with-temp-buffer
                       (svg-print (plist-get r :svg)) (buffer-string)))
               (image (list 'image :type 'svg :data data :scale 1 :ascent 100
                            :map (tesela--map (plist-get r :zones))))
               (pair (cons image (plist-get r :zones))))
          (when (> (hash-table-count tesela--cache) tesela-cache-limit)
            (clrhash tesela--cache))
          (puthash key pair tesela--cache)
          pair))))

(defun tesela-image (node &optional width palette scale min-height)
  "Return the image of NODE, WIDTH wide, SCALE big, MIN-HEIGHT tall, PALETTE."
  (car (tesela--draw node width palette scale min-height)))

(defun tesela-trim-cache ()
  "If the drawn cards take too much memory, forget them; the shown ones redraw.
An Emacs built with no window system has no images to forget."
  (when (and (fboundp 'image-cache-size) (fboundp 'clear-image-cache)
             (> (image-cache-size) tesela-memory-limit))
    (clrhash tesela--cache)
    (clear-image-cache t)))

;;;; The grid of cards in a buffer

;; Graphic frames get one image per card, updated in place without flicker.  A
;; terminal gets the same cards in text, side by side; there a single change
;; repaints the grid, which a terminal takes without trouble.

(defvar-local tesela-grid--cards nil
  "The cards in this grid buffer: plists (:id :node [:start :zones :min-height]).")
(defvar-local tesela-grid--nodes nil
  "The (ID . NODE) list this grid was drawn from, for the text repaint.")
(defvar-local tesela-grid--width 340
  "The width in pixels of each card in this grid buffer.")
(defvar-local tesela-grid--palette nil
  "The palette this grid buffer draws with.")
(defvar-local tesela-grid--scale 1.0
  "How much the cards grow, to follow the frame font.")
(defvar-local tesela-grid--columns nil
  "Cards per row, or nil to fit the width.")
(defvar-local tesela-grid--per-row 1
  "Cards actually placed per row, for a later change to find its row.")
(defvar-local tesela-grid--mode 'graphic
  "How this grid is drawn: `graphic' (images) or `text' (a terminal).")
(defconst tesela-grid--sep 16
  "Pixels between cards, across.")

(defun tesela-grid (nodes &optional width palette scale columns)
  "Draw NODES, a list of (ID . NODE), as cards in the current buffer.
WIDTH is the width to wrap to and PALETTE maps the roles to colours.  SCALE
grows every card, COLUMNS fixes how many per row (else the width decides, up to
four).  In a terminal the cards are drawn in text instead.  ID names each card,
to change it later with `tesela-grid-update'."
  (setq tesela-grid--width (or width tesela-grid--width)
        tesela-grid--palette palette
        tesela-grid--scale (or scale 1.0)
        tesela-grid--columns columns
        tesela-grid--nodes nodes
        tesela-grid--mode (if (tesela-graphic-p) 'graphic 'text)
        tesela-grid--cards nil)
  (if (eq tesela-grid--mode 'graphic)
      (tesela--grid-graphic nodes)
    (tesela--grid-text nodes)))

(defun tesela--grid-graphic (nodes)
  "Draw NODES as images, a row at a time, each row of a common height."
  (let* ((inhibit-read-only t)
         (k tesela-grid--scale)
         (wide tesela-grid--width)
         (window (get-buffer-window (current-buffer) t))
         (pxw (if window (window-body-width window t) 1600))
         (per-row (or tesela-grid--columns
                      (max 1 (min 4 (/ pxw (+ (round (* wide k)) tesela-grid--sep))))))
         (sep (propertize " " 'display `(space :width (,tesela-grid--sep))))
         (gap (propertize "\n" 'line-height 12))
         (rows (seq-partition nodes per-row))
         (last-row (length rows)) (fi 0) (cards '()))
    (setq tesela-grid--per-row per-row)
    (erase-buffer)
    (dolist (row rows)
      (let ((min-height (apply #'max (mapcar (lambda (p) (tesela-height (cdr p) wide)) row))))
        (seq-do-indexed
         (lambda (pair j)
           (when (> j 0) (insert sep))
           (let* ((id (car pair)) (node (cdr pair))
                  (drawing (tesela--draw node wide tesela-grid--palette k min-height))
                  (start (point-marker)))
             (insert (propertize " " 'display (car drawing) 'tesela-id id 'pointer 'arrow))
             (push (list :id id :node node :start start :zones (cdr drawing)
                         :min-height min-height)
                   cards)))
         row)
        (insert "\n")
        (setq fi (1+ fi))
        (when (< fi last-row) (insert gap))))
    (setq tesela-grid--cards (nreverse cards))
    (goto-char (point-min))))

(defun tesela--join (blocks sep)
  "Join the multi-line text BLOCKS side by side with SEP, padded to the tallest."
  (let* ((cols (mapcar (lambda (b) (split-string b "\n")) blocks))
         (widths (mapcar (lambda (c) (apply #'max 0 (mapcar #'string-width c))) cols))
         (height (apply #'max 1 (mapcar #'length cols))))
    (mapconcat
     (lambda (i)
       (string-join
        (seq-map-indexed
         (lambda (col j)
           (let ((line (or (nth i col) "")))
             (concat line (make-string (max 0 (- (nth j widths) (string-width line))) ?\s))))
         cols)
        sep))
     (number-sequence 0 (1- height)) "\n")))

(defun tesela--grid-text (nodes)
  "Draw NODES as text cards in columns, for a terminal."
  (let* ((inhibit-read-only t)
         (cols (max 24 (min 46 (round (/ tesela-grid--width 8.0)))))
         (per-row (or tesela-grid--columns
                      (max 1 (/ (window-width) (+ cols 3)))))
         (rows (seq-partition nodes per-row)) (cards '()))
    (erase-buffer)
    (dolist (row rows)
      (let ((blocks (mapcar (lambda (p) (tesela-text (cdr p) cols tesela-grid--palette))
                            row)))
        (dolist (pair row) (push (list :id (car pair) :node (cdr pair)) cards))
        (insert (tesela--join blocks "   ") "\n\n")))
    (setq tesela-grid--cards (nreverse cards))
    (goto-char (point-min))))

(defun tesela-grid--card (id)
  "Return the card named ID in this grid buffer, or nil."
  (seq-find (lambda (c) (equal (plist-get c :id) id)) tesela-grid--cards))

(defun tesela-grid--redraw (card min-height)
  "Redraw CARD in place at MIN-HEIGHT, keeping its row lined up."
  (let* ((drawing (tesela--draw (plist-get card :node) tesela-grid--width
                                tesela-grid--palette tesela-grid--scale min-height))
         (start (plist-get card :start)))
    (plist-put card :min-height min-height)
    (plist-put card :zones (cdr drawing))
    (when (marker-position start)
      (put-text-property start (1+ start) 'display (car drawing)))))

(defun tesela-grid-update (id node)
  "Change the card named ID to NODE.  Return non-nil when it changed.
On a graphic frame only its row is redrawn, in place, without flicker: the
row's cards share a height, recomputed now, so a card that grows as its
data arrives does not break the line-up.  In a terminal the grid repaints."
  (let* ((ids (mapcar (lambda (c) (plist-get c :id)) tesela-grid--cards))
         (idx (seq-position ids id #'equal))
         (card (and idx (nth idx tesela-grid--cards))))
    (when (and card (not (equal (plist-get card :node) node)))
      (if (eq tesela-grid--mode 'text)
          (progn
            (setq tesela-grid--nodes
                  (mapcar (lambda (p) (if (equal (car p) id) (cons id node) p))
                          tesela-grid--nodes))
            (tesela--grid-text tesela-grid--nodes)
            t)
        (let* ((inhibit-read-only t)
               (per-row (max 1 tesela-grid--per-row))
               (base (* (/ idx per-row) per-row))
               (row (seq-subseq tesela-grid--cards base
                                (min (length tesela-grid--cards) (+ base per-row)))))
          (plist-put card :node node)
          (let ((min-height (apply #'max (mapcar (lambda (c)
                                                   (tesela-height (plist-get c :node)
                                                                  tesela-grid--width))
                                                 row))))
            (dolist (c row)
              (when (or (eq c card) (not (eql (plist-get c :min-height) min-height)))
                (tesela-grid--redraw c min-height))))
          (tesela-trim-cache)
          t)))))

(defun tesela-grid-click (event)
  "Run the action of the hot zone clicked in EVENT, if there is one."
  (interactive "e")
  (let* ((start (event-start event))
         (pos (posn-point start))
         (id (and pos (get-text-property pos 'tesela-id)))
         (card (and id (tesela-grid--card id)))
         (xy (posn-object-x-y start)))
    (when (and card xy)
      (let ((x (car xy)) (y (cdr xy)))
        (catch 'done
          (dolist (zone (plist-get card :zones))
            (let ((area (nth 0 zone)) (action (nth 1 zone)))
              (when (and (eq (car area) 'rect) (functionp action)
                         (<= (car (cadr area)) x (car (cddr area)))
                         (<= (cdr (cadr area)) y (cdr (cddr area))))
                (funcall action)
                (throw 'done t)))))))))

(provide 'tesela)
;;; tesela.el ends here
