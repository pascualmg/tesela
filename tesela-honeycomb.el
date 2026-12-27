;;; tesela-honeycomb.el --- Honeycomb panel pieces, one SVG source -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pascual Muñoz Galián

;; Author: Pascual Muñoz Galián <info@pascualmg.dev>
;; Maintainer: Pascual Muñoz Galián <info@pascualmg.dev>
;; URL: https://github.com/pascualmg/tesela
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of tesela.  See tesela.el for the full license notice; it
;; is free software under the GNU General Public License, version 3 or later.

;;; Commentary:

;; Pieces for a status board or a service map: hexagon cells, boxes, arrows, icons,
;; a header and a footer with the legend of the keys.  Each one is drawn as a plain
;; SVG string by a pure function: the same bytes come out in batch, in a window and
;; on a web page, and none of them looks at the window, the frame or the buffer.
;; They ask for ROLES, not for colours, and the palette is given from outside; what
;; they are given is always escaped, so data cannot inject markup.
;;
;; A region returns (:content STR :box (OX OY W H) :zones ZONES), where each
;; zone is (:id ID :action A :poly (X0 Y0 X1 Y1 ...)).  The SVG carries the same
;; click areas as `<g data-id=.. data-action=..>', so Emacs `:map' and the web
;; come from one place.  `tesela-honeycomb-image' wraps a region as an Emacs image
;; scaled to taste; `tesela-honeycomb-svg' wraps it as a standalone SVG document.

;;; Code:

(require 'xml)
(require 'cl-lib)
(require 'subr-x)

(defgroup tesela-honeycomb nil
  "A honeycomb board drawn as one SVG source."
  :group 'tesela :prefix "tesela-honeycomb-")

(defcustom tesela-honeycomb-sans "Adwaita Sans, Inter, DejaVu Sans, sans-serif"
  "The fonts of prose, as a CSS list: the first one there is.
The pieces reckon how wide a text is by the widest of the default ones."
  :type 'string)

(defcustom tesela-honeycomb-mono "Iosevka Nerd Font, Hack, monospace"
  "The fonts of keys and data, as a CSS list."
  :type 'string)

(defcustom tesela-honeycomb-palette
  '((background . "#1e2128") (cell . "#272b34") (cell2 . "#22252d") (line . "#3a404c")
    (text . "#e6e8ee") (mid . "#a3aab8") (faint . "#7d8596") (focus . "#b79cf7")
    (warning . "#f2b45c") (ok . "#8fc98b") (error . "#ef7a78") (ink . "#1b1626")
    (neutral . "#a3aab8") (log . "#171a20"))
  "Default role-to-colour map; the caller may pass its own."
  :type '(alist :key-type symbol :value-type string))

;;;; Colours and escaping

(defconst tesela-honeycomb-missing-colour "#ff00ff"
  "Colour drawn for a role that no palette knows.
Loud on purpose: a mistyped role shows at a glance, where black hid on a dark
board.")

(defun tesela-honeycomb-color (role &optional palette)
  "Return the colour for ROLE in PALETTE (else the default), or ROLE if literal.
The role `none' is no paint at all; a role nobody knows gets
`tesela-honeycomb-missing-colour'."
  (cond ((eq role 'none) "none")
        ((cdr (assq role palette)))
        ((cdr (assq role tesela-honeycomb-palette)))
        ((stringp role) role)
        (t tesela-honeycomb-missing-colour)))

(defun tesela-honeycomb-escape (s)
  "Return S escaped so it is safe as SVG/HTML text content.
It never signals: what is drawn comes from outside (a name, a status, a line
of a log), and a character XML has no place for, a control code or a raw byte,
comes out as the replacement character instead of stopping the drawing."
  (xml-escape-string
   (replace-regexp-in-string
    "[^\t\n\r\x20-\xD7FF\xE000-\xFFFD\x10000-\x10FFFF]" "\uFFFD"
    (format "%s" s) t t)
   t))

;;;; Low-level emitters, each a string

(defun tesela-honeycomb-text (x y s &optional size role weight font anchor op palette)
  "Return a <text> of S at X,Y, escaped, with the given look."
  (format (concat "<text x=\"%.1f\" y=\"%.1f\" font-family=\"%s\" font-size=\"%s\""
                  " font-weight=\"%s\" fill=\"%s\" text-anchor=\"%s\" opacity=\"%s\">%s</text>")
          x y (or font tesela-honeycomb-sans) (or size 15) (or weight 400)
          (tesela-honeycomb-color (or role 'text) palette) (or anchor "start") (or op 1)
          (tesela-honeycomb-escape s)))

(defun tesela-honeycomb-rect (x y w h &optional r fill stroke sw op palette)
  "Return a <rect> at X,Y of W×H, corner R, FILL, optional STROKE of width SW.
OP is the fill opacity; PALETTE maps the FILL and STROKE roles to colours."
  (concat (format "<rect x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\" rx=\"%s\" fill=\"%s\" fill-opacity=\"%s\""
                  x y w h (or r 8) (tesela-honeycomb-color (or fill 'cell) palette) (or op 1))
          (if stroke (format " stroke=\"%s\" stroke-width=\"%s\"" (tesela-honeycomb-color stroke palette) (or sw 1.2)) "")
          "/>"))

(defun tesela-honeycomb-line (x0 y0 x1 y1 &optional role sw palette)
  "Return a <path> line from X0,Y0 to X1,Y1 in ROLE, of width SW.
PALETTE maps ROLE to a colour."
  (format "<path d=\"M%s %s%s %s\" stroke=\"%s\" stroke-width=\"%s\"/>"
          x0 y0 (if (= x0 x1) "V" "H") (if (= x0 x1) y1 x1)
          (tesela-honeycomb-color (or role 'line) palette) (or sw 1)))

;;;; How wide a text is, with no font to ask

(defconst tesela-honeycomb--glyphs
  (let ((widths (make-vector 128 0.65)))
    (pcase-dolist (`(,width . ,characters)
                   '((0.30 . "ijlI'") (0.36 . " .,:;|") (0.42 . "!()[]ftr/\\") (0.48 . "-\"")
                     (0.56 . "*_`?sz") (0.60 . "vxykcJLF") (0.70 . "ABEKPSVXYZ")
                     (0.79 . "CDGHNOQRU&") (0.85 . "#+<=>~^w{}") (1.0 . "mMW%@")))
      (seq-doseq (character characters) (aset widths character width)))
    widths)
  "How wide each ASCII character is, for a letter one unit high.
They are those of the widest font of `tesela-honeycomb-sans', letter by letter:
what fits by them fits whichever of the fonts is there.")

(defun tesela-honeycomb--glyph (character)
  "Return how wide CHARACTER is, for a letter one unit high."
  (cond ((< character 128) (aref tesela-honeycomb--glyphs character))
        ((memq character '(?\u00a0 ?·)) 0.36)
        ((zerop (char-width character)) 0)
        ((> (char-width character) 1) 1.05)
        ((< character #x2000) (if (eq character (downcase character)) 0.66 0.82))
        (t 1.0)))

(defun tesela-honeycomb-text-width (text size &optional bold)
  "Return how wide TEXT is at SIZE, BOLD or not, in the font of prose.
It is an estimate, and by excess: the text may be narrower, never wider."
  (* size (if bold 1.13 1.0)
     (cl-loop for character across text sum (tesela-honeycomb--glyph character))))

;;;; The hexagon

(defun tesela-honeycomb--pts (cx cy r)
  "Return the six points of a pointy-top hexagon at CX,CY of radius R."
  (cl-loop for i from 0 below 6
           collect (cons (+ cx (* r (sin (degrees-to-radians (* 60 i)))))
                         (- cy (* r (cos (degrees-to-radians (* 60 i))))))))

(defun tesela-honeycomb-hex-path (cx cy r &optional q)
  "Return the path d of a hexagon at CX,CY radius R with corners rounded by Q."
  (let* ((q (or q 12)) (p (tesela-honeycomb--pts cx cy r)) (k (/ (float q) r)) (d ""))
    (dotimes (i 6)
      (let* ((a (nth (mod (1- i) 6) p)) (b (nth i p)) (c (nth (mod (1+ i) 6) p))
             (x (car b)) (y (cdr b)))
        (setq d (concat d (format "%s%.2f %.2f Q%.2f %.2f %.2f %.2f"
                                  (if (= i 0) "M" "L")
                                  (+ x (* (- (car a) x) k)) (+ y (* (- (cdr a) y) k))
                                  x y
                                  (+ x (* (- (car c) x) k)) (+ y (* (- (cdr c) y) k)))))))
    (concat d "Z")))

(defun tesela-honeycomb--poly (cx cy r)
  "Return a flat list X0 Y0 X1 Y1 ... of the hexagon corners, as integers.
The hexagon is at CX,CY of radius R."
  (apply #'append (mapcar (lambda (p) (list (round (car p)) (round (cdr p))))
                          (tesela-honeycomb--pts cx cy r))))

;;;; The icons, baked as strokes in a 28×28 box (no font needed)

(defconst tesela-honeycomb--icons
  '((laptop . "<rect x=\"5\" y=\"5\" width=\"18\" height=\"13\" rx=\"2\"/><path d=\"M2 23h24\"/>")
    (tower . "<rect x=\"7\" y=\"2\" width=\"14\" height=\"24\" rx=\"2\"/><path d=\"M11 7h6M11 11h6\"/><circle cx=\"14\" cy=\"20\" r=\"1.5\"/>")
    (rocket . "<path d=\"M14 2c5 4 6 10 4 17h-8c-2-7-1-13 4-17zM10 14l-4 4v4l4-3M18 14l4 4v4l-4-3M14 22v4\"/><circle cx=\"14\" cy=\"10\" r=\"2\"/>")
    (imac . "<rect x=\"3\" y=\"3\" width=\"22\" height=\"16\" rx=\"2\"/><path d=\"M14 19v5M9 25h10\"/>")
    (board . "<rect x=\"4\" y=\"6\" width=\"20\" height=\"16\" rx=\"2\"/><rect x=\"10\" y=\"10\" width=\"8\" height=\"8\" rx=\"1\"/><path d=\"M9 3v3M14 3v3M19 3v3M9 22v3M14 22v3M19 22v3\"/>")
    (web . "<circle cx=\"14\" cy=\"14\" r=\"11\"/><path d=\"M3 14h22M14 3c3 3 4.5 7 4.5 11s-1.5 8-4.5 11M14 3c-3 3-4.5 7-4.5 11s1.5 8 4.5 11\"/>")
    (front . "<rect x=\"3\" y=\"5\" width=\"22\" height=\"18\" rx=\"2\"/><path d=\"M3 10h22M6 7.5h.01M9 7.5h.01M12 7.5h.01\"/>")
    (auth . "<rect x=\"6\" y=\"12\" width=\"16\" height=\"11\" rx=\"2\"/><path d=\"M9 12V9a5 5 0 0 1 10 0v3M14 16v3\"/>")
    (api . "<path d=\"M9 6l-5 8 5 8M19 6l5 8-5 8M16 5l-4 18\"/>")
    (worker . "<circle cx=\"14\" cy=\"14\" r=\"3.5\"/><path d=\"M14 3v4M14 21v4M3 14h4M21 14h4M6.5 6.5l2.5 2.5M19 19l2.5 2.5M21.5 6.5l-2.5 2.5M9 19l-2.5 2.5\"/>")
    (db . "<ellipse cx=\"14\" cy=\"6\" rx=\"9\" ry=\"3\"/><path d=\"M5 6v12c0 1.7 4 3 9 3s9-1.3 9-3V6M5 12c0 1.7 4 3 9 3s9-1.3 9-3\"/>")
    (queue . "<rect x=\"4\" y=\"5\" width=\"16\" height=\"4\" rx=\"1\"/><rect x=\"8\" y=\"12\" width=\"16\" height=\"4\" rx=\"1\"/><rect x=\"4\" y=\"19\" width=\"16\" height=\"4\" rx=\"1\"/>")
    (cache . "<rect x=\"5\" y=\"5\" width=\"18\" height=\"18\" rx=\"2\"/><path d=\"M15 8l-5 7h4l-1 5 5-7h-4z\"/>")
    (mail . "<rect x=\"3\" y=\"6\" width=\"22\" height=\"16\" rx=\"2\"/><path d=\"M4 8l10 7 10-7\"/>")
    (ftp . "<path d=\"M9 21V7M9 7l-4 4M9 7l4 4M19 7v14M19 21l-4-4M19 21l4-4\"/>")
    (outside . "<path d=\"M18 14v6a2 2 0 0 1-2 2H7a2 2 0 0 1-2-2V9a2 2 0 0 1 2-2h6\"/><path d=\"M15 4h8v8M23 4l-10 10\"/>"))
  "Each kind as free strokes in a 28×28 box, centred on translate.
The first five are kinds of machine and the rest kinds of service.")

(defun tesela-honeycomb-icon-names ()
  "Return the names of the icons, as symbols."
  (mapcar #'car tesela-honeycomb--icons))

(defun tesela-honeycomb-icon-p (k)
  "Return non-nil when K names an icon, as a symbol."
  (and (assq k tesela-honeycomb--icons) t))

(defun tesela-honeycomb-icon (k cx cy &optional role palette)
  "Return the icon K centred at CX,CY, stroked in ROLE.
An unknown K draws nothing.  PALETTE maps ROLE to a colour."
  (format "<g transform=\"translate(%s %s)\" fill=\"none\" stroke=\"%s\" stroke-width=\"2\" stroke-linecap=\"round\" stroke-linejoin=\"round\">%s</g>"
          (- cx 14) (- cy 14) (tesela-honeycomb-color (or role 'mid) palette)
          (or (cdr (assq k tesela-honeycomb--icons)) "")))

;;;; A key cap, like [r]; width by letter count, not by font metrics

(defun tesela-honeycomb--key-width (k)
  "Return how wide the key cap of K is drawn."
  (+ 13 (* 8.2 (length k))))

(defun tesela-honeycomb-key (x y k &optional prim palette)
  "Return (STRING . WIDTH): a key cap K at X,Y, PRIM when the primary action."
  (let ((w (tesela-honeycomb--key-width k)))
    (cons (concat (tesela-honeycomb-rect x (- y 16) w 22 5 'none (if prim 'ink 'line) 1.2 1 palette)
                  (tesela-honeycomb-text (+ x (/ w 2.0)) y k 14 (if prim 'ink 'mid) 600
                                         tesela-honeycomb-mono "middle" 1 palette))
          w)))

;;;; A titled box, and an arrow between boxes

(defun tesela-honeycomb-box (x y w h title &optional state lines palette focus off)
  "Return the SVG string of a box at X,Y of W×H titled TITLE.
STATE is the role of the status dot (`faint' when nil, so an unknown state is
grey, never green).  LINES is a list of (TEXT . ROLE) drawn stacked inside.
FOCUS draws a brighter, thicker border; OFF dims the whole box.  PALETTE maps
the roles to colours.  Nothing here can be pressed; the caller adds the zone."
  (concat
   (tesela-honeycomb-rect x y w h 12 (if off 'cell2 'cell) (if focus 'focus 'line)
                          (if focus 2.4 1.2) 1 palette)
   (format "<circle cx=\"%s\" cy=\"%s\" r=\"5\" fill=\"%s\"/>" (+ x 18) (+ y 23)
           (tesela-honeycomb-color (if off 'faint (or state 'faint)) palette))
   (tesela-honeycomb-text (+ x 33) (+ y 28) title 16.5 (if off 'mid 'text) 600
                          tesela-honeycomb-sans "start" 1 palette)
   (cl-loop for (text . role) in lines for i from 0
            concat (tesela-honeycomb-text (+ x 18) (+ y 52 (* 21 i)) text 13.5
                                          (if off 'faint (or role 'mid)) 400
                                          tesela-honeycomb-mono "start" 1 palette))))

(defun tesela-honeycomb-arrow (x0 y0 x1 y1 &optional role dashed palette)
  "Return the SVG string of an arrow from X0,Y0 to X1,Y1.
ROLE colours it (`line' when nil, resolved through PALETTE); DASHED draws
it dashed, for a link that is pending rather than established.  The arrowhead
sits at X1,Y1 and the shaft stops short of it so the two do not overlap."
  (let* ((dx (- x1 x0)) (dy (- y1 y0))
         (len (max 1.0 (sqrt (+ (* dx dx) (* dy dy)))))
         (ux (/ dx len)) (uy (/ dy len))
         (bx (- x1 (* ux 11.0))) (by (- y1 (* uy 11.0)))
         (col (tesela-honeycomb-color (or role 'line) palette)))
    (concat
     (format (concat "<line x1=\"%.1f\" y1=\"%.1f\" x2=\"%.1f\" y2=\"%.1f\""
                     " stroke=\"%s\" stroke-width=\"2\"%s/>")
             x0 y0 bx by col (if dashed " stroke-dasharray=\"5 5\"" ""))
     (format "<path d=\"M%.1f %.1f L%.1f %.1f L%.1f %.1f Z\" fill=\"%s\"/>"
             x1 y1 (+ bx (* uy 5.0)) (- by (* ux 5.0))
             (- bx (* uy 5.0)) (+ by (* ux 5.0)) col))))

(defun tesela-honeycomb-fill (cx cy r &optional role palette)
  "Return an opaque filled hexagon at CX,CY of radius R, in ROLE's colour.
Meant to go behind a cell so an arrow drawn underneath does not show through
its translucent body; ROLE defaults to `background'.  PALETTE maps the role."
  (format "<path d=\"%s\" fill=\"%s\"/>"
          (tesela-honeycomb-hex-path cx cy r)
          (tesela-honeycomb-color (or role 'background) palette)))

;;;; A cell of the honeycomb

(defun tesela-honeycomb--dots (checks cx cy palette)
  "Return a row of dots about CX,CY, one for each of CHECKS.
One that passes is lit and one that does not is hollow.  PALETTE has the
colours."
  (let ((x (- cx (* 7.5 (1- (length checks))))))
    (cl-loop for ok in checks for i from 0
             concat (format (concat "<circle cx=\"%.1f\" cy=\"%s\" r=\"3.2\""
                                    (if ok " fill=\"%s\"/>"
                                      " fill=\"none\" stroke=\"%s\" stroke-width=\"1.3\" opacity=\".6\"/>"))
                            (+ x (* 15.0 i)) cy
                            (tesela-honeycomb-color (if ok 'ok 'faint) palette)))))

(defun tesela-honeycomb-cell (spec focus &optional palette)
  "Return (STRING . POLY) for the cell SPEC, highlighted when FOCUS.
SPEC is a plist:

  :id      what its zone is called; it is a string
  :cx :cy  where its middle is
  :name    what is written in it
  :icon    one of `tesela-honeycomb-icon-names', over the name
  :sub     a short line under the name
  :role    the role of its state: it colours :sub and its dot, and `faint'
           draws the whole cell asleep, dashed and grey
  :tint    the role that tints the cell, `neutral' when there is none
  :checks  a list with t for each check that passes and nil for each that
           does not, drawn as a row of dots at the foot
  :extra   an SVG string drawn over the cell, whose 0,0 is its middle

PALETTE maps the roles to colours.  The cell is 97 from its middle to a
corner, and POLY are its corners, for a zone."
  (let* ((cx (plist-get spec :cx)) (cy (plist-get spec :cy)) (r 97)
         (role (or (plist-get spec :role) 'mid))
         (tint (or (plist-get spec :tint) 'neutral))
         (sub (or (plist-get spec :sub) ""))
         (checks (plist-get spec :checks))
         (extra (plist-get spec :extra))
         (asleep (eq role 'faint)))
    (cons
     (concat
      (format "<g data-id=\"%s\" data-action=\"open\">" (tesela-honeycomb-escape (plist-get spec :id)))
      ;; the state tints the whole cell; the focus is a brighter, thicker border
      (format "<path d=\"%s\" fill=\"%s\" fill-opacity=\"%s\" stroke=\"%s\" stroke-width=\"%s\"%s/>"
              (tesela-honeycomb-hex-path cx cy (if focus (1+ r) r))
              (tesela-honeycomb-color tint palette) (if asleep ".07" ".12")
              (tesela-honeycomb-color (if focus 'text tint) palette) (if focus 2.8 1.4)
              (if asleep " stroke-dasharray=\"3 6\"" ""))
      (tesela-honeycomb-icon (plist-get spec :icon) cx (- cy 40) (if asleep 'faint 'mid) palette)
      (tesela-honeycomb-text cx (+ cy 6) (or (plist-get spec :name) "") 21 (if asleep 'faint 'text) 650
                             tesela-honeycomb-sans "middle" 1 palette)
      (cond
       (asleep (tesela-honeycomb-text cx (+ cy 28) sub 13.5 'faint 400
                                      tesela-honeycomb-sans "middle" 1 palette))
       ((not (equal sub ""))
        (concat (format "<circle cx=\"%.1f\" cy=\"%s\" r=\"4\" fill=\"%s\"/>"
                        (- cx 5 (/ (tesela-honeycomb-text-width sub 13.5) 2.0)) (+ cy 23)
                        (tesela-honeycomb-color role palette))
                (tesela-honeycomb-text (+ cx 5) (+ cy 28) sub 13.5
                                       (if (memq role '(warning focus error ok)) role 'mid) 500
                                       tesela-honeycomb-sans "middle" 1 palette))))
      (if (and checks (not asleep)) (tesela-honeycomb--dots checks cx (+ cy 50) palette) "")
      (if extra (format "<g transform=\"translate(%s %s)\">%s</g>" cx cy extra) "")
      "</g>")
     (tesela-honeycomb--poly cx cy r))))

;;;; The honeycomb: a spiral of cells, and which is next to which

(defconst tesela-honeycomb--dirs
  '((89.0 . -154.0) (178.0 . 0.0) (89.0 . 154.0) (-89.0 . 154.0) (-178.0 . 0.0) (-89.0 . -154.0))
  "The six step vectors between neighbouring cells, in pixels.")

(defun tesela-honeycomb-positions (n cx cy)
  "Return N cell centres (X . Y) in a spiral that starts at CX,CY."
  (let ((found (list (cons (float cx) (float cy)))) (ring 1))
    (while (< (length found) n)
      (let* ((start (nth 4 tesela-honeycomb--dirs))
             (x (+ cx (* ring (car start)))) (y (+ cy (* ring (cdr start)))))
        (pcase-dolist (`(,dx . ,dy) tesela-honeycomb--dirs)
          (dotimes (_ ring)
            (when (< (length found) n) (push (cons x y) found))
            (setq x (+ x dx) y (+ y dy)))))
      (setq ring (1+ ring)))
    (nreverse found)))

(defun tesela-honeycomb-neighbor (positions index direction)
  "Return which of POSITIONS is next to the one at INDEX, towards DIRECTION.
DIRECTION is `up', `down', `left' or `right'.  It is an index too, or nil when
there is none on that side: the nearest one, better in line than aside."
  (pcase-let* ((`(,vx . ,vy) (pcase direction
                               ('up '(0 . -1)) ('down '(0 . 1)) ('left '(-1 . 0)) ('right '(1 . 0))
                               (_ (error "Not a direction: %S" direction))))
               (`(,x . ,y) (nth index positions))
               (best nil) (score -1e9))
    (cl-loop for (px . py) in positions for i from 0
             unless (= i index)
             do (let* ((dx (- px x)) (dy (- py y))
                       (far (sqrt (+ (* dx dx) (* dy dy))))
                       (straight (/ (+ (* dx vx) (* dy vy)) far))
                       (value (- straight (/ far 4000.0))))
                  (when (and (> straight 0.5) (> value score))
                    (setq score value best i))))
    best))

(defun tesela-honeycomb-comb (cells focus &optional palette)
  "Return the region of CELLS in a spiral, the one whose :id is FOCUS lit.
CELLS are specs like those of `tesela-honeycomb-cell' with no :cx nor :cy: the
first is in the middle and the others go round it, in order.  Its box is just as
large as they need, with 0,0 in the middle of the first.  Each one is a zone
with its :id, whose :action is `open'.  PALETTE maps the roles to colours."
  (let ((places (tesela-honeycomb-positions (length cells) 0 0)) (content "") zones)
    (cl-loop for spec in cells for (x . y) in places
             do (pcase-let ((`(,drawn . ,poly)
                             (tesela-honeycomb-cell (append (list :cx (round x) :cy (round y)) spec)
                                                    (equal (plist-get spec :id) focus) palette)))
                  (setq content (concat content drawn))
                  (push (list :id (plist-get spec :id) :action 'open :poly poly) zones)))
    (let* ((xs (mapcar #'car places)) (ys (mapcar #'cdr places))
           (left (- (round (apply #'min xs)) 96)) (top (- (round (apply #'min ys)) 108)))
      (list :content content
            :box (list left top (- (+ (round (apply #'max xs)) 96) left)
                       (- (+ (round (apply #'max ys)) 108) top))
            :zones (nreverse zones)))))

;;;; The header and the footer

(defun tesela-honeycomb--wrap (pieces sep max-chars)
  "Join PIECES with SEP into lines of at most MAX-CHARS characters.
A piece is never split: one longer than a line gets a line of its own."
  (let (lines cur)
    (dolist (p pieces)
      (let ((try (if cur (concat cur sep p) p)))
        (if (or (null cur) (<= (length try) max-chars))
            (setq cur try)
          (push cur lines)
          (setq cur p))))
    (when cur (push cur lines))
    (nreverse lines)))

(defun tesela-honeycomb-header (title subtitle &optional palette role width)
  "Return the header region: TITLE big and SUBTITLE under it, WIDTH wide.
WIDTH defaults to 1200.  SUBTITLE is a string, drawn on one line, or a list of
strings: those are joined with a middle dot and wrapped to the width, never
split, and the box grows a line at a time to hold them.  A TITLE too long for
the width is cut with an ellipsis.  ROLE colours the title (default `text'),
so a warning can shout in red; PALETTE maps the roles to colours."
  (let* ((w (or width 1200))
         (room (- w 96))
         (title (truncate-string-to-width (format "%s" title) (max 4 (floor room 17.0)) nil nil "…"))
         (lines (if (listp subtitle)
                    (tesela-honeycomb--wrap subtitle " · " (max 8 (floor room 8.6)))
                  (list subtitle)))
         (s (tesela-honeycomb-text 48 62 title 30 (or role 'text) 700 tesela-honeycomb-sans "start" 1 palette)))
    (cl-loop for line in lines for i from 0
             do (setq s (concat s (tesela-honeycomb-text 48 (+ 90 (* 22 i)) line 15.5 'mid 400
                                                         tesela-honeycomb-sans "start" 1 palette))))
    (list :content s
          :box (list 0 0 w (+ 110 (* 22 (max 0 (1- (length lines))))))
          :zones nil)))

(defun tesela-honeycomb--bubble (bubble avatar width palette)
  "Return the speech bubble BUBBLE of a footer WIDTH wide, or an empty string.
With AVATAR it leaves room for it at the left.  PALETTE has the colours."
  (let ((x (if avatar 136 48)))
    (if (null bubble)
        ""
      (concat
       (tesela-honeycomb-rect x 662 (- width 48 x) 68 14 'cell nil nil 1 palette)
       (if avatar (format "<path d=\"M137 688l-12 8 12 8z\" fill=\"%s\"/>"
                          (tesela-honeycomb-color 'cell palette)) "")
       (tesela-honeycomb-text (+ x 24) 692 (or (plist-get bubble :phrase) "") 16.5 'text 500
                              tesela-honeycomb-sans "start" 1 palette)
       (tesela-honeycomb-text (+ x 24) 715 (or (plist-get bubble :caption) "") 13.5 'mid 400
                              tesela-honeycomb-sans "start" 1 palette)))))

(defun tesela-honeycomb-footer (bubble keys &optional palette avatar width)
  "Return the footer: the legend of KEYS and, over it, a speech BUBBLE.
Each of KEYS is a plain hint, (KEY . WORD), or one that can be pressed too,
\(KEY WORD :action SYMBOL [:button t]): that one is a zone, and with :button it
is drawn in a box of its own.  BUBBLE is (:phrase :caption), or nil for none.
AVATAR is an SVG string for a figure at the left of the bubble, or nil for none.
PALETTE maps the roles to colours.

WIDTH, 1200 when not given, is how wide the footer is: a legend that does not
fit in a line goes on in the next, and the box grows 40 for each.  The region
has a :keys-box too, the box of the legend alone, for who shows no bubble."
  (let* ((width (or width 1200))
         (avatar (and (stringp avatar) (not (string-empty-p avatar)) avatar))
         (content (concat avatar (tesela-honeycomb--bubble bubble avatar width palette)))
         (x 48) (line 0) zones)
    (pcase-dolist (`(,key . ,rest) keys)
      (pcase-let* ((`(,word . ,options) (if (stringp rest) (list rest) rest))
                   (action (plist-get options :action))
                   (button (plist-get options :button))
                   (after (+ x 8 (ceiling (tesela-honeycomb--key-width key))))
                   (end (+ after (ceiling (tesela-honeycomb-text-width word 14 button)))))
        ;; what does not fit goes to the next line, unless it is alone in its own
        (when (and (> x 48) (> (+ end 9) (- width 39)))
          (setq end (- end (- x 48)) after (- after (- x 48)) x 48 line (1+ line)))
        (let* ((down (* 40 line)) (top (+ 750 down))
               (left (- x 9)) (right (+ end 9)))
          (setq content
                (concat content
                        (if button (tesela-honeycomb-rect left top (- right left) 34 8
                                                          'cell 'line 1 1 palette) "")
                        (car (tesela-honeycomb-key x (+ 772 down) key nil palette))
                        (if button
                            ;; in the middle: the width is by excess, and what is
                            ;; left over goes to both sides
                            (tesela-honeycomb-text (/ (+ after end) 2.0) (+ 772 down) word 14 'text 500
                                                   tesela-honeycomb-sans "middle" 1 palette)
                          (tesela-honeycomb-text after (+ 772 down) word 14 'mid 400
                                                 tesela-honeycomb-sans "start" 1 palette))))
          (when action
            ;; the :id is a string: Emacs would take a symbol for the prefix of
            ;; a key, and the click would not get to <mouse-1>
            (push (list :id (symbol-name action) :action action
                        :poly (list left top right top right (+ top 34) left (+ top 34)))
                  zones)))
        (setq x (+ end (if button 34 26)))))
    (list :content content
          :box (list 0 650 width (+ 150 (* 40 line)))
          :keys-box (list 0 748 width (+ 52 (* 40 line)))
          :zones (nreverse zones))))

;;;; Wrapping a region: for a web page, or as an Emacs image

(defun tesela-honeycomb-svg (region &optional width background palette)
  "Return REGION as a standalone SVG string, WIDTH wide (else its box width).
With BACKGROUND, paint the box in that role first, resolved through PALETTE.
The viewBox crops to the box, so the inner elements keep their logical
coordinates."
  (pcase-let* ((`(,ox ,oy ,w ,h) (plist-get region :box))
               (aw (or width w)) (ah (round (* h (/ (float aw) w)))))
    (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%s\" height=\"%s\" viewBox=\"%s %s %s %s\">%s%s</svg>"
            aw ah ox oy w h
            (if background (tesela-honeycomb-rect ox oy w h 0 background nil nil 1 palette) "")
            (plist-get region :content))))

(defun tesela-honeycomb-image (region k &optional background palette)
  "Return (IMAGE . (X Y WIDTH HEIGHT)) for REGION, K times its size.
X and Y are where the box of REGION starts, in its own units, and WIDTH and
HEIGHT the size of the image in pixels.  With BACKGROUND, the box is painted in
that role first; PALETTE maps the roles to colours.  The image has a :map with
the zones, so each one is a hot spot named by its :id.  It is built by hand:
`create-image' with a :map draws it once more and keeps that copy."
  (pcase-let* ((`(,ox ,oy ,w ,h) (plist-get region :box))
               (aw (round (* w k))) (ah (round (* h k)))
               (svg (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%s\" height=\"%s\" viewBox=\"%s %s %s %s\">%s%s</svg>"
                            aw ah ox oy w h
                            (if background (tesela-honeycomb-rect ox oy w h 0 background nil nil 1 palette) "")
                            (plist-get region :content)))
               (map (tesela-honeycomb--map (plist-get region :zones) ox oy k)))
    (cons (list 'image :type 'svg :data svg :scale 1 :ascent 100 :map map)
          (list ox oy aw ah))))

(defun tesela-honeycomb--map (zones ox oy k)
  "Return an image `:map' from ZONES, offset by OX,OY and scaled by K."
  (mapcar (lambda (z)
            (let ((checks (cl-loop for (x y) on (plist-get z :poly) by #'cddr
                                   append (list (round (* (- x ox) k)) (round (* (- y oy) k))))))
              (list (cons 'poly (vconcat checks))
                    (plist-get z :id)
                    (append (list 'pointer 'hand)
                            (and (plist-get z :help) (list 'help-echo (plist-get z :help)))))))
          zones))

(defun tesela-honeycomb-zone-at (zones ox oy k px py)
  "Return the zone of ZONES under image pixel PX,PY, or nil.
OX,OY offset the box and K scales it.  Point-in-polygon is done in the
logical coordinates, the same ones the SVG uses."
  (let ((lx (+ ox (/ px k))) (ly (+ oy (/ py k))))
    (seq-find (lambda (z) (tesela-honeycomb--inside (plist-get z :poly) lx ly)) zones)))

(defun tesela-honeycomb--inside (poly x y)
  "Return non-nil when X,Y is inside the polygon POLY (a flat X0 Y0 ... list)."
  (let* ((n (/ (length poly) 2)) (inside nil) (j (1- n)))
    (dotimes (i n)
      (let ((xi (nth (* 2 i) poly)) (yi (nth (1+ (* 2 i)) poly))
            (xj (nth (* 2 j) poly)) (yj (nth (1+ (* 2 j)) poly)))
        (when (and (not (eq (> yi y) (> yj y)))
                   (< x (+ xi (/ (* (- xj xi) (- y yi)) (float (- yj yi))))))
          (setq inside (not inside)))
        (setq j i)))
    inside))

(provide 'tesela-honeycomb)
;;; tesela-honeycomb.el ends here
