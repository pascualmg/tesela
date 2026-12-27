# tesela

![A honeycomb of seven services, each with an icon and its state, drawn by tesela](doc/honeycomb.png)

Pieces for drawing **status boards, service maps and dashboards** in Emacs, from
plain data. That picture is this, in an Emacs with tesela installed:

```elisp
(require 'tesela-honeycomb)

(with-current-buffer (pop-to-buffer "*shop*")
  (insert-image
   (car (tesela-honeycomb-image
         (tesela-honeycomb-comb
          '((:id "web" :name "web" :icon web :sub "200 ok" :role ok :tint ok)
            (:id "db" :name "database" :icon db :sub "ready" :role ok :tint ok)
            (:id "api" :name "api" :icon api :sub "1.2k/s" :role ok :tint ok)
            (:id "auth" :name "auth" :icon auth :sub "slow" :role warning :tint warning)
            (:id "queue" :name "queue" :icon queue :sub "lag 9s" :role error :tint error)
            (:id "mail" :name "mail" :icon mail :sub "off" :role faint)
            (:id "worker" :name "worker" :icon worker :sub "ready" :role ok :tint ok))
          "web")
         1.0 'background))))
```

Each piece is a function that takes data and returns an SVG string, so what you
see in Emacs can go to a web page as it is. The simpler ones, cards and
indicators, are drawn in text too, with real buttons, for a terminal.

## Install

It needs Emacs 29.1 or newer, built with SVG to see the drawings (most are;
`M-: (image-type-available-p 'svg)` says so), and no other package.

In Emacs 29 or newer, with `package-vc`:

```elisp
(package-vc-install "https://github.com/pascualmg/tesela")
```

By hand, clone it and put it in your `load-path`:

```sh
git clone https://github.com/pascualmg/tesela ~/.emacs.d/tesela
```

```elisp
(add-to-list 'load-path "~/.emacs.d/tesela")
```

Then paste any of the examples of this page in `*scratch*` and run
`M-x eval-buffer`.

## The three files

- `tesela.el` — cards with rows, bars, chips, sparklines and buttons, in SVG or
  in text, and a grid that changes one of them without drawing the rest again.
- `tesela-honeycomb.el` — hexagon cells, boxes, arrows, icons, a header and a
  footer with the legend of the keys: what a status board or a map is made of.
- `tesela-kpi.el` — indicators: six ways to draw a number that matters and a
  board that lays them out for the width there is, in SVG and in text.

Two things hold in all of them:

- **They ask for roles, not for colours**: `ok`, `warning`, `error`, `faint`,
  `text`… You bring the palette, an alist of roles and colours, or use the default
  one (`tesela-palette` for the cards, `tesela-honeycomb-palette` for the rest).
- **What is not known is said to be so.** A nil value is a «?» in grey: never a
  zero, never in green. And what you give is escaped, so data cannot break the
  drawing.

## Maps, with boxes and arrows

The pieces are strings, and a map is those strings one after another:

![Three hexagons joined by arrows: the last arrow and the last hexagon are red](doc/map.png)

```elisp
(require 'tesela-honeycomb)

(let* ((cell (lambda (name icon role sub x)
               (car (tesela-honeycomb-cell
                     (list :id name :name name :icon icon :role role :tint role
                           :sub sub :cx x :cy 130)
                     nil))))
       (drawing (concat (tesela-honeycomb-arrow 220 130 270 130 'ok)
                        (tesela-honeycomb-arrow 460 130 510 130 'error t)
                        (funcall cell "web" 'web 'ok "200 ok" 130)
                        (funcall cell "orders" 'api 'warning "slow" 370)
                        (funcall cell "database" 'db 'error "lag 9s" 610)))
       (region (list :content drawing :box '(0 0 740 260))))
  (pop-to-buffer "*map*")
  (insert-image (car (tesela-honeycomb-image region 1.0 'background))))
```

What a function that draws a whole picture returns is a **region**: a plist with
the SVG in `:content`, its `:box` as `(X Y WIDTH HEIGHT)` and its `:zones`, the
places that can be pressed. With it:

| Function | What it gives |
|---|---|
| `tesela-honeycomb-image` | an Emacs image at the scale you ask for |
| `tesela-honeycomb-svg` | an SVG document, for a file or a web page |
| `tesela-honeycomb-zone-at` | the zone that is under a pixel of the image |

tesela draws and says what is where; the keys and the mouse are yours. A click
goes like this:

```elisp
(require 'tesela-honeycomb)

(defvar my-map (tesela-honeycomb-comb '((:id "web" :name "web" :icon web)
                                        (:id "api" :name "api" :icon api))
                                      nil))

(defun my-map-press (event)
  "Say which cell of `my-map' has been pressed with EVENT."
  (interactive "e")
  (let* ((at (posn-object-x-y (event-start event)))
         (box (plist-get my-map :box))
         (zone (tesela-honeycomb-zone-at (plist-get my-map :zones) (nth 0 box) (nth 1 box)
                                         1.0 (car at) (cdr at))))
    (message "You pressed %s" (or (plist-get zone :id) "nothing"))))

(with-current-buffer (pop-to-buffer "*press*")
  (local-set-key [mouse-1] #'my-map-press)
  (insert-image (car (tesela-honeycomb-image my-map 1.0 'background))))
```

`tesela-honeycomb-neighbor` says which cell is above, below, left or right of
another one, for the arrows of the keyboard, and `tesela-honeycomb-icon-names`
which icons there are.

## Cards

A card is a tree of data, `(TYPE PROPS . CHILDREN)`:

![Three cards side by side, each with a state, a row and a bar](doc/cards.png)

```elisp
(require 'tesela)

(with-current-buffer (pop-to-buffer "*cards*")
  (local-set-key [mouse-1] #'tesela-grid-click)
  (tesela-grid
   '((web . (card (:title "web" :state ok)
                  (row (:label "requests" :value "1.2k/s"))
                  (bar (:label "cpu" :pct 38))
                  (button (:text "restart" :key "r" :action ignore))))
     (orders . (card (:title "orders" :state warning)
                     (row (:label "queue" :value 87))
                     (bar (:label "memory" :pct 72))
                     (group () (chip (:text "slow" :state warning)))))
     (db . (card (:title "database" :state error)
                 (row (:label "lag" :value nil))
                 (bar (:label "disk" :pct 96))
                 (spark (:label "writes" :values (1 2 2 4 3 6 7))))))))
```

In a terminal the same call writes them as text. `(tesela-grid-update 'web CARD)`
changes that one in its place, with no flicker. The `:action` of a button is a
function, and its `:key` is only written: binding it is up to you.

| Piece | What it takes |
|---|---|
| `card` | `:title`, `:state`, `:focus`, `:off`, `:style` (`line` or `filled`) and children |
| `row` | `:label`, `:value`, `:role` |
| `bar` | `:label`, `:pct`, `:mode` (`usage`, where full is bad, or `progress`) |
| `spark` | `:label`, `:values` from 0 to `:limit` (7) |
| `chip` | `:text`, `:state` |
| `button` | `:text`, `:key`, `:action`, `:role` |
| `group` | chips and buttons, side by side |

## Indicators

An indicator is data, and only its `:label` and its `:value` are needed:

![A board of invented indicators: tiles, a comb of hexagons that fill up with
honey, a ranking, two lines in time and a strip](doc/indicators.png)

```elisp
(require 'tesela-kpi)

(let ((board '(:title "The shop, in numbers"
               :indicators
               ((:label "Orders that arrive on time" :value 87.4 :unit "%" :target 95 :better up
                 :history (("2026-03-02" . 84.1) ("2026-03-09" . 87.4)))
                (:label "Open complaints" :value 18 :better down))
               :sections
               ((:title "Stock, by warehouse" :format honey
                 :indicators ((:label "north" :value 64 :unit "%" :target 60)
                              (:label "south" :value 38 :unit "%" :target 60)
                              (:label "harbour" :value nil :note "not counted")))))))
  (pop-to-buffer "*numbers*")
  (insert-image (car (tesela-honeycomb-image (tesela-kpi-board board 700) 1.0 'background))))
```

The board of the picture, with all the formats, is [`doc/shop.el`](doc/shop.el).

| Format | Function | What it is good for |
|---|---|---|
| `tile` | `tesela-kpi-tile` | one number: how it has changed since the measure before, and the shape of its history |
| `honey` | `tesela-kpi-honey` | several percentages: each is a hexagon that fills up to its value, with a notch in its walls where its target is |
| `ranking` | `tesela-kpi-ranking` | who has the most: a bar for each on one scale, the longest first |
| `pips` | `tesela-kpi-pips` | how many out of how many, and which ones are not right |
| `trend` | `tesela-kpi-trend` | a line in time, with its last value written and its target dashed |
| `strip` | `tesela-kpi-strip` | small tiles in a row, to put over something else |

`tesela-kpi-board` puts them together, in one column on a narrow window and in
several on a wide one. Each has a twin that says the same in text with buttons
(`tesela-kpi-board-text`, `tesela-kpi-honey-text`…). An indicator with an `:id`
can be pressed, and `tesela-kpi-words` puts the few words they write by themselves
in another language. All an indicator can say is in the commentary of
`tesela-kpi.el`.

## What it is not

It has no state and no loop: it draws the data you give it, and when to draw it
again is up to you. Nor does it bind keys or make a mode.

- For a badge or an icon inside ordinary text,
  [svg-lib](https://github.com/rougier/svg-lib) and
  [svg-tag-mode](https://github.com/rougier/svg-tag-mode) are what you want.
- For an interface of text that keeps its own state and repaints itself, look at
  [vui](https://github.com/d12frosted/vui.el).

[arnes](https://github.com/pascualmg/arnes) is a whole program drawn with it: the
services of process-compose as a map, with their states, logs and indicators.

## Development

`make check` compiles with every warning an error and runs the tests;
`make mutate` breaks the rules one at a time and sees that a test notices;
`make gui` runs the examples of this page in a virtual screen and presses them;
`make pictures` draws the images of this page again. [AGENTS.md](AGENTS.md) says
how the code is arranged, and [CHANGELOG.md](CHANGELOG.md) what has changed.

## License

Copyright © 2026 Pascual Muñoz Galián. GPL-3.0-or-later; see [LICENSE](LICENSE).
The icons are drawn for tesela and go under the same license.
