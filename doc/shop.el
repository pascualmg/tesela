;;; shop.el --- A board with all the formats of tesela-kpi -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An invented shop in numbers: the board of the picture of the README.  With
;; tesela in the load path, open this file and run `M-x eval-buffer'.

;;; Code:

(require 'tesela-kpi)

(defconst shop-board
  '(:title "The shop, in numbers"
    :subtitle "Counted this morning"
    :indicators
    ((:id "on-time" :label "Orders that arrive on time" :short "On time" :value 87.4 :unit "%"
      :target 95 :better up :note "1,311 of 1,500"
      :history (("2026-02-16" . 79.8) ("2026-02-23" . 82) ("2026-03-02" . 84.1) ("2026-03-09" . 87.4)))
     (:id "warehouses" :label "Warehouses that are open" :short "Open" :format pips :better up
      :parts ((:label "north" :state ok) (:label "south" :state ok) (:label "east" :state ok)
              (:label "west" :state ok) (:label "harbour" :state error :note "no power since 8:15")))
     (:id "packing" :label "Minutes to pack an order" :short "Packing" :value 6.5 :unit "min"
      :target 8 :better down
      :history (("2026-02-16" . 9.5) ("2026-02-23" . 9) ("2026-03-02" . 7.8) ("2026-03-09" . 6.5)))
     (:id "complaints" :label "Open complaints" :short "Complaints" :value 18 :target 10 :better down
      :note "2 of them urgent"
      :history (("2026-02-16" . 11) ("2026-02-23" . 14) ("2026-03-02" . 13) ("2026-03-09" . 18))))
    :sections
    ((:title "Stock, by warehouse" :format honey
      :indicators
      ((:label "north" :value 64 :unit "%" :target 60 :better up :note "410 products"
        :history (("2026-03-02" . 59) ("2026-03-09" . 64)))
       (:label "south" :value 38 :unit "%" :target 60 :note "260 products")
       (:label "east" :value 91 :unit "%" :target 80 :note "134 products")
       (:label "west" :value 22 :unit "%" :target 60 :better up :note "75 products"
        :history (("2026-03-02" . 25) ("2026-03-09" . 22)))
       (:label "cold room" :value 7.5 :unit "%" :target 40 :note "18 products")
       (:label "harbour" :value nil :unit "%" :target 40 :note "not counted")
       (:label "shop floor" :value 100 :unit "%" :target 90 :note "96 products")))
     (:title "Complaints, by reason" :format ranking
      :indicators
      ((:label "late" :value 7 :better down) (:label "broken" :value 5 :better down)
       (:label "wrong size" :value 3 :better down) (:label "missing" :value 2 :better down)
       (:label "invoice" :value 1 :better down) (:label "rude" :value 0 :better down)
       (:label "other" :value nil)))
     (:title "In time" :format trend
      :indicators
      ((:label "Orders that arrive on time" :value 87.4 :unit "%" :target 95 :better up
        :history (("2025-12-15" . 61) ("2025-12-29" . 48.5) ("2026-01-12" . 66) ("2026-01-26" . 74.2)
                  ("2026-02-09" . 78) ("2026-02-16" . 79.8) ("2026-02-23" . 82) ("2026-03-02" . 84.1)
                  ("2026-03-09" . 87.4)))
       (:label "Customers that come back" :value 43 :unit "%" :target 50 :better up
        :history (("2026-03-09" . 43)))))
     (:title "As a strip, to put over something else" :format strip
      :indicators
      ((:label "On time" :value 87.4 :unit "%" :max 100 :target 95 :better up
        :history (("2026-03-02" . 84.1) ("2026-03-09" . 87.4)))
       (:label "Orders today" :value 1284 :better up
        :history (("2026-03-08" . 1190) ("2026-03-09" . 1284)))
       (:label "Complaints" :value 18 :better down
        :history (("2026-03-02" . 13) ("2026-03-09" . 18)))
       (:label "Packing" :value 6.5 :unit "min" :better down
        :history (("2026-03-02" . 7.8) ("2026-03-09" . 6.5)))))))
  "An invented shop, in numbers.")

(defun shop-numbers (&optional width)
  "Show the board of the shop, WIDTH pixels wide or as wide as the window is."
  (interactive)
  (pop-to-buffer "*shop in numbers*")
  (erase-buffer)
  (if (tesela-graphic-p)
      (insert-image
       (car (tesela-honeycomb-image
             (tesela-kpi-board shop-board (or width (- (window-body-width nil t) 4))) 1.0 'background)))
    (insert (tesela-kpi-board-text shop-board (1- (window-body-width)))))
  (goto-char (point-min)))

(shop-numbers)

(provide 'shop)
;;; shop.el ends here
