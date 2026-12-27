# Changelog

The versions follow [semantic versioning](https://semver.org). Until 1.0 a minor
version may change the names of the public functions, and it will say so here.

## 0.1.2 — 2026-12-27

- `tesela-version` says the version again: in 0.1.1 it still said 0.1.0.

## 0.1.1 — 2026-12-27

- It compiles without warnings in an Emacs built with no window system.
- `make check` works on macOS, that has no `timeout`.

## 0.1.0 — 2026-12-27

First public version.

- `tesela.el`: cards with rows, bars, chips, sparklines, buttons and groups, in SVG
  or in text, and a grid that changes one card in its place.
- `tesela-honeycomb.el`: hexagon cells, a honeycomb of them, boxes, arrows, icons, a
  header and a footer with the legend of the keys.
- `tesela-kpi.el`: indicators as tiles, honey, rankings, pips, trends and strips, and
  a board of them, in SVG and in text.
