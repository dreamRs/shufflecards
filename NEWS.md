# shufflecards 0.1.0

First CRAN release.

## Breaking changes

* Update Shuffle.js from 5.2.2 to 7.1.0. Internet Explorer is no longer supported. Options `delimeter` and `throttle` no longer exist in Shuffle.js (a warning is raised by `shuffle_options()`).
* `use_polyfill()` is defunct: the polyfill.io CDN it relied on has been compromised.
* CSS classes have been prefixed to avoid conflicts with Bootstrap: close button is now `.sc-remove` (was `.close`), playing cards use `.sc-pcard` (was `.card`), thumbnails use `.sc-thumbnail` (was Bootstrap 3 `.thumbnail`).
* `shuffle_widget()` no longer sends the whole crosstalk data to the browser, only its group.

## New features

* `arrange_cards()` and `arrange_button()` accept several keys to sort cards.
* New `filter_cards_reset()` to display all cards.
* `update_card()` gains a `groups` argument, creates the title if the card didn't have one, and re-applies the last sort.
* `shuffle_options()` gains a `filter_mode` argument (`"any"` or `"all"`).
* `add_card()` returns the ID of the card added.
* Grids are automatically re-computed when their size change (e.g. when displayed in a hidden tab), `md_shuffle_update()` should rarely be needed.

## Bug fixes

* Several `shuffle_container()` in the same Shiny application are now independent (server functions used to act on the last grid initialized).
* `use_bs_grid = TRUE`: the sizer element is now correctly used, cards are aligned on Bootstrap columns (also with Bootstrap 5 / `bslib`).
* `add_card()` works with cards without an ID, close buttons work on added cards, and Shiny outputs inside removed cards are unbound.
* Sorting in Shiny no longer fails when some cards have no attributes; missing values are sorted last.
* JavaScript options (with `I()`) are now taken into account in `shuffle_widget()`.
* Close buttons work in `shuffle_widget()` without explicit `shuffleId`.
* `filter_cards()` handles named logical vectors.
* Fixed `no_card` message displayed at initialization in `shuffle_widget()`.
* Sort buttons no longer react to clicks on the group label.
* `arrange_button()` keeps the icon dependencies (Font Awesome from `shiny::icon()`).
* `as_girafe()` uses `ggobj` and converts pixels to inches correctly. 'ggiraph' is now suggested.

## Internal

* JavaScript sources are in `srcjs/` and built with esbuild, with browser tests.
* Migration from Travis to GitHub Actions, testthat 3rd edition.
