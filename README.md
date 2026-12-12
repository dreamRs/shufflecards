# shufflecards <img src="man/figures/shufflecards.png" width=200 align="right" />

> Filter and sort grid layouts in Shiny application and Markdown document with [Shuffle.js](https://shuffle.js.org/).


[![R-CMD-check](https://github.com/dreamRs/shufflecards/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dreamRs/shufflecards/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)


![](https://raw.githubusercontent.com/dreamRs/shufflecards/master/man/figures/shufflecards.gif)



## Installation

Install the released version from CRAN:

```r
install.packages("shufflecards")
```

Or the development version from GitHub:

```r
remotes::install_github("dreamRs/shufflecards")
```


## Usage

**Markdown:** use `shuffle_widget` to create a grid of elements, arrange the grid with buttons and filter with `crosstalk` inputs.

**Shiny:** use `shuffle_container` to create a grid of elements in UI, use classic Shiny inputs and server-side logic to arrange & filter the grid:

* `arrange_cards()` / `randomize_cards()` to sort cards (with one or several keys),
* `filter_cards_groups()`, `filter_cards()` and `filter_cards_reset()` to filter cards,
* `add_card()`, `remove_card()` and `update_card()` to modify the grid.

Several grids can be used in the same application, and the grid state is available server-side with `input$<shuffleId>`.



## Examples


### Markdown

* With `htmlwidget` [`billboarder`](https://github.com/dreamRs/billboarder) : https://dreamrs.github.io/tweets-transports/
* With HTML tags : https://dreamrs.github.io/shufflecards/playing-cards
* With [`flexdashboard`](https://rmarkdown.rstudio.com/flexdashboard/index.html) and [`highcharter`](http://jkunst.com/highcharter/index.html) : https://dreamrs.github.io/shufflecards/flexdashboard
* With [`ggplot2`](https://ggplot2.tidyverse.org/) : https://dreamrs.github.io/shufflecards/gapminder-md-ggplot2


### Shiny

You can run the playing cards example with:
```r
shufflecards::play()
```

With data from `gapminder` package and `ggplot2`:

![](https://raw.githubusercontent.com/dreamRs/shufflecards/master/man/figures/shufflecards-gapminder.gif)

Run this example with :

```r
run_example(example = "gapminder")
```


## Development

JavaScript sources are in `srcjs/` and bundled with [esbuild](https://esbuild.github.io/) into `inst/shufflecards/shufflecards.js`:

```sh
cd srcjs
npm install
npm run build   # build JavaScript assets
npm test        # browser tests (requires R and Chrome)
```


## Related package

* [trelliscopejs R Package](https://github.com/hafen/trelliscopejs) : Trelliscope is a scalable, flexible, interactive approach to visualizing data.

