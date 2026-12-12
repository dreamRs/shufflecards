
# Version of the JavaScript/CSS assets in inst/shufflecards,
# must match inst/htmlwidgets/shuffle_widget.yaml.
shufflecards_assets_version <- "0.1.0"

#' @importFrom htmltools htmlDependency
shuffle_dependencies <- function() {
  htmlDependency(
    name = "shufflecards",
    version = shufflecards_assets_version,
    src = c(file = "shufflecards"),
    package = "shufflecards",
    script = "shufflecards.js",
    stylesheet = "shufflecards.css",
    all_files = FALSE
  )
}

#' @importFrom htmltools htmlDependency
playing_cards_dependencies <- function() {
  htmlDependency(
    name = "css-playing-cards",
    version = "2.0",
    src = c(file = "css-playing-cards"),
    package = "shufflecards",
    stylesheet = "cards.css",
    all_files = FALSE
  )
}
