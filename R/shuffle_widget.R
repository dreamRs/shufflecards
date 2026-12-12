
#' @title Htmlwidget for 'Shuffle.js'
#'
#' @description Create a grid layout in \strong{RMarkdown}.
#'  Arrange the grid with \code{\link{arrange_button}}s and filter it with crosstalk inputs.
#'
#' @param ... List of \code{shuffle_card}s to include.
#' @param card_list Alternative list of \code{shuffle_card}s to include.
#' @param shared_data A \code{crosstalk} \code{\link[crosstalk]{SharedData}} object
#'  where a row represent a \code{\link{shuffle_card}} and can be used for filter the grid.
#'  Cards must have a \code{key} argument matching the keys of the \code{SharedData} object
#'  (see example).
#' @param options Options for Shuffle, see \code{\link{shuffle_options}}.
#' @param no_card UI definition (or text) to display when all cards are filtered out.
#' @param use_bs_grid Allow to use Bootstrap grid system, e.g. same
#'  as in \code{\link[shiny]{column}}. If \code{TRUE}, you can use
#'  a width between 1 and 12 in \code{\link{shuffle_card}}.
#' @param width A numeric input in pixels.
#' @param height A numeric input in pixels.
#' @param shuffleId Use an explicit element ID for the widget.
#'  Needed to associate the widget to \code{\link{rmd_group_buttons}}.
#'
#' @return An \code{htmlwidget} object.
#'
#' @importFrom htmlwidgets createWidget sizingPolicy JS
#' @importFrom htmltools renderTags
#' @importFrom crosstalk is.SharedData crosstalkLibs
#'
#' @export
#'
#' @examples
#' library(crosstalk)
#'
#' deck <- expand.grid(
#'   suit = c("hearts", "spades", "diamonds", "clubs"),
#'   value = c("a", 2:10, "j", "q", "k"),
#'   stringsAsFactors = FALSE
#' )
#' deck$order <- rep(1:13, each = 4)
#' deck$key <- paste(deck$suit, deck$value, sep = "_")
#' shared_deck <- SharedData$new(deck, key = ~key)
#'
#' grid <- shuffle_widget(
#'   shuffleId = "deck",
#'   shared_data = shared_deck,
#'   no_card = "No card to display!",
#'   card_list = lapply(
#'     X = seq_len(nrow(deck)),
#'     FUN = function(i) {
#'       shuffle_card(
#'         key = deck$key[i], # to filter with crosstalk
#'         order = deck$order[i], # to sort
#'         playing_card(deck$suit[i], deck$value[i])
#'       )
#'     }
#'   )
#' )
#'
#' if (interactive()) {
#'   htmltools::browsable(htmltools::tagList(
#'     filter_checkbox("suit", "Suit:", shared_deck, ~suit, inline = TRUE),
#'     rmd_group_buttons(
#'       shuffleId = "deck",
#'       arrange_button("Sort by value", "order"),
#'       arrange_button("Random", "random")
#'     ),
#'     grid
#'   ))
#' }
shuffle_widget <- function(...,
                           card_list = NULL,
                           shared_data = NULL,
                           options = shuffle_options(),
                           no_card = NULL,
                           use_bs_grid = FALSE,
                           width = NULL,
                           height = NULL,
                           shuffleId = NULL) {

  if (!inherits(options, "shuffle.options"))
    stop("'options' must be generated with 'shuffle_options()'", call. = FALSE)
  if (is.null(shuffleId)) {
    shuffleId <- random_id("shufflewidget")
  } else {
    check_id(shuffleId)
  }
  dots <- split_dots(list(...))
  cards <- c(dots$unnamed, card_list)
  cards <- validate_cards(cards, shuffleId)

  opts <- options$options
  for (opt in options$eval) {
    opts[[opt]] <- JS(opts[[opt]])
  }
  if (length(opts) < 1)
    opts <- setNames(list(), character(0))

  rendered_tags <- renderTags(x = cards)
  rendered_nocard <- renderTags(x = no_card)
  deps <- c(rendered_tags$dependencies, rendered_nocard$dependencies)

  if (!is.null(shared_data) && is.SharedData(shared_data)) {
    group <- shared_data$groupName()
    deps <- c(deps, crosstalkLibs())
  } else {
    group <- NULL
  }

  x <- list(
    html = rendered_tags$html,
    options = opts,
    nocard = rendered_nocard$html,
    use_bs_grid = isTRUE(use_bs_grid),
    settings = list(
      crosstalk_group = group
    )
  )

  createWidget(
    name = "shuffle_widget",
    x = x,
    dependencies = deps,
    width = width,
    height = height,
    package = "shufflecards",
    elementId = shuffleId,
    sizingPolicy = sizingPolicy(
      defaultWidth = "95%",
      defaultHeight = "auto",
      viewer.defaultHeight = "100%",
      viewer.defaultWidth = "100%",
      knitr.figure = FALSE,
      viewer.suppress = TRUE,
      browser.external = TRUE,
      browser.fill = TRUE,
      padding = 10
    )
  )
}
