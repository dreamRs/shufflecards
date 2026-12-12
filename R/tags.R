

#' @title Create a Shuffle container
#'
#' @description Use this function inside the UI of a \strong{Shiny} application to define a Shuffle layout.
#'
#' @param shuffleId Shuffle's id.
#' @param ... List of \code{shuffle_card}s to include.
#' @param card_list Alternative list of \code{shuffle_card}s to include.
#' @param options Options for Shuffle, see \code{\link{shuffle_options}}.
#' @param no_card UI definition (or text) to display when all cards are filtered out.
#' @param use_bs_grid Allow to use Bootstrap grid system, e.g. same
#'  as in \code{\link[shiny]{column}}. If \code{TRUE}, you can use
#'  a width between 1 and 12 in \code{\link{shuffle_card}}.
#' @param width The width of the container, e.g. \code{'400px'},
#'  or \code{'100\%'}; see \code{\link[htmltools]{validateCssUnit}}.
#'
#' @return A \code{shiny.tag.list} containing the grid and the element displayed when no card is visible.
#'  In \strong{Shiny}, the grid is also an input: \code{input$<shuffleId>} is a list with
#'  \code{visibleItems} (number of visible cards), \code{lastSort}, \code{lastFilter} and \code{items}
#'  (one element per card with its \code{id} and whether it \code{isVisible}).
#'
#' @export
#'
#' @importFrom htmltools tags tagList attachDependencies tagAppendAttributes validateCssUnit
#' @importFrom jsonlite toJSON
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(shufflecards)
#'
#'   ui <- fluidPage(
#'     tags$h2("Create a responsive grid of cards"),
#'     shuffle_container(
#'       shuffleId = "grid",
#'       width = "650px",
#'       shuffle_card(
#'         tags$div("My first card", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       ),
#'       shuffle_card(
#'         tags$div("Second one", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       ),
#'       shuffle_card(
#'         tags$div("Third one", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       ),
#'       shuffle_card(
#'         tags$div("Fourth one", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       )
#'     )
#'   )
#'
#'   server <- function(input, output, session) {
#'
#'   }
#'
#'   shinyApp(ui, server)
#' }
shuffle_container <- function(shuffleId, ...,
                              card_list = NULL,
                              options = shuffle_options(),
                              no_card = NULL,
                              use_bs_grid = FALSE,
                              width = NULL) {
  check_id(shuffleId)
  if (!inherits(options, "shuffle.options"))
    stop("'options' must be generated with 'shuffle_options()'", call. = FALSE)
  dots <- split_dots(list(...))
  cards <- c(dots$unnamed, card_list)
  cards <- validate_cards(cards, shuffleId)
  shuffleTag <- tags$div(
    id = shuffleId,
    class = "shuffle-container",
    class = if (isTRUE(use_bs_grid)) "row",
    `data-shufflecards` = NA,
    style = if (!is.null(width))
      paste0("width: ", validateCssUnit(width), ";"),
    tagList(cards),
    if (isTRUE(use_bs_grid)) {
      tags$div(id = paste0(shuffleId, "-sizer"), class = "sc-sizer col-sm-1")
    },
    tags$script(
      type = "application/json",
      `data-for` = shuffleId,
      `data-eval` = toJSON(options$eval),
      json_script(options$options, auto_unbox = TRUE, json_verbatim = TRUE)
    )
  )
  if (length(dots$named) > 0)
    shuffleTag <- do.call(tagAppendAttributes, c(list(tag = shuffleTag), dots$named))
  tagList(
    attachDependencies(shuffleTag, shuffle_dependencies()),
    tags$div(
      no_card,
      id = paste0(shuffleId, "-nodata"),
      style = "display: none;",
      class = "shuffle-nodata"
    )
  )
}


#' Options for Shuffle
#'
#' @param is_centered Attempt to center grid items in each row.
#' @param column_width A static number or function that returns a number which tells the plugin how wide the columns are (in pixels).
#'  If function use \code{I()} to treat as literal JavaScript.
#' @param gutter_width A static number or function that tells the plugin how wide the gutters between columns are (in pixels).
#'  If function use \code{I()} to treat as literal JavaScript.
#' @param speed Transition/animation speed (milliseconds).
#' @param easing CSS easing function to use, for example: \code{'ease'} or \code{'cubic-bezier(0.680, -0.550, 0.265, 1.550)'}.
#' @param filter_mode When filtering with several groups, \code{"any"} (default) shows cards
#'  belonging to at least one of the groups, \code{"all"} shows cards belonging to all of them.
#' @param ... Additional options (in snake case or camel case), see \url{https://shuffle.js.org/}.
#'
#' @export
#'
#' @return An object of class \code{shuffle.options}, to use in \code{\link{shuffle_container}} or \code{\link{shuffle_widget}}.
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(shufflecards)
#'   library(ggplot2)
#'
#'
#'   ui <- fluidPage(
#'     tags$h2("Responsive Shuffle Grid"),
#'     fluidRow(
#'       column(
#'         width = 12,
#'         shuffle_container(
#'           shuffleId = "grid",
#'           options = shuffle_options(
#'             is_centered = FALSE,
#'             column_width = I("function(containerWidth) {return 0.49 * containerWidth;}"),
#'             gutter_width = I("function(containerWidth) {return 0.01 * containerWidth;}")
#'           ),
#'           shuffle_card(
#'             plotOutput(outputId = "plot1"), width = "49%"
#'           ),
#'           shuffle_card(
#'             plotOutput(outputId = "plot2"), width = "49%"
#'           ),
#'           shuffle_card(
#'             plotOutput(outputId = "plot3"), width = "49%"
#'           )
#'         )
#'       )
#'     )
#'   )
#'
#'   server <- function(input, output, session) {
#'
#'     output$plot1 <- renderPlot({
#'       ggplot() + geom_text(aes(1, 1, label = 1), size = 50)
#'     })
#'     output$plot2 <- renderPlot({
#'       ggplot() + geom_text(aes(1, 1, label = 2), size = 50)
#'     })
#'     output$plot3 <- renderPlot({
#'       ggplot() + geom_text(aes(1, 1, label = 3), size = 50)
#'     })
#'
#'   }
#'
#'   shinyApp(ui, server)
#' }
shuffle_options <- function(is_centered = NULL,
                            column_width = NULL,
                            gutter_width = NULL,
                            speed = NULL,
                            easing = NULL,
                            filter_mode = NULL,
                            ...) {
  if (!is.null(filter_mode))
    filter_mode <- match.arg(filter_mode, c("any", "all"))
  opts <- list(
    is_centered = is_centered,
    column_width = column_width,
    gutter_width = gutter_width,
    speed = speed,
    easing = easing,
    filter_mode = filter_mode
  )
  opts <- c(opts, list(...))
  names(opts) <- snake_to_camel(names(opts))
  removed <- intersect(names(opts), c("delimeter", "throttle", "throttleTime"))
  if (length(removed) > 0) {
    warning(
      "shuffle_options: option(s) ", paste(sQuote(removed, FALSE), collapse = ", "),
      " no longer exist in Shuffle.js and will be ignored.",
      call. = FALSE
    )
    opts <- opts[setdiff(names(opts), removed)]
  }
  opts <- dropNulls(opts)
  res <- list(
    options = lapply(opts, function(x) {
      if (inherits(x, "AsIs")) {
        x <- as.character(x)
      }
      x
    }),
    eval = get_eval(opts)
  )
  class(res) <- c(class(res), "shuffle.options")
  res
}


#' @title Shuffle card element
#'
#' @description This function can be used in \strong{Shiny}
#'  applications and \strong{RMarkdown} documents to define cards inside a Shuffle layout.
#'
#' @param ... UI elements to include within the card. Named elements are stored
#'  as \code{data-*} attributes and can be used to sort (\code{\link{arrange_cards}})
#'  or filter (\code{\link{filter_cards}}) cards. Numeric values are sorted numerically,
#'  missing values are ignored (sorted last).
#' @param groups Character vector of groups used to filtering.
#' @param id Cards's id, can be useful to filter cards server-side.
#' @param title Optional title, it will be wrapped in a H3 tag and can be updated from the server.
#' @param border Logical, add borders to the card.
#' @param closable Logical, add a button to remove the card, can't be reversed!
#' @param class CSS class(es) to apply on the card.
#' @param style Inline CSS to apply on the card.
#' @param width,height The width / height of the container, e.g.
#'  \code{'400px'}, or \code{'100\%'}; see \code{\link[htmltools]{validateCssUnit}}.
#'  If \code{use_bs_grid} in \code{\link{shuffle_container}} is \code{TRUE},
#'  use a width between 1 and 12, like in \code{\link[shiny]{column}}.
#'
#' @return A \code{shiny.tag} object (a \code{div}) of class \code{shufflecard.tag}.
#'
#' @export
#'
#' @importFrom htmltools tag tagAppendAttributes validateCssUnit
#' @importFrom jsonlite toJSON
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(shufflecards)
#'
#'   ui <- fluidPage(
#'     tags$h2("Arrange & filter a responsive grid of cards"),
#'     fluidRow(
#'       column(
#'         width = 3,
#'         radioButtons(
#'           inputId = "arrange",
#'           label = "Arrange:",
#'           choices = c("number", "letter")
#'         ),
#'         checkboxGroupInput(
#'           inputId = "filter",
#'           label = "Filter:",
#'           choices = c("red", "blue"),
#'           selected = c("red", "blue")
#'         )
#'       ),
#'       column(
#'         width = 9,
#'         shuffle_container(
#'           shuffleId = "grid",
#'           no_card = "Nothing to display !",
#'           width = "650px",
#'           shuffle_card(
#'             num = 1, letter = "C", # for arrange
#'             groups = "red", # for filter
#'             tags$div("1 - C", style = "text-align: center; line-height: 200px"),
#'             style = "border: 3px solid red; border-radius: 5px;",
#'             width = "300px", # better with fixed width/height
#'             height = "200px"
#'           ),
#'           shuffle_card(
#'             num = 2, letter = "B", # for arrange
#'             groups = "blue", # for filter
#'             tags$div("2 - B", style = "text-align: center; line-height: 200px"),
#'             style = "border: 3px solid blue; border-radius: 5px;",
#'             width = "300px", # better with fixed width/height
#'             height = "200px"
#'           ),
#'           shuffle_card(
#'             num = 3, letter = "D", # for arrange
#'             groups = c("red", "blue"), # for filter
#'             tags$div("3 - D", style = "text-align: center; line-height: 200px"),
#'             style = "border: 3px solid; border-radius: 5px; border-color: red blue blue red;",
#'             width = "300px", # better with fixed width/height
#'             height = "200px"
#'           ),
#'           shuffle_card(
#'             num = 4, letter = "A", # for arrange
#'             groups = "red", # for filter
#'             tags$div("4 - A", style = "text-align: center; line-height: 200px"),
#'             style = "border: 3px solid red; border-radius: 5px;",
#'             width = "300px", # better with fixed width/height
#'             height = "200px"
#'           )
#'         )
#'       )
#'     )
#'   )
#'
#'   server <- function(input, output, session) {
#'
#'     observeEvent(input$arrange, {
#'       arrange_cards(session, "grid", by = input$arrange)
#'     }, ignoreInit = TRUE)
#'
#'     observeEvent(input$filter, {
#'       filter_cards_groups(session, "grid", groups = input$filter)
#'     }, ignoreInit = TRUE, ignoreNULL = FALSE)
#'
#'   }
#'
#'   shinyApp(ui, server)
#' }
shuffle_card <- function(...,
                         groups = NULL,
                         id = NULL,
                         title = NULL,
                         border = FALSE,
                         closable = FALSE,
                         class = NULL,
                         style = NULL,
                         width = NULL,
                         height = NULL) {
  dots <- split_dots(list(...))
  args <- c(dots$unnamed, make_data_attr(dots$named))
  if (!is.null(title)) {
    title <- list(tags$h4(title, class = "sc-title"))
  }
  closable <- isTRUE(closable)
  close_btn <- if (closable) {
    list(tags$button(type = "button", class = "sc-remove", `aria-label` = "Remove"))
  }
  bs_cols <- NULL
  if (!is.null(width)) {
    if (is.numeric(width) && width >= 1 && width <= 12) {
      bs_cols <- paste0("col-sm-", width)
      width <- NULL
    } else {
      width <- paste0("width: ", validateCssUnit(width), ";")
    }
  }
  tag_el <- tag("div", c(close_btn, title, args))
  tag_attributes <- dropNulls(list(
    id = id,
    class = class,
    class = "element-item",
    class = bs_cols,
    class = if (isTRUE(border)) "sc-border",
    class = if (closable && is.null(title)) "sc-closable",
    style = style,
    style = width,
    style = if (!is.null(height)) paste0("height: ", validateCssUnit(height), ";"),
    style = if (is.null(bs_cols)) "margin: 5px;",
    `data-groups` = toJSON(as.character(groups))
  ))
  tag_el <- do.call(tagAppendAttributes, c(list(tag = tag_el), tag_attributes))
  class(tag_el) <- c(class(tag_el), "shufflecard.tag")
  return(tag_el)
}


#' @importFrom jsonlite toJSON
make_data_attr <- function(attrs) {
  if (length(attrs) < 1)
    return(list(`data-sc-isnum` = "[]"))
  if (any(grepl(pattern = "[^[:alnum:]\\-_]", x = names(attrs)))) {
    warning("shuffle_card: You should avoid special characters in named arguments", call. = FALSE)
  }
  attrs <- lapply(
    X = attrs,
    FUN = function(x) {
      if (length(x) > 1) {
        warning("shuffle_card: Named elements in '...' must be of length one, keeping first one", call. = FALSE)
        x <- x[1]
      }
      if (length(x) < 1 || is.na(x))
        return(NULL)
      if (is.factor(x))
        x <- as.character(x)
      x
    }
  )
  attrs <- dropNulls(attrs)
  is_num <- vapply(attrs, is.numeric, logical(1))
  isnum_attr <- as.character(toJSON(as.character(names(attrs)[is_num])))
  names(attrs) <- paste0("data-", names(attrs))
  attrs[["data-sc-isnum"]] <- isnum_attr
  attrs
}
