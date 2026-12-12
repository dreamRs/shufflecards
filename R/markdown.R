
#' Group of buttons for \strong{RMarkdown} documents
#'
#' @param shuffleId The id of the shuffle container.
#' @param ... \code{\link{arrange_button}} buttons to include.
#' @param label Optional label to display above buttons.
#'
#' @return A \code{shiny.tag} object (a \code{div} containing the buttons).
#'
#' @export
#' @importFrom htmltools tagList tags
#'
#' @examples
#' rmd_group_buttons(
#'   shuffleId = "grid",
#'   label = "Sort cards:",
#'   arrange_button("Sort by value", by = "value"),
#'   arrange_button("Sort by value (decreasing)", by = "value", desc = TRUE),
#'   arrange_button("Random!", by = "random")
#' )
rmd_group_buttons <- function(shuffleId, ..., label = NULL) {
  check_id(shuffleId)
  tags$div(
    class = paste0("button-group sort-shuffle-btn-", shuffleId),
    `data-shuffle-target` = shuffleId,
    if (!is.null(label)) tagList(tags$label(label), tags$br()),
    ...,
    shuffle_dependencies()
  )
}


#' @title Buttons for \strong{RMarkdown} document
#'
#' @description Arrange a Shuffle grid in \strong{RMarkdown}.
#'
#' @param label The contents of the button.
#' @param by Key(s) defined in \code{shuffle_card} to sort elements,
#'  or \code{"random"} to randomize cards order.
#' @param desc Logical, set to \code{TRUE} to sort in decreasing order.
#' @param status Add a class to the buttons, you can use Bootstrap status like 'info',
#'  'primary', 'danger', 'warning' or 'success'. Or use an arbitrary strings to add a
#'  custom class, e.g. : with \code{status = 'myClass'}, buttons will have class \code{btn-myClass}.
#' @param icon An optional icon to appear on the button, e.g. created with \code{\link[shiny]{icon}}.
#' @param width The width of the input, e.g. \code{'400px'}, or \code{'100\%'}.
#' @param ... Named attributes to be applied to the button.
#'
#' @note Use \code{\link{rmd_group_buttons}} to position several buttons.
#'
#' @return A \code{shiny.tag} object (a \code{button}).
#'
#' @importFrom htmltools validateCssUnit tags
#' @importFrom jsonlite toJSON
#' @export
#'
#' @examples
#' arrange_button("Sort by value", by = "value")
#'
#' # sort with several keys
#' arrange_button("Sort by suit then value", by = c("suit", "value"))
arrange_button <- function(label, by, desc = FALSE, status = "default", icon = NULL, width = NULL, ...) {
  if (!is.character(by) || length(by) < 1)
    stop("'by' must be a character vector.", call. = FALSE)
  tags$button(
    style = if (!is.null(width))
      paste0("width: ", validateCssUnit(width), ";"),
    type = "button",
    class = "btn",
    class = paste0("btn-", status),
    # 'btn-default' doesn't exist anymore in Bootstrap >= 4
    class = if (identical(status, "default")) "btn-outline-secondary",
    `data-sort-by` = by[1],
    `data-sort-keys` = as.character(toJSON(as.character(by))),
    `data-sort-decreasing` = tolower(isTRUE(desc)),
    list(icon, label),
    ...
  )
}



#' @title Update Shuffle Layout in \strong{RMarkdown} document
#'
#' @description Force the layout of a grid to be re-computed when an element is clicked.
#'  Since \code{shufflecards} 0.1.0 grids are automatically updated when their size
#'  change (e.g. in hidden tab panels), so this function should rarely be needed.
#'
#' @param shuffleId The id of the shuffle container.
#' @param selector Selector to trigger update, typically a button,
#' you can use \href{https://selectorgadget.com/}{SelectorGadget} to find the proper selector.
#'
#' @return A \code{shiny.tag} object (a \code{script}).
#'
#' @export
#'
#' @importFrom htmltools tags HTML
#' @importFrom jsonlite toJSON
#'
#' @examples
#' md_shuffle_update("grid", "#tab-with-grid")
md_shuffle_update <- function(shuffleId, selector) {
  check_id(shuffleId)
  check_id(selector, "selector")
  tags$script(HTML(sprintf(
    paste(
      "document.addEventListener('click', function(e) {",
      "  if (e.target.closest && e.target.closest(%s)) {",
      "    setTimeout(function() {",
      "      var instance = window.ShuffleCards && window.ShuffleCards.get(%s);",
      "      if (instance) instance.update();",
      "    }, 300);",
      "  }",
      "});",
      sep = "\n"
    ),
    toJSON(selector, auto_unbox = TRUE),
    toJSON(shuffleId, auto_unbox = TRUE)
  )), shuffle_dependencies())
}




#' @title Convert a \code{ggplot2} object to \code{ggiraph::girafe}
#'
#' @description \code{\link{shuffle_widget}} generates HTML tags, to represent
#'  \code{ggplot2} objects you need to convert them.
#'  This is the purpose of this function, you can also use \code{ggiraph} or \code{plotly} directly.
#'
#' @param p A \code{ggplot2} object.
#' @param width Width, in numeric and pixels.
#' @param height Height, in numeric and pixels.
#' @param ... Arguments passed to \code{\link[ggiraph]{girafe}}.
#'
#' @return A \code{shiny.tag} object containing a \code{girafe} htmlwidget.
#'
#' @export
#'
#' @importFrom htmltools tags validateCssUnit
#'
#' @examplesIf requireNamespace("ggiraph", quietly = TRUE) && requireNamespace("ggplot2", quietly = TRUE)
#' library(ggplot2)
#' p <- ggplot(mtcars) + geom_point(aes(wt, mpg))
#' as_girafe(p, width = 300, height = 200)
as_girafe <- function(p, width = 400, height = 300, ...) {
  if (!requireNamespace("ggiraph", quietly = TRUE))
    stop("Package 'ggiraph' is required to use 'as_girafe()'.", call. = FALSE)
  if (!inherits(p, what = "ggplot")) {
    stop("'p' must be of class 'ggplot'", call. = FALSE)
  }
  if (!is.numeric(width) || !is.numeric(height)) {
    stop("'width' & 'height' must be numeric (in pixels)", call. = FALSE)
  }
  tags$div(
    style = paste0("width: ", validateCssUnit(width), ";"),
    style = paste0("height: ", validateCssUnit(height), ";"),
    ggiraph::girafe(ggobj = p, width_svg = width / 96, height_svg = height / 96, ...)
  )
}
