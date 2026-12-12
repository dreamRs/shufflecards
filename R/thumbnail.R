
#' Thumbnail
#'
#' A simple thumbnail (image, title and description) to use in a \code{\link{shuffle_card}}.
#'
#' @param title Title of the thumbnail.
#' @param media A HTML tag img for displaying an image.
#' @param content Description to be placed in the thumbnail.
#' @param href URL to redirect when media or title is clicked.
#' @param height Height of the thumbnail.
#'
#' @return A \code{shiny.tag} object.
#'
#' @export
#'
#' @importFrom htmltools tags validateCssUnit attachDependencies
#'
#' @examples
#' thumbnail(
#'   title = "R logo",
#'   media = htmltools::tags$img(src = "https://www.r-project.org/logo/Rlogo.svg"),
#'   content = "The R logo.",
#'   href = "https://www.r-project.org/"
#' )
thumbnail <- function(title, media, content, href = NULL, height = NULL) {
  tag <- tags$div(
    class = "sc-thumbnail",
    style = if (!is.null(height))
      paste0("height: ", validateCssUnit(height), ";"),
    tags$a(
      href = href, target = if (!is.null(href)) "_blank",
      tags$div(class = "sc-item-image", media)
    ),
    tags$h4(
      class = "sc-thumbnail-title",
      tags$b(tags$a(title, href = href, target = if (!is.null(href)) "_blank"))
    ),
    tags$div(class = "sc-thumbnail-content", content)
  )
  attachDependencies(tag, shuffle_dependencies())
}
