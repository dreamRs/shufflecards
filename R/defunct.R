
#' @title Defunct functions in shufflecards
#'
#' @description These functions are no longer available.
#'
#' \itemize{
#'   \item \code{use_polyfill()}: the \code{polyfill.io} CDN it relied on has been
#'   compromised (2024) and \code{Shuffle.js} no longer supports Internet Explorer.
#' }
#'
#' @return Nothing, an error is raised.
#'
#' @name shufflecards-defunct
#' @keywords internal
NULL

#' @rdname shufflecards-defunct
#' @export
use_polyfill <- function() {
  .Defunct(msg = paste(
    "'use_polyfill()' has been removed: the polyfill.io CDN it relied on",
    "has been compromised and Shuffle.js no longer supports Internet Explorer."
  ))
}
