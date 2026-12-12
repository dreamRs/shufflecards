
dropNulls <- function(x) {
  x[!vapply(x, is.null, FUN.VALUE = logical(1))]
}

validate_card <- function(card, shuffleId = NULL) {
  if (!inherits(card, "shufflecard.tag")) {
    stop("Card element must be created with function `shuffle_card()`", call. = FALSE)
  }
  if (!is.null(shuffleId)) {
    card <- tagAppendAttributes(card, `data-shuffleId` = shuffleId)
  }
  card
}

validate_cards <- function(cards, shuffleId = NULL) {
  lapply(cards, validate_card, shuffleId = shuffleId)
}

check_id <- function(x, name = "shuffleId") {
  if (!(is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)))
    stop(sprintf("'%s' must be a non-empty character string.", name), call. = FALSE)
  invisible(x)
}

# Split '...' between unnamed elements (cards / children) and named ones (attributes)
split_dots <- function(args) {
  nargs <- names(args)
  if (is.null(nargs))
    nargs <- rep_len("", length(args))
  list(
    unnamed = args[!nzchar(nargs)],
    named = args[nzchar(nargs)]
  )
}

# Unique id that doesn't alter the user's random seed
random_id <- function(prefix = "shufflecards") {
  paste0(prefix, "-", basename(tempfile(pattern = "")))
}

snake_to_camel <- function(x) {
  gsub(pattern = "_([a-z])", replacement = "\\U\\1", x = x, perl = TRUE)
}

get_eval <- function(x) {
  x <- vapply(x, function(x) is.character(x) && inherits(x, "AsIs"), logical(1))
  names(x)[x]
}

# JSON safely embedded in a <script> tag
#' @importFrom jsonlite toJSON
#' @importFrom htmltools HTML
json_script <- function(x, ...) {
  json <- as.character(toJSON(x, ...))
  HTML(gsub("</", "<\\/", json, fixed = TRUE))
}
