# Fake Shiny session recording messages
fake_session <- function() {
  session <- as.environment(list(
    ns = identity,
    inputMessages = list(),
    insertUI = list()
  ))
  session$sendInputMessage <- function(inputId, message) {
    session$lastInputMessage <- list(id = inputId, message = message)
    session$inputMessages <- c(session$inputMessages, list(session$lastInputMessage))
  }
  session$sendInsertUI <- function(selector, multiple, where, content) {
    session$insertUI <- c(session$insertUI, list(list(selector = selector, where = where, content = content)))
  }
  session$onFlushed <- function(callback, once = TRUE) callback()
  session
}

# Message as it would be serialized by Shiny
to_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
}
