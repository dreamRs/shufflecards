
#' @title Add a card in a Shuffle grid
#'
#' @description Use in a \strong{Shiny} app to add card(s) to an existing Shuffle grid.
#'
#' @param shuffleId The id of the shuffle container.
#' @param card A \code{\link{shuffle_card}} to add.
#' @param where Where to add card : at the beginning or at the end. If the grid
#'  has been sorted (with \code{\link{arrange_cards}}), the last sort is re-applied
#'  after the card is added.
#' @param session The \code{session} object passed to function given to shinyServer.
#'
#' @return The ID of the card added (invisibly). If \code{card} has no ID, one is generated.
#'
#' @importFrom shiny insertUI getDefaultReactiveDomain
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(shufflecards)
#'   library(ggplot2)
#'
#'   ui <- fluidPage(
#'     tags$h2("Add cards to a Shuffle grid"),
#'     actionButton(inputId = "add", label = "Add a new card!"),
#'     actionButton(inputId = "arrange", label = "Arrange cards"),
#'     actionButton(inputId = "arrangedesc", label = "Arrange cards (desc)"),
#'     actionButton(inputId = "random", label = "Randomize cards"),
#'     shuffle_container(
#'       shuffleId = "grid",
#'       shuffle_card(
#'         id = "card1", number = 1,
#'         plotOutput(
#'           outputId = "plot1",
#'           width = "250px",
#'           height = "250px"
#'         )
#'       )
#'     )
#'   )
#'
#'   server <- function(input, output, session) {
#'
#'     # First plot
#'     output$plot1 <- renderPlot({
#'       ggplot() + geom_text(aes(1, 1, label = 1), size = 50)
#'     })
#'
#'     # counter of cards
#'     counter <- reactiveVal(1)
#'     # Update counter when button is clickeck
#'     observeEvent(input$add, {
#'       newValue <- counter() + 1
#'       counter(newValue)
#'     }, ignoreInit = TRUE)
#'
#'     # When counter change add a card
#'     observeEvent(counter(), {
#'       num <- counter()
#'       add_card(
#'         session = session,
#'         shuffleId = "grid",
#'         card = shuffle_card(
#'           id = paste0("card", num), number = num,
#'           plotOutput(outputId = paste("plot", num), width = "250px", height = "250px")
#'         )
#'       )
#'       output[[paste("plot", num)]] <- renderPlot({
#'         ggplot() + geom_text(aes(1, 1, label = num), size = 50)
#'       })
#'     }, ignoreInit = TRUE)
#'
#'
#'     # Arrange ----
#'     observeEvent(input$arrange, {
#'       arrange_cards("grid", "number")
#'     })
#'     observeEvent(input$arrangedesc, {
#'       arrange_cards("grid", "number", desc = TRUE)
#'     })
#'     observeEvent(input$random, {
#'       randomize_cards("grid")
#'     })
#'   }
#'
#'   shinyApp(ui, server)
#' }
add_card <- function(shuffleId, card, where = c("after", "before"), session = shiny::getDefaultReactiveDomain()) {
  check_id(shuffleId)
  where <- match.arg(where)
  card <- validate_card(card, shuffleId)
  cardId <- card$attribs$id
  if (is.null(cardId)) {
    cardId <- random_id(paste0(shuffleId, "-card"))
    card$attribs$id <- cardId
  }
  insertUI(
    session = session,
    immediate = TRUE,
    selector = paste0("#", shuffleId),
    ui = card,
    where = if (where == "after") "beforeEnd" else "afterBegin"
  )
  session$sendInputMessage(shuffleId, list(type = "add", id = cardId))
  invisible(cardId)
}



#' @title Remove a card in a Shuffle grid
#'
#' @description Use in a \strong{Shiny} app to remove a card from layout.
#'
#' @param shuffleId The id of the shuffle container.
#' @param cardId The id(s) of the card(s) to remove.
#' @param session The \code{session} object passed to function given to shinyServer.
#'
#' @return No value, a message is sent to the browser.
#'
#' @export
#'
#' @importFrom shiny getDefaultReactiveDomain
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(shufflecards)
#'
#'   ui <- fluidPage(
#'     tags$h2("Remove a card"),
#'     selectInput(
#'       inputId = "select",
#'       label = "Select card to remove",
#'       choices = paste0("card", 1:4)
#'     ),
#'     actionButton("remove", "Remove it!"),
#'     shuffle_container(
#'       shuffleId = "grid",
#'       shuffle_card(
#'         id = "card1",
#'         tags$div("My first card", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       ),
#'       shuffle_card(
#'         id = "card2",
#'         tags$div("Second one", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       ),
#'       shuffle_card(
#'         id = "card3",
#'         tags$div("Third one", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       ),
#'       shuffle_card(
#'         id = "card4",
#'         tags$div("Fourth one", style = "text-align: center; line-height: 200px"),
#'         style = "border: 2px solid red; border-radius: 5px;",
#'         width = "300px", # better with fixed width/height
#'         height = "200px"
#'       )
#'     )
#'   )
#'
#'   server <- function(input, output, session) {
#'     observeEvent(input$remove, {
#'       remove_card("grid", input$select)
#'     }, ignoreInit = TRUE)
#'   }
#'
#'   shinyApp(ui, server)
#' }
remove_card <- function(shuffleId, cardId, session = shiny::getDefaultReactiveDomain()) {
  check_id(shuffleId)
  session$sendInputMessage(shuffleId, list(
    type = "remove",
    id = I(as.character(cardId))
  ))
}
