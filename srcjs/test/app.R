# Shiny app used by browser tests (srcjs/test/test-shiny.mjs)
library(shiny)
pkgload::load_all(Sys.getenv("SHUFFLECARDS_PATH", "../.."), quiet = TRUE)

card <- function(i, ...) {
  shuffle_card(
    id = paste0("c", i),
    ...,
    tags$div(paste("card", i), style = "height: 50px;"),
    width = "100px"
  )
}

ui <- fluidPage(
  theme = if (identical(Sys.getenv("SC_BS"), "5")) bslib::bs_theme(version = 5),
  actionButton("sort1", "sort1"),
  actionButton("sort2", "sort2"),
  actionButton("sortmulti", "sortmulti"),
  actionButton("filter_none", "filter_none"),
  actionButton("filter_reset", "filter_reset"),
  actionButton("filter_a", "filter_a"),
  actionButton("filter_custom", "filter_custom"),
  actionButton("add", "add"),
  actionButton("remove", "remove"),
  actionButton("update", "update"),
  actionButton("modal", "modal"),
  shuffle_container(
    shuffleId = "grid1",
    no_card = "Nothing in grid1",
    card(1, val = 3, grp = "x", groups = "a"),
    card(2, val = 1, grp = "y", groups = "b"),
    card(3, val = 2, grp = "x", groups = c("a", "b"), closable = TRUE),
    card(4, groups = "b") # no named attribute
  ),
  shuffle_container(
    shuffleId = "grid2",
    card(21, val = 1),
    card(22, val = 2)
  ),
  verbatimTextOutput("state")
)

server <- function(input, output, session) {
  observeEvent(input$sort1, arrange_cards("grid1", "val"))
  observeEvent(input$sort2, arrange_cards("grid2", "val", desc = TRUE))
  observeEvent(input$sortmulti, arrange_cards("grid1", c("grp", "val"), desc = TRUE))
  observeEvent(input$filter_none, filter_cards_groups("grid1", character(0)))
  observeEvent(input$filter_reset, filter_cards_reset("grid1"))
  observeEvent(input$filter_a, filter_cards_groups("grid1", "a"))
  observeEvent(input$filter_custom, filter_cards("grid1", "id", c(c1 = TRUE, c2 = FALSE, c4 = TRUE)))
  observeEvent(input$add, {
    add_card("grid1", shuffle_card(val = 0, groups = "a", closable = TRUE, tags$div("added", textOutput("added_out"))))
    output$added_out <- renderText("rendered")
  })
  observeEvent(input$remove, remove_card("grid1", "c2"))
  observeEvent(input$update, update_card("grid1", "c4", val = 10, title = "Title 4", groups = "a"))
  observeEvent(input$modal, showModal(modalDialog("hello", easyClose = TRUE)))
  output$state <- renderPrint({
    str(list(g1 = input$grid1$visibleItems, g2 = input$grid2$visibleItems))
  })
}

shinyApp(ui, server)
