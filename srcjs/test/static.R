# Build static pages used by browser tests (srcjs/test/test-static.mjs)
pkgload::load_all(Sys.getenv("SHUFFLECARDS_PATH", "../.."), quiet = TRUE)
library(htmltools)
library(crosstalk)
out <- Sys.getenv("SC_OUT", "out")
dir.create(out, showWarnings = FALSE)

df <- data.frame(key = paste0("k", 1:6), val = c(5, 3, 6, 1, 4, 2), col = rep(c("red", "blue"), 3))
sd <- SharedData$new(df, key = ~key, group = "grp")

cards <- lapply(seq_len(nrow(df)), function(i) {
  shuffle_card(
    id = df$key[i], key = df$key[i], val = df$val[i],
    closable = i == 1,
    tags$div(df$key[i], style = "height: 40px"), width = "120px"
  )
})

# 1. htmlwidget + crosstalk + sort buttons + JS option
page1 <- tagList(
  filter_checkbox("col", "Color", sd, ~col, inline = TRUE),
  rmd_group_buttons(
    "wgrid", label = "Sort",
    arrange_button("asc", "val", id = "btn-asc"),
    arrange_button("desc", "val", desc = TRUE, id = "btn-desc"),
    arrange_button("random", "random", id = "btn-random")
  ),
  shuffle_widget(
    shuffleId = "wgrid", shared_data = sd, card_list = cards, no_card = "empty!",
    options = shuffle_options(gutter_width = I("function(w) { return 7; }"))
  ),
  # widget without explicit id: close button must work
  shuffle_widget(shuffle_card(id = "anon", closable = TRUE, tags$div("x", style = "height: 40px"), width = "100px"))
)
save_html(page1, file.path(out, "widget.html"), libdir = "lib")

# 2. static shuffle_container, bootstrap grid, hidden tab, sort buttons
bs_cards <- lapply(1:6, function(i) {
  shuffle_card(id = paste0("b", i), val = 7 - i, tags$div(i, style = "height: 40px; background: #eee"), width = 4)
})
page2 <- tagList(
  attachDependencies(tags$span(), crosstalk::crosstalkLibs()),
  shiny::bootstrapLib(),
  tags$div(
    class = "container",
    rmd_group_buttons("bsgrid", arrange_button("asc", "val", id = "bs-asc")),
    shuffle_container("bsgrid", card_list = bs_cards, use_bs_grid = TRUE),
    tags$button(id = "show", onclick = "document.getElementById('hidden-tab').style.display = 'block';", "show"),
    tags$div(
      id = "hidden-tab", style = "display: none;",
      shuffle_container("hgrid", card_list = lapply(1:4, function(i) {
        shuffle_card(id = paste0("h", i), tags$div(i, style = "height: 40px"), width = "100px")
      }))
    )
  )
)
save_html(page2, file.path(out, "container.html"), libdir = "lib")
cat("pages written\n")
