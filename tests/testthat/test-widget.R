
test_that("shuffle_widget works", {
  w <- shuffle_widget(
    shuffle_card(tags$div(), closable = TRUE),
    shuffle_card(tags$div()),
    options = shuffle_options(column_width = I("function(w) {return w/2;}"), speed = 100)
  )
  expect_s3_class(w, "htmlwidget")
  # an id is always generated so that close buttons work
  expect_match(w$elementId, "^shufflewidget-")
  expect_match(w$x$html, paste0("data-shuffleId=\"", w$elementId, "\""), fixed = TRUE)
  # JS options are evaluated by htmlwidgets
  expect_s3_class(w$x$options$columnWidth, "JS_EVAL")
  expect_identical(w$x$options$speed, 100)
  expect_null(w$x$settings$crosstalk_group)
})

test_that("shuffle_widget with crosstalk", {
  df <- data.frame(key = c("a", "b"), x = 1:2)
  sd <- crosstalk::SharedData$new(df, key = ~key, group = "grp")
  w <- shuffle_widget(
    shuffleId = "grid",
    shared_data = sd,
    card_list = lapply(df$key, function(k) shuffle_card(key = k))
  )
  expect_identical(w$x$settings$crosstalk_group, "grp")
  expect_null(w$x$shared_data)
  expect_identical(w$elementId, "grid")
})

test_that("thumbnail and playing_card", {
  th <- thumbnail("title", tags$img(), "content", href = "https://example.com")
  expect_match(as.character(th), "sc-thumbnail", fixed = TRUE)
  card <- playing_card("hearts", "k")
  expect_match(as.character(card), "sc-pcard sc-pcard-hearts sc-pcard-k", fixed = TRUE)
  expect_error(playing_card("stars", "k"))
})
