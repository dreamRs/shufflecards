
test_that("arrange_button works", {
  btn <- arrange_button(label = "Sort", by = "value")

  expect_s3_class(btn, "shiny.tag")
  expect_identical(btn$attribs$`data-sort-by`, "value")
  expect_identical(btn$attribs$`data-sort-keys`, "[\"value\"]")
  expect_identical(btn$attribs$`data-sort-decreasing`, "false")

  btn <- arrange_button(label = "Sort", by = c("a", "b"), desc = TRUE)
  expect_identical(btn$attribs$`data-sort-keys`, "[\"a\",\"b\"]")
  expect_identical(btn$attribs$`data-sort-decreasing`, "true")

  expect_error(arrange_button(label = "Sort", by = 1))
})

test_that("arrange_button keeps icon dependencies", {
  btn <- arrange_button(label = "Sort", by = "value", icon = shiny::icon("shuffle"))
  deps <- htmltools::findDependencies(btn)
  expect_true(length(deps) > 0)
})

test_that("rmd_group_buttons works", {
  expect_error(rmd_group_buttons(arrange_button(label = "Sort", by = "value")))

  btns <- rmd_group_buttons(
    shuffleId = "grid",
    label = "Click!",
    arrange_button(label = "Sort", by = "value"),
    arrange_button(label = "Sort", by = "value")
  )

  expect_s3_class(btns, "shiny.tag")
  expect_identical(btns$attribs$class, "button-group sort-shuffle-btn-grid")
  expect_identical(btns$attribs$`data-shuffle-target`, "grid")
})

test_that("md_shuffle_update works", {
  script <- md_shuffle_update("grid", "#tab")
  expect_s3_class(script, "shiny.tag")
  expect_match(as.character(script), "ShuffleCards.get(\"grid\")", fixed = TRUE)
})

test_that("as_girafe checks inputs", {
  skip_if_not_installed("ggiraph")
  skip_if_not_installed("ggplot2")
  expect_error(as_girafe(list()))
})
