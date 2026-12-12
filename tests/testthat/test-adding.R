
test_that("add_card inserts the card and sends its id", {
  session <- fake_session()
  id <- add_card(session = session, "grid", shuffle_card(id = "new", tags$div()))
  expect_identical(id, "new")
  expect_identical(session$lastInputMessage$message$type, "add")
  expect_identical(session$lastInputMessage$message$id, "new")
  expect_length(session$insertUI, 1)
  html <- session$insertUI[[1]]$content$html
  expect_match(html, "id=\"new\"", fixed = TRUE)
  expect_match(html, "data-shuffleId=\"grid\"", fixed = TRUE)
  expect_identical(session$insertUI[[1]]$where, "beforeEnd")
})

test_that("add_card generates an id for the inserted card", {
  session <- fake_session()
  id <- add_card(session = session, "grid", shuffle_card(tags$div()), where = "before")
  expect_match(id, "^grid-card-")
  expect_match(session$insertUI[[1]]$content$html, paste0("id=\"", id, "\""), fixed = TRUE)
  expect_identical(session$insertUI[[1]]$where, "afterBegin")
  expect_error(add_card(session = session, "grid", tags$div()))
})

test_that("remove_card works", {
  session <- fake_session()
  remove_card(session = session, "grid", "A")
  msg <- session$lastInputMessage$message
  expect_identical(msg$type, "remove")
  expect_identical(to_json(msg$id), "[\"A\"]")
  remove_card(session = session, "grid", c("A", "B"))
  expect_identical(to_json(session$lastInputMessage$message$id), "[\"A\",\"B\"]")
})
