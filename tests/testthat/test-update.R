
session <- fake_session()

test_that("arrange_cards works", {
  arrange_cards(session = session, "grid", by = "value")

  expect_identical(session$lastInputMessage$id, "grid")
  msg <- session$lastInputMessage$message
  expect_identical(msg$type, "sort")
  expect_identical(to_json(msg$sortBy), "[\"value\"]")
  expect_identical(msg$decreasing, FALSE)
  expect_identical(msg$random, FALSE)

  arrange_cards(session = session, "grid", by = c("value2", "value3"), desc = TRUE)
  msg <- session$lastInputMessage$message
  expect_identical(to_json(msg$sortBy), "[\"value2\",\"value3\"]")
  expect_identical(msg$decreasing, TRUE)

  expect_error(arrange_cards(session = session, "grid", by = 1))
})

test_that("randomize_cards works", {
  randomize_cards(session = session, "grid")

  msg <- session$lastInputMessage$message
  expect_identical(msg$type, "sort")
  expect_null(msg$sortBy)
  expect_identical(msg$random, TRUE)
})

test_that("filter_cards_groups works", {
  filter_cards_groups(session = session, "grid", groups = "A")

  msg <- session$lastInputMessage$message
  expect_identical(msg$type, "filter-groups")
  # always an array, even with one group
  expect_identical(to_json(msg$groups), "[\"A\"]")

  filter_cards_groups(session = session, "grid", groups = c("A", "B"))
  expect_identical(to_json(session$lastInputMessage$message$groups), "[\"A\",\"B\"]")

  filter_cards_groups(session = session, "grid", groups = NULL)
  expect_identical(to_json(session$lastInputMessage$message$groups), "[]")

  filter_cards_reset(session = session, "grid")
  expect_identical(session$lastInputMessage$message$type, "filter-all")
})

test_that("filter_cards works", {
  filter_cards(session = session, "grid", by = "id", filters = list(a = TRUE, b = FALSE))

  msg <- session$lastInputMessage$message
  expect_identical(msg$type, "filter-custom")
  expect_identical(msg$filterBy, "id")

  # named list
  expect_length(msg$filterList, 2)
  expect_true(msg$filterList$a)
  expect_false(msg$filterList$b)

  # named logical vector
  filter_cards(session = session, "grid", by = "id", filters = c(a = TRUE, b = FALSE))
  msg <- session$lastInputMessage$message
  expect_identical(names(msg$filterList), c("a", "b"))
  expect_false(msg$filterList$b)

  # two-columns data.frame
  filter_cards(session = session, "grid", by = "id", filters = data.frame(var1 = c("a", "b"), var2 = c(TRUE, FALSE)))
  msg <- session$lastInputMessage$message
  expect_length(msg$filterList, 2)
  expect_true(msg$filterList$a)
  expect_false(msg$filterList$b)

  # one-column data.frame
  filter_cards(session = session, "grid", by = "id", filters = data.frame(var1 = c("a")))
  msg <- session$lastInputMessage$message
  expect_length(msg$filterList, 1)
  expect_true(msg$filterList$a)

  # character vector
  filter_cards(session = session, "grid", by = "id", filters = c("a"))
  expect_true(session$lastInputMessage$message$filterList$a)

  # empty vector -> empty object, hide everything
  filter_cards(session = session, "grid", by = "id", filters = character(0))
  expect_identical(to_json(session$lastInputMessage$message$filterList), "{}")

  # custom key
  filter_cards(session = session, "grid", by = "letter", filters = c("a"))
  expect_identical(session$lastInputMessage$message$filterBy, "data-letter")

  # Invalid format
  expect_error(filter_cards(session = session, "grid", by = "id", filters = data.frame(var2 = c(TRUE, FALSE), var1 = c("a", "b"))))
  expect_error(filter_cards(session = session, "grid", by = "id", filters = list(TRUE)))
  expect_warning(filter_cards(session = session, "grid", by = "id", filters = list(a = c(TRUE, TRUE))))
  expect_warning(filter_cards(session = session, "grid", by = "id", filters = list(a = NA)))
})

test_that("update_shuffle works", {
  update_shuffle(session = session, "grid")
  expect_identical(session$lastInputMessage$message$type, "update")
})

test_that("update_card works", {
  update_card(session = session, "grid", cardId = "A", value = 12)

  msg <- session$lastInputMessage$message
  expect_identical(msg$type, "update-card")
  expect_identical(msg$id, "A")
  expect_identical(msg$args, list(value = 12))
  expect_null(msg$title)
  expect_null(msg$groups)

  update_card(session = session, "grid", cardId = "A", title = "New title")
  msg <- session$lastInputMessage$message
  expect_null(msg$args)
  expect_identical(msg$title, "New title")

  update_card(session = session, "grid", cardId = "A", groups = "g1")
  expect_identical(to_json(session$lastInputMessage$message$groups), "[\"g1\"]")

  expect_error(update_card(session = session, "grid", cardId = "A", 12))
  expect_error(update_card(session = session, "grid", cardId = "A", value = 1:2))
})
