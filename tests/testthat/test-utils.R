
test_that("validate_card works", {
  expect_silent(validate_card(shuffle_card()))
  expect_error(validate_card(tags$div()))
  card <- validate_card(shuffle_card(), "grid")
  expect_identical(card$attribs$`data-shuffleId`, "grid")
})

test_that("validate_cards works", {
  expect_silent(validate_cards(tagList(shuffle_card(), shuffle_card())))
  expect_error(validate_cards(tagList(tags$div(), tags$div())))
})

test_that("snake_to_camel works", {
  expect_identical(snake_to_camel("var_name"), "varName")
})

test_that("get_eval works", {
  evals <- get_eval(list(noneval = 1, eval = I("a")))
  expect_identical(evals, "eval")
})

test_that("random_id doesn't change the random seed", {
  set.seed(42)
  seed <- .Random.seed
  random_id()
  expect_identical(seed, .Random.seed)
  expect_false(identical(random_id(), random_id()))
})

test_that("json_script escapes closing tags", {
  expect_false(grepl("</script>", json_script("</script>", auto_unbox = TRUE), fixed = TRUE))
})
