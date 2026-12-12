
# shuffle_card ----

test_that("'shuffle_card' works", {
  card <- shuffle_card(tags$div())

  expect_s3_class(card, "shufflecard.tag")
  expect_identical(card$attribs$class, "element-item")
  expect_identical(card$attribs$`data-groups`, jsonlite::toJSON(character(0)))
  expect_identical(card$attribs$`data-sc-isnum`, "[]")
})

test_that("'shuffle_card' use name args for data attributes", {
  card <- shuffle_card(argA = "A", tags$div(), arg1 = 1)

  expect_true("data-argA" %in% names(card$attribs))
  expect_true("data-arg1" %in% names(card$attribs))
  expect_identical(card$attribs$`data-argA`, "A")
  expect_identical(card$attribs$`data-arg1`, 1)
  expect_identical(card$attribs$`data-sc-isnum`, "[\"arg1\"]")
})

test_that("'shuffle_card' drops missing values and converts factors", {
  card <- shuffle_card(a = NA, b = factor("x"), c = 2)
  expect_false("data-a" %in% names(card$attribs))
  expect_identical(card$attribs$`data-b`, "x")
  expect_identical(card$attribs$`data-sc-isnum`, "[\"c\"]")
})

test_that("'shuffle_card' respect id", {
  card <- shuffle_card(id = "ID", tags$div())
  expect_identical(card$attribs$id, "ID")
})

test_that("'shuffle_card' closable and bootstrap width", {
  card <- shuffle_card(tags$div(), closable = TRUE, width = 4)
  html <- as.character(card)
  expect_match(html, "sc-remove", fixed = TRUE)
  expect_match(html, "sc-closable", fixed = TRUE)
  expect_match(html, "col-sm-4", fixed = TRUE)
  expect_false(grepl("class=\"close", html, fixed = TRUE))

  card <- shuffle_card(tags$div(), width = "300px")
  expect_match(as.character(card), "width: 300px;", fixed = TRUE)
})


# shuffle_options ----

test_that("'shuffle_options' works", {
  opts <- shuffle_options()

  expect_s3_class(opts, "shuffle.options")
  expect_length(opts, 2)
})

test_that("'shuffle_options' return not-null args", {
  opts <- shuffle_options(is_centered = TRUE, roundTransforms = TRUE)
  expect_length(opts$options, 2)
})

test_that("'shuffle_options' respect AsIs", {
  opts <- shuffle_options(column_width = I("function() {}"), myTest = I("test"))

  expect_length(opts$eval, 2)
  expect_true(all(opts$eval %in% names(opts$options)))
})

test_that("'shuffle_options' return custom args as camelCase", {
  opts <- shuffle_options(my_custom_arg = 4)
  expect_identical(names(opts$options), "myCustomArg")
})

test_that("'shuffle_options' validates filter_mode and warns for removed options", {
  expect_identical(shuffle_options(filter_mode = "all")$options$filterMode, "all")
  expect_error(shuffle_options(filter_mode = "none"))
  expect_warning(opts <- shuffle_options(delimeter = ","), "no longer exist")
  expect_length(opts$options, 0)
})



# shuffle_container ----

test_that("'shuffle_container' works", {
  container <- shuffle_container(shuffleId = "grid")
  deps <- htmltools::htmlDependencies(container[[1]])

  expect_s3_class(container, "shiny.tag.list")
  expect_identical(container[[1]]$attribs$class, "shuffle-container")
  expect_identical(container[[1]]$attribs$id, "grid")
  expect_true(length(deps) > 0)
  expect_identical(deps[[1]]$name, "shufflecards")
  expect_error(shuffle_container(shuffleId = 1))
})

test_that("'shuffle_container' accept 'shufflecards'", {
  container <- shuffle_container(
    shuffleId = "grid",
    shuffle_card(tags$div()),
    shuffle_card(tags$div()),
    shuffle_card(tags$div())
  )
  html <- as.character(container)
  expect_equal(lengths(regmatches(html, gregexpr("data-shuffleId=\"grid\"", html))), 3)
})

test_that("'shuffle_container' rejects other tags", {
  expect_error(shuffle_container("grid", tags$div()))
})

test_that("'shuffle_container' append nodata tag", {
  container <- shuffle_container(
    shuffleId = "grid",
    no_card = "NOTHING"
  )
  expect_identical(container[[2]]$attribs$id, "grid-nodata")
  expect_identical(container[[2]]$children[[1]], "NOTHING")
})

test_that("'shuffle_container' with bootstrap grid has a sizer", {
  html <- as.character(shuffle_container(shuffleId = "grid", use_bs_grid = TRUE))
  expect_match(html, "id=\"grid-sizer\"", fixed = TRUE)
  expect_match(html, "shuffle-container row", fixed = TRUE)
  html <- as.character(shuffle_container(shuffleId = "grid"))
  expect_false(grepl("grid-sizer", html, fixed = TRUE))
})

test_that("'shuffle_container' escapes JavaScript options", {
  html <- as.character(shuffle_container(
    shuffleId = "grid",
    options = shuffle_options(column_width = I("function(w) {return w > 1 && w < 3 ? 1 : 2;}"))
  ))
  expect_match(html, "w > 1 && w < 3", fixed = TRUE)
  expect_match(html, "data-eval=\"[&quot;columnWidth&quot;]\"", fixed = TRUE)
})


# make_data_attr ----

test_that("make_data_attr works", {
  res <- make_data_attr(list(
    letter = "A",
    value = 1
  ))

  expect_length(res, 3)
  expect_named(res, c("data-letter", "data-value", "data-sc-isnum"))

  expect_warning(make_data_attr(list("value gch" = 1)), "special characters")
  expect_warning(make_data_attr(list(value = 1:2)), "length one")
})
