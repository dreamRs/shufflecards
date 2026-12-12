
test_that("shuffle_dependencies works", {
  dep <- shuffle_dependencies()
  path <- system.file(dep$src$file, package = "shufflecards")
  expect_true(all(file.exists(file.path(path, dep$script))))
  expect_true(all(file.exists(file.path(path, dep$stylesheet))))
})

test_that("htmlwidget yaml uses the same dependency as shuffle_container", {
  yaml <- readLines(system.file("htmlwidgets/shuffle_widget.yaml", package = "shufflecards"))
  dep <- shuffle_dependencies()
  expect_true(any(grepl(paste0("name: ", dep$name), yaml, fixed = TRUE)))
  expect_true(any(grepl(paste0("version: ", dep$version), yaml, fixed = TRUE)))
})

test_that("playing_cards_dependencies works", {
  dep <- playing_cards_dependencies()
  path <- system.file(dep$src$file, package = "shufflecards")
  expect_true(all(file.exists(file.path(path, dep$stylesheet))))
})

test_that("use_polyfill is defunct", {
  expect_error(use_polyfill(), "removed")
})
