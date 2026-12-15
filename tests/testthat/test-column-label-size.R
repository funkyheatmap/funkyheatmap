test_that("column label size affects headers only", {
  data <- tibble(id = c("First", "Second"), x = c(0.2, 0.8), y = c(0.8, 0.2))
  column_info <- tibble(
    id = c("id", "x", "y"),
    name = c("", "X", "Y"),
    geom = c("text", "rect", "rect"),
    group = c(NA, "measurements", "measurements"),
    palette = c(NA, "scores", "scores")
  )
  groups <- tibble(group = "measurements", title = "Measurements", palette = "scores")

  plot <- function(position_args) {
    funky_heatmap(
      data = data,
      column_info = column_info,
      column_groups = groups,
      palettes = list(scores = c("white", "black")),
      legends = list(list(palette = "scores", enabled = FALSE)),
      position_args = position_args
    )
  }
  label_sizes <- function(plot) {
    layers <- ggplot2::ggplot_build(plot)$data
    text <- Filter(function(layer) "label" %in% names(layer), layers)[[1L]]
    setNames(text$size, text$label)
  }

  default_args <- position_arguments()
  defaults <- label_sizes(plot(default_args))
  enlarged <- label_sizes(plot(position_arguments(col_label_size = 7)))
  headers <- defaults[names(defaults) %in% column_info$name]
  others <- !names(defaults) %in% names(headers)

  expect_setequal(names(headers), c("X", "Y"))
  expect_true(all(c("Measurements", "First", "Second") %in% names(defaults)[others]))
  expect_equal(unname(headers), rep(4, length(headers)))
  expect_equal(unname(enlarged[names(headers)]), rep(7, length(headers)))
  expect_equal(enlarged[others], defaults[others])

  default_args$col_label_size <- NULL
  expect_equal(label_sizes(plot(default_args)), defaults)
})


test_that("column label size requires a finite non-negative scalar", {
  for (size in list(-1, Inf, NA_real_, c(3, 4), "4", 4 + 1i)) {
    expect_error(position_arguments(col_label_size = size), "col_label_size")
  }
  expect_equal(position_arguments(col_label_size = 0)$col_label_size, 0)
})
