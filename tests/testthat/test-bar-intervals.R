test_that("bar intervals and estimates share the same scale", {
  data <- tibble(
    id = c("a", "b", "c"),
    score = c(2, 3, 4),
    estimate = c(10, 20, 15),
    lower = c(5, 17, NA_real_),
    upper = c(15, 25, 19)
  )
  column_info <- tibble(
    id = "score", id_size = "estimate", id_lower = "lower", id_upper = "upper",
    geom = "bar", name = "", width = 4, legend = FALSE, draw_outline = FALSE
  )

  legends <- list(list(palette = "numerical_palette", enabled = FALSE))
  plot <- funky_heatmap(data, column_info, legends = legends)
  intervals <- which(map_lgl(plot$layers, ~ inherits(.x$geom, "GeomErrorbar")))
  bars <- which(map_lgl(plot$layers, ~ inherits(.x$geom, "GeomRect") && "column_id" %in% names(.x$data)))
  expect_length(intervals, 1L)
  expect_length(bars, 1L)
  expect_gt(intervals, bars)

  layers <- ggplot_build(plot)$data
  bar_data <- layers[[bars]]
  interval_data <- layers[[intervals]]
  expect_equal(bar_data$xmax - bar_data$xmin, c(1, 3, 2))
  expect_equal(interval_data$xmin - bar_data$xmin[1], c(0, 2.4))
  expect_equal(interval_data$xmax - bar_data$xmin[1], c(2, 4))
  expect_equal(interval_data$y, (bar_data$ymin[1:2] + bar_data$ymax[1:2]) / 2)
  expect_equal(interval_data$ymax - interval_data$ymin, rep(0.3, 2))
})

test_that("unscaled right-aligned bars keep interval endpoints in the same direction", {
  data <- tibble(id = "a", estimate = 0.5, lower = 0.25, upper = 0.75)
  column_info <- tibble(
    id = "estimate", geom = "bar", name = "", width = 4,
    options = list(list(id_lower = "lower", id_upper = "upper", hjust = 1)),
    legend = FALSE, draw_outline = FALSE
  )

  legends <- list(list(palette = "numerical_palette", enabled = FALSE))
  plot <- funky_heatmap(data, column_info, legends = legends, scale_column = FALSE)
  layers <- ggplot_build(plot)$data
  interval <- layers[[which(map_lgl(plot$layers, ~ inherits(.x$geom, "GeomErrorbar")))]]
  bar <- layers[[which(map_lgl(plot$layers, ~ inherits(.x$geom, "GeomRect") && "column_id" %in% names(.x$data)))]]
  expect_equal(bar$xmax - interval$xmin, 3)
  expect_equal(bar$xmax - interval$xmax, 1)
  expect_equal((interval$xmax + interval$xmin) / 2, bar$xmin)
})

test_that("centered bar intervals remain finite across a very large domain", {
  data <- tibble(
    id = c("a", "b"), score = c(1, 2),
    estimate = c(-5e307, 5e307), lower = c(-1e308, 0), upper = c(0, 1e308)
  )
  column_info <- tibble(
    id = "score", id_size = "estimate", id_lower = "lower", id_upper = "upper",
    geom = "bar", name = "", width = 4, hjust = 0.5, draw_outline = FALSE
  )
  legends <- list(list(palette = "numerical_palette", enabled = FALSE))

  plot <- funky_heatmap(data, column_info, legends = legends)
  layers <- ggplot_build(plot)$data
  interval <- layers[[which(map_lgl(plot$layers, ~ inherits(.x$geom, "GeomErrorbar")))]]
  bar <- layers[[which(map_lgl(plot$layers, ~ inherits(.x$geom, "GeomRect") && "column_id" %in% names(.x$data)))]]
  anchor <- (bar$xmin + bar$xmax) / 2
  expect_equal(bar$xmax - bar$xmin, c(1, 3))
  expect_equal(interval$xmin - anchor, c(0, 1))
  expect_equal(interval$xmax - anchor, c(1, 2))

  no_bounds <- column_info[c("id", "id_size", "geom", "name", "width", "hjust", "draw_outline")]
  expect_no_warning(plain <- funky_heatmap(data, no_bounds, legends = legends))
  expect_false(any(map_lgl(plain$layers, ~ inherits(.x$geom, "GeomErrorbar"))))
})

test_that("bar intervals require numeric columns and ordered endpoints", {
  data <- tibble(id = "a", estimate = 0.5, lower = 0.25, upper = 0.75)
  column_info <- tibble(id = "estimate", geom = "bar", id_lower = "lower")
  expect_error(funky_heatmap(data, column_info), "both.*id_lower.*id_upper")

  column_info$id_upper <- "unknown"
  expect_error(funky_heatmap(data, column_info), "numeric.*columns")
  column_info$id_upper <- "upper"
  column_info$geom <- "circle"
  expect_error(funky_heatmap(data, column_info), "only.*bar")

  column_info$geom <- "bar"
  data$lower <- 0.9
  expect_error(funky_heatmap(data, column_info), "lower.*upper")
  data$lower <- -0.1
  expect_error(funky_heatmap(data, column_info, scale_column = FALSE), "\\[0, 1\\]")
})
