test_that("externally scaled column groups keep comparable widths and nonzero radii", {
  data <- tibble(
    id = c("A", "B"),
    count_a = c(20, 40) / 100,
    count_b = c(40, 80) / 100,
    rate_a = c(0.4, 0.2),
    rate_b = c(0.05, 0.5)
  )
  columns <- tibble(
    id = names(data),
    group = c(NA, "Counts", "Counts", "Rates", "Rates"),
    geom = c("text", "bar", "bar", "circle", "circle"),
    legend = FALSE
  )
  plot <- suppressMessages(funky_heatmap(data, column_info = columns, scale_column = FALSE))
  layers <- plot$patches$plots[[1]]$layers
  bars <- Filter(function(layer) inherits(layer$geom, "GeomRect") &&
    "column_id" %in% names(layer$data), layers)[[1]]$data
  widths <- (bars$xmax - bars$xmin) / bars$xwidth
  expect_equal(widths[which(bars$column_id == "count_a")], data$count_a)
  expect_equal(widths[which(bars$column_id == "count_b")], data$count_b)

  circles <- Filter(function(layer) "r" %in% names(layer$data), layers)[[1]]$data
  smallest <- circles$r[circles$column_id == "rate_b" & circles$row_id == "A"]
  largest <- circles$r[circles$column_id == "rate_b" & circles$row_id == "B"]
  expect_gt(smallest, 0)
  expect_equal(smallest / largest, data$rate_b[1] / data$rate_b[2])
})
