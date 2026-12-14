data <- mtcars %>%
  rownames_to_column("id") %>%
  arrange(desc(mpg)) %>%
  head(20)

column_info <- tribble(
  ~id,     ~group,         ~name,                      ~geom,        ~palette,    ~options,
  "id",    NA,             "",                         "text",       NA,          list(hjust = 0, width = 6),
  "mpg",   "overall",      "Miles / gallon",           "bar",        "palette1",  list(width = 4, legend = FALSE),
  "cyl",   "overall",      "Number of cylinders",      "bar",        "palette2",  list(width = 4, legend = FALSE),
  "disp",  "group1",       "Displacement (cu.in.)",    "funkyrect",  "palette1",  lst(),
  "hp",    "group1",       "Gross horsepower",         "funkyrect",  "palette1",  lst(),
  "drat",  "group1",       "Rear axle ratio",          "funkyrect",  "palette1",  lst(),
  "wt",    "group1",       "Weight (1000 lbs)",        "funkyrect",  "palette1",  lst(),
  "qsec",  "group2",       "1/4 mile time",            "circle",     "palette2",  lst(),
  "vs",    "group2",       "Engine",                   "circle",     "palette2",  lst(),
  "am",    "group2",       "Transmission",             "circle",     "palette2",  lst(),
  "gear",  "group2",       "# Forward gears",          "circle",     "palette2",  lst(),
  "carb",  "group2",       "# Carburetors",            "circle",     "palette2",  lst()
)

row_info <- data %>% transmute(id, group = "test")
row_groups <- tibble(Group = "Test", group = "test")

column_groups <- tribble( # tribble_start
  ~Category,  ~group,         ~palette,
  "Overall",  "overall",      "overall",
  "Group 1",  "group1",       "palette1",
  "Group 2",  "group2",       "palette2"
) # tribble_end

palettes <- tribble(
  ~palette,             ~colours,
  "overall",            grDevices::colorRampPalette(rev(RColorBrewer::brewer.pal(9, "Greys")[-1]))(101),
  "palette1",           grDevices::colorRampPalette(rev(RColorBrewer::brewer.pal(9, "Blues") %>% c("#011636")))(101),
  "palette2",           grDevices::colorRampPalette(rev(RColorBrewer::brewer.pal(9, "Reds")[-8:-9]))(101)
)

test_that("rectangles use id_size to resize around the cell center", {
  data <- tibble(
    id = letters[1:4],
    scaled = c(.2, .4, .6, .8),
    full = scaled,
    relative_size = c(.25, .75, 1, NA_real_)
  )
  column_info <- tibble(
    id = c("scaled", "full"),
    geom = "rect",
    id_size = c("relative_size", NA_character_)
  )
  get_rect_data <- function(plot) {
    rect_layers <- Filter(function(layer) {
      inherits(layer$geom, "GeomRect") && "column_id" %in% names(layer$data)
    }, plot[[1L]]$layers)
    rect_layers[[1L]]$data
  }
  plot <- funky_heatmap(data, column_info = column_info, scale_column = FALSE)
  rect_data <- get_rect_data(plot)

  sized <- filter(rect_data, .data$column_id == "scaled")
  full <- filter(rect_data, .data$column_id == "full")
  expect_equal((sized$xmax - sized$xmin) / (full$xmax - full$xmin), data$relative_size)
  expect_equal((sized$ymax - sized$ymin) / (full$ymax - full$ymin), data$relative_size)
  expect_equal((sized$xmin[1:3] + sized$xmax[1:3]) / 2, sized$x[1:3])
  expect_equal((sized$ymin[1:3] + sized$ymax[1:3]) / 2, sized$y[1:3])
  expect_identical(sized$colour, full$colour)
  expect_equal(full$xmax - full$xmin, full$xwidth)

  scaled_data <- get_rect_data(funky_heatmap(data, column_info = column_info))
  scaled <- filter(scaled_data, .data$column_id == "scaled")
  expect_equal((scaled$xmax - scaled$xmin) / (full$xmax - full$xmin), c(0, 2 / 3, 1, NA))

  constant_data <- mutate(data, relative_size = c(.5, .5, .5, NA))
  constant <- get_rect_data(funky_heatmap(constant_data, column_info = column_info))
  constant <- filter(constant, .data$column_id == "scaled")
  expect_equal((constant$xmax - constant$xmin) / (full$xmax - full$xmin), c(1, 1, 1, NA))
})

test_that("simple funky_heatmap works", {
  g <- funky_heatmap(data)
  expect_true(ggplot2::is.ggplot(g))
  ggsave(nullfile(), g, device = "pdf")
})

test_that("more complex funky_heatmap works", {
  g <- funky_heatmap(
    data = data,
    column_info = column_info,
    column_groups = column_groups,
    row_info = row_info,
    row_groups = row_groups,
    palettes = palettes,
    position_args = position_arguments(expand_xmax = 4)
  )
  expect_true(ggplot2::is.ggplot(g))
  ggsave(nullfile(), g, device = "pdf")
})
