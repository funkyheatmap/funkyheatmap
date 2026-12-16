make_geom_data_processor <- function(
    data,
    column_pos,
    row_pos,
    scale_column,
    palettes) {
  function(geom_types, fun) {
    column_sels <-
      column_pos %>%
      filter(.data$geom %in% geom_types) %>%
      select(-"group", -"name", -"do_spacing") %>%
      rename(
        column_id = "id",
        column_color = "id_color",
        column_size = "id_size"
      ) %>%
      add_column_if_missing(
        label = NA_character_,
        scale = TRUE
      )

    if (nrow(column_sels) == 0) {
      # return a tibble with one row but no columns
      return(tibble(a = 1) %>% slice(integer()))
    }

    map_df(seq_len(nrow(column_sels)), function(ri) {
      # cat("Processing ", ri, "\n", sep = "")
      column_sel <-
        column_sels %>%
        slice(ri) %>%
        mutate(label = ifelse(
          is.na(.data$label),
          .data$column_id,
          .data$label
        ))

      row_sel <-
        row_pos %>%
        select(row_id = "id", "ysep", "y", "ymin", "ymax")

      data_sel <-
        data %>%
        select(
          row_id = "id",
          value = !!column_sel$column_id
        ) %>%
        mutate(
          column_id = column_sel$column_id
        )
      lower_column <- column_sel[["id_lower"]]
      if (!is.null(lower_column) && !is.na(lower_column)) {
        data_sel$interval_lower <- data[[lower_column]]
        data_sel$interval_upper <- data[[column_sel$id_upper]]
      }
      if (!is.na(column_sel$column_color)) {
        data_sel$color_value <- data[[column_sel$column_color]]
      } else {
        data_sel$color_value <- NA
      }
      if (!is.na(column_sel$column_size)) {
        data_sel$size_value <- data[[column_sel$column_size]]
      } else {
        data_sel$size_value <- NA
      }

      labelcolumn_sel <-
        column_sel %>%
        filter(!is.na(.data$label))

      if (nrow(labelcolumn_sel) > 0) {
        label_sel <-
          data %>%
          mutate(row_id = .data$id) %>%
          select("row_id", !!labelcolumn_sel$label) %>%
          gather("label_column", "label_value", -"row_id") %>%
          left_join(
            labelcolumn_sel %>% select(label_column = "label", "column_id"),
            by = "label_column"
          ) %>%
          select(-"label_column")
        data_sel <-
          left_join(data_sel, label_sel, by = c("row_id", "column_id"))
      }

      dat <-
        data_sel %>%
        left_join(column_sel, by = "column_id") %>%
        left_join(row_sel, by = "row_id")

      # Bar lengths and intervals must use the same scale.
      use_scale <- scale_column && column_sel$scale
      has_intervals <- FALSE
      if ("interval_lower" %in% names(dat)) {
        assert_that(
          all(is.na(dat$interval_lower) | is.finite(dat$interval_lower)),
          all(is.na(dat$interval_upper) | is.finite(dat$interval_upper)),
          all(is.na(dat$size_value) | is.finite(dat$size_value)),
          msg = "Bar interval endpoints and sizes must be finite or missing."
        )
        assert_that(
          !any(dat$interval_lower > dat$interval_upper, na.rm = TRUE),
          msg = "Bar interval lower endpoints must be at most their upper endpoints."
        )
        complete_interval <- !is.na(dat$interval_lower) & !is.na(dat$interval_upper) & !is.na(dat$size_value)
        dat$interval_lower[!complete_interval] <- NA_real_
        dat$interval_upper[!complete_interval] <- NA_real_
        has_intervals <- any(complete_interval)
        if (!use_scale) {
          assert_that(
            !any(dat$interval_lower < 0 | dat$interval_upper > 1, na.rm = TRUE),
            msg = "Unscaled bar interval endpoints must be in [0, 1]."
          )
        }
      }

      # scale data, if need be
      if (use_scale) {
        if (is.numeric(dat$value)) {
          dat$value <- scale_minmax(dat$value)
        }
        if (!is.null(dat$color_value) && is.numeric(dat$color_value) && !all(is.na(dat$color_value))) {
          dat$color_value <- scale_minmax(dat$color_value)
        }
        if (!has_intervals && !is.null(dat$size_value) && is.numeric(dat$size_value) && !all(is.na(dat$size_value))) {
          dat$size_value <- scale_minmax(dat$size_value)
        }
      }

      if (use_scale && has_intervals) {
        size_columns <- c("size_value", "interval_lower", "interval_upper")
        limits <- range(unlist(dat[size_columns]), na.rm = TRUE)
        width <- diff(limits)
        if (!is.finite(width)) {
          divisor <- max(abs(limits))
          dat[size_columns] <- lapply(dat[size_columns], function(value) value / divisor)
          limits <- limits / divisor
          width <- diff(limits)
        }
        if (width == 0) {
          width <- 1
        }
        dat[size_columns] <- lapply(dat[size_columns], function(value) (value - limits[1]) / width)
      }

      # apply function
      dat <- fun(dat)
      dat$value <- NULL # this column is no longer needed

      # determine colours
      if (!is.na(column_sel$palette)) {
        palette_sel <- palettes[[column_sel$palette]]

        col_value <-
          if (is.character(dat$color_value) | is.factor(dat$color_value)) {
            dat$color_value
          } else if (is.numeric(dat$color_value)) {
            round(dat$color_value * (length(palette_sel) - 1)) + 1
          } else {
            NA
          }

        dat <- dat %>% mutate(
          colour = ifelse(is.na(col_value), "#444444FF", palette_sel[col_value])
        )
      }

      dat
    })
  }
}
