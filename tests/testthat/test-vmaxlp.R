test_that("vmaxlp handles tibble, grouped_df, and data.table inputs identically to data.frame", {
  data(turtle)
  data(turtle2)

  for (df in list(turtle, turtle2)) {
    capture.output({
      expected_ml <- suppressMessages(vmaxlp(df, qi = 4, nloc = 5, method = "ML", prob = 0.99))
      expected_sample <- suppressMessages(vmaxlp(df, qi = 4, nloc = 5, method = "sample", prob = 0.99))
    })

    tbl <- dplyr::as_tibble(df)
    gtbl <- dplyr::group_by(tbl, id)
    dt <- data.table::as.data.table(df)

    for (input in list(tbl, gtbl, dt)) {
      capture.output({
        expect_no_warning(
          res_ml <- suppressMessages(vmaxlp(input, qi = 4, nloc = 5, method = "ML", prob = 0.99))
        )
        expect_equal(res_ml, expected_ml)

        expect_no_warning(
          res_sample <- suppressMessages(vmaxlp(input, qi = 4, nloc = 5, method = "sample", prob = 0.99))
        )
        expect_equal(res_sample, expected_sample)
      })
    }
  }
})

test_that("vmaxlp handles tibble input when an id has fewer than 8 locations", {
  data(turtle)
  short_id <- turtle[turtle$id == unique(turtle$id)[1], ][1:5, ]
  short_id$id <- "short_track"
  combined_df <- rbind(short_id, turtle)
  combined_tbl <- dplyr::as_tibble(combined_df)

  capture.output({
    expected <- suppressMessages(vmaxlp(combined_df, qi = 4, nloc = 5, method = "ML", prob = 0.99))
    expect_no_warning(
      actual <- suppressMessages(vmaxlp(combined_tbl, qi = 4, nloc = 5, method = "ML", prob = 0.99))
    )
  })
  expect_equal(actual, expected)
})

test_that("vmaxlp handles NA inner angles without error", {
  data(turtle)
  d <- turtle[1:40, ]
  d[10, c("lat", "lon")] <- d[9, c("lat", "lon")]

  capture.output(
    expect_no_error(
      res <- suppressMessages(vmaxlp(d, conditional = TRUE, step.time = 0))
    )
  )
  expect_true(is.na(res) || is.numeric(res))
})
