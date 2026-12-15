test_that("error if breakpoint_options is not a list", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  expect_error(
    compute_breakpoints(data, "value", "not_a_list"),
    "named list"
  )
})

test_that("error if both n_portfolios and percentiles are provided", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  expect_error(
    compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, percentiles = c(0.5))
    ),
    "not both"
  )
})

test_that("error if neither n_portfolios nor percentiles are provided", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  expect_error(
    compute_breakpoints(data, "value", breakpoint_options()),
    "must provide"
  )
})

test_that("error if n_portfolios is 1 or less", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  expect_error(
    compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 1)),
  )
  expect_error(
    compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 0)),
  )
})

test_that("error if breakpoints_exchanges column is missing from data", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  expect_error(
    compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, breakpoints_exchanges = c("NYSE"))
    ),
    "exchange"
  )
})

test_that("returns n_portfolios + 1 breakpoints", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  for (n in c(2, 5, 10)) {
    bp <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = n)
    )
    expect_length(bp, n + 1)
  }
})

test_that("breakpoints are in ascending order", {
  data <- data.frame(id = 1:1000, value = rnorm(1000))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 5))
  expect_true(all(diff(bp) >= 0))
})

test_that("breakpoints are numeric", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 5))
  expect_type(bp, "double")
})

test_that("first breakpoint equals min, last approximately equals max", {
  data <- data.frame(id = 1:1000, value = seq_len(1000))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 5))
  expect_equal(bp[1], min(data$value))
  # Last breakpoint equals max
  expect_identical(bp[6], as.double(max(data$value)))
})

test_that("n_portfolios = 2 gives 3 breakpoints (min, median-ish, max)", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 2))
  expect_length(bp, 3)
})

test_that("percentiles produce correct number of breakpoints", {
  data <- data.frame(id = 1:1000, value = seq_len(1000))
  pcts <- c(0.2, 0.4, 0.6, 0.8)
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(percentiles = pcts)
  )
  # breakpoints = c(0, percentiles, 1) → length = length(percentiles) + 2
  expect_length(bp, length(pcts) + 2)
})

test_that("single percentile produces 3 breakpoints (median split)", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(percentiles = c(0.5))
  )
  expect_length(bp, 3)
})

test_that("percentile breakpoints are ascending", {
  set.seed(42)
  data <- data.frame(id = 1:500, value = rnorm(500))
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(percentiles = c(0.1, 0.3, 0.5, 0.7, 0.9))
  )
  expect_true(all(diff(bp) >= 0))
})

test_that(
  paste0(
    "n_portfolios = 5 & percentiles = c(0.2,0.4,0.6,0.8) give same breakpoints"
  ),
  {
    data <- data.frame(id = 1:1000, value = seq_len(1000))
    bp_n <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5)
    )
    bp_p <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(percentiles = c(0.2, 0.4, 0.6, 0.8))
    )
    expect_equal(bp_n, bp_p)
  }
)

test_that("n_portfolios = 10 & percentiles at deciles give same breakpoints", {
  set.seed(7)
  data <- data.frame(id = 1:5000, value = rnorm(5000))
  bp_n <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 10)
  )
  bp_p <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(percentiles = seq(0.1, 0.9, by = 0.1))
  )
  expect_equal(bp_n, bp_p)
})

test_that("breakpoints_exchanges filters data before computing breakpoints", {
  set.seed(1)
  data <- data.frame(
    id = 1:200,
    exchange = rep(c("NYSE", "NASDAQ"), each = 100),
    value = c(rnorm(100, mean = 10), rnorm(100, mean = 50))
  )

  bp_all <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5)
  )
  bp_nyse <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, breakpoints_exchanges = c("NYSE"))
  )

  # NYSE only has values around 10, so breakpoints should differ
  expect_false(isTRUE(all.equal(bp_all, bp_nyse)))
  # NYSE breakpoints should be clustered around 10
  expect_true(all(bp_nyse < 20))
})

test_that("multiple exchanges can be specified", {
  data <- data.frame(
    id = 1:300,
    exchange = rep(c("NYSE", "NASDAQ", "AMEX"), each = 100),
    value = c(1:100, 201:300, 401:500)
  )
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_exchanges = c("NYSE", "AMEX")
    )
  )
  # Breakpoints should span NYSE (1-100) and AMEX (401-500), not NASDAQ
  expect_equal(bp[1], 1)
  expect_true(bp[length(bp)] > 400)
})

test_that("custom exchange column name via data_options", {
  data <- data.frame(
    id = 1:100,
    exch = rep(c("NYSE", "NASDAQ"), each = 50),
    value = seq_len(100)
  )
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, breakpoints_exchanges = c("NYSE")),
    data_options = data_options(exchange = "exch")
  )
  # NYSE is rows 1-50, so breakpoints should be within [1, 50]
  expect_true(bp[1] >= 1)
  expect_true(bp[length(bp)] <= 50 + 1e-15)
})

test_that("error when custom exchange column doesn't exist", {
  data <- data.frame(id = 1:100, value = seq_len(100))
  expect_error(
    compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, breakpoints_exchanges = c("NYSE")),
      data_options = data_options(exchange = "nonexistent")
    ),
    "nonexistent"
  )
})

test_that("NULL data_options uses defaults without error", {
  data <- data.frame(id = 1:100, exchange = "NYSE", value = seq_len(100))
  expect_no_error(
    compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 5))
  )
})


test_that("a value on an interior breakpoint joins the portfolio above", {
  # assign_portfolio() uses findInterval(), which counts breakpoints <= value,
  # so a value lying exactly on an interior breakpoint joins the upper
  # portfolio. This pins down the tie behaviour that the previous test (which
  # compared a quantile to itself plus 1e-20) could not detect.
  data <- data.frame(id = 1:5, value = c(1, 2, 3, 4, 5))
  options <- breakpoint_options(n_portfolios = 2)

  breakpoints <- compute_breakpoints(data, "value", options)
  expect_equal(unname(breakpoints[2]), 3) # the single interior breakpoint

  portfolios <- assign_portfolio(data, "value", options)
  expect_identical(portfolios, c(1L, 1L, 2L, 2L, 2L))
  expect_identical(portfolios[data$value == 3], 2L)
})

test_that("breakpoints are not shifted by rounding in the probabilities", {
  # seq(0, 1, length.out = 11)[7] is 0.6000000000000001, which put the
  # breakpoint for x = 1:11 just above 7 and value 7 into portfolio 6 (#364).
  data <- data.frame(value = 1:11)
  options <- breakpoint_options(n_portfolios = 10)

  breakpoints <- compute_breakpoints(data, "value", options)
  expect_identical(breakpoints, as.double(1:11))

  expect_no_warning(
    portfolios <- assign_portfolio(data, "value", options)
  )
  expect_identical(portfolios, c(1:10, 10L))
})

test_that("a value of zero on a breakpoint joins the portfolio above", {
  data <- data.frame(value = -5:5)
  options <- breakpoint_options(n_portfolios = 10)

  expect_identical(
    assign_portfolio(data, "value", options),
    c(1:10, 10L)
  )
})

test_that("ties go up for common numbers of portfolios", {
  # For x = 1:n, the j-th interior breakpoint lies on the value
  # 1 + (n - 1) * j / k whenever that is an integer. That value must join
  # portfolio j + 1. These sizes failed with seq() probabilities (#364).
  for (n_portfolios in c(5L, 10L)) {
    for (n in c(1001L, 1006L, 1011L, 4991L)) {
      data <- data.frame(value = seq_len(n))
      options <- breakpoint_options(n_portfolios = n_portfolios)
      portfolios <- assign_portfolio(data, "value", options)
      j <- seq_len(n_portfolios - 1L)
      position <- 1 + (n - 1) * j / n_portfolios
      on_breakpoint <- position == round(position)
      expect_identical(
        portfolios[position[on_breakpoint]],
        j[on_breakpoint] + 1L
      )
    }
  }
})

test_that("smooth_bunching handles clustering on both edges", {
  # Many zeros and many max-values, some spread in between
  data <- data.frame(
    id = 1:500,
    value = c(rep(0, 200), seq(1, 99, length.out = 100), rep(100, 200))
  )
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, smooth_bunching = TRUE)
  )
  expect_length(bp, 6)
  # First breakpoint should be 0, last should be >= 100
  expect_equal(bp[1], 0)
  expect_true(bp[6] >= 100)
  # Interior breakpoints should be strictly between 0 and 100
  expect_true(all(bp[2:5] > 0))
  expect_true(all(bp[2:5] <= 100 + 1e-10))
})

test_that("smooth_bunching with both edges and percentiles emits warning", {
  data <- data.frame(
    id = 1:500,
    value = c(rep(0, 200), seq(1, 99, length.out = 100), rep(100, 200))
  )
  expect_warning(
    compute_breakpoints(
      data,
      "value",
      breakpoint_options(
        percentiles = c(0.2, 0.4, 0.6, 0.8),
        smooth_bunching = TRUE
      )
    ),
    "smooth_bunching"
  )
})

test_that("smooth_bunching handles clustering only on lower edge", {
  data <- data.frame(
    id = 1:500,
    value = c(rep(0, 200), seq(1, 100, length.out = 300))
  )
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, smooth_bunching = TRUE)
  )
  expect_length(bp, 6)
  expect_equal(bp[1], 0)
  # After smoothing, breakpoints 2+ should be > 0
  expect_true(all(bp[2:6] > 0))
})

test_that("lower edge bunching with percentiles emits warning", {
  data <- data.frame(
    id = 1:500,
    value = c(rep(0, 200), seq(1, 100, length.out = 300))
  )
  expect_warning(
    compute_breakpoints(
      data,
      "value",
      breakpoint_options(
        percentiles = c(0.2, 0.4, 0.6, 0.8),
        smooth_bunching = TRUE
      )
    ),
    "smooth_bunching"
  )
})

test_that("smooth_bunching handles clustering only on upper edge", {
  data <- data.frame(
    id = 1:500,
    value = c(seq(0, 99, length.out = 300), rep(100, 200))
  )
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, smooth_bunching = TRUE)
  )
  expect_length(bp, 6)
  expect_true(bp[6] >= 100)
  # Interior breakpoints should be < 100
  expect_true(all(bp[1:5] < 100))
})

test_that("upper edge bunching with percentiles emits warning", {
  data <- data.frame(
    id = 1:500,
    value = c(seq(0, 99, length.out = 300), rep(100, 200))
  )
  expect_warning(
    compute_breakpoints(
      data,
      "value",
      breakpoint_options(
        percentiles = c(0.2, 0.4, 0.6, 0.8),
        smooth_bunching = TRUE
      )
    ),
    "smooth_bunching"
  )
})

test_that("smooth_bunching keeps only clustered values in upper edge", {
  # The fixed 1e-15 step was lost in rounding above about 8, so the largest
  # non-clustered value joined the upper edge portfolio.
  options <- breakpoint_options(n_portfolios = 5, smooth_bunching = TRUE)
  for (scale in c(1, 100, 1e6)) {
    both_edges <- data.frame(
      value = scale *
        c(rep(0, 200), seq(0.01, 0.99, length.out = 100), rep(1, 200))
    )
    portfolios <- assign_portfolio(both_edges, "value", options)
    expect_true(all(both_edges$value[portfolios == 5L] == scale))
    expect_true(all(portfolios[both_edges$value == scale] == 5L))

    upper_edge <- data.frame(
      value = scale * c(seq(0, 0.99, length.out = 300), rep(1, 200))
    )
    portfolios <- assign_portfolio(upper_edge, "value", options)
    expect_true(all(upper_edge$value[portfolios == 5L] == scale))
    expect_true(all(portfolios[upper_edge$value == scale] == 5L))
  }
})

test_that("next_double_up returns a strictly larger value", {
  x <- c(-1e6, -8, -1, 0, 1e-300, 1, 8, 99, 1e6, 2^53)
  expect_true(all(vapply(x, next_double_up, numeric(1)) > x))
})

test_that("smooth_bunching = FALSE does not alter clustered breakpoints", {
  data <- data.frame(
    id = 1:500,
    value = c(rep(0, 200), seq(1, 99, length.out = 100), rep(100, 200))
  )
  bp_no_smooth <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, smooth_bunching = FALSE)
  )
  raw_q <- quantile(
    data$value,
    probs = (0:5) / 5,
    na.rm = TRUE,
    names = FALSE
  )
  # Without smoothing, breakpoints should just be raw quantiles
  expect_equal(bp_no_smooth[1], raw_q[1])
  for (i in 2:6) {
    expect_identical(bp_no_smooth[i], raw_q[i])
  }
})

test_that("smooth_bunching = NULL triggers error", {
  data <- data.frame(
    id = 1:500,
    value = c(rep(0, 200), seq(1, 99, length.out = 100), rep(100, 200))
  )
  expect_error(compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 5, smooth_bunching = NULL)
  ))
})


test_that(
  paste0(
    "smooth_bunching = TRUE with no clustering gives same result as FALSE"
  ),
  {
    data <- data.frame(id = 1:1000, value = seq_len(1000))
    bp_smooth <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, smooth_bunching = TRUE)
    )
    bp_plain <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, smooth_bunching = FALSE)
    )
    expect_equal(bp_smooth, bp_plain)
  }
)

test_that("NA values in sorting variable are ignored (na.rm = TRUE)", {
  data_clean <- data.frame(id = 1:100, value = seq_len(100))
  data_na <- data.frame(id = 1:120, value = c(seq_len(100), rep(NA, 20)))

  bp_clean <- compute_breakpoints(
    data_clean,
    "value",
    breakpoint_options(n_portfolios = 5)
  )
  bp_na <- compute_breakpoints(
    data_na,
    "value",
    breakpoint_options(n_portfolios = 5)
  )
  expect_equal(bp_clean, bp_na)
})


test_that("works with arbitrary column names", {
  data <- data.frame(company_id = 1:200, market_cap = runif(200, 1e6, 1e9))
  bp <- compute_breakpoints(
    data,
    "market_cap",
    breakpoint_options(n_portfolios = 5)
  )
  expect_length(bp, 6)
  expect_true(all(diff(bp) >= 0))
})

test_that("works with very small data (n = 2)", {
  data <- data.frame(id = 1:2, value = c(1, 10))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 2))
  expect_length(bp, 3)
  expect_equal(bp[1], 1)
})

test_that("works with n = 3 and 3 portfolios (one obs per portfolio)", {
  data <- data.frame(id = 1:3, value = c(1, 5, 10))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 3))
  expect_length(bp, 4)
})

test_that("non-uniform percentiles produce correct breakpoints", {
  data <- data.frame(id = 1:1000, value = seq_len(1000))
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(percentiles = c(0.1, 0.5, 0.9))
  )
  expect_length(bp, 5)
  # The 50th percentile breakpoint should be near 500
  expect_true(abs(bp[3] - 500) < 5)
})

test_that("100 portfolios work with sufficient data", {
  set.seed(99)
  data <- data.frame(id = 1:100000, value = rnorm(100000))
  bp <- compute_breakpoints(
    data,
    "value",
    breakpoint_options(n_portfolios = 100)
  )
  expect_length(bp, 101)
  expect_true(all(diff(bp) >= 0))
})

test_that("breakpoints produce valid portfolio assignments via findInterval", {
  set.seed(42)
  data <- data.frame(id = 1:1000, value = rnorm(1000))
  bp <- compute_breakpoints(data, "value", breakpoint_options(n_portfolios = 5))
  portfolios <- findInterval(data$value, bp, all.inside = TRUE)

  expect_true(all(portfolios >= 1 & portfolios <= 5))
  expect_equal(sort(unique(portfolios)), 1:5)
})

test_that(
  paste0(
    "exchange-filtered breakpoints still produce ",
    "valid assignments on full data"
  ),
  {
    set.seed(1)
    data <- data.frame(
      id = 1:500,
      exchange = rep(c("NYSE", "NASDAQ"), each = 250),
      value = rnorm(500)
    )
    bp <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, breakpoints_exchanges = c("NYSE"))
    )
    portfolios <- findInterval(data$value, bp, all.inside = TRUE)

    expect_true(all(portfolios >= 1 & portfolios <= 5))
    expect_length(portfolios, 500)
  }
)

test_that(
  paste0(
    "smooth bunching produces more distinct interior values than raw quantiles"
  ),
  {
    data <- data.frame(
      id = 1:1000,
      value = c(rep(0, 400), seq(1, 99, length.out = 200), rep(100, 400))
    )

    bp_smooth <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, smooth_bunching = TRUE)
    )
    bp_raw <- compute_breakpoints(
      data,
      "value",
      breakpoint_options(n_portfolios = 5, smooth_bunching = FALSE)
    )

    # Smoothed version should have more distinct breakpoint values
    n_distinct_smooth <- length(unique(round(bp_smooth, 10)))
    n_distinct_raw <- length(unique(round(bp_raw, 10)))
    expect_gte(n_distinct_smooth, n_distinct_raw)
  }
)

test_that("function is deterministic (same input → same output)", {
  set.seed(1)
  data <- data.frame(id = 1:500, value = rnorm(500))
  opts <- breakpoint_options(n_portfolios = 5)

  bp1 <- compute_breakpoints(data, "value", opts)
  bp2 <- compute_breakpoints(data, "value", opts)
  expect_identical(bp1, bp2)
})

test_that(
  paste0(
    "breakpoints_min_size_threshold with ",
    "breakpoints_exchanges filters small stocks"
  ),
  {
    set.seed(42)
    data <- data.frame(
      id = 1:200,
      exchange = rep(c("NYSE", "NASDAQ"), each = 100),
      mktcap_lag = c(1:100, 1:100),
      sorting_var = rnorm(200)
    )

    bp_no_filter <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(n_portfolios = 5, breakpoints_exchanges = "NYSE")
    )
    bp_with_filter <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(
        n_portfolios = 5,
        breakpoints_exchanges = "NYSE",
        breakpoints_min_size_threshold = 0.2
      )
    )

    expect_length(bp_with_filter, 6)
    expect_false(identical(bp_no_filter, bp_with_filter))
  }
)

test_that(
  paste0(
    "breakpoints_min_size_threshold without ",
    "breakpoints_exchanges uses full sample"
  ),
  {
    set.seed(42)
    data <- data.frame(
      id = 1:200,
      exchange = rep(c("NYSE", "NASDAQ"), each = 100),
      mktcap_lag = 1:200,
      sorting_var = rnorm(200)
    )

    bp_no_filter <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(n_portfolios = 5)
    )
    bp_with_filter <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(n_portfolios = 5, breakpoints_min_size_threshold = 0.2)
    )

    expect_length(bp_with_filter, 6)
    expect_false(identical(bp_no_filter, bp_with_filter))
  }
)

test_that(
  paste0(
    "breakpoints_min_size_threshold produces correct breakpoints"
  ),
  {
    set.seed(7)
    mktcap <- 1:100
    sorting_var <- rnorm(100)
    data <- data.frame(mktcap_lag = mktcap, sorting_var = sorting_var)

    # manual: min_mktcap = quantile(1:100, 0.2) = 20.8; keep stocks
    # with mktcap > 20.8
    min_mktcap <- quantile(mktcap, 0.2, na.rm = TRUE)
    above <- mktcap > min_mktcap
    expected <- unname(quantile(
      sorting_var[above],
      seq(0, 1, length.out = 6),
      na.rm = TRUE
    ))

    bp <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(n_portfolios = 5, breakpoints_min_size_threshold = 0.2)
    )

    expect_equal(bp, expected)
  }
)

test_that(
  paste0(
    "breakpoints_min_size_threshold excludes stocks ",
    "exactly at the minimum market cap (strict > not >=)"
  ),
  {
    # Construct data where one stock lands exactly at the quantile.
    # With mktcap = c(10, 20, 30, 40, 50) and threshold = 0.25:
    # quantile type 7: h = 1 + 0.25*4 = 2; min_mktcap = mktcap[2] = 20 (exact
    # integer index)
    mktcap <- c(10, 20, 30, 40, 50)
    sorting_var <- c(1.0, 2.0, 3.0, 4.0, 5.0)
    data <- data.frame(mktcap_lag = mktcap, sorting_var = sorting_var)

    min_mktcap <- quantile(mktcap, 0.25, na.rm = TRUE)
    # stocks with mktcap strictly > min_mktcap are included; the stock at
    # exactly min_mktcap is excluded
    above <- mktcap > min_mktcap
    expect_false(above[mktcap == min_mktcap]) # boundary stock excluded

    expected <- unname(quantile(
      sorting_var[above],
      seq(0, 1, length.out = 4),
      na.rm = TRUE
    ))
    bp <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(
        n_portfolios = 3,
        breakpoints_min_size_threshold = 0.25
      )
    )
    expect_equal(bp, expected)
  }
)

test_that(
  paste0(
    "breakpoints_min_size_threshold with NA mktcap values excludes NA rows"
  ),
  {
    data <- data.frame(
      mktcap_lag = c(NA, 10, 20, 30, 40, 50, 60, 70, 80, 90),
      sorting_var = c(99, 1, 2, 3, 4, 5, 6, 7, 8, 9)
    )

    bp <- compute_breakpoints(
      data,
      "sorting_var",
      breakpoint_options(
        n_portfolios = 3,
        breakpoints_min_size_threshold = 0.2
      )
    )

    # breakpoints must be finite numerics — no NAs
    expect_true(all(!is.na(bp)))
    expect_length(bp, 4)

    # manual: min_mktcap uses only non-NA mktcap values; row with mktcap=NA is
    # excluded
    min_mktcap <- quantile(
      c(10, 20, 30, 40, 50, 60, 70, 80, 90),
      0.2,
      na.rm = TRUE
    )
    above <- !is.na(data$mktcap_lag) & data$mktcap_lag > min_mktcap
    expected <- unname(quantile(
      data$sorting_var[above],
      seq(0, 1, length.out = 4),
      na.rm = TRUE
    ))
    expect_equal(bp, expected)
  }
)

test_that("breakpoints_min_size_threshold = NULL (default) has no effect", {
  set.seed(42)
  data <- data.frame(
    id = 1:100,
    exchange = rep("NYSE", 100),
    mktcap_lag = 1:100,
    sorting_var = rnorm(100)
  )

  bp_default <- compute_breakpoints(
    data,
    "sorting_var",
    breakpoint_options(n_portfolios = 5)
  )
  bp_explicit_null <- compute_breakpoints(
    data,
    "sorting_var",
    breakpoint_options(n_portfolios = 5, breakpoints_min_size_threshold = NULL)
  )

  expect_identical(bp_default, bp_explicit_null)
})

test_that(
  paste0(
    "breakpoints_min_size_threshold errors when ",
    "mktcap column is missing"
  ),
  {
    data <- data.frame(
      id = 1:100,
      sorting_var = rnorm(100)
    )

    expect_error(
      compute_breakpoints(
        data,
        "sorting_var",
        breakpoint_options(
          n_portfolios = 5,
          breakpoints_min_size_threshold = 0.2
        )
      ),
      "mktcap_lag"
    )
  }
)

test_that("breakpoints_min_size_threshold works with custom data_options", {
  set.seed(42)
  data <- data.frame(
    id = 1:100,
    listing = rep("NYSE", 100),
    mcap = 1:100,
    sorting_var = rnorm(100)
  )

  bp <- compute_breakpoints(
    data,
    "sorting_var",
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_exchanges = "NYSE",
      breakpoints_min_size_threshold = 0.2
    ),
    data_options = data_options(exchange = "listing", mktcap_lag = "mcap")
  )

  expect_length(bp, 6)
})

test_that("breakpoint_options validates breakpoints_min_size_threshold", {
  expect_error(
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_min_size_threshold = 0
    ),
    "breakpoints_min_size_threshold"
  )
  expect_error(
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_min_size_threshold = 1
    ),
    "breakpoints_min_size_threshold"
  )
  expect_error(
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_min_size_threshold = -0.1
    ),
    "breakpoints_min_size_threshold"
  )
  expect_error(
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_min_size_threshold = "abc"
    ),
    "breakpoints_min_size_threshold"
  )
  expect_error(
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_min_size_threshold = c(0.2, 0.3)
    ),
    "breakpoints_min_size_threshold"
  )
  expect_error(
    breakpoint_options(
      n_portfolios = 5,
      breakpoints_min_size_threshold = NA
    ),
    "breakpoints_min_size_threshold"
  )
})

# Standard data with exchange and mktcap_lag columns
df <- data.frame(
  x = 1:20,
  exchange = rep(c("NYSE", "NASDAQ"), 10),
  mktcap_lag = 1:20
)

# Data engineered to produce specific bunching patterns (25 rows each)
df_both <- data.frame(x = c(rep(0, 10), 1:5, rep(10, 10)))
df_lower <- data.frame(x = c(rep(0, 15), 1:10))
df_upper <- data.frame(x = c(1:10, rep(20, 15)))

test_that("non-list breakpoint_options raises an error", {
  expect_error(compute_breakpoints(df, "x", breakpoint_options = 5))
})

test_that("providing both n_portfolios and percentiles raises an error", {
  expect_error(
    compute_breakpoints(
      df,
      "x",
      list(n_portfolios = 4, percentiles = c(0.25, 0.75))
    )
  )
})

test_that("providing neither n_portfolios nor percentiles raises an error", {
  expect_error(compute_breakpoints(df, "x", list()))
})

test_that(
  paste0(
    "breakpoints_exchanges set but exchange column absent raises an error"
  ),
  {
    expect_error(
      compute_breakpoints(
        data.frame(x = 1:10),
        "x",
        list(n_portfolios = 3, breakpoints_exchanges = "NYSE")
      )
    )
  }
)

test_that(
  paste0(
    "breakpoints_min_size_threshold set but mktcap_lag column absent raises",
    "an error"
  ),
  {
    expect_error(
      compute_breakpoints(
        data.frame(x = 1:10),
        "x",
        list(n_portfolios = 3, breakpoints_min_size_threshold = 0.2)
      )
    )
  }
)

test_that("n_portfolios <= 1 raises an error", {
  expect_error(compute_breakpoints(df, "x", list(n_portfolios = 1)))
})

test_that("exchange filter leaving no rows warns and returns NA_real_", {
  expect_warning(
    result <- compute_breakpoints(
      df,
      "x",
      list(n_portfolios = 3, breakpoints_exchanges = "AMEX")
    )
  )
  expect_equal(result, NA_real_)
})

test_that("n_portfolios with no filters returns n + 1 breakpoints", {
  result <- compute_breakpoints(df, "x", list(n_portfolios = 4))
  expect_length(result, 5L)
})

test_that(
  paste0(
    "percentiles with exchange filter computes breakpoints on filtered data"
  ),
  {
    result <- compute_breakpoints(
      df,
      "x",
      list(percentiles = c(0.25, 0.5, 0.75), breakpoints_exchanges = "NYSE")
    )
    expect_length(result, 5L) # c(0, p1, p2, p3, 1) = 5 breakpoints
  }
)

test_that(
  paste0(
    "min_size_threshold with exchange filter uses exchange-filtered mktcap",
    "reference"
  ),
  {
    result <- compute_breakpoints(
      df,
      "x",
      list(
        n_portfolios = 3,
        breakpoints_exchanges = "NYSE",
        breakpoints_min_size_threshold = 0.2
      )
    )
    expect_length(result, 4L)
  }
)

test_that(
  paste0(
    "min_size_threshold without exchange filter uses full dataset as mktcap",
    "reference"
  ),
  {
    result <- compute_breakpoints(
      df,
      "x",
      list(n_portfolios = 3, breakpoints_min_size_threshold = 0.2)
    )
    expect_length(result, 4L)
  }
)

test_that(
  paste0(
    "smooth_bunching with both-edge bunching warns and recomputes inner",
    "breakpoints"
  ),
  {
    expect_warning(
      result <- compute_breakpoints(
        df_both,
        "x",
        list(percentiles = c(1 / 3, 2 / 3), smooth_bunching = TRUE)
      )
    )
    expect_length(result, 4L)
  }
)

test_that(
  paste0(
    "smooth_bunching with lower-edge bunching warns and recomputes upper",
    "breakpoints"
  ),
  {
    expect_warning(
      result <- compute_breakpoints(
        df_lower,
        "x",
        list(percentiles = c(1 / 3, 2 / 3), smooth_bunching = TRUE)
      )
    )
    expect_length(result, 4L)
  }
)

test_that(
  paste0(
    "smooth_bunching with upper-edge bunching warns and recomputes lower",
    "breakpoints"
  ),
  {
    expect_warning(
      result <- compute_breakpoints(
        df_upper,
        "x",
        list(percentiles = c(1 / 3, 2 / 3), smooth_bunching = TRUE)
      )
    )
    expect_length(result, 4L)
  }
)

test_that("an absolute min_mktcap matches filtering the data", {
  data <- tibble::tibble(
    x = as.numeric(1:100),
    mktcap_lag = as.numeric(100:1)
  )
  with_min_mktcap <- compute_breakpoints(
    data,
    "x",
    breakpoint_options(n_portfolios = 4, breakpoints_min_mktcap = 40)
  )
  filtered <- compute_breakpoints(
    data[data$mktcap_lag > 40, ],
    "x",
    breakpoint_options(n_portfolios = 4)
  )
  expect_equal(with_min_mktcap, filtered)
})
