mock_epu_news <- function() {
  # Newest month first, followed by the source note, as in the source.
  tibble(
    Year = c("1985", "1900", "Source: 'Measuring Economic Policy Uncertainty'"),
    Month = c(2, 1, NA),
    News_Based_Policy_Uncert_Index = c(78.3, 140.1, NA)
  )
}

mock_epu_three_component <- function() {
  tibble(
    Year = c("1985", "1985", "Source"),
    Month = c(1, 2, NA),
    Three_Component_Index = c(125, 99, NA),
    News_Based_Policy_Uncert_Index = c(104, 78.3, NA),
    FedStateLocal_Ex_disagreement = c(1, 2, NA),
    CPI_disagreement = c(3, 4, NA),
    Tax_expiration = c(5, 6, NA)
  )
}

no_dates <- function(start_date, end_date) {
  list(start_date = NULL, end_date = NULL)
}

test_that("downloads and processes the news-based index", {
  captured <- NULL
  local_mocked_bindings(
    validate_dates = no_dates,
    read_epu_file = function(url, sheet) {
      captured <<- sheet
      mock_epu_news()
    }
  )

  result <- download_data_epu()

  expect_identical(captured, "Main News Index")
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("date", "epu"))
  # The source note is dropped and the data is sorted by date.
  expect_equal(result$date, ymd(c("1900-01-01", "1985-02-01")))
  expect_equal(result$epu, c(140.1, 78.3))
})

test_that("downloads and processes the three-component index", {
  captured <- NULL
  local_mocked_bindings(
    validate_dates = no_dates,
    read_epu_file = function(url, sheet) {
      captured <<- sheet
      mock_epu_three_component()
    }
  )

  result <- download_data_epu("epu_three_component_monthly")

  expect_identical(captured, "Legacy Three Component EPU")
  expect_named(
    result,
    c(
      "date",
      "epu",
      "epu_news",
      "fed_state_local_exp_disagreement",
      "cpi_disagreement",
      "tax_expiration"
    )
  )
  expect_equal(result$date, ymd(c("1985-01-01", "1985-02-01")))
  expect_equal(result$epu, c(125, 99))
  expect_equal(result$tax_expiration, c(5, 6))
})

test_that("filters rows when both dates are supplied", {
  local_mocked_bindings(
    validate_dates = function(start_date, end_date) {
      list(start_date = ymd("1985-01-01"), end_date = ymd("1985-12-31"))
    },
    read_epu_file = function(url, sheet) mock_epu_news()
  )

  result <- download_data_epu(
    start_date = "1985-01-01",
    end_date = "1985-12-31"
  )

  expect_equal(result$date, ymd("1985-02-01"))
})

test_that("warns when the requested range is outside the available data", {
  local_mocked_bindings(
    validate_dates = function(start_date, end_date) {
      list(start_date = ymd("2100-01-01"), end_date = ymd("2100-12-31"))
    },
    read_epu_file = function(url, sheet) mock_epu_news()
  )

  expect_warning(
    result <- download_data_epu(
      start_date = "2100-01-01",
      end_date = "2100-12-31"
    ),
    "outside the available"
  )

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
})

test_that("aborts when the source layout changes", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_epu_file = function(url, sheet) {
      dplyr::select(mock_epu_news(), -"News_Based_Policy_Uncert_Index")
    }
  )

  expect_error(download_data_epu(), "Missing columns")
})

test_that("aborts on unsupported dataset", {
  expect_error(download_data_epu(dataset = "epu_daily"), "dataset")
  expect_error(download_data_epu(dataset = c("epu_monthly", "x")), "dataset")
  expect_error(download_data_epu(dataset = 1), "dataset")
})

test_that("returns empty tibble after download failure", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_epu_file = function(url, sheet) stop("HTTP 404")
  )

  expect_message(
    result <- download_data_epu(),
    "Returning an empty data set due to download failure."
  )

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
})

test_that("read_epu_file reads the requested sheet of the download", {
  captured <- list()
  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      captured$url <<- req$url
      captured$path <<- path
      invisible(NULL)
    },
    .package = "httr2"
  )
  local_mocked_bindings(
    read_excel = function(path, sheet, ...) {
      captured$sheet <<- sheet
      expect_identical(path, captured$path)
      mock_epu_news()
    },
    .package = "readxl"
  )

  result <- read_epu_file("https://example.com/EPU.xlsx", "Main News Index")

  expect_identical(captured$url, "https://example.com/EPU.xlsx")
  expect_match(captured$path, "\\.xlsx$")
  expect_identical(captured$sheet, "Main News Index")
  expect_equal(result, mock_epu_news())
})
