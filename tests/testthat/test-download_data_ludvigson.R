mock_ludvigson_sheet <- function(
  offset = 0,
  dates = c("1960-07-01", "1960-08-01")
) {
  n <- length(dates)
  tibble(
    Date = as.POSIXct(dates, tz = "UTC"),
    `h=1` = offset + seq(0.1, by = 0.1, length.out = n),
    `h=3` = offset + seq(0.2, by = 0.1, length.out = n),
    `h=12` = offset + seq(0.3, by = 0.1, length.out = n)
  )
}

mock_ludvigson_files <- function(...) {
  list(
    Macro = mock_ludvigson_sheet(0, ...),
    Financial = mock_ludvigson_sheet(1, ...),
    Real = mock_ludvigson_sheet(2, ...)
  )
}

no_dates <- function(start_date, end_date) {
  list(start_date = NULL, end_date = NULL)
}

mock_page <- paste0(
  "<p><a href=\"/s/MacroFinanceUncertainty_202608Update-3.zip\">HERE</a>",
  "<a href=\"/s/generate_svfdraws_svydraws.zip\">HERE</a></p>"
)

test_that("downloads and processes the uncertainty indexes", {
  captured <- NULL
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_page = function(page_url) mock_page,
    read_ludvigson_files = function(url) {
      captured <<- url
      mock_ludvigson_files()
    }
  )

  result <- download_data_ludvigson()

  expect_identical(
    captured,
    paste0(
      "https://www.sydneyludvigson.com/s/",
      "MacroFinanceUncertainty_202608Update-3.zip"
    )
  )
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("date", "unc_macro", "unc_fin", "unc_real"))
  expect_equal(result$date, ymd(c("1960-07-01", "1960-08-01")))
  expect_equal(result$unc_macro, c(0.1, 0.2))
  expect_equal(result$unc_fin, c(1.1, 1.2))
  expect_equal(result$unc_real, c(2.1, 2.2))
})

test_that("selects the forecast horizon", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_files = function(url) mock_ludvigson_files()
  )

  result <- download_data_ludvigson(
    horizon = 12,
    url = "https://example.com/x.zip"
  )

  expect_equal(result$unc_macro, c(0.3, 0.4))
  expect_equal(result$unc_real, c(2.3, 2.4))
})

test_that("a given url skips the website", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_page = function(page_url) stop("no request expected"),
    read_ludvigson_files = function(url) mock_ludvigson_files()
  )

  expect_no_error(download_data_ludvigson(url = "https://example.com/x.zip"))
})

test_that("filters rows when both dates are supplied", {
  local_mocked_bindings(
    validate_dates = function(start_date, end_date) {
      list(start_date = ymd("1960-08-01"), end_date = ymd("1960-08-31"))
    },
    read_ludvigson_files = function(url) mock_ludvigson_files()
  )

  result <- download_data_ludvigson(
    start_date = "1960-08-01",
    end_date = "1960-08-31",
    url = "https://example.com/x.zip"
  )

  expect_equal(result$date, ymd("1960-08-01"))
})

test_that("warns when the requested range is outside the available data", {
  local_mocked_bindings(
    validate_dates = function(start_date, end_date) {
      list(start_date = ymd("2100-01-01"), end_date = ymd("2100-12-31"))
    },
    read_ludvigson_files = function(url) mock_ludvigson_files()
  )

  expect_warning(
    result <- download_data_ludvigson(
      start_date = "2100-01-01",
      end_date = "2100-12-31",
      url = "https://example.com/x.zip"
    ),
    "outside the available"
  )

  expect_equal(nrow(result), 0)
})

test_that("drops rows without a date", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_files = function(url) {
      files <- mock_ludvigson_files()
      files$Macro$Date[2] <- NA
      files
    }
  )

  result <- download_data_ludvigson(url = "https://example.com/x.zip")

  # The other indexes still have the second month.
  expect_equal(result$unc_macro, c(0.1, NA))
  expect_equal(result$unc_fin, c(1.1, 1.2))
})

test_that("aborts when the source layout changes", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_files = function(url) {
      mock_ludvigson_files()[c("Macro", "Real")]
    }
  )
  expect_error(
    download_data_ludvigson(url = "https://example.com/x.zip"),
    "unexpected layout"
  )

  local_mocked_bindings(
    read_ludvigson_files = function(url) {
      files <- mock_ludvigson_files()
      files$Real <- dplyr::select(files$Real, -"h=1")
      files
    }
  )
  expect_error(
    download_data_ludvigson(url = "https://example.com/x.zip"),
    "unexpected layout"
  )
})

test_that("aborts on unsupported arguments", {
  expect_error(
    download_data_ludvigson(dataset = "uncertainty_daily"),
    "dataset"
  )
  expect_error(download_data_ludvigson(horizon = 6), "horizon")
  expect_error(download_data_ludvigson(horizon = "1"), "horizon")
  expect_error(download_data_ludvigson(horizon = c(1, 3)), "horizon")
})

test_that("aborts when the website has no link to the data", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_page = function(page_url) "<p>No data</p>"
  )

  expect_error(download_data_ludvigson(), "Can't find the link")
})

test_that("returns empty tibble after download failure", {
  local_mocked_bindings(
    validate_dates = no_dates,
    read_ludvigson_page = function(page_url) stop("HTTP 404")
  )
  expect_message(
    result <- download_data_ludvigson(),
    "Returning an empty data set due to download failure."
  )
  expect_equal(nrow(result), 0)

  local_mocked_bindings(
    read_ludvigson_files = function(url) stop("HTTP 404")
  )
  expect_message(
    result <- download_data_ludvigson(url = "https://example.com/x.zip"),
    "Returning an empty data set due to download failure."
  )
  expect_equal(nrow(result), 0)
})

test_that("find_ludvigson_zip_url resolves relative and absolute links", {
  page_url <- "https://example.com/uncertainty"

  expect_identical(
    find_ludvigson_zip_url(mock_page, page_url),
    "https://example.com/s/MacroFinanceUncertainty_202608Update-3.zip"
  )
  expect_identical(
    find_ludvigson_zip_url(
      "<a href=\"https://cdn.example.com/MacroFinanceUncertainty_1.zip\">",
      page_url
    ),
    "https://cdn.example.com/MacroFinanceUncertainty_1.zip"
  )
})

test_that("read_ludvigson_page returns the website", {
  local_mocked_bindings(
    req_perform = function(req, ...) {
      expect_identical(req$url, "https://example.com/uncertainty")
      "response"
    },
    resp_body_string = function(resp, ...) "<html></html>",
    .package = "httr2"
  )

  expect_identical(
    read_ludvigson_page("https://example.com/uncertainty"),
    "<html></html>"
  )
})

test_that("read_ludvigson_files reads the Excel files in the ZIP file", {
  source_dir <- withr::local_tempdir()
  for (name in c("Macro", "Financial", "Real")) {
    file <- paste0(name, "UncertaintyToCirculate.xlsx")
    writeLines("x", file.path(source_dir, file))
  }
  writeLines("x", file.path(source_dir, "readme.txt"))
  zip_file <- withr::local_tempfile(fileext = ".zip")
  withr::with_dir(
    source_dir,
    utils::zip(zip_file, list.files(), flags = "-q")
  )

  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      file.copy(zip_file, path, overwrite = TRUE)
      invisible(NULL)
    },
    .package = "httr2"
  )
  local_mocked_bindings(
    read_excel = function(path, sheet, ...) {
      expect_identical(sheet, 1)
      tibble(file = basename(path))
    },
    .package = "readxl"
  )

  result <- read_ludvigson_files("https://example.com/x.zip")

  expect_setequal(names(result), c("Macro", "Financial", "Real"))
  expect_identical(result$Real$file, "RealUncertaintyToCirculate.xlsx")
})
