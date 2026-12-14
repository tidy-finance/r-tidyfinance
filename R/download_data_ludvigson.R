#' Download and Process the Macro, Financial, and Real Uncertainty Indexes
#'
#' Downloads and processes the monthly macro, financial, and real uncertainty
#' indexes of Jurado, Ludvigson, and Ng (2015) and Ludvigson, Ma, and Ng
#' (2021) from Sydney Ludvigson's website (see `page_url`). The function
#' finds the link to the current ZIP file on the website, reads the three
#' Excel files in it, aligns the date to the beginning of the month, and
#' optionally filters the data based on a provided date range.
#'
#' The indexes measure uncertainty as the common volatility of the forecast
#' errors of many time series: macro uncertainty of the whole economy,
#' financial uncertainty of financial series such as returns and valuation
#' ratios, and real uncertainty of real series such as output, employment, and
#' consumption. The authors update them about twice a year, and the name of
#' the ZIP file changes with each update, so the function reads the link from
#' the website instead of a fixed address. The source files are Excel files,
#' so the function requires the \pkg{readxl} package.
#'
#' @param dataset The dataset to download. Currently only
#'   `"uncertainty_monthly"` (the default) is supported.
#' @param horizon The forecast horizon in months: `1` (the default), `3`, or
#'   `12`. Uncertainty over longer horizons is higher, so compare values only
#'   for the same horizon.
#' @param start_date Optional. A character string or Date object in
#'   "YYYY-MM-DD" format specifying the start date for the data. If not
#'   provided, the full dataset is returned.
#' @param end_date Optional. A character string or Date object in "YYYY-MM-DD"
#'   format specifying the end date for the data. If not provided, the full
#'   dataset is returned.
#' @param url Optional. The URL of the ZIP file with the data. If not
#'   provided, the link is read from `page_url`. Pass it if the website
#'   changes and the link cannot be found.
#' @param page_url The URL of the website that links to the ZIP file.
#'
#' @returns A tibble with the columns `date` (the beginning of the month),
#'   `unc_macro` (macro uncertainty), `unc_fin` (financial uncertainty), and
#'   `unc_real` (real uncertainty) for the chosen `horizon`. The data is
#'   filtered by the specified date range if `start_date` and `end_date` are
#'   provided.
#'
#' @references
#'   Jurado, K., Ludvigson, S. C., & Ng, S. (2015). Measuring uncertainty.
#'   *American Economic Review*, 105(3), 1177-1216.
#'   \doi{10.1257/aer.20131193}
#'
#'   Ludvigson, S. C., Ma, S., & Ng, S. (2021). Uncertainty and business
#'   cycles: Exogenous impulse or endogenous response? *American Economic
#'   Journal: Macroeconomics*, 13(4), 369-410. \doi{10.1257/mac.20190171}
#'
#' @family download functions
#' @export
#'
#' @examples
#' \donttest{
#'   download_data_ludvigson(start_date = "2020-01-01", end_date = "2020-12-31")
#'   download_data_ludvigson(horizon = 12)
#' }
download_data_ludvigson <- function(
  dataset = "uncertainty_monthly",
  horizon = 1,
  start_date = NULL,
  end_date = NULL,
  url = NULL,
  page_url = paste0(
    "https://www.sydneyludvigson.com/",
    "macro-and-financial-uncertainty-indexes"
  )
) {
  if (!identical(dataset, "uncertainty_monthly")) {
    cli::cli_abort(
      "{.arg dataset} must be {.str uncertainty_monthly}."
    )
  }
  if (
    !is.numeric(horizon) ||
      length(horizon) != 1 ||
      !horizon %in% c(1, 3, 12)
  ) {
    cli::cli_abort("{.arg horizon} must be 1, 3, or 12.")
  }

  rlang::check_installed(
    "readxl",
    reason = "to read the uncertainty Excel files."
  )

  dates <- validate_dates(start_date, end_date)
  start_date <- dates$start_date
  end_date <- dates$end_date

  if (is.null(url)) {
    page <- handle_download_error(
      read_ludvigson_page,
      page_url,
      fallback = NULL
    )
    if (is.null(page)) {
      cli::cli_inform("Returning an empty data set due to download failure.")
      return(tibble())
    }
    url <- find_ludvigson_zip_url(page, page_url)
  }

  raw_data <- handle_download_error(read_ludvigson_files, url, fallback = NULL)

  if (is.null(raw_data)) {
    cli::cli_inform("Returning an empty data set due to download failure.")
    return(tibble())
  }

  column <- paste0("h=", horizon)
  series <- c(unc_macro = "Macro", unc_fin = "Financial", unc_real = "Real")
  processed <- lapply(names(series), \(name) {
    data <- raw_data[[series[[name]]]]
    if (is.null(data) || !all(c("Date", column) %in% names(data))) {
      cli::cli_abort(c(
        "The uncertainty data has an unexpected layout.",
        "x" = paste(
          "Expected a file {.file {series[[name]]}Uncertainty...xlsx} with",
          "the columns {.val Date} and {.val {column}}."
        )
      ))
    }
    data |>
      filter(!is.na(.data$Date)) |>
      transmute(
        date = floor_date(as.Date(.data$Date), "month"),
        "{name}" := as.numeric(.data[[column]])
      )
  })

  processed_data <- Reduce(
    \(x, y) full_join(x, y, by = "date"),
    processed
  ) |>
    arrange(.data$date)

  if (!is.null(start_date) && !is.null(end_date)) {
    filtered_data <- processed_data |>
      filter(between(.data$date, start_date, end_date))

    if (nrow(filtered_data) == 0) {
      available_range <- range(processed_data$date)
      cli::cli_warn(c(
        paste0(
          "The requested date range lies outside the available ",
          "uncertainty data."
        ),
        "i" = paste0(
          "Available data range: ",
          available_range[1],
          " to ",
          available_range[2],
          "."
        )
      ))
    }

    processed_data <- filtered_data
  }

  processed_data
}

#' Download the Website That Links to the Uncertainty Data
#'
#' @param page_url The URL of the website.
#'
#' @returns The website as a character string.
#'
#' @keywords internal
#' @noRd
read_ludvigson_page <- function(page_url) {
  httr2::request(page_url) |>
    httr2::req_timeout(seconds = 60) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
}

#' Find the Link to the ZIP File of the Uncertainty Data
#'
#' @param page The website as a character string.
#' @param page_url The URL of the website, to resolve relative links.
#'
#' @returns The absolute URL of the ZIP file.
#'
#' @keywords internal
#' @noRd
find_ludvigson_zip_url <- function(page, page_url) {
  href <- regmatches(
    page,
    regexpr("href=\"[^\"]*MacroFinanceUncertainty[^\"]*\\.zip\"", page)
  )
  if (length(href) == 0) {
    cli::cli_abort(c(
      "Can't find the link to the uncertainty data on {.url {page_url}}.",
      "i" = paste(
        "Copy the link to the ZIP file from the website and pass it via",
        "{.arg url}."
      )
    ))
  }

  href <- sub("^href=\"(.*)\"$", "\\1", href)
  if (grepl("^https?://", href)) {
    href
  } else {
    origin <- sub("^(https?://[^/]+).*$", "\\1", page_url)
    paste0(origin, "/", sub("^/", "", href))
  }
}

#' Download and Read the Excel Files of the Uncertainty Data
#'
#' @param url The URL of the ZIP file.
#'
#' @returns A list with the first sheet of each Excel file, named after the
#'   start of the file name (`"Macro"`, `"Financial"`, `"Real"`).
#'
#' @keywords internal
#' @noRd
read_ludvigson_files <- function(url) {
  tmp <- tempfile(fileext = ".zip")
  dir <- tempfile()
  on.exit(unlink(c(tmp, dir), recursive = TRUE), add = TRUE)

  httr2::request(url) |>
    httr2::req_timeout(seconds = 60) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform(path = tmp)

  files <- unzip(tmp, exdir = dir)
  files <- files[grepl("Uncertainty.*\\.xlsx$", basename(files))]
  names(files) <- sub("Uncertainty.*$", "", basename(files))

  lapply(files, \(file) readxl::read_excel(file, sheet = 1))
}
