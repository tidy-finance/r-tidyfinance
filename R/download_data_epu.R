#' Download and Process the Economic Policy Uncertainty Index
#'
#' Downloads and processes the monthly US Economic Policy Uncertainty (EPU)
#' index of Baker, Bloom, and Davis (2016) from
#' \href{https://www.policyuncertainty.com/us_monthly.html}{the website of
#' the authors}.
#' The function reads the source Excel file, builds a date at the beginning of
#' each month, renames the columns to the package conventions, sorts the data
#' by date, and optionally filters it based on a provided date range.
#'
#' The news-based index counts the articles in ten large US newspapers that
#' contain terms on the economy, policy, and uncertainty. It is normalized to
#' a mean of about 100 from 1985 to 2009. The source is an Excel file, so the
#' function requires the \pkg{readxl} package.
#'
#' @param dataset The dataset to download:
#'   \describe{
#'     \item{`"epu_monthly"`}{(the default) The news-based index from 1900,
#'       sheet `Main News Index`.}
#'     \item{`"epu_three_component_monthly"`}{The legacy three-component index
#'       from 1985 and its components, sheet `Legacy Three Component EPU`.}
#'   }
#' @param start_date Optional. A character string or Date object in
#'   "YYYY-MM-DD" format specifying the start date for the data. If not
#'   provided, the full dataset is returned.
#' @param end_date Optional. A character string or Date object in "YYYY-MM-DD"
#'   format specifying the end date for the data. If not provided, the full
#'   dataset is returned.
#' @param url The URL of the Excel file with the EPU data.
#'
#' @returns A tibble sorted by `date` (the beginning of the month). For
#'   `"epu_monthly"`, it has one more column, `epu` (the news-based index,
#'   `News_Based_Policy_Uncert_Index`). For `"epu_three_component_monthly"`,
#'   it has the columns `epu` (the three-component index,
#'   `Three_Component_Index`), `epu_news` (its news-based component),
#'   `fed_state_local_exp_disagreement` (disagreement among forecasters about
#'   federal, state, and local government purchases), `cpi_disagreement`
#'   (disagreement about inflation), and `tax_expiration` (the dollar value of
#'   expiring tax provisions). The data is filtered by the specified date
#'   range if `start_date` and `end_date` are provided.
#'
#' @references
#'   Baker, S. R., Bloom, N., & Davis, S. J. (2016). Measuring economic policy
#'   uncertainty. *Quarterly Journal of Economics*, 131(4), 1593-1636.
#'   \doi{10.1093/qje/qjw024}
#'
#' @family download functions
#' @export
#'
#' @examples
#' \donttest{
#'   download_data_epu(start_date = "2020-01-01", end_date = "2020-12-31")
#'   download_data_epu("epu_three_component_monthly")
#' }
download_data_epu <- function(
  dataset = "epu_monthly",
  start_date = NULL,
  end_date = NULL,
  url = paste0(
    "https://www.policyuncertainty.com/media/",
    "US_Policy_Uncertainty_Data.xlsx"
  )
) {
  sheets <- c(
    epu_monthly = "Main News Index",
    epu_three_component_monthly = "Legacy Three Component EPU"
  )
  columns <- list(
    epu_monthly = c(epu = "News_Based_Policy_Uncert_Index"),
    epu_three_component_monthly = c(
      epu = "Three_Component_Index",
      epu_news = "News_Based_Policy_Uncert_Index",
      fed_state_local_exp_disagreement = "FedStateLocal_Ex_disagreement",
      cpi_disagreement = "CPI_disagreement",
      tax_expiration = "Tax_expiration"
    )
  )

  if (
    !is.character(dataset) ||
      length(dataset) != 1 ||
      !dataset %in% names(sheets)
  ) {
    cli::cli_abort(
      "{.arg dataset} must be one of {.str {names(sheets)}}."
    )
  }

  rlang::check_installed(
    "readxl",
    reason = "to read the Economic Policy Uncertainty Excel file."
  )

  dates <- validate_dates(start_date, end_date)
  start_date <- dates$start_date
  end_date <- dates$end_date

  raw_data <- handle_download_error(
    read_epu_file,
    url,
    sheets[[dataset]],
    fallback = tibble()
  )

  if (nrow(raw_data) == 0) {
    cli::cli_inform("Returning an empty data set due to download failure.")
    return(raw_data)
  }

  value_columns <- columns[[dataset]]
  missing_columns <- setdiff(
    c("Year", "Month", value_columns),
    names(raw_data)
  )
  if (length(missing_columns) > 0) {
    cli::cli_abort(c(
      "The Economic Policy Uncertainty data has an unexpected layout.",
      "x" = "Missing columns: {.val {missing_columns}}."
    ))
  }

  # The last row of each sheet is a source note without a month.
  processed_data <- raw_data |>
    filter(!is.na(.data$Month)) |>
    mutate(
      date = make_date(as.integer(.data$Year), as.integer(.data$Month)),
      across(all_of(unname(value_columns)), as.numeric)
    ) |>
    select("date", all_of(value_columns)) |>
    arrange(.data$date)

  if (!is.null(start_date) && !is.null(end_date)) {
    filtered_data <- processed_data |>
      filter(between(.data$date, start_date, end_date))

    if (nrow(filtered_data) == 0) {
      available_range <- range(processed_data$date)
      cli::cli_warn(c(
        paste0(
          "The requested date range lies outside the available ",
          "Economic Policy Uncertainty data."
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

#' Download and Read a Sheet of the Economic Policy Uncertainty Excel File
#'
#' @param url The URL of the Excel file.
#' @param sheet The name of the sheet to read.
#'
#' @returns A tibble with the sheet.
#'
#' @keywords internal
#' @noRd
read_epu_file <- function(url, sheet) {
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)

  httr2::request(url) |>
    httr2::req_timeout(seconds = 60) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform(path = tmp)

  readxl::read_excel(tmp, sheet = sheet)
}
