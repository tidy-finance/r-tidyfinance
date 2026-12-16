#' Download Constituent Data
#'
#' Downloads and processes the constituent data for a specified financial
#' index. The data is fetched from a remote CSV file, filtered, and cleaned to
#' provide relevant information about constituents.
#'
#' @details
#' The function retrieves the URL of the CSV file for the specified index from
#' ETF sites, then sends an HTTP GET request to download the CSV file, and
#' processes the CSV file to extract equity constituents.
#'
#' The approach is inspired by `tidyquant::tq_index()`, which uses a different
#' wrapper around other ETFs.
#'
#' @param index A character string specifying the name of the financial index
#'   for which to download constituent data. The index must be one of the
#'   supported indexes listed by [list_supported_indexes()]. Optional when
#'   `path` is given.
#' @param path Optional. Path to a local iShares or BlackRock holdings CSV or
#'   iShares fund document (an Excel 2003 XML workbook), as saved from the
#'   fund's web page, to read instead of downloading. Use it as
#'   a fallback when the download fails. `index` is optional in this case; when
#'   given, entries whose name contains the index name are dropped.
#'
#' @returns A tibble with five columns:
#' \describe{
#'   \item{symbol}{The ticker symbol of the equity constituent.}
#'   \item{name}{The name of the equity constituent.}
#'   \item{location}{The location where the company is based. `NA` for
#'     the European iShares funds, whose fund documents do not state it.}
#'   \item{exchange}{The exchange where the equity is traded. For the
#'     European iShares funds, it is set from the index for indexes listed on
#'     one exchange and otherwise derived from the currency; it is `NA` where
#'     the currency, such as EUR, does not point to one exchange.}
#'   \item{currency}{The currency in which the equity is traded, derived
#'     from the exchange or, for the European iShares funds, as stated in the
#'     fund document.}
#' }
#' The tibble is filtered to exclude non-equity entries, blacklisted symbols,
#' empty names, entries containing "CASH", and, when `index` is given, entries
#' containing the index name.
#'
#' @family download functions
#' @export
#'
#' @examples
#' \donttest{
#'   download_data_constituents("S&P 500")
#' }
#' \dontrun{
#'   download_data_constituents(path = "IVV_holdings.csv")
#' }
#'
download_data_constituents <- function(index = NULL, path = NULL) {
  symbol_blacklist <- c("", "-", "USD", "GXU4", "EUR", "MARGIN_EUR", "MLIFT")

  if (is.null(index) && is.null(path)) {
    cli::cli_abort(
      paste(
        "Pass {.arg index} to download constituents or {.arg path} to read a",
        "holdings file, e.g.",
        "{.code download_data(\"Index Constituents\",",
        "path = \"holdings.csv\")}."
      )
    )
  }

  if (!is.null(path)) {
    raw <- readBin(path, "raw", file.size(path))
    text <- rawToChar(raw)
    if (validUTF8(text)) {
      Encoding(text) <- "UTF-8"
      text <- sub("^\ufeff", "", text)
    } else {
      text <- iconv(text, from = "latin1", to = "UTF-8")
    }
  } else {
    supported_indexes <- list_supported_indexes()

    if (!(index %in% supported_indexes$index)) {
      cli::cli_abort(
        paste(
          "The index '{index}' is not supported.",
          "Please use one of the supported indexes:",
          "{paste(supported_indexes$index, collapse = ', ')}"
        )
      )
    }

    url <- supported_indexes$url[supported_indexes$index == index]

    response <- handle_download_error(
      function() {
        httr2::request(url) |>
          httr2::req_error(is_error = \(resp) FALSE) |>
          httr2::req_perform()
      },
      fallback = NULL
    )

    if (is.null(response)) {
      return(NULL)
    }

    if (response$status_code != 200) {
      cli::cli_abort(
        c(
          "Failed to download data for index {.val {index}} from {.url {url}}.",
          "i" = paste(
            "The provider may have moved the file. As a fallback, download the",
            "holdings CSV from the fund's web page in your browser and pass it",
            "via {.arg path}, e.g.",
            "{.code download_data(\"Index Constituents\",",
            "path = \"holdings.csv\")}."
          )
        )
      )
    }

    text <- suppressWarnings(httr2::resp_body_string(response))
  }

  # iShares answers a moved or retired holdings link with a web page, not
  # an error, which would otherwise be parsed as a table.
  if (grepl("^\\s*<(!doctype html|html)", text, ignore.case = TRUE)) {
    if (is.null(path)) {
      cli::cli_abort(
        c(
          paste(
            "Got a web page instead of the holdings CSV for index",
            "{.val {index}} from {.url {url}}."
          ),
          "i" = paste(
            "iShares changed its website in December 2026 and no longer",
            "serves this file at that address. Download the holdings CSV",
            "from the fund's web page in your browser and pass it via",
            "{.arg path}, e.g.",
            "{.code download_data(\"Index Constituents\",",
            "path = \"holdings.csv\")}."
          )
        )
      )
    }
    cli::cli_abort("{.file {path}} is a web page, not a holdings CSV.")
  }

  # iShares' European funds are Excel 2003 XML workbooks (SpreadsheetML)
  # with the holdings in the sheet "Positionen".
  if (grepl("<ss:Workbook", text, fixed = TRUE)) {
    constituents_processed <- read_ishares_workbook(text, index)
  } else {
    # Find the header row instead of skipping a fixed number of rows.
    lines <- strsplit(text, "\r?\n")[[1]]
    start <- which(grepl("Anlageklasse|Asset Class", lines))[1]
    if (is.na(start)) {
      cli::cli_abort("Unknown column format in downloaded data.")
    }

    constituents_raw <- read.csv(
      text = lines[start:length(lines)],
      check.names = FALSE
    )

    if ("Anlageklasse" %in% colnames(constituents_raw)) {
      constituents_processed <- constituents_raw |>
        filter(.data$Anlageklasse == "Aktien") |>
        select(
          symbol = "Emittententicker",
          name = "Name",
          location = "Standort",
          exchange = "B\u00f6rse"
        )
    } else {
      # iShares' US files also list swaps and warrants with asset class
      # "Equity"; only their type tells them apart from the stocks.
      if ("Type" %in% colnames(constituents_raw)) {
        constituents_raw <- constituents_raw |>
          filter(.data$Type == "EQUITY")
      }
      constituents_processed <- constituents_raw |>
        filter(.data[["Asset Class"]] == "Equity") |>
        select(
          symbol = "Ticker",
          name = "Name",
          location = "Location",
          exchange = "Exchange"
        )
    }
  }

  constituents_processed <- constituents_processed |>
    mutate(symbol = trimws(.data$symbol)) |>
    filter(!.data$symbol %in% symbol_blacklist) |>
    filter(!grepl("CASH", .data$name))

  if (!is.null(index)) {
    constituents_processed <- constituents_processed |>
      filter(!grepl(tolower(index), tolower(.data$name))) |>
      filter(
        !grepl(tolower(gsub("\\s+", "", index)), tolower(.data$name))
      )
  }

  constituents_processed <- constituents_processed |>
    as_tibble() |>
    mutate(
      symbol = case_when(
        name == "NATIONAL BANK OF CANADA" ~ "NA",
        TRUE ~ .data$symbol
      ),
      symbol = gsub(" ", "-", .data$symbol),
      symbol = gsub("/", "-", .data$symbol)
    ) |>
    mutate(
      symbol = case_when(
        exchange %in%
          c("Xetra", "Deutsche B\u00f6rse AG", "Deutsche Boerse Xetra") ~
          paste0(.data$symbol, ".DE"),
        exchange == "Boerse Berlin" ~ paste0(.data$symbol, ".BE"),
        exchange == "Borsa Italiana" ~ paste0(.data$symbol, ".MI"),
        exchange == "Nyse Euronext - Euronext Paris" ~
          paste0(.data$symbol, ".PA"),
        exchange == "Euronext Amsterdam" ~ paste0(.data$symbol, ".AS"),
        exchange == "Nasdaq Omx Helsinki Ltd." ~ paste0(
          .data$symbol,
          ".HE"
        ),
        exchange == "Singapore Exchange" ~ paste0(.data$symbol, ".SI"),
        exchange == "Asx - All Markets" ~ paste0(.data$symbol, ".AX"),
        exchange == "London Stock Exchange" ~ paste0(
          .data$symbol,
          ".L"
        ),
        exchange == "SIX Swiss Exchange" ~ paste0(.data$symbol, ".SW"),
        exchange == "Tel Aviv Stock Exchange" ~ paste0(
          .data$symbol,
          ".TA"
        ),
        exchange == "Tokyo Stock Exchange" ~ paste0(
          .data$symbol,
          ".T"
        ),
        exchange %in%
          c(
            "Hong Kong Stock Exchange",
            "Hong Kong Exchanges And Clearing Ltd"
          ) ~
          paste0(
          .data$symbol,
          ".HK"
        ),
        exchange == "Toronto Stock Exchange" ~ paste0(
          .data$symbol,
          ".TO"
        ),
        exchange %in%
          c("Euronext Brussels", "Nyse Euronext - Euronext Brussels") ~
          paste0(.data$symbol, ".BR"),
        exchange %in%
          c("Euronext Lisbon", "Nyse Euronext - Euronext Lisbon") ~
          paste0(.data$symbol, ".LS"),
        exchange %in% c("Bovespa", "XBSP") ~ paste0(.data$symbol, ".SA"),
        exchange %in%
          c("Mexican Stock Exchange", "Bolsa Mexicana De Valores") ~
          paste0(
          .data$symbol,
          ".MX"
        ),
        exchange == "Stockholm Stock Exchange" ~ paste0(
          .data$symbol,
          ".ST"
        ),
        exchange == "Nasdaq Copenhagen" ~ paste0(.data$symbol, ".CO"),
        exchange == "Warsaw Stock Exchange" ~ paste0(.data$symbol, ".WA"),
        exchange %in% c("Oslo Stock Exchange", "Oslo Bors Asa") ~ paste0(
          .data$symbol,
          ".OL"
        ),
        exchange == "Johannesburg Stock Exchange" ~ paste0(
          .data$symbol,
          ".J"
        ),
        exchange %in%
          c("Korea Exchange", "Korea Exchange (Stock Market)") ~
          paste0(.data$symbol, ".KS"),
        exchange == "Shanghai Stock Exchange" ~ paste0(
          .data$symbol,
          ".SS"
        ),
        exchange == "Shenzhen Stock Exchange" ~ paste0(
          .data$symbol,
          ".SZ"
        ),
        TRUE ~ .data$symbol
      )
    ) |>
    mutate(symbol = gsub("\\.\\.", "\\.", .data$symbol)) |>
    mutate(
      currency = case_when(
        exchange %in%
          c(
            "Xetra",
            "Boerse Berlin",
            "Deutsche B\u00f6rse AG",
            "Deutsche Boerse Xetra"
          ) ~
          "EUR",
        exchange == "Borsa Italiana" ~ "EUR",
        exchange == "Nyse Euronext - Euronext Paris" ~ "EUR",
        exchange == "Euronext Amsterdam" ~ "EUR",
        exchange == "Nasdaq Omx Helsinki Ltd." ~ "EUR",
        exchange == "Singapore Exchange" ~ "SGD",
        exchange == "Asx - All Markets" ~ "AUD",
        exchange == "London Stock Exchange" ~ "GBP",
        exchange == "SIX Swiss Exchange" ~ "CHF",
        exchange == "Tel Aviv Stock Exchange" ~ "ILS",
        exchange == "Tokyo Stock Exchange" ~ "JPY",
        exchange %in%
          c(
            "Hong Kong Stock Exchange",
            "Hong Kong Exchanges And Clearing Ltd"
          ) ~
          "HKD",
        exchange == "Toronto Stock Exchange" ~ "CAD",
        exchange %in%
          c("Euronext Brussels", "Nyse Euronext - Euronext Brussels") ~
          "EUR",
        exchange %in% c("Euronext Lisbon", "Nyse Euronext - Euronext Lisbon") ~
          "EUR",
        exchange %in% c("Bovespa", "XBSP") ~ "BRL",
        exchange %in% c("Mexican Stock Exchange", "Bolsa Mexicana De Valores") ~
          "MXN",
        exchange == "Stockholm Stock Exchange" ~ "SEK",
        exchange == "Nasdaq Copenhagen" ~ "DKK",
        exchange == "Warsaw Stock Exchange" ~ "PLN",
        exchange %in% c("Oslo Stock Exchange", "Oslo Bors Asa") ~ "NOK",
        exchange == "Johannesburg Stock Exchange" ~ "ZAR",
        exchange %in% c("Korea Exchange", "Korea Exchange (Stock Market)") ~
          "KRW",
        exchange == "Shanghai Stock Exchange" ~ "CNY",
        exchange == "Shenzhen Stock Exchange" ~ "CNY",
        TRUE ~ "USD"
      )
    )

  # Workbooks state the currency of each holding, which is more precise
  # than the one derived from the exchange.
  if (".currency" %in% colnames(constituents_processed)) {
    constituents_processed <- constituents_processed |>
      mutate(currency = .data$.currency) |>
      select(-".currency")

    n_unknown <- sum(
      is.na(constituents_processed$exchange) &
        constituents_processed$currency != "USD"
    )
    if (n_unknown > 0) {
      cli::cli_inform(c(
        "i" = paste(
          "iShares does not state the exchange of each holding, so",
          "{n_unknown} symbol{?s} traded in currencies such as EUR {?has/have}",
          "no exchange and no Yahoo Finance suffix."
        )
      ))
    }
  }

  constituents_processed
}

#' Read the Holdings of an iShares Fund Workbook
#'
#' Reads the sheet "Positionen" of the Excel 2003 XML workbook that iShares
#' serves for its European funds. The workbook has no location or exchange
#' of the holdings. For indexes listed on one exchange, the exchange is set
#' from `index`; otherwise it is derived from the currency where the
#' currency has a single main exchange in Europe.
#'
#' @param text Character(1). The workbook as text.
#' @param index Character(1) or `NULL`. The name of the index.
#'
#' @returns A tibble with the columns `symbol`, `name`, `location`,
#'   `exchange`, and `.currency` of the equity holdings.
#'
#' @keywords internal
#' @noRd
read_ishares_workbook <- function(text, index = NULL) {
  rows <- read_spreadsheetml_rows(text, "Positionen")
  header <- which(
    vapply(rows, \(row) "Emittententicker" %in% row, logical(1))
  )[1]
  if (is.na(header)) {
    cli::cli_abort("Unknown column format in downloaded data.")
  }

  columns <- rows[[header]]
  body <- rows[-seq_len(header)]
  body <- body[lengths(body) == length(columns)]
  holdings <- matrix(
    unlist(body),
    ncol = length(columns),
    byrow = TRUE,
    dimnames = list(NULL, columns)
  ) |>
    as_tibble()

  # Some funds also hold other funds with asset class "Aktien"; only the
  # type, where given, tells them apart.
  holdings <- holdings |>
    filter(.data$Anlageklasse == "Aktien")
  if ("Art" %in% columns) {
    holdings <- holdings |>
      filter(.data$Art == "EQUITY")
  }

  index_exchanges <- c(
    "DAX" = "Xetra",
    "MDAX" = "Xetra",
    "TecDAX" = "Xetra",
    "FTSE 100" = "London Stock Exchange",
    "Nikkei 225" = "Tokyo Stock Exchange",
    "Nasdaq 100" = "NASDAQ"
  )
  currency_exchanges <- c(
    "GBP" = "London Stock Exchange",
    "CHF" = "SIX Swiss Exchange",
    "SEK" = "Stockholm Stock Exchange",
    "NOK" = "Oslo Stock Exchange",
    "DKK" = "Nasdaq Copenhagen",
    "PLN" = "Warsaw Stock Exchange"
  )
  currency <- holdings[["Marktw\u00e4hrung"]]
  exchange <- if (!is.null(index) && index %in% names(index_exchanges)) {
    rep(index_exchanges[[index]], nrow(holdings))
  } else {
    unname(currency_exchanges[currency])
  }

  tibble(
    symbol = holdings$Emittententicker,
    name = holdings$Name,
    location = NA_character_,
    exchange = exchange,
    .currency = currency
  )
}

#' Read the Rows of a Sheet of an Excel 2003 XML Workbook
#'
#' Parses the rows with regular expressions instead of an XML parser, as
#' iShares does not escape all ampersands in its workbooks.
#'
#' @param text Character(1). The workbook as text.
#' @param sheet Character(1). The name of the sheet.
#'
#' @returns A list with one character vector of cell values per row, or an
#'   empty list if the sheet does not exist.
#'
#' @keywords internal
#' @noRd
read_spreadsheetml_rows <- function(text, sheet) {
  pattern <- paste0(
    "(?s)<ss:Worksheet ss:Name=\"",
    sheet,
    "\".*?</ss:Worksheet>"
  )
  worksheet <- regmatches(text, regexpr(pattern, text, perl = TRUE))
  if (length(worksheet) == 0) {
    return(list())
  }

  rows <- regmatches(
    worksheet,
    gregexpr("(?s)<ss:Row[^>]*>.*?</ss:Row>", worksheet, perl = TRUE)
  )[[1]]

  lapply(rows, \(row) {
    cells <- regmatches(
      row,
      gregexpr(
        "(?s)<ss:Cell[^>]*>.*?</ss:Cell>|<ss:Cell[^>]*/>",
        row,
        perl = TRUE
      )
    )[[1]]
    values <- sub(
      "(?s)^.*?<ss:Data[^>]*>(.*?)</ss:Data>.*$",
      "\\1",
      cells,
      perl = TRUE
    )
    values[!grepl("<ss:Data", cells, fixed = TRUE)] <- ""
    entities <- c(
      "&lt;" = "<",
      "&gt;" = ">",
      "&quot;" = "\"",
      "&apos;" = "'",
      "&amp;" = "&"
    )
    for (entity in names(entities)) {
      values <- gsub(entity, entities[[entity]], values, fixed = TRUE)
    }
    trimws(values)
  })
}
