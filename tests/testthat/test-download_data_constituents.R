test_that("unsupported indexes fail", {
  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "url", skip = 0)
    }
  )

  expect_error(
    download_data_constituents("UNKNOWN"),
    "not supported"
  )
})

test_that("download errors can return NULL", {
  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) fallback
  )

  expect_null(download_data_constituents("DAX"))
})

test_that("non-200 responses fail", {
  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 500)
    }
  )

  expect_error(
    download_data_constituents("DAX"),
    "Failed to download data"
  )
})

test_that("German CSV layout is parsed and cleaned", {
  csv <- paste(
    "Anlageklasse,Emittententicker,Name,Standort,Börse",
    "Aktien, ABC ,Alpha AG,Germany,Xetra",
    "Aktien,-,Bad AG,Germany,Xetra",
    "Bonds,BND,Bond AG,Germany,Xetra",
    "Aktien,CASH,CASH,Germany,Xetra",
    "Aktien,DAX,DAX INDEX,Germany,Xetra",
    sep = "\n"
  )

  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 200, body = csv)
    }
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    resp_body_string = function(resp) resp$body
  )

  out <- download_data_constituents("DAX")

  expect_equal(out$symbol, "ABC.DE")
  expect_equal(out$currency, "EUR")
  expect_s3_class(out, "tbl_df")
})

test_that("Asset Class layout covers exchanges and symbol rules", {
  exchanges <- c(
    "Deutsche Börse AG",
    "Boerse Berlin",
    "Borsa Italiana",
    "Nyse Euronext - Euronext Paris",
    "Euronext Amsterdam",
    "Nasdaq Omx Helsinki Ltd.",
    "Singapore Exchange",
    "Asx - All Markets",
    "London Stock Exchange",
    "SIX Swiss Exchange",
    "Tel Aviv Stock Exchange",
    "Tokyo Stock Exchange",
    "Hong Kong Stock Exchange",
    "Toronto Stock Exchange",
    "Euronext Brussels",
    "Euronext Lisbon",
    "Bovespa",
    "Mexican Stock Exchange",
    "Stockholm Stock Exchange",
    "Oslo Stock Exchange",
    "Johannesburg Stock Exchange",
    "Korea Exchange",
    "Shanghai Stock Exchange",
    "Shenzhen Stock Exchange",
    "Other Exchange"
  )

  rows <- paste(
    "Equity",
    paste0("SYM", seq_along(exchanges)),
    paste0("Company ", seq_along(exchanges)),
    "Loc",
    exchanges,
    sep = ","
  )

  rows[1] <- paste(
    "Equity",
    "BAD SYM/PR..",
    "NATIONAL BANK OF CANADA",
    "Loc",
    exchanges[1],
    sep = ","
  )

  csv <- paste(
    "Asset Class,Ticker,Name,Location,Exchange",
    paste(rows, collapse = "\n"),
    "Cash,IGN,Ignored,Loc,Other Exchange",
    "Equity,USD,Bad,Loc,Other Exchange",
    "Equity,IDX,MSCI WORLD,Loc,Other Exchange",
    sep = "\n"
  )

  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "MSCI World", url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 200, body = csv)
    }
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    resp_body_string = function(resp) resp$body
  )

  out <- download_data_constituents("MSCI World")

  expect_equal(nrow(out), length(exchanges))
  expect_true("NA.DE" %in% out$symbol)
  expect_true("SYM2.BE" %in% out$symbol)
  expect_true("SYM3.MI" %in% out$symbol)
  expect_true("SYM4.PA" %in% out$symbol)
  expect_true("SYM5.AS" %in% out$symbol)
  expect_true("SYM6.HE" %in% out$symbol)
  expect_true("SYM7.SI" %in% out$symbol)
  expect_true("SYM8.AX" %in% out$symbol)
  expect_true("SYM9.L" %in% out$symbol)
  expect_true("SYM10.SW" %in% out$symbol)
  expect_true("SYM11.TA" %in% out$symbol)
  expect_true("SYM12.T" %in% out$symbol)
  expect_true("SYM13.HK" %in% out$symbol)
  expect_true("SYM14.TO" %in% out$symbol)
  expect_true("SYM15.BR" %in% out$symbol)
  expect_true("SYM16.LS" %in% out$symbol)
  expect_true("SYM17.SA" %in% out$symbol)
  expect_true("SYM18.MX" %in% out$symbol)
  expect_true("SYM19.ST" %in% out$symbol)
  expect_true("SYM20.OL" %in% out$symbol)
  expect_true("SYM21.J" %in% out$symbol)
  expect_true("SYM22.KS" %in% out$symbol)
  expect_true("SYM23.SS" %in% out$symbol)
  expect_true("SYM24.SZ" %in% out$symbol)
  expect_true("SYM25" %in% out$symbol)

  expect_setequal(
    out$currency,
    c(
      "EUR",
      "SGD",
      "AUD",
      "GBP",
      "CHF",
      "ILS",
      "JPY",
      "HKD",
      "CAD",
      "BRL",
      "MXN",
      "SEK",
      "NOK",
      "ZAR",
      "KRW",
      "CNY",
      "USD"
    )
  )
})

test_that("download request pipeline is executed", {
  csv <- paste(
    "Asset Class,Ticker,Name,Location,Exchange",
    "Equity,AAPL,Apple Inc,United States,Nasdaq",
    sep = "\n"
  )

  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "S&P 500", url = "mock-url", skip = 0)
    },
    handle_download_error = function(expr, fallback) expr()
  )

  testthat::local_mocked_bindings(
    .package = "httr2",
    request = function(url) {
      expect_equal(url, "mock-url")
      list(url = url)
    },
    req_error = function(req, is_error) {
      expect_false(is_error(list()))
      req$error_checked <- TRUE
      req
    },
    req_perform = function(req) {
      expect_true(req$error_checked)
      list(status_code = 200, body = csv)
    },
    resp_body_string = function(resp) resp$body
  )

  out <- download_data_constituents("S&P 500")

  expect_equal(out$symbol, "AAPL")
  expect_equal(out$currency, "USD")
})

test_that("header row is detected after a preamble", {
  csv <- paste(
    "Fondspositionen per,30.09.2026",
    "",
    "Anlageklasse,Emittententicker,Name,Standort,Börse",
    "Aktien,ABC,Alpha AG,Germany,Xetra",
    sep = "\n"
  )

  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 200, body = csv)
    }
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    resp_body_string = function(resp) resp$body
  )

  out <- download_data_constituents("DAX")

  expect_equal(out$symbol, "ABC.DE")
})

test_that("path reads a local holdings file without a request", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c(
      "Preamble",
      "Anlageklasse,Emittententicker,Name,Standort,Börse",
      "Aktien,ABC,Alpha AG,Germany,Xetra",
      "Aktien,DAX,DAX INDEX,Germany,Xetra"
    ),
    file,
    useBytes = TRUE
  )

  testthat::local_mocked_bindings(
    handle_download_error = function(expr, fallback) {
      stop("no request expected")
    }
  )

  out <- download_data_constituents(index = "DAX", path = file)

  expect_equal(out$symbol, "ABC.DE")
  expect_named(out, c("symbol", "name", "location", "exchange", "currency"))
})

test_that("path without index keeps entries named after the index", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c(
      "Anlageklasse,Emittententicker,Name,Standort,Börse",
      "Aktien,ABC,Alpha AG,Germany,Xetra",
      "Aktien,DAX,DAX INDEX,Germany,Xetra"
    ),
    file,
    useBytes = TRUE
  )

  out <- download_data_constituents(path = file)

  expect_equal(out$symbol, c("ABC.DE", "DAX.DE"))
})

test_that("path reads UTF-8 files with a byte order mark", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeBin(
    c(
      as.raw(c(0xef, 0xbb, 0xbf)),
      charToRaw(enc2utf8(paste0(
        "Anlageklasse,Emittententicker,Name,Standort,Börse\n",
        "Aktien,ABC,Alpha AG,Germany,Xetra\n"
      )))
    ),
    file
  )

  out <- download_data_constituents(path = file)

  expect_equal(out$symbol, "ABC.DE")
})

test_that("path reads Latin-1 encoded files", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeBin(
    charToRaw(iconv(
      paste0(
        "Anlageklasse,Emittententicker,Name,Standort,Börse\n",
        "Aktien,ABC,Alpha AG,Germany,Xetra\n"
      ),
      from = "UTF-8",
      to = "latin1"
    )),
    file
  )

  out <- download_data_constituents(path = file)

  expect_equal(out$symbol, "ABC.DE")
})

test_that("files without a known header row fail", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b,c", "1,2,3"), file)

  expect_error(
    download_data_constituents(path = file),
    "Unknown column format"
  )
})

test_that("index or path is required", {
  expect_error(download_data_constituents(), "index.*path")
})

test_that("failed downloads name the index and point to path", {
  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "https://example.com", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 404)
    }
  )

  expect_error(download_data_constituents("DAX"), "DAX")
  expect_error(download_data_constituents("DAX"), "example.com")
  expect_error(download_data_constituents("DAX"), "path")
})

test_that("download_data passes path to the constituents reader", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c(
      "Asset Class,Ticker,Name,Location,Exchange",
      "Equity,AAPL,Apple Inc,United States,Nasdaq"
    ),
    file
  )

  out <- download_data("Index Constituents", path = file)

  expect_equal(out$symbol, "AAPL")
})

test_that("a web page instead of the holdings CSV fails with a clear message", {
  html <- paste(
    "<!doctype html>",
    "<html><head><title>iShares</title></head>",
    "<body>Asset Class</body></html>",
    sep = "\n"
  )
  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = "DAX", url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 200, body = html)
    }
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    resp_body_string = function(resp) resp$body
  )

  expect_error(download_data_constituents("DAX"), "web page instead")

  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(html, path)
  expect_error(download_data_constituents(path = path), "is a web page")
})

test_that("exchange names of iShares' US files get suffixes and currencies", {
  exchanges <- c(
    "Hong Kong Exchanges And Clearing Ltd",
    "Korea Exchange (Stock Market)",
    "Nyse Euronext - Euronext Brussels",
    "Nyse Euronext - Euronext Lisbon",
    "Oslo Bors Asa",
    "Deutsche Boerse Xetra",
    "Bolsa Mexicana De Valores",
    "XBSP",
    "NYSE"
  )
  csv <- paste(
    "Ticker,Name,Type,Sector,Asset Class,Market Value,Location,Exchange",
    paste0(
      "SYM", seq_along(exchanges), ",Company ", seq_along(exchanges),
      ",EQUITY,Sector,Equity,1,Loc,", exchanges,
      collapse = "\n"
    ),
    sep = "\n"
  )
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(csv, path)

  out <- download_data_constituents(path = path)

  expect_equal(
    out$symbol,
    c("SYM1.HK", "SYM2.KS", "SYM3.BR", "SYM4.LS", "SYM5.OL", "SYM6.DE",
      "SYM7.MX", "SYM8.SA", "SYM9")
  )
  expect_equal(
    out$currency,
    c("HKD", "KRW", "EUR", "EUR", "NOK", "EUR", "MXN", "BRL", "USD")
  )
})

test_that("swaps and warrants in iShares' US files are dropped", {
  csv <- paste(
    "Ticker,Name,Type,Sector,Asset Class,Market Value,Location,Exchange",
    "ABC,ALPHA INC,EQUITY,Sector,Equity,1,United States,NYSE",
    "ABC,ALPHA INC,SWAP,Sector,Equity,0,United States,NYSE",
    "XYZ,OMEGA WARRANT,WARRANT,Sector,Equity,0,United States,NASDAQ",
    sep = "\n"
  )
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(csv, path)

  out <- download_data_constituents(path = path)

  expect_equal(out$symbol, "ABC")
})

test_that("US indexes point to iShares' latest-holdings files", {
  urls <- list_supported_indexes()
  us <- c("S&P 500", "S&P 100", "Russell 1000", "Russell 2000",
          "Russell 3000", "S&P SmallCap 600", "MSCI World",
          "MSCI Emerging Markets", "MSCI ACWI")
  expect_true(all(grepl(
    paste0(
      "^https://www\\.ishares\\.com/us/products/[0-9]+/[a-z0-9-]+/",
      "latest-holdings\\.csv$"
    ),
    urls$url[urls$index %in% us]
  )))
})

test_that("European indexes point to iShares' fund documents", {
  urls <- list_supported_indexes()
  europe <- c(
    "DAX" = 251464, "EURO STOXX 50" = 251783,
    "Dow Jones Industrial Average" = 251770, "Nasdaq 100" = 251896,
    "FTSE 100" = 251795, "Nikkei 225" = 253742,
    "STOXX Europe 600" = 251931, "MDAX" = 251845, "TecDAX" = 251975,
    "MSCI Europe" = 251860
  )
  for (index in names(europe)) {
    url <- urls$url[urls$index == index]
    expect_match(url, "get-fund-document", fixed = TRUE)
    expect_match(
      url,
      paste0("portfolioId=", europe[[index]], "&"),
      fixed = TRUE
    )
  }
})

# A minimal workbook as iShares serves it for its European funds.
ishares_workbook <- function(rows, header = NULL) {
  if (is.null(header)) {
    header <- c(
      "Emittententicker", "Name", "Sektor", "Anlageklasse",
      "Marktwährung"
    )
  }
  row_xml <- function(values) {
    cells <- vapply(
      values,
      \(value) {
        paste0(
          "<ss:Cell>\n<ss:Data ss:Type=\"String\">", value,
          "</ss:Data>\n</ss:Cell>"
        )
      },
      character(1)
    )
    paste0("<ss:Row>\n", paste(cells, collapse = "\n"), "\n</ss:Row>")
  }
  paste0(
    "<?xml version=\"1.0\"?>\n",
    "<ss:Workbook xmlns:ss=\"urn:schemas-microsoft-com:office:spreadsheet\">\n",
    "<ss:Worksheet ss:Name=\"Fonds\">\n<ss:Table>\n",
    row_xml("Emittententicker"),
    "\n</ss:Table>\n</ss:Worksheet>\n",
    "<ss:Worksheet ss:Name=\"Positionen\">\n<ss:Table>\n",
    row_xml("All"), "\n<ss:Row></ss:Row>\n",
    row_xml(header), "\n",
    paste(vapply(rows, row_xml, character(1)), collapse = "\n"),
    "\n<ss:Row>\n<ss:Cell/>\n</ss:Row>\n",
    "</ss:Table>\n</ss:Worksheet>\n</ss:Workbook>\n"
  )
}

mock_index_download <- function(index, text, env = parent.frame()) {
  testthat::local_mocked_bindings(
    list_supported_indexes = function() {
      tibble::tibble(index = index, url = "url", skip = 0)
    },
    handle_download_error = function(expr, fallback) {
      list(status_code = 200, body = text)
    },
    .env = env
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    resp_body_string = function(resp) resp$body,
    .env = env
  )
}

test_that("workbooks of single-exchange indexes get the index's exchange", {
  mock_index_download(
    "DAX",
    ishares_workbook(list(
      c("SAP", "SAP", "IT", "Aktien", "EUR"),
      c("DAX", "DAX FUTURE", "Other", "Futures", "EUR"),
      c("EUR", "EUR CASH", "Cash", "Geldmarkt", "EUR")
    ))
  )

  out <- download_data_constituents("DAX")

  expect_equal(out$symbol, "SAP.DE")
  expect_equal(out$exchange, "Xetra")
  expect_equal(out$currency, "EUR")
  expect_true(is.na(out$location))
})

test_that("workbooks of multi-country indexes use the currency", {
  mock_index_download(
    "STOXX Europe 600",
    ishares_workbook(list(
      c("AZN", "ASTRAZENECA PLC", "Health", "Aktien", "GBP"),
      c("NOVO B", "NOVO NORDISK", "Health", "Aktien", "DKK"),
      c("PKO", "PKO BANK POLSKI SA", "Financials", "Aktien", "PLN"),
      c("ASML", "ASML HOLDING NV", "IT", "Aktien", "EUR"),
      c("MC", "LVMH MOET HENNESSY &amp; LOUIS VUITTON", "Cons", "Aktien",
        "EUR"),
      c("BAD", "M&S PLC", "Cons", "Aktien", "GBP")
    ))
  )

  expect_message(
    out <- download_data_constituents("STOXX Europe 600"),
    "2 symbols"
  )

  expect_equal(
    out$symbol,
    c("AZN.L", "NOVO-B.CO", "PKO.WA", "ASML", "MC", "BAD.L")
  )
  expect_equal(out$currency, c("GBP", "DKK", "PLN", "EUR", "EUR", "GBP"))
  expect_equal(out$name[5], "LVMH MOET HENNESSY & LOUIS VUITTON")
  expect_equal(out$name[6], "M&S PLC")
  expect_true(all(is.na(out$exchange[4:5])))
})

test_that("workbooks with a type column keep only equities", {
  header <- c(
    "Emittententicker", "Name", "Art", "Sektor", "Anlageklasse",
    "Marktwährung"
  )
  file <- withr::local_tempfile(fileext = ".xls")
  writeLines(
    ishares_workbook(
      list(
        c("RR.", "ROLLS-ROYCE HOLDINGS PLC", "EQUITY", "Ind", "Aktien", "GBP"),
        c("ICSUSSD", "BLK CSH FND", "FUND", "Cash", "Aktien", "GBP")
      ),
      header = header
    ),
    file,
    useBytes = TRUE
  )

  out <- download_data_constituents("FTSE 100", path = file)

  expect_equal(out$symbol, "RR.L")
  expect_equal(out$currency, "GBP")
})

test_that("workbooks without a holdings header fail", {
  text <- sub("Emittententicker", "Ticker", ishares_workbook(list()))
  text <- sub(">Emittententicker<", ">Ticker<", text)
  file <- withr::local_tempfile(fileext = ".xls")
  writeLines(text, file, useBytes = TRUE)

  expect_error(
    download_data_constituents(path = file),
    "Unknown column format"
  )

  text <- sub("Positionen", "Holdings", ishares_workbook(list()))
  writeLines(text, file, useBytes = TRUE)
  expect_error(
    download_data_constituents(path = file),
    "Unknown column format"
  )
})
