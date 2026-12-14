# Download Constituent Data

Downloads and processes the constituent data for a specified financial
index. The data is fetched from a remote CSV file, filtered, and cleaned
to provide relevant information about constituents.

## Usage

``` r
download_data_constituents(index = NULL, path = NULL)
```

## Arguments

- index:

  A character string specifying the name of the financial index for
  which to download constituent data. The index must be one of the
  supported indexes listed by
  [`list_supported_indexes()`](https://r.tidy-finance.org/reference/list_supported_indexes.md).
  Optional when `path` is given.

- path:

  Optional. Path to a local iShares or BlackRock holdings CSV or iShares
  fund document (an Excel 2003 XML workbook), as saved from the fund's
  web page, to read instead of downloading. Use it as a fallback when
  the download fails. `index` is optional in this case; when given,
  entries whose name contains the index name are dropped.

## Value

A tibble with five columns:

- symbol:

  The ticker symbol of the equity constituent.

- name:

  The name of the equity constituent.

- location:

  The location where the company is based. `NA` for the European iShares
  funds, whose fund documents do not state it.

- exchange:

  The exchange where the equity is traded. For the European iShares
  funds, it is set from the index for indexes listed on one exchange and
  otherwise derived from the currency; it is `NA` where the currency,
  such as EUR, does not point to one exchange.

- currency:

  The currency in which the equity is traded, derived from the exchange
  or, for the European iShares funds, as stated in the fund document.

The tibble is filtered to exclude non-equity entries, blacklisted
symbols, empty names, entries containing "CASH", and, when `index` is
given, entries containing the index name.

## Details

The function retrieves the URL of the CSV file for the specified index
from ETF sites, then sends an HTTP GET request to download the CSV file,
and processes the CSV file to extract equity constituents.

The approach is inspired by `tidyquant::tq_index()`, which uses a
different wrapper around other ETFs.

## See also

Other download functions:
[`download_data()`](https://r.tidy-finance.org/reference/download_data.md),
[`download_data_baker_wurgler()`](https://r.tidy-finance.org/reference/download_data_baker_wurgler.md),
[`download_data_damodaran()`](https://r.tidy-finance.org/reference/download_data_damodaran.md),
[`download_data_epu()`](https://r.tidy-finance.org/reference/download_data_epu.md),
[`download_data_factors_ff()`](https://r.tidy-finance.org/reference/download_data_factors_ff.md),
[`download_data_factors_q()`](https://r.tidy-finance.org/reference/download_data_factors_q.md),
[`download_data_fred()`](https://r.tidy-finance.org/reference/download_data_fred.md),
[`download_data_fred_md()`](https://r.tidy-finance.org/reference/download_data_fred_md.md),
[`download_data_huggingface()`](https://r.tidy-finance.org/reference/download_data_huggingface.md),
[`download_data_jkp()`](https://r.tidy-finance.org/reference/download_data_jkp.md),
[`download_data_ludvigson()`](https://r.tidy-finance.org/reference/download_data_ludvigson.md),
[`download_data_macro_predictors()`](https://r.tidy-finance.org/reference/download_data_macro_predictors.md),
[`download_data_osap()`](https://r.tidy-finance.org/reference/download_data_osap.md),
[`download_data_pastor_stambaugh()`](https://r.tidy-finance.org/reference/download_data_pastor_stambaugh.md),
[`download_data_risk_free()`](https://r.tidy-finance.org/reference/download_data_risk_free.md),
[`download_data_stambaugh_yuan()`](https://r.tidy-finance.org/reference/download_data_stambaugh_yuan.md),
[`download_data_stock_prices()`](https://r.tidy-finance.org/reference/download_data_stock_prices.md),
[`download_factor_library_grid()`](https://r.tidy-finance.org/reference/download_factor_library_grid.md),
[`download_factor_library_ids()`](https://r.tidy-finance.org/reference/download_factor_library_ids.md)

## Examples

``` r
# \donttest{
  download_data_constituents("S&P 500")
#> # A tibble: 504 × 5
#>    symbol name                           location      exchange currency
#>    <chr>  <chr>                          <chr>         <chr>    <chr>   
#>  1 AAPL   APPLE                          United States NASDAQ   USD     
#>  2 MSFT   MICROSOFT                      United States NASDAQ   USD     
#>  3 NVDA   NVIDIA                         United States NASDAQ   USD     
#>  4 AMZN   AMAZON.COM INC                 United States NASDAQ   USD     
#>  5 AVGO   BROADCOM INC                   United States NASDAQ   USD     
#>  6 GOOGL  ALPHABET CLASS A               United States NASDAQ   USD     
#>  7 META   META PLATFORMS CLASS A         United States NASDAQ   USD     
#>  8 GOOG   ALPHABET CLASS C               United States NASDAQ   USD     
#>  9 LLY    ELI LILLY                      United States NYSE     USD     
#> 10 BRK-B  BERKSHIRE HATHAWAY INC CLASS B United States NYSE     USD     
#> # ℹ 494 more rows
# }
if (FALSE) { # \dontrun{
  download_data_constituents(path = "IVV_holdings.csv")
} # }
```
