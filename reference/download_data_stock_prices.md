# Download Stock Data

Downloads historical stock data from Yahoo Finance for given symbols and
date range.

## Usage

``` r
download_data_stock_prices(symbols, start_date = NULL, end_date = NULL)
```

## Arguments

- symbols:

  A character vector of stock symbols to download data for. At least one
  symbol must be provided.

- start_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the start date for the data. If not provided, a one-year
  subset of the dataset is returned (see
  [`validate_dates()`](https://r.tidy-finance.org/reference/validate_dates.md)).

- end_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the end date for the data. If not provided, a one-year
  subset of the dataset is returned (see
  [`validate_dates()`](https://r.tidy-finance.org/reference/validate_dates.md)).

## Value

A tibble containing the downloaded stock data with columns: symbol,
date, volume, open, low, high, close, and adjusted_close.

## Details

Dates are the trading days in the exchange's local time zone, as
reported by Yahoo Finance, and the range is inclusive of both
`start_date` and `end_date`.

## See also

Other download functions:
[`download_data()`](https://r.tidy-finance.org/reference/download_data.md),
[`download_data_baker_wurgler()`](https://r.tidy-finance.org/reference/download_data_baker_wurgler.md),
[`download_data_constituents()`](https://r.tidy-finance.org/reference/download_data_constituents.md),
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
[`download_factor_library_grid()`](https://r.tidy-finance.org/reference/download_factor_library_grid.md),
[`download_factor_library_ids()`](https://r.tidy-finance.org/reference/download_factor_library_ids.md)

## Examples

``` r
# \donttest{
  download_data_stock_prices(c("AAPL", "MSFT"))
#> No `start_date` or `end_date` provided. Using the range 2024-12-14 to
#> 2025-12-14 to avoid downloading large amounts of data.
#> # A tibble: 498 × 8
#>    symbol date          volume  open   low  high close adjusted_close
#>    <chr>  <date>         <dbl> <dbl> <dbl> <dbl> <dbl>          <dbl>
#>  1 AAPL   2024-12-16  51694800  248.  248.  251.  251.           249.
#>  2 AAPL   2024-12-17  51356400  250.  250.  254.  253.           251.
#>  3 AAPL   2024-12-18  56774100  252.  248.  254.  248.           246.
#>  4 AAPL   2024-12-19  60882300  248.  247.  252   250.           248.
#>  5 AAPL   2024-12-20 147495300  248.  246.  255   254.           252.
#>  6 AAPL   2024-12-23  40858800  255.  253.  256.  255.           253.
#>  7 AAPL   2024-12-24  23234700  255.  255.  258.  258.           256.
#>  8 AAPL   2024-12-26  27237100  258.  258.  260.  259.           257.
#>  9 AAPL   2024-12-27  42355300  258.  253.  259.  256.           254.
#> 10 AAPL   2024-12-30  35557500  252.  251.  254.  252.           250.
#> # ℹ 488 more rows
  download_data_stock_prices("GOOGL", "2021-01-01", "2022-01-01" )
#> # A tibble: 252 × 8
#>    symbol date         volume  open   low  high close adjusted_close
#>    <chr>  <date>        <dbl> <dbl> <dbl> <dbl> <dbl>          <dbl>
#>  1 GOOGL  2021-01-04 37324000  88    85.4  88.1  86.3           85.4
#>  2 GOOGL  2021-01-05 20360000  86.3  85.8  87.3  87.0           86.1
#>  3 GOOGL  2021-01-06 46588000  85.0  84.8  87.2  86.1           85.3
#>  4 GOOGL  2021-01-07 41936000  86.3  86.3  88.9  88.7           87.8
#>  5 GOOGL  2021-01-08 35484000  88.9  88.1  90.0  89.9           89.0
#>  6 GOOGL  2021-01-11 34796000  88.9  87.6  89.2  87.8           86.9
#>  7 GOOGL  2021-01-12 29528000  87.3  85.8  88.4  86.9           86.0
#>  8 GOOGL  2021-01-13 23432000  86.4  86.4  87.8  87.4           86.5
#>  9 GOOGL  2021-01-14 29212000  87.4  86.3  88.4  86.5           85.7
#> 10 GOOGL  2021-01-15 31444000  86.5  85.6  87.4  86.4           85.5
#> # ℹ 242 more rows
# }
```
