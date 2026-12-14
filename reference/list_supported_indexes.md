# List Supported Indexes

Returns a tibble containing information about supported financial
indexes. Each index is associated with a URL that points to the holdings
of an iShares ETF on the index: a CSV file for the US funds and TOPIX,
and an Excel 2003 XML workbook for the European funds. Additionally,
each index has a corresponding `skip` value, which indicates the number
of preamble lines in the CSV file. It is kept for compatibility;
[`download_data_constituents()`](https://r.tidy-finance.org/reference/download_data_constituents.md)
detects the header row automatically.

## Usage

``` r
list_supported_indexes()
```

## Value

A tibble with three columns:

- index:

  The name of the financial index (e.g., "DAX", "S&P 500").

- url:

  The URL to the file containing the holdings data for the index.

- skip:

  The number of preamble lines in the CSV file. Kept for compatibility;
  the header row is detected automatically.

## See also

Other utility functions:
[`create_summary_statistics()`](https://r.tidy-finance.org/reference/create_summary_statistics.md),
[`get_available_huggingface_files()`](https://r.tidy-finance.org/reference/get_available_huggingface_files.md),
[`list_supported_datasets()`](https://r.tidy-finance.org/reference/list_supported_datasets.md),
[`list_supported_datasets_ff()`](https://r.tidy-finance.org/reference/list_supported_datasets_ff.md),
[`list_supported_datasets_ff_legacy()`](https://r.tidy-finance.org/reference/list_supported_datasets_ff_legacy.md),
[`list_supported_datasets_macro_predictors()`](https://r.tidy-finance.org/reference/list_supported_datasets_macro_predictors.md),
[`list_supported_datasets_other()`](https://r.tidy-finance.org/reference/list_supported_datasets_other.md),
[`list_supported_datasets_pseudo()`](https://r.tidy-finance.org/reference/list_supported_datasets_pseudo.md),
[`list_supported_datasets_wrds()`](https://r.tidy-finance.org/reference/list_supported_datasets_wrds.md),
[`list_supported_jkp_factors()`](https://r.tidy-finance.org/reference/list_supported_jkp_factors.md),
[`list_tidy_finance_chapters()`](https://r.tidy-finance.org/reference/list_tidy_finance_chapters.md),
[`open_tidy_finance_website()`](https://r.tidy-finance.org/reference/open_tidy_finance_website.md),
[`trim()`](https://r.tidy-finance.org/reference/trim.md),
[`validate_dates()`](https://r.tidy-finance.org/reference/validate_dates.md),
[`winsorize()`](https://r.tidy-finance.org/reference/winsorize.md)

## Examples

``` r
supported_indexes <- list_supported_indexes()
print(supported_indexes)
#> # A tibble: 20 × 3
#>    index                        url                                         skip
#>    <chr>                        <chr>                                      <dbl>
#>  1 DAX                          https://www.blackrock.com/varnish-api/uk-…     2
#>  2 EURO STOXX 50                https://www.blackrock.com/varnish-api/uk-…     2
#>  3 Dow Jones Industrial Average https://www.blackrock.com/varnish-api/uk-…     2
#>  4 Russell 1000                 https://www.ishares.com/us/products/23970…     9
#>  5 Russell 2000                 https://www.ishares.com/us/products/23971…     9
#>  6 Russell 3000                 https://www.ishares.com/us/products/23971…     9
#>  7 S&P 100                      https://www.ishares.com/us/products/23972…     9
#>  8 S&P 500                      https://www.ishares.com/us/products/23972…     9
#>  9 Nasdaq 100                   https://www.blackrock.com/varnish-api/uk-…     2
#> 10 FTSE 100                     https://www.blackrock.com/varnish-api/uk-…     2
#> 11 MSCI World                   https://www.ishares.com/us/products/23969…     9
#> 12 Nikkei 225                   https://www.blackrock.com/varnish-api/uk-…     2
#> 13 TOPIX                        https://www.blackrock.com/jp/individual-e…     2
#> 14 STOXX Europe 600             https://www.blackrock.com/varnish-api/uk-…     2
#> 15 MDAX                         https://www.blackrock.com/varnish-api/uk-…     2
#> 16 TecDAX                       https://www.blackrock.com/varnish-api/uk-…     2
#> 17 MSCI Emerging Markets        https://www.ishares.com/us/products/23963…     9
#> 18 MSCI Europe                  https://www.blackrock.com/varnish-api/uk-…     2
#> 19 MSCI ACWI                    https://www.ishares.com/us/products/23960…     9
#> 20 S&P SmallCap 600             https://www.ishares.com/us/products/23977…     9
```
