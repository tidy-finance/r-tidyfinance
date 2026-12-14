# Download and Process the Macro, Financial, and Real Uncertainty Indexes

Downloads and processes the monthly macro, financial, and real
uncertainty indexes of Jurado, Ludvigson, and Ng (2015) and Ludvigson,
Ma, and Ng (2021) from Sydney Ludvigson's website (see `page_url`). The
function finds the link to the current ZIP file on the website, reads
the three Excel files in it, aligns the date to the beginning of the
month, and optionally filters the data based on a provided date range.

## Usage

``` r
download_data_ludvigson(
  dataset = "uncertainty_monthly",
  horizon = 1,
  start_date = NULL,
  end_date = NULL,
  url = NULL,
  page_url = paste0("https://www.sydneyludvigson.com/",
    "macro-and-financial-uncertainty-indexes")
)
```

## Arguments

- dataset:

  The dataset to download. Currently only `"uncertainty_monthly"` (the
  default) is supported.

- horizon:

  The forecast horizon in months: `1` (the default), `3`, or `12`.
  Uncertainty over longer horizons is higher, so compare values only for
  the same horizon.

- start_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the start date for the data. If not provided, the full
  dataset is returned.

- end_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the end date for the data. If not provided, the full
  dataset is returned.

- url:

  Optional. The URL of the ZIP file with the data. If not provided, the
  link is read from `page_url`. Pass it if the website changes and the
  link cannot be found.

- page_url:

  The URL of the website that links to the ZIP file.

## Value

A tibble with the columns `date` (the beginning of the month),
`unc_macro` (macro uncertainty), `unc_fin` (financial uncertainty), and
`unc_real` (real uncertainty) for the chosen `horizon`. The data is
filtered by the specified date range if `start_date` and `end_date` are
provided.

## Details

The indexes measure uncertainty as the common volatility of the forecast
errors of many time series: macro uncertainty of the whole economy,
financial uncertainty of financial series such as returns and valuation
ratios, and real uncertainty of real series such as output, employment,
and consumption. The authors update them about twice a year, and the
name of the ZIP file changes with each update, so the function reads the
link from the website instead of a fixed address. The source files are
Excel files, so the function requires the readxl package.

## References

Jurado, K., Ludvigson, S. C., & Ng, S. (2015). Measuring uncertainty.
*American Economic Review*, 105(3), 1177-1216.
[doi:10.1257/aer.20131193](https://doi.org/10.1257/aer.20131193)

Ludvigson, S. C., Ma, S., & Ng, S. (2021). Uncertainty and business
cycles: Exogenous impulse or endogenous response? *American Economic
Journal: Macroeconomics*, 13(4), 369-410.
[doi:10.1257/mac.20190171](https://doi.org/10.1257/mac.20190171)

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
  download_data_ludvigson(start_date = "2020-01-01", end_date = "2020-12-31")
#> # A tibble: 12 × 4
#>    date       unc_macro unc_fin unc_real
#>    <date>         <dbl>   <dbl>    <dbl>
#>  1 2020-01-01     0.848    1.19    0.894
#>  2 2020-02-01     0.955    1.32    1.01 
#>  3 2020-03-01     1.15     1.45    1.24 
#>  4 2020-04-01     1.20     1.35    1.32 
#>  5 2020-05-01     1.23     1.23    1.42 
#>  6 2020-06-01     1.18     1.15    1.36 
#>  7 2020-07-01     1.11     1.11    1.25 
#>  8 2020-08-01     1.03     1.10    1.17 
#>  9 2020-09-01     0.950    1.10    1.08 
#> 10 2020-10-01     0.894    1.11    1.02 
#> 11 2020-11-01     0.865    1.15    0.983
#> 12 2020-12-01     0.856    1.09    0.977
  download_data_ludvigson(horizon = 12)
#> No `start_date` or `end_date` provided. Returning the full data set.
#> # A tibble: 792 × 4
#>    date       unc_macro unc_fin unc_real
#>    <date>         <dbl>   <dbl>    <dbl>
#>  1 1960-07-01     0.858   0.977    0.851
#>  2 1960-08-01     0.860   0.979    0.855
#>  3 1960-09-01     0.865   0.983    0.859
#>  4 1960-10-01     0.871   0.979    0.867
#>  5 1960-11-01     0.880   0.978    0.878
#>  6 1960-12-01     0.889   0.977    0.886
#>  7 1961-01-01     0.893   0.978    0.882
#>  8 1961-02-01     0.896   0.973    0.878
#>  9 1961-03-01     0.894   0.968    0.879
#> 10 1961-04-01     0.889   0.964    0.878
#> # ℹ 782 more rows
# }
```
