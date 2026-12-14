# Download and Process the Baker-Wurgler Investor Sentiment Index

Downloads and processes the monthly investor sentiment index of Baker
and Wurgler (2006, 2007) from [Jeffrey Wurgler's
website](https://pages.stern.nyu.edu/~jwurgler/). The function reads the
`DATA` sheet of the source Excel file, aligns the date to the beginning
of the month, renames the columns to the package conventions, and
optionally filters the data based on a provided date range.

## Usage

``` r
download_data_baker_wurgler(
  dataset = "sentiment_monthly",
  start_date = NULL,
  end_date = NULL,
  url = "https://pages.stern.nyu.edu/~jwurgler/data/SENTIMENT.xlsx"
)
```

## Arguments

- dataset:

  The dataset to download. Currently only `"sentiment_monthly"` (the
  default) is supported.

- start_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the start date for the data. If not provided, the full
  dataset is returned.

- end_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the end date for the data. If not provided, the full
  dataset is returned.

- url:

  The URL of the Excel file with the sentiment data.

## Value

A tibble with the columns `date` (aligned to the beginning of the
month), `sentiment` (the sentiment index, `SENT`), `sentiment_orth` (the
sentiment index based on proxies orthogonalized with respect to
macroeconomic indicators, `SENT_ORTH`), the sentiment proxies `pdnd`
(dividend premium), `ripo` (first-day IPO returns), `nipo` (IPO volume),
`cefd` (closed-end fund discount), and `s` (equity share in new issues),
and the macroeconomic indicators `indpro` (industrial production),
`consdur`, `consnon`, and `consserv` (nominal durables, nondurables, and
services consumption), `recess` (NBER recession indicator), `employ`
(employment), and `cpi` (consumer price index). Values are as of the end
of the month and missing where the source has no data. The data is
filtered by the specified date range if `start_date` and `end_date` are
provided.

## Details

The source is an Excel file, so the function requires the readxl
package. The sentiment index is now based on five proxies: NYSE
turnover, one of the six original proxies, has been dropped. The authors
advise against using the series to measure changes in sentiment, as they
are low-frequency level indicators.

## References

Baker, M., & Wurgler, J. (2006). Investor sentiment and the
cross-section of stock returns. *Journal of Finance*, 61(4), 1645-1680.
[doi:10.1111/j.1540-6261.2006.00885.x](https://doi.org/10.1111/j.1540-6261.2006.00885.x)

Baker, M., & Wurgler, J. (2007). Investor sentiment in the stock market.
*Journal of Economic Perspectives*, 21(2), 129-152.
[doi:10.1257/jep.21.2.129](https://doi.org/10.1257/jep.21.2.129)

## See also

Other download functions:
[`download_data()`](https://r.tidy-finance.org/reference/download_data.md),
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
[`download_data_stock_prices()`](https://r.tidy-finance.org/reference/download_data_stock_prices.md),
[`download_factor_library_grid()`](https://r.tidy-finance.org/reference/download_factor_library_grid.md),
[`download_factor_library_ids()`](https://r.tidy-finance.org/reference/download_factor_library_ids.md)

## Examples

``` r
# \donttest{
  download_data_baker_wurgler(
    start_date = "2020-01-01", end_date = "2020-12-31"
  )
#> # A tibble: 12 × 15
#>    date       sentiment sentiment_orth   pdnd  ripo  nipo  cefd      s indpro
#>    <date>         <dbl>          <dbl>  <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl>
#>  1 2020-01-01   0.149           0.299  -14.1   45      13  7.17 0.102   101. 
#>  2 2020-02-01   0.0275          0.196  -16.8   24.9    20  9.52 0.107   101. 
#>  3 2020-03-01  -0.0673          0.709  -16.3   -8.9     5 11.5  0.0960   97.4
#>  4 2020-04-01  -0.0806          0.978   -8.15  38.5     9 11.3  0.0875   84.6
#>  5 2020-05-01  -0.0781          0.341  -12.3   35.4    17 11.4  0.0877   86.0
#>  6 2020-06-01   0.00818         0.206  -13.9   36.7    36 10.5  0.0987   91.6
#>  7 2020-07-01   0.0384          0.0360 -16.9   44.5    46 10.7  0.102    95.0
#>  8 2020-08-01   0.0785          0.0518 -19.2   61.9    46 10.4  0.107    96.0
#>  9 2020-09-01   0.0717         -0.0560 -18.4   33.4    65 10.3  0.111    96.0
#> 10 2020-10-01   0.203           0.0600 -21.0   18.2    92  9.91 0.118    96.7
#> 11 2020-11-01   0.294           0.176  -24.2   38.5    42  9.22 0.120    97.1
#> 12 2020-12-01   0.452           0.261  -26.5   84.7    73  8.73 0.128    98.4
#> # ℹ 6 more variables: consdur <dbl>, consnon <dbl>, consserv <dbl>,
#> #   recess <dbl>, employ <dbl>, cpi <dbl>
# }
```
