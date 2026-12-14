# Download and Process the Economic Policy Uncertainty Index

Downloads and processes the monthly US Economic Policy Uncertainty (EPU)
index of Baker, Bloom, and Davis (2016) from [the website of the
authors](https://www.policyuncertainty.com/us_monthly.html). The
function reads the source Excel file, builds a date at the beginning of
each month, renames the columns to the package conventions, sorts the
data by date, and optionally filters it based on a provided date range.

## Usage

``` r
download_data_epu(
  dataset = "epu_monthly",
  start_date = NULL,
  end_date = NULL,
  url = paste0("https://www.policyuncertainty.com/media/",
    "US_Policy_Uncertainty_Data.xlsx")
)
```

## Arguments

- dataset:

  The dataset to download:

  `"epu_monthly"`

  :   (the default) The news-based index from 1900, sheet
      `Main News Index`.

  `"epu_three_component_monthly"`

  :   The legacy three-component index from 1985 and its components,
      sheet `Legacy Three Component EPU`.

- start_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the start date for the data. If not provided, the full
  dataset is returned.

- end_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the end date for the data. If not provided, the full
  dataset is returned.

- url:

  The URL of the Excel file with the EPU data.

## Value

A tibble sorted by `date` (the beginning of the month). For
`"epu_monthly"`, it has one more column, `epu` (the news-based index,
`News_Based_Policy_Uncert_Index`). For `"epu_three_component_monthly"`,
it has the columns `epu` (the three-component index,
`Three_Component_Index`), `epu_news` (its news-based component),
`fed_state_local_exp_disagreement` (disagreement among forecasters about
federal, state, and local government purchases), `cpi_disagreement`
(disagreement about inflation), and `tax_expiration` (the dollar value
of expiring tax provisions). The data is filtered by the specified date
range if `start_date` and `end_date` are provided.

## Details

The news-based index counts the articles in ten large US newspapers that
contain terms on the economy, policy, and uncertainty. It is normalized
to a mean of about 100 from 1985 to 2009. The source is an Excel file,
so the function requires the readxl package.

## References

Baker, S. R., Bloom, N., & Davis, S. J. (2016). Measuring economic
policy uncertainty. *Quarterly Journal of Economics*, 131(4), 1593-1636.
[doi:10.1093/qje/qjw024](https://doi.org/10.1093/qje/qjw024)

## See also

Other download functions:
[`download_data()`](https://r.tidy-finance.org/reference/download_data.md),
[`download_data_baker_wurgler()`](https://r.tidy-finance.org/reference/download_data_baker_wurgler.md),
[`download_data_constituents()`](https://r.tidy-finance.org/reference/download_data_constituents.md),
[`download_data_damodaran()`](https://r.tidy-finance.org/reference/download_data_damodaran.md),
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
  download_data_epu(start_date = "2020-01-01", end_date = "2020-12-31")
#> # A tibble: 12 × 2
#>    date         epu
#>    <date>     <dbl>
#>  1 2020-01-01  165.
#>  2 2020-02-01  216.
#>  3 2020-03-01  426.
#>  4 2020-04-01  401.
#>  5 2020-05-01  504.
#>  6 2020-06-01  300.
#>  7 2020-07-01  428.
#>  8 2020-08-01  263.
#>  9 2020-09-01  253.
#> 10 2020-10-01  306.
#> 11 2020-11-01  328.
#> 12 2020-12-01  327.
  download_data_epu("epu_three_component_monthly")
#> No `start_date` or `end_date` provided. Returning the full data set.
#> # A tibble: 503 × 6
#>    date         epu epu_news fed_state_local_exp_disagreement cpi_disagreement
#>    <date>     <dbl>    <dbl>                            <dbl>            <dbl>
#>  1 1985-01-01 125.     104.                              94.2             204.
#>  2 1985-02-01  99.0     78.3                            131.              136.
#>  3 1985-03-01 112.     101.                             132.              136.
#>  4 1985-04-01 103.      84.8                            131.              136.
#>  5 1985-05-01 120.      98.1                            139.              170.
#>  6 1985-06-01 133.     120.                             139.              170.
#>  7 1985-07-01 128.     111.                             140.              170.
#>  8 1985-08-01 127.     111.                             132.              170.
#>  9 1985-09-01 127.     111.                             132.              170.
#> 10 1985-10-01 116.      93.1                            131.              170.
#> # ℹ 493 more rows
#> # ℹ 1 more variable: tax_expiration <dbl>
# }
```
