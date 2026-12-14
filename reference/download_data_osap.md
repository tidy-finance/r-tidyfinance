# Download and Process Open Source Asset Pricing Data

Downloads data from [Open Source Asset
Pricing](https://www.openassetpricing.com/data/) (OSAP): the monthly
long-short returns of the predictor portfolios, the signal
documentation, or the monthly firm-level predictors (signals). The
column names are converted to snake_case, dates are aligned to the
beginning of the month, and the data are optionally filtered by a date
range.

## Usage

``` r
download_data_osap(
  start_date = NULL,
  end_date = NULL,
  sheet_id = NULL,
  dataset = "long_short_returns",
  release = NULL,
  signals = NULL
)
```

## Arguments

- start_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the start date for the data. If not provided, the full
  dataset is returned. Ignored for `"signal_doc"`.

- end_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the end date for the data. If not provided, the full
  dataset is returned. Ignored for `"signal_doc"`.

- sheet_id:

  Optional. A character string with the Google Drive file ID of a wide
  CSV of monthly long-short returns, e.g.,
  `"10sOryk_ddjkXagaajTKUk1nwJs2ZLRiI"` for the October 2025 release
  (v2.0.0). If provided, the data are downloaded from Google Drive
  instead of Hugging Face, and `release` must not be set. Only for
  `"long_short_returns"`. Google Drive limits how often a shared file
  can be downloaded. When the limit is reached, Google Drive returns an
  error page instead of the data and the function returns an empty
  tibble. The limit is usually lifted within 24 hours.

- dataset:

  A character string with the dataset to download:
  `"long_short_returns"` (the default), `"signal_doc"`, `"predictors"`,
  or `"signed_predictors"`.

- release:

  A character string with the OSAP data release to download from Hugging
  Face. The default, `NULL`, is the October 2026 release (`"2026.10"`,
  v2.1.0). The other supported releases are `"2025.10"`, `"2024.10"`,
  `"2024.08"`, `"2023.08"`, `"2022.04"`, `"2022.03"`, `"2021.04"`, and
  `"2021.03"`. The releases of 2020 have no wide file of long-short
  returns or firm-level predictors.

- signals:

  Optional. A character vector of predictors to read for
  `"long_short_returns"`, `"predictors"`, and `"signed_predictors"`,
  using the OSAP names in the `acronym` column of `"signal_doc"`, e.g.,
  `"BM"` for the time series of a single factor or `c("BM", "Mom12m")`.
  If not provided, all predictors are returned.

## Value

A tibble containing the processed data. The column names are converted
to snake_case, the `date` column is aligned to the beginning of the
month, and the data is filtered by the specified date range if
`start_date` and `end_date` are provided. See Details for how the dates
of the predictors relate to the dates of the long-short returns.

## Details

The data come from the [OSAP dataset on Hugging
Face](https://huggingface.co/datasets/OpenSourceAP/CrossSection), which
keeps every data release on its own branch. `release` selects the
release. Releases up to October 2025 were also distributed on Google
Drive. Pass the Google Drive file ID of a wide CSV of long-short returns
to `sheet_id` to download it from Google Drive instead.

The datasets are:

- `"long_short_returns"`: monthly long-short returns of the predictor
  portfolios, constructed as in the original papers, with one column per
  predictor. The returns are in percent in the source file, so they are
  divided by 100 to obtain plain numeric (decimal) returns.

- `"signal_doc"`: the documentation of all predictors and placebos, one
  row per signal, e.g., its category, original paper, and sign. The
  `acronym` column holds the OSAP names of the signals, which `signals`
  takes. Available from release `"2022.03"`.

- `"predictors"`: the monthly firm-level predictors, with columns
  `permno`, `date`, and one column per predictor. The values are not
  scaled. `Price`, `Size`, and `STreversal` are not included because
  they require a WRDS subscription.

- `"signed_predictors"`: the same as `"predictors"`, but each predictor
  is multiplied by its sign in `"signal_doc"` so that a higher value
  implies a higher expected return.

The files of `"predictors"` and `"signed_predictors"` are about 2 GB.
The whole file is downloaded in either case, but `signals` reads only
the selected predictors into memory.

The dates of the predictors and the long-short returns differ by one
month. A predictor dated the first of a month is observed at the end of
that month and predicts the returns after it, while a long-short return
is dated the first of the month in which it is earned. To relate the
two, join the predictors of month `t` to the returns of month `t + 1`,
not on `date`.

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
[`download_data_pastor_stambaugh()`](https://r.tidy-finance.org/reference/download_data_pastor_stambaugh.md),
[`download_data_risk_free()`](https://r.tidy-finance.org/reference/download_data_risk_free.md),
[`download_data_stambaugh_yuan()`](https://r.tidy-finance.org/reference/download_data_stambaugh_yuan.md),
[`download_data_stock_prices()`](https://r.tidy-finance.org/reference/download_data_stock_prices.md),
[`download_factor_library_grid()`](https://r.tidy-finance.org/reference/download_factor_library_grid.md),
[`download_factor_library_ids()`](https://r.tidy-finance.org/reference/download_factor_library_ids.md)

## Examples

``` r
# \donttest{
  osap <- download_data_osap(
    start_date = "2020-01-01", end_date = "2020-06-30"
  )

  # An earlier release
  osap_2025 <- download_data_osap(release = "2025.10")
#> No `start_date` or `end_date` provided. Returning the full data set.

  # The time series of a single factor
  osap_bm <- download_data_osap(signals = "BM")
#> No `start_date` or `end_date` provided. Returning the full data set.

  # Signal documentation
  signal_doc <- download_data_osap(dataset = "signal_doc")
# }
if (FALSE) { # \dontrun{
  # Firm-level predictors (downloads about 2 GB)
  predictors <- download_data_osap(
    start_date = "2020-01-01",
    end_date = "2020-12-31",
    dataset = "signed_predictors",
    signals = c("BM", "Mom12m")
  )
} # }
```
