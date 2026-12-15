# Download and Process Data Based on Domain and Dataset

Downloads and processes data based on the specified domain (e.g.,
Fama-French factors, Global Q factors, or macro predictors), dataset,
and date range. This function checks if the specified domain is
supported and then delegates to the appropriate function for downloading
and processing the data.

## Usage

``` r
download_data(
  domain = NULL,
  dataset = NULL,
  start_date = NULL,
  end_date = NULL,
  type = deprecated(),
  ...
)
```

## Arguments

- domain:

  The domain of the dataset to download, using the names returned by
  [`list_supported_datasets()`](https://r.tidy-finance.org/reference/list_supported_datasets.md):
  `"Fama-French"`, `"Global Q"`, `"Goyal-Welch"`, `"WRDS"`,
  `"Pseudo Data"`, `"Index Constituents"`, `"FRED"`, `"Stock Prices"`,
  `"Open Source Asset Pricing"`, `"Global Factor Data"`,
  `"Pastor-Stambaugh"`, `"Stambaugh-Yuan"`, `"Baker-Wurgler"`,
  `"Economic Policy Uncertainty"`, `"Ludvigson"`, `"Damodaran"`, or
  `"Tidy Finance"`. Use `"Pseudo Data"` to obtain pseudo data with the
  same schema as `"WRDS"` for testing or rendering without a WRDS
  subscription. The previous machine-readable names (e.g.,
  `"famafrench"`, `"wrds"`, `"pseudo"`, `"tidyfinance"`) are deprecated
  but still accepted.

- dataset:

  Optional. The specific dataset to download within the domain.

- start_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the start date for the data. If not provided, the full
  dataset or a subset is returned, depending on the dataset type.

- end_date:

  Optional. A character string or Date object in "YYYY-MM-DD" format
  specifying the end date for the data. If not provided, the full
  dataset or a subset is returned, depending on the dataset type.

- type:

  **\[deprecated\]** Use `domain` and `dataset` instead.

- ...:

  Additional arguments passed to specific download functions depending
  on the `domain`. For instance, if `domain` is `"Index Constituents"`,
  arguments are passed to
  [`download_data_constituents()`](https://r.tidy-finance.org/reference/download_data_constituents.md).
  If `domain` is `"Global Factor Data"`, the `dataset` argument and
  arguments such as `region`, `factors`, `classification`, `frequency`,
  and `weighting` are passed to
  [`download_data_jkp()`](https://r.tidy-finance.org/reference/download_data_jkp.md).
  If `domain` is `"Tidy Finance"` and `dataset` is `"factor_library"` or
  `"factor_library_costs"`, arguments are either filter inputs (e.g.,
  `sorting_variable`, `rebalancing`, `fill_all`) or an explicit `ids`
  vector that bypasses the grid filter and downloads the specified
  portfolios directly. `revision` and `grid_revision` pin the factor
  library datasets to a release, and `"factor_library_persistence"`
  takes an optional `sorting_variable`; see
  [`download_data_huggingface()`](https://r.tidy-finance.org/reference/download_data_huggingface.md)
  for details. If `domain` is `"Damodaran"`, arguments such as `region`
  and `year` are passed to
  [`download_data_damodaran()`](https://r.tidy-finance.org/reference/download_data_damodaran.md),
  which selects years via `year` instead of `start_date` and `end_date`.
  If `domain` is `"Open Source Asset Pricing"`, `dataset` is one of
  `"long_short_returns"` (the default), `"signal_doc"`, `"predictors"`,
  or `"signed_predictors"`, `release` selects the data release on
  Hugging Face, `signals` selects factors or predictors, and `sheet_id`
  downloads long-short returns from Google Drive instead; see
  [`download_data_osap()`](https://r.tidy-finance.org/reference/download_data_osap.md).
  If `domain` is `"WRDS"` or `"Pseudo Data"`, `quiet = TRUE` suppresses
  the messages about the WRDS connection and the download progress, or
  the pseudo-data notice.

## Value

A tibble with processed data, including dates and the relevant financial
metrics, filtered by the specified date range.

## See also

Other download functions:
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
[`download_data_stock_prices()`](https://r.tidy-finance.org/reference/download_data_stock_prices.md),
[`download_factor_library_grid()`](https://r.tidy-finance.org/reference/download_factor_library_grid.md),
[`download_factor_library_ids()`](https://r.tidy-finance.org/reference/download_factor_library_ids.md)

## Examples

``` r
# \donttest{
download_data(
  "Fama-French",
  "Fama/French 5 Factors (2x3) [Daily]",
  "2000-01-01",
  "2020-12-31"
)
#> # A tibble: 5,284 × 7
#>    date       mkt_excess     smb     hml     rmw     cma risk_free
#>    <date>          <dbl>   <dbl>   <dbl>   <dbl>   <dbl>     <dbl>
#>  1 2000-01-03    -0.0071 -0.0009 -0.0131 -0.0146 -0.0071    0.0002
#>  2 2000-01-04    -0.0406  0.0034  0.0207  0.0053  0.0136    0.0002
#>  3 2000-01-05    -0.0009  0.0035 -0.0005  0.0044  0.0114    0.0002
#>  4 2000-01-06    -0.0074 -0.0003  0.0124  0.0064  0.0122    0.0002
#>  5 2000-01-07     0.0321 -0.0089 -0.0157 -0.0083 -0.0099    0.0002
#>  6 2000-01-10     0.0175  0.0043 -0.0135 -0.022  -0.0024    0.0002
#>  7 2000-01-11    -0.0171  0.0034  0.0092  0.009   0.012     0.0002
#>  8 2000-01-12    -0.0069 -0.0022  0.0074  0.0041  0.0085    0.0002
#>  9 2000-01-13     0.0159  0.0048 -0.0084 -0.0172 -0.0102    0.0002
#> 10 2000-01-14     0.0114  0.0022 -0.0048 -0.0035 -0.0059    0.0002
#> # ℹ 5,274 more rows
download_data("Goyal-Welch", "monthly", "2000-01-01", "2020-12-31")
#> # A tibble: 252 × 15
#>    date        rp_div    dp    dy    ep    de    svar    bm    ntis    tbl
#>    <date>       <dbl> <dbl> <dbl> <dbl> <dbl>   <dbl> <dbl>   <dbl>  <dbl>
#>  1 2000-01-01 -0.0243 -4.42 -4.48 -3.35 -1.08 0.00521 0.155 0.0254  0.0532
#>  2 2000-02-01  0.0866 -4.40 -4.42 -3.31 -1.09 0.00300 0.167 0.0274  0.0555
#>  3 2000-03-01 -0.0355 -4.49 -4.40 -3.38 -1.11 0.00668 0.150 0.0183  0.0569
#>  4 2000-04-01 -0.0269 -4.46 -4.49 -3.34 -1.12 0.00794 0.153 0.0119  0.0566
#>  5 2000-05-01  0.0194 -4.44 -4.46 -3.32 -1.13 0.00519 0.156 0.00918 0.0579
#>  6 2000-06-01 -0.0212 -4.47 -4.44 -3.33 -1.13 0.00236 0.157 0.00712 0.0569
#>  7 2000-07-01  0.0532 -4.46 -4.47 -3.30 -1.15 0.00207 0.156 0.00471 0.0596
#>  8 2000-08-01 -0.0595 -4.52 -4.46 -3.35 -1.17 0.00104 0.146 0.00467 0.0609
#>  9 2000-09-01 -0.0105 -4.48 -4.53 -3.29 -1.19 0.00160 0.154 0.00447 0.06  
#> 10 2000-10-01 -0.0876 -4.47 -4.48 -3.30 -1.17 0.00557 0.149 0.00374 0.0611
#> # ℹ 242 more rows
#> # ℹ 5 more variables: lty <dbl>, ltr <dbl>, tms <dbl>, dfy <dbl>, infl <dbl>
download_data("Index Constituents", index = "S&P 500")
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
download_data("FRED", series = c("GDP", "CPIAUCNS"))
#> No `start_date` or `end_date` provided. Returning the full data set.
#> Downloading series ■■■■■■■■■■■■■■■■                  50% | ETA:  9s
#> Downloading series ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> # A tibble: 1,686 × 3
#>    date       series value
#>    <date>     <chr>  <dbl>
#>  1 1947-01-01 GDP     243.
#>  2 1947-04-01 GDP     246.
#>  3 1947-07-01 GDP     250.
#>  4 1947-10-01 GDP     260.
#>  5 1948-01-01 GDP     266.
#>  6 1948-04-01 GDP     273.
#>  7 1948-07-01 GDP     279.
#>  8 1948-10-01 GDP     280.
#>  9 1949-01-01 GDP     275.
#> 10 1949-04-01 GDP     271.
#> # ℹ 1,676 more rows
download_data("FRED", "FRED-MD")
#> # A tibble: 801 × 127
#>    date         RPI W875RX1 DPCERA3M086SBEA CMRMTSPLx RETAILx INDPRO IPFPNSS
#>    <date>     <dbl>   <dbl>           <dbl>     <dbl>   <dbl>  <dbl>   <dbl>
#>  1 1959-01-01 2584.   2426             15.2   276677.  17689.   22.0    23.4
#>  2 1959-02-01 2594.   2435.            15.3   278714.  17819.   22.4    23.7
#>  3 1959-03-01 2610.   2453.            15.5   277775.  17968.   22.7    23.8
#>  4 1959-04-01 2627.   2470             15.4   283363.  17979.   23.2    24.2
#>  5 1959-05-01 2643.   2486.            15.6   285307.  18120.   23.5    24.4
#>  6 1959-06-01 2651.   2494.            15.7   285280.  18285.   23.6    24.6
#>  7 1959-07-01 2649.   2492             15.6   288768.  18279.   23.0    24.6
#>  8 1959-08-01 2634.   2478.            15.7   273993.  18395.   22.2    24.4
#>  9 1959-09-01 2636.   2478.            15.9   278039.  18155.   22.2    24.3
#> 10 1959-10-01 2640.   2481.            15.8   278490.  18288.   22.0    24.2
#> # ℹ 791 more rows
#> # ℹ 119 more variables: IPFINAL <dbl>, IPCONGD <dbl>, IPDCONGD <dbl>,
#> #   IPNCONGD <dbl>, IPBUSEQ <dbl>, IPMAT <dbl>, IPDMAT <dbl>, IPNMAT <dbl>,
#> #   IPMANSICS <dbl>, IPB51222S <dbl>, IPFUELS <dbl>, CUMFNS <dbl>, HWI <dbl>,
#> #   HWIURATIO <dbl>, CLF16OV <dbl>, CE16OV <dbl>, UNRATE <dbl>, UEMPMEAN <dbl>,
#> #   UEMPLT5 <dbl>, UEMP5TO14 <dbl>, UEMP15OV <dbl>, UEMP15T26 <dbl>,
#> #   UEMP27OV <dbl>, CLAIMSx <dbl>, PAYEMS <dbl>, USGOOD <dbl>, …
download_data("FRED", "FRED-MD", transform = TRUE)
#> # A tibble: 801 × 127
#>    date             RPI   W875RX1 DPCERA3M086SBEA  CMRMTSPLx   RETAILx   INDPRO
#>    <date>         <dbl>     <dbl>           <dbl>      <dbl>     <dbl>    <dbl>
#>  1 1959-01-01 NA        NA               NA       NA         NA        NA      
#>  2 1959-02-01  0.00388   0.00362          0.0103   0.00734    0.00731   0.0194 
#>  3 1959-03-01  0.00646   0.00732          0.00940 -0.00337    0.00832   0.0143 
#>  4 1959-04-01  0.00651   0.00703         -0.00362  0.0199     0.000616  0.0211 
#>  5 1959-05-01  0.00580   0.00662          0.0120   0.00684    0.00780   0.0150 
#>  6 1959-06-01  0.00307   0.00301          0.00364 -0.0000968  0.00906   0.00114
#>  7 1959-07-01 -0.000580 -0.000762        -0.00339  0.0122    -0.000330 -0.0242 
#>  8 1959-08-01 -0.00565  -0.00575          0.00600 -0.0525     0.00636  -0.0345 
#>  9 1959-09-01  0.000763  0                0.0100   0.0147    -0.0132   -0.00121
#> 10 1959-10-01  0.00127   0.00117         -0.00683  0.00162    0.00729  -0.00729
#> # ℹ 791 more rows
#> # ℹ 120 more variables: IPFPNSS <dbl>, IPFINAL <dbl>, IPCONGD <dbl>,
#> #   IPDCONGD <dbl>, IPNCONGD <dbl>, IPBUSEQ <dbl>, IPMAT <dbl>, IPDMAT <dbl>,
#> #   IPNMAT <dbl>, IPMANSICS <dbl>, IPB51222S <dbl>, IPFUELS <dbl>,
#> #   CUMFNS <dbl>, HWI <dbl>, HWIURATIO <dbl>, CLF16OV <dbl>, CE16OV <dbl>,
#> #   UNRATE <dbl>, UEMPMEAN <dbl>, UEMPLT5 <dbl>, UEMP5TO14 <dbl>,
#> #   UEMP15OV <dbl>, UEMP15T26 <dbl>, UEMP27OV <dbl>, CLAIMSx <dbl>, …
download_data("FRED", "FRED-QD", vintage = "2020-03")
#> # A tibble: 244 × 249
#>    date       vintage GDPC1 PCECC96 PCDGx PCESVx PCNDx GPDIC1  FPIx
#>    <date>     <chr>   <dbl>   <dbl> <dbl>  <dbl> <dbl>  <dbl> <dbl>
#>  1 1959-03-01 2020-03 3122.   1924.  76.6  1228.  709.   341.  341.
#>  2 1959-06-01 2020-03 3192.   1953.  79.5  1247.  714.   367.  351.
#>  3 1959-09-01 2020-03 3195.   1974.  81.0  1264.  717.   343.  355.
#>  4 1959-12-01 2020-03 3204.   1976.  77.2  1279.  722.   355.  351.
#>  5 1960-03-01 2020-03 3276.   1995.  79.7  1290.  723.   390.  362.
#>  6 1960-06-01 2020-03 3258.   2020.  81.5  1305.  731.   354.  356.
#>  7 1960-09-01 2020-03 3274.   2012.  80.8  1303.  727.   353.  348.
#>  8 1960-12-01 2020-03 3232.   2015.  78.8  1316.  728.   314.  347.
#>  9 1961-03-01 2020-03 3254.   2014.  74.5  1329.  732.   322.  344.
#> 10 1961-06-01 2020-03 3309.   2044.  76.0  1348.  742.   345.  350.
#> # ℹ 234 more rows
#> # ℹ 240 more variables: Y033RC1Q027SBEAx <dbl>, PNFIx <dbl>, PRFIx <dbl>,
#> #   A014RE1Q156NBEA <dbl>, GCEC1 <dbl>, A823RL1Q225SBEA <dbl>, FGRECPTx <dbl>,
#> #   SLCEx <dbl>, EXPGSC1 <dbl>, IMPGSC1 <dbl>, DPIC96 <dbl>, OUTNFB <dbl>,
#> #   OUTBS <dbl>, OUTMS <dbl>, INDPRO <dbl>, IPFINAL <dbl>, IPCONGD <dbl>,
#> #   IPMAT <dbl>, IPDMAT <dbl>, IPNMAT <dbl>, IPDCONGD <dbl>, IPB51110SQ <dbl>,
#> #   IPNCONGD <dbl>, IPBUSEQ <dbl>, IPB51220SQ <dbl>, TCU <dbl>, CUMFNS <dbl>, …
download_data("Stock Prices", symbols = c("AAPL", "MSFT"))
#> No `start_date` or `end_date` provided. Using the range 2024-12-15 to
#> 2025-12-15 to avoid downloading large amounts of data.
#> # A tibble: 500 × 8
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
#> # ℹ 490 more rows
download_data(
  "Baker-Wurgler",
  "sentiment_monthly",
  "2020-01-01",
  "2020-12-31"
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
download_data(
  "Economic Policy Uncertainty",
  "epu_monthly",
  "2020-01-01",
  "2020-12-31"
)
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
download_data(
  "Ludvigson",
  "uncertainty_monthly",
  "2020-01-01",
  "2020-12-31",
  horizon = 12
)
#> # A tibble: 12 × 4
#>    date       unc_macro unc_fin unc_real
#>    <date>         <dbl>   <dbl>    <dbl>
#>  1 2020-01-01      1.02    1.06    0.997
#>  2 2020-02-01      1.07    1.09    1.04 
#>  3 2020-03-01      1.14    1.11    1.11 
#>  4 2020-04-01      1.16    1.10    1.12 
#>  5 2020-05-01      1.16    1.08    1.14 
#>  6 2020-06-01      1.14    1.06    1.11 
#>  7 2020-07-01      1.10    1.05    1.08 
#>  8 2020-08-01      1.07    1.05    1.06 
#>  9 2020-09-01      1.05    1.05    1.04 
#> 10 2020-10-01      1.02    1.05    1.03 
#> 11 2020-11-01      1.01    1.05    1.02 
#> 12 2020-12-01      1.01    1.04    1.02 
download_data("Damodaran", "wacc", region = "europe", year = 2020:2024)
#> # A tibble: 480 × 14
#>    region  year industry  number_of_firms  beta cost_of_equity equity_to_capital
#>    <chr>  <int> <chr>               <int> <dbl>          <dbl>             <dbl>
#>  1 europe  2020 Advertis…              82 0.935         0.0613             0.623
#>  2 europe  2020 Aerospac…              51 1.15          0.0734             0.780
#>  3 europe  2020 Air Tran…              39 1.54          0.0947             0.494
#>  4 europe  2020 Apparel               124 1.11          0.0710             0.846
#>  5 europe  2020 Auto & T…              27 1.43          0.0887             0.357
#>  6 europe  2020 Auto Par…              57 1.44          0.0893             0.670
#>  7 europe  2020 Bank (Mo…             124 1.24          0.0780             0.124
#>  8 europe  2020 Banks (R…              68 0.560         0.0404             0.240
#>  9 europe  2020 Beverage…              50 0.622         0.0439             0.678
#> 10 europe  2020 Beverage…              16 0.761         0.0516             0.773
#> # ℹ 470 more rows
#> # ℹ 7 more variables: sd_stock <dbl>, cost_of_debt <dbl>, tax_rate <dbl>,
#> #   after_tax_cost_of_debt <dbl>, debt_to_capital <dbl>, wacc <dbl>,
#> #   wacc_local <dbl>
download_data(
  "Tidy Finance",
  "risk_free",
  "2020-01-01",
  "2020-12-31"
)
#> # A data frame: 12 × 2
#>    date       risk_free
#>    <date>         <dbl>
#>  1 2020-01-01 0.00129  
#>  2 2020-02-01 0.00121  
#>  3 2020-03-01 0.0000338
#>  4 2020-04-01 0.0000845
#>  5 2020-05-01 0.000110 
#>  6 2020-06-01 0.000110 
#>  7 2020-07-01 0.0000760
#>  8 2020-08-01 0.0000676
#>  9 2020-09-01 0.0000676
#> 10 2020-10-01 0.0000676
#> 11 2020-11-01 0.0000676
#> 12 2020-12-01 0.0000676
download_data(
  "Tidy Finance",
  "high_frequency_sp500",
  "2007-07-26",
  "2007-07-27"
)
#> # A tibble: 9,360 × 14
#>    ts                  midquote signed_volume trading_volume depth0_ask
#>    <dttm>                 <dbl>         <dbl>          <dbl>      <dbl>
#>  1 2007-07-26 09:30:05     150.         40602      11565577.     13758.
#>  2 2007-07-26 09:30:10     150.        -12970       3017263.     10860.
#>  3 2007-07-26 09:30:15     150.        -23951       6108290.     12314.
#>  4 2007-07-26 09:30:20     150.         74830      21820258.     14057.
#>  5 2007-07-26 09:30:25     150.         -4900        931698      15307.
#>  6 2007-07-26 09:30:30     150.         -4400        661077       5314.
#>  7 2007-07-26 09:30:35     150.        -12000       2102820       3189.
#>  8 2007-07-26 09:30:40     150.         38927      12384621.      6236.
#>  9 2007-07-26 09:30:45     150.        -14671       3105370.      9272.
#> 10 2007-07-26 09:30:50     150.          5219       5518370.      5698.
#> # ℹ 9,350 more rows
#> # ℹ 9 more variables: depth0_bid <dbl>, depth5_ask <dbl>, depth5_bid <dbl>,
#> #   spread <dbl>, midpoint_volume <dbl>, n_messages <int>, n_trades <int>,
#> #   halted <lgl>, depth5_truncated <lgl>
download_data(
  "Tidy Finance",
  "factor_library",
  sorting_variable = "high52",
  rebalancing = "annual"
)
#> No `start_date` or `end_date` provided. Returning the full data set.
#> # A data frame: 1,572 × 22
#>        id date            ret sorting_variable min_size_quantile min_stock_price
#>     <int> <date>        <dbl> <chr>                        <dbl>           <dbl>
#>  1 2.53e6 1960-07-01 -0.0149  high52                         0.2              NA
#>  2 2.53e6 1960-08-01  0.00224 high52                         0.2              NA
#>  3 2.53e6 1960-09-01  0.00446 high52                         0.2              NA
#>  4 2.53e6 1960-10-01  0.0252  high52                         0.2              NA
#>  5 2.53e6 1960-11-01 -0.0109  high52                         0.2              NA
#>  6 2.53e6 1960-12-01  0.0203  high52                         0.2              NA
#>  7 2.53e6 1961-01-01 -0.0512  high52                         0.2              NA
#>  8 2.53e6 1961-02-01  0.0205  high52                         0.2              NA
#>  9 2.53e6 1961-03-01  0.00732 high52                         0.2              NA
#> 10 2.53e6 1961-04-01 -0.00829 high52                         0.2              NA
#> # ℹ 1,562 more rows
#> # ℹ 16 more variables: min_listing_age <int>, exclude_financials <lgl>,
#> #   exclude_utilities <lgl>, exclude_negative_book_equity <lgl>,
#> #   exclude_negative_earnings <lgl>, sorting_variable_lag <chr>,
#> #   rebalancing <chr>, n_portfolios_main <dbl>, sorting_method <chr>,
#> #   breakpoints_min_size_threshold <dbl>, n_portfolios_secondary <dbl>,
#> #   breakpoints_exchanges <chr>, weighting_scheme <chr>, is_osap_path <lgl>, …
download_data("Tidy Finance", "factor_library", ids = c(1L, 2L, 3L))
#> No `start_date` or `end_date` provided. Returning the full data set.
#> # A data frame: 2,376 × 22
#>       id date         ret sorting_variable min_size_quantile min_stock_price
#>    <int> <date>     <dbl> <chr>                        <dbl>           <dbl>
#>  1     1 1960-01-01     0 abnormalaccruals                NA              NA
#>  2     1 1960-02-01     0 abnormalaccruals                NA              NA
#>  3     1 1960-03-01     0 abnormalaccruals                NA              NA
#>  4     1 1960-04-01     0 abnormalaccruals                NA              NA
#>  5     1 1960-05-01     0 abnormalaccruals                NA              NA
#>  6     1 1960-06-01     0 abnormalaccruals                NA              NA
#>  7     1 1960-07-01     0 abnormalaccruals                NA              NA
#>  8     1 1960-08-01     0 abnormalaccruals                NA              NA
#>  9     1 1960-09-01     0 abnormalaccruals                NA              NA
#> 10     1 1960-10-01     0 abnormalaccruals                NA              NA
#> # ℹ 2,366 more rows
#> # ℹ 16 more variables: min_listing_age <int>, exclude_financials <lgl>,
#> #   exclude_utilities <lgl>, exclude_negative_book_equity <lgl>,
#> #   exclude_negative_earnings <lgl>, sorting_variable_lag <chr>,
#> #   rebalancing <chr>, n_portfolios_main <dbl>, sorting_method <chr>,
#> #   breakpoints_min_size_threshold <dbl>, n_portfolios_secondary <dbl>,
#> #   breakpoints_exchanges <chr>, weighting_scheme <chr>, is_osap_path <lgl>, …
download_data(
  "Tidy Finance",
  "factor_library_costs",
  sorting_variable = "bm"
)
#> No `start_date` or `end_date` provided. Returning the full data set.
#> # A data frame: 1,584 × 32
#>         id date       turnover cost_quoted cost_gibbs cost_high_low
#>      <int> <date>        <dbl>       <dbl>      <dbl>         <dbl>
#>  1 2160626 1960-01-01  1                NA  0.00390       0.00343  
#>  2 2160626 1960-02-01  0.0474           NA  0.000389      0.000279 
#>  3 2160626 1960-03-01  0.00973          NA  0.0000648     0.0000661
#>  4 2160626 1960-04-01  0.0319           NA  0.000163      0.0000839
#>  5 2160626 1960-05-01  0.0783           NA  0.000313      0.000227 
#>  6 2160626 1960-06-01  0.176            NA  0.00104       0.000901 
#>  7 2160626 1960-07-01  0.0204           NA  0.000158      0.000130 
#>  8 2160626 1960-08-01  0.0338           NA  0.000234      0.000195 
#>  9 2160626 1960-09-01  0.0190           NA  0.000127      0.0000810
#> 10 2160626 1960-10-01  0.0206           NA  0.000139      0.0000946
#> # ℹ 1,574 more rows
#> # ℹ 26 more variables: cost_close_high_low <dbl>, cost_edge <dbl>,
#> #   cost_vov <dbl>, cost_composite_spread <dbl>, cost_hierarchy_spread <dbl>,
#> #   impact <dbl>, microcap_share <dbl>, sorting_variable <chr>,
#> #   min_size_quantile <dbl>, min_stock_price <dbl>, min_listing_age <int>,
#> #   exclude_financials <lgl>, exclude_utilities <lgl>,
#> #   exclude_negative_book_equity <lgl>, exclude_negative_earnings <lgl>, …
download_data("Tidy Finance", "factor_library_grid")
#> # A data frame: 4,105,728 × 20
#>       id sorting_variable min_size_quantile min_stock_price min_listing_age
#>    <int> <chr>                        <dbl>           <dbl>           <int>
#>  1     1 abnormalaccruals                NA              NA              NA
#>  2     2 abnormalaccruals                NA              NA              NA
#>  3     3 abnormalaccruals                NA              NA              NA
#>  4     4 abnormalaccruals                NA              NA              NA
#>  5     5 abnormalaccruals                NA              NA              NA
#>  6     6 abnormalaccruals                NA              NA              NA
#>  7     7 abnormalaccruals                NA              NA              NA
#>  8     8 abnormalaccruals                NA              NA              NA
#>  9     9 abnormalaccruals                NA              NA              NA
#> 10    10 abnormalaccruals                NA              NA              NA
#> # ℹ 4,105,718 more rows
#> # ℹ 15 more variables: exclude_financials <lgl>, exclude_utilities <lgl>,
#> #   exclude_negative_book_equity <lgl>, exclude_negative_earnings <lgl>,
#> #   sorting_variable_lag <chr>, rebalancing <chr>, n_portfolios_main <dbl>,
#> #   sorting_method <chr>, breakpoints_min_size_threshold <dbl>,
#> #   n_portfolios_secondary <dbl>, breakpoints_exchanges <chr>,
#> #   weighting_scheme <chr>, is_osap_path <lgl>, is_jkp_path <lgl>, …
download_data(
  "Tidy Finance",
  "factor_library_persistence",
  sorting_variable = "bm"
)
#> No `start_date` or `end_date` provided. Returning the full data set.
#> # A data frame: 6,336 × 5
#>    sorting_variable sorting_variable_lag rebalancing date       persistence
#>    <chr>            <chr>                <chr>       <date>           <dbl>
#>  1 bm               1m                   annual      1960-01-01      NA    
#>  2 bm               1m                   annual      1960-02-01      NA    
#>  3 bm               1m                   annual      1960-03-01      NA    
#>  4 bm               1m                   annual      1960-04-01      NA    
#>  5 bm               1m                   annual      1960-05-01      NA    
#>  6 bm               1m                   annual      1960-06-01      NA    
#>  7 bm               1m                   annual      1960-07-01       1    
#>  8 bm               1m                   annual      1960-08-01       0.999
#>  9 bm               1m                   annual      1960-09-01       0.999
#> 10 bm               1m                   annual      1960-10-01       0.998
#> # ℹ 6,326 more rows
# }
```
