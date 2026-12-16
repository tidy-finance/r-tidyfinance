#' List Supported Indexes
#'
#' Returns a tibble containing information about supported financial indexes.
#' Each index is associated with a URL that points to the holdings of an
#' iShares ETF on the index: a CSV file for the US funds and TOPIX, and an
#' Excel 2003 XML workbook for the European funds. Additionally, each index has
#' a corresponding `skip` value, which indicates the number of preamble lines
#' in the CSV file. It is kept for compatibility;
#' [download_data_constituents()] detects the header row automatically.
#'
#' @returns A tibble with three columns:
#' \describe{
#'   \item{index}{The name of the financial index (e.g., "DAX", "S&P 500").}
#'   \item{url}{The URL to the file containing the holdings data for the
#'   index.}
#'   \item{skip}{The number of preamble lines in the CSV file. Kept for
#'   compatibility; the header row is detected automatically.}
#' }
#'
#' @family utility functions
#' @export
#'
#' @examples
#' supported_indexes <- list_supported_indexes()
#' print(supported_indexes)
#'
list_supported_indexes <- function() {
  # nolint start
  tribble(
    ~index                                                                                                                                                                                             ,
    ~url                                                                                                                                                                                               ,
    ~skip                                                                                                                                                                                              ,
    "DAX"                                                                                                                                                                                              ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251464&component=fundDownloadV2&userType=individual"                         ,
                                                                                                                                                                                                     2 ,
    "EURO STOXX 50"                                                                                                                                                                                    ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251783&component=fundDownloadV2&userType=individual"                ,
                                                                                                                                                                                                     2 ,
    "Dow Jones Industrial Average"                                                                                                                                                                     ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251770&component=fundDownloadV2&userType=individual" ,
                                                                                                                                                                                                     2 ,
    "Russell 1000"                                                                                                                                                                                     ,
    "https://www.ishares.com/us/products/239707/ishares-russell-1000-etf/latest-holdings.csv"                                ,
                                                                                                                                                                                                     9 ,
    "Russell 2000"                                                                                                                                                                                     ,
    "https://www.ishares.com/us/products/239710/ishares-russell-2000-etf/latest-holdings.csv"                                ,
                                                                                                                                                                                                     9 ,
    "Russell 3000"                                                                                                                                                                                     ,
    "https://www.ishares.com/us/products/239714/ishares-russell-3000-etf/latest-holdings.csv"                                ,
                                                                                                                                                                                                     9 ,
    "S&P 100"                                                                                                                                                                                          ,
    "https://www.ishares.com/us/products/239723/ishares-sp-100-etf/latest-holdings.csv"                                      ,
                                                                                                                                                                                                     9 ,
    "S&P 500"                                                                                                                                                                                          ,
    "https://www.ishares.com/us/products/239726/ishares-core-sp-500-etf/latest-holdings.csv"                    ,
                                                                                                                                                                                                     9 ,
    "Nasdaq 100"                                                                                                                                                                                       ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251896&component=fundDownloadV2&userType=individual"                    ,
                                                                                                                                                                                                     2 ,
    "FTSE 100"                                                                                                                                                                                         ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251795&component=fundDownloadV2&userType=individual"                    ,
                                                                                                                                                                                                     2 ,
    "MSCI World"                                                                                                                                                                                       ,
    "https://www.ishares.com/us/products/239696/ishares-msci-world-etf/latest-holdings.csv"                  ,
                                                                                                                                                                                                     9 ,
    "Nikkei 225"                                                                                                                                                                                       ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=253742&component=fundDownloadV2&userType=individual"                          ,
                                                                                                                                                                                                     2 ,
    "TOPIX"                                                                                                                                                                                            ,
    "https://www.blackrock.com/jp/individual-en/en/products/279438/fund/1480664184455.ajax?fileType=csv&fileName=1475_holdings&dataType=fund"                                                          ,
                                                                                                                                                                                                     2 ,
    "STOXX Europe 600"                                                                                                                                                                                 ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251931&component=fundDownloadV2&userType=individual"             ,
                                                                                                                                                                                                     2 ,
    "MDAX"                                                                                                                                                                                             ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251845&component=fundDownloadV2&userType=individual"                         ,
                                                                                                                                                                                                     2 ,
    "TecDAX"                                                                                                                                                                                           ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251975&component=fundDownloadV2&userType=individual"                       ,
                                                                                                                                                                                                     2 ,
    "MSCI Emerging Markets"                                                                                                                                                                            ,
    "https://www.ishares.com/us/products/239637/ishares-msci-emerging-markets-etf/latest-holdings.csv"       ,
                                                                                                                                                                                                     9 ,
    "MSCI Europe"                                                                                                                                                                                      ,
    "https://www.blackrock.com/varnish-api/uk-retail01-product-data/product-data/api/v1/get-fund-document?appType=PRODUCT_PAGE&appSubType=ISHARES&targetSite=de-ishares-v2&locale=de_DE&portfolioId=251860&component=fundDownloadV2&userType=individual"                 ,
                                                                                                                                                                                                     2 ,
    "MSCI ACWI"                                                                                                                                                                                        ,
    "https://www.ishares.com/us/products/239600/ishares-msci-acwi-etf/latest-holdings.csv"                                  ,
                                                                                                                                                                                                     9 ,
    "S&P SmallCap 600"                                                                                                                                                                                 ,
    "https://www.ishares.com/us/products/239774/ishares-core-sp-smallcap-etf/latest-holdings.csv"                             ,
                                                                                                                                                                                                     9
  )
  # nolint end
}
