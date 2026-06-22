source("utils.R")

library(jsonlite)
library(dplyr)
library(tibble)
library(purrr)

getCbondsIndex <- function(index_code,
                           start_date = NULL,
                           end_date = Sys.Date(),
                           api_key = NULL) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(date = as.Date(NA), value = NA_real_))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  date_seq <- seq(start_date, end_date, by = "day")
  formatted_dates <- format(date_seq, "%Y-%m-%d")

  fetchIndex <- function(date) {
    url <- paste0("https://cbonds.ru/api/indexes/", index_code, "/", date, "/getValue/")

    headers <- add_headers(
      "User-Agent" = paste(
        "Mozilla/5.0 (Linux; Android 11; SAMSUNG SM-G973U)",
        "AppleWebKit/537.36 (KHTML, like Gecko)",
        "SamsungBrowser/14.2 Chrome/87.0.4280.141 Mobile Safari/537.36"
      ),
      "Accept" = "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8"
    )
    if (!is.null(api_key)) {
      headers <- add_headers(Authorization = paste("Bearer", api_key))
    }

    response <- safeGet(url, headers, label = paste("Cbonds index", index_code, date))
    if (is.null(response) || status_code(response) == 403) {
      return(naTibble(date = as.Date(date), value = NA_real_))
    }

    content_text <- tryCatch(
      content(response, as = "text", encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(content_text) || content_text == "[]") {
      return(naTibble(date = as.Date(date), value = NA_real_))
    }

    json_data <- tryCatch(fromJSON(content_text), error = function(e) NULL)
    if (is.null(json_data) || is.null(json_data$CbondsIndexValue.numeric)) {
      return(naTibble(date = as.Date(date), value = NA_real_))
    }

    tibble(date = as.Date(date), value = as.numeric(json_data$CbondsIndexValue.numeric))
  }

  map(formatted_dates, fetchIndex) |> list_rbind()
}

getIfxCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 10, start_date = start_date, end_date = end_date, api_key = api_key)
}

getUralsCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 1594, start_date = start_date, end_date = end_date, api_key = api_key)
}

getBrentCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 624, start_date = start_date, end_date = end_date, api_key = api_key)
}

getWtiCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 26955, start_date = start_date, end_date = end_date, api_key = api_key)
}

getTtfGasCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 71489, start_date = start_date, end_date = end_date, api_key = api_key)
}

getXccyCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 8055, start_date = start_date, end_date = end_date, api_key = api_key)
}

getRviCbonds <- function(start_date = NULL, end_date = Sys.Date(), api_key = NULL) {
  getCbondsIndex(index_code = 9699, start_date = start_date, end_date = end_date, api_key = api_key)
}
