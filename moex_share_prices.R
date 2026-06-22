source("utils.R")

library(xml2)
library(dplyr)
library(tibble)
library(purrr)
library(jsonlite)
library(tidyr)
library(lubridate)

getRecentStockPrices <- function(tickers) {
  tickers <- as.character(tickers)
  today_date <- Sys.Date()

  map(tickers, function(ticker) {
    empty <- naTibble(
      ticker = ticker,
      price = NA_real_,
      time = NA_character_,
      shortname = NA_character_,
      secname = NA_character_
    )

    url <- paste0(
      "https://iss.moex.com/iss/engines/stock/markets/shares/securities/",
      ticker, ".xml"
    )
    response <- safeGet(url, label = paste("MOEX stock", ticker))
    if (is.null(response)) {
      return(empty)
    }

    content_text <- tryCatch(
      content(response, as = "text", encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(content_text)) {
      return(empty)
    }

    doc <- tryCatch(read_xml(content_text), error = function(e) NULL)
    if (is.null(doc)) {
      return(empty)
    }

    rows_marketdata <- xml_find_all(doc, "//data[@id='marketdata']/rows/row")
    rows_securities <- xml_find_all(doc, "//data[@id='securities']/rows/row")

    if (length(rows_marketdata) == 0 && length(rows_securities) == 0) {
      return(empty)
    }

    market_data <- rows_marketdata |>
      map(\(row) {
        tibble(
          BOARDID = xml_attr(row, "BOARDID"),
          price = as.numeric(xml_attr(row, "LAST")),
          time = xml_attr(row, "TIME"),
          date = xml_attr(row, "SYSTIME") |> as_datetime() |> as_date()
        )
      }) |>
      list_rbind() |>
      filter(BOARDID == "TQBR", !is.na(price))

    security_data <- rows_securities |>
      map(\(row) {
        tibble(
          BOARDID = xml_attr(row, "BOARDID"),
          shortname = xml_attr(row, "SHORTNAME"),
          secname = xml_attr(row, "SECNAME")
        )
      }) |>
      list_rbind() |>
      filter(BOARDID == "TQBR") |>
      slice(1)

    shortname <- security_data$shortname |>
      first() |>
      coalesce(NA)
    secname <- security_data$secname |>
      first() |>
      coalesce(NA)

    if (nrow(market_data) == 0) {
      return(naTibble(
        ticker = ticker,
        price = NA_real_,
        time = NA_character_,
        shortname = shortname,
        secname = secname
      ))
    }

    market_row <- market_data |>
      filter(date == today_date) |>
      slice(1)

    if (nrow(market_row) == 0) {
      market_row <- market_data |>
        arrange(desc(date)) |>
        slice(1)
    }

    tibble(
      ticker = ticker,
      price = market_row$price |> first() |> coalesce(NA_real_),
      time = market_row$time |> first() |> coalesce(NA_character_),
      shortname = shortname,
      secname = secname
    )
  }) |>
    list_rbind()
}

getHistoricStockPrices <- function(tickers = c("SBER", "GAZP", "T"),
                                   start_date = NULL,
                                   end_date = Sys.Date()) {
  dates <- parseDateRange(start_date, end_date, default_days = 4L)
  if (is.null(dates)) {
    return(naTibble(
      date = as.Date(NA),
      ticker = tickers,
      price = NA_real_
    ))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  start_str <- format(start_date, "%Y-%m-%d")
  end_str <- format(end_date, "%Y-%m-%d")
  tickers <- as.character(tickers)
  all_data <- list()

  for (ticker in tickers) {
    base_url <- paste0(
      "https://iss.moex.com/iss/history/engines/stock/markets/shares/securities/",
      ticker, ".json"
    )

    response <- safeGet(
      base_url,
      query = list(from = start_str, till = end_str),
      label = paste("MOEX stock hist", ticker)
    )
    if (is.null(response)) {
      next
    }

    data_json <- tryCatch(
      content(response, as = "text", encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(data_json)) {
      next
    }

    data_list <- tryCatch(fromJSON(data_json), error = function(e) NULL)
    if (is.null(data_list) || is.null(data_list$history$data) || length(data_list$history$data) == 0) {
      next
    }

    df <- as.data.frame(data_list$history$data)
    if (!is.null(data_list$history$columns)) {
      colnames(df) <- data_list$history$columns
    }

    if ("TRADEDATE" %in% colnames(df) && "CLOSE" %in% colnames(df) && "BOARDID" %in% colnames(df)) {
      all_data[[ticker]] <- df |>
        filter(BOARDID == "TQBR") |>
        select(TRADEDATE, CLOSE) |>
        mutate(
          date = as.Date(TRADEDATE),
          price = as.numeric(CLOSE),
          ticker = ticker
        ) |>
        select(date, price, ticker)
    }
  }

  full_combinations <- crossing(
    date = seq(start_date, end_date, by = "days"),
    ticker = tickers
  )

  if (length(all_data) == 0) {
    return(full_combinations |> mutate(price = NA_real_))
  }

  fetched <- bind_rows(all_data)
  full_join(full_combinations, fetched, by = c("date", "ticker")) |>
    arrange(date, ticker)
}
