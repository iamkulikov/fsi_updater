source("utils.R")

library(xml2)
library(dplyr)
library(tibble)
library(purrr)
library(jsonlite)
library(tidyr)
library(lubridate)

#' Latest TQBR prices for many tickers via one MOEX board request.
getRecentStockPrices <- function(tickers) {
  tickers <- as.character(tickers)
  today_date <- Sys.Date()
  empty_row <- function(ticker) {
    naTibble(
      ticker = ticker,
      price = NA_real_,
      time = NA_character_,
      shortname = NA_character_,
      secname = NA_character_
    )
  }

  url <- "https://iss.moex.com/iss/engines/stock/markets/shares/boards/TQBR/securities.json"
  response <- safeGet(
    url,
    query = list(
      securities = paste(unique(tickers), collapse = ","),
      `iss.meta` = "off",
      `iss.only` = "securities,marketdata",
      `securities.columns` = "SECID,SHORTNAME,SECNAME",
      `marketdata.columns` = "SECID,LAST,TIME,SYSTIME"
    ),
    label = "MOEX TQBR securities"
  )

  if (is.null(response)) {
    return(map(tickers, empty_row) |> list_rbind())
  }

  content_text <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(content_text)) {
    return(map(tickers, empty_row) |> list_rbind())
  }

  data <- tryCatch(fromJSON(content_text, flatten = TRUE), error = function(e) NULL)
  if (is.null(data)) {
    return(map(tickers, empty_row) |> list_rbind())
  }

  securities <- NULL
  if (!is.null(data$securities$data) && length(data$securities$data) > 0) {
    securities <- as.data.frame(data$securities$data, stringsAsFactors = FALSE)
    if (!is.null(data$securities$columns)) {
      colnames(securities) <- data$securities$columns
    }
  }

  marketdata <- NULL
  if (!is.null(data$marketdata$data) && length(data$marketdata$data) > 0) {
    marketdata <- as.data.frame(data$marketdata$data, stringsAsFactors = FALSE)
    if (!is.null(data$marketdata$columns)) {
      colnames(marketdata) <- data$marketdata$columns
    }
  }

  map(tickers, function(ticker) {
    shortname <- NA_character_
    secname <- NA_character_
    if (!is.null(securities) && "SECID" %in% names(securities)) {
      sec_row <- securities |> filter(SECID == ticker) |> slice(1)
      if (nrow(sec_row) > 0) {
        if ("SHORTNAME" %in% names(sec_row)) {
          shortname <- as.character(sec_row$SHORTNAME[1])
        }
        if ("SECNAME" %in% names(sec_row)) {
          secname <- as.character(sec_row$SECNAME[1])
        }
      }
    }

    if (is.null(marketdata) || !"SECID" %in% names(marketdata)) {
      return(naTibble(
        ticker = ticker,
        price = NA_real_,
        time = NA_character_,
        shortname = shortname,
        secname = secname
      ))
    }

    md <- marketdata |>
      filter(SECID == ticker) |>
      mutate(
        price = suppressWarnings(as.numeric(LAST)),
        time = as.character(TIME),
        date = if ("SYSTIME" %in% names(marketdata)) {
          suppressWarnings(as_date(as_datetime(SYSTIME)))
        } else if ("UPDATETIME" %in% names(marketdata)) {
          today_date
        } else {
          today_date
        }
      ) |>
      filter(!is.na(price))

    if (nrow(md) == 0) {
      return(naTibble(
        ticker = ticker,
        price = NA_real_,
        time = NA_character_,
        shortname = shortname,
        secname = secname
      ))
    }

    market_row <- md |> filter(date == today_date) |> slice(1)
    if (nrow(market_row) == 0) {
      market_row <- md |> arrange(desc(date)) |> slice(1)
    }

    tibble(
      ticker = ticker,
      price = market_row$price[1] %||% NA_real_,
      time = market_row$time[1] %||% NA_character_,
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
