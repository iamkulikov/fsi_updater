source("utils.R")

library(jsonlite)
library(dplyr)
library(tibble)
library(tidyr)

getHistIndexData <- function(index_codes = "IMOEX",
                             start_date = NULL,
                             end_date = Sys.Date()) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(
      date = as.Date(NA),
      indicator = index_codes,
      value = NA_real_,
      time = NA_character_
    ))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  date_seq <- expand_grid(
    date = seq(start_date, end_date, by = "day"),
    indicator = index_codes
  )
  index_data_list <- list()

  for (index_code in index_codes) {
    base_url <- paste0(
      "https://iss.moex.com/iss/history/engines/stock/markets/index/securities/",
      index_code, ".json"
    )

    response <- safeGet(
      base_url,
      query = list(
        from = format(start_date, "%Y-%m-%d"),
        till = format(end_date, "%Y-%m-%d"),
        `iss.meta` = "off"
      ),
      label = paste("MOEX index hist", index_code)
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

    total_rows <- data_list$history.cursor$data[1, 2]
    page_size <- data_list$history.cursor$data[1, 3]
    pages <- ceiling(total_rows / page_size)

    all_data <- list()
    earliest_date <- Sys.Date()

    for (i in seq((pages - 1) * page_size, 0, by = -page_size)) {
      response <- safeGet(
        base_url,
        query = list(
          from = format(start_date, "%Y-%m-%d"),
          till = format(end_date, "%Y-%m-%d"),
          start = i,
          `iss.meta` = "off"
        ),
        label = paste("MOEX index hist page", index_code)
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
      if (is.null(data_list)) {
        next
      }

      df <- as.data.frame(data_list$history$data)
      if (!is.null(data_list$history$columns)) {
        colnames(df) <- data_list$history$columns
      }

      if ("TRADEDATE" %in% colnames(df) && "CLOSE" %in% colnames(df)) {
        df <- df |>
          select(TRADEDATE, CLOSE) |>
          rename(date = TRADEDATE, value = CLOSE) |>
          mutate(
            date = as.Date(date),
            value = as.numeric(value),
            indicator = index_code,
            time = ifelse(!is.na(value), "18:00:00", NA_character_)
          ) |>
          arrange(date)

        earliest_date <- min(df$date, na.rm = TRUE)
        all_data[[length(all_data) + 1]] <- df
      }

      if (earliest_date <= start_date) {
        break
      }
    }

    if (length(all_data) > 0) {
      index_data <- bind_rows(all_data) |>
        filter(date >= start_date & date <= end_date) |>
        arrange(date)
    } else {
      index_data <- naTibble(
        date = seq(start_date, end_date, by = "day"),
        indicator = index_code,
        value = NA_real_,
        time = NA_character_
      )
    }

    index_data_list[[index_code]] <- index_data
  }

  if (length(index_data_list) == 0) {
    full_df <- date_seq |> mutate(value = NA_real_, time = NA_character_)
  } else {
    full_df <- bind_rows(index_data_list) |> select(indicator, date, time, value)
  }

  full_join(date_seq, full_df, by = c("indicator", "date")) |>
    arrange(date, indicator) |>
    as_tibble()
}

getCurrentIndexData <- function(index_codes) {
  url <- "https://iss.moex.com/iss/engines/stock/markets/index/securities.json"

  response <- safeGet(
    url,
    query = list(
      securities = paste(unique(index_codes), collapse = ","),
      `iss.meta` = "off",
      `iss.only` = "securities,marketdata"
    ),
    label = "MOEX index current"
  )
  if (is.null(response)) {
    return(naTibble(
      indicator = index_codes,
      date = Sys.Date(),
      time = NA_character_,
      value = NA_real_
    ))
  }

  content_text <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(content_text)) {
    return(naTibble(
      indicator = index_codes,
      date = Sys.Date(),
      time = NA_character_,
      value = NA_real_
    ))
  }

  data_list <- tryCatch(fromJSON(content_text), error = function(e) NULL)
  if (
    is.null(data_list) ||
      is.null(data_list$securities$data) ||
      is.null(data_list$marketdata$data)
  ) {
    return(naTibble(
      indicator = index_codes,
      date = Sys.Date(),
      time = NA_character_,
      value = NA_real_
    ))
  }

  securities_data <- as.data.frame(data_list$securities$data)
  colnames(securities_data) <- data_list$securities$columns

  marketdata_data <- as.data.frame(data_list$marketdata$data)
  colnames(marketdata_data) <- data_list$marketdata$columns

  full_data <- merge(
    securities_data,
    marketdata_data,
    by = c("SECID", "BOARDID"),
    all = TRUE
  )

  today_data <- full_data |>
    filter(SECID %in% index_codes) |>
    transmute(
      indicator = SECID,
      date = as.Date(TRADEDATE),
      time = if_else(is.na(UPDATETIME), "18:00:00", as.character(UPDATETIME)),
      value = as.numeric(CURRENTVALUE)
    ) |>
    filter(date == Sys.Date()) |>
    arrange(indicator)

  missing_indices <- setdiff(index_codes, today_data$indicator)
  if (length(missing_indices) > 0) {
    today_data <- bind_rows(
      today_data,
      naTibble(
        indicator = missing_indices,
        date = Sys.Date(),
        time = NA_character_,
        value = NA_real_
      )
    ) |>
      arrange(indicator)
  }

  as_tibble(today_data)
}
