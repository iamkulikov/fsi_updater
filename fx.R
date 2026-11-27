source("utils.R")

library(jsonlite)
library(xml2)
library(dplyr)
library(tidyr)
library(lubridate)
library(purrr)
library(tibble)

.getCurrencyCodeImpl <- function(currency_name) {
  url <- "https://www.cbr.ru/scripts/XML_val.asp?d=0"
  response <- safeGet(url, label = "CBR currency codes")

  if (is.null(response)) {
    return(character(0))
  }

  xml_raw <- tryCatch(content(response, as = "raw"), error = function(e) NULL)
  if (is.null(xml_raw)) {
    return(character(0))
  }

  xml_text_content <- tryCatch(
    iconv(rawToChar(xml_raw), from = "windows-1251", to = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(xml_text_content)) {
    return(character(0))
  }

  parsed_xml <- tryCatch(read_xml(xml_text_content), error = function(e) NULL)
  if (is.null(parsed_xml)) {
    return(character(0))
  }

  items <- xml_find_all(parsed_xml, ".//Item")
  codes <- tibble(
    name_ru = xml_text(xml_find_all(items, "Name")),
    name_en = xml_text(xml_find_all(items, "EngName")),
    code = xml_attr(items, "ID")
  )

  filtered_codes <- codes |>
    filter(name_ru %in% currency_name | name_en %in% currency_name)

  filtered_codes$code
}

getCurrencyCode <- cacheForSession(.getCurrencyCodeImpl)

getCbrFxRates <- function(currency_names = c("US Dollar", "Euro", "Юань"),
                          start_date = NULL,
                          end_date = Sys.Date()) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(date = as.Date(NA), currency = currency_names, value = NA_real_))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  currency_codes <- getCurrencyCode(currency_names)
  if (length(currency_codes) == 0) {
    warning("Could not resolve currency codes for: ", paste(currency_names, collapse = ", "))
    return(naTibble(
      date = seq(start_date, end_date, by = "days"),
      currency = currency_names,
      value = NA_real_
    ))
  }

  start_date_str <- format(start_date, "%d/%m/%Y")
  end_date_str <- format(end_date, "%d/%m/%Y")

  rates_list <- map2(currency_codes, currency_names, function(code, name) {
    url <- paste0(
      "https://www.cbr.ru/scripts/XML_dynamic.asp?date_req1=",
      start_date_str, "&date_req2=", end_date_str, "&VAL_NM_RQ=", code
    )
    response <- safeGet(url, label = paste("CBR FX", name))
    if (is.null(response)) {
      return(NULL)
    }

    xml_content <- tryCatch(
      content(response, as = "text", encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(xml_content)) {
      return(NULL)
    }

    parsed_xml <- tryCatch(read_xml(xml_content), error = function(e) NULL)
    if (is.null(parsed_xml)) {
      return(NULL)
    }

    records <- xml_find_all(parsed_xml, ".//Record")
    if (length(records) == 0) {
      return(NULL)
    }

    # Value is for Nominal units (e.g. 100 JPY); always convert to per-1.
    values <- as.numeric(gsub(",", ".", xml_text(xml_find_all(records, "Value"))))
    nominals <- as.numeric(xml_text(xml_find_all(records, "Nominal")))
    nominals[is.na(nominals) | nominals <= 0] <- 1

    tibble(
      date = dmy(xml_attr(records, "Date")),
      currency = name,
      value = values / nominals
    )
  })

  rates_df <- bind_rows(rates_list)
  full_dates <- expand_grid(
    date = seq(start_date, end_date, by = "days"),
    currency = currency_names
  )

  full_join(full_dates, rates_df, by = c("date", "currency")) |>
    arrange(date, currency) |>
    as_tibble()
}

getHistFxRates <- function(currencies = c("USD", "EUR", "CNY"),
                           start_date = NULL,
                           end_date = Sys.Date()) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(date = as.Date(NA), currency = currencies, value = NA_real_))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  start_str <- format(start_date, "%Y-%m-%d")
  end_str <- format(end_date, "%Y-%m-%d")
  all_dates <- expand.grid(
    date = seq(start_date, end_date, by = "days"),
    currency = currencies
  )

  results <- list()
  for (currency in currencies) {
    api_url <- paste0(
      "https://iss.moex.com/iss/statistics/engines/futures/markets/indicativerates/securities/",
      currency, "/RUB.json?from=", start_str, "&till=", end_str, "&iss.meta=off"
    )

    response <- safeGet(api_url, label = paste("MOEX FX hist", currency))
    if (is.null(response)) {
      next
    }

    content_text <- tryCatch(
      content(response, as = "text", encoding = "UTF-8"),
      error = function(e) NULL
    )
    data <- if (is.null(content_text)) {
      NULL
    } else {
      tryCatch(fromJSON(content_text, flatten = TRUE), error = function(e) NULL)
    }

    if (is.null(data) || length(data$securities$data) == 0) {
      next
    }

    df <- as.data.frame(data$securities$data)
    colnames(df) <- data$securities$columns

    df_filtered <- df |>
      summarise(
        value = as.numeric(if (any(clearing == "pk")) {
          rate[clearing == "pk"]
        } else if (any(clearing == "vk")) {
          rate[clearing == "vk"]
        } else {
          NA_real_
        }),
        .by = tradedate
      ) |>
      as_tibble() |>
      rename(date = tradedate) |>
      mutate(
        date = as.Date(date),
        currency = currency
      )

    results[[currency]] <- df_filtered
  }

  fetched_rates <- bind_rows(results) |>
    select(date, currency, value)

  full_join(all_dates, fetched_rates, by = c("date", "currency")) |>
    as_tibble()
}

getCurrentFxRates <- function(currencies = c("USD", "EUR", "CNY")) {
  results <- list()

  for (currency in currencies) {
    api_url <- paste0(
      "https://iss.moex.com/iss/statistics/engines/futures/markets/indicativerates/securities/",
      currency, "/RUB.json?iss.meta=off"
    )

    response <- safeGet(api_url, label = paste("MOEX FX current", currency))
    if (is.null(response)) {
      next
    }

    content_text <- tryCatch(
      content(response, as = "text", encoding = "UTF-8"),
      error = function(e) NULL
    )
    data <- if (is.null(content_text)) {
      NULL
    } else {
      tryCatch(fromJSON(content_text, flatten = TRUE), error = function(e) NULL)
    }

    if (is.null(data) || length(data$securities.current$data) == 0) {
      next
    }

    df <- as.data.frame(data$securities.current$data)
    colnames(df) <- data$securities.current$columns

    results[[currency]] <- df |>
      select(secid, tradedate, tradetime, rate) |>
      rename(currency = secid, date = tradedate, time = tradetime, value = rate) |>
      mutate(
        date = as.Date(date),
        time = as.character(time),
        value = as.numeric(value),
        currency = gsub("/RUB", "", currency)
      )
  }

  if (length(results) == 0) {
    return(naTibble(
      date = Sys.Date(),
      time = NA_character_,
      currency = currencies,
      value = NA_real_
    ))
  }

  fetched <- bind_rows(results) |> select(date, time, currency, value)
  missing <- setdiff(currencies, fetched$currency)

  if (length(missing) > 0) {
    fetched <- bind_rows(
      fetched,
      naTibble(
        date = Sys.Date(),
        time = NA_character_,
        currency = missing,
        value = NA_real_
      )
    )
  }

  as_tibble(fetched)
}
