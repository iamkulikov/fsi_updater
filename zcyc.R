source("utils.R")

library(jsonlite)
library(dplyr)
library(tibble)
library(readr)
library(tidyr)
library(hms)
library(here)
library(purrr)

here::i_am("zcyc.R")

computeYield <- function(beta_0, beta_1, beta_2, lambda, g, duration) {
  if (missing(duration) || !is.numeric(duration)) {
    warning("`duration` must be a numeric value.")
    return(NA_real_)
  }

  if (any(is.na(c(beta_0, beta_1, beta_2, lambda, g)))) {
    return(NA_real_)
  }

  term <- duration / lambda
  g_t <- beta_0 +
    (beta_1 + beta_2) * (1 - exp(-term)) / term -
    beta_2 * exp(-term)

  k <- 1.6
  a <- numeric(9)
  b <- numeric(9)
  a[1] <- 0
  a[2] <- 0.6
  b[1] <- a[2]

  for (i in 2:8) {
    a[i + 1] <- a[i] + a[2] * k^(i - 1)
    b[i + 1] <- b[i] * k
  }

  correction_term <- sum(g * exp(-((duration - a)^2) / (b^2)))
  g_t <- g_t + correction_term
  100 * (exp(g_t / 10000) - 1)
}

getCurrentGyield <- function(duration_years = c(1, 5, 10)) {
  empty <- naTibble(
    date = Sys.Date(),
    time = NA_character_,
    duration = duration_years,
    yield = NA_real_
  )

  api_url <- "https://iss.moex.com/iss/history/engines/stock/zcyc.json"
  response <- safeGet(api_url, label = "MOEX ZCYC current")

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

  data <- tryCatch(fromJSON(content_text, flatten = TRUE), error = function(e) NULL)
  if (is.null(data) || is.null(data$params$data)) {
    return(empty)
  }

  zcyc_df <- as.data.frame(data$params$data)
  colnames(zcyc_df) <- data$params$columns
  latest_data <- tail(zcyc_df, 1)
  date <- as.Date(latest_data$tradedate)

  trade_time <- as.character(latest_data$tradetime)
  beta_0 <- as.numeric(latest_data$b1)
  beta_1 <- as.numeric(latest_data$b2)
  beta_2 <- as.numeric(latest_data$b3)
  lambda <- as.numeric(latest_data$t1)
  g <- as.numeric(latest_data |> select(starts_with("g")) |> unlist())

  yield_values <- vapply(
    duration_years,
    function(d) computeYield(beta_0, beta_1, beta_2, lambda, g, d),
    numeric(1)
  )

  tibble(
    date = date,
    time = trade_time,
    duration = duration_years,
    yield = yield_values
  )
}

.downloadDynamicCsvImpl <- function(folder_path = here()) {
  zip_file_path <- file.path(folder_path, "dynamic.csv.zip")
  csv_file_path <- file.path(folder_path, "dynamic.csv")
  download_url <- "http://moex.com/iss/downloads/engines/stock/zcyc/dynamic.csv.zip"

  message("Downloading historical yield curve parameters...")
  ok <- tryCatch(
    {
      download.file(download_url, destfile = zip_file_path, mode = "wb", quiet = TRUE)
      unzip(zip_file_path, exdir = folder_path)
      file.exists(csv_file_path)
    },
    error = function(e) {
      message("[zcyc] Failed to download dynamic.csv: ", conditionMessage(e))
      FALSE
    }
  )

  if (!ok) {
    return(NULL)
  }
  csv_file_path
}

ensureDynamicCsv <- cacheForSession(.downloadDynamicCsvImpl)

getHistGyields <- function(start_date = NULL,
                           end_date = Sys.Date(),
                           duration_years = c(1, 5, 10),
                           online = TRUE,
                           folder_path = here()) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(
      date = as.Date(NA),
      time = hms::as_hms(NA),
      duration = duration_years,
      yield = NA_real_
    ))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  if (any(duration_years < 1 / 365) || any(duration_years > 50)) {
    warning("All duration_years must be between 1 day (1/365 years) and 50 years.")
    return(naTibble(
      date = seq(start_date, end_date, by = "days"),
      time = hms::as_hms(NA),
      duration = duration_years,
      yield = NA_real_
    ))
  }

  csv_file_path <- file.path(folder_path, "dynamic.csv")
  if (online) {
    message("Loading data...")
    downloaded <- ensureDynamicCsv(folder_path)
    if (!is.null(downloaded)) {
      csv_file_path <- downloaded
    }
  }

  if (!file.exists(csv_file_path)) {
    warning("The dynamic.csv file is missing. Run in online mode first or ensure the file is present.")
    all_combinations <- expand_grid(
      date = seq(start_date, end_date, by = "days"),
      duration = duration_years
    )
    return(
      all_combinations |>
        mutate(time = hms::as_hms(NA), yield = NA_real_) |>
        select(date, time, duration, yield)
    )
  }

  df <- read_delim(
    csv_file_path,
    delim = ";",
    skip = 2,
    col_names = TRUE,
    col_types = cols(.default = "c"),
    show_col_types = FALSE
  )

  df <- df |>
    mutate(
      date = as.Date(tradedate, format = "%d.%m.%Y"),
      trade_time = as_hms(tradetime)
    )

  all_combinations <- expand_grid(
    date = seq(start_date, end_date, by = "days"),
    duration = duration_years
  )

  df_filtered <- df |>
    filter(date >= start_date & date <= end_date) |>
    mutate(across(B1:G9, ~ as.numeric(gsub(",", ".", .x, fixed = TRUE))))

  if (nrow(df_filtered) == 0) {
    return(
      all_combinations |>
        mutate(time = hms::as_hms(NA), yield = NA_real_) |>
        select(date, time, duration, yield)
    )
  }

  results <- df_filtered |>
    rowwise() |>
    mutate(
      yields_list = list(
        purrr::map_dbl(duration_years, ~ computeYield(
          beta_0 = B1,
          beta_1 = B2,
          beta_2 = B3,
          lambda = T1,
          g = c(G1, G2, G3, G4, G5, G6, G7, G8, G9),
          duration = .x
        ))
      )
    ) |>
    ungroup() |>
    tidyr::unnest_longer(yields_list) |>
    mutate(duration = rep(duration_years, times = n() / length(duration_years))) |>
    rename(yield = yields_list) |>
    mutate(time = trade_time) |>
    select(date, time, duration, yield)

  full_join(all_combinations, results, by = c("date", "duration")) |>
    arrange(date, duration)
}
