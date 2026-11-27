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

.dynamicCsvDownloadFailed <- FALSE
.dynamicCsvMaxAgeSec <- 30 * 60
# ~189 KB. Locally this finishes in a second. At ~2 KB/s (EU / Posit) it needs
# about 95s, so the ceiling is 180s. The UI does not wait on it.
.dynamicCsvTimeoutSec <- 180L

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

  api_url <- "https://iss.moex.com/iss/engines/stock/zcyc.json"
  response <- safeGet(
    api_url,
    query = list(`iss.meta` = "off", `iss.only` = "params"),
    label = "MOEX ZCYC current"
  )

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

  raw_params <- data$params$data
  if (is.null(dim(raw_params))) {
    raw_params <- matrix(unlist(raw_params), nrow = 1)
  }
  zcyc_df <- as.data.frame(raw_params, stringsAsFactors = FALSE)
  colnames(zcyc_df) <- tolower(data$params$columns)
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

#' TRUE if the last ensureDynamicCsv attempt failed to refresh the file.
dynamicCsvDownloadFailed <- function() {
  isTRUE(.dynamicCsvDownloadFailed)
}

dynamicCsvIsFresh <- function(csv_file_path, max_age_sec = .dynamicCsvMaxAgeSec) {
  if (!file.exists(csv_file_path)) {
    return(FALSE)
  }
  age <- difftime(Sys.time(), file.info(csv_file_path)$mtime, units = "secs")
  !is.na(age) && as.numeric(age) < max_age_sec
}

.acquireDynamicCsvLock <- function(folder_path, stale_sec = .dynamicCsvTimeoutSec + 30L) {
  lock_dir <- file.path(folder_path, "dynamic.csv.lock")
  if (dir.exists(lock_dir)) {
    age <- difftime(Sys.time(), file.info(lock_dir)$mtime, units = "secs")
    if (!is.na(age) && as.numeric(age) > stale_sec) {
      unlink(lock_dir, recursive = TRUE)
    }
  }
  dir.create(lock_dir, showWarnings = FALSE)
}

.releaseDynamicCsvLock <- function(folder_path) {
  unlink(file.path(folder_path, "dynamic.csv.lock"), recursive = TRUE)
}

.downloadDynamicCsvImpl <- function(folder_path = here()) {
  zip_file_path <- file.path(folder_path, "dynamic.csv.zip")
  csv_file_path <- file.path(folder_path, "dynamic.csv")
  download_url <- "https://iss.moex.com/iss/downloads/engines/stock/zcyc/dynamic.csv.zip"

  message("Downloading historical yield curve parameters...")
  ok <- tryCatch(
    {
      response <- safeGet(
        download_url,
        httr::write_disk(zip_file_path, overwrite = TRUE),
        timeout_sec = .dynamicCsvTimeoutSec,
        max_retries = 1L,
        label = "MOEX ZCYC dynamic.csv.zip"
      )
      if (is.null(response)) {
        return(FALSE)
      }
      unzip(zip_file_path, exdir = folder_path)
      file.exists(csv_file_path)
    },
    error = function(e) {
      message("[zcyc] Failed to download dynamic.csv: ", conditionMessage(e))
      FALSE
    }
  )

  ok
}

#' Ensure dynamic.csv is present and reasonably fresh (mtime < 30 min).
#'
#' `block = FALSE` (chart and FSI table) returns an existing file immediately,
#' even if it is stale, so the UI does not wait on the zip. `block = TRUE`
#' refreshes a stale file, up to 120s, and only one such download runs at a time.
#' Failures are not memoised. On failure an existing file is kept and
#' dynamicCsvDownloadFailed() is set.
ensureDynamicCsv <- function(folder_path = here(),
                             max_age_sec = .dynamicCsvMaxAgeSec,
                             block = FALSE) {
  csv_file_path <- file.path(folder_path, "dynamic.csv")
  .dynamicCsvDownloadFailed <<- FALSE

  if (dynamicCsvIsFresh(csv_file_path, max_age_sec)) {
    return(csv_file_path)
  }

  if (!block && file.exists(csv_file_path)) {
    return(csv_file_path)
  }

  if (!.acquireDynamicCsvLock(folder_path)) {
    if (file.exists(csv_file_path)) {
      message("[zcyc] dynamic.csv refresh already in progress")
      return(csv_file_path)
    }
    .dynamicCsvDownloadFailed <<- TRUE
    return(NULL)
  }
  on.exit(.releaseDynamicCsvLock(folder_path), add = TRUE)

  ok <- .downloadDynamicCsvImpl(folder_path)
  if (isTRUE(ok) && file.exists(csv_file_path)) {
    return(csv_file_path)
  }

  .dynamicCsvDownloadFailed <<- TRUE
  if (file.exists(csv_file_path)) {
    message("[zcyc] Using existing dynamic.csv; refresh failed")
    return(csv_file_path)
  }
  NULL
}

#' Download dynamic.csv if it is stale. Returns "ok", "fresh", "busy", or "failed".
#' Does not block the Shiny UI: call it from a future. Only one download runs.
refreshDynamicCsv <- function(folder_path = here()) {
  csv_file_path <- file.path(folder_path, "dynamic.csv")
  if (dynamicCsvIsFresh(csv_file_path)) {
    return("fresh")
  }
  if (!.acquireDynamicCsvLock(folder_path)) {
    return("busy")
  }
  on.exit(.releaseDynamicCsvLock(folder_path), add = TRUE)

  before <- if (file.exists(csv_file_path)) file.info(csv_file_path)$mtime else NA
  ok <- .downloadDynamicCsvImpl(folder_path)
  after <- if (file.exists(csv_file_path)) file.info(csv_file_path)$mtime else NA
  if (isTRUE(ok) && !is.na(after) && (is.na(before) || after > before)) {
    return("ok")
  }

  .dynamicCsvDownloadFailed <<- TRUE
  "failed"
}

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
