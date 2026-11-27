# Schannel ignores httr cainfo; force OpenSSL before curl/httr load (MOEX Минцифры root).
Sys.setenv(CURL_SSL_BACKEND = "openssl")

library(shiny)
library(bslib)
library(DT)
library(plotly)
library(promises)
library(future)
library(dplyr)
library(tidyr)
library(lubridate)
library(httr)
library(jsonlite)
library(tibble)
library(xml2)
library(purrr)
library(readr)
library(hms)
library(here)

# CURL_SSL_BACKEND is read once, when the curl package first loads.
# A session that already loaded curl stays on Schannel and ignores cainfo.
.fsiSslVersion <- curl::curl_version()[["ssl_version"]]
if (grepl("^OpenSSL", .fsiSslVersion)) {
  message("[fsi] curl SSL backend: ", .fsiSslVersion)
} else {
  warning(
    "[fsi] curl SSL backend is ", .fsiSslVersion,
    ". MOEX HTTPS will fail with SEC_E_UNTRUSTED_ROOT. ",
    "Stop the app, choose Session > Restart R, then run the app again. ",
    ".Renviron sets CURL_SSL_BACKEND=openssl, but only a new R process picks it up.",
    call. = FALSE,
    immediate. = TRUE
  )
}

# Anchor project root for Connect / shinyapps.io (no .Rproj in the bundle).
here::i_am("app.R")

source("utils.R")
source("moex_share_prices.R")
source("oil_dynamic.R")
source("zcyc.R")
source("moex_indices.R")
source("fx.R")
source("cbonds_indices.R")
source("cbr_mmarket.R")
source("fx_analysis.R")

plan(multisession, workers = min(6L, future::availableCores()))

fsiSourceFiles <- c(
  "utils.R",
  "moex_share_prices.R",
  "oil_dynamic.R",
  "zcyc.R",
  "moex_indices.R",
  "fx.R",
  "cbonds_indices.R",
  "cbr_mmarket.R",
  "fx_analysis.R"
)
fsiAppDir <- here::here()

loadFsiSources <- function() {
  if (exists(".fsi_worker_ready", envir = .GlobalEnv, inherits = FALSE)) {
    return(invisible(NULL))
  }

  owd <- getwd()
  on.exit(setwd(owd), add = TRUE)
  setwd(fsiAppDir)

  # Workers inherit CURL_SSL_BACKEND from the parent process environment.
  for (file_name in fsiSourceFiles) {
    suppressPackageStartupMessages(
      source(file.path(fsiAppDir, file_name), local = FALSE)
    )
  }

  assign(".fsi_worker_ready", TRUE, envir = .GlobalEnv)
  invisible(NULL)
}

default_tickers <- c(
  "SBER", "SBERP", "T", "MOEX", "VTBR", "CBOM", "QIWI",
  "BSPB", "SFIN", "SPBE", "RENI", "FTRE", "PSBR", "AFKS",
  "VZRZ", "MMBM", "ROSB", "LEAS", "MBNK", "ZAYM", "SVCB", "DOMRF"
)

indicators <- c(
  "Urals oil price", "Brent oil price", "Brent futures 1Y", "Natural gas (TTF, Netherlands)",
  "MOEX", "MOEXFN", "USDRUB TOD", "USDRUB CBR", "EURRUB TOD", "EURRUB CBR",
  "CNYRUB TOD", "CNYRUB CBR", "IFX Cbonds", "OFZZC 3m", "OFZZC 5y",
  "RGBI", "Key rate", "MIACR 1d", "RUONIA ON", "MOSPRIME ON",
  "MIACR 1w", "MOSPRIME 1w", "USDRUB XCCY", "RVI"
)

yield_grid <- c(0.25, 0.5, 1, 2, 3, 5, 7, 10, 15, 20, 30)

app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#2c3e50",
  "navbar-bg" = "#2c3e50"
)

statusBadge <- function(status) {
  switch(status,
    today = '<span class="badge bg-success">Today</span>',
    fallback = '<span class="badge bg-warning text-dark">History</span>',
    none = '<span class="badge bg-danger">No data</span>',
    loading = '<span class="badge bg-secondary">Loading</span>',
    '<span class="badge bg-light text-dark">Unknown</span>'
  )
}

indicatorFreshness <- function(row, date_cols, today_chr) {
  vals <- unlist(row[date_cols], use.names = FALSE)
  names(vals) <- date_cols

  today_val <- vals[today_chr]
  if (length(today_val) && identical(today_val, "loading")) {
    return("loading")
  }
  if (any(vals == "loading", na.rm = TRUE)) {
    return("loading")
  }

  if (length(today_val) && !is.na(today_val)) {
    return("today")
  }

  hist_vals <- vals[names(vals) != today_chr]
  hist_ok <- !is.na(hist_vals) & hist_vals != "loading"
  if (any(hist_ok)) {
    return("fallback")
  }

  "none"
}

sourceFailed <- function(df, value_cols) {
  if (is.null(df) || nrow(df) == 0) {
    return(TRUE)
  }
  value_cols <- intersect(value_cols, names(df))
  if (length(value_cols) == 0) {
    return(TRUE)
  }
  all(vapply(value_cols, function(col) all(is.na(df[[col]])), logical(1)))
}

notifySourceFailures <- function(session, checks) {
  for (chk in checks) {
    if (isTRUE(chk$failed)) {
      showNotification(
        paste0(chk$name, ": ", chk$message),
        type = "warning",
        duration = 8
      )
    }
  }
}

pickCurveDate <- function(target, available) {
  target <- as.Date(target)
  available <- sort(unique(as.Date(available)))
  available <- available[!is.na(available)]
  prior <- available[available <= target]
  if (length(prior) == 0) {
    return(NA)
  }
  max(prior)
}

curveForDate <- function(hist_curves, target_date) {
  dates_with_data <- hist_curves |>
    filter(!is.na(yield)) |>
    pull(date) |>
    unique()
  use_date <- pickCurveDate(target_date, dates_with_data)
  if (is.na(use_date)) {
    return(NULL)
  }
  hist_curves |>
    filter(date == use_date) |>
    arrange(duration) |>
    transmute(tenor = duration, yield = yield, curve_date = use_date)
}

currentCurveLabel <- function(curve_date, download_failed = FALSE) {
  d <- if (length(curve_date) == 0) {
    as.Date(NA)
  } else {
    as.Date(curve_date[1])
  }

  if (isTRUE(download_failed) && !is.na(d)) {
    return(paste0("данные от ", format(d), ", загрузка не удалась"))
  }

  if (is.na(d)) {
    return("Latest")
  }
  if (d == Sys.Date()) {
    paste0("Today (", format(Sys.Date()), ")")
  } else {
    paste0("Latest (", d, ")")
  }
}

cbondsStatusMessage <- function(df, fallback) {
  status <- attr(df, "cbonds_status", exact = TRUE)
  if (!is.null(status) && nzchar(status)) {
    return(status)
  }
  fallback
}

movingAvgCurve <- function(hist_curves, window_days) {
  end_date <- max(hist_curves$date, na.rm = TRUE)
  start_date <- end_date - window_days
  hist_curves |>
    filter(date >= start_date, date <= end_date) |>
    summarise(
      yield = mean(yield, na.rm = TRUE),
      .by = duration
    ) |>
    arrange(duration) |>
    transmute(tenor = duration, yield = yield)
}

yieldCurvePlotLayout <- function() {
  list(
    xaxis = list(title = "Tenor (years)", type = "log"),
    yaxis = list(title = "Yield (%)", side = "left"),
    yaxis2 = list(
      title = "Yield (%)",
      overlaying = "y",
      side = "right",
      showgrid = FALSE,
      zeroline = FALSE
    ),
    legend = list(orientation = "h", y = -0.12),
    hovermode = "x unified",
    margin = list(r = 55, b = 70),
    autosize = TRUE
  )
}

applyYieldCurveLayout <- function(p, title = NULL) {
  args <- c(list(p), yieldCurvePlotLayout())
  if (!is.null(title)) {
    args$title <- title
  }
  do.call(plotly::layout, args)
}

formatTableNa <- function(x) {
  if (inherits(x, "Date")) {
    return(ifelse(is.na(x), "NA", as.character(x)))
  }
  if (is.numeric(x)) {
    return(ifelse(is.na(x), "NA", sprintf("%.2f", x)))
  }
  vals <- as.character(x)
  ifelse(is.na(x) | vals == "", "NA", vals)
}

#' Drop sub-second precision from time strings for display.
formatDisplayTime <- function(x) {
  if (inherits(x, "hms")) {
    x <- format(x, trim = FALSE)
  }
  vals <- as.character(x)
  na_mask <- is.na(x) | vals == "" | vals == "NA"
  vals <- sub("(\\d{1,2}:\\d{2}:\\d{2})\\.\\d+", "\\1", vals)
  vals[na_mask] <- NA_character_
  vals
}

formatTableDf <- function(df, skip_cols = character(0)) {
  df <- as.data.frame(df)
  for (col in setdiff(names(df), skip_cols)) {
    df[[col]] <- formatTableNa(df[[col]])
  }
  df
}

dtCompactOptions <- list(
  dom = "t",
  paging = FALSE,
  autoWidth = TRUE,
  scrollX = FALSE,
  scrollY = FALSE
)

buildFsiDataTable <- function(update_data, dates, today_chr, sources, session) {
  oil_current_prices <- sources$oil_current_prices %||% naTibble(
    oil = character(), price = numeric(), time = character(), date = as.Date(NA)
  )
  fx_hist_rates <- sources$fx_hist_rates %||% naTibble(
    currency = character(), value = numeric(), date = as.Date(NA)
  )
  fx_current_rates <- sources$fx_current_rates %||% naTibble(
    currency = character(), value = numeric(), time = character(), date = as.Date(NA)
  )
  cbr_fx_rates <- sources$cbr_fx_rates %||% naTibble(
    currency = character(), value = numeric(), date = as.Date(NA)
  )
  moex_hist_index_data <- sources$moex_hist_index_data %||% naTibble(
    indicator = character(), value = numeric(), date = as.Date(NA)
  )
  moex_current_index_data <- sources$moex_current_index_data %||% naTibble(
    indicator = character(), value = numeric(), time = character(), date = as.Date(NA)
  )
  gyields <- sources$gyields %||% naTibble(
    date = as.Date(NA), time = hms::as_hms(NA), duration = numeric(), yield = numeric()
  )
  gyields_latest <- sources$gyields_latest %||% naTibble(
    date = as.Date(NA), time = character(), duration = numeric(), yield = numeric()
  )
  key_rate <- sources$key_rate %||% naTibble(date = character(), value = numeric())
  ruonia_rates <- sources$ruonia_rates %||% naTibble(date = character(), value = numeric())
  miacr_rates <- sources$miacr_rates %||% naTibble(
    date = as.Date(NA), duration = integer(), value = numeric()
  )
  ifx_cbonds <- sources$ifx_cbonds %||% naTibble(date = as.Date(NA), value = numeric())
  xccy_cbonds <- sources$xccy_cbonds %||% naTibble(date = as.Date(NA), value = numeric())
  urals_cbonds <- sources$urals_cbonds %||% naTibble(date = as.Date(NA), value = numeric())
  brent_cbonds <- sources$brent_cbonds %||% naTibble(date = as.Date(NA), value = numeric())
  ttf_gas_cbonds <- sources$ttf_gas_cbonds %||% naTibble(date = as.Date(NA), value = numeric())

  notifySourceFailures(session, list(
    list(name = "Oil (current)", failed = sourceFailed(oil_current_prices, "price"), message = "no current prices"),
    list(name = "FX (history)", failed = sourceFailed(fx_hist_rates, "value"), message = "no historical FX"),
    list(name = "FX (current)", failed = sourceFailed(fx_current_rates, "value"), message = "no current FX"),
    list(name = "CBR FX", failed = sourceFailed(cbr_fx_rates, "value"), message = "no CBR rates"),
    list(
      name = "MOEX indices (history)",
      failed = sourceFailed(moex_hist_index_data, "value"),
      message = "no index history"
    ),
    list(
      name = "MOEX indices (current)",
      failed = sourceFailed(moex_current_index_data, "value"),
      message = "no current indices"
    ),
    list(name = "G-curve (history)", failed = sourceFailed(gyields, "yield"), message = "no yield history"),
    list(name = "G-curve (current)", failed = sourceFailed(gyields_latest, "yield"), message = "no current yields"),
    list(name = "Key rate", failed = sourceFailed(key_rate, "value"), message = "no key rate data"),
    list(name = "RUONIA", failed = sourceFailed(ruonia_rates, "value"), message = "no RUONIA data"),
    list(name = "MIACR", failed = sourceFailed(miacr_rates, "value"), message = "no MIACR data"),
    list(
      name = "IFX Cbonds",
      failed = sourceFailed(ifx_cbonds, "value"),
      message = cbondsStatusMessage(ifx_cbonds, "no IFX data")
    ),
    list(
      name = "XCCY Cbonds",
      failed = sourceFailed(xccy_cbonds, "value"),
      message = cbondsStatusMessage(xccy_cbonds, "no XCCY data")
    ),
    list(
      name = "Urals Cbonds",
      failed = sourceFailed(urals_cbonds, "value"),
      message = cbondsStatusMessage(urals_cbonds, "no Urals history")
    ),
    list(
      name = "Brent Cbonds",
      failed = sourceFailed(brent_cbonds, "value"),
      message = cbondsStatusMessage(brent_cbonds, "no Brent history")
    ),
    list(
      name = "TTF gas Cbonds",
      failed = sourceFailed(ttf_gas_cbonds, "value"),
      message = cbondsStatusMessage(ttf_gas_cbonds, "no TTF gas history")
    )
  ))

  oil_current_prices <- oil_current_prices |> mutate(date_chr = as.character(date))
  fx_hist_rates <- fx_hist_rates |> mutate(date_chr = as.character(date))
  fx_current_rates <- fx_current_rates |> mutate(date_chr = as.character(date))
  cbr_fx_rates <- cbr_fx_rates |> mutate(date_chr = as.character(date))
  moex_hist_index_data <- moex_hist_index_data |> mutate(date_chr = as.character(date))
  moex_current_index_data <- moex_current_index_data |> mutate(date_chr = as.character(date))
  gyields <- gyields |> mutate(date_chr = as.character(date))
  miacr_rates <- miacr_rates |> mutate(date_chr = as.character(date))
  ifx_cbonds <- ifx_cbonds |> mutate(date_chr = as.character(date))
  xccy_cbonds <- xccy_cbonds |> mutate(date_chr = as.character(date))
  urals_cbonds <- urals_cbonds |> mutate(date_chr = as.character(date))
  brent_cbonds <- brent_cbonds |> mutate(date_chr = as.character(date))
  ttf_gas_cbonds <- ttf_gas_cbonds |> mutate(date_chr = as.character(date))

  for (dat in dates) {
    update_data[[dat]] <- case_when(
      update_data$Indicator == "Urals oil price" & dat == today_chr ~ {
        oil_current_prices |>
          filter(oil == "urals") |>
          summarise(price = if_else(n() > 0, first(price), NA_real_)) |>
          pull(price)
      },
      update_data$Indicator == "Urals oil price" ~ urals_cbonds$value[match(dat, urals_cbonds$date_chr)],
      update_data$Indicator == "Brent oil price" & dat == today_chr ~ {
        oil_current_prices |>
          filter(oil == "brent") |>
          summarise(price = if_else(n() > 0, first(price), NA_real_)) |>
          pull(price)
      },
      update_data$Indicator == "Brent oil price" ~ brent_cbonds$value[match(dat, brent_cbonds$date_chr)],
      update_data$Indicator == "Natural gas (TTF, Netherlands)" ~ ttf_gas_cbonds$value[match(dat, ttf_gas_cbonds$date_chr)],
      update_data$Indicator == "MOEX" & dat == today_chr ~ {
        moex_current_index_data |>
          filter(indicator == "IMOEX", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "MOEX" ~ {
        moex_hist_index_data |>
          filter(indicator == "IMOEX", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "MOEXFN" & dat == today_chr ~ {
        moex_current_index_data |>
          filter(indicator == "MOEXFN", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "MOEXFN" ~ {
        moex_hist_index_data |>
          filter(indicator == "MOEXFN", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "RGBI" & dat == today_chr ~ {
        moex_current_index_data |>
          filter(indicator == "RGBI", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "RGBI" ~ {
        moex_hist_index_data |>
          filter(indicator == "RGBI", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "OFZZC 3m" & dat == today_chr ~ {
        gyields_latest |>
          filter(duration == 0.25) |>
          summarise(yield = if_else(n() > 0, first(yield), NA_real_)) |>
          pull(yield)
      },
      update_data$Indicator == "OFZZC 3m" ~ {
        gyields |>
          filter(duration == 0.25, date_chr == dat) |>
          summarise(yield = if_else(n() > 0, first(yield), NA_real_)) |>
          pull(yield)
      },
      update_data$Indicator == "OFZZC 5y" & dat == today_chr ~ {
        gyields_latest |>
          filter(duration == 5) |>
          summarise(yield = if_else(n() > 0, first(yield), NA_real_)) |>
          pull(yield)
      },
      update_data$Indicator == "OFZZC 5y" ~ {
        gyields |>
          filter(duration == 5, date_chr == dat) |>
          summarise(yield = if_else(n() > 0, first(yield), NA_real_)) |>
          pull(yield)
      },
      update_data$Indicator == "Key rate" ~ key_rate$value[match(dat, key_rate$date)],
      update_data$Indicator == "RUONIA ON" ~ ruonia_rates$value[match(dat, ruonia_rates$date)],
      update_data$Indicator == "MIACR 1d" ~ {
        miacr_rates |>
          filter(duration == 1, date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "MIACR 1w" ~ {
        miacr_rates |>
          filter(duration == 7, date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "USDRUB TOD" & dat == today_chr ~ {
        fx_current_rates |>
          filter(currency == "USD", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "USDRUB TOD" ~ {
        fx_hist_rates |>
          filter(currency == "USD", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "EURRUB TOD" & dat == today_chr ~ {
        fx_current_rates |>
          filter(currency == "EUR", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "EURRUB TOD" ~ {
        fx_hist_rates |>
          filter(currency == "EUR", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "CNYRUB TOD" & dat == today_chr ~ {
        fx_current_rates |>
          filter(currency == "CNY", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "CNYRUB TOD" ~ {
        fx_hist_rates |>
          filter(currency == "CNY", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "USDRUB CBR" ~ {
        cbr_fx_rates |>
          filter(currency == "US Dollar", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "EURRUB CBR" ~ {
        cbr_fx_rates |>
          filter(currency == "Euro", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "CNYRUB CBR" ~ {
        cbr_fx_rates |>
          filter(currency == "Юань", date_chr == dat) |>
          pull(value)
      },
      update_data$Indicator == "IFX Cbonds" ~ ifx_cbonds$value[match(dat, ifx_cbonds$date_chr)],
      update_data$Indicator == "USDRUB XCCY" ~ xccy_cbonds$value[match(dat, xccy_cbonds$date_chr)],
      update_data$Indicator == "RVI" & dat == today_chr ~ {
        moex_current_index_data |>
          filter(indicator == "RVI", date_chr == dat) |>
          summarise(value = if_else(n() > 0, first(value), NA_real_)) |>
          pull(value)
      },
      update_data$Indicator == "RVI" ~ {
        moex_hist_index_data |>
          filter(indicator == "RVI", date_chr == dat) |>
          pull(value)
      },
      TRUE ~ NA_real_
    )
  }

  update_data[["Time"]] <- case_when(
    update_data$Indicator == "Urals oil price" ~ {
      oil_current_prices |>
        filter(oil == "urals") |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "Brent oil price" ~ {
      oil_current_prices |>
        filter(oil == "brent") |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "USDRUB TOD" ~ {
      fx_current_rates |>
        filter(currency == "USD", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "EURRUB TOD" ~ {
      fx_current_rates |>
        filter(currency == "EUR", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "CNYRUB TOD" ~ {
      fx_current_rates |>
        filter(currency == "CNY", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "MOEX" ~ {
      moex_current_index_data |>
        filter(indicator == "IMOEX", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "MOEXFN" ~ {
      moex_current_index_data |>
        filter(indicator == "MOEXFN", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "OFZZC 3m" ~ {
      gyields_latest |>
        filter(duration == 0.25) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "OFZZC 5y" ~ {
      gyields_latest |>
        filter(duration == 5) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "RGBI" ~ {
      moex_current_index_data |>
        filter(indicator == "RGBI", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    },
    update_data$Indicator == "RVI" ~ {
      moex_current_index_data |>
        filter(indicator == "RVI", date_chr == today_chr) |>
        summarise(time = if_else(n() > 0, first(time), NA)) |>
        pull(time)
    }
  )

  update_data[["Time"]] <- formatDisplayTime(update_data[["Time"]])

  update_data$Status <- vapply(
    seq_len(nrow(update_data)),
    function(i) indicatorFreshness(update_data[i, ], dates, today_chr),
    character(1)
  )

  update_data
}

updateFsiTextOutputs <- function(session, data_df, dates, today_chr) {
  updateTextInput(session, "dataTextOutput", label = paste0("Current date (", today_chr, "):"))
  updateTextInput(session, "dataTextOutput", value = toTsv(data_df[[today_chr]]))

  moex_values <- data_df |>
    filter(Indicator == "MOEX") |>
    select(all_of(dates))

  valid_dates <- rev(dates[-length(dates)])[
    which.max(vapply(rev(dates[-length(dates)]), function(d) {
      val <- moex_values[[d]]
      !is.na(val) && is.numeric(val) && val > 0
    }, logical(1)))
  ]

  if (length(valid_dates) != 1) {
    return(invisible(NULL))
  }

  non_zero_moex_date <- valid_dates

  updateTextInput(
    session,
    "ifx_ofzzc",
    label = paste0("Previous date (", non_zero_moex_date, ") bond yields:")
  )
  updateTextInput(
    session,
    "miacr_ruonia",
    label = paste0("Previous date (", non_zero_moex_date, ") money market rates:")
  )

  ifx_ofzzc_values <- data_df |>
    filter(Indicator %in% c("IFX Cbonds", "OFZZC 3m", "OFZZC 5y")) |>
    pull(!!sym(non_zero_moex_date))
  updateTextInput(session, "ifx_ofzzc", value = toTsv(ifx_ofzzc_values))

  miacr_ruonia_values <- data_df |>
    filter(Indicator %in% c("MIACR 1d", "RUONIA ON", "MOSPRIME ON", "MIACR 1w")) |>
    pull(!!sym(non_zero_moex_date))
  updateTextInput(session, "miacr_ruonia", value = toTsv(miacr_ruonia_values))
}

ui <- tagList(
  tags$head(tags$style(HTML("
    .card-header-toolbar {
      display: flex;
      align-items: center;
      flex-wrap: wrap;
      gap: 0.5rem;
    }
    .dt-fit-content .dataTables_wrapper {
      width: fit-content;
      max-width: 100%;
    }
    .dt-fit-content table.dataTable {
      width: auto !important;
    }
    .copy-fields-compact .form-group,
    .copy-fields-compact .mb-3 {
      margin-bottom: 0.35rem !important;
    }
    .copy-fields-compact .bslib-gap-spacing {
      margin-bottom: 0 !important;
      --bslib-gap: 0.35rem;
    }
    .copy-fields-compact .row {
      margin-bottom: 0;
    }
    .curve-overlays-compact.card {
      font-size: 0.875rem;
    }
    .curve-overlays-compact .card-header {
      padding: 0.4rem 0.6rem;
      font-size: 0.9rem;
    }
    .curve-overlays-compact .card-body {
      padding: 0.45rem 0.6rem;
    }
    .curve-overlays-compact .form-group,
    .curve-overlays-compact .mb-3 {
      margin-bottom: 0.25rem !important;
    }
    .curve-overlays-compact .form-check {
      min-height: 1.2rem;
      margin-bottom: 0.1rem;
      padding-left: 1.35em;
    }
    .curve-overlays-compact .form-check-label {
      font-size: 0.85rem;
      line-height: 1.2;
    }
    .curve-overlays-compact .form-label {
      font-size: 0.85rem;
      margin-bottom: 0.1rem;
    }
    .curve-overlays-compact .form-control,
    .curve-overlays-compact .form-select {
      font-size: 0.85rem;
      padding: 0.15rem 0.35rem;
      min-height: calc(1.2em + 0.3rem + 2px);
    }
    .curve-overlays-compact .shiny-date-input {
      margin-bottom: 0;
    }
    .curve-overlays-compact .shiny-date-input .form-control {
      width: 100%;
    }
    .yield-curve-card-body {
      display: flex;
      flex-direction: column;
      flex: 1 1 auto;
      min-height: 0;
      overflow: hidden;
      gap: 0.5rem;
    }
    .yield-curve-layout {
      flex: 1 1 auto;
      min-height: 0;
      display: grid;
      grid-template-columns: minmax(8.5rem, 12.5%) 1fr;
      gap: 0.75rem;
      align-items: stretch;
    }
    .yield-curve-layout > .curve-overlays-compact {
      min-width: 0;
      align-self: start;
    }
    .yield-curve-plot-host {
      min-height: 0;
      min-width: 0;
      height: 100%;
      width: 100%;
      overflow: hidden;
    }
    .yield-curve-plot-host .html-widget,
    .yield-curve-plot-host .plotly.html-widget,
    .yield-curve-plot-host .js-plotly-plot,
    .yield-curve-plot-host .plot-container.plotly {
      height: 100% !important;
      width: 100% !important;
    }
    .curve-tsv-wrap .form-group,
    .curve-tsv-wrap .mb-3 {
      margin-bottom: 0.25rem !important;
    }
    /* Keep the FX tab pane from clipping toolbar dropdowns/datepickers. */
    .tab-pane[data-value='fx'],
    .tab-pane[data-value='fx'].html-fill-container,
    .tab-pane[data-value='fx'].html-fill-item {
      overflow: visible !important;
    }
    .fx-analysis-panel {
      flex: 1 1 auto;
      min-height: 0;
      overflow-y: auto;
      overflow-x: hidden;
      padding-bottom: 1rem;
      position: relative;
      z-index: 1;
    }
    .datepicker,
    .datepicker-dropdown,
    .bootstrap-dates {
      z-index: 3000 !important;
    }
    .fx-analysis-panel .card {
      flex-shrink: 0;
    }
    .fx-analysis-panel .tab-content,
    .fx-analysis-panel .tab-pane,
    .fx-analysis-panel .bslib-card,
    .fx-analysis-panel .card-body {
      overflow: visible;
      height: auto;
      min-height: 0;
    }
    .fx-analysis-panel .tab-pane {
      display: flex;
      flex-direction: column;
      gap: 0.75rem;
    }
    .fx-toolbar {
      display: flex;
      flex-wrap: nowrap;
      align-items: flex-end;
      gap: 0.6rem 0.75rem;
      margin-bottom: 0.5rem;
      position: relative;
      z-index: 1100;
      flex: 0 0 auto;
      overflow: visible;
    }
    .fx-toolbar .selectize-control,
    .fx-toolbar .selectize-dropdown,
    .fx-toolbar .dropdown-menu,
    .fx-toolbar .datepicker,
    .fx-toolbar .bootstrap-dates {
      z-index: 1200 !important;
    }
    .fx-toolbar .selectize-dropdown {
      position: absolute !important;
    }
    .fx-toolbar .fx-toolbar-controls {
      display: flex;
      flex-wrap: nowrap;
      align-items: flex-end;
      gap: 0.6rem 0.75rem;
      flex: 1 1 auto;
      min-width: 0;
    }
    .fx-toolbar .fx-toolbar-controls > * {
      flex: 1 1 0;
      min-width: 7.5rem;
      margin-bottom: 0 !important;
    }
    .fx-toolbar .fx-toolbar-controls .form-group,
    .fx-toolbar .fx-toolbar-controls .mb-3,
    .fx-toolbar .fx-toolbar-controls .shiny-input-container {
      margin-bottom: 0 !important;
    }
    .fx-toolbar .form-label,
    .fx-toolbar label.control-label {
      font-size: 0.75rem;
      margin-bottom: 0.1rem;
      line-height: 1.1;
    }
    .fx-toolbar .form-control,
    .fx-toolbar .form-select,
    .fx-toolbar .selectize-input {
      font-size: 0.85rem;
      min-height: calc(1.2em + 0.4rem + 2px);
      padding-top: 0.2rem;
      padding-bottom: 0.2rem;
    }
    .fx-toolbar .fx-toolbar-action {
      flex: 0 0 auto;
      display: flex;
      align-items: flex-end;
      padding-bottom: 0.15rem;
    }
    .fx-status-footer {
      font-size: 0.8rem;
      color: var(--bs-secondary-color, #6c757d);
      line-height: 1.2;
      margin: 0;
      white-space: nowrap;
      overflow: hidden;
      text-overflow: ellipsis;
    }
    .fx-season-toolbar {
      display: flex;
      flex-wrap: wrap;
      align-items: center;
      gap: 0.5rem 0.75rem;
      margin-bottom: 0.75rem;
    }
    .fx-season-years {
      flex: 1 1 auto;
      min-width: 0;
    }
    .fx-season-years .shiny-input-container {
      margin-bottom: 0 !important;
    }
    .fx-season-years .shiny-options-group {
      display: flex;
      flex-wrap: wrap;
      gap: 0.1rem 0.35rem;
    }
    .fx-season-years .checkbox-inline,
    .fx-season-years .form-check-inline,
    .fx-season-years .form-check {
      margin: 0 !important;
      padding-left: 1.35em;
      min-width: 3.4rem;
      font-size: 0.85rem;
    }
    .fx-season-years .form-check-label {
      font-variant-numeric: tabular-nums;
    }
  "))),
  page_navbar(
  title = "FSI updater",
  theme = app_theme,
  fillable = TRUE,
  nav_panel(
    "MOEX Stock Prices",
    value = "stocks",
    card(
      full_screen = TRUE,
      card_header(
        class = "card-header-toolbar",
        "MOEX share prices",
        actionButton("update", "Get prices", class = "btn-primary btn-sm")
      ),
      card_body(
        textInput("priceTextOutput", label = "TSV for Excel:", value = "", width = "100%"),
        tags$div(class = "dt-fit-content", DTOutput("priceTable"))
      )
    )
  ),
  nav_panel(
    "FSI Components",
    value = "fsi",
    card(
      full_screen = TRUE,
      card_header(
        class = "card-header-toolbar",
        "FSI components",
        actionButton("get_data", "Get data", class = "btn-primary btn-sm")
      ),
      card_body(
        tags$div(
          class = "copy-fields-compact",
          fluidRow(
            column(6, textInput("ifx_ofzzc", label = "Previous date bond yields:", value = "", width = "100%")),
            column(6, textInput("miacr_ruonia", label = "Previous date money market rates:", value = "", width = "100%"))
          ),
          textInput("dataTextOutput", label = "Current date:", value = "", width = "100%")
        ),
        tags$div(class = "dt-fit-content", DTOutput("data_table"))
      )
    )
  ),
  nav_panel(
    "Yield Curve Monitor",
    value = "curve",
    fillable = TRUE,
    card(
      full_screen = TRUE,
      fillable = TRUE,
      card_header(
        class = "card-header-toolbar",
        "OFZ zero-coupon yield curve",
        actionButton("refresh_curve", "Refresh", class = "btn-primary btn-sm")
      ),
      card_body(
        fill = TRUE,
        class = "yield-curve-card-body",
        uiOutput("curve_status"),
        tags$div(
          class = "yield-curve-layout",
          card(
            class = "curve-overlays-compact",
            card_header("Overlays"),
            checkboxInput("curve_show_yesterday", "Yesterday", TRUE),
            checkboxInput("curve_show_week", "1 week ago", TRUE),
            checkboxInput("curve_show_month", "1 month ago", TRUE),
            checkboxInput("curve_show_quarter", "3 months ago", FALSE),
            checkboxInput("curve_show_year", "1 year ago", FALSE),
            selectInput(
              "curve_ma_window",
              "Moving average",
              choices = c("None" = 0, "1 month (~22d)" = 22, "3 months (~66d)" = 66, "1 year (~252d)" = 252),
              selected = 0
            ),
            checkboxInput("curve_show_custom", "Custom date", FALSE),
            dateInput("curve_custom_date", NULL, value = Sys.Date() - 30, max = Sys.Date())
          ),
          tags$div(
            class = "yield-curve-plot-host",
            plotlyOutput("yield_curve_plot", height = "100%")
          )
        ),
        tags$div(
          class = "curve-tsv-wrap",
          textInput("curve_tsv", label = "TSV (current curve, tenors left-to-right):", value = "", width = "100%")
        )
      )
    )
  ),
  nav_panel(
    "FX Analysis",
    value = "fx",
    fillable = TRUE,
    tags$div(
      class = "fx-toolbar",
      tags$div(
        class = "fx-toolbar-action",
        actionButton("fx_load", "Load data", class = "btn-primary btn-sm")
      ),
      tags$div(
        class = "fx-toolbar-controls",
        selectInput(
          "fx_pair",
          "Pair",
          choices = c("USDRUB", "EURRUB", "CNYRUB"),
          selected = "USDRUB",
          width = "100%",
          selectize = FALSE
        ),
        dateRangeInput(
          "fx_period",
          "Period",
          start = as.Date("2015-01-01"),
          end = Sys.Date(),
          max = Sys.Date(),
          width = "100%"
        ),
        selectInput(
          "fx_window",
          "Window",
          choices = c(
            "156 weeks" = "156",
            "104 weeks" = "104",
            "208 weeks" = "208",
            "Since 2023" = "since_2023"
          ),
          selected = "156",
          width = "100%",
          selectize = FALSE
        ),
        selectInput(
          "fx_dollar_source",
          "Dollar index",
          choices = c(
            "FRED + synth" = "fred",
            "Synthetic" = "synthetic",
            "Blend" = "blend"
          ),
          selected = "fred",
          width = "100%",
          selectize = FALSE
        )
      )
    ),
    tags$div(
      class = "fx-analysis-panel",
      navset_card_tab(
        id = "fx_tabs",
        footer = span(class = "fx-status-footer", textOutput("fx_status", inline = TRUE)),
        nav_panel(
          "Factor model",
          card(
            card_header(
              class = "card-header-toolbar",
              "Factor decomposition",
              dateRangeInput(
                "fx_decomp_period",
                NULL,
                start = Sys.Date() - 90,
                end = Sys.Date(),
                max = Sys.Date(),
                width = "220px"
              )
            ),
            plotlyOutput("fx_decomp_plot", height = "380px")
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              card_header("Lag profile (Almon)"),
              plotlyOutput("fx_lag_plot", height = "320px")
            ),
            card(
              card_header("Rolling elasticities & R²"),
              plotlyOutput("fx_rolling_plot", height = "320px")
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              card_header("Horizon summary (M3)"),
              uiOutput("fx_m3_meta"),
              tags$div(class = "dt-fit-content", DTOutput("fx_m3_summary")),
              textAreaInput("fx_m3_tsv", "TSV", value = "", rows = 4, width = "100%")
            ),
            card(
              card_header("Monthly check (M4)"),
              tags$div(class = "dt-fit-content", DTOutput("fx_m4_table"))
            )
          ),
          card(
            card_header("Urals tax price (МЭР)"),
            uiOutput("fx_tax_status"),
            textAreaInput(
              "fx_tax_tsv",
              "Updates not yet in oil.xlsx (month, price) — paste into Excel:",
              value = "",
              rows = 3,
              width = "100%"
            )
          )
        ),
        nav_panel(
          "Seasonality",
          tags$div(
            class = "fx-season-toolbar",
            tags$div(class = "fx-season-years", uiOutput("fx_season_years_ui")),
            uiOutput("fx_season_n")
          ),
          layout_columns(
            col_widths = c(4, 4, 4),
            card(
              card_header("Average monthly log-return"),
              plotlyOutput("fx_season_month_plot", height = "360px")
            ),
            card(
              card_header("Year × month heatmap"),
              plotlyOutput("fx_season_heat_plot", height = "360px")
            ),
            card(
              card_header("Around tax date (28th)"),
              plotlyOutput("fx_season_tax_plot", height = "360px")
            )
          )
        )
      )
    )
  )
  )
)

server <- function(input, output, session) {
  stock_data <- reactiveVal(
    tibble(
      Ticker = default_tickers,
      Price = NA_real_,
      Time = NA_character_,
      ShortName = NA_character_,
      SecName = NA_character_
    )
  )

  dates <- as.character(seq(Sys.Date() - 6, Sys.Date(), by = "day"))
  today_chr <- as.character(Sys.Date())

  initial_data <- tibble(Indicator = indicators, Status = "none")
  initial_data[dates] <- NA
  initial_data["Time"] <- NA_character_

  data_values <- reactiveVal(initial_data)
  curve_history <- reactiveVal(NULL)
  curve_current <- reactiveVal(NULL)
  curve_download_failed <- reactiveVal(FALSE)

  observeEvent(input$update, {
    withProgress(message = "Fetching MOEX prices...", value = 0.5, {
      tickers <- vapply(
        default_tickers,
        function(t) input[[paste0("ticker_", t)]] %||% t,
        character(1),
        USE.NAMES = TRUE
      )

      stock_info <- tryCatch(
        getRecentStockPrices(tickers),
        error = function(e) {
          showNotification(paste("MOEX prices:", conditionMessage(e)), type = "error")
          NULL
        }
      )

      if (is.null(stock_info) || !"ticker" %in% names(stock_info)) {
        stock_info <- tibble(
          ticker = tickers,
          price = NA_real_,
          time = NA_character_,
          shortname = NA_character_,
          secname = NA_character_
        )
      }

      stock_info <- stock_info |>
        rename(Ticker = ticker, Price = price, Time = time, ShortName = shortname, SecName = secname)

      stock_info <- full_join(tibble(Ticker = tickers), stock_info, by = "Ticker")

      failed_tickers <- stock_info$Ticker[is.na(stock_info$Price)]
      if (length(failed_tickers) > 0) {
        moex_err <- lastSafeGetError("iss.moex.com")
        msg <- if (!is.null(moex_err) && all(is.na(stock_info$Price))) {
          paste0("MOEX prices unavailable: ", moex_err)
        } else if (!is.null(moex_err)) {
          paste0(
            "No price for: ", paste(failed_tickers, collapse = ", "),
            " (", moex_err, ")"
          )
        } else {
          paste("No price for:", paste(failed_tickers, collapse = ", "))
        }
        showNotification(msg, type = "warning", duration = 6)
      }

      stock_data(stock_info)
      updateTextInput(session, "priceTextOutput", value = toTsv(stock_info$Price))
    })
  })

  output$priceTable <- renderDT(
    {
      df <- stock_data()
      fresh_idx <- which(!is.na(df$Price))

      df <- formatTableDf(df, skip_cols = "Ticker")
      df$Ticker <- vapply(stock_data()$Ticker, function(t) {
        as.character(textInput(paste0("ticker_", t), label = NULL, value = t))
      }, character(1))

      tbl <- datatable(
        df,
        rownames = FALSE,
        escape = FALSE,
        options = dtCompactOptions,
        class = "compact"
      )
      if (length(fresh_idx) > 0) {
        tbl <- tbl |>
          formatStyle(
            "Price",
            target = "row",
            backgroundColor = styleEqual(fresh_idx - 1, rep("#d4edda", length(fresh_idx)))
          )
      }
      tbl
    },
    server = FALSE
  )

  observeEvent(input$get_data, {
    update_data <- data_values()
    update_data <- update_data |>
      mutate(across(all_of(dates), ~"loading"), Status = "loading")
    data_values(update_data)

    progress <- Progress$new(session, min = 0, max = 1)
    progress$set(message = "Fetching FSI data...", value = 0)

    date_from <- min(dates)
    date_to <- max(dates)

    safeFetch <- function(.f, ...) {
      fn <- .f
      args <- list(...)
      future_promise({
        loadFsiSources()
        tryCatch(do.call(fn, args), error = function(e) NULL)
      }, seed = TRUE)
    }

    promise_all(
      oil_current_prices = safeFetch(getCurrentOilPricesDynamic),
      fx_hist_rates = safeFetch(getHistFxRates, c("USD", "EUR", "CNY"), date_from, date_to),
      fx_current_rates = safeFetch(getCurrentFxRates, c("USD", "EUR", "CNY")),
      cbr_fx_rates = safeFetch(getCbrFxRates, c("US Dollar", "Euro", "Юань"), date_from, date_to),
      moex_hist_index_data = safeFetch(getHistIndexData, c("IMOEX", "MOEXFN", "RGBI", "RVI"), date_from, date_to),
      moex_current_index_data = safeFetch(getCurrentIndexData, c("IMOEX", "MOEXFN", "RGBI", "RVI")),
      gyields = safeFetch(getHistGyields, date_from, date_to, duration_years = c(0.25, 5), online = TRUE),
      gyields_latest = safeFetch(getCurrentGyield, duration_years = c(0.25, 5)),
      key_rate = safeFetch(getKeyRate, date_from, date_to),
      ruonia_rates = safeFetch(getRuonia, date_from, date_to),
      miacr_rates = safeFetch(getMiacr, date_from, date_to, duration = c(1, 7)),
      ifx_cbonds = safeFetch(getIfxCbonds, date_from, date_to),
      xccy_cbonds = safeFetch(getXccyCbonds, date_from, date_to),
      urals_cbonds = safeFetch(getUralsCbonds, date_from, date_to),
      brent_cbonds = safeFetch(getBrentCbonds, date_from, date_to),
      ttf_gas_cbonds = safeFetch(getTtfGasCbonds, date_from, date_to)
    ) %...>% (function(sources) {
      progress$set(value = 0.85, detail = "Assembling table")
      assembled <- buildFsiDataTable(update_data, dates, today_chr, sources, session)
      data_values(assembled)
      progress$set(value = 1)
      progress$close()
      updateFsiTextOutputs(session, assembled, dates, today_chr)
    }) %...!% (function(err) {
      progress$close()
      showNotification(
        paste("Error fetching data:", conditionMessage(err)),
        type = "error",
        duration = 10
      )
    })
  })


  output$data_table <- renderDT(
    {
      raw <- data_values()
      df <- formatTableDf(raw, skip_cols = "Status")
      df$Status <- vapply(raw$Status, statusBadge, character(1))

      tbl <- datatable(
        df,
        rownames = FALSE,
        escape = FALSE,
        options = dtCompactOptions,
        class = "compact"
      )

      if (today_chr %in% names(df)) {
        tbl <- tbl |>
          formatStyle(
            today_chr,
            backgroundColor = "#fff3cd",
            fontWeight = "bold"
          )
      }

      tbl
    },
    server = FALSE
  )

  refreshCurveArchive <- function() {
    csv_path <- file.path(here::here(), "dynamic.csv")
    if (dynamicCsvIsFresh(csv_path)) {
      return(invisible(NULL))
    }

    future_promise(
      {
        loadFsiSources()
        refreshDynamicCsv()
      },
      seed = TRUE
    ) %...>% (function(status) {
      if (identical(status, "busy")) {
        return(invisible(NULL))
      }
      if (!identical(status, "ok") && !identical(status, "fresh")) {
        curve_download_failed(TRUE)
        return(invisible(NULL))
      }
      hist2 <- tryCatch(
        getHistGyields(
          start_date = Sys.Date() - 400,
          end_date = Sys.Date(),
          duration_years = yield_grid,
          online = FALSE
        ),
        error = function(e) NULL
      )
      if (!is.null(hist2) && nrow(hist2) > 0) {
        curve_history(hist2)
        curve_download_failed(FALSE)
      }
    }) %...!% (function(err) {
      curve_download_failed(TRUE)
      message("[zcyc] Background refresh failed: ", conditionMessage(err))
    })
  }

  loadCurveData <- function() {
    csv_path <- file.path(here::here(), "dynamic.csv")
    have_local <- file.exists(csv_path)

    # Disk only. Network refresh and the live curve run in the background,
    # so a slow link (Posit, VPN) does not freeze the session the way a fast
    # local link never notices.
    if (have_local) {
      hist <- tryCatch(
        getHistGyields(
          start_date = Sys.Date() - 400,
          end_date = Sys.Date(),
          duration_years = yield_grid,
          online = FALSE
        ),
        error = function(e) {
          showNotification(paste("Yield curve history:", conditionMessage(e)), type = "error")
          NULL
        }
      )
      if (!is.null(hist) && nrow(hist) > 0) {
        curve_history(hist)
      }
      curve_download_failed(FALSE)
    } else {
      showNotification(
        "Yield curve archive is downloading in the background",
        type = "message",
        duration = 6
      )
    }

    if (!dynamicCsvIsFresh(csv_path)) {
      refreshCurveArchive()
    }

    grid <- yield_grid
    future_promise(
      {
        loadFsiSources()
        getCurrentGyield(duration_years = grid)
      },
      seed = TRUE
    ) %...>% (function(current) {
      curve_current(current)
    }) %...!% (function(err) {
      message("[zcyc] Current curve failed: ", conditionMessage(err))
    })
  }

  observeEvent(input$refresh_curve,
    {
      loadCurveData()
    },
    ignoreNULL = FALSE
  )

  output$curve_status <- renderUI({
    if (!isTRUE(curve_download_failed())) {
      return(NULL)
    }
    hist <- curve_history()
    stale_date <- if (!is.null(hist) && nrow(hist) > 0) {
      max(hist$date[!is.na(hist$yield)], na.rm = TRUE)
    } else {
      NA
    }
    label <- if (!is.na(stale_date)) {
      paste0("данные от ", format(stale_date), ", загрузка не удалась")
    } else {
      "загрузка dynamic.csv не удалась; локальный файл недоступен"
    }
    tags$p(class = "text-warning mb-2", label)
  })

  curve_tsv_values <- reactive({
    hist <- curve_history()
    req(hist)

    current <- curve_current()
    if (!is.null(current) && any(!is.na(current$yield))) {
      return(current |> arrange(duration) |> pull(yield))
    }

    today_hist <- curveForDate(hist, Sys.Date())
    if (!is.null(today_hist) && any(!is.na(today_hist$yield))) {
      return(today_hist$yield)
    }

    rep(NA_real_, length(yield_grid))
  })

  observe({
    updateTextInput(session, "curve_tsv", value = toTsv(curve_tsv_values()))
  })

  output$yield_curve_plot <- renderPlotly({
    hist <- curve_history()
    if (is.null(hist) || nrow(hist) == 0) {
      return(
        plot_ly() |>
          applyYieldCurveLayout(title = "No yield curve data — click Refresh") |>
          plotly::config(responsive = TRUE)
      )
    }

    p <- plot_ly()
    download_failed <- isTRUE(curve_download_failed())
    current <- curve_current()

    if (!is.null(current) && any(!is.na(current$yield))) {
      current_line <- current |>
        arrange(duration) |>
        transmute(tenor = duration, yield = yield)
      p <- add_trace(
        p,
        x = ~tenor,
        y = ~yield,
        data = current_line,
        type = "scatter",
        mode = "lines+markers",
        name = currentCurveLabel(current$date[1], download_failed = FALSE),
        line = list(width = 3, color = "#2c3e50")
      )
    } else {
      today_hist <- curveForDate(hist, Sys.Date())
      if (!is.null(today_hist) && any(!is.na(today_hist$yield))) {
        p <- add_trace(
          p,
          x = ~tenor,
          y = ~yield,
          data = today_hist,
          type = "scatter",
          mode = "lines+markers",
          name = currentCurveLabel(today_hist$curve_date[1], download_failed = download_failed),
          line = list(width = 3, color = "#2c3e50")
        )
      }
    }

    overlay_specs <- list(
      list(show = input$curve_show_yesterday, offset = 1, label = "Yesterday", color = "#3498db"),
      list(show = input$curve_show_week, offset = 7, label = "1 week ago", color = "#9b59b6"),
      list(show = input$curve_show_month, offset = 30, label = "1 month ago", color = "#e67e22"),
      list(show = input$curve_show_quarter, offset = 90, label = "3 months ago", color = "#1abc9c"),
      list(show = input$curve_show_year, offset = 365, label = "1 year ago", color = "#95a5a6")
    )

    for (spec in overlay_specs) {
      if (!isTRUE(spec$show)) {
        next
      }
      target <- Sys.Date() - spec$offset
      line <- curveForDate(hist, target)
      if (is.null(line) || all(is.na(line$yield))) {
        next
      }
      p <- add_trace(
        p,
        x = ~tenor,
        y = ~yield,
        data = line,
        type = "scatter",
        mode = "lines",
        name = paste0(spec$label, " (", line$curve_date[1], ")"),
        line = list(dash = "dot", color = spec$color)
      )
    }

    ma_window <- as.integer(input$curve_ma_window)
    if (!is.na(ma_window) && ma_window > 0) {
      ma_line <- movingAvgCurve(hist, ma_window)
      if (nrow(ma_line) > 0 && any(!is.na(ma_line$yield))) {
        p <- add_trace(
          p,
          x = ~tenor,
          y = ~yield,
          data = ma_line,
          type = "scatter",
          mode = "lines",
          name = paste0("MA ", ma_window, "d"),
          line = list(dash = "dash", color = "#c0392b", width = 2)
        )
      }
    }

    if (isTRUE(input$curve_show_custom)) {
      custom_line <- curveForDate(hist, input$curve_custom_date)
      if (!is.null(custom_line) && any(!is.na(custom_line$yield))) {
        p <- add_trace(
          p,
          x = ~tenor,
          y = ~yield,
          data = custom_line,
          type = "scatter",
          mode = "lines+markers",
          name = paste0("Custom (", custom_line$curve_date[1], ")"),
          line = list(color = "#16a085")
        )
      }
    }

    p |>
      applyYieldCurveLayout() |>
      plotly::config(responsive = TRUE)
  })

  # ---------------------------------------------------------------------------
  # FX Analysis
  # ---------------------------------------------------------------------------

  # Legend above the plot so it does not collide with the x-axis title.
  fxPlotLegend <- list(
    orientation = "h",
    yanchor = "bottom",
    y = 1.02,
    xanchor = "left",
    x = 0,
    bgcolor = "rgba(255,255,255,0.7)"
  )
  fxPlotMargin <- list(t = 48, b = 48, r = 40, l = 55)

  fx_panel <- reactiveVal(NULL)
  fx_m3_fit <- reactiveVal(NULL)
  fx_loading <- reactiveVal(FALSE)

  fxSeasonYears <- reactive({
    yrs <- suppressWarnings(as.integer(input$fx_season_years))
    yrs <- yrs[!is.na(yrs)]
    if (length(yrs) == 0) {
      return(integer())
    }
    sort(unique(yrs))
  })

  output$fx_status <- renderText({
    if (isTRUE(fx_loading())) {
      return("Loading…")
    }
    panel <- fx_panel()
    if (is.null(panel)) {
      return("Load data to estimate models")
    }
    tax_lab <- {
      lm <- panel$tax_info$last_month
      if (length(lm) == 0 || is.na(lm)) "n/a" else format(lm, "%Y-%m")
    }
    sprintf(
      "%s · %s · %dw · tax %s",
      panel$pair,
      panel$dollar_source_used,
      nrow(panel$weekly),
      tax_lab
    )
  })

  observeEvent(input$fx_load, {
    fx_loading(TRUE)
    pair <- input$fx_pair
    period <- input$fx_period
    dollar_source <- input$fx_dollar_source
    window <- input$fx_window

    progress <- Progress$new(session, min = 0, max = 1)
    progress$set(message = "Loading FX analysis data…", value = 0)

    future_promise(
      {
        loadFsiSources()
        loadFxAnalysisData(
          pair = pair,
          start_date = as.Date(period[[1]]),
          end_date = as.Date(period[[2]]),
          dollar_source = dollar_source,
          ttl_sec = 6 * 3600
        )
      },
      seed = TRUE
    ) %...>% (function(panel) {
      progress$set(value = 0.8, detail = "Estimating models")
      fit <- estimateM3(panel$weekly, window = window)
      fx_panel(panel)
      fx_m3_fit(fit)
      updateTextAreaInput(session, "fx_tax_tsv", value = panel$tax_info$tsv %||% "")
      if (isTRUE(fit$ok)) {
        summary_tbl <- summariseM3Horizons(panel$weekly, fit)
        updateTextAreaInput(session, "fx_m3_tsv", value = summary_tbl$tsv[[1]] %||% "")
      }
      fx_loading(FALSE)
      progress$close()
      for (w in panel$tax_info$warnings %||% character()) {
        showNotification(w, type = "warning", duration = 10)
      }
    }) %...!% (function(err) {
      fx_loading(FALSE)
      progress$close()
      showNotification(
        paste("FX analysis error:", conditionMessage(err)),
        type = "error",
        duration = 12
      )
    })
  })

  observeEvent(
    list(input$fx_window, fx_panel()),
    {
      panel <- fx_panel()
      req(panel)
      fit <- estimateM3(panel$weekly, window = input$fx_window)
      fx_m3_fit(fit)
      if (isTRUE(fit$ok)) {
        summary_tbl <- summariseM3Horizons(panel$weekly, fit)
        updateTextAreaInput(session, "fx_m3_tsv", value = summary_tbl$tsv[[1]] %||% "")
      }
    },
    ignoreInit = TRUE
  )

  output$fx_lag_plot <- renderPlotly({
    fit <- fx_m3_fit()
    if (is.null(fit) || !isTRUE(fit$ok)) {
      return(plotly::plotly_empty() |> layout(title = "Load data to estimate lag profile"))
    }
    k <- seq_along(fit$b_k) - 1L
    brent_df <- tibble(
      k = k,
      coef = fit$b_k,
      lo = fit$b_k - 2 * fit$se_b,
      hi = fit$b_k + 2 * fit$se_b,
      factor = "Brent"
    )
    disc_df <- tibble(
      k = k,
      coef = fit$g_k,
      lo = fit$g_k - 2 * fit$se_g,
      hi = fit$g_k + 2 * fit$se_g,
      factor = "Tax discount"
    )
    p <- plot_ly()
    p <- add_ribbons(
      p,
      data = brent_df,
      x = ~k,
      ymin = ~lo,
      ymax = ~hi,
      name = "Brent ±2 SE",
      line = list(color = "transparent"),
      fillcolor = "rgba(44,62,80,0.15)",
      showlegend = TRUE
    )
    p <- add_trace(
      p,
      data = brent_df,
      x = ~k,
      y = ~coef,
      type = "scatter",
      mode = "lines+markers",
      name = "Brent b_k",
      line = list(color = "#2c3e50")
    )
    if (isTRUE(fit$use_discount)) {
      p <- add_ribbons(
        p,
        data = disc_df,
        x = ~k,
        ymin = ~lo,
        ymax = ~hi,
        name = "Discount ±2 SE",
        line = list(color = "transparent"),
        fillcolor = "rgba(230,126,34,0.15)",
        showlegend = TRUE
      )
      p <- add_trace(
        p,
        data = disc_df,
        x = ~k,
        y = ~coef,
        type = "scatter",
        mode = "lines+markers",
        name = "Discount g_k",
        line = list(color = "#e67e22")
      )
    }
    p |>
      layout(
        xaxis = list(title = "Lag (weeks)"),
        yaxis = list(title = "Coefficient"),
        legend = fxPlotLegend,
        margin = fxPlotMargin
      ) |>
      plotly::config(responsive = TRUE)
  })

  output$fx_rolling_plot <- renderPlotly({
    panel <- fx_panel()
    if (is.null(panel)) {
      return(plotly::plotly_empty() |> layout(title = "Load data first"))
    }
    win <- suppressWarnings(as.integer(input$fx_window))
    if (is.na(win)) {
      win <- 156L
    }
    roll <- rollingM3(panel$weekly, window_size = win)
    if (nrow(roll) == 0) {
      return(plotly::plotly_empty() |> layout(title = "Not enough history for rolling window"))
    }
    plot_ly(roll, x = ~week_end) |>
      add_trace(y = ~bD, name = "bD (dollar)", type = "scatter", mode = "lines", yaxis = "y") |>
      add_trace(y = ~sum_b, name = "sum b (Brent)", type = "scatter", mode = "lines", yaxis = "y") |>
      add_trace(y = ~sum_g, name = "sum g (discount)", type = "scatter", mode = "lines", yaxis = "y") |>
      add_trace(y = ~r2, name = "R²", type = "scatter", mode = "lines", yaxis = "y2", line = list(dash = "dot")) |>
      layout(
        yaxis = list(title = "Elasticity"),
        yaxis2 = list(title = "R²", overlaying = "y", side = "right", range = c(0, 1)),
        legend = fxPlotLegend,
        margin = modifyList(fxPlotMargin, list(r = 55))
      ) |>
      plotly::config(responsive = TRUE)
  })

  output$fx_decomp_plot <- renderPlotly({
    panel <- fx_panel()
    fit <- fx_m3_fit()
    req(panel, fit, isTRUE(fit$ok))
    period <- input$fx_decomp_period
    decomp <- decomposeM3(
      panel$weekly,
      fit,
      from_date = as.Date(period[[1]]),
      to_date = as.Date(period[[2]])
    )
    if (nrow(decomp) == 0) {
      return(plotly::plotly_empty() |> layout(title = "No weeks in selected period"))
    }

    # Period totals: four factor bars + actual change.
    totals <- tibble(
      factor = factor(
        c("Dollar", "World oil", "Tax discount", "Ruble residual", "Actual Δs"),
        levels = c("Dollar", "World oil", "Tax discount", "Ruble residual", "Actual Δs")
      ),
      value = c(
        sum(decomp$dollar, na.rm = TRUE),
        sum(decomp$oil, na.rm = TRUE),
        sum(decomp$discount, na.rm = TRUE),
        sum(decomp$residual, na.rm = TRUE),
        sum(decomp$ds, na.rm = TRUE)
      )
    )

    plot_ly(
      totals,
      x = ~factor,
      y = ~value,
      type = "bar",
      marker = list(color = c("#3498db", "#e67e22", "#9b59b6", "#95a5a6", "#2c3e50")),
      text = ~sprintf("%+.4f", value),
      textposition = "outside",
      hovertemplate = "%{x}: %{y:.4f}<extra></extra>",
      showlegend = FALSE
    ) |>
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Log change over period"),
        shapes = list(list(
          type = "line",
          xref = "paper",
          x0 = 0,
          x1 = 1,
          y0 = 0,
          y1 = 0,
          line = list(color = "#bdc3c7", width = 1)
        )),
        margin = fxPlotMargin,
        uniformtext = list(minsize = 10, mode = "hide")
      ) |>
      plotly::config(responsive = TRUE)
  })

  output$fx_m3_meta <- renderUI({
    fit <- fx_m3_fit()
    if (is.null(fit) || !isTRUE(fit$ok)) {
      return(tags$p(class = "text-muted", "Model not estimated yet."))
    }
    lag_lab <- if (is.na(fit$brent_lag$mean_lag)) {
      sprintf("peak lag %s (%s)", fit$brent_lag$peak_lag, fit$brent_lag$note %||% "")
    } else {
      sprintf("mean lag %.1f weeks", fit$brent_lag$mean_lag)
    }
    tags$p(
      class = "small text-muted",
      sprintf(
        "R² = %.3f | n = %d | sum b = %.3f | sum g = %.3f | Brent %s | discount %s",
        fit$r2,
        fit$n,
        fit$sum_b,
        fit$sum_g,
        lag_lab,
        if (isTRUE(fit$use_discount)) "on" else "off (<104 weeks from 2021)"
      )
    )
  })

  output$fx_m3_summary <- renderDT({
    panel <- fx_panel()
    fit <- fx_m3_fit()
    if (is.null(panel) || is.null(fit) || !isTRUE(fit$ok)) {
      return(datatable(tibble(Info = "Load data first"), rownames = FALSE, options = list(dom = "t")))
    }
    summary_tbl <- summariseM3Horizons(panel$weekly, fit) |>
      select(horizon, ds, dollar, oil, discount, residual) |>
      mutate(across(-horizon, ~ round(.x, 4)))
    datatable(summary_tbl, rownames = FALSE, options = list(dom = "t", paging = FALSE))
  })

  output$fx_m4_table <- renderDT({
    panel <- fx_panel()
    if (is.null(panel)) {
      return(datatable(tibble(Info = "Load data first"), rownames = FALSE, options = list(dom = "t")))
    }
    tbl <- m4ComparisonTable(panel$monthly) |>
      mutate(across(where(is.numeric), ~ round(.x, 4)))
    datatable(tbl, rownames = FALSE, options = list(dom = "t", scrollX = TRUE, paging = FALSE))
  })

  output$fx_tax_status <- renderUI({
    panel <- fx_panel()
    if (is.null(panel)) {
      return(NULL)
    }
    info <- panel$tax_info
    pending_lab <- if (length(info$pending) == 0) {
      NULL
    } else {
      paste(
        vapply(info$pending, function(p) {
          sprintf("%s: %s", format(p$month, "%Y-%m"), p$status)
        }, character(1)),
        collapse = "; "
      )
    }
    tagList(
      tags$p(
        sprintf(
          "Last tax price month: %s",
          if (length(info$last_month) == 0 || is.na(info$last_month)) {
            "n/a"
          } else {
            format(info$last_month, "%Y-%m")
          }
        )
      ),
      if (!is.null(pending_lab)) tags$p(class = "text-warning", pending_lab)
    )
  })

  output$fx_season_years_ui <- renderUI({
    panel <- fx_panel()
    years <- if (is.null(panel) || nrow(panel$daily) == 0) {
      seq.int(2015L, as.integer(format(Sys.Date(), "%Y")))
    } else {
      sort(unique(as.integer(lubridate::year(panel$daily$date))))
    }
    years <- years[!is.na(years)]
    prev <- isolate(input$fx_season_years)
    selected <- if (!is.null(prev) && length(prev) > 0) {
      intersect(as.character(prev), as.character(years))
    } else {
      as.character(setdiff(years, 2022L))
    }
    if (length(selected) == 0) {
      selected <- as.character(years)
    }
    checkboxGroupInput(
      "fx_season_years",
      label = NULL,
      choices = setNames(as.character(years), as.character(years)),
      selected = selected,
      inline = TRUE
    )
  })

  output$fx_season_n <- renderUI({
    panel <- fx_panel()
    yrs <- fxSeasonYears()
    if (is.null(panel) || length(yrs) == 0) {
      return(tags$p(class = "text-muted small mb-0", "—"))
    }
    season <- monthlySeasonality(panel$daily, years = yrs)
    tags$p(
      class = "small text-muted mb-0",
      sprintf("%d years · %d month-returns", season$n_years, season$n_obs)
    )
  })

  output$fx_season_month_plot <- renderPlotly({
    panel <- fx_panel()
    yrs <- fxSeasonYears()
    req(panel, length(yrs) > 0)
    season <- monthlySeasonality(panel$daily, years = yrs)
    plot_ly(
      season$by_month,
      x = ~m,
      y = ~mean_ret,
      type = "bar",
      name = "Mean",
      error_y = list(array = season$by_month$sd_ret, color = "#95a5a6")
    ) |>
      add_trace(
        y = ~median_ret,
        type = "scatter",
        mode = "lines+markers",
        name = "Median",
        line = list(color = "#c0392b")
      ) |>
      layout(
        xaxis = list(title = "Calendar month", dtick = 1),
        yaxis = list(title = "Log return"),
        legend = fxPlotLegend,
        margin = fxPlotMargin
      ) |>
      plotly::config(responsive = TRUE)
  })

  output$fx_season_heat_plot <- renderPlotly({
    panel <- fx_panel()
    yrs <- fxSeasonYears()
    req(panel, length(yrs) > 0)
    season <- monthlySeasonality(panel$daily, years = yrs)
    heat <- season$heatmap
    plot_ly(
      heat,
      x = ~m,
      y = ~y,
      z = ~ret,
      type = "heatmap",
      colorscale = "RdBu",
      reversescale = TRUE
    ) |>
      layout(
        xaxis = list(title = "Month", dtick = 1),
        yaxis = list(title = "Year", dtick = 1),
        margin = fxPlotMargin
      ) |>
      plotly::config(responsive = TRUE)
  })

  output$fx_season_tax_plot <- renderPlotly({
    panel <- fx_panel()
    yrs <- fxSeasonYears()
    req(panel, length(yrs) > 0)
    tax_s <- taxDateSeasonality(panel$daily, years = yrs)
    prof <- tax_s$profile
    if (nrow(prof) == 0) {
      return(plotly::plotly_empty() |> layout(title = "No events in sample"))
    }
    p <- plot_ly(prof, x = ~offset) |>
      add_ribbons(
        ymin = ~q25,
        ymax = ~q75,
        name = "IQR",
        line = list(color = "transparent"),
        fillcolor = "rgba(52,152,219,0.25)"
      ) |>
      add_trace(
        y = ~mean_rel,
        type = "scatter",
        mode = "lines",
        name = "Mean path",
        line = list(color = "#2c3e50", width = 2)
      )
    if (nrow(tax_s$current) > 0) {
      p <- add_trace(
        p,
        data = tax_s$current,
        x = ~offset,
        y = ~rel,
        type = "scatter",
        mode = "lines+markers",
        name = "Current month",
        line = list(color = "#e74c3c", width = 2)
      )
    }
    p |>
      layout(
        xaxis = list(title = "Trading days vs tax date"),
        yaxis = list(title = "Log FX vs tax date"),
        shapes = list(list(
          type = "line",
          x0 = 0,
          x1 = 0,
          y0 = 0,
          y1 = 1,
          yref = "paper",
          line = list(dash = "dot", color = "#7f8c8d")
        )),
        legend = fxPlotLegend,
        margin = fxPlotMargin
      ) |>
      plotly::config(responsive = TRUE)
  })
}

shinyApp(ui = ui, server = server)
