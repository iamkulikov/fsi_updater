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

plan(multisession)

fsiSourceFiles <- c(
  "utils.R",
  "moex_share_prices.R",
  "oil_dynamic.R",
  "zcyc.R",
  "moex_indices.R",
  "fx.R",
  "cbonds_indices.R",
  "cbr_mmarket.R"
)
fsiAppDir <- here::here()

loadFsiSources <- function() {
  if (exists(".fsi_worker_ready", envir = .GlobalEnv, inherits = FALSE)) {
    return(invisible(NULL))
  }

  owd <- getwd()
  on.exit(setwd(owd), add = TRUE)
  setwd(fsiAppDir)

  for (file_name in fsiSourceFiles) {
    source(file.path(fsiAppDir, file_name), local = FALSE)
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

currentCurveLabel <- function(curve_date) {
  if (length(curve_date) == 0 || all(is.na(curve_date))) {
    return("Latest")
  }
  curve_date <- as.Date(curve_date[1])
  if (is.na(curve_date)) {
    return("Latest")
  }
  if (curve_date == Sys.Date()) {
    paste0("Today (", format(Sys.Date()), ")")
  } else {
    paste0("Latest (", curve_date, ")")
  }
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
    list(name = "IFX Cbonds", failed = sourceFailed(ifx_cbonds, "value"), message = "no IFX data"),
    list(name = "XCCY Cbonds", failed = sourceFailed(xccy_cbonds, "value"), message = "no XCCY data"),
    list(name = "Urals Cbonds", failed = sourceFailed(urals_cbonds, "value"), message = "no Urals history"),
    list(name = "Brent Cbonds", failed = sourceFailed(brent_cbonds, "value"), message = "no Brent history"),
    list(name = "TTF gas Cbonds", failed = sourceFailed(ttf_gas_cbonds, "value"), message = "no TTF gas history")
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
    card(
      card_header("FX Analysis"),
      card_body(
        p(
          class = "text-muted",
          "This tab is reserved for future FX analytics.",
          "The data sources are already collected on the FSI Components tab."
        ),
        tags$ul(
          tags$li("Moving-average FX levels with volatility bands"),
          tags$li("Market vs CBR rate spread (TOD minus official fixing)"),
          tags$li("Cross-currency (XCCY) implied USD/RUB levels")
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
        showNotification(
          paste("No price for:", paste(failed_tickers, collapse = ", ")),
          type = "warning",
          duration = 6
        )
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
      })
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

  loadCurveData <- function() {
    withProgress(message = "Loading yield curve history...", value = 0.4, {
      hist <- tryCatch(
        getHistGyields(
          start_date = Sys.Date() - 400,
          end_date = Sys.Date(),
          duration_years = yield_grid,
          online = TRUE
        ),
        error = function(e) {
          showNotification(paste("Yield curve history:", conditionMessage(e)), type = "error")
          NULL
        }
      )

      if (is.null(hist) || nrow(hist) == 0) {
        showNotification("Yield curve history unavailable", type = "warning")
        return(NULL)
      }

      curve_history(hist)
      hist
    })
  }

  observeEvent(input$refresh_curve,
    {
      loadCurveData()
    },
    ignoreNULL = FALSE
  )

  curve_tsv_values <- reactive({
    hist <- curve_history()
    req(hist)

    current <- tryCatch(getCurrentGyield(duration_years = yield_grid), error = function(e) NULL)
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

    current <- tryCatch(getCurrentGyield(duration_years = yield_grid), error = function(e) NULL)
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
        name = currentCurveLabel(current$date[1]),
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
          name = currentCurveLabel(today_hist$curve_date[1]),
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
}

shinyApp(ui = ui, server = server)
