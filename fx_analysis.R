source("utils.R")
source("fx.R")

library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(lubridate)
library(httr)
library(readr)
library(readxl)

# -----------------------------------------------------------------------------
# In-memory TTL cache (process-local)
# -----------------------------------------------------------------------------

.fxAnalysisCache <- new.env(parent = emptyenv())

.fxCacheGet <- function(key, ttl_sec) {
  entry <- .fxAnalysisCache[[key]]
  if (is.null(entry)) {
    return(NULL)
  }
  age <- as.numeric(difftime(Sys.time(), entry$time, units = "secs"))
  if (is.na(age) || age > ttl_sec) {
    return(NULL)
  }
  entry$value
}

.fxCacheSet <- function(key, value) {
  .fxAnalysisCache[[key]] <- list(time = Sys.time(), value = value)
  invisible(value)
}

clearFxAnalysisCache <- function() {
  rm(list = ls(.fxAnalysisCache), envir = .fxAnalysisCache)
  invisible(NULL)
}

# -----------------------------------------------------------------------------
# Calendar helpers
# -----------------------------------------------------------------------------

.prevBusinessDay <- function(dates) {
  dates <- as.Date(dates)
  out <- dates - 1L
  # Roll back weekends (Sat/Sun -> Friday).
  for (i in seq_len(2L)) {
    wd <- wday(out, week_start = 1L)
    out[wd >= 6L] <- out[wd >= 6L] - 1L
  }
  out
}

.monthStart <- function(dates) {
  floor_date(as.Date(dates), "month")
}

.russianMonthStem <- function(month_idx) {
  c(
    "январ", "феврал", "март", "апрел", "ма", "июн",
    "июл", "август", "сентябр", "октябр", "ноябр", "декабр"
  )[[as.integer(month_idx)]]
}

.monthUrlSlug <- function(month_idx) {
  c(
    "yanvar", "fevral", "mart", "aprel", "may", "iyun",
    "iyul", "avgust", "sentyabr", "oktyabr", "noyabr", "dekabr"
  )[[as.integer(month_idx)]]
}

# -----------------------------------------------------------------------------
# FRED CSV (no API key)
# -----------------------------------------------------------------------------

getFredCsvSeries <- function(series_id, start_date = as.Date("2014-01-01")) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", series_id)
  response <- safeGet(url, label = paste("FRED", series_id), timeout_sec = 60L)
  if (is.null(response)) {
    return(tibble(date = as.Date(character()), value = numeric()))
  }

  txt <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(txt) || !nzchar(txt)) {
    return(tibble(date = as.Date(character()), value = numeric()))
  }

  parsed <- tryCatch(
    read_csv(I(txt), show_col_types = FALSE, na = c("", ".", "NA")),
    error = function(e) NULL
  )
  if (is.null(parsed) || ncol(parsed) < 2L) {
    return(tibble(date = as.Date(character()), value = numeric()))
  }

  date_col <- names(parsed)[[1]]
  value_col <- names(parsed)[[2]]
  parsed |>
    transmute(
      date = as.Date(.data[[date_col]]),
      value = suppressWarnings(as.numeric(.data[[value_col]]))
    ) |>
    filter(!is.na(date), !is.na(value), date >= as.Date(start_date)) |>
    arrange(date)
}

# -----------------------------------------------------------------------------
# Synthetic DXY from CBR crosses (ICE weights)
# -----------------------------------------------------------------------------

.dxyCbrSpecs <- list(
  list(code = "R01235", name = "US Dollar", key = "USD"),
  list(code = "R01239", name = "Euro", key = "EUR"),
  list(code = "R01820", name = "Yen", key = "JPY"),
  list(code = "R01035", name = "Pound Sterling", key = "GBP"),
  list(code = "R01350", name = "Canadian Dollar", key = "CAD"),
  list(code = "R01770", name = "Swedish Krona", key = "SEK"),
  list(code = "R01775", name = "Swiss Franc", key = "CHF")
)

.fetchCbrByCode <- function(code, name, start_date, end_date) {
  start_str <- format(as.Date(start_date), "%d/%m/%Y")
  end_str <- format(as.Date(end_date), "%d/%m/%Y")
  url <- paste0(
    "https://www.cbr.ru/scripts/XML_dynamic.asp?date_req1=",
    start_str, "&date_req2=", end_str, "&VAL_NM_RQ=", code
  )
  response <- safeGet(url, label = paste("CBR FX", name))
  if (is.null(response)) {
    return(NULL)
  }

  xml_raw <- tryCatch(content(response, as = "raw"), error = function(e) NULL)
  if (is.null(xml_raw)) {
    return(NULL)
  }
  xml_text <- tryCatch(
    iconv(rawToChar(xml_raw), from = "windows-1251", to = "UTF-8"),
    error = function(e) {
      tryCatch(rawToChar(xml_raw), error = function(e2) NULL)
    }
  )
  if (is.null(xml_text)) {
    return(NULL)
  }

  parsed_xml <- tryCatch(xml2::read_xml(xml_text), error = function(e) NULL)
  if (is.null(parsed_xml)) {
    return(NULL)
  }

  records <- xml2::xml_find_all(parsed_xml, ".//Record")
  if (length(records) == 0) {
    return(NULL)
  }

  values <- as.numeric(gsub(",", ".", xml2::xml_text(xml2::xml_find_all(records, "Value"))))
  nominals <- as.numeric(xml2::xml_text(xml2::xml_find_all(records, "Nominal")))
  nominals[is.na(nominals) | nominals <= 0] <- 1

  tibble(
    date = lubridate::dmy(xml2::xml_attr(records, "Date")),
    value = values / nominals
  )
}

#' Synthetic ICE-style DXY from CBR RUB crosses.
#'
#' DXY = 50.14348112 * EURUSD^(-0.576) * USDJPY^0.136 * GBPUSD^(-0.119) *
#'       USDCAD^0.091 * USDSEK^0.042 * USDCHF^0.036
getSyntheticDxy <- function(start_date = as.Date("2014-01-01"),
                            end_date = Sys.Date()) {
  frames <- lapply(.dxyCbrSpecs, function(spec) {
    df <- .fetchCbrByCode(spec$code, spec$name, start_date, end_date)
    if (is.null(df) || nrow(df) == 0) {
      return(NULL)
    }
    df |>
      transmute(date, !!spec$key := value)
  })

  if (any(vapply(frames, is.null, logical(1)))) {
    return(tibble(date = as.Date(character()), value = numeric()))
  }

  wide <- Reduce(function(x, y) full_join(x, y, by = "date"), frames) |>
    arrange(date) |>
    filter(!if_any(-date, is.na))

  if (nrow(wide) == 0) {
    return(tibble(date = as.Date(character()), value = numeric()))
  }

  # RUB crosses: EURUSD = EUR/USD, USDJPY = USD/JPY, GBPUSD = GBP/USD,
  # USDCAD = USD/CAD, USDSEK = USD/SEK, USDCHF = USD/CHF
  wide |>
    transmute(
      date,
      value = 50.14348112 *
        (EUR / USD)^(-0.576) *
        (USD / JPY)^(0.136) *
        (GBP / USD)^(-0.119) *
        (USD / CAD)^(0.091) *
        (USD / SEK)^(0.042) *
        (USD / CHF)^(0.036)
    )
}

#' Merge FRED DTWEXBGS with synthetic DXY for trailing days / fallback.
combineDollarIndex <- function(fred_dxy,
                               synth_dxy,
                               prefer = c("fred", "synthetic", "blend")) {
  prefer <- match.arg(prefer)

  if (prefer == "synthetic") {
    return(synth_dxy |> mutate(source = "synthetic"))
  }

  if (nrow(fred_dxy) == 0 && nrow(synth_dxy) == 0) {
    return(tibble(date = as.Date(character()), value = numeric(), source = character()))
  }

  if (prefer == "fred" && nrow(fred_dxy) > 0) {
    last_fred <- max(fred_dxy$date)
    extra <- synth_dxy |>
      filter(date > last_fred) |>
      mutate(source = "synthetic")
    return(
      bind_rows(
        fred_dxy |> mutate(source = "fred"),
        extra
      ) |>
        arrange(date)
    )
  }

  if (nrow(fred_dxy) == 0) {
    return(synth_dxy |> mutate(source = "synthetic"))
  }

  # blend: FRED where available, else synthetic
  full_join(
    fred_dxy |> rename(fred = value),
    synth_dxy |> rename(synth = value),
    by = "date"
  ) |>
    transmute(
      date,
      value = coalesce(fred, synth),
      source = if_else(is.na(fred), "synthetic", "fred")
    ) |>
    filter(!is.na(value)) |>
    arrange(date)
}

# -----------------------------------------------------------------------------
# Urals tax price (МЭР)
# -----------------------------------------------------------------------------

oilXlsxPath <- function() {
  opt <- getOption("fsi.oil_xlsx", NULL)
  if (!is.null(opt) && nzchar(opt) && file.exists(opt)) {
    return(normalizePath(opt, winslash = "/", mustWork = TRUE))
  }
  candidates <- c(
    "oil.xlsx",
    file.path(getwd(), "oil.xlsx")
  )
  if (requireNamespace("here", quietly = TRUE)) {
    candidates <- c(candidates, file.path(here::here(), "oil.xlsx"))
  }
  for (path in unique(candidates)) {
    if (file.exists(path)) {
      return(normalizePath(path, winslash = "/", mustWork = TRUE))
    }
  }
  stop("oil.xlsx not found; set options(fsi.oil_xlsx = ...)")
}

uralsTaxUpdatesPath <- function() {
  candidates <- c(
    file.path("data", "urals_tax_price_updates.csv"),
    file.path(getwd(), "data", "urals_tax_price_updates.csv")
  )
  if (requireNamespace("here", quietly = TRUE)) {
    candidates <- c(
      candidates,
      file.path(here::here(), "data", "urals_tax_price_updates.csv")
    )
  }
  for (path in unique(candidates)) {
    dir <- dirname(path)
    if (!dir.exists(dir)) {
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    }
    if (file.exists(path) || dir.exists(dir)) {
      return(normalizePath(
        if (file.exists(path)) path else file.path(dir, "urals_tax_price_updates.csv"),
        winslash = "/",
        mustWork = FALSE
      ))
    }
  }
  file.path("data", "urals_tax_price_updates.csv")
}

readUralsTaxPriceFromXlsx <- function(path = oilXlsxPath()) {
  raw <- read_excel(path, sheet = "discount", skip = 1L)
  month_col <- names(raw)[[1]]
  raw |>
    transmute(
      month = as.Date(.monthStart(.data[[month_col]])),
      price_usd = suppressWarnings(as.numeric(oilprice_taxes_usd)),
      source = "oil.xlsx"
    ) |>
    filter(!is.na(month), !is.na(price_usd)) |>
    arrange(month)
}

readUralsTaxPriceUpdates <- function(path = uralsTaxUpdatesPath()) {
  if (!file.exists(path)) {
    return(tibble(
      month = as.Date(character()),
      price_usd = numeric(),
      source = character(),
      fetched_at = as.POSIXct(character())
    ))
  }
  df <- tryCatch(
    read_csv(path, show_col_types = FALSE),
    error = function(e) NULL
  )
  if (is.null(df) || nrow(df) == 0) {
    return(tibble(
      month = as.Date(character()),
      price_usd = numeric(),
      source = character(),
      fetched_at = as.POSIXct(character())
    ))
  }
  df |>
    transmute(
      month = as.Date(.monthStart(month)),
      price_usd = suppressWarnings(as.numeric(price_usd)),
      source = as.character(source %||% "updates.csv"),
      fetched_at = as.POSIXct(fetched_at)
    ) |>
    filter(!is.na(month), !is.na(price_usd)) |>
    arrange(month)
}

.appendUralsTaxUpdate <- function(month, price_usd, path = uralsTaxUpdatesPath()) {
  month <- as.Date(.monthStart(month))
  existing <- readUralsTaxPriceUpdates(path)
  existing <- existing |> filter(month != !!month)
  row <- tibble(
    month = month,
    price_usd = as.numeric(price_usd),
    source = "economy.gov.ru",
    fetched_at = Sys.time()
  )
  out <- bind_rows(existing, row) |> arrange(month)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(path), fileext = ".csv")
  write_csv(out, tmp)
  file.rename(tmp, path)
  invisible(out)
}

.uralsTaxPageUrl <- function(month) {
  month <- as.Date(.monthStart(month))
  slug <- .monthUrlSlug(month(month))
  sprintf(
    paste0(
      "https://economy.gov.ru/material/departments/d12/",
      "konyunktura_mirovyh_tovarnyh_rynkov/",
      "o_srednem_urovne_cen_nefti_sorta_yurals_za_%s_%d_goda.html"
    ),
    slug,
    year(month)
  )
}

.fetchUralsTaxPriceMonth <- function(month) {
  month <- as.Date(.monthStart(month))
  url <- .uralsTaxPageUrl(month)
  ua <- paste(
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64)",
    "AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36"
  )

  response <- tryCatch(
    GET(url, add_headers("User-Agent" = ua), httr::timeout(30)),
    error = function(e) NULL
  )
  if (is.null(response)) {
    return(list(status = "error", message = "request failed", price = NA_real_))
  }

  code <- status_code(response)
  if (code == 404L) {
    return(list(status = "not_published", message = "HTTP 404", price = NA_real_))
  }
  if (code != 200L) {
    return(list(
      status = "error",
      message = sprintf("HTTP %s", code),
      price = NA_real_
    ))
  }

  html <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(html)) {
    return(list(status = "error", message = "empty body", price = NA_real_))
  }

  title <- regmatches(html, regexpr("(?is)<title>[^<]+</title>", html, perl = TRUE))
  title <- if (length(title) == 0) "" else title[[1]]
  stem <- .russianMonthStem(month(month))
  year_chr <- as.character(year(month))
  title_ok <- grepl(stem, title, ignore.case = TRUE) && grepl(year_chr, title, fixed = TRUE)
  if (!title_ok) {
    return(list(
      status = "error",
      message = "title does not match expected month/year",
      price = NA_real_
    ))
  }

  hits <- regmatches(
    html,
    gregexpr("[0-9]+,[0-9]+\\s*долл", html, perl = TRUE, ignore.case = TRUE)
  )[[1]]
  if (length(hits) == 0) {
    return(list(status = "error", message = "price pattern not found", price = NA_real_))
  }

  price <- suppressWarnings(
    as.numeric(gsub(",", ".", sub("\\s*долл.*$", "", hits[[1]], ignore.case = TRUE)))
  )
  if (is.na(price) || price < 10 || price > 200) {
    return(list(
      status = "error",
      message = sprintf("price out of range: %s", price),
      price = NA_real_
    ))
  }

  list(status = "ok", message = "ok", price = price)
}

#' Fetch missing Urals tax-price months from economy.gov.ru into updates CSV.
#'
#' Does not write to oil.xlsx. Negative / pending results are TTL-cached.
updateUralsTaxPrice <- function(today = Sys.Date(),
                                ttl_sec = 6 * 3600) {
  cached <- .fxCacheGet("urals_tax_update", ttl_sec)
  if (!is.null(cached)) {
    return(cached)
  }

  xlsx_hist <- tryCatch(readUralsTaxPriceFromXlsx(), error = function(e) {
    tibble(month = as.Date(character()), price_usd = numeric(), source = character())
  })
  updates <- readUralsTaxPriceUpdates()

  known <- bind_rows(
    xlsx_hist |> select(month, price_usd, source),
    updates |> select(month, price_usd, source)
  ) |>
    arrange(month) |>
    distinct(month, .keep_all = TRUE)

  last_known <- if (nrow(known) == 0) {
    as.Date("2020-12-01")
  } else {
    max(known$month)
  }

  # Previous calendar month is the latest that can be published.
  target_last <- .monthStart(today) %m-% months(1)
  missing_months <- if (last_known >= target_last) {
    as.Date(character())
  } else {
    seq(last_known %m+% months(1), target_last, by = "month")
  }

  fetched <- list()
  pending <- list()
  warnings <- character()

  for (m in missing_months) {
    res <- .fetchUralsTaxPriceMonth(m)
    if (identical(res$status, "ok")) {
      .appendUralsTaxUpdate(m, res$price)
      fetched[[length(fetched) + 1L]] <- tibble(
        month = as.Date(m),
        price_usd = res$price,
        source = "economy.gov.ru"
      )
    } else if (identical(res$status, "not_published")) {
      day <- as.integer(format(today, "%d"))
      if (day <= 15L) {
        pending[[length(pending) + 1L]] <- list(
          month = as.Date(m),
          status = "awaiting_publication"
        )
      } else {
        warnings <- c(
          warnings,
          sprintf(
            paste0(
              "Налоговая цена Urals за %s ещё не опубликована на economy.gov.ru ",
              "(после 15-го). Внесите значение в oil.xlsx вручную."
            ),
            format(as.Date(m), "%Y-%m")
          )
        )
        pending[[length(pending) + 1L]] <- list(
          month = as.Date(m),
          status = "missing_after_deadline"
        )
      }
    } else {
      warnings <- c(
        warnings,
        sprintf("%s: %s", format(as.Date(m), "%Y-%m"), res$message)
      )
    }
  }

  # Current calendar month is not due yet; surface as awaiting once prior months are known.
  next_expected <- (if (nrow(known) == 0 && length(fetched) == 0) {
    as.Date("2021-01-01")
  } else {
    max(c(
      known$month,
      if (length(fetched)) bind_rows(fetched)$month else as.Date(character())
    ), na.rm = TRUE)
  }) %m+% months(1)
  if (next_expected == .monthStart(today) && length(pending) == 0) {
    pending[[length(pending) + 1L]] <- list(
      month = next_expected,
      status = "awaiting_publication"
    )
  }

  # Mismatch check: updates vs xlsx
  if (nrow(xlsx_hist) > 0 && nrow(updates) > 0) {
    both <- inner_join(
      xlsx_hist |> select(month, xlsx = price_usd),
      updates |> select(month, upd = price_usd),
      by = "month"
    ) |>
      filter(abs(xlsx - upd) > 0.01)
    if (nrow(both) > 0) {
      warnings <- c(
        warnings,
        sprintf(
          "Расхождение oil.xlsx и updates.csv: %s",
          paste(format(both$month, "%Y-%m"), collapse = ", ")
        )
      )
    }
  }

  updates2 <- readUralsTaxPriceUpdates()
  xlsx_months <- if (nrow(xlsx_hist) == 0) as.Date(character()) else xlsx_hist$month
  tsv_rows <- updates2 |>
    filter(!month %in% xlsx_months) |>
    transmute(
      month = format(month, "%Y-%m-%d"),
      price_usd = round(price_usd, 2)
    )

  result <- list(
    xlsx = xlsx_hist,
    updates = updates2,
    fetched = bind_rows(fetched),
    pending = pending,
    warnings = warnings,
    tsv = if (nrow(tsv_rows) == 0) {
      ""
    } else {
      paste(toTsv(tsv_rows), collapse = "\n")
    },
    last_month = if (nrow(known) == 0 && length(fetched) == 0) {
      as.Date(NA)
    } else {
      max(c(known$month, if (length(fetched)) bind_rows(fetched)$month else as.Date(character())), na.rm = TRUE)
    }
  )

  .fxCacheSet("urals_tax_update", result)
  result
}

#' Combined monthly tax price: xlsx preferred, then updates, then Brent-1.5 before 2021.
buildTaxPriceSeries <- function(brent_daily,
                                xlsx_hist = NULL,
                                updates = NULL) {
  if (is.null(xlsx_hist)) {
    xlsx_hist <- tryCatch(
      readUralsTaxPriceFromXlsx(),
      error = function(e) tibble(month = as.Date(character()), price_usd = numeric(), source = character())
    )
  }
  if (is.null(updates)) {
    updates <- readUralsTaxPriceUpdates()
  }

  brent_m <- brent_daily |>
    mutate(month = .monthStart(date)) |>
    group_by(month) |>
    summarise(brent_m = mean(value, na.rm = TRUE), .groups = "drop") |>
    filter(is.finite(brent_m))

  official <- bind_rows(
    xlsx_hist |> transmute(month, price_usd, source, approx = FALSE),
    updates |> transmute(month, price_usd, source, approx = FALSE)
  ) |>
    arrange(desc(source == "oil.xlsx"), month) |>
    distinct(month, .keep_all = TRUE)

  # Pre-2021 approximation from Brent.
  pre <- brent_m |>
    filter(month < as.Date("2021-01-01")) |>
    transmute(
      month,
      price_usd = brent_m - 1.5,
      source = "brent_minus_1.5",
      approx = TRUE
    ) |>
    filter(!month %in% official$month)

  bind_rows(official, pre) |>
    arrange(month)
}

#' Monthly log discount q_m = ln(P_tax) - ln(Brent_FRED_m).
#' Methodology jumps at 2024-01 and 2025-01 are zeroed in dq.
monthlyDiscount <- function(tax_prices, brent_daily) {
  brent_m <- brent_daily |>
    mutate(month = .monthStart(date)) |>
    group_by(month) |>
    summarise(brent_m = mean(value, na.rm = TRUE), .groups = "drop")

  tax_prices |>
    inner_join(brent_m, by = "month") |>
    filter(price_usd > 0, brent_m > 0) |>
    transmute(
      month,
      price_usd,
      brent_m,
      q = log(price_usd) - log(brent_m),
      approx = approx,
      source = source
    ) |>
    arrange(month) |>
    mutate(
      dq_raw = q - lag(q),
      # Drop methodology-change jumps (Dec->Jan 2024 and Dec->Jan 2025).
      method_break = month %in% as.Date(c("2024-01-01", "2025-01-01")),
      dq = if_else(method_break | (approx & month < as.Date("2021-01-01")), 0, dq_raw)
    )
}

#' Stretch monthly discount to week ends via mid-month linear interpolation.
weeklyDiscount <- function(monthly_q, week_ends) {
  week_ends <- as.Date(sort(unique(week_ends)))
  if (length(week_ends) == 0 || nrow(monthly_q) == 0) {
    return(tibble(
      week_end = as.Date(character()),
      q = numeric(),
      dq = numeric(),
      q_estimated = logical()
    ))
  }

  mq <- monthly_q |>
    mutate(mid = month + 14L) |>
    arrange(mid)

  last_official <- max(mq$month[!isTRUE(mq$approx)], na.rm = TRUE)
  if (!is.finite(last_official)) {
    last_official <- max(mq$month)
  }

  # Approx months before 2021: hold q constant in model via dq=0 already;
  # still interpolate level for completeness.
  q_interp <- approx(
    x = as.numeric(mq$mid),
    y = mq$q,
    xout = as.numeric(week_ends),
    method = "linear",
    rule = 2
  )$y

  tibble(
    week_end = week_ends,
    q = q_interp,
    q_estimated = week_ends > (last_official + 14L)
  ) |>
    mutate(dq = q - lag(q)) |>
    # Pre-2021: no independent discount signal.
    mutate(
      dq = if_else(week_end < as.Date("2021-01-01"), 0, dq)
    )
}

# -----------------------------------------------------------------------------
# FX panel (weekly)
# -----------------------------------------------------------------------------

.fxPairMap <- list(
  USDRUB = list(cbr = "US Dollar", label = "USDRUB"),
  EURRUB = list(cbr = "Euro", label = "EURRUB"),
  CNYRUB = list(cbr = "Юань", label = "CNYRUB")
)

#' Build weekly log-diff panel for factor models.
buildFxPanel <- function(pair = c("USDRUB", "EURRUB", "CNYRUB"),
                         start_date = as.Date("2015-01-01"),
                         end_date = Sys.Date(),
                         dollar_source = c("fred", "synthetic", "blend"),
                         tax_update = TRUE) {
  pair <- match.arg(pair)
  dollar_source <- match.arg(dollar_source)
  spec <- .fxPairMap[[pair]]

  if (isTRUE(tax_update)) {
    tax_info <- updateUralsTaxPrice(today = end_date)
  } else {
    tax_info <- list(
      xlsx = tryCatch(readUralsTaxPriceFromXlsx(), error = function(e) NULL),
      updates = readUralsTaxPriceUpdates(),
      warnings = character(),
      tsv = "",
      pending = list(),
      last_month = as.Date(NA)
    )
  }

  cbr <- getCbrFxRates(
    currency_names = spec$cbr,
    start_date = start_date,
    end_date = end_date
  ) |>
    filter(currency == spec$cbr, !is.na(value), value > 0) |>
    transmute(
      # CBR rate dated T reflects market T-1.
      date = .prevBusinessDay(date),
      fx = value
    ) |>
    distinct(date, .keep_all = TRUE) |>
    arrange(date)

  fred_dxy <- getFredCsvSeries("DTWEXBGS", start_date = start_date - 30)
  synth_dxy <- getSyntheticDxy(start_date = start_date - 30, end_date = end_date)
  dxy <- combineDollarIndex(fred_dxy, synth_dxy, prefer = dollar_source)

  brent <- getFredCsvSeries("DCOILBRENTEU", start_date = start_date - 30)

  tax_prices <- buildTaxPriceSeries(
    brent_daily = brent,
    xlsx_hist = tax_info$xlsx,
    updates = tax_info$updates
  )
  monthly_q <- monthlyDiscount(tax_prices, brent)

  daily <- cbr |>
    left_join(dxy |> select(date, dxy = value, dxy_source = source), by = "date") |>
    left_join(brent |> select(date, brent = value), by = "date") |>
    arrange(date) |>
    filter(date >= start_date, date <= end_date) |>
    # Carry market series over weekends / holidays after as-of alignment.
    tidyr::fill(dxy, dxy_source, brent, .direction = "down")

  daily <- daily |>
    filter(!is.na(fx), !is.na(dxy), !is.na(brent), fx > 0, dxy > 0, brent > 0)

  weekly <- daily |>
    # Weeks Mon–Sun; week_end is Sunday.
    mutate(week_end = floor_date(date, "week", week_start = 1L) + 6L) |>
    group_by(week_end) |>
    summarise(
      s = mean(log(fx), na.rm = TRUE),
      d = mean(log(dxy), na.rm = TRUE),
      brent_log = mean(log(brent), na.rm = TRUE),
      brent = mean(brent, na.rm = TRUE),
      fx = mean(fx, na.rm = TRUE),
      dxy = mean(dxy, na.rm = TRUE),
      dxy_source = {
        src <- dxy_source[!is.na(dxy_source)]
        if (length(src) == 0) NA_character_ else src[[length(src)]]
      },
      .groups = "drop"
    ) |>
    arrange(week_end) |>
    mutate(
      ds = s - lag(s),
      dd = d - lag(d),
      dBrent = brent_log - lag(brent_log)
    )

  wq <- weeklyDiscount(monthly_q, weekly$week_end)
  weekly <- weekly |>
    left_join(wq, by = "week_end") |>
    mutate(
      dq = coalesce(dq, 0),
      q_estimated = coalesce(q_estimated, TRUE)
    )

  # Monthly panel for M4
  monthly <- daily |>
    mutate(month = .monthStart(date)) |>
    group_by(month) |>
    summarise(
      s = mean(log(fx), na.rm = TRUE),
      d = mean(log(dxy), na.rm = TRUE),
      fx = mean(fx, na.rm = TRUE),
      dxy = mean(dxy, na.rm = TRUE),
      .groups = "drop"
    ) |>
    left_join(
      tax_prices |> select(month, p_tax = price_usd, tax_approx = approx),
      by = "month"
    ) |>
    arrange(month) |>
    mutate(
      ds = s - lag(s),
      dd = d - lag(d),
      dP_tax = if_else(
        !is.na(p_tax) & !is.na(lag(p_tax)) & p_tax > 0 & lag(p_tax) > 0,
        log(p_tax) - log(lag(p_tax)),
        NA_real_
      )
    )

  list(
    pair = pair,
    daily = daily,
    weekly = weekly,
    monthly = monthly,
    monthly_q = monthly_q,
    tax_prices = tax_prices,
    tax_info = tax_info,
    dollar_source_used = {
      src <- weekly$dxy_source
      src <- src[!is.na(src)]
      if (length(src) == 0) dollar_source else paste(unique(src), collapse = "+")
    },
    fred_dxy = fred_dxy,
    synth_dxy = synth_dxy
  )
}

#' Load (and TTL-cache) the full FX analysis bundle.
loadFxAnalysisData <- function(pair = "USDRUB",
                               start_date = as.Date("2015-01-01"),
                               end_date = Sys.Date(),
                               dollar_source = "fred",
                               ttl_sec = 6 * 3600) {
  key <- paste(pair, start_date, end_date, dollar_source, sep = "|")
  cached <- .fxCacheGet(paste0("panel:", key), ttl_sec)
  if (!is.null(cached)) {
    return(cached)
  }
  panel <- buildFxPanel(
    pair = pair,
    start_date = start_date,
    end_date = end_date,
    dollar_source = dollar_source,
    tax_update = TRUE
  )
  .fxCacheSet(paste0("panel:", key), panel)
  panel
}

# -----------------------------------------------------------------------------
# Newey–West + Almon lag (M3)
# -----------------------------------------------------------------------------

neweyWestVcov <- function(X, resid, lag = NULL) {
  X <- as.matrix(X)
  resid <- as.numeric(resid)
  n <- nrow(X)
  if (is.null(lag)) {
    lag <- max(1L, floor(n^(1 / 4)))
  }
  xtx_inv <- tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(xtx_inv)) {
    return(matrix(NA_real_, ncol(X), ncol(X)))
  }

  uX <- resid * X
  meat <- crossprod(uX)
  if (lag >= 1L) {
    for (l in seq_len(lag)) {
      w <- 1 - l / (lag + 1)
      gamma <- crossprod(uX[(l + 1):n, , drop = FALSE], uX[1:(n - l), , drop = FALSE])
      meat <- meat + w * (gamma + t(gamma))
    }
  }
  xtx_inv %*% meat %*% xtx_inv
}

.almonBasis <- function(k_max = 12L, degree = 2L) {
  k <- 0:k_max
  cbind(1, k, k^2)[, seq_len(degree + 1L), drop = FALSE]
}

.almonConstructed <- function(x, k_max = 12L, degree = 2L) {
  x <- as.numeric(x)
  n <- length(x)
  basis <- .almonBasis(k_max, degree)
  Z <- matrix(NA_real_, n, ncol(basis))
  for (t in seq_len(n)) {
    if (t <= k_max) {
      next
    }
    lags <- x[t:(t - k_max)]
    Z[t, ] <- as.numeric(crossprod(basis, lags))
  }
  Z
}

#' Estimate weekly Almon distributed-lag model M3.
estimateM3 <- function(weekly,
                       window = c("156", "104", "208", "since_2023"),
                       k_max = 12L,
                       min_discount_weeks = 104L) {
  window <- as.character(window)
  df <- weekly |>
    filter(!is.na(ds), !is.na(dd), !is.na(dBrent), !is.na(dq)) |>
    arrange(week_end)

  if (window == "since_2023") {
    df <- df |> filter(week_end >= as.Date("2023-01-01"))
  } else {
    n_w <- suppressWarnings(as.integer(window))
    if (!is.na(n_w) && nrow(df) > n_w) {
      df <- tail(df, n_w)
    }
  }

  if (nrow(df) < (k_max + 20L)) {
    return(list(ok = FALSE, message = "insufficient observations", data = df))
  }

  Zb <- .almonConstructed(df$dBrent, k_max = k_max)
  Zq <- .almonConstructed(df$dq, k_max = k_max)

  use_idx <- which(rowSums(is.na(Zb)) == 0)
  df2 <- df[use_idx, , drop = FALSE]
  Zb <- Zb[use_idx, , drop = FALSE]
  Zq <- Zq[use_idx, , drop = FALSE]

  weeks_from_2021 <- sum(df2$week_end >= as.Date("2021-01-01"))
  use_discount <- weeks_from_2021 >= min_discount_weeks

  y <- df2$ds
  X <- cbind(
    const = 1,
    dd = df2$dd,
    Zb0 = Zb[, 1],
    Zb1 = Zb[, 2],
    Zb2 = Zb[, 3]
  )
  coef_names <- c("a", "bD", "a0", "a1", "a2")
  if (use_discount) {
    X <- cbind(X, Zq0 = Zq[, 1], Zq1 = Zq[, 2], Zq2 = Zq[, 3])
    coef_names <- c(coef_names, "c0", "c1", "c2")
  }

  fit <- tryCatch(lm.fit(X, y), error = function(e) NULL)
  if (is.null(fit) || anyNA(fit$coefficients)) {
    return(list(ok = FALSE, message = "OLS failed", data = df2))
  }

  beta <- setNames(as.numeric(fit$coefficients), coef_names)
  resid <- as.numeric(fit$residuals)
  vcov <- neweyWestVcov(X, resid)
  dimnames(vcov) <- list(coef_names, coef_names)
  se <- sqrt(pmax(diag(vcov), 0))
  names(se) <- coef_names

  basis <- .almonBasis(k_max)
  b_idx <- c("a0", "a1", "a2")
  b_k <- as.numeric(basis %*% beta[b_idx])
  vb <- basis %*% vcov[b_idx, b_idx, drop = FALSE] %*% t(basis)
  se_b <- sqrt(pmax(diag(vb), 0))

  if (use_discount) {
    g_idx <- c("c0", "c1", "c2")
    g_k <- as.numeric(basis %*% beta[g_idx])
    vg <- basis %*% vcov[g_idx, g_idx, drop = FALSE] %*% t(basis)
    se_g <- sqrt(pmax(diag(vg), 0))
  } else {
    g_k <- rep(0, k_max + 1L)
    se_g <- rep(NA_real_, k_max + 1L)
  }

  .meanLag <- function(profile) {
    if (any(profile > 0) && any(profile < 0)) {
      return(list(
        mean_lag = NA_real_,
        peak_lag = which.max(abs(profile)) - 1L,
        note = "mixed signs; showing peak |coef| lag"
      ))
    }
    s <- sum(profile)
    if (!is.finite(s) || abs(s) < .Machine$double.eps) {
      return(list(mean_lag = NA_real_, peak_lag = NA_integer_, note = "zero sum"))
    }
    list(
      mean_lag = sum((0:k_max) * profile) / s,
      peak_lag = which.max(abs(profile)) - 1L,
      note = NA_character_
    )
  }

  r2 <- 1 - sum(resid^2) / sum((y - mean(y))^2)
  list(
    ok = TRUE,
    window = window,
    use_discount = use_discount,
    n = length(y),
    week_start = min(df2$week_end),
    week_end = max(df2$week_end),
    coefficients = beta,
    se = se,
    vcov = vcov,
    b_k = b_k,
    se_b = se_b,
    g_k = g_k,
    se_g = se_g,
    sum_b = sum(b_k),
    sum_g = sum(g_k),
    bD = unname(beta[["bD"]]),
    brent_lag = .meanLag(b_k),
    discount_lag = .meanLag(g_k),
    r2 = r2,
    data = df2,
    resid = resid,
    X = X,
    y = y
  )
}

#' Rolling M3 elasticities and R² for chart 2.
rollingM3 <- function(weekly,
                      window_size = 156L,
                      k_max = 12L,
                      step = 4L) {
  df <- weekly |>
    filter(!is.na(ds), !is.na(dd), !is.na(dBrent), !is.na(dq)) |>
    arrange(week_end)

  if (nrow(df) < window_size) {
    return(tibble(
      week_end = as.Date(character()),
      bD = numeric(),
      sum_b = numeric(),
      sum_g = numeric(),
      r2 = numeric()
    ))
  }

  ends <- seq(window_size, nrow(df), by = step)
  rows <- lapply(ends, function(i) {
    slice <- df[(i - window_size + 1L):i, , drop = FALSE]
    fit <- estimateM3(slice, window = as.character(window_size), k_max = k_max)
    if (!isTRUE(fit$ok)) {
      return(NULL)
    }
    tibble(
      week_end = max(slice$week_end),
      bD = fit$bD,
      sum_b = fit$sum_b,
      sum_g = fit$sum_g,
      r2 = fit$r2
    )
  })
  bind_rows(rows)
}

#' Four-factor cumulative decomposition over a horizon (no look-ahead).
decomposeM3 <- function(weekly,
                        fit,
                        from_date,
                        to_date = max(weekly$week_end),
                        k_max = 12L) {
  df <- weekly |> arrange(week_end)
  from_date <- as.Date(from_date)
  to_date <- as.Date(to_date)

  idx <- which(df$week_end >= from_date & df$week_end <= to_date)
  if (length(idx) == 0) {
    return(tibble())
  }

  b_k <- fit$b_k
  g_k <- if (isTRUE(fit$use_discount)) fit$g_k else rep(0, k_max + 1L)
  bD <- fit$bD

  contrib <- lapply(idx, function(t) {
    if (t <= k_max) {
      return(NULL)
    }
    dd <- df$dd[t]
    dB <- df$dBrent[t:(t - k_max)]
    dq <- df$dq[t:(t - k_max)]
    tibble(
      week_end = df$week_end[t],
      ds = df$ds[t],
      dollar = bD * dd,
      oil = sum(b_k * dB),
      discount = sum(g_k * dq),
      q_estimated = isTRUE(df$q_estimated[t])
    ) |>
      mutate(residual = ds - dollar - oil - discount)
  })

  bind_rows(contrib)
}

#' Horizon summary for M3 with TSV line.
summariseM3Horizons <- function(weekly, fit, as_of = max(weekly$week_end)) {
  as_of <- as.Date(as_of)
  horizons <- list(
    "1w" = as_of - 7L,
    "1m" = as_of - 30L,
    "3m" = as_of - 91L,
    "ytd" = as.Date(paste0(format(as_of, "%Y"), "-01-01"))
  )

  rows <- lapply(names(horizons), function(nm) {
    decomp <- decomposeM3(weekly, fit, from_date = horizons[[nm]], to_date = as_of)
    if (nrow(decomp) == 0) {
      return(tibble(
        horizon = nm,
        ds = NA_real_,
        dollar = NA_real_,
        oil = NA_real_,
        discount = NA_real_,
        residual = NA_real_
      ))
    }
    tibble(
      horizon = nm,
      ds = sum(decomp$ds, na.rm = TRUE),
      dollar = sum(decomp$dollar, na.rm = TRUE),
      oil = sum(decomp$oil, na.rm = TRUE),
      discount = sum(decomp$discount, na.rm = TRUE),
      residual = sum(decomp$residual, na.rm = TRUE)
    )
  })
  out <- bind_rows(rows)
  out$r2 <- fit$r2
  out$tsv <- paste(toTsv(out |> select(horizon, ds, dollar, oil, discount, residual)), collapse = "\n")
  out
}

# -----------------------------------------------------------------------------
# Monthly check M4
# -----------------------------------------------------------------------------

estimateM4 <- function(monthly, start_date = NULL, lag_max = 3L) {
  df <- monthly |>
    filter(!is.na(ds), !is.na(dd), !is.na(dP_tax)) |>
    arrange(month)

  if (!is.null(start_date)) {
    df <- df |> filter(month >= as.Date(start_date))
  }

  if (nrow(df) < (lag_max + 8L)) {
    return(list(ok = FALSE, message = "insufficient observations", data = df))
  }

  n <- nrow(df)
  Xlags <- matrix(NA_real_, n, lag_max + 1L)
  for (j in 0:lag_max) {
    Xlags[(j + 1):n, j + 1L] <- df$dP_tax[1:(n - j)]
  }

  use <- which(rowSums(is.na(Xlags)) == 0)
  y <- df$ds[use]
  X <- cbind(const = 1, dd = df$dd[use], Xlags[use, , drop = FALSE])
  colnames(X) <- c("a", "bD", paste0("b", 0:lag_max))

  fit <- tryCatch(lm.fit(X, y), error = function(e) NULL)
  if (is.null(fit) || anyNA(fit$coefficients)) {
    return(list(ok = FALSE, message = "OLS failed", data = df[use, ]))
  }

  beta <- setNames(as.numeric(fit$coefficients), colnames(X))
  resid <- as.numeric(fit$residuals)
  vcov <- neweyWestVcov(X, resid, lag = lag_max)
  dimnames(vcov) <- list(colnames(X), colnames(X))
  se <- setNames(sqrt(pmax(diag(vcov), 0)), colnames(X))
  r2 <- 1 - sum(resid^2) / sum((y - mean(y))^2)

  list(
    ok = TRUE,
    n = length(y),
    month_start = min(df$month[use]),
    month_end = max(df$month[use]),
    coefficients = beta,
    se = se,
    sum_b = sum(beta[paste0("b", 0:lag_max)]),
    r2 = r2,
    data = df[use, ]
  )
}

m4ComparisonTable <- function(monthly) {
  full <- estimateM4(monthly, start_date = NULL)
  since <- estimateM4(monthly, start_date = as.Date("2023-01-01"))

  .row <- function(fit, label) {
    if (!isTRUE(fit$ok)) {
      return(tibble(
        sample = label,
        a = NA_real_, se_a = NA_real_,
        bD = NA_real_, se_bD = NA_real_,
        b0 = NA_real_, se_b0 = NA_real_,
        b1 = NA_real_, se_b1 = NA_real_,
        b2 = NA_real_, se_b2 = NA_real_,
        b3 = NA_real_, se_b3 = NA_real_,
        sum_b = NA_real_, r2 = NA_real_, n = NA_integer_
      ))
    }
    tibble(
      sample = label,
      a = fit$coefficients[["a"]],
      se_a = fit$se[["a"]],
      bD = fit$coefficients[["bD"]],
      se_bD = fit$se[["bD"]],
      b0 = fit$coefficients[["b0"]],
      se_b0 = fit$se[["b0"]],
      b1 = fit$coefficients[["b1"]],
      se_b1 = fit$se[["b1"]],
      b2 = fit$coefficients[["b2"]],
      se_b2 = fit$se[["b2"]],
      b3 = fit$coefficients[["b3"]],
      se_b3 = fit$se[["b3"]],
      sum_b = fit$sum_b,
      r2 = fit$r2,
      n = fit$n
    )
  }

  bind_rows(
    .row(full, "full sample"),
    .row(since, "since 2023")
  )
}

# -----------------------------------------------------------------------------
# Seasonality
# -----------------------------------------------------------------------------

monthlySeasonality <- function(daily_fx,
                               years = NULL) {
  if (is.null(years) || length(years) == 0) {
    years <- sort(unique(year(daily_fx$date)))
    years <- years[years != 2022L]
  }
  years <- as.integer(years)

  df <- daily_fx |>
    arrange(date) |>
    filter(
      year(date) %in% years,
      !is.na(fx),
      fx > 0
    )

  monthly <- df |>
    mutate(month = .monthStart(date), y = year(date), m = month(date)) |>
    group_by(month, y, m) |>
    summarise(s = mean(log(fx), na.rm = TRUE), .groups = "drop") |>
    arrange(month) |>
    mutate(ret = s - lag(s)) |>
    filter(!is.na(ret))

  by_month <- monthly |>
    group_by(m) |>
    summarise(
      mean_ret = mean(ret, na.rm = TRUE),
      median_ret = median(ret, na.rm = TRUE),
      sd_ret = sd(ret, na.rm = TRUE),
      weaken_share = mean(ret > 0, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )

  heatmap <- monthly |>
    select(y, m, ret)

  list(
    by_month = by_month,
    heatmap = heatmap,
    n_years = n_distinct(monthly$y),
    n_obs = nrow(monthly)
  )
}

#' Tax-date event window: -10 .. +5 trading days around the 28th (shifted to biz day).
taxDateSeasonality <- function(daily_fx,
                               years = NULL,
                               pre = 10L,
                               post = 5L) {
  df <- daily_fx |>
    arrange(date) |>
    filter(!is.na(fx), fx > 0) |>
    mutate(log_fx = log(fx))

  if (is.null(years) || length(years) == 0) {
    years <- sort(unique(year(df$date)))
    years <- years[years != 2022L]
  }
  years <- as.integer(years)

  events <- lapply(years, function(y) {
    lapply(1:12, function(m) {
      d0 <- as.Date(sprintf("%04d-%02d-28", y, m))
      # Shift to business day if weekend.
      wd <- wday(d0, week_start = 1L)
      if (wd == 6L) d0 <- d0 + 2L
      if (wd == 7L) d0 <- d0 + 1L
      # Nearest available trading day in sample.
      if (!d0 %in% df$date) {
        candidates <- df$date[df$date >= d0]
        if (length(candidates) == 0) {
          return(NULL)
        }
        d0 <- candidates[[1]]
      }
      i <- match(d0, df$date)
      if (is.na(i) || i <= pre || (i + post) > nrow(df)) {
        return(NULL)
      }
      window <- df[(i - pre):(i + post), , drop = FALSE]
      tibble(
        event_year = y,
        event_month = m,
        event_date = d0,
        offset = (-pre):post,
        log_fx = window$log_fx,
        rel = window$log_fx - window$log_fx[pre + 1L]
      )
    })
  })

  long <- bind_rows(unlist(events, recursive = FALSE))
  if (nrow(long) == 0) {
    return(list(
      profile = tibble(offset = integer(), mean_rel = numeric(), q25 = numeric(), q75 = numeric()),
      current = tibble(),
      n_events = 0L
    ))
  }

  profile <- long |>
    group_by(offset) |>
    summarise(
      mean_rel = mean(rel, na.rm = TRUE),
      q25 = quantile(rel, 0.25, na.rm = TRUE, names = FALSE),
      q75 = quantile(rel, 0.75, na.rm = TRUE, names = FALSE),
      .groups = "drop"
    )

  # Current month overlay
  cy <- year(Sys.Date())
  cm <- month(Sys.Date())
  current <- long |> filter(event_year == cy, event_month == cm)

  list(profile = profile, current = current, n_events = n_distinct(paste(long$event_year, long$event_month)))
}
