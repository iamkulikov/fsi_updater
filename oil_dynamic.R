source("utils.R")

library(tibble)
library(jsonlite)
library(openssl)
library(websocket)
library(later)

.profinanceUserAgent <- paste(
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64)",
  "AppleWebKit/537.36 (KHTML, like Gecko) Chrome/114.0.0.0 Safari/537.36"
)

.profinanceWsLogged <- FALSE

.emptyOilPrices <- function() {
  naTibble(
    oil = c("urals", "brent"),
    price = NA_real_,
    date = Sys.Date(),
    time = NA_character_
  )
}

.extractProfinanceVar <- function(html, name) {
  pattern <- paste0(name, '\\s*=\\s*"([^"]+)"')
  match <- regmatches(html, regexpr(pattern, html))
  if (length(match) == 0) {
    return(NA_character_)
  }
  sub(pattern, "\\1", match)
}

scrapeProfinanceKeys <- function() {
  response <- safeGet(
    "https://www.profinance.ru/urals/",
    add_headers("User-Agent" = .profinanceUserAgent),
    timeout_sec = 20L,
    label = "profinance urals keys"
  )
  if (is.null(response)) {
    return(NULL)
  }

  html <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(html)) {
    return(NULL)
  }

  sid <- .extractProfinanceVar(html, "m_sid")
  key <- .extractProfinanceVar(html, "m_key")
  iv <- .extractProfinanceVar(html, "m_iv")
  if (any(is.na(c(sid, key, iv))) || any(c(sid, key, iv) == "")) {
    return(NULL)
  }

  list(sid = sid, key = key, iv = iv)
}

.extractQuotePrice <- function(row) {
  last_val <- row[["last"]]
  if (!is.null(last_val) && !is.na(last_val) && nzchar(as.character(last_val))) {
    return(suppressWarnings(as.numeric(last_val)))
  }

  bid <- suppressWarnings(as.numeric(row[["bid"]]))
  ask <- suppressWarnings(as.numeric(row[["ask"]]))
  if (!is.na(bid) && !is.na(ask)) {
    return((bid + ask) / 2)
  }
  if (!is.na(bid)) {
    return(bid)
  }
  if (!is.na(ask)) {
    return(ask)
  }
  NA_real_
}

.updateQuoteEnv <- function(quotes, rows) {
  if (!is.data.frame(rows) || nrow(rows) == 0) {
    return(invisible(NULL))
  }

  for (i in seq_len(nrow(rows))) {
    row <- rows[i, , drop = FALSE]
    ticker <- row[["ticker"]]
    if (is.null(ticker) || is.na(ticker)) {
      next
    }

    price <- .extractQuotePrice(row)
    if (is.na(price)) {
      next
    }

    msg_type <- row[["msg"]]
    has_last <- identical(msg_type, "lastprice")
    existing <- quotes[[ticker]]
    if (has_last || is.null(existing)) {
      time_val <- row[["utcdt"]]
      if (is.null(time_val) || is.na(time_val)) {
        time_val <- NA_character_
      }
      quotes[[ticker]] <- list(price = price, time = as.character(time_val))
    }
  }

  invisible(NULL)
}

.getCurrentOilPricesDynamicImpl <- function(timeout_sec = 10L) {
  empty <- .emptyOilPrices()
  keys <- scrapeProfinanceKeys()
  if (is.null(keys)) {
    return(empty)
  }

  quotes <- new.env(parent = emptyenv())
  ws <- NULL
  on.exit({
    if (!is.null(ws)) {
      tryCatch(ws$close(), error = function(e) NULL)
    }
  }, add = TRUE)

  key_raw <- base64_decode(keys$key)
  iv_raw <- base64_decode(keys$iv)

  ws <- WebSocket$new(
    "wss://jq.profinance.ru/qs",
    headers = list(
      Origin = "https://www.profinance.ru",
      "User-Agent" = .profinanceUserAgent
    ),
    autoConnect = FALSE
  )

  ws$onOpen(function(event) {
    open_msg <- toJSON(
      list(
        msg = "open",
        sid = keys$sid,
        tickers = c("BrentNWE", "Urals_med")
      ),
      auto_unbox = TRUE
    )
    ws$send(open_msg)
  })

  ws$onMessage(function(event) {
    outer <- tryCatch(fromJSON(event$data), error = function(e) NULL)
    if (is.null(outer) || is.null(outer$data)) {
      return()
    }

    plain <- tryCatch(
      {
        cipher <- base64_decode(outer$data)
        rawToChar(aes_cbc_decrypt(cipher, key = key_raw, iv = iv_raw))
      },
      error = function(e) NULL
    )
    if (is.null(plain)) {
      return()
    }

    if (isTRUE(getOption("fsi.debug", FALSE)) && !.profinanceWsLogged) {
      message("[oil_dynamic] Decrypted sample: ", plain)
      .profinanceWsLogged <<- TRUE
    }

    rows <- tryCatch(fromJSON(plain), error = function(e) NULL)
    .updateQuoteEnv(quotes, rows)
  })

  connect_ok <- tryCatch(ws$connect(), error = function(e) FALSE)
  if (isFALSE(connect_ok)) {
    return(empty)
  }

  needed <- c("BrentNWE", "Urals_med")
  deadline <- Sys.time() + timeout_sec
  while (Sys.time() < deadline) {
    later::run_now()
    got <- names(as.list(quotes))
    if (all(needed %in% got)) {
      break
    }
    Sys.sleep(0.05)
  }

  ws$close()
  ws <- NULL

  urals <- quotes[["Urals_med"]]
  brent <- quotes[["BrentNWE"]]
  if (is.null(urals) || is.null(brent)) {
    return(empty)
  }

  time_value <- brent$time %||% urals$time
  if (is.null(time_value) || is.na(time_value) || time_value == "") {
    time_value <- format(Sys.time(), "%H:%M:%S")
  }

  tibble(
    oil = c("urals", "brent"),
    price = c(urals$price, brent$price),
    date = Sys.Date(),
    time = time_value
  )
}

#' Current Urals/Brent via Profinance WebSocket (no session memoisation).
#'
#' A successful result is reused for up to 60s; NA / empty results are never cached.
getCurrentOilPricesDynamic <- function(timeout_sec = 10L) {
  cache <- getOption("fsi.oil_price_cache", default = NULL)
  if (
    is.list(cache) &&
      !is.null(cache$ts) &&
      !is.null(cache$value) &&
      difftime(Sys.time(), cache$ts, units = "secs") < 60 &&
      is.data.frame(cache$value) &&
      nrow(cache$value) > 0 &&
      any(!is.na(cache$value$price))
  ) {
    return(cache$value)
  }

  value <- .getCurrentOilPricesDynamicImpl(timeout_sec = timeout_sec)
  if (is.data.frame(value) && nrow(value) > 0 && any(!is.na(value$price))) {
    options(fsi.oil_price_cache = list(ts = Sys.time(), value = value))
  }
  value
}
