library(httr)
library(memoise)
library(tibble)

# In-memory cache for the current R session (network lookups, etc.)
session_cache <- cache_memory()

# Host skip / last-error state for safeGet (process-local).
.safeGetState <- new.env(parent = emptyenv())
.safeGetState$host_skip_until <- list()
.safeGetState$last_errors <- list()

.fsiCaBundlePath <- NULL

#' Resolve path to the Russian Trusted Root CA shipped with the app.
russianTrustedRootCaPath <- function() {
  candidates <- c(
    file.path("certs", "russian_trusted_root_ca.pem"),
    file.path(getwd(), "certs", "russian_trusted_root_ca.pem")
  )
  if (requireNamespace("here", quietly = TRUE)) {
    candidates <- c(candidates, file.path(here::here(), "certs", "russian_trusted_root_ca.pem"))
  }
  for (path in unique(candidates)) {
    if (file.exists(path)) {
      return(normalizePath(path, winslash = "/", mustWork = TRUE))
    }
  }
  stop("Missing certs/russian_trusted_root_ca.pem")
}

#' Base system / curl CA bundle (first existing candidate).
baseCaBundlePath <- function() {
  candidates <- c(
    Sys.getenv("CURL_CA_BUNDLE", unset = ""),
    Sys.getenv("SSL_CERT_FILE", unset = ""),
    file.path(R.home("etc"), "curl-ca-bundle.crt"),
    "/etc/ssl/certs/ca-certificates.crt"
  )
  candidates <- candidates[nzchar(candidates)]
  for (path in candidates) {
    if (file.exists(path)) {
      return(normalizePath(path, winslash = "/", mustWork = TRUE))
    }
  }
  NULL
}

#' Combined CA bundle: system roots + Russian Trusted Root CA.
#'
#' Built once per process into tempdir(). Needed for iss.moex.com, which
#' chains to Минцифры Russian Trusted Root CA (not in Mozilla / Windows trust).
fsiCaBundle <- function() {
  if (!is.null(.fsiCaBundlePath) && file.exists(.fsiCaBundlePath)) {
    return(.fsiCaBundlePath)
  }

  root_path <- russianTrustedRootCaPath()
  base_path <- baseCaBundlePath()
  out_path <- file.path(tempdir(), "fsi-ca-bundle.pem")

  root_lines <- readLines(root_path, warn = FALSE)
  if (is.null(base_path)) {
    writeLines(root_lines, out_path)
  } else {
    writeLines(c(readLines(base_path, warn = FALSE), "", root_lines), out_path)
  }

  .fsiCaBundlePath <<- normalizePath(out_path, winslash = "/", mustWork = TRUE)
  .fsiCaBundlePath
}

#' TLS config for MOEX hosts only (verification stays on).
tlsConfigFor <- function(url) {
  host <- httr::parse_url(url)$hostname %||% ""
  if (!grepl("(^|\\.)moex\\.com$", host)) {
    return(NULL)
  }
  httr::config(cainfo = fsiCaBundle())
}

.hostFromUrl <- function(url) {
  httr::parse_url(url)$hostname %||% as.character(url)[1]
}

.isTlsOrDnsError <- function(msg) {
  grepl(
    paste(
      c(
        "SSL", "TLS", "certificate", "SEC_E_UNTRUSTED_ROOT", "CERT_",
        "schannel", "Could not resolve host", "Could not resolve",
        "getaddrinfo", "Name or service not known", "nodename nor servname",
        "Temporary failure in name resolution"
      ),
      collapse = "|"
    ),
    msg,
    ignore.case = TRUE
  )
}

.recordSafeGetError <- function(host, message) {
  .safeGetState$last_errors[[host]] <- message
  invisible(NULL)
}

.clearSafeGetError <- function(host) {
  .safeGetState$last_errors[[host]] <- NULL
  invisible(NULL)
}

.markHostSkipped <- function(host, seconds = 60) {
  .safeGetState$host_skip_until[[host]] <- Sys.time() + seconds
  invisible(NULL)
}

.hostIsSkipped <- function(host) {
  until <- .safeGetState$host_skip_until[[host]]
  if (is.null(until)) {
    return(FALSE)
  }
  if (Sys.time() >= until) {
    .safeGetState$host_skip_until[[host]] <- NULL
    return(FALSE)
  }
  TRUE
}

#' Last safeGet failure message for a URL or host (or NULL).
lastSafeGetError <- function(url_or_host = NULL) {
  if (is.null(url_or_host)) {
    errs <- .safeGetState$last_errors
    if (length(errs) == 0) {
      return(NULL)
    }
    return(errs[[length(errs)]])
  }
  host <- if (grepl("://", url_or_host, fixed = TRUE)) {
    .hostFromUrl(url_or_host)
  } else {
    url_or_host
  }
  .safeGetState$last_errors[[host]]
}

#' Bytes already received, parsed from a curl timeout message. 0 if unknown.
.receivedBytes <- function(msg) {
  if (is.null(msg) || !nzchar(msg)) {
    return(0L)
  }
  hit <- regexec(
    "with ([0-9]+)(?: out of [0-9]+)? bytes received",
    msg,
    ignore.case = TRUE
  )
  parts <- regmatches(msg, hit)[[1]]
  if (length(parts) < 2) {
    return(0L)
  }
  as.integer(parts[2])
}

#' HTTP GET/POST with timeout, retries, and unified logging.
#'
#' `timeout_sec` is a ceiling, not a delay: a fast response returns immediately,
#' so the same limit works on a local link and on a slow one (Posit / VPN).
#' A transfer that already received data is not retried; it would start over.
#' A connection that received nothing is retried once. TLS / DNS failures are
#' not retried; the host is skipped for 60s.
#'
#' Returns the httr response on success, or NULL after all retries fail.
safeGet <- function(url,
                    ...,
                    method = c("GET", "POST"),
                    timeout_sec = 60L,
                    max_retries = 2L,
                    label = NULL) {
  method <- match.arg(method)
  label <- label %||% as.character(url)[1]
  host <- .hostFromUrl(url)

  if (.hostIsSkipped(host)) {
    msg <- lastSafeGetError(host) %||% "host temporarily skipped after TLS/DNS failure"
    message(sprintf("[safeGet] Skipping %s (%s): %s", label, host, msg))
    return(NULL)
  }

  tls_cfg <- tlsConfigFor(url)
  dots <- list(...)
  if (!is.null(tls_cfg)) {
    dots <- c(list(tls_cfg), dots)
  }
  # Unnamed configs only. httr drops named extras (so `timeout =` never reaches curl).
  # low_speed_* aborts a stalled socket without cutting a slow-but-moving transfer.
  curl_limits <- list(
    httr::config(
      connecttimeout = min(15L, as.integer(timeout_sec)),
      low_speed_limit = 100L,
      low_speed_time = 20L
    ),
    httr::timeout(timeout_sec)
  )

  for (attempt in seq_len(max_retries)) {
    err_msg <- NULL
    response <- tryCatch(
      {
        req <- c(list(url = url), dots, curl_limits)
        if (method == "GET") {
          do.call(GET, req)
        } else {
          do.call(POST, req)
        }
      },
      error = function(e) {
        err_msg <<- conditionMessage(e)
        message(sprintf(
          "[safeGet] %s attempt %d/%d: %s",
          label, attempt, max_retries, err_msg
        ))
        NULL
      }
    )

    if (!is.null(response) && !http_error(response)) {
      .clearSafeGetError(host)
      return(response)
    }

    if (!is.null(response)) {
      err_msg <- sprintf("HTTP %s", status_code(response))
      message(sprintf(
        "[safeGet] %s HTTP %s attempt %d/%d",
        label, status_code(response), attempt, max_retries
      ))
    }

    if (!is.null(err_msg) && .isTlsOrDnsError(err_msg)) {
      .recordSafeGetError(host, err_msg)
      .markHostSkipped(host, 60)
      message(sprintf(
        "[safeGet] Non-retriable TLS/DNS error for %s; skipping host %s for 60s",
        label, host
      ))
      return(NULL)
    }

    if (.receivedBytes(err_msg) > 0L) {
      .recordSafeGetError(host, err_msg)
      message(sprintf(
        "[safeGet] %s gave up after partial data; not restarting the transfer",
        label
      ))
      return(NULL)
    }

    if (attempt < max_retries) {
      Sys.sleep(2^(attempt - 1))
    }
  }

  fail_msg <- err_msg %||% "all retries failed"
  .recordSafeGetError(host, fail_msg)
  message(sprintf("[safeGet] All retries failed for %s", label))
  NULL
}

#' Parse and validate a date range; returns NULL on invalid input.
parseDateRange <- function(start_date = NULL,
                           end_date = Sys.Date(),
                           default_days = 14L) {
  end_date <- tryCatch(as.Date(end_date), error = function(e) NA)
  if (is.na(end_date)) {
    warning("Invalid end_date format. Use 'YYYY-MM-DD'.")
    return(NULL)
  }

  if (is.null(start_date)) {
    start_date <- end_date - default_days
  } else {
    start_date <- tryCatch(as.Date(start_date), error = function(e) NA)
  }

  if (is.na(start_date)) {
    warning("Invalid start_date format. Use 'YYYY-MM-DD'.")
    return(NULL)
  }

  if (start_date > end_date) {
    warning("start_date must be earlier than or equal to end_date.")
    return(NULL)
  }

  list(start_date = start_date, end_date = end_date)
}

#' Build a tibble from column templates; scalars are recycled to `.n` rows.
naTibble <- function(..., .n = 1L) {
  cols <- list(...)
  if (length(cols) == 0) {
    return(tibble())
  }

  out <- lapply(cols, function(x) {
    if (length(x) == 1L && .n > 1L) {
      rep(x, .n)
    } else {
      x
    }
  })

  as_tibble(out)
}

#' Format values as a TSV line, replacing NA with `#Н/Д`.
toTsv <- function(x, na_string = "#Н/Д", sep = "\t") {
  fmt <- function(v) {
    v <- as.character(v)
    v[is.na(v)] <- na_string
    v
  }

  if (is.data.frame(x) || inherits(x, "tbl_df")) {
    if (nrow(x) == 0) {
      return(character(0))
    }
    apply(x, 1, function(row) paste(fmt(row), collapse = sep))
  } else {
    paste(fmt(x), collapse = sep)
  }
}

#' Memoize a function in the session cache.
cacheForSession <- function(fn) {
  memoise(fn, cache = session_cache)
}
