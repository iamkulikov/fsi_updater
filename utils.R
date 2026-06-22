library(httr)
library(memoise)
library(tibble)

`%||%` <- function(x, y) if (is.null(x)) y else x

# In-memory cache for the current R session (network lookups, dynamic.csv, etc.)
session_cache <- cache_memory()

#' HTTP GET/POST with timeout, retries, and unified logging.
#'
#' Returns the httr response on success, or NULL after all retries fail.
safeGet <- function(url,
                    ...,
                    method = c("GET", "POST"),
                    timeout_sec = 10L,
                    max_retries = 3L,
                    label = NULL) {
  method <- match.arg(method)
  label <- label %||% as.character(url)[1]

  for (attempt in seq_len(max_retries)) {
    response <- tryCatch(
      {
        req <- list(url = url, ..., timeout = httr::timeout(timeout_sec))
        if (method == "GET") {
          do.call(GET, req)
        } else {
          do.call(POST, req)
        }
      },
      error = function(e) {
        message(sprintf(
          "[safeGet] %s attempt %d/%d: %s",
          label, attempt, max_retries, conditionMessage(e)
        ))
        NULL
      }
    )

    if (!is.null(response) && !http_error(response)) {
      return(response)
    }

    if (!is.null(response)) {
      message(sprintf(
        "[safeGet] %s HTTP %s attempt %d/%d",
        label, status_code(response), attempt, max_retries
      ))
    }

    if (attempt < max_retries) {
      Sys.sleep(2^(attempt - 1))
    }
  }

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
