library(curl)
library(rvest)
library(stringr)
library(httr)
library(dplyr)
library(purrr)
library(lubridate)

# ── insecure curl handle for Rosstat only ──────────────────────────────────────
rosstat_handle <- new_handle(
  ssl_verifypeer = FALSE,
  ssl_verifyhost = FALSE,
  timeout       = 60,   # total timeout in seconds
  connecttimeout= 10    # time to connect
)

# ── probe existence by fetching just the first bytes ──────────────────────────
page_exists <- function(url) {
  resp <- HEAD(
    url,
    config(ssl_verifypeer = FALSE, ssl_verifyhost = FALSE),
    timeout(3)
  )
  status <- status_code(resp)
  message("    HEAD → HTTP ", status)
  status %in% c(200, 301, 302)
}

# url <- "https://rosstat.gov.ru/storage/mediabank/01_01-01-2025.html"
# page_exists(url)

# ── download & parse full HTML ─────────────────────────────────────────────────
get_page <- function(url) {
  raw <- curl::curl_fetch_memory(url, handle = rosstat_handle)
  read_html(raw$content)
}

# ── extract X, Y, Z from one CPI‑estimate page ─────────────────────────────────
parse_cpi_note <- function(html) {
  txt <- html_text2(html)
  
  # month lookup
  month_map <- c(
    "января"   = 1,  "февраля"  = 2,  "марта"    = 3,
    "апреля"   = 4,  "мая"      = 5,  "июня"     = 6,
    "июля"     = 7,  "августа"  = 8,  "сентября" = 9,
    "октября"  = 10, "ноября"   = 11, "декабря"  = 12
  )
  
  # 1) try the two‑month pattern: "с <D1> <M1> по <D2> <M2> <YYYY>"
  pat2 <- str_match(
    txt,
    "За\\s+период\\s+с\\s*(\\d{1,2})\\s+([а-яё]+)\\s+по\\s*(\\d{1,2})\\s+([а-яё]+)\\s+(\\d{4})"
  )
  
  if (!is.na(pat2[1,1])) {
    day1     <- as.integer(pat2[1,2])
    mon1     <- month_map[ pat2[1,3] ]
    day2     <- as.integer(pat2[1,4])
    mon2     <- month_map[ pat2[1,5] ]
    year     <- as.integer(pat2[1,6])
    
  } else {
    # 2) fallback to single-month: "с <D1> по <D2> <M> <YYYY>"
    pat1 <- str_match(
      txt,
      "За\\s+период\\s+с\\s*(\\d{1,2})\\s+по\\s*(\\d{1,2})\\s+([а-яё]+)\\s+(\\d{4})"
    )
    day1     <- as.integer(pat1[1,2])
    day2     <- as.integer(pat1[1,3])
    mon1     <- month_map[ pat1[1,4] ]
    mon2     <- mon1
    year     <- as.integer(pat1[1,5])
  }
  
  start_date <- as.Date(sprintf("%04d-%02d-%02d", year, mon1, day1))
  end_date   <- as.Date(sprintf("%04d-%02d-%02d", year, mon2, day2))
  
  # extract the CPI value
  val_txt <- str_match(txt, "составил\\s*([0-9]+[\\.,][0-9]+)")[,2]
  value   <- as.numeric(str_replace(val_txt, ",", "."))-100
  
  tibble(start = start_date, end = end_date, value = value)
}

# ── brute‑force by num → date scan, with debug messages & broadened regex ─────
bruteforce_cpi <- function(year = year(Sys.Date()),
                           start_date = NULL,
                           stop_date = Sys.Date(),
                           first_num = NULL,
                           max_gap   = 15,
                           sleep = 0.1) {
  
  date_cursor <- as.Date(ifelse(is.null(start_date), sprintf("%04d-01-01", year), start_date))
  print(date_cursor)
  stop_date   <- as.Date(stop_date)
  out <- list()
  num <- ifelse(is.null(first_num), 1L, first_num)
  
  message("Starting brute force for year ", year)
  while (TRUE) {
    message(sprintf("→ Looking for note #%d beginning %s", num, date_cursor))
    found <- FALSE
    
    # limit scan to max_gap days ahead (or stop_date, whichever is earlier)
        window_end <- min(stop_date, date_cursor + days(max_gap))
        message(sprintf("   scanning through %s … %s", date_cursor, window_end))
    
    # try dates from the current cursor up to stop_date
    for (day in seq.Date(date_cursor, window_end, by = "day")) {
      date_str <- format(as.Date(day, origin="1970-01-01"), format = "%d-%m-%Y")
      url <- paste0(
        "https://rosstat.gov.ru/storage/mediabank/",
        num, "_", date_str, ".html"
      )
      message("    trying ", url)
      
      if (page_exists(url)) {
        message("      ✔ found for note #", num, " on ", date_str)
        found     <- TRUE
        date_cursor <- as.Date(day, origin="1970-01-01")   # next num will start here
        
        # download & parse
        pg    <- get_page(url)
        title <- pg %>% html_element("title") %>% html_text2()
        message("      title: ", str_trunc(title, 60))
        
        if (str_detect(title,
                       regex("^Об\\s+(?:оценке\\s+индекса|индексе)\\s+потребительских\\s+цен\\s+с",
                             ignore_case = TRUE))) {
          out[[length(out) + 1]] <- parse_cpi_note(pg)
        } else {
          message("      ⚠ title did not match CPI pattern, skipping")
        }
        
        break  # stop date–loop, advance to next num
      }
      
      Sys.sleep(sleep)
    }
    
    if (!found) {
      if (window_end < stop_date) {
        message("No page in 15‑day window; skipping note #", num)
        num <- num + 1L
      next
      } else {
        message("Reached stop_date without finding note #", num, " — terminating.")
      break
            }
        }
    
    num <- num + 1L
  }
  
  result <- bind_rows(out)
  message("Done: collected ", nrow(result), " CPI notes.")
  result
}

# ── example invocation ─────────────────────────────────────────────────────────
# cpi_tbl <- bruteforce_cpi(year = 2025, stop_date = "2025-01-18")
# cpi_tbl <- bruteforce_cpi(year = 2025)
# cpi_tbl <- bruteforce_cpi(start_date = "2025-04-11", first_num = 53, year = 2025)
# print(cpi_tbl)
