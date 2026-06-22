source("utils.R")

library(xml2)
library(dplyr)
library(lubridate)
library(tibble)
library(purrr)
library(tidyr)

.cbrSoapRequest <- function(soap_body, soap_action, label) {
  safeGet(
    url = "https://www.cbr.ru/DailyInfoWebServ/DailyInfo.asmx",
    body = soap_body,
    content_type("text/xml; charset=utf-8"),
    add_headers(SOAPAction = soap_action),
    method = "POST",
    label = label
  )
}

getRuonia <- function(start_date = NULL, end_date = Sys.Date()) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(date = as.Date(NA), value = NA_real_))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  all_dates <- tibble(date = seq(start_date, end_date, by = "days"))
  start_str <- format(start_date, "%Y-%m-%d")
  end_str <- format(end_date, "%Y-%m-%d")

  soap_body <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"',
    ' xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
    ' xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body>",
    '<Ruonia xmlns="http://web.cbr.ru/">',
    "<fromDate>", start_str, "</fromDate>",
    "<ToDate>", end_str, "</ToDate>",
    "</Ruonia>",
    "</soap:Body>",
    "</soap:Envelope>"
  )

  response <- .cbrSoapRequest(soap_body, "http://web.cbr.ru/Ruonia", "CBR RUONIA")
  if (is.null(response)) {
    return(all_dates |> mutate(value = NA_real_))
  }

  xml_content <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(xml_content)) {
    return(all_dates |> mutate(value = NA_real_))
  }

  xml_parsed <- tryCatch(read_xml(xml_content), error = function(e) NULL)
  if (is.null(xml_parsed)) {
    return(all_dates |> mutate(value = NA_real_))
  }

  ruonia_nodes <- xml_find_all(xml_parsed, ".//diffgr:diffgram/Ruonia/ro")
  if (length(ruonia_nodes) == 0) {
    return(all_dates |> mutate(value = NA_real_))
  }

  ruonia_df <- tibble(
    date = map_chr(ruonia_nodes, ~ xml_text(xml_find_first(.x, "D0"))),
    value = map_dbl(ruonia_nodes, ~ as.numeric(xml_text(xml_find_first(.x, "ruo"))))
  ) |>
    mutate(date = as.Date(date))

  all_dates |> left_join(ruonia_df, by = "date")
}

getKeyRate <- function(start_date = NULL, end_date = Sys.Date()) {
  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(date = as.Date(NA), value = NA_real_))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  all_dates <- tibble(date = seq(start_date, end_date, by = "days"))
  start_str <- format(start_date, "%Y-%m-%d")
  end_str <- format(end_date, "%Y-%m-%d")

  soap_body <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"',
    ' xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
    ' xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body>",
    '<KeyRateXML xmlns="http://web.cbr.ru/">',
    "<fromDate>", start_str, "</fromDate>",
    "<ToDate>", end_str, "</ToDate>",
    "</KeyRateXML>",
    "</soap:Body>",
    "</soap:Envelope>"
  )

  response <- .cbrSoapRequest(soap_body, "http://web.cbr.ru/KeyRateXML", "CBR key rate")
  if (is.null(response)) {
    return(all_dates |> mutate(value = NA_real_))
  }

  xml_content <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(xml_content)) {
    return(all_dates |> mutate(value = NA_real_))
  }

  xml_parsed <- tryCatch(read_xml(xml_content), error = function(e) NULL)
  if (is.null(xml_parsed)) {
    return(all_dates |> mutate(value = NA_real_))
  }

  keyrate_nodes <- xml_find_all(xml_parsed, ".//KeyRate/KR")
  if (length(keyrate_nodes) == 0) {
    return(all_dates |> mutate(value = NA_real_))
  }

  keyrate_df <- tibble(
    date = map_chr(keyrate_nodes, ~ xml_text(xml_find_first(.x, "DT"))),
    value = map_dbl(keyrate_nodes, ~ as.numeric(xml_text(xml_find_first(.x, "Rate"))))
  ) |>
    mutate(date = as.Date(date))

  all_dates |> left_join(keyrate_df, by = "date")
}

getMiacr <- function(start_date = NULL, end_date = Sys.Date(), duration = c(1, 7)) {
  if (!is.vector(duration)) {
    duration <- c(duration)
  }

  valid_durations <- c(1, 7, 30, 90, 180, 360)
  if (!all(duration %in% valid_durations)) {
    warning("Invalid duration. Choose from 1, 7, 30, 90, 180, or 360.")
    return(naTibble(
      date = as.Date(NA),
      duration = duration,
      value = NA_real_
    ))
  }

  dates <- parseDateRange(start_date, end_date)
  if (is.null(dates)) {
    return(naTibble(
      date = as.Date(NA),
      duration = duration,
      value = NA_real_
    ))
  }
  start_date <- dates$start_date
  end_date <- dates$end_date

  all_dates <- tibble(date = seq(start_date, end_date, by = "days"))
  grid <- all_dates |> expand_grid(duration = duration)
  empty <- grid |> mutate(value = NA_real_)

  start_str <- format(start_date, "%Y-%m-%d")
  end_str <- format(end_date, "%Y-%m-%d")
  duration_map <- c(
    "1" = "d1", "7" = "d7", "30" = "d30",
    "90" = "d90", "180" = "d180", "360" = "d360"
  )

  soap_body <- paste0(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<soap:Envelope xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"',
    ' xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
    ' xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body>",
    '<MKR xmlns="http://web.cbr.ru/">',
    "<fromDate>", start_str, "</fromDate>",
    "<ToDate>", end_str, "</ToDate>",
    "</MKR>",
    "</soap:Body>",
    "</soap:Envelope>"
  )

  response <- .cbrSoapRequest(soap_body, "http://web.cbr.ru/MKR", "CBR MIACR")
  if (is.null(response)) {
    return(empty)
  }

  xml_content <- tryCatch(
    content(response, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(xml_content)) {
    return(empty)
  }

  xml_parsed <- tryCatch(read_xml(xml_content), error = function(e) NULL)
  if (is.null(xml_parsed)) {
    return(empty)
  }

  miacr_nodes <- xml_find_all(xml_parsed, ".//MKR")
  if (length(miacr_nodes) == 0) {
    return(empty)
  }

  miacr_filtered_nodes <- miacr_nodes[
    map_chr(miacr_nodes, ~ xml_text(xml_find_first(.x, "p1"))) == "3"
  ]
  if (length(miacr_filtered_nodes) == 0) {
    return(empty)
  }

  miacr_df <- tibble(
    date = map_chr(miacr_filtered_nodes, ~ xml_text(xml_find_first(.x, "CDate")))
  ) |>
    mutate(date = as.Date(date))

  for (dur in duration) {
    col_name <- duration_map[as.character(dur)]
    extracted_values <- map_chr(
      miacr_filtered_nodes,
      ~ xml_text(xml_find_first(.x, col_name))
    )
    miacr_df[[paste0("miacr_", dur)]] <- as.numeric(extracted_values)
  }

  long_miacr_df <- miacr_df |>
    pivot_longer(
      cols = starts_with("miacr_"),
      names_to = "duration",
      names_prefix = "miacr_",
      values_to = "value"
    ) |>
    mutate(duration = as.numeric(duration))

  grid |> left_join(long_miacr_df, by = c("date", "duration"))
}
