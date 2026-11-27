# FSI updater — R package dependencies
# Run once after cloning: source("dependencies.R")

fsi_packages <- c(
  # Shiny app
  "shiny",
  "bslib",
  "DT",
  "plotly",
  "promises",
  "future",
  # Data manipulation & I/O
  "dplyr",
  "tidyr",
  "tibble",
  "purrr",
  "readr",
  "readxl",
  "lubridate",
  "hms",
  "here",
  # HTTP & parsing
  "httr",
  "jsonlite",
  "xml2",
  # Profinance oil WebSocket (oil_dynamic.R)
  "websocket",
  "later",
  "openssl",
  # Caching & FRED historical oil
  "memoise",
  "fredr"
)

missing <- fsi_packages[
  !vapply(fsi_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing) == 0) {
  message("All FSI updater packages are already installed.")
} else {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing)
}
