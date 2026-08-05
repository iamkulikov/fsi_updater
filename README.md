# FSI Updater

Shiny application and R scripts for collecting financial indicators used in the ACRA FSI workflow: oil prices, MOEX indices and FX, CBR money-market rates, Cbonds indices, and the OFZ zero-coupon yield curve. Results are formatted as tab-separated values for copy-paste into Excel.

## Quick start

1.  Clone the repository and set the working directory to the project root.
2.  Install dependencies:

``` r
source("dependencies.R")
```

3.  (Optional) Add a [FRED API key](#api-keys) if you use historical oil from `archive/oil.R` outside the app.
4.  Launch the app:

``` r
shiny::runApp(launch.browser = TRUE)
```

Or from the shell:

``` sh
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

The app opens in your default browser. Use **Get prices** / **Get data** / **Refresh** on each tab to fetch fresh values.

## Application tabs

| Tab | Purpose |
|----|----|
| **MOEX Stock Prices** | Latest quotes for a fixed ticker list; TSV field + sortable table |
| **FSI Components** | All FSI indicators for the last few days; TSV fields for Excel |
| **Yield Curve Monitor** | Interactive OFZ zero-coupon curve (plotly) with historical overlays; responsive layout |
| **FX Analysis** | Placeholder for future FX analytics |

## Project structure

```         
.
├── app.R               # Main Shiny app (entry point; required name for Posit Connect)
├── dependencies.R      # Install all required CRAN packages (local only)
├── utils.R             # Shared helpers (safeGet, caching, TSV formatting)
├── oil_dynamic.R       # Urals/Brent spot via Profinance WebSocket
├── fx.R                # MOEX and CBR exchange rates
├── zcyc.R              # MOEX zero-coupon yield curve (Nelson–Siegel)
├── moex_indices.R      # MOEX stock/bond indices
├── moex_share_prices.R # MOEX equity prices
├── cbonds_indices.R    # Cbonds commodity and bond indices
├── cbr_mmarket.R       # RUONIA, key rate, MIACR, MOSPRIME
├── .rscignore          # Files excluded from rsconnect / Connect bundles
├── archive/            # Legacy scripts (old Profinance SSE oil.R, debugger apps, …)
├── docs/
│   └── R_style_guide.md  # Coding conventions for this repo
└── README.md
```

Legacy standalone apps (`fin_data_app.R`, `share_price_app.R`, etc.) were merged into `app.R` or moved under `archive/`.

## Dependencies

All packages are listed in `dependencies.R`. Summary:

| Package | Used for |
|----|----|
| `shiny`, `bslib`, `DT`, `plotly` | UI, tables, yield-curve chart |
| `promises`, `future` | Parallel async data fetching |
| `dplyr`, `tidyr`, `tibble`, `purrr`, `readr`, `lubridate`, `hms`, `here` | Data wrangling |
| `httr`, `jsonlite`, `xml2` | HTTP requests and parsing |
| `websocket`, `later`, `openssl` | Profinance oil WebSocket (`oil_dynamic.R`) |
| `memoise` | Session cache for repeated network calls |
| `fredr` | Historical Brent/Urals/WTI from FRED (`archive/oil.R` only) |

Install manually if preferred:

``` r
install.packages(c(
  "shiny", "bslib", "DT", "plotly", "promises", "future",
  "dplyr", "tidyr", "tibble", "purrr", "readr", "lubridate", "hms", "here",
  "httr", "jsonlite", "xml2", "websocket", "later", "openssl",
  "memoise", "fredr"
))
```

## API keys {#api-keys}

### `fred_key.txt` (optional)

Used by `getHistOilPrices()` in `archive/oil.R` to download historical Brent, Urals, and WTI series from [FRED](https://fred.stlouisfed.org/docs/api/api_key.html). The Shiny app does **not** use FRED for oil: current Urals/Brent spot comes from Profinance (`oil_dynamic.R`), and past days on the FSI tab come from Cbonds.

Create a one-line text file in the project root:

```         
your_fred_api_key_here
```

If the file is missing, `getHistOilPrices()` in `archive/oil.R` returns `NA`; the Shiny app is unaffected.

> **Do not commit API keys.** `fred_key.txt` and `eia_key.txt` are listed in `.gitignore`.

### Cbonds API key (optional)

Cbonds endpoints in `cbonds_indices.R` work without a key for most indices; pass `api_key` to `getCbondsIndex()` if you have bearer access and hit rate limits.

## Using scripts without the app

Each source file can be used independently:

``` r
source("utils.R")
source("moex_share_prices.R")
stocks <- getRecentStockPrices(c("SBER", "GAZP"))
print(stocks)

source("oil_dynamic.R")
print(getCurrentOilPricesDynamic())
```

Function names follow `camelCase` (see `docs/R_style_guide.md`).

## Data sources

| Module | Source |
|----|----|
| `oil_dynamic.R` | Profinance WebSocket (Urals/Brent spot) |
| `archive/oil.R` | Profinance SSE (legacy, broken); FRED (history) |
| `fx.R` | MOEX ISS, CBR |
| `moex_indices.R`, `moex_share_prices.R` | MOEX ISS API |
| `zcyc.R` | MOEX ZCYC API, `dynamic.csv` archive |
| `cbonds_indices.R` | Cbonds public API |
| `cbr_mmarket.R` | CBR SOAP / web services |

## Deploy to Posit Connect Cloud (from RStudio)

### Why the previous publish failed

Posit Connect Cloud for **Shiny for R** expects the primary file to be named **`app.R`**. Publishing `fsi_updater_app.R` uploads the file, but the server still looks for a Connect-style entry point and fails with:

`Unable to locate fsi_updater_app.R` / `The primary file was not found in the source repository`

The line `RETICULATE_PYTHON_FALLBACK unset` is harmless here — this app is R-only and does not need Python.

RStudio also stored the failed publish under `rsconnect/documents/…`, which means it treated the script as a **document**, not a Shiny app. After renaming to `app.R`, publish again as a Shiny application (preferably a **new** content item).

### What to include in the bundle

| Include | Role |
|--------|------|
| `app.R` | Entry point (`shinyApp(...)`) |
| `utils.R`, `moex_share_prices.R`, `oil_dynamic.R`, `zcyc.R`, `moex_indices.R`, `fx.R`, `cbonds_indices.R`, `cbr_mmarket.R` | Sourced by the app |

Do **not** ship secrets (`fred_key.txt`, `eia_key.txt`), `archive/`, `api_docs/`, `docs/`, large caches (`dynamic.csv*`), or `dependencies.R` (it calls `install.packages()`, which Connect Cloud rejects). `.rscignore` already excludes these.

Optional: include `dynamic.csv` / `dynamic.csv.zip` only if you need offline ZCYC history without downloading from MOEX on the server.

### Steps in RStudio

1. Open the project (`fsi_updater.Rproj`) and confirm the entry file is `app.R`.
2. Run the app locally once: click **Run App** on `app.R` (or `shiny::runApp()`).
3. (Recommended once) generate a manifest so you can inspect packages/files:

   ``` r
   rsconnect::writeManifest()
   ```

   Check that `manifest.json` has `"appmode": "shiny"` and lists `app.R` (not the old name). Commit `manifest.json` if you also use Git-backed publish on Connect Cloud.
4. Publish:
   - Open **`app.R`** (not another script).
   - **File → Publish…** / purple publish button.
   - Choose **Posit Connect Cloud** (`connect.posit.cloud`) and account `iamkulikov`.
   - Publish as a **new** Shiny app (do not reuse the broken `fsi_updater2` document deployment).
   - In the file picker, keep the R modules listed above; leave ignored items unchecked (or rely on `.rscignore`).
5. After a successful deploy, open the Connect URL and exercise each tab (MOEX prices, FSI components, yield curve). Network calls to MOEX/CBR/Cbonds/Profinance must be allowed from Connect’s outbound network.

### Programmatic alternative

``` r
rsconnect::deployApp(
  appDir = ".",
  appPrimaryDoc = "app.R",
  appName = "fsi_updater",
  account = "iamkulikov",
  server = "connect.posit.cloud",
  forceUpdate = TRUE
)
```

`appFiles` is optional: with `.rscignore` present, `deployApp()` / the IDE publish dialog will skip the ignored paths.

### shinyapps.io

The same `app.R` layout works for shinyapps.io. Republish from `app.R` so the deployment record moves under a Shiny app path instead of `rsconnect/documents/`.

## License

This project is open-source and provided under the MIT License.
