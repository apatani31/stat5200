# 00_config.R
# Project-wide settings. Every other script sources this file first,
# so paths, sample window and country list are defined in one place.

suppressPackageStartupMessages({
  library(here)        # project-relative paths, no setwd()
  library(data.table)  # fast reading and reshaping
})

set.seed(5200)

# ---- Paths ---------------------------------------------------------------
PATH_RAW       <- here("data", "raw")
PATH_PROCESSED <- here("data", "processed")
PATH_TABLES    <- here("output", "tables")
PATH_FIGURES   <- here("output", "figures")
for (p in c(PATH_RAW, PATH_PROCESSED, PATH_TABLES, PATH_FIGURES)) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

# ---- Sample --------------------------------------------------------------
SAMPLE_START <- as.Date("2021-01-01")
SAMPLE_END   <- as.Date("2026-09-30")

# Emerging-market currencies with a USDT/local-currency spot pair on Binance.
# iso3 is used to merge with the IMF crypto-premium dataset.
COUNTRIES <- data.table(
  iso3     = c("ARG",     "TUR",     "BRA",     "UKR"),
  currency = c("ARS",     "TRY",     "BRL",     "UAH"),
  binance  = c("USDTARS", "USDTTRY", "USDTBRL", "USDTUAH"),
  yahoo    = c("ARS=X",   "TRY=X",   "BRL=X",   "UAH=X")
)

# ---- Refinitiv data-quality rules (documented in README) -------------------
# Bad-tick filter: an observation is set to NA when its log deviation from
# the centred rolling median (over trading days) exceeds the threshold. The
# window must be wider than twice the longest run of bad values; ARS1MNDF=
# is stuck at an implausible level for 5 trading days in October 2025.
OUTLIER_SERIES <- data.table(iso3 = c("ARG", "ARG"),
                             series = c("fwd1m", "parallel"))
OUTLIER_WINDOW <- 11L     # trading days, centred
OUTLIER_THRESH <- 0.15    # log points

# The UAH 1M NDF is not a usable price during the National Bank of Ukraine's
# fixed peg: quotes alternate between two levels about 11% apart.
UKR_FWD_EXCLUDE <- as.Date(c("2022-02-24", "2023-10-02"))

# Window (calendar days on each side, event day excluded) for the pre/post
# means around each event in R/03_descriptives.R.
EVENT_WINDOW <- 30L

# Policy events (documented in README). type: "devaluation" = step change in
# the official rate; "controls" = change in FX-access rules or regime.
# R/03_descriptives.R uses the Argentine rows; R/06_events.R uses all rows.
EVENTS <- data.table(
  iso3  = c("ARG", "ARG", "UKR", "UKR"),
  date  = as.Date(c("2023-12-13", "2025-04-14", "2022-07-21", "2023-10-03")),
  type  = c("devaluation", "controls", "devaluation", "controls"),
  label = c("Official devaluation", "Easing of FX controls for individuals",
            "Official devaluation (peg reset)",
            "Move to managed flexibility")
)

# ---- Model settings (R/04 to R/08) ---------------------------------------
# Newey-West / Driscoll-Kraay bandwidth (days) for full-sample daily
# regressions. The premium is so persistent (AR(1) up to 0.99) that the
# automatic Newey-West (1994) rule (about 8 lags here) is too short, so one
# month is used. Short event windows use the automatic rule (nw_lag() in
# functions.R); h-day predictive regressions use h lags.
NW_LAG_DAILY  <- 30L
ITS_WINDOW    <- 60L        # calendar days on each side of an event
PLACEBO_STEP  <- 7L         # spacing (days) between placebo event dates
PLACEBO_GAP   <- 2L * ITS_WINDOW  # placebo windows never overlap an event window
PRED_HORIZONS <- c(30L, 90L)  # calendar-day horizons for predictive models
MIN_DAYS_MONTH <- 15L      # min. daily obs. for a monthly mean in Model 5(a)
ECM_LAGS      <- 1L         # lagged differences in the error-correction model

# ---- Figure style (theme_paper() in R/functions.R) ------------------------
# Matches paper/final_report.tex: TeX Gyre Pagella text (fonts/, GUST Font
# License), black ink, and figures saved at the width they are printed
# (0.85 x the 6.5in text width), so FIG_BASE_SIZE is the true point size.
FIG_FONT      <- "Pagella"
FIG_WIDTH     <- 5.525      # inches
FIG_BASE_SIZE <- 9          # points (the paper's \footnotesize)
# Greyscale only: series are told apart by line type as well as shade, so
# the figures print identically in black and white.
FIG_INK       <- "#000000"  # USDT premium, fitted event-study lines, axes
FIG_TEXT      <- "#333333"  # axis tick labels
FIG_GRID      <- "#E6E6E6"  # recessive major grid
FIG_REF       <- "#8C8C8C"  # zero line and policy-event markers
FIG_POINT     <- "#8C8C8C"  # daily observations in the event figure
FIG_CCL       <- "#6E6E6E"  # Argentina's CCL gap (dotted)
FIG_BTC       <- "#4D4D4D"  # IMF Bitcoin premium (dashed)
