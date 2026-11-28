# The Stablecoin Dollar Premium in Emerging Markets

Final research project for STAT 5200 (Applied Econometrics I), Fall 2026, University of Pennsylvania. Author: Ahan Patani.

How large and persistent is the premium residents of emerging markets pay to buy
dollars through USDT stablecoin markets, how does it respond to devaluations and
FX controls, and does it carry the same information as Bitcoin-based premia?

## Reproduce everything

```bash
# optional; needs LSEG Workspace open (Windows paths shown)
py -m venv .venv
.venv\Scripts\python -m pip install -r requirements.txt
.venv\Scripts\python R/01b_pull_refinitiv.py
```

```r
install.packages("renv")
renv::restore()          # installs the exact package versions in renv.lock
source("run_all.R")      # or, from a terminal: Rscript run_all.R
```

Then compile the report from inside `paper/` (it reads `../output/`):

```bash
cd paper
pdflatex final_report.tex && pdflatex final_report.tex   # twice for references
```

`paper/final_report.tex` takes every estimate and data statistic in its text
from the macro files `output/tables/macros_0*.tex` and `eda_macros.tex`, and
every table from `output/tables/` (Table 1 is `desc_stats_table1.tex`), all
written by the R scripts. The only numbers typed by hand are the replication
medians quoted from the replication repository, "under 0.01" in the abstract,
and the market closing-time gaps in hours. A full run of the model scripts
takes under a minute.

## Repository layout

| Path | Contents |
|---|---|
| `R/00_config.R` | Paths, sample window, country list, event dates |
| `R/01_download.R` | Downloads public raw data into `data/raw/` |
| `R/01b_pull_refinitiv.py` | Pulls licensed LSEG/Refinitiv data (RICs in `data/refinitiv_rics.csv`) |
| `R/02_clean.R` | Builds `data/processed/panel_daily.csv` |
| `R/03_descriptives.R` | Summary statistics table and premium figure |
| `R/functions.R` | Helpers shared by the model scripts: Newey-West / Driscoll-Kraay tables, Wald test, LaTeX table and macro writers |
| `R/04_persistence.R` | Model 1: mean premium (Newey-West), AR(1), half-life, ADF and KPSS tests |
| `R/05_decomposition.R` | Model 2: premium on forward-implied expected depreciation, by country and pooled (levels and first differences) |
| `R/06_events.R` | Model 3: interrupted time series around the events below, with placebo p-values |
| `R/07_predictive.R` | Model 4: future official depreciation (30 and 90 days) on the premium and the forward |
| `R/08_comparison.R` | Model 5: USDT vs IMF Bitcoin premium (monthly); cointegration and error-correction model with Argentina's CCL gap |
| `fonts/` | TeX Gyre Pagella (OTF) for the figures, with its GUST Font License |
| `replication/` | Placeholder; the replication of Graf von Luckner, Koepke and Sgherri (2024) is in https://github.com/apatani31/stat5200_replication |
| `output/` | Generated tables and figures (never edited by hand) |
| `paper/` | Final report (`final_report.tex`, `final_report.pdf`) |

## Data sources

| File | Source | Access |
|---|---|---|
| `binance_usdt_klines.csv` | Binance public bulk data, https://data.binance.vision | Scripted |
| `official_fx_yahoo.csv` | Yahoo Finance via `quantmod` (ARS=X, TRY=X, BRL=X, UAH=X) | Scripted |
| `refinitiv_fx.csv` | LSEG Workspace: spot, 1M forward/NDF, ARS parallel rate | Licensed, git-ignored, pulled by `R/01b_pull_refinitiv.py`, vintage: 2026-10-26 |
| `imf_wpcper.csv` | IMF Crypto-based Parallel Exchange Rates, https://data.imf.org/en/datasets/IMF.STA:WPCPER | Manual download (IMF copyright, git-ignored), vintage: 2026-10-26 (dataset version IMF.STA:WPCPER 6.0.0; monthly, 2019-01 to 2025-10; Turkey not covered) |

## Key variable

`usdt_premium = log(USDT price in local currency / official USD rate)`.
Weekend official rates are carried forward from the last quote.
`exp_dep_1m = log(F_1M / S)` is forward-implied expected depreciation (Refinitiv only).
`parallel_gap = log(CCL / S)` is Argentina's legal parallel-market gap; `ccl_quoted`
marks days with an actual CCL quote (Argentine trading days), used by Model 5.

## Data-quality rules

Applied in `R/02_clean.R` with settings in `R/00_config.R`; raw files are never edited.

- Refinitiv weekend rows are dropped (they are carry-overs) and all series are
  carried forward over non-trading days in the panel.
- Bad-tick filter for the Argentine 1M forward (`ARS1MNDF=` outright) and CCL
  (`ARSCONTPON=`): a value is set to NA when it deviates by more than 0.15 log
  points from its centred 11-trading-day rolling median. The window must
  exceed twice the longest bad run (`ARS1MNDF=` is stuck at 2901.69 from
  2025-10-17 to 2025-10-23). Flagged values are listed in
  `data/processed/refinitiv_outliers.csv` (8 values at the 2026-10-26 vintage).
- `exp_dep_1m` for Ukraine is set to NA from 2022-02-24 to 2023-10-02, the
  National Bank of Ukraine's fixed-peg period, when `UAH1MNDFOR=` alternates
  between two quote levels about 11% apart and is not a usable price.
- Binance USDT/ARS starts in April 2023, so Argentina's USDT premium covers
  2023-04 to 2026-09; the other three pairs cover the full sample.

## Licensed data

Refinitiv data cannot be redistributed. The repository contains the pull script
and RIC list; anyone with Workspace access regenerates the file. Without it,
`02_clean.R` falls back to Yahoo spot rates and skips the forward-based variables,
and `run_all.R` skips Models 2, 4 and 5, which need them.

## Event dates

| Country | Date | Event |
|---|---|---|
| Argentina | 2023-12-13 | Official devaluation of the peso |
| Argentina | 2025-04-14 | Easing of FX controls for individuals |
| Ukraine | 2022-07-21 | Official devaluation and reset of the fixed rate |
| Ukraine | 2023-10-03 | Move from a fixed rate to managed flexibility |

## Inference choices

Set in `R/00_config.R`. Full-sample daily regressions use Newey-West (country)
or Driscoll-Kraay (pooled, country fixed effects) standard errors with
`NW_LAG_DAILY = 30` lags, longer than the automatic rule because the premium is
near a unit root. Event windows (`ITS_WINDOW = 60` days each side) use the
automatic Newey-West bandwidth plus placebo p-values from pseudo-events every
`PLACEBO_STEP = 7` days. h-day predictive regressions use h lags.

Packages used by the models (`sandwich`, `tseries`, `ggplot2`, `data.table`,
`here`) and by the figures (`showtext`) are pinned in `renv.lock`.

## Figure style

All figures use one theme, `theme_paper()` in `R/functions.R`, with colours,
font and sizes set in `R/00_config.R`, so they match the report: TeX Gyre
Pagella text (the report's font, embedded from `fonts/` by `showtext`, so no
system font install is needed), a recessive grid and true minus signs. Each
data series keeps one colour in every figure (USDT premium blue, CCL gap
orange, IMF Bitcoin premium aqua), checked for colour-blind separation;
fitted lines and event markers are in neutral ink. Figures are saved at their printed width (5.525 in), so the
9 pt text appears at 9 pt in the report.

## Coding standards

One script per stage, numbered in run order; all paths via `here()`; no
`setwd()`; raw data never modified; settings defined once in `00_config.R`;
package versions pinned with `renv`; outputs regenerated by `run_all.R`.
