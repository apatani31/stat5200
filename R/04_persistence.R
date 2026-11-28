# 04_persistence.R
# Model 1: size and persistence of the daily USDT premium, country by country.
#   p_t = mu + u_t,  u_t autocorrelated    -> mean with Newey-West SE
#   p_t = c + rho p_{t-1} + e_t            -> AR(1), half-life log(0.5)/log(rho)
#   ADF (H0: unit root) and KPSS (H0: level-stationary) tests
# Output: output/tables/model1_persistence.{csv,tex}, macros_04.tex
# Macro names avoid those in eda_macros.tex (R/03), e.g. \\ARGhl not \\ARGhalflife.

source(here::here("R", "00_config.R"))
source(here::here("R", "functions.R"))
suppressPackageStartupMessages(library(tseries))

panel <- fread(file.path(PATH_PROCESSED, "panel_daily.csv"))
panel[, date := as.Date(date)]
setorder(panel, iso3, date)

mac <- macro_store()
res <- rbindlist(lapply(COUNTRIES$iso3, function(cc) {
  d <- panel[iso3 == cc]
  m <- lm(usdt_premium ~ 1, data = d)
  ct <- nw_table(m, NW_LAG_DAILY)
  rho <- ar1_coef(d$date, d$usdt_premium)
  # tseries truncates interpolated p-values to [0.01, 0.10] (KPSS) and
  # [0.01, 0.99] (ADF) and warns when it does; the warnings are expected.
  adf_p  <- suppressWarnings(adf.test(d$usdt_premium)$p.value)
  kpss_p <- suppressWarnings(kpss.test(d$usdt_premium, null = "Level")$p.value)
  adf_dp <- suppressWarnings(adf.test(diff(d$usdt_premium))$p.value)
  data.table(iso3 = cc, n = nrow(d), start = min(d$date), mean = ct$est,
             se = ct$se, p = ct$p, share_pos = mean(d$usdt_premium > 0),
             rho = rho, halflife = log(0.5) / log(rho),
             adf_p = adf_p, kpss_p = kpss_p, adf_diff_p = adf_dp)
}))
fwrite(res, file.path(PATH_TABLES, "model1_persistence.csv"))

# p-values at the edge of tseries' tables are shown as bounds.
fmt_p <- function(p, lo = 0.01, hi = 0.99) {
  ifelse(p <= lo, sprintf("$\\leq$%.2f", lo),
         ifelse(p >= hi, sprintf("$\\geq$%.2f", hi), fmt(p, 2)))
}
body <- res[, sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s",
                      COUNTRY_NAMES[iso3], fmt_int(n), format(start, "%b %Y"),
                      fmt_est(mean, p, 4), fmt(share_pos, 2), fmt(rho),
                      fmt(halflife, 1), fmt_p(adf_p), fmt_p(kpss_p, hi = 0.10),
                      fmt_p(adf_diff_p))]
body_se <- res[, sprintf(" & & & %s & & & & & &", fmt_se(se, 4))]
write_tabular(file.path(PATH_TABLES, "model1_persistence.tex"),
              "lrlccccccc",
              # \hd{}{} (two-line header cell) is defined in the paper.
              paste("Country & $N$ & Start & \\hd{Mean}{premium} &",
                    "\\hd{Share}{$>0$} & \\hd{AR(1)}{$\\hat\\rho$} &",
                    "\\hd{Half-life}{(days)} & \\hd{ADF}{$p$} &",
                    "\\hd{KPSS}{$p$} & \\hd{ADF $p$,}{$\\Delta p$}"),
              as.vector(rbind(body, body_se)))

for (i in seq_len(nrow(res))) {
  cc <- res$iso3[i]
  mac$add(paste0(cc, "mean"), fmt(res$mean[i]))
  mac$add(paste0(cc, "meanpct"), fmt(100 * res$mean[i], 1))
  mac$add(paste0(cc, "meanse"), fmt(res$se[i], 4))
  mac$add(paste0(cc, "rho"), fmt(res$rho[i]))
  mac$add(paste0(cc, "hl"), fmt_int(res$halflife[i]))
  mac$add(paste0(cc, "adf"), fmt(res$adf_p[i], 2))
}
# Data-cleaning settings and counts quoted in the data section.
outl <- fread(file.path(PATH_PROCESSED, "refinitiv_outliers.csv"))
mac$add("Outlierthresh", fmt(OUTLIER_THRESH, 2))
mac$add("Outlierwindow", fmt_int(OUTLIER_WINDOW))
mac$add("Noutliers", fmt_int(nrow(outl)))
mac$add("Nwlag", fmt_int(NW_LAG_DAILY))
mac$add("Mindaysmonth", fmt_int(MIN_DAYS_MONTH))
sd_e <- panel[iso3 == "UKR", sd(exp_dep_1m, na.rm = TRUE)]
mac$add("UKRsde", fmt(sd_e))
mac$write(file.path(PATH_TABLES, "macros_04.tex"), "R/04_persistence.R")
print(res)
