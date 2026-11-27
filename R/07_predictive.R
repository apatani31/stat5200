# 07_predictive.R
# Model 4: does the premium predict future official depreciation, beyond
# what the forward market already prices?
#   s_{i,t+h} - s_{it} = a_i + b p_it + c e_it + u_{i,t+h},  h in PRED_HORIZONS
# s = log official rate, p = USDT premium, e = log(F_1M / S).
# b = 1 would mean the official rate closes the whole gap within h days.
# Overlapping h-day changes: Newey-West (country) or Driscoll-Kraay (pooled)
# with h lags. Specifications: p only (keeps Ukraine's peg period and its July
# 2022 devaluation, when the forward is unusable), p + e, and p + e
# excluding observations whose horizon spans a devaluation in EVENTS.
# Output: output/tables/model4_predictive.{csv,tex}, macros_07.tex

source(here::here("R", "00_config.R"))
source(here::here("R", "functions.R"))

panel <- fread(file.path(PATH_PROCESSED, "panel_daily.csv"))
panel[, date := as.Date(date)]
setorder(panel, iso3, date)
# The panel has every calendar day (weekends carried forward); check so a
# shift of h rows is exactly h days ahead.
stopifnot(panel[, all(diff(date) == 1), by = iso3]$V1)

devals <- EVENTS[type == "devaluation"]
spans_deval <- function(cc, date, h) {
  ev <- devals[iso3 == cc, date]
  if (length(ev) == 0) return(rep(FALSE, length(date)))
  Reduce(`|`, lapply(ev, function(z) date < z & date + h >= z))
}

fit_spec <- function(d, h, with_e, pooled) {
  f <- if (with_e) fdep ~ usdt_premium + exp_dep_1m else fdep ~ usdt_premium
  if (pooled) f <- update(f, . ~ . + factor(iso3))
  d <- d[is.finite(fdep) & (!with_e | is.finite(exp_dep_1m))]
  setorder(d, iso3, date)
  m <- lm(f, data = d)
  ct <- if (pooled) dk_table(m, d, h) else nw_table(m, h)
  e <- ct[term == "exp_dep_1m"]
  data.table(b = ct[term == "usdt_premium", est],
             b_se = ct[term == "usdt_premium", se],
             b_p = ct[term == "usdt_premium", p],
             c = if (nrow(e)) e$est else NA_real_,
             c_se = if (nrow(e)) e$se else NA_real_,
             c_p = if (nrow(e)) e$p else NA_real_,
             r2 = summary(m)$r.squared, n = nobs(m))
}

specs <- CJ(unit = c(COUNTRIES$iso3, "POOL"), with_e = c(FALSE, TRUE),
            excl = c(FALSE, TRUE), h = PRED_HORIZONS, sorted = FALSE)
# Exclusion only applies to countries with a devaluation (and the pool).
specs <- specs[!excl | unit %in% c(devals$iso3, "POOL")]

res <- rbindlist(lapply(seq_len(nrow(specs)), function(i) {
  s <- specs[i]
  d <- copy(panel)
  d[, fdep := shift(log(official_rate), -s$h) - log(official_rate), by = iso3]
  if (s$unit != "POOL") d <- d[iso3 == s$unit]
  if (s$excl) {
    d[, drop := spans_deval(.BY$iso3, date, s$h), by = iso3]
    d <- d[drop == FALSE]
  }
  cbind(s, fit_spec(d, s$h, s$with_e, s$unit == "POOL"))
}))
# Ukraine's devaluation falls in the peg period, where e is missing, so its
# "p and e, excl." rows repeat the "p and e" rows; drop such duplicates.
res <- res[!(excl & duplicated(res[, .(unit, with_e, h, n, round(b, 10))]))]
fwrite(res, file.path(PATH_TABLES, "model4_predictive.csv"))

# ---- LaTeX table: rows = specification, columns = horizons ----------------
res[, spec := paste0(ifelse(unit == "POOL", "Pooled FE", COUNTRY_NAMES[unit]),
                     ifelse(with_e, ", $p$ and $e$", ", $p$ only"),
                     ifelse(excl, ", excl.\\ devaluation", ""))]
order_units <- c(COUNTRIES$iso3, "POOL")
rows <- unique(res[order(match(unit, order_units), with_e, excl), spec])
h1 <- PRED_HORIZONS[1]; h2 <- PRED_HORIZONS[2]
body <- unlist(lapply(rows, function(r) {
  a <- res[spec == r & h == h1]; b <- res[spec == r & h == h2]
  c(sprintf("%s & %s & %s & %s & %s & %s & %s", r,
            fmt_est(a$b, a$b_p), fmt_est(a$c, a$c_p), fmt_int(a$n),
            fmt_est(b$b, b$b_p), fmt_est(b$c, b$c_p), fmt_int(b$n)),
    sprintf(" & %s & %s & & %s & %s &", fmt_se(a$b_se), fmt_se(a$c_se),
            fmt_se(b$b_se), fmt_se(b$c_se)))
}))
# A rule after each country's block.
blocks <- cumsum(vapply(order_units, function(u)
  2L * length(unique(res[unit == u, spec])), integer(1)))
write_tabular(file.path(PATH_TABLES, "model4_predictive.tex"), "lcccccc",
              sprintf(paste("& \\multicolumn{3}{c}{$h=%d$ days} &",
                            "\\multicolumn{3}{c}{$h=%d$ days} \\\\",
                            "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
                            "& $p_{it}$ & $e_{it}$ & $N$ & $p_{it}$ & $e_{it}$ & $N$"),
                      h1, h2),
              body, midrules = head(blocks, -1))

mac <- macro_store()
for (i in seq_len(nrow(res))) {
  r <- res[i]
  tag <- paste0(r$unit, ifelse(r$with_e, "pe", "p"), ifelse(r$excl, "x", ""),
                ifelse(r$h == h1, "short", "long"))
  mac$add(paste0(tag, "b"), fmt(r$b, 2))
  mac$add(paste0(tag, "bse"), fmt(r$b_se, 2))
  mac$add(paste0(tag, "c"), fmt(r$c, 2))
}
mac$add("Hshort", fmt_int(h1)); mac$add("Hlong", fmt_int(h2))
mac$write(file.path(PATH_TABLES, "macros_07.tex"), "R/07_predictive.R")
print(res[, .(spec, h, b, b_se, b_p, c, c_se, n)])
