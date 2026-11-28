# 05_decomposition.R
# Model 2: how much of the USDT premium is expected depreciation of the
# official rate, and how much is a pure access premium?
#   p_it = a_i + b e_it + u_it,   e_it = log(F_1M / S), forward-implied
# If dollars bought on the stablecoin market were only "early" dollars, the
# premium would equal expected depreciation over the access delay (a_i = 0,
# b near 1). a_i > 0 is a premium for access itself.
# Estimated country by country (Newey-West) and pooled with country fixed
# effects (Driscoll-Kraay), in levels and in first differences.
# Output: output/tables/model2_decomposition.{csv,tex}, macros_05.tex

source(here::here("R", "00_config.R"))
source(here::here("R", "functions.R"))

panel <- fread(file.path(PATH_PROCESSED, "panel_daily.csv"))
panel[, date := as.Date(date)]
setorder(panel, iso3, date)
if (!"exp_dep_1m" %in% names(panel))
  stop("exp_dep_1m missing: Model 2 needs the Refinitiv forwards")

# First differences over consecutive calendar days only.
panel[, `:=`(d_p = usdt_premium - shift(usdt_premium),
             d_e = exp_dep_1m - shift(exp_dep_1m),
             gap = as.integer(date - shift(date))), by = iso3]
lev <- panel[is.finite(exp_dep_1m)]
dif <- panel[gap == 1L & is.finite(d_p) & is.finite(d_e)]

# One column per specification: b, a (or none for FE), test of b = 1,
# mean of p - e (the access premium if b = 1), N.
summarise <- function(m, ct, d, label) {
  b <- ct[term %like% "exp_dep_1m|d_e"]
  # Fixed-effects columns report no single intercept.
  a <- if (grepl("Pooled", label)) ct[0] else ct[term == "(Intercept)"]
  data.table(spec = label, b = b$est, b_se = b$se, b_p = b$p,
             b1_p = 2 * pnorm(-abs((b$est - 1) / b$se)),
             a = if (nrow(a)) a$est else NA_real_,
             a_se = if (nrow(a)) a$se else NA_real_,
             a_p = if (nrow(a)) a$p else NA_real_,
             r2 = summary(m)$r.squared, n = nobs(m))
}

res <- list()
excess <- list()
for (cc in COUNTRIES$iso3) {
  d <- lev[iso3 == cc]
  m <- lm(usdt_premium ~ exp_dep_1m, data = d)
  res[[cc]] <- summarise(m, nw_table(m, NW_LAG_DAILY), d, cc)
  # Restricted model b = 1: mean of p - e with Newey-West SE.
  mx <- lm(I(usdt_premium - exp_dep_1m) ~ 1, data = d)
  ex <- nw_table(mx, NW_LAG_DAILY)
  excess[[cc]] <- data.table(spec = cc, x = ex$est, x_se = ex$se, x_p = ex$p)
}
# Country intercepts via factor(iso3); with a common intercept kept, R^2 is
# the usual centred one.
m_fe <- lm(usdt_premium ~ factor(iso3) + exp_dep_1m, data = lev)
res$fe <- summarise(m_fe, dk_table(m_fe, lev, NW_LAG_DAILY), lev, "Pooled FE")
m_fd <- lm(d_p ~ factor(iso3) + d_e, data = dif)
res$fd <- summarise(m_fd, dk_table(m_fd, dif, NW_LAG_DAILY), dif, "Pooled FE, first diff.")
res <- rbindlist(res)
res <- merge(res, rbindlist(excess), by = "spec", all.x = TRUE, sort = FALSE)
fwrite(res, file.path(PATH_TABLES, "model2_decomposition.csv"))

# ---- LaTeX table: specifications in columns --------------------------------
cols <- c(COUNTRIES$iso3, "Pooled FE", "Pooled FE, first diff.")
r <- res[match(cols, spec)]
row <- function(lab, x) paste(c(lab, x), collapse = " & ")
body <- c(
  row("$e_{it}$ (slope $b$)", fmt_est(r$b, r$b_p)),
  row("", fmt_se(r$b_se)),
  row("Intercept $a$", fmt_est(r$a, r$a_p)),
  row("", fmt_se(r$a_se)),
  row("$p$-value, $H_0\\!: b=1$", fmt(r$b1_p, 3)),
  row("Mean of $p-e$", fmt_est(r$x, r$x_p)),
  row("", fmt_se(r$x_se)),
  row("Country fixed effects", c(rep("", 4), "Yes", "Yes")),
  row("$R^2$", fmt(r$r2, 2)),
  row("$N$", fmt_int(r$n)))
write_tabular(file.path(PATH_TABLES, "model2_decomposition.tex"),
              "lcccccc",
              paste("& Argentina & Turkey & Brazil & Ukraine &",
                    "\\multicolumn{1}{c}{Pooled} &",
                    "\\multicolumn{1}{c}{Pooled, $\\Delta$}"),
              body, midrules = 7)

mac <- macro_store()
tag <- c(ARG = "ARG", TUR = "TUR", BRA = "BRA", UKR = "UKR",
         "Pooled FE" = "POOL", "Pooled FE, first diff." = "POOLFD")
for (i in seq_len(nrow(res))) {
  t <- tag[[res$spec[i]]]
  mac$add(paste0(t, "decb"), fmt(res$b[i], 2))
  mac$add(paste0(t, "decbse"), fmt(res$b_se[i], 2))
  mac$add(paste0(t, "decbonep"), fmt(res$b1_p[i], 2))
  mac$add(paste0(t, "deca"), fmt(res$a[i]))
  mac$add(paste0(t, "decx"), fmt(res$x[i]))
  # Log points to percent: a gap of x log points is a price exp(x) - 1 higher.
  mac$add(paste0(t, "decxpct"), fmt(100 * (exp(res$x[i]) - 1), 1))
  mac$add(paste0(t, "decn"), fmt_int(res$n[i]))
}
mac$write(file.path(PATH_TABLES, "macros_05.tex"), "R/05_decomposition.R")
print(res)
