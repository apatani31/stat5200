# 08_comparison.R
# Model 5: does the USDT premium carry the same information as other
# measures of the price of dollar access?
# (a) IMF Bitcoin premium (WP-CPER, monthly), Argentina, Ukraine, Brazil:
#       p^USDT_im = a + b p^BTC_im + u_im,  joint Wald test of a = 0, b = 1
#     in levels (Newey-West, 3 lags) and in monthly changes.
# (b) Argentina's CCL (contado con liquidacion) gap g_t, daily:
#     Engle-Granger levels regression p_t = c + theta g_t + z_t, Phillips-
#     Ouliaris cointegration test, and a vector error-correction pair
#       dp_t = a1 + l1 z_{t-1} + lagged dp, dg + e1t
#       dg_t = a2 + l2 z_{t-1} + lagged dp, dg + e2t
#     l2 > 0 (CCL moves toward USDT) and l1 < 0 (USDT moves toward CCL) show
#     which market corrects deviations, i.e. where price discovery happens.
#     Run on CCL-quoted days only. Binance's daily close (00:00 UTC) is about
#     four hours after the Buenos Aires close, so the model is re-estimated
#     with Binance's open (the previous midnight, about 20 hours earlier) to
#     check that the result is not a timing artefact.
# Output: output/tables/model5_btc.{csv,tex}, model5_ecm.{csv,tex},
#         output/figures/fig_comparison.pdf, macros_08.tex

source(here::here("R", "00_config.R"))
source(here::here("R", "functions.R"))
suppressPackageStartupMessages({
  library(tseries)    # po.test
  library(ggplot2)
})

mac <- macro_store()

# ---- (a) Bitcoin premium ----------------------------------------------------
monthly <- fread(file.path(PATH_PROCESSED, "panel_monthly.csv"))
monthly[, month := as.Date(month)]
setorder(monthly, iso3, month)
BTC_LAG <- 3L   # months
btc <- rbindlist(lapply(c("ARG", "UKR", "BRA"), function(cc) {
  # Partial months (e.g. Binance USDT/ARS starts on 28 April 2023) are
  # dropped: their mean covers only a few days of the IMF monthly average.
  d <- monthly[iso3 == cc & n_days >= MIN_DAYS_MONTH &
                 is.finite(usdt_premium) & is.finite(btc_premium)]
  m <- lm(usdt_premium ~ btc_premium, data = d)
  V <- NeweyWest(m, lag = BTC_LAG, prewhite = FALSE)
  ct <- coef_table(m, V)
  w <- wald_test(m, V, diag(2), c(0, 1))
  # Monthly changes, consecutive months only.
  d[, `:=`(dp = usdt_premium - shift(usdt_premium),
           db = btc_premium - shift(btc_premium),
           gap = as.integer(round(as.numeric(month - shift(month)) / 30)))]
  dd <- d[gap == 1L]
  md <- lm(dp ~ db, data = dd)
  ctd <- nw_table(md, BTC_LAG)
  data.table(iso3 = cc, n = nobs(m), start = min(d$month), end = max(d$month),
             a = ct$est[1], a_se = ct$se[1], a_p = ct$p[1],
             b = ct$est[2], b_se = ct$se[2], b_p = ct$p[2],
             wald = w[["stat"]], wald_p = w[["p"]], r2 = summary(m)$r.squared,
             corr = cor(d$usdt_premium, d$btc_premium),
             bd = ctd$est[2], bd_se = ctd$se[2], bd_p = ctd$p[2],
             r2d = summary(md)$r.squared, nd = nobs(md),
             mean_abs_diff = mean(abs(d$usdt_premium - d$btc_premium)))
}))
fwrite(btc, file.path(PATH_TABLES, "model5_btc.csv"))

cols <- btc$iso3
row <- function(lab, x) paste(c(lab, x), collapse = " & ")
body <- c(
  row("\\textit{Levels}", rep("", 3)),
  row("$p^{BTC}$ (slope $b$)", btc[, fmt_est(b, b_p)]),
  row("", btc[, fmt_se(b_se)]),
  row("Intercept $a$", btc[, fmt_est(a, a_p)]),
  row("", btc[, fmt_se(a_se)]),
  row("Wald $\\chi^2_2$, $H_0\\!: a=0, b=1$", btc[, fmt(wald, 1)]),
  row("\\quad $p$-value", btc[, fmt(wald_p, 3)]),
  row("$R^2$", btc[, fmt(r2, 2)]),
  row("Mean $|p^{USDT}-p^{BTC}|$", btc[, fmt(mean_abs_diff)]),
  row("$N$ (months)", btc[, fmt_int(n)]),
  row("\\textit{Monthly changes}", rep("", 3)),
  row("$\\Delta p^{BTC}$", btc[, fmt_est(bd, bd_p)]),
  row("", btc[, fmt_se(bd_se)]),
  row("$R^2$", btc[, fmt(r2d, 2)]),
  row("$N$", btc[, fmt_int(nd)]))
write_tabular(file.path(PATH_TABLES, "model5_btc.tex"), "lccc",
              paste("&", paste(COUNTRY_NAMES[cols], collapse = " & ")),
              body, midrules = 10)
for (i in seq_len(nrow(btc))) {
  cc <- btc$iso3[i]
  mac$add(paste0(cc, "btcb"), fmt(btc$b[i], 2))
  mac$add(paste0(cc, "btcbse"), fmt(btc$b_se[i], 3))
  mac$add(paste0(cc, "btca"), fmt(btc$a[i]))
  mac$add(paste0(cc, "btcwaldp"), fmt(btc$wald_p[i], 3))
  mac$add(paste0(cc, "btcrsq"), fmt(btc$r2[i], 2))
  mac$add(paste0(cc, "btcbd"), fmt(btc$bd[i], 2))
  mac$add(paste0(cc, "btcrsqd"), fmt(btc$r2d[i], 2))
  mac$add(paste0(cc, "btcn"), fmt_int(btc$n[i]))
  mac$add(paste0(cc, "btcmad"), fmt(btc$mean_abs_diff[i]))
}

# ---- (b) Argentina: USDT premium vs CCL gap --------------------------------
panel <- fread(file.path(PATH_PROCESSED, "panel_daily.csv"))
panel[, date := as.Date(date)]
if (!"ccl_quoted" %in% names(panel)) stop("CCL series missing (Refinitiv)")
arg <- panel[iso3 == "ARG" & ccl_quoted == TRUE & is.finite(parallel_gap)]
binance <- fread(file.path(PATH_RAW, "binance_usdt_klines.csv"),
                 integer64 = "double")
binance <- binance[pair == COUNTRIES[iso3 == "ARG", binance],
                   .(date = as.Date(date), usdt_open = open)]
arg <- merge(arg, binance, by = "date")
arg[, usdt_premium_open := log(usdt_open / official_rate)]
setorder(arg, date)

ecm <- function(y_name, timing) {
  d <- arg[, .(date, y = get(y_name), g = parallel_gap)]
  lr <- lm(y ~ g, data = d)
  d[, z := resid(lr)]
  # Changes and lags between consecutive quoted days (Argentine trading
  # days); weekends and holidays are skipped rather than filled.
  d[, `:=`(dy = y - shift(y), dg = g - shift(g))]
  for (k in seq_len(ECM_LAGS)) {
    d[, (paste0("dy_l", k)) := shift(dy, k)]
    d[, (paste0("dg_l", k)) := shift(dg, k)]
  }
  d[, z_l := shift(z)]
  rhs <- paste(c("z_l", paste0(c("dy_l", "dg_l"), rep(seq_len(ECM_LAGS),
                                                     each = 2))),
               collapse = " + ")
  d <- d[complete.cases(d)]
  m_y <- lm(as.formula(paste("dy ~", rhs)), data = d)
  m_g <- lm(as.formula(paste("dg ~", rhs)), data = d)
  ty <- nw_table(m_y); tg <- nw_table(m_g)
  po <- suppressWarnings(po.test(as.matrix(arg[, .(get(y_name),
                                                   parallel_gap)])))
  data.table(timing = timing, n = nobs(m_y), theta = coef(lr)[["g"]],
             corr = cor(arg[[y_name]], arg$parallel_gap),
             po_stat = unname(po$statistic), po_p = po$p.value,
             l_usdt = ty[term == "z_l", est], l_usdt_se = ty[term == "z_l", se],
             l_usdt_p = ty[term == "z_l", p],
             l_ccl = tg[term == "z_l", est], l_ccl_se = tg[term == "z_l", se],
             l_ccl_p = tg[term == "z_l", p],
             # Gonzalo-Granger style share of price discovery attributed to
             # USDT: |l_ccl| / (|l_usdt| + |l_ccl|).
             share_usdt = abs(tg[term == "z_l", est]) /
               (abs(ty[term == "z_l", est]) + abs(tg[term == "z_l", est])))
}
ec <- rbind(ecm("usdt_premium", "Binance close (00:00 UTC, after CCL)"),
            ecm("usdt_premium_open", "Binance open (00:00 UTC, before CCL)"))
fwrite(ec, file.path(PATH_TABLES, "model5_ecm.csv"))

body <- c(
  row("Long-run slope $\\hat\\theta$ ($p$ on $g$)", ec[, fmt(theta)]),
  row("Correlation of levels", ec[, fmt(corr)]),
  row("Phillips--Ouliaris statistic", ec[, fmt(po_stat, 1)]),
  row("\\quad $p$-value", ec[, ifelse(po_p <= 0.01, "$\\leq$0.01", fmt(po_p, 2))]),
  row("Adjustment of USDT premium, $\\lambda_1$", ec[, fmt_est(l_usdt, l_usdt_p)]),
  row("", ec[, fmt_se(l_usdt_se)]),
  row("Adjustment of CCL gap, $\\lambda_2$", ec[, fmt_est(l_ccl, l_ccl_p)]),
  row("", ec[, fmt_se(l_ccl_se)]),
  row("USDT share of price discovery", ec[, fmt(share_usdt, 2)]),
  row("$N$ (trading days)", ec[, fmt_int(n)]))
write_tabular(file.path(PATH_TABLES, "model5_ecm.tex"), "lcc",
              "& \\hd{USDT at}{Binance close} & \\hd{USDT at}{Binance open}",
              body, midrules = 4)
tags <- c("close", "open")
for (i in 1:2) {
  t <- paste0("ecm", tags[i])
  mac$add(paste0(t, "theta"), fmt(ec$theta[i]))
  mac$add(paste0(t, "lusdt"), fmt(ec$l_usdt[i]))
  mac$add(paste0(t, "lusdtse"), fmt(ec$l_usdt_se[i]))
  mac$add(paste0(t, "lccl"), fmt(ec$l_ccl[i]))
  mac$add(paste0(t, "lcclse"), fmt(ec$l_ccl_se[i]))
  mac$add(paste0(t, "share"), fmt(ec$share_usdt[i], 2))
  mac$add(paste0(t, "n"), fmt_int(ec$n[i]))
  mac$add(paste0(t, "corr"), fmt(ec$corr[i]))
}

# ---- Figure: USDT premium against the BTC premium and the CCL gap ----------
lines_btc <- melt(monthly[iso3 %in% btc$iso3 & n_days >= MIN_DAYS_MONTH &
                            is.finite(btc_premium),
                          .(iso3, date = month, `USDT premium` = usdt_premium,
                            `BTC premium (IMF)` = btc_premium)],
                  id.vars = c("iso3", "date"), variable.name = "series")
lines_btc[, panel := paste0(COUNTRY_NAMES[iso3], ": monthly, vs BTC")]
lines_ccl <- melt(arg[, .(iso3 = "ARG", date, `USDT premium` = usdt_premium,
                          `CCL gap` = parallel_gap)],
                  id.vars = c("iso3", "date"), variable.name = "series")
lines_ccl[, panel := "Argentina: daily, vs CCL"]
fig <- rbind(lines_ccl, lines_btc)
fig[, panel := factor(panel, levels = unique(panel))]
# Colour and line type both identify a series (the same colours as in the
# other figures); the USDT premium is drawn last so it sits on top.
fig[, series := factor(series, levels = c("CCL gap", "BTC premium (IMF)",
                                          "USDT premium"))]
setorder(fig, series)
series_col <- c(`USDT premium` = FIG_USDT, `CCL gap` = FIG_CCL,
                `BTC premium (IMF)` = FIG_BTC)
series_lty <- c(`USDT premium` = "solid", `CCL gap` = "22",
                `BTC premium (IMF)` = "42")
p <- ggplot(fig, aes(date, value, colour = series, linetype = series)) +
  geom_hline(yintercept = 0, colour = FIG_REF, linewidth = 0.3) +
  geom_line(linewidth = 0.45) +
  facet_wrap(~ panel, scales = "free", ncol = 2) +
  scale_colour_manual(values = series_col,
                      breaks = c("USDT premium", "CCL gap", "BTC premium (IMF)")) +
  scale_linetype_manual(values = series_lty,
                        breaks = c("USDT premium", "CCL gap", "BTC premium (IMF)")) +
  scale_y_continuous(labels = lab_num) +
  labs(x = NULL, y = "Premium (log points)", colour = NULL, linetype = NULL) +
  theme_paper()
save_figure(p, file.path(PATH_FIGURES, "fig_comparison.pdf"), height = 3.9)

mac$add("Ecmlags", fmt_int(ECM_LAGS))
mac$write(file.path(PATH_TABLES, "macros_08.tex"), "R/08_comparison.R")
print(btc); print(ec)
