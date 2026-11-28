# 06_events.R
# Model 3: response of the premium to devaluations and FX-control changes.
# Interrupted time series (segmented regression) on daily data in a window
# of ITS_WINDOW days around each event t0 in EVENTS (00_config.R):
#   p_t = a + g (t - t0) + d D_t + k D_t (t - t0) + u_t,  D_t = 1{t >= t0}
# d is the jump in the premium at the event, k the change in its trend.
# Inference: Newey-West SE, and a placebo (randomisation) p-value from the
# same regression at pseudo-event dates in the same country, every
# PLACEBO_STEP days, at least PLACEBO_GAP days from any real event.
# Output: output/tables/model3_events.{csv,tex}, placebo_draws.csv,
#         output/figures/fig_events.pdf, macros_06.tex

source(here::here("R", "00_config.R"))
source(here::here("R", "functions.R"))
suppressPackageStartupMessages(library(ggplot2))

panel <- fread(file.path(PATH_PROCESSED, "panel_daily.csv"))
panel[, date := as.Date(date)]
setorder(panel, iso3, date)

its_data <- function(cc, t0) {
  d <- panel[iso3 == cc & date >= t0 - ITS_WINDOW & date <= t0 + ITS_WINDOW,
             .(date, usdt_premium, official_rate)]
  d[, `:=`(tt = as.numeric(date - t0), post = as.numeric(date >= t0))]
  d[, tpost := tt * post]
  d
}
its_fit <- function(d) lm(usdt_premium ~ tt + post + tpost, data = d)

placebo_dates <- function(cc) {
  dates <- panel[iso3 == cc, date]
  ev    <- EVENTS[iso3 == cc, date]
  cand  <- seq(min(dates) + ITS_WINDOW, max(dates) - ITS_WINDOW,
               by = PLACEBO_STEP)
  far   <- vapply(cand, function(z) all(abs(as.numeric(z - ev)) > PLACEBO_GAP),
                  logical(1))
  cand[far]
}

res <- list(); draws <- list(); fits <- list()
for (i in seq_len(nrow(EVENTS))) {
  cc <- EVENTS$iso3[i]; t0 <- EVENTS$date[i]
  d  <- its_data(cc, t0)
  m  <- its_fit(d)
  ct <- nw_table(m)
  pl <- vapply(placebo_dates(cc), function(z) coef(its_fit(its_data(cc, z)))[["post"]],
               numeric(1))
  jump <- ct[term == "post"]
  # Log change in the official rate across the event (day before to day of).
  s <- d[tt %in% c(-1, 0), log(official_rate)]
  res[[i]] <- data.table(
    iso3 = cc, date = t0, type = EVENTS$type[i], label = EVENTS$label[i],
    pre_trend = ct[term == "tt", est], pre_trend_se = ct[term == "tt", se],
    pre_trend_p = ct[term == "tt", p],
    jump = jump$est, jump_se = jump$se, jump_p = jump$p,
    slope_chg = ct[term == "tpost", est], slope_chg_se = ct[term == "tpost", se],
    slope_chg_p = ct[term == "tpost", p],
    placebo_p = mean(abs(pl) >= abs(jump$est)), n_placebo = length(pl),
    pre_mean  = d[post == 0, mean(usdt_premium)],
    post_mean = d[post == 1, mean(usdt_premium)],
    official_jump = diff(s), n = nobs(m))
  draws[[i]] <- data.table(iso3 = cc, event = t0, placebo_jump = pl)
  fits[[i]]  <- d[, .(iso3 = cc, event = t0, label = EVENTS$label[i], tt,
                      post, usdt_premium, fitted = fitted(m))]
}
res <- rbindlist(res)
# Share of the official move absorbed by the premium: -d / (change in log S).
# Near 1 means the official rate jumped to the stablecoin rate, which itself
# barely moved.
res[, absorbed := -jump / official_jump]
draws <- rbindlist(draws); fits <- rbindlist(fits)
fwrite(res, file.path(PATH_TABLES, "model3_events.csv"))
fwrite(draws, file.path(PATH_TABLES, "placebo_draws.csv"))

# ---- LaTeX table: one row per event, SE below ----------------------------
body <- res[, sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s",
                      COUNTRY_NAMES[iso3], format(date, "%d %b %Y"),
                      label, fmt(official_jump), fmt_est(pre_trend * 1000, pre_trend_p),
                      fmt_est(jump, jump_p),
                      fmt_est(slope_chg * 1000, slope_chg_p),
                      fmt(placebo_p, 2), fmt_int(n_placebo))]
body_se <- res[, sprintf(" & & & & %s & %s & %s & &",
                         fmt_se(pre_trend_se * 1000), fmt_se(jump_se), fmt_se(slope_chg_se * 1000))]
write_tabular(file.path(PATH_TABLES, "model3_events.tex"), "llp{2.8cm}cccccc",
              # \hd{}{} (two-line header cell) is defined in the paper.
              paste("Country & Date & Event & \\hd{$\\Delta s$ at}{event} &",
                    "\\hd{Pre-trend}{$\\hat g\\times10^3$} &",
                    "\\hd{Jump}{$\\hat d$} &",
                    "\\hd{Trend change}{$\\hat k\\times10^3$} &",
                    "\\hd{Placebo}{$p$} & Placebos"),
              as.vector(rbind(body, body_se)))

# ---- Figure: premium and fitted segments around each event --------------
# Two-line panel titles (country and date, then event) so none is clipped.
fits[, panel_lab := sprintf("%s, %s\n%s", COUNTRY_NAMES[iso3],
                            format(event, "%d %b %Y"), label)]
# Panels in the order of EVENTS (country, then date), not alphabetically.
fits[, panel_lab := factor(panel_lab, levels = unique(panel_lab[order(iso3, event)]))]
p <- ggplot(fits, aes(tt, usdt_premium)) +
  geom_vline(xintercept = 0, colour = FIG_REF, linetype = "dotted",
             linewidth = 0.4) +
  geom_point(size = 0.6, colour = FIG_USDT, alpha = 0.75) +
  geom_line(aes(y = fitted, group = post), colour = FIG_INK, linewidth = 0.6) +
  facet_wrap(~ panel_lab, scales = "free_y", ncol = 2) +
  scale_x_continuous(labels = lab_num) +
  scale_y_continuous(labels = lab_num) +
  labs(x = "Days relative to event", y = "USDT premium (log points)") +
  theme_paper()
save_figure(p, file.path(PATH_FIGURES, "fig_events.pdf"), height = 3.9)

# ---- Macros: \<ISO3><dev|ctl> + statistic, e.g. \ARGdevjump --------------
mac <- macro_store()
for (i in seq_len(nrow(res))) {
  t <- paste0(res$iso3[i], ifelse(res$type[i] == "devaluation", "dev", "ctl"))
  mac$add(paste0(t, "jump"), fmt(res$jump[i]))
  mac$add(paste0(t, "jumpabs"), fmt(abs(res$jump[i])))
  mac$add(paste0(t, "jumpse"), fmt(res$jump_se[i]))
  mac$add(paste0(t, "plac"), fmt(res$placebo_p[i], 2))
  mac$add(paste0(t, "nplac"), fmt_int(res$n_placebo[i]))
  mac$add(paste0(t, "pre"), fmt(res$pre_mean[i]))
  mac$add(paste0(t, "post"), fmt(res$post_mean[i]))
  mac$add(paste0(t, "sjump"), fmt(res$official_jump[i]))
  mac$add(paste0(t, "slope"), fmt(res$slope_chg[i] * 1000, 2))
  mac$add(paste0(t, "slopemonth"), fmt(res$slope_chg[i] * 30, 2))
  mac$add(paste0(t, "absorb"), fmt(res$absorbed[i], 2))
}
mac$add("Itswindow", fmt_int(ITS_WINDOW))
mac$add("Placebostep", fmt_int(PLACEBO_STEP))
mac$add("Placebogap", fmt_int(PLACEBO_GAP))
mac$write(file.path(PATH_TABLES, "macros_06.tex"), "R/06_events.R")
print(res[, .(iso3, date, jump, jump_se, slope_chg, placebo_p, n_placebo,
              pre_mean, post_mean, official_jump, absorbed)])
