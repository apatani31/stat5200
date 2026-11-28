# functions.R
# Reusable helpers for the model scripts (R/04 to R/08): robust standard
# errors, number formatting for LaTeX, and writers for tables and macros.
# Sourced after 00_config.R; defines functions only, has no side effects.

suppressPackageStartupMessages({
  library(sandwich)   # NeweyWest(), vcovPL()
})

# ---- Robust inference -------------------------------------------------------

# Newey-West (1994) automatic bandwidth, floor(4 (T/100)^(2/9)).
nw_lag <- function(n) floor(4 * (n / 100)^(2 / 9))

# Coefficient table from a fitted lm and a covariance matrix.
coef_table <- function(model, vcov) {
  est <- coef(model)
  se  <- sqrt(diag(vcov))[names(est)]
  data.table(term = names(est), est = est, se = se, t = est / se,
             p = 2 * pnorm(-abs(est / se)))
}

# Newey-West (Bartlett kernel, no prewhitening) for a single time series.
# Rows of the model must be in time order.
nw_table <- function(model, lag = NULL) {
  if (is.null(lag)) lag <- nw_lag(nobs(model))
  coef_table(model, NeweyWest(model, lag = lag, prewhite = FALSE))
}

# Driscoll-Kraay (1998) errors for a country-by-day panel: robust to
# heteroskedasticity, autocorrelation up to `lag` and cross-country
# correlation. With only four countries, clustering by country is not an
# option; Driscoll-Kraay relies on the long time dimension instead.
dk_table <- function(model, data, lag) {
  V <- vcovPL(model, cluster = data$iso3, order.by = data$date,
              lag = lag, adjust = TRUE)
  coef_table(model, V)
}

# Wald test of linear restrictions R b = q with a given covariance matrix.
wald_test <- function(model, vcov, R, q) {
  b <- coef(model)
  d <- R %*% b - q
  w <- as.numeric(t(d) %*% solve(R %*% vcov %*% t(R)) %*% d)
  c(stat = w, df = nrow(R), p = pchisq(w, nrow(R), lower.tail = FALSE))
}

# OLS AR(1) coefficient of y using only consecutive calendar days, so a
# missing day never links two distant dates.
ar1_coef <- function(date, y) {
  o <- order(date); date <- date[o]; y <- y[o]
  keep <- c(FALSE, diff(date) == 1)
  y_lag <- c(NA, head(y, -1))
  coef(lm(y[keep] ~ y_lag[keep]))[[2]]
}

# ---- Figures ------------------------------------------------------------------
# One look for every figure, matching the paper (settings in 00_config.R):
# Pagella text, black data ink, recessive grid, panel titles above panels,
# legend at the bottom.
theme_paper <- function(base_size = FIG_BASE_SIZE) {
  ggplot2::theme_bw(base_size = base_size, base_family = FIG_FONT) +
    ggplot2::theme(
      text             = ggplot2::element_text(colour = FIG_INK),
      panel.border     = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = FIG_GRID, linewidth = 0.25),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line        = ggplot2::element_line(colour = FIG_INK, linewidth = 0.3),
      axis.ticks       = ggplot2::element_line(colour = FIG_INK, linewidth = 0.3),
      axis.text        = ggplot2::element_text(colour = FIG_TEXT,
                                               size = base_size - 1),
      strip.background = ggplot2::element_blank(),
      strip.text       = ggplot2::element_text(size = base_size, hjust = 0,
                                               margin = ggplot2::margin(b = 3)),
      panel.spacing    = ggplot2::unit(0.9, "lines"),
      legend.position  = "bottom",
      legend.key.width = ggplot2::unit(2.2, "lines"),
      legend.margin    = ggplot2::margin(0, 0, 0, 0),
      plot.margin      = ggplot2::margin(3, 6, 3, 3)
    )
}

# Axis labels with a true minus sign (U+2212), as in the paper's text.
lab_num <- scales::label_number(style_negative = "minus")

# Save a ggplot at its printed width with the paper's font embedded. The
# font comes from fonts/ (so no system install is needed) and is drawn by
# showtext only while this figure is written.
save_figure <- function(plot, file, height) {
  if (!FIG_FONT %in% sysfonts::font_families()) {
    sysfonts::font_add(FIG_FONT,
                       regular = here::here("fonts", "texgyrepagella-regular.otf"),
                       bold    = here::here("fonts", "texgyrepagella-bold.otf"),
                       italic  = here::here("fonts", "texgyrepagella-italic.otf"))
  }
  showtext::showtext_auto(TRUE)
  on.exit(showtext::showtext_auto(FALSE), add = TRUE)
  ggplot2::ggsave(file, plot, width = FIG_WIDTH, height = height,
                  units = "in", device = "pdf")
}

# ---- Formatting for LaTeX ---------------------------------------------------

# Fixed decimals with a math minus sign; "--" for missing values.
# \ensuremath{-} renders as a minus both in text and inside $...$ (a macro
# used as $\lambda_1=\macro$ would otherwise print a hyphen).
MINUS_TEX <- "\\ensuremath{-}"
fmt <- function(x, digits = 3) {
  out <- formatC(x, format = "f", digits = digits)
  neg <- startsWith(out, "-")
  out[neg] <- paste0(MINUS_TEX, substring(out[neg], 2))
  out[!is.finite(x)] <- "--"
  out
}
fmt_int <- function(x) formatC(round(x), format = "d", big.mark = ",")

# Significance stars from a p-value (10%, 5%, 1%).
stars <- function(p) {
  ifelse(!is.finite(p), "",
         ifelse(p < 0.01, "^{***}", ifelse(p < 0.05, "^{**}",
                                         ifelse(p < 0.10, "^{*}", ""))))
}
# "estimate^{stars}" in math mode, and "(se)" for the line below it.
fmt_est <- function(est, p, digits = 3) {
  ifelse(is.finite(est),
         sprintf("$%s%s$", sub(MINUS_TEX, "-", fmt(est, digits), fixed = TRUE),
                 stars(p)),
         "--")
}
fmt_se <- function(se, digits = 3) {
  ifelse(is.finite(se), sprintf("(%s)", fmt(se, digits)), "")
}

# Write a booktabs tabular. `header` is one LaTeX row (without \\),
# `body` a character vector of rows (without \\). `midrules` gives the body
# row indices after which a \midrule is inserted.
write_tabular <- function(file, align, header, body, midrules = integer(0)) {
  rows <- paste0(body, " \\\\")
  for (i in rev(sort(midrules))) rows <- append(rows, "\\midrule", after = i)
  writeLines(c(sprintf("\\begin{tabular}{%s}", align), "\\toprule",
               paste0(header, " \\\\"), "\\midrule", rows, "\\bottomrule",
               "\\end{tabular}"), file)
}

# Collects named values and writes them as \newcommand macros, so the paper
# quotes numbers straight from the pipeline. Names must be letters only.
macro_store <- function() {
  env <- new.env()
  env$m <- character(0)
  list(
    add = function(name, value) {
      stopifnot(grepl("^[A-Za-z]+$", name), length(value) == 1)
      env$m[name] <- value
    },
    write = function(file, script) {
      writeLines(c(sprintf("%% Generated by %s; do not edit by hand.", script),
                   sprintf("\\newcommand{\\%s}{%s}", names(env$m), env$m)),
                 file)
    }
  )
}

# Country names for tables and macros.
COUNTRY_NAMES <- c(ARG = "Argentina", BRA = "Brazil", TUR = "Turkey",
                   UKR = "Ukraine")
