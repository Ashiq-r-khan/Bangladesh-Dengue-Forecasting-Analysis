# 08_statistical_forecasts.R
# How well do classical statistical models forecast admissions 1 to 4 weeks ahead in each division?
# Input : data/processed/division_weekly.parquet, outputs/models/05_ml_forecasts.csv (for the list of weeks to forecast and the no-model forecasts)
# Output: outputs/models/08_statistical_forecasts.csv (same layout as the notebook 05 file), tables and figures in outputs/R/08_statistical_forecasts/
# Three models, each retrained every week on everything known up to that week, exactly as in notebook 05:
#   ARIMA with Fourier terms : one per division, log scale. The order is identified once on the training years by the Box-Jenkins steps (stationarity tests, ACF and PACF, candidate models ranked by AICc, residual checks), then re-estimated every week.
#   ETS                      : one per division, log scale, exponential smoothing chosen automatically every week. No seasonal part: 52-week seasons need more years than we have.
#   Negative binomial        : one model for all divisions and one per horizon, on counts, from the last two weeks, the division and the time of year.
# Nothing is tuned on 2025 or 2026. The run takes a few minutes.

library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)
library(forecast)

root <- "E:/Bangladesh Dengue Forecasting Project"
out <- file.path(root, "outputs", "R", "08_statistical_forecasts")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
options(width = 220)

INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"; GRID <- "#e1e0d9"; SURFACE <- "#fcfcfb"
BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; YELLOW <- "#eda100"; MAGENTA <- "#e87ba4"
COLOR <- c("ARIMA with Fourier terms" = YELLOW, "ETS" = MAGENTA, "Negative binomial" = BLUE, "Last value" = INK2, "Same week last year" = MUTED)
theme_set(theme_minimal(base_size = 11) + theme(
  plot.background = element_rect(fill = SURFACE, colour = NA), panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID, linewidth = 0.4),
  plot.title = element_text(face = "bold", size = 12, colour = INK), plot.subtitle = element_text(colour = INK2, size = 9.5), plot.title.position = "plot",
  axis.title = element_text(colour = INK2), axis.text = element_text(colour = INK2), strip.text = element_text(face = "bold", hjust = 0, colour = INK), legend.position = "top"))
save_plot <- function(p, name, w, h) { print(p); ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 200, bg = SURFACE) }
save_table <- function(d, name) { write.csv(d, file.path(out, paste0(name, ".csv")), row.names = FALSE); print(as.data.frame(d)); invisible(d) }
versus <- function(p) ifelse(p >= 0, sprintf("%.0f%% better", p), sprintf("%.0f%% worse", -p))
findings <- c()

# 1. Data, and the exact list of forecasts to make (taken from notebook 05, so every model is scored on the same weeks) ----
HORIZONS <- 1:4
waves <- function(d) { w <- as.numeric(format(d + 3, "%j")) / 365.25; cbind(s1 = sin(2 * pi * w), c1 = cos(2 * pi * w), s2 = sin(4 * pi * w), c2 = cos(4 * pi * w)) }
weekly <- read_parquet(file.path(root, "data", "processed", "division_weekly.parquet")) %>% transmute(division, week_start = as.Date(week_start), admitted, split) %>% arrange(division, week_start) %>% mutate(y = log1p(admitted))
ml <- read.csv(file.path(root, "outputs", "models", "05_ml_forecasts.csv")) %>% mutate(origin_week = as.Date(origin_week), target_week = as.Date(target_week))
keys <- ml %>% filter(model == "Last value") %>% select(division, origin_week, target_week, horizon_weeks, split, actual)
ORIGINS <- sort(unique(keys$origin_week)); DIVISIONS <- weekly %>% group_by(division) %>% summarise(n = sum(admitted)) %>% arrange(desc(n)) %>% pull(division)
cat(nrow(keys), "forecasts to make:", length(ORIGINS), "origin weeks from", format(min(ORIGINS), "%d %b %Y"), "to", format(max(ORIGINS), "%d %b %Y"), ",", length(DIVISIONS), "divisions, horizons 1 to 4 weeks\n")

# 2. Box-Jenkins on the training years (2023 and 2024): choose each division's ARIMA order once ----
# The model is a regression on two yearly waves (Fourier terms) with ARIMA errors, so every step works on the series after the waves are taken out.
train <- filter(weekly, split == "train"); LAGS <- 20
deseason <- function(d) as.numeric(residuals(lm(d$y ~ waves(d$week_start))))
kpss <- function(x) as.numeric(urca::ur.kpss(x, type = "mu", use.lag = trunc(3 * sqrt(length(x)) / 13))@teststat)
correlogram <- function(x) data.frame(kind = rep(c("ACF", "PACF"), each = LAGS), lag = rep(1:LAGS, 2), value = c(acf(x, LAGS, plot = FALSE)$acf[-1], pacf(x, LAGS, plot = FALSE)$acf), band = qnorm(0.975) / sqrt(length(x)))
cut_off <- function(outside) if (all(outside)) length(outside) else which(!outside)[1] - 1
label <- function(p, d, q, drift = FALSE) sprintf("(%d,%d,%d)%s", p, d, q, ifelse(drift, " + drift", ""))
plot_bars <- function(g, title, subtitle, ncol = 4) ggplot(g, aes(lag, value, fill = abs(value) > band)) + geom_col(width = 0.6) + geom_hline(yintercept = 0, colour = INK2, linewidth = 0.3) +
  geom_hline(aes(yintercept = band), linetype = "22", colour = INK2, linewidth = 0.3) + geom_hline(aes(yintercept = -band), linetype = "22", colour = INK2, linewidth = 0.3) +
  facet_wrap(~panel, ncol = ncol) + scale_fill_manual(values = c(`TRUE` = BLUE, `FALSE` = MUTED), guide = "none") + labs(x = "lag, weeks", y = NULL, title = title, subtitle = subtitle)

# Step 1, identification: is differencing needed (d), and what do the ACF and PACF suggest for p and q?
# KPSS above 0.463 rejects a stable level at the 5% level, so the series is differenced once more. This sets d. ADF tests the opposite hypothesis and is the second opinion.
stationarity <- train %>% group_by(division) %>% group_modify(function(d, ...) { e <- deseason(d); tibble(kpss_level = kpss(e), kpss_differenced = kpss(diff(e)), kpss_critical_5pct = 0.463, d = ndiffs(e), d_by_adf = ndiffs(e, test = "adf")) }) %>% ungroup()
grams <- train %>% inner_join(stationarity[c("division", "d")], by = "division") %>% group_by(division, d) %>% group_modify(function(x, key) { e <- deseason(x)
  bind_rows(mutate(correlogram(e), stage = "before"), mutate(correlogram(if (key$d > 0) diff(e, differences = key$d) else e), stage = "after")) }) %>% ungroup() %>% mutate(outside = abs(value) > band)
spikes <- grams %>% group_by(stage, kind, division) %>% summarise(n = sum(outside), .groups = "drop") %>% group_by(stage, kind) %>% summarise(n = median(n), .groups = "drop")
spike <- function(s, k) spikes$n[spikes$stage == s & spikes$kind == k]
panels <- function(s) grams %>% filter(stage == s) %>% mutate(panel = paste0(division, if (s == "after") paste0(", d = ", d), ": ", kind)) %>% mutate(panel = factor(panel, unique(panel[order(match(division, DIVISIONS), kind)])))
save_plot(plot_bars(panels("before"), sprintf("Before differencing, %.0f of the first %d autocorrelations are outside the band in the median division: KPSS asks to difference %d of %d", spike("before", "ACF"), LAGS, sum(stationarity$d > 0), nrow(stationarity)),
  "Training years, log admissions with the yearly waves removed. Blue bars are outside the dashed 95% band, so they differ from zero. An ACF that fades slowly is the sign of a series that needs differencing"), "08_acf_pacf_before_differencing", 13, 8)
save_plot(plot_bars(panels("after"), sprintf("Differenced d times, %.0f of %d autocorrelations and %.0f of %d partial autocorrelations are outside the band in the median division", spike("after", "ACF"), LAGS, spike("after", "PACF"), LAGS),
  "The series as it enters the model. A PACF that stops after lag p points to AR(p), an ACF that stops after lag q to MA(q). Where both fade, the plots cannot settle the order, so step 2 compares the candidates"), "08_acf_pacf_after_differencing", 13, 8)
identification <- stationarity %>% left_join(grams %>% filter(stage == "after") %>% arrange(lag) %>% group_by(division, kind) %>% summarise(n = cut_off(outside), .groups = "drop") %>% pivot_wider(names_from = kind, values_from = n) %>% rename(acf_cut_off = ACF, pacf_cut_off = PACF), by = "division") %>%
  mutate(across(starts_with("kpss"), ~ round(.x, 3)))
cat("\nStep 1, identification. d: differences needed by KPSS. acf_cut_off and pacf_cut_off: how many lags in a row, from lag 1, are outside the band after differencing (a first guess at q and p)\n")
save_table(identification, "08_identification")
findings <- c(findings, sprintf("Differencing, KPSS on the series with the season removed: one difference in %d of %d divisions (none in %s); ADF gives the same d in %d of %d", sum(stationarity$d == 1), nrow(stationarity),
  ifelse(any(stationarity$d == 0), paste(stationarity$division[stationarity$d == 0], collapse = ", "), "no division"), sum(stationarity$d == stationarity$d_by_adf), nrow(stationarity)))

# Step 2, estimation and selection: fit every order up to p = 3 and q = 3 (with and without drift when d = 1) and keep the lowest AICc.
# admissible = FALSE: an AR or MA root lies on the unit circle, the sign of an over-fitted model, so it cannot be chosen.
roots_ok <- function(m) { ok <- function(v) { v <- v[abs(v) > 1e-8]; length(v) == 0 || min(abs(polyroot(c(1, v)))) > 1.01 }; ok(-m$model$phi) && ok(m$model$theta) && !anyNA(suppressWarnings(sqrt(diag(m$var.coef)))) }
fit_order <- function(d, o) tryCatch(suppressWarnings(Arima(d$y, order = c(o$p, o$d, o$q), include.drift = o$drift, xreg = waves(d$week_start))), error = function(e) NULL)
candidates <- train %>% inner_join(stationarity[c("division", "d")], by = "division") %>% group_by(division, d) %>% group_modify(function(x, key) {
  grid <- expand.grid(p = 0:3, q = 0:3, drift = if (key$d == 1) c(FALSE, TRUE) else FALSE) %>% filter(p + q <= 5)
  bind_rows(lapply(seq_len(nrow(grid)), function(i) { m <- fit_order(x, cbind(grid[i, ], d = key$d)); if (is.null(m)) return(grid[i, ]); cbind(grid[i, ], AIC = m$aic, AICc = m$aicc, BIC = m$bic, admissible = roots_ok(m)) })) }) %>% ungroup() %>%
  mutate(admissible = coalesce(admissible, FALSE)) %>% group_by(division) %>% mutate(delta_AICc = AICc - min(AICc[admissible]),
    best_by = sapply(seq_len(n()), function(i) paste(c("AIC", "AICc", "BIC")[c(AIC[i] == min(AIC[admissible]), AICc[i] == min(AICc[admissible]), BIC[i] == min(BIC[admissible])) & admissible[i]], collapse = ", "))) %>%
  ungroup() %>% arrange(division, !admissible, AICc) %>% mutate(across(c(AIC, AICc, BIC, delta_AICc), ~ round(.x, 1))) %>% select(division, p, d, q, drift, AIC, AICc, BIC, delta_AICc, admissible, best_by)
write.csv(candidates, file.path(out, "08_arima_candidates.csv"), row.names = FALSE)
cat("\nStep 2, selection.", nrow(candidates), "candidate models, full list in 08_arima_candidates.csv. Shown: the three lowest AICc per division and every model that a criterion ranks first. delta_AICc under 2 means about as good as the best\n")
print(as.data.frame(candidates %>% group_by(division) %>% filter(admissible, row_number() <= 3 | best_by != "") %>% ungroup() %>% select(-admissible)))
orders <- candidates %>% filter(admissible) %>% group_by(division) %>% mutate(by_AIC = label(p, d, q, drift)[which.min(AIC)], by_BIC = label(p, d, q, drift)[which.min(BIC)], by_BIC_delta_AICc = delta_AICc[which.min(BIC)]) %>% slice_min(AICc, n = 1, with_ties = FALSE) %>% ungroup() %>%
  select(division, p, d, q, drift, AIC, AICc, BIC, by_AIC, by_BIC, by_BIC_delta_AICc)
used <- label(orders$p, orders$d, orders$q, orders$drift); smaller <- orders$by_BIC != used
findings <- c(findings, sprintf("AIC, AICc and BIC choose the same order in %d of %d divisions; the order used is the AICc one. BIC prefers a smaller model in %d: %s. In %d of these the smaller model is within 2 AICc points, so the data cannot tell the two apart",
  sum(orders$by_AIC == used & !smaller), nrow(orders), sum(smaller), paste(sprintf("%s %s", orders$division, orders$by_BIC)[smaller], collapse = ", "), sum(smaller & orders$by_BIC_delta_AICc < 2)))
auto <- train %>% group_by(division) %>% group_modify(function(d, ...) { m <- auto.arima(d$y, xreg = waves(d$week_start), seasonal = FALSE, stepwise = FALSE, approximation = FALSE, max.p = 3, max.q = 3); o <- arimaorder(m); tibble(auto = label(o[1], o[2], o[3], "drift" %in% names(coef(m)))) }) %>% ungroup()
cat("\nauto.arima, which runs the same search in one call, picks the same order in", sum(auto$auto == used), "of", nrow(orders), "divisions\n")

# Step 3, estimation: the chosen models. Step 4, diagnostic checking: residuals should look like noise (Ljung-Box p above 0.05, no bars outside the band).
chosen <- lapply(setNames(orders$division, orders$division), function(dv) fit_order(filter(train, division == dv), filter(orders, division == dv)))
estimates <- bind_rows(lapply(names(chosen), function(dv) { m <- chosen[[dv]]; data.frame(division = dv, term = names(coef(m)), estimate = as.numeric(coef(m)), std_error = sqrt(diag(m$var.coef)), row.names = NULL) })) %>%
  filter(grepl("^(ar|ma)[0-9]|drift", term)) %>% mutate(z = estimate / std_error, across(c(estimate, std_error, z), ~ round(.x, 3)))
cat("\nStep 3, estimation. AR and MA terms of the chosen models (z beyond 2 or -2: clearly different from zero)\n")
save_table(estimates, "08_arima_coefficients")
orders$ljung_box_p <- sapply(orders$division, function(dv) round(Box.test(residuals(chosen[[dv]]), lag = 10, type = "Ljung-Box", fitdf = orders$p[orders$division == dv] + orders$q[orders$division == dv])$p.value, 3))
cat("\nStep 4, diagnostic checking, and the order used for every forecast below. by_AIC and by_BIC: what the other two criteria would have picked. by_BIC_delta_AICc: how much worse the BIC choice is on AICc\n")
save_table(orders, "08_arima_orders")
resid_acf <- bind_rows(lapply(orders$division, function(dv) { o <- filter(orders, division == dv); correlogram(as.numeric(residuals(chosen[[dv]]))) %>% filter(kind == "ACF") %>% mutate(division = dv, panel = sprintf("%s %s: Ljung-Box p = %.2f", dv, label(o$p, o$d, o$q, o$drift), o$ljung_box_p)) })) %>%
  mutate(panel = factor(panel, unique(panel[order(match(division, DIVISIONS))])))
save_plot(plot_bars(resid_acf, sprintf("Residuals of the chosen models look like noise in %d of %d divisions (Ljung-Box p above 0.05)", sum(orders$ljung_box_p > 0.05), nrow(orders)),
  "Autocorrelation of the residuals on the training years. Bars inside the dashed band mean nothing systematic is left to explain; about one bar in twenty falls outside by chance"), "08_residual_acf", 13, 5.5)
findings <- c(findings, paste0("ARIMA orders (p,d,q): ", paste(sprintf("%s (%d,%d,%d)", orders$division, orders$p, orders$d, orders$q), collapse = ", "), "; residuals pass the Ljung-Box test in ", sum(orders$ljung_box_p > 0.05), " of ", nrow(orders), " divisions"))

# 3. Rolling forecasts: every origin week, refit on everything known and forecast the next four weeks ----
back <- function(f, model, d, o) data.frame(division = d, origin_week = o, horizon_weeks = HORIZONS, model = model, forecast = pmax(expm1(as.numeric(f$mean)), 0), lower_80 = pmax(expm1(as.numeric(f$lower)), 0), upper_80 = pmax(expm1(as.numeric(f$upper)), 0))
fit_arima <- function(d, o, ord) { X <- waves(d$week_start); Xf <- waves(o + 7 * HORIZONS)
  m <- tryCatch(Arima(d$y, order = c(ord$p, ord$d, ord$q), include.drift = ord$drift, xreg = X, method = "ML"), error = function(e) Arima(d$y, order = c(0, 1, 1), xreg = X, method = "ML"))
  forecast(m, xreg = Xf, level = 80) }
started <- Sys.time()
series <- bind_rows(lapply(ORIGINS, function(o) bind_rows(lapply(DIVISIONS, function(dv) { d <- filter(weekly, division == dv, week_start <= o)
  bind_rows(back(fit_arima(d, o, filter(orders, division == dv)), "ARIMA with Fourier terms", dv, o), back(forecast(ets(d$y, model = "ZZN"), h = max(HORIZONS), level = 80), "ETS", dv, o)) }))))

lagged <- bind_rows(lapply(HORIZONS, function(h) weekly %>% group_by(division) %>% mutate(horizon_weeks = h, origin_week = week_start, target_week = week_start + 7 * h, target = lead(admitted, h), l0 = y, l1 = lag(y)) %>% ungroup()))
lagged <- bind_cols(lagged, as.data.frame(waves(lagged$target_week))) %>% filter(!is.na(l1))
last_fit <- list()
pooled <- bind_rows(lapply(ORIGINS, function(o) bind_rows(lapply(HORIZONS, function(h) { rows <- filter(lagged, horizon_weeks == h); known <- filter(rows, target_week <= o); now <- filter(rows, origin_week == o)
  m <- tryCatch(suppressWarnings(MASS::glm.nb(target ~ division + l0 + l1 + s1 + c1 + s2 + c2, data = known)), error = function(e) last_fit[[h]]); last_fit[[h]] <<- m
  mu <- predict(m, now, type = "response")
  data.frame(division = now$division, origin_week = o, horizon_weeks = h, model = "Negative binomial", forecast = qnbinom(0.5, size = m$theta, mu = mu), lower_80 = qnbinom(0.1, size = m$theta, mu = mu), upper_80 = qnbinom(0.9, size = m$theta, mu = mu)) }))))
cat("\nRolling forecasts took", round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), "minutes\n")

forecasts <- bind_rows(series, pooled) %>% inner_join(keys, by = c("division", "origin_week", "horizon_weeks")) %>% select(division, origin_week, target_week, horizon_weeks, split, actual, model, forecast, lower_80, upper_80)
stopifnot(nrow(forecasts) == 3 * nrow(keys), !anyNA(forecasts$forecast))
write.csv(forecasts %>% mutate(across(c(forecast, lower_80, upper_80), ~ round(.x, 1))), file.path(root, "outputs", "models", "08_statistical_forecasts.csv"), row.names = FALSE)

# 4. Accuracy against the no-model forecasts, on the same weeks ----
MODELS <- names(COLOR)
done <- bind_rows(forecasts, ml %>% filter(model %in% c("Last value", "Same week last year")) %>% select(names(forecasts))) %>% filter(split != "future") %>%
  mutate(error = forecast - actual, abs_error = abs(error), model = factor(model, MODELS), split = factor(split, c("validation", "test")))
by_h <- done %>% group_by(split, model, horizon_weeks) %>% summarise(mae = mean(abs_error), .groups = "drop")
scores <- by_h %>% pivot_wider(names_from = horizon_weeks, values_from = mae, names_prefix = "weeks_ahead_") %>%
  left_join(done %>% group_by(split, model) %>% summarise(all = mean(abs_error), bias = mean(error), .groups = "drop"), by = c("split", "model")) %>%
  group_by(split) %>% mutate(better_than_last_value_pct = 100 * (1 - all / all[model == "Last value"])) %>% ungroup() %>% mutate(across(where(is.numeric), ~ round(.x, 1)))
cat("\nMean absolute error in admissions per division and week. bias: forecast minus actual on average (negative = too low).\nNothing here was tuned on 2025, so both years are fair scores for these three models. Compare them: a model that beats the last value in only one year has not shown it is better.\n")
save_table(scores, "08_scores_by_horizon")
BEST <- as.character(scores$model[scores$split == "test" & scores$model %in% MODELS[1:3]][which.min(scores$all[scores$split == "test" & scores$model %in% MODELS[1:3]])])
at4 <- function(s, m) by_h$mae[by_h$split == s & by_h$horizon_weeks == 4 & by_h$model == m]
p <- ggplot(by_h, aes(horizon_weeks, mae, colour = model, linetype = model)) + geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
  facet_wrap(~split, labeller = as_labeller(c(validation = "Validation year, 2025", test = "Test year, 2026"))) + scale_colour_manual(values = COLOR, name = NULL) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "22"), name = NULL) + expand_limits(y = 0) +
  labs(x = "weeks ahead", y = "mean absolute error, admissions", title = sprintf("%s four weeks ahead: %.0f against %.0f for the last value in 2026, %s %.0f against %.0f in 2025", BEST, at4("test", BEST), at4("test", "Last value"),
    ifelse((at4("test", BEST) < at4("test", "Last value")) == (at4("validation", BEST) < at4("validation", "Last value")), "and", "but"), at4("validation", BEST), at4("validation", "Last value")),
    subtitle = "Admissions per division and week. A model that wins in one year and loses in the other has not yet shown it is better")
save_plot(p, "08_error_by_horizon", 11.5, 4.8)
for (s in c("validation", "test")) findings <- c(findings, paste0("MAE ", s, ", 1 to 4 weeks ahead: ", paste(sapply(MODELS, function(m) sprintf("%s: %s", m, paste(sprintf("%.1f", by_h$mae[by_h$split == s & by_h$model == m]), collapse = ", "))), collapse = "; ")))
test_scores <- filter(scores, split == "test", model %in% MODELS[1:3])
findings <- c(findings, paste0("Error against repeating the latest week, test year 2026, all horizons: ", paste(sprintf("%s: %s (bias %+.1f)", test_scores$model, versus(test_scores$better_than_last_value_pct), test_scores$bias), collapse = ", ")))
val_scores <- filter(scores, split == "validation", model %in% MODELS[1:3])
findings <- c(findings, paste0("Error against repeating the latest week, validation year 2025, all horizons: ", paste(sprintf("%s: %s (bias %+.1f)", val_scores$model, versus(val_scores$better_than_last_value_pct), val_scores$bias), collapse = ", ")))

by_div <- done %>% filter(split == "test") %>% group_by(division, model) %>% summarise(mae = mean(abs_error), .groups = "drop") %>% pivot_wider(names_from = model, values_from = mae) %>%
  left_join(done %>% filter(split == "test", model == "Last value") %>% group_by(division) %>% summarise(mean_admitted = mean(actual)), by = "division") %>% arrange(desc(mean_admitted)) %>% mutate(across(where(is.numeric), ~ round(.x, 1)))
cat("\nTest year 2026 by division, all horizons together\n")
save_table(by_div, "08_scores_by_division")
findings <- c(findings, sprintf("Divisions where %s beats the last value in 2026: %d of %d", BEST, sum(by_div[[BEST]] < by_div[["Last value"]]), nrow(by_div)))

# 5. Can the 80% ranges be trusted? ----
coverage <- done %>% filter(!is.na(lower_80)) %>% group_by(model, split, horizon_weeks) %>% summarise(inside_pct = 100 * mean(actual >= lower_80 & actual <= upper_80), above_pct = 100 * mean(actual > upper_80), below_pct = 100 * mean(actual < lower_80), median_width = median(upper_80 - lower_80), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
cat("\nShare of actual values inside the 80% range (about 80 is honest; well under 80 means the range is too narrow). above_pct: more patients than the range allowed for.\n")
save_table(coverage, "08_interval_coverage")
findings <- c(findings, paste0("Share inside the 80% range in 2026, 1 to 4 weeks ahead: ", paste(sapply(MODELS[1:3], function(m) sprintf("%s: %s", m, paste(sprintf("%.0f%%", coverage$inside_pct[coverage$model == m & coverage$split == "test"]), collapse = ", "))), collapse = "; ")))

# 6. What the 2026 forecasts looked like: the best statistical model, four weeks ahead ----
shown <- done %>% filter(split == "test", model == BEST, horizon_weeks == 4) %>% mutate(division = factor(division, DIVISIONS))
p <- ggplot(shown, aes(target_week)) + geom_ribbon(aes(ymin = lower_80, ymax = upper_80, fill = "80% range"), alpha = 0.2) + geom_line(aes(y = forecast, colour = "forecast made 4 weeks earlier"), linewidth = 0.7) +
  geom_line(aes(y = actual, colour = "actual admissions"), linewidth = 0.7) + facet_wrap(~division, ncol = 4, scales = "free_y") + scale_colour_manual(values = c("actual admissions" = BLUE, "forecast made 4 weeks earlier" = ORANGE), name = NULL) +
  scale_fill_manual(values = c("80% range" = ORANGE), name = NULL) + scale_y_continuous(labels = scales::label_comma(), limits = c(0, NA)) + scale_x_date(date_breaks = "3 months", date_labels = "%b") +
  labs(x = NULL, y = NULL, title = sprintf("%s, 4 weeks ahead in 2026: off by %.0f admissions per division and week, %.0f%% of weeks inside the range", BEST, mean(shown$abs_error), 100 * mean(shown$actual >= shown$lower_80 & shown$actual <= shown$upper_80)))
save_plot(p, "08_forecast_vs_actual_4w", 13, 5.8)

# 7. What each model expects for the next four weeks (national total of the division forecasts) ----
ahead <- forecasts %>% filter(split == "future") %>% group_by(model, target_week) %>% summarise(forecast = round(sum(forecast)), .groups = "drop") %>% mutate(target_week = format(target_week, "week of %d %b")) %>%
  pivot_wider(names_from = target_week, values_from = forecast)
cat("\nForecast for the four weeks after", format(max(ORIGINS), "%d %b %Y"), ", all divisions added up. Latest week:", format(sum(weekly$admitted[weekly$week_start == max(ORIGINS)]), big.mark = ","), "admissions\n")
save_table(ahead, "08_next_four_weeks")
findings <- c(findings, paste0("National forecast for the next four weeks: ", paste(apply(ahead, 1, function(r) sprintf("%s: %s", r[1], paste(trimws(format(as.numeric(r[-1]), big.mark = ",")), collapse = ", "))), collapse = "; ")))

# Findings ----
writeLines(findings, file.path(out, "08_findings.txt"))
cat("\nFINDINGS\n"); cat(paste0("- ", findings), sep = "\n")
