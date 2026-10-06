# 07_weather_dlnm.R
# Does weather raise dengue admissions some weeks later, and by how much once the season is accounted for?
# Input : data/processed/division_weekly.parquet, data/parquet/weather_daily.parquet
# Output: printed in the console and Plots pane, saved in outputs/R/07_weather_dlnm/
# Method: distributed lag non-linear model (DLNM). Negative binomial regression of weekly admissions in the eight
#         divisions, population as offset, with temperature and rainfall each allowed to act over lags 0 to 12 weeks.
#         Humidity moves with rainfall (both mark the wet season), so it is tested in place of rainfall in section 7, not alongside it.
# All four years are used: this script explains, it does not forecast, and no forecasting choice is taken from it.

library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)
library(splines)
library(dlnm)

root <- "E:/Bangladesh Dengue Forecasting Project"
out <- file.path(root, "outputs", "R", "07_weather_dlnm")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
options(width = 220)

INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"; GRID <- "#e1e0d9"; SURFACE <- "#fcfcfb"
BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; AQUA <- "#1baf7a"
theme_set(theme_minimal(base_size = 11) + theme(
  plot.background = element_rect(fill = SURFACE, colour = NA), panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID, linewidth = 0.4),
  plot.title = element_text(face = "bold", size = 12, colour = INK), plot.subtitle = element_text(colour = INK2, size = 9.5), plot.title.position = "plot",
  axis.title = element_text(colour = INK2), axis.text = element_text(colour = INK2), strip.text = element_text(face = "bold", hjust = 0, colour = INK), legend.position = "top"))
save_plot <- function(p, name, w, h) { print(p); ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 200, bg = SURFACE) }
save_table <- function(d, name) { write.csv(d, file.path(out, paste0(name, ".csv")), row.names = FALSE); print(as.data.frame(d)); invisible(d) }
fmt <- function(x) ifelse(x >= 0.1, sprintf("%.2f", x), sprintf("%.3f", x))
findings <- c()

# 1. Data: weekly weather from September 2022, so that every week of 2023 has its full 12 weeks of earlier weather ----
MAXLAG <- 12
VARS <- c(temperature = "temperature, \u00b0C", rainfall = "rainfall, mm per week", humidity = "relative humidity, %")
cases <- read_parquet(file.path(root, "data", "processed", "division_weekly.parquet")) %>% transmute(division, week_start = as.Date(week_start), epi_year, admitted, population = as.numeric(population_2022))
weather <- read_parquet(file.path(root, "data", "parquet", "weather_daily.parquet")) %>% mutate(date = as.Date(date), week_start = date - as.POSIXlt(date)$wday) %>%
  group_by(division, week_start) %>% summarise(temperature = mean(temperature_2m_mean), rainfall = 7 * mean(precipitation_sum), humidity = mean(relative_humidity_2m_mean), days = n(), .groups = "drop") %>% filter(days >= 5)
panel <- weather %>% left_join(cases, by = c("division", "week_start")) %>% arrange(division, week_start) %>% group_by(division) %>%
  mutate(log_last_week = log1p(lag(admitted)), y = ifelse(is.na(log_last_week), NA, admitted)) %>% ungroup() %>%
  mutate(week = as.numeric(format(week_start + 3, "%j")) / 365.25, s1 = sin(2 * pi * week), c1 = cos(2 * pi * week), s2 = sin(4 * pi * week), c2 = cos(4 * pi * week), s3 = sin(6 * pi * week), c3 = cos(6 * pi * week))
used <- filter(panel, !is.na(y))
cat(nrow(used), "division-weeks in the models,", n_distinct(used$division), "divisions,", format(min(used$week_start), "%d %b %Y"), "to", format(max(used$week_start), "%d %b %Y"), "\n")
levels_of <- sapply(names(VARS), function(v) quantile(used[[v]], c(0.10, 0.50, 0.90)))
cat("\nWeather levels compared: a low week (10th percentile), a typical week (median) and a high week (90th percentile)\n")
save_table(data.frame(level = c("low (10%)", "typical (50%)", "high (90%)"), round(levels_of, 1)), "07_weather_levels")

# 2. Cross-bases: each weather variable gets a curve over its own values and a curve over the lag (0 to MAXLAG weeks) ----
# Knots: thirds of the distribution for temperature and humidity; the median and 90th percentile for rainfall, because a fifth of weeks are dry.
basis <- function(v, maxlag = MAXLAG) crossbasis(panel[[v]], lag = maxlag, group = panel$division,
  argvar = list(fun = "ns", knots = quantile(used[[v]], if (v == "rainfall") c(0.50, 0.90) else c(1, 2) / 3)), arglag = list(fun = "ns", knots = logknots(maxlag, 2)))

# 3. Three models, each adding one layer of control ----
# M1 weather only            : division differences and population, nothing else. Weather and the season are mixed together.
# M2 + season and year       : each division gets its own yearly cycle and its own level per year. Weather is compared with what is usual for that time of year.
# M3 + last week's admissions: also allows for the outbreak's own momentum, since dengue cases breed more cases. This is the main model.
SEASON <- "division * factor(epi_year) + division:(s1 + c1 + s2 + c2)"
CONTROLS <- c("M1 weather only" = "division", "M2 + season and year" = SEASON, "M3 + last week's admissions" = paste(SEASON, "+ log_last_week"))
MAIN <- names(CONTROLS)[3]
fit <- function(control, weather = c("temperature", "rainfall"), maxlag = MAXLAG) {
  cbs <- lapply(setNames(weather, weather), basis, maxlag = maxlag)
  f <- as.formula(paste("y ~", paste0("cb_", weather, collapse = " + "), "+", control, "+ offset(log(population))"), env = list2env(setNames(cbs, paste0("cb_", weather)), parent = globalenv()))
  list(model = MASS::glm.nb(f, data = panel, control = glm.control(maxit = 200)), cbs = cbs)
}
predict_cb <- function(fitted, v, at = levels_of[c("10%", "90%"), v]) { m <- fitted$model; i <- grep(paste0("cb_", v), names(coef(m)))
  crosspred(fitted$cbs[[v]], coef = coef(m)[i], vcov = vcov(m)[i, i], model.link = "log", cen = levels_of["50%", v], at = at, bylag = 1) }
effects <- function(fitted, label) bind_rows(lapply(names(fitted$cbs), function(v) { p <- predict_cb(fitted, v)
  data.frame(model = label, weather = v, week = c("low", "high"), level = unname(p$predvar), typical = unname(levels_of["50%", v]), rr = unname(p$allRRfit), lower = unname(p$allRRlow), upper = unname(p$allRRhigh)) }))
models <- lapply(CONTROLS, fit)
acf1 <- function(m) { d <- used %>% mutate(r = residuals(m, type = "deviance")) %>% group_by(division) %>% summarise(a = cor(r[-1], r[-n()])); mean(d$a) }
summary_table <- bind_rows(lapply(names(models), function(n) { m <- models[[n]]$model
  data.frame(model = n, observations = nobs(m), parameters = length(coef(m)), AIC = round(AIC(m)), theta = round(m$theta, 2), residual_autocorrelation = round(acf1(m), 2)) }))
cat("\nModel fit. Lower AIC is better. theta: larger means less extra spread. residual_autocorrelation: how much one week's unexplained part repeats the next week.\nNear 0 is needed for the intervals to be trusted; M1 and M2 are far from it, so their intervals are too narrow.\n")
save_table(summary_table, "07_model_summary")
findings <- c(findings, paste0("Residual autocorrelation: ", paste(sprintf("%s %.2f", summary_table$model, summary_table$residual_autocorrelation), collapse = ", "), " (intervals can be trusted only near 0)"))

# 4. Cumulative relative risk: a spell of 13 weeks at the low or high level against 13 typical weeks ----
# A 13-week cool or dry spell only happens in winter, so these contrasts lean on the model's season terms. Section 5 gives the single-week effects.
overall <- bind_rows(lapply(names(models), function(n) effects(models[[n]], n))) %>% mutate(across(c(rr, lower, upper), ~ signif(.x, 3)), clear = lower > 1 | upper < 1)
cat("\nCumulative relative risk over lags 0 to", MAXLAG, "weeks. rr = 0.5 means half the admissions, rr = 2 twice; clear = the 95% interval does not include 1.\n")
save_table(overall, "07_cumulative_rr")
main <- overall %>% filter(model == MAIN) %>% mutate(spell = c("temperature low" = "cool", "temperature high" = "hot", "rainfall low" = "dry", "rainfall high" = "wet")[paste(weather, week)])
headline <- paste0("Main model: ", if (any(main$clear)) paste(sprintf("admissions x%s after a %s spell", fmt(main$rr[main$clear]), main$spell[main$clear]), collapse = ", ") else "no clear effect of any spell",
  if (any(!main$clear) & any(main$clear)) paste0("; no clear effect of ", paste(main$spell[!main$clear], collapse = " or "), " spells") else "")
shown <- overall %>% mutate(model = factor(model, names(models)), weather = factor(weather, names(VARS)), week = factor(ifelse(week == "low", "low weeks (10th percentile)", "high weeks (90th percentile)"), c("low weeks (10th percentile)", "high weeks (90th percentile)")))
p <- ggplot(shown, aes(model, rr, colour = week)) + geom_hline(yintercept = 1, colour = MUTED, linewidth = 0.5) + geom_pointrange(aes(ymin = lower, ymax = upper), linewidth = 0.9, size = 0.6, position = position_dodge(width = 0.45)) +
  facet_wrap(~weather, labeller = as_labeller(c(temperature = "Temperature", rainfall = "Rainfall"))) + scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  scale_x_discrete(labels = c("M1\nweather only", "M2\n+ season\nand year", "M3\n+ last week's\nadmissions")) + scale_colour_manual(values = c(BLUE, ORANGE), name = NULL) +
  labs(x = NULL, y = "relative risk, log scale (1 = no effect)", title = headline,
       subtitle = sprintf("Admissions after %d weeks at the low or high level against %d typical weeks (lags 0 to %d added up), with 95%% intervals", MAXLAG + 1, MAXLAG + 1, MAXLAG))
save_plot(p, "07_cumulative_rr_models", 10, 4.8)
line <- function(n) { d <- filter(overall, model == n); paste(sprintf("%s %s %s (%s to %s)", d$weather, d$week, fmt(d$rr), fmt(d$lower), fmt(d$upper)), collapse = ", ") }
findings <- c(findings, paste0("Cumulative relative risk against typical weeks, ", names(models), ": ", sapply(names(models), line)))

# 5. When does the effect arrive? Relative risk at each lag for one low or one high week ----
# M2 shows the timing but its intervals are too narrow. M3's intervals can be trusted, but last week's admissions already carry
# the effect of earlier weather, so M3 pushes what is left towards the shortest lags. Read the two together.
by_lag <- bind_rows(lapply(names(models)[2:3], function(n) bind_rows(lapply(names(VARS)[1:2], function(v) { p <- predict_cb(models[[n]], v)
  bind_rows(lapply(1:2, function(k) data.frame(model = n, weather = v, week = c("low week", "high week")[k], lag_weeks = 0:MAXLAG, rr = unname(p$matRRfit[k, ]), lower = unname(p$matRRlow[k, ]), upper = unname(p$matRRhigh[k, ])))) })))) %>%
  mutate(across(c(rr, lower, upper), ~ round(.x, 3)), weather = factor(weather, names(VARS)), week = factor(week, c("low week", "high week")))
save_table(by_lag, "07_lag_response")
p <- ggplot(by_lag, aes(lag_weeks, rr, colour = week, fill = week)) + geom_hline(yintercept = 1, colour = MUTED, linewidth = 0.5) + geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.15, colour = NA) + geom_line(linewidth = 0.9) +
  facet_grid(model ~ weather, labeller = labeller(weather = c(temperature = "Temperature", rainfall = "Rainfall"))) + scale_x_continuous(breaks = seq(0, MAXLAG, 2)) +
  scale_colour_manual(values = c(BLUE, ORANGE), name = NULL) + scale_fill_manual(values = c(BLUE, ORANGE), name = NULL) +
  labs(x = "weeks after the weather", y = "relative risk (1 = no effect)", title = "Effect of a single low or high week on admissions, week by week afterwards",
       subtitle = "10th or 90th percentile week against a median week. M2 shows the timing (its bands are too narrow); M3 has honest bands but pulls effects to short lags")
save_plot(p, "07_lag_response", 10, 7)
strongest <- by_lag %>% group_by(model, weather, week) %>% slice_max(abs(log(rr)), n = 1, with_ties = FALSE) %>% ungroup()
findings <- c(findings, paste0("Lag with the strongest single-week effect, ", unique(strongest$model), ": ", sapply(unique(strongest$model), function(n) { d <- filter(strongest, model == n)
  paste(sprintf("%s %s %d weeks (%.2f, %.2f to %.2f)", d$weather, d$week, d$lag_weeks, d$rr, d$lower, d$upper), collapse = ", ") })))

# 6. Shape of the effect across the whole range of each weather variable (main model, cumulative over all lags) ----
curve <- bind_rows(lapply(names(VARS)[1:2], function(v) { grid <- seq(quantile(used[[v]], 0.02), quantile(used[[v]], 0.98), length.out = 60); p <- predict_cb(models[[MAIN]], v, at = grid)
  data.frame(weather = v, value = grid, rr = unname(p$allRRfit), lower = unname(p$allRRlow), upper = unname(p$allRRhigh)) })) %>% mutate(weather = factor(weather, names(VARS)))
save_table(curve %>% mutate(across(c(value, rr, lower, upper), ~ signif(.x, 3))) %>% filter(row_number() %% 6 == 1), "07_exposure_response")
p <- ggplot(curve, aes(value, rr)) + geom_hline(yintercept = 1, colour = MUTED, linewidth = 0.5) + geom_ribbon(aes(ymin = lower, ymax = upper), fill = BLUE, alpha = 0.15) + geom_line(colour = BLUE, linewidth = 0.9) +
  facet_wrap(~weather, scales = "free_x", labeller = as_labeller(VARS)) + scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = "cumulative relative risk, log scale", title = "Admissions against the level of each weather variable, compared with typical weeks",
       subtitle = sprintf("Model %s, effects added up over lags 0 to %d weeks. Each curve is 1 at the median of its variable", MAIN, MAXLAG))
save_plot(p, "07_exposure_response", 9, 4.4)

# 7. Do the main results hold with other reasonable choices? ----
one_wave <- sub("s1 + c1 + s2 + c2", "s1 + c1", CONTROLS[MAIN], fixed = TRUE); three_waves <- sub("s1 + c1 + s2 + c2", "s1 + c1 + s2 + c2 + s3 + c3", CONTROLS[MAIN], fixed = TRUE)
choices <- list("main model as fitted" = models[[MAIN]], "lags 0 to 8 weeks" = fit(CONTROLS[MAIN], maxlag = 8), "lags 0 to 16 weeks" = fit(CONTROLS[MAIN], maxlag = 16),
  "simpler season (one wave)" = fit(one_wave), "finer season (three waves)" = fit(three_waves),
  "humidity in place of rainfall" = fit(CONTROLS[MAIN], weather = c("temperature", "humidity")), "all three weather variables" = fit(CONTROLS[MAIN], weather = c("temperature", "rainfall", "humidity")))
sens <- bind_rows(lapply(names(choices), function(n) effects(choices[[n]], n) %>% mutate(AIC = round(AIC(choices[[n]]$model))))) %>% rename(choice = model)
sensitivity <- sens %>% mutate(text = sprintf("%s (%s to %s)", fmt(rr), fmt(lower), fmt(upper)), column = paste(weather, week)) %>% select(choice, AIC, column, text) %>% pivot_wider(names_from = column, values_from = text)
cat("\nSensitivity: cumulative relative risk against typical weeks under other choices (NA = variable not in that model).\nWith all three variables together, rainfall and humidity pull in opposite directions: they measure the same wet season, so the model cannot separate them.\n")
save_table(sensitivity, "07_sensitivity")
stable <- sens %>% filter(weather != "humidity") %>% group_by(weather, week) %>% summarise(same_direction = n_distinct(sign(log(rr))) == 1, clear_in = sum(lower > 1 | upper < 1), of = n(), lowest = min(rr), highest = max(rr), .groups = "drop")
findings <- c(findings, paste0("Across ", length(choices), " model choices: ", paste(sprintf("%s %s ranges %.2f to %.2f, %s, clear in %d of %d", stable$weather, stable$week, stable$lowest, stable$highest,
  ifelse(stable$same_direction, "same direction", "direction changes"), stable$clear_in, stable$of), collapse = "; ")))
firm <- stable$same_direction & stable$clear_in > stable$of / 2
findings <- c(findings, paste0("Holds across choices: ", if (any(firm)) paste(stable$weather[firm], stable$week[firm], collapse = ", ") else "nothing", ". Not firm: ", if (any(!firm)) paste(stable$weather[!firm], stable$week[!firm], collapse = ", ") else "nothing"))

# Findings ----
writeLines(findings, file.path(out, "07_findings.txt"))
cat("\nFINDINGS\n"); cat(paste0("- ", findings), sep = "\n")
