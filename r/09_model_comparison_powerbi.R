# 09_model_comparison_powerbi.R
# Part A: which forecasting model is best, and is the difference real or luck?
# Part B: every result of the project written as tidy tables for Power BI.
# Input : outputs/models/05_ml_forecasts.csv, outputs/models/08_statistical_forecasts.csv, and the result files of notebooks 02 to 05 and scripts 06 to 08
# Output: outputs/models/09_all_forecasts.csv, outputs/R/09_model_comparison/, outputs/powerbi/
# No model is fitted here. All models are compared on the same 2,912 forecasts (8 divisions, 1 to 4 weeks ahead, 2025 and 2026).

library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)

root <- "E:/Bangladesh Dengue Forecasting Project"
out <- file.path(root, "outputs", "R", "09_model_comparison")
pbi <- file.path(root, "outputs", "powerbi")
dir.create(out, recursive = TRUE, showWarnings = FALSE); dir.create(pbi, recursive = TRUE, showWarnings = FALSE)
options(width = 220)

INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"; GRID <- "#e1e0d9"; SURFACE <- "#fcfcfb"; EMPTY <- "#f0efec"
BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; AQUA <- "#1baf7a"; YELLOW <- "#eda100"; MAGENTA <- "#e87ba4"
MODELS <- c("XGBoost", "Random forest", "ARIMA with Fourier terms", "ETS", "Negative binomial", "Ensemble (median)", "Last value", "Same week last year")
COLOR <- setNames(c(ORANGE, AQUA, YELLOW, MAGENTA, BLUE, INK, INK2, MUTED), MODELS)
theme_set(theme_minimal(base_size = 11) + theme(
  plot.background = element_rect(fill = SURFACE, colour = NA), panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID, linewidth = 0.4),
  plot.title = element_text(face = "bold", size = 12, colour = INK), plot.subtitle = element_text(colour = INK2, size = 9.5), plot.title.position = "plot",
  axis.title = element_text(colour = INK2), axis.text = element_text(colour = INK2), strip.text = element_text(face = "bold", hjust = 0, colour = INK), legend.position = "top"))
save_plot <- function(p, name, w, h) { print(p); ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 200, bg = SURFACE) }
save_table <- function(d, name) { write.csv(d, file.path(out, paste0(name, ".csv")), row.names = FALSE); print(as.data.frame(d)); invisible(d) }
rounded <- function(d, digits = 1) mutate(d, across(where(is.double), ~ round(.x, digits)))
YEAR <- c(validation = "2025", test = "2026")
findings <- c()

# ============================== PART A: MODEL COMPARISON ==============================

# 1. All forecasts in one table, plus a simple ensemble ----
# Ensemble: for each forecast, the median of the five models. Its 80% range is the median of the four ranges available (the random forest gives none).
# It is defined here before any score is looked at, so it is not chosen to look good.
KEY <- c("division", "origin_week", "target_week", "horizon_weeks", "split", "actual")
members <- bind_rows(read.csv(file.path(root, "outputs", "models", "05_ml_forecasts.csv")), read.csv(file.path(root, "outputs", "models", "08_statistical_forecasts.csv"))) %>%
  mutate(origin_week = as.Date(origin_week), target_week = as.Date(target_week))
ensemble <- members %>% filter(model %in% MODELS[1:5]) %>% group_by(across(all_of(KEY))) %>%
  summarise(forecast = median(forecast), lower_80 = median(lower_80, na.rm = TRUE), upper_80 = median(upper_80, na.rm = TRUE), members = n(), .groups = "drop")
stopifnot(all(ensemble$members == 5), setequal(unique(members$model), MODELS[-6]))
forecasts <- bind_rows(members, ensemble %>% select(-members) %>% mutate(model = MODELS[6])) %>% mutate(model = factor(model, MODELS)) %>% arrange(model, division, origin_week, horizon_weeks)
write.csv(forecasts %>% mutate(across(c(forecast, lower_80, upper_80), ~ round(.x, 1))), file.path(root, "outputs", "models", "09_all_forecasts.csv"), row.names = FALSE)
# Weighted interval score: one number for the forecast and its range together. It adds the miss of the forecast, the width of the range, and a penalty when the actual value falls outside. Lower is better.
done <- forecasts %>% filter(split != "future") %>% mutate(split = factor(split, names(YEAR)), error = forecast - actual, abs_error = abs(error), inside = actual >= lower_80 & actual <= upper_80,
  wis = (0.5 * abs_error + 0.1 * ((upper_80 - lower_80) + 10 * pmax(lower_80 - actual, 0) + 10 * pmax(actual - upper_80, 0))) / 1.5)
cat(nrow(done) / length(MODELS), "forecasts per model,", length(MODELS), "models,", n_distinct(done$division), "divisions\n")

# 2. Scores by year and horizon ----
versus_last <- function(d, ...) d %>% group_by(...) %>% mutate(better_than_last_value_pct = 100 * (1 - mae / mae[model == "Last value"])) %>% ungroup()
scores <- done %>% group_by(split, model, horizon_weeks) %>% summarise(mae = mean(abs_error), bias = mean(error), inside_80_pct = 100 * mean(inside), wis = mean(wis), .groups = "drop") %>% versus_last(split, horizon_weeks)
overall <- done %>% group_by(split, model) %>% summarise(mae = mean(abs_error), bias = mean(error), inside_80_pct = 100 * mean(inside), wis = mean(wis), .groups = "drop") %>% versus_last(split) %>%
  group_by(split) %>% mutate(rank = rank(mae)) %>% ungroup()
cat("\nScores over all four horizons. mae: average miss in admissions per division and week. bias: negative = forecasts too low. inside_80_pct: should be about 80. wis: lower is better (NA = the model gives no range).\n")
save_table(rounded(overall), "09_scores_overall")
write.csv(rounded(scores), file.path(out, "09_scores_by_horizon.csv"), row.names = FALSE)
ranking <- overall %>% mutate(year = YEAR[as.character(split)]) %>% select(model, year, mae, rank, better_than_last_value_pct) %>% pivot_wider(names_from = year, values_from = c(mae, rank, better_than_last_value_pct)) %>%
  mutate(mean_of_years = (mae_2025 + mae_2026) / 2, beats_last_value_both_years = better_than_last_value_pct_2025 > 0 & better_than_last_value_pct_2026 > 0) %>% arrange(mean_of_years)
cat("\nRanking. A model is only shown to be useful if it beats the last value in both years.\n")
save_table(rounded(ranking), "09_ranking")
both <- as.character(ranking$model[ranking$beats_last_value_both_years & !ranking$model %in% MODELS[7:8]])
findings <- c(findings, paste0("Rank by error in 2025: ", paste(overall %>% filter(split == "validation") %>% arrange(mae) %>% transmute(t = sprintf("%s (%.1f)", model, mae)) %>% pull(), collapse = ", ")))
findings <- c(findings, paste0("Rank by error in 2026: ", paste(overall %>% filter(split == "test") %>% arrange(mae) %>% transmute(t = sprintf("%s (%.1f)", model, mae)) %>% pull(), collapse = ", ")))
findings <- c(findings, paste0("Beat the last value in both years: ", if (length(both)) paste(both, collapse = ", ") else "no model"))

p <- ggplot(filter(scores, model != "Same week last year"), aes(horizon_weeks, mae, colour = model)) + geom_line(aes(linewidth = model == MODELS[6])) + geom_point(size = 1.6) +
  facet_wrap(~split, labeller = as_labeller(c(validation = "2025", test = "2026"))) + scale_colour_manual(values = COLOR, name = NULL) + scale_linewidth_manual(values = c(0.8, 1.4), guide = "none") + expand_limits(y = 0) +
  labs(x = "weeks ahead", y = "mean absolute error, admissions", title = sprintf("Best in 2025: %s. Best in 2026: %s", overall$model[overall$split == "validation"][which.min(overall$mae[overall$split == "validation"])], overall$model[overall$split == "test"][which.min(overall$mae[overall$split == "test"])]),
       subtitle = "Admissions per division and week. The thick black line is the ensemble, the dark grey line repeats the latest week")
save_plot(p, "09_error_by_horizon", 11.5, 5)

grid <- scores %>% filter(!model %in% MODELS[7:8]) %>% mutate(model = factor(model, rev(MODELS[1:6])), label = sprintf("%+.0f", better_than_last_value_pct))
p <- ggplot(grid, aes(factor(horizon_weeks), model, fill = better_than_last_value_pct)) + geom_tile(colour = SURFACE, linewidth = 1.2) + geom_text(aes(label = label), colour = INK, size = 3.4) +
  facet_wrap(~split, labeller = as_labeller(c(validation = "2025", test = "2026"))) + scale_fill_gradient2(low = ORANGE, mid = EMPTY, high = BLUE, midpoint = 0, limits = c(-1, 1) * max(abs(grid$better_than_last_value_pct)), guide = "none") +
  labs(x = "weeks ahead", y = NULL, title = sprintf("Models that beat the last value in both years: %s", if (length(both)) paste(both, collapse = ", ") else "none"),
       subtitle = "Error against repeating the latest week, %. Blue: better. Orange: worse") + theme(panel.grid = element_blank())
save_plot(p, "09_skill_against_last_value", 10, 4.2)

# 3. Is the difference real? Diebold-Mariano tests on the weekly errors ----
# The test asks whether two models' errors differ by more than week-to-week noise. Small p: the difference is unlikely to be luck.
# Errors are averaged over the eight divisions each week, and the test allows for errors of overlapping forecasts being related.
dm <- function(d, h) { n <- length(d); g <- sapply(0:(h - 1), function(k) sum((d[(k + 1):n] - mean(d)) * (d[1:(n - k)] - mean(d))) / n)
  t <- mean(d) / sqrt((g[1] + 2 * sum((1 - seq_len(h - 1) / h) * g[-1])) / n) * sqrt((n + 1 - 2 * h + h * (h - 1) / n) / n)
  data.frame(weeks = n, mean_difference = mean(d), t = t, p = 2 * pt(-abs(t), n - 1)) }
by_target <- done %>% group_by(split, model, horizon_weeks, week = target_week) %>% summarise(loss = mean(abs_error), .groups = "drop")
by_origin <- done %>% group_by(split, model, week = origin_week) %>% summarise(loss = mean(abs_error), .groups = "drop") %>% mutate(horizon_weeks = 0L)
dm_pair <- function(a, b) bind_rows(by_target, by_origin) %>% filter(model %in% c(a, b)) %>% mutate(model = ifelse(model == a, "a", "b")) %>% pivot_wider(names_from = model, values_from = loss) %>% arrange(split, horizon_weeks, week) %>%
  group_by(split, horizon_weeks) %>% group_modify(~ dm(.x$a - .x$b, max(.y$horizon_weeks, 1) + 3 * (.y$horizon_weeks == 0))) %>% ungroup() %>%
  mutate(model = a, against = b, horizon = ifelse(horizon_weeks == 0, "all", as.character(horizon_weeks)), verdict = ifelse(p >= 0.05, "no clear difference", ifelse(mean_difference < 0, paste(a, "better"), paste(b, "better"))))
tests <- bind_rows(lapply(MODELS[1:6], dm_pair, b = "Last value"), dm_pair("XGBoost", "ARIMA with Fourier terms"), dm_pair("Ensemble (median)", "XGBoost"), dm_pair("Ensemble (median)", "ARIMA with Fourier terms")) %>%
  select(split, model, against, horizon, weeks, mean_difference, t, p, verdict) %>% mutate(mean_difference = round(mean_difference, 1), t = round(t, 2), p = signif(p, 2))
cat("\nDiebold-Mariano tests over all horizons (the full table by horizon is saved). mean_difference: negative = the first model has the smaller error.\nMany tests are run here, so a single p just under 0.05 is weak evidence. A result that holds in both years is worth more.\n")
print(as.data.frame(filter(tests, horizon == "all")))
write.csv(tests, file.path(out, "09_dm_tests.csv"), row.names = FALSE)
clear <- function(s) { d <- filter(tests, horizon == "all", split == s, against == "Last value"); w <- d$model[d$p < 0.05 & d$mean_difference < 0]; l <- d$model[d$p < 0.05 & d$mean_difference > 0]
  sprintf("%s: clearly better than the last value: %s; clearly worse: %s", YEAR[s], if (length(w)) paste(w, collapse = ", ") else "none", if (length(l)) paste(l, collapse = ", ") else "none") }
findings <- c(findings, paste0("Diebold-Mariano, all horizons. ", clear("validation"), ". ", clear("test")))
proven <- tests %>% filter(horizon == "all", against == "Last value") %>% group_by(model) %>% summarise(both = all(p < 0.05 & mean_difference < 0)) %>% filter(both) %>% pull(model)
findings <- c(findings, paste0("Clearly better than the last value in both years: ", if (length(proven)) paste(proven, collapse = ", ") else "no model"))
head_to_head <- filter(tests, horizon == "all", against != "Last value")
findings <- c(findings, paste0("Head to head: ", paste(sprintf("%s against %s in %s: %s (p = %s)", head_to_head$model, head_to_head$against, YEAR[as.character(head_to_head$split)], head_to_head$verdict, head_to_head$p), collapse = "; ")))

# 4. Ranges: coverage and weighted interval score ----
ranges <- scores %>% filter(!is.na(wis))
p <- ggplot(ranges, aes(horizon_weeks, inside_80_pct, colour = model)) + geom_hline(yintercept = 80, colour = MUTED, linewidth = 0.5) + geom_line(linewidth = 0.8) + geom_point(size = 1.6) +
  facet_wrap(~split, labeller = as_labeller(c(validation = "2025", test = "2026"))) + scale_colour_manual(values = COLOR, name = NULL) + scale_y_continuous(limits = c(50, 100)) +
  labs(x = "weeks ahead", y = "actual values inside the 80% range, %", title = sprintf("Share of actual values inside the 80%% range: %.0f%% to %.0f%% across models, years and horizons", min(ranges$inside_80_pct), max(ranges$inside_80_pct)),
       subtitle = "The grey line is the 80% an honest range should reach. Below it the range is too narrow, above it wider than needed")
save_plot(p, "09_range_coverage", 10, 4.4)
wis_best <- overall %>% filter(!is.na(wis)) %>% group_by(split) %>% slice_min(wis, n = 1) %>% ungroup()
findings <- c(findings, paste0("Lowest weighted interval score: ", paste(sprintf("%s: %s (%.1f)", YEAR[as.character(wis_best$split)], wis_best$model, wis_best$wis), collapse = ", ")))
findings <- c(findings, paste0("Share inside the 80% range, all horizons: ", paste(sapply(names(YEAR), function(s) { d <- filter(overall, split == s, !is.na(inside_80_pct)); sprintf("%s: %s", YEAR[s], paste(sprintf("%s %.0f%%", d$model, d$inside_80_pct), collapse = ", ")) }), collapse = "; ")))

# 5. Did the models see the peak coming? 2025 only, the one complete season in the forecast period ----
# For each division: the week with the highest forecast against the week with the highest actual value, and the forecast peak size against the actual one.
peaks <- done %>% filter(split == "validation") %>% group_by(model, horizon_weeks, division) %>% summarise(weeks_late = as.numeric(target_week[which.max(forecast)] - target_week[which.max(actual)]) / 7, size_ratio = max(forecast) / max(actual), .groups = "drop")
peak_summary <- peaks %>% group_by(model, horizon_weeks) %>% summarise(median_weeks_late = median(weeks_late), mean_weeks_off = mean(abs(weeks_late)), median_size_ratio = median(size_ratio), .groups = "drop")
cat("\nPeak timing and size in 2025. median_weeks_late: positive = the forecast peak came after the real one. median_size_ratio: 1 = right size, below 1 = peak forecast too low.\n")
save_table(rounded(peak_summary, 2) %>% filter(horizon_weeks %in% c(1, 4)), "09_peak_error")
write.csv(rounded(peaks, 2), file.path(out, "09_peak_error_by_division.csv"), row.names = FALSE)
four <- filter(peak_summary, horizon_weeks == 4, !model %in% MODELS[7:8])
findings <- c(findings, paste0("2025 peak, four weeks ahead (median weeks late, size against actual): ", paste(sprintf("%s %+.0f weeks, x%.2f", four$model, four$median_weeks_late, four$median_size_ratio), collapse = "; ")))

# 6. The next four weeks, every model ----
ahead <- forecasts %>% filter(split == "future") %>% group_by(model, target_week) %>% summarise(forecast = round(sum(forecast)), .groups = "drop")
cat("\nNational forecast for the four weeks after the data ends (division forecasts added up)\n")
save_table(ahead %>% mutate(target_week = format(target_week, "%d %b")) %>% pivot_wider(names_from = target_week, values_from = forecast), "09_next_four_weeks")
spread <- ahead %>% filter(!model %in% MODELS[6:8]) %>% group_by(target_week) %>% summarise(low = min(forecast), high = max(forecast))
findings <- c(findings, paste0("Next four weeks, national, lowest to highest of the five models: ", paste(sprintf("%s: %s to %s", format(spread$target_week, "%d %b"), trimws(format(spread$low, big.mark = ",")), trimws(format(spread$high, big.mark = ","))), collapse = "; ")))

writeLines(findings, file.path(out, "09_findings.txt"))
cat("\nFINDINGS\n"); cat(paste0("- ", findings), sep = "\n")

# ============================== PART B: POWER BI EXPORT ==============================
# Tables: dim_ (lists to slice by), fact_ (weekly data and forecasts), stat_ (results of the analysis), model_ (forecast evaluation), glossary.
# Power BI only displays these numbers. Nothing is recalculated there.

dictionary <- list(); relations <- list(); tables <- list()
export <- function(name, d, description, source) { d <- as.data.frame(d); write.csv(d, file.path(pbi, paste0(name, ".csv")), row.names = FALSE, na = "")
  tables[[name]] <<- d; dictionary[[name]] <<- data.frame(table = name, rows = nrow(d), columns = paste(names(d), collapse = ", "), description = description, source = source) }
relate <- function(from, column, to, to_column = column) relations[[length(relations) + 1]] <<- data.frame(from_table = from, from_column = column, to_table = to, to_column = to_column, cardinality = "many to one", cross_filter = "single")
tab <- function(...) read.csv(file.path(root, "outputs", ...), check.names = FALSE)
longer <- function(d, id, names_to, values_to, pattern) d %>% pivot_longer(-all_of(id), names_to = names_to, values_to = values_to) %>% mutate(!!names_to := sub(pattern, "", .data[[names_to]]))

dw <- read_parquet(file.path(root, "data", "processed", "division_weekly.parquet")) %>% mutate(week_start = as.Date(week_start))
nw <- read_parquet(file.path(root, "data", "processed", "national_weekly.parquet")) %>% mutate(week_start = as.Date(week_start))
age <- read_parquet(file.path(root, "data", "processed", "age_sex.parquet"))
place <- read_parquet(file.path(root, "data", "parquet", "weather_daily.parquet")) %>% distinct(division, lat, lon)
LAST <- max(nw$week_start)

# dimensions
divisions <- dw %>% group_by(division) %>% summarise(population_2022 = as.numeric(first(population_2022)), admitted_total = sum(admitted)) %>% arrange(desc(admitted_total)) %>%
  mutate(division_sort = row_number(), population_share_pct = round(100 * population_2022 / sum(population_2022), 1)) %>% left_join(place, by = "division") %>% select(division, division_sort, population_2022, population_share_pct, latitude = lat, longitude = lon)
export("dim_division", divisions, "The eight divisions, ordered by total admissions, with 2022 census population and the weather point used", "BBS census 2022, notebook 01")
export("dim_area", bind_rows(data.frame(area = "Bangladesh", area_type = "country", area_sort = 0L), data.frame(area = divisions$division, area_type = "division", area_sort = divisions$division_sort)), "Bangladesh plus the eight divisions, for results reported at both levels", "script 06")
weeks <- nw %>% group_by(epi_year) %>% mutate(epi_week = row_number()) %>% ungroup() %>% select(week_start, year = epi_year, epi_week, split, complete_week)
weeks <- bind_rows(weeks, data.frame(week_start = LAST + 7 * 1:4, year = max(weeks$year), epi_week = max(weeks$epi_week[weeks$year == max(weeks$year)]) + 1:4, split = "future", complete_week = NA)) %>%
  mutate(month_number = as.integer(format(week_start + 4, "%m")), month_name = month.abb[month_number], week_label = sprintf("%d W%02d", year, epi_week), is_latest_week = week_start == LAST)
export("dim_week", weeks, "One row per Sunday-to-Saturday week, including the four forecast weeks after the data ends. Month is the month of the week's Thursday", "notebook 02")
years <- nw %>% group_by(year = epi_year) %>% summarise(weeks = n(), first_week = min(week_start), last_week = max(week_start)) %>% mutate(is_complete = weeks == 52, year_label = ifelse(is_complete, as.character(year), sprintf("%d (to %s)", year, format(last_week, "%d %b"))))
export("dim_year", years, "Epidemiological years. The latest year is incomplete", "notebook 02")
export("dim_model", data.frame(model = MODELS, model_sort = seq_along(MODELS), family = c("Machine learning", "Machine learning", "Statistical", "Statistical", "Statistical", "Ensemble", "No model", "No model"),
  gives_range = c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE), built_in = c("notebook 05", "notebook 05", "script 08", "script 08", "script 08", "script 09", "notebook 05", "notebook 05"),
  description = c("Gradient boosted trees on all divisions together, predicts the change from the latest week", "Random forest on all divisions together, predicts the level", "One ARIMA per division with two yearly waves, order fixed on 2023 to 2024",
    "Exponential smoothing per division, chosen automatically every week, no seasonal part", "One negative binomial regression for all divisions from the last two weeks and the time of year", "Median of the five models for each forecast",
    "The forecast is the latest known week", "The forecast is the same week one year earlier")), "The forecasting models and the two no-model forecasts", "notebook 05, scripts 08 and 09")
export("dim_horizon", data.frame(horizon_weeks = 1:4, horizon_label = c("1 week ahead", "2 weeks ahead", "3 weeks ahead", "4 weeks ahead")), "Forecast horizons", "notebook 05")
export("dim_split", data.frame(split = c("train", "validation", "test", "future"), split_label = c("Training years 2023 to 2024", "Validation year 2025", "Test year 2026", "Next four weeks"), split_sort = 1:4), "How the weeks are used in forecasting", "notebook 02")
BANDS <- c("0-5", "06-10", "11-15", "16-20", "21-25", "26-30", "31-35", "36-40", "41-45", "46-50", "51-55", "56-60", "61-65", "66-70", "71-75", "76-80", "80+", "unknown")
export("dim_age_group", data.frame(age_group = BANDS, age_sort = seq_along(BANDS), age_band = c(rep(c("0-15", "16-30", "31-45", "46-60"), each = 3), rep("61+", 5), "unknown")), "Five-year age groups of the DGHS charts and the wider bands used for death rates", "notebook 02")
export("dim_weather", data.frame(weather = c("temperature", "rainfall", "humidity", "dew_point"), weather_label = c("Temperature", "Rainfall", "Relative humidity", "Dew point"), unit = c("degrees C, weekly mean", "mm per week", "%, weekly mean", "degrees C, weekly mean")), "Weather variables", "Open-Meteo, notebook 01")

# facts
export("fact_division_week", dw %>% transmute(week_start, division, admitted, admitted_per_100k = round(incidence_per_100k, 3), adjusted = repaired, admitted_dashboard, rainfall_mm = round(rain_mm, 1), temperature = round(temp_mean, 2), humidity = round(humidity, 1), dew_point = round(dew_point, 2)),
  "Weekly admissions per division with the weather of the same week. adjusted = value changed in notebook 02 to agree with national totals", "notebook 02")
export("fact_national_week", nw %>% transmute(week_start, admitted, deaths, days_reported), "Weekly national admissions and deaths from the daily series", "notebook 02")
export("fact_age_sex", age %>% transmute(year, measure, sex, age_group, people = count), "Admissions and deaths by age group and sex per year. Use for shares and rates, not totals", "notebook 02")
export("fact_forecasts", done %>% transmute(model, division, origin_week, target_week, horizon_weeks, split, actual, forecast = round(forecast, 1), lower_80 = round(lower_80, 1), upper_80 = round(upper_80, 1), error = round(error, 1), abs_error = round(abs_error, 1), inside_80 = inside),
  "Every forecast of every model for 2025 and 2026 with what happened. origin_week = week the forecast was made, target_week = week it is for", "notebook 05, scripts 08 and 09")
export("fact_next_four_weeks", forecasts %>% filter(split == "future") %>% transmute(model, division, origin_week, target_week, horizon_weeks, forecast = round(forecast), lower_80 = round(lower_80), upper_80 = round(upper_80)),
  "Forecasts made in the latest week of data for the four weeks after it", "notebook 05, scripts 08 and 09")

# results: burden, people, season
export("stat_yearly_burden", tab("sql_results", "q02_yearly_burden.csv"), "Admissions, deaths, death rate and peak per year", "notebook 03 q02")
export("stat_same_week_comparison", tab("sql_results", "q03_same_week_comparison.csv"), "Each year up to the same week as the latest year", "notebook 03 q03")
export("stat_monthly_pattern", tab("sql_results", "q04_monthly_pattern.csv") %>% pivot_longer(-month, names_to = c("year", ".value"), names_pattern = "(\\d+)_(.*)", names_transform = list(year = as.integer)) %>% mutate(month_name = month.abb[month]), "Admissions per month and the month's share of its year", "notebook 03 q04")
export("stat_weekday_pattern", tab("sql_results", "q09_weekday_pattern.csv") %>% longer(c("weekday_number", "weekday"), "year", "reporting_index", "_index") %>% mutate(year = as.integer(year)), "Admissions reported per weekday, 100 = the average day", "notebook 03 q09")
export("stat_division_burden", tab("sql_results", "q06_division_burden.csv"), "Admissions, share and rate per division and year", "notebook 03 q06")
export("stat_division_peak", tab("sql_results", "q07_division_peak_timing.csv"), "Peak week and size per division and year", "notebook 03 q07")
export("stat_age_fatality", tab("sql_results", "q08_age_sex_fatality.csv"), "Admissions, deaths and deaths per 100 admissions by age band and year. The 2025 deaths by age are unreliable in the source", "notebook 03 q08")
export("stat_female_share", tab("tables", "04_female_share.csv") %>% pivot_longer(-year, names_to = "measure", values_to = "female_pct"), "Women's share of admissions and of deaths per year", "notebook 04")
export("stat_data_coverage", tab("sql_results", "q01_data_coverage.csv"), "Weeks, missing report days and adjusted division-weeks per year", "notebook 03 q01")
export("stat_reconciliation", tab("tables", "02_reconciliation_yearly.csv"), "Daily series against the dashboard's own yearly totals", "notebook 02")
export("stat_season_timing", tab("R", "06_seasonality", "06_season_timing.csv") %>% rename(year = epi_year), "Season onset, peak, end and length per area and year, by a fixed rate threshold", "script 06")
export("stat_cumulative_timing", tab("R", "06_seasonality", "06_cumulative_timing.csv") %>% rename(year = epi_year), "Weeks by which 10%, 50% and 90% of the year's admissions had arrived", "script 06")
export("stat_stl_strength", tab("R", "06_seasonality", "06_stl_strength.csv"), "Strength of the yearly cycle and of the trend per area", "script 06")
export("stat_onset_sensitivity", tab("R", "06_seasonality", "06_onset_sensitivity.csv") %>% longer("threshold", "year", "onset_week", "onset_week_") %>% mutate(year = as.integer(year)), "National onset week at three thresholds", "script 06")

# results: weather
export("stat_weather_correlation", tab("tables", "04_weather_lag_correlation.csv"), "Correlation of admissions with weather 0 to 16 weeks earlier, as observed and with the yearly cycle removed", "notebook 04")
export("stat_weather_levels", tab("R", "07_weather_dlnm", "07_weather_levels.csv") %>% pivot_longer(-level, names_to = "weather", values_to = "value"), "The low, typical and high weather weeks compared in the weather model", "script 07")
export("stat_weather_models", tab("R", "07_weather_dlnm", "07_model_summary.csv"), "Fit of the three weather models", "script 07")
export("stat_weather_rr", tab("R", "07_weather_dlnm", "07_cumulative_rr.csv"), "Relative risk of 13 low or high weeks against 13 typical weeks, per model. M3 is the main model", "script 07")
export("stat_weather_lag", tab("R", "07_weather_dlnm", "07_lag_response.csv"), "Relative risk at each lag after one low or high week", "script 07")
export("stat_weather_curve", tab("R", "07_weather_dlnm", "07_exposure_response.csv"), "Cumulative relative risk across the range of each weather variable, main model", "script 07")
export("stat_weather_sensitivity", tab("R", "07_weather_dlnm", "07_sensitivity.csv"), "Main weather results under other model choices", "script 07")

# forecast evaluation
export("model_scores", rounded(scores), "Error, bias, range coverage and weighted interval score per model, year and horizon", "script 09")
export("model_scores_overall", rounded(overall), "The same over all four horizons, with the rank within each year", "script 09")
export("model_ranking", rounded(ranking), "Both years side by side per model", "script 09")
export("model_scores_division", done %>% group_by(split, model, division) %>% summarise(mae = mean(abs_error), bias = mean(error), mean_admitted = mean(actual), .groups = "drop") %>% versus_last(split, division) %>% rounded(), "Error per model, year and division", "script 09")
export("model_dm_tests", tests, "Diebold-Mariano tests of each model against the last value and of the leading models against each other", "script 09")
export("model_peak_error", rounded(peak_summary, 2), "How late and how large the forecast 2025 peak was against the real one", "script 09")
export("model_shap", tab("tables", "05_shap_importance.csv") %>% rename(feature_group = 1) %>% longer("feature_group", "horizon_weeks", "share_pct", "^$") %>% mutate(horizon_weeks = as.integer(horizon_weeks)), "Share of SHAP contribution per feature group and horizon, XGBoost", "notebook 05")
export("model_feature_check", tab("tables", "05_feature_check.csv") %>% setNames(c("model", "chosen_features", "mae_2025_chosen", "mae_2025_lags_and_season", "gain_2025_pct", "mae_2026_chosen", "mae_2026_lags_and_season", "gain_2026_pct")), "Gain from the weather features in 2025 and in 2026", "notebook 05")
export("model_tuning", tab("tables", "05_tuning.csv") %>% setNames(c("model", "predicts", "features", "settings", paste0("mae_", 1:4, "w"), "mae_mean")), "Every candidate tried on 2025 for the two machine learning models", "notebook 05")
export("model_arima_orders", tab("R", "08_statistical_forecasts", "08_arima_orders.csv"), "ARIMA order per division and the residual check", "script 08")

# findings and glossary
finding_files <- c("notebook 04" = file.path("tables", "04_findings.txt"), "notebook 05" = file.path("tables", "05_findings.txt"), "script 06" = file.path("R", "06_seasonality", "06_findings.txt"), "script 07" = file.path("R", "07_weather_dlnm", "07_findings.txt"), "script 08" = file.path("R", "08_statistical_forecasts", "08_findings.txt"))
all_findings <- bind_rows(lapply(names(finding_files), function(s) { f <- sub("^- ", "", readLines(file.path(root, "outputs", finding_files[[s]]), warn = FALSE)); data.frame(source = s, finding_number = seq_along(f), finding = f) }), data.frame(source = "script 09", finding_number = seq_along(findings), finding = findings))
export("stat_findings", all_findings, "The findings printed by each notebook and script, word for word", "notebooks 04 to 05, scripts 06 to 09")
glossary <- tribble(~term, ~meaning, ~how_calculated, ~how_to_read, ~source,
  "Admissions", "People admitted to hospital with dengue in a week", "DGHS daily counts added up over Sunday to Saturday", "The main measure of burden. It counts hospital cases only, not all infections", "notebook 02",
  "Admissions per 100,000", "Admissions for every 100,000 people living in the area", "Admissions divided by the 2022 census population, times 100,000", "Lets divisions of different size be compared fairly", "notebook 02",
  "Deaths per 100 admissions", "How many admitted patients died, per 100", "Deaths divided by admissions, times 100", "A death rate among hospital cases, not among all infections", "notebook 03",
  "Epi week", "Week number inside the epidemiological year", "Weeks run Sunday to Saturday and belong to the year of their Thursday", "Week 1 is the first week of January, week 52 the last of December", "notebook 02",
  "Adjusted week", "A division-week whose value was corrected", "Division values rescaled to agree with the national total, or rebuilt from press releases in 2023", "An estimate, not a raw report. Marked in the weekly table", "notebook 02",
  "Season onset", "The week the dengue season starts", "First of three weeks in a row at or above 1,000 admissions nationally, or the same rate per person in a division", "Depends on the threshold. Only 2024 is firmly later than the other years", "script 06",
  "Middle of the season", "The week by which half of the year's admissions had arrived", "Admissions added up through the year until they reach 50% of the year's total", "A timing measure that needs no threshold. Complete years only", "script 06",
  "Seasonal strength", "How much of the series is explained by the yearly cycle", "From an STL decomposition: 1 minus remainder variance over seasonal plus remainder variance", "0 = no yearly cycle, 1 = the series is all cycle", "script 06",
  "Relative risk", "How many times the admissions, against typical weather", "Negative binomial model with weather effects spread over lags of 0 to 12 weeks", "1 = no effect, 0.5 = half, 2 = double. Clear only if the interval does not include 1", "script 07",
  "Lag", "Weeks between the weather and the admissions it affects", "Estimated by the weather model for each week from 0 to 12", "The delay between a weather change and its effect on hospital cases", "script 07",
  "Origin week", "The week in which a forecast is made", "Each forecast uses only data up to and including this week", "Forecasts for the same target week made in different origin weeks differ", "notebook 05",
  "Horizon", "How far ahead a forecast looks", "Target week minus origin week, 1 to 4 weeks", "Errors grow with the horizon", "notebook 05",
  "Validation and test year", "The two years the forecasts are scored on", "2025 was used to choose features and settings of the machine learning models, 2026 was kept untouched", "2026 is the fair score for the machine learning models. Both years are fair for the statistical models", "notebooks 02 and 05",
  "Mean absolute error", "The average miss of a forecast, in admissions", "Average of the absolute difference between forecast and actual value, per division and week", "Lower is better. Large divisions weigh more because their numbers are larger", "notebook 05",
  "Bias", "Whether forecasts are too high or too low on average", "Average of forecast minus actual", "Negative = too low, the costly direction for a hospital", "notebook 05",
  "Better than last value", "How much smaller the error is than that of repeating the latest week", "1 minus the model's error over the last value's error, in %", "Above 0 the model adds something. Below 0 it is worse than no model", "notebook 05",
  "80% range", "The range a model expects the value to fall in 8 times out of 10", "The 10th and 90th percentile of the model's forecast distribution", "Honest if about 80% of actual values fall inside it", "notebook 05",
  "Weighted interval score", "One score for the forecast and its range together", "Half the absolute error plus a tenth of the range width and of ten times any miss outside the range, divided by 1.5", "Lower is better. Rewards ranges that are narrow but still contain the value", "script 09",
  "Diebold-Mariano test", "A test of whether two models' errors really differ", "Compares the weekly errors of two models, allowing for neighbouring weeks being related", "p below 0.05: the difference is unlikely to be luck", "script 09",
  "Ensemble", "A combined forecast", "The median of the five models' forecasts for each division, week and horizon", "Usually more stable than any single model", "script 09",
  "SHAP share", "How much a group of features drives the forecast", "Average absolute SHAP contribution of the group over the total, per horizon", "Shows what the model relies on, not what causes dengue", "notebook 05")
export("glossary", glossary, "What each measure means, how it is calculated and how to read it", "all")

# relationships (many to one, single direction), each checked: every key on the many side must exist on the one side
for (t in c("fact_division_week", "fact_forecasts", "fact_next_four_weeks", "stat_division_burden", "stat_division_peak", "model_scores_division", "model_arima_orders")) relate(t, "division", "dim_division")
for (t in c("stat_season_timing", "stat_cumulative_timing", "stat_stl_strength")) relate(t, "area", "dim_area")
relate("fact_division_week", "week_start", "dim_week"); relate("fact_national_week", "week_start", "dim_week"); relate("fact_forecasts", "target_week", "dim_week", "week_start"); relate("fact_next_four_weeks", "target_week", "dim_week", "week_start")
for (t in c("dim_week", "fact_age_sex", "stat_yearly_burden", "stat_same_week_comparison", "stat_monthly_pattern", "stat_weekday_pattern", "stat_division_burden", "stat_division_peak", "stat_age_fatality", "stat_female_share", "stat_data_coverage", "stat_reconciliation", "stat_season_timing", "stat_cumulative_timing", "stat_onset_sensitivity")) relate(t, "year", "dim_year")
for (t in c("fact_forecasts", "fact_next_four_weeks", "model_scores", "model_scores_overall", "model_ranking", "model_scores_division", "model_dm_tests", "model_peak_error", "model_feature_check", "model_tuning")) relate(t, "model", "dim_model")
for (t in c("fact_forecasts", "fact_next_four_weeks", "model_scores", "model_peak_error", "model_shap")) relate(t, "horizon_weeks", "dim_horizon")
for (t in c("fact_forecasts", "model_scores", "model_scores_overall", "model_scores_division", "model_dm_tests")) relate(t, "split", "dim_split")
relate("fact_age_sex", "age_group", "dim_age_group")
for (t in c("stat_weather_correlation", "stat_weather_levels", "stat_weather_rr", "stat_weather_lag", "stat_weather_curve")) relate(t, "weather", "dim_weather")
relations <- bind_rows(relations)
for (i in seq_len(nrow(relations))) { r <- relations[i, ]; from <- tables[[r$from_table]][[r$from_column]]; to <- tables[[r$to_table]][[r$to_column]]
  if (is.null(from) || is.null(to)) stop("missing column in relationship: ", r$from_table, "[", r$from_column, "] to ", r$to_table, "[", r$to_column, "]")
  if (anyDuplicated(to)) stop("key is not unique: ", r$to_table, "[", r$to_column, "]")
  lost <- setdiff(as.character(from[!is.na(from)]), as.character(to)); if (length(lost)) stop(r$from_table, "[", r$from_column, "] has values missing from ", r$to_table, ": ", paste(head(lost, 5), collapse = ", ")) }
write.csv(relations, file.path(pbi, "_relationships.csv"), row.names = FALSE)
write.csv(bind_rows(dictionary), file.path(pbi, "_table_dictionary.csv"), row.names = FALSE)
cat("\nPower BI export:", length(tables), "tables and", nrow(relations), "relationships written to outputs/powerbi, every relationship checked\n")
print(bind_rows(dictionary)[, c("table", "rows")], row.names = FALSE)
