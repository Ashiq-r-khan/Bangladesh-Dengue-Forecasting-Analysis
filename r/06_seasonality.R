# 06_seasonality.R
# When does the dengue season start, peak and end, and does that differ by year and division?
# Input : data/processed/national_weekly.parquet, division_weekly.parquet
# Output: printed in the console and Plots pane, saved in outputs/R/06_seasonality/
# All four years are described. 2026 is still running, so it has an onset but no end yet.
# With three complete seasons, changes between years are described, not tested.

library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)

root <- "E:/Bangladesh Dengue Forecasting Project"
out <- file.path(root, "outputs", "R", "06_seasonality")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
options(width = 220)

INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"; GRID <- "#e1e0d9"; SURFACE <- "#fcfcfb"
BLUE <- "#2a78d6"; DARK <- "#0d366b"
YEAR_COLOR <- c("2023" = "#86b6ef", "2024" = "#3987e5", "2025" = "#1c5cab", "2026" = "#0d366b")
theme_set(theme_minimal(base_size = 11) + theme(
  plot.background = element_rect(fill = SURFACE, colour = NA), panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID, linewidth = 0.4),
  plot.title = element_text(face = "bold", size = 12, colour = INK), plot.subtitle = element_text(colour = INK2, size = 9.5), plot.title.position = "plot",
  axis.title = element_text(colour = INK2), axis.text = element_text(colour = INK2), strip.text = element_text(face = "bold", hjust = 0, colour = INK), legend.position = "top"))
save_plot <- function(p, name, w, h) { print(p); ggsave(file.path(out, paste0(name, ".png")), p, width = w, height = h, dpi = 200, bg = SURFACE) }
save_table <- function(d, name) { write.csv(d, file.path(out, paste0(name, ".csv")), row.names = FALSE); print(as.data.frame(d)); invisible(d) }
num <- function(x) trimws(format(x, big.mark = ","))
findings <- c()

# 1. Data: one table of weekly admissions for Bangladesh and each division ----
nw <- read_parquet(file.path(root, "data", "processed", "national_weekly.parquet")) %>% mutate(week_start = as.Date(week_start))
dw <- read_parquet(file.path(root, "data", "processed", "division_weekly.parquet")) %>% mutate(week_start = as.Date(week_start), population_2022 = as.numeric(population_2022))
pop <- distinct(dw, division, population_2022)
weeks <- bind_rows(
  transmute(nw, area = "Bangladesh", week_start, epi_year, admitted, population = sum(pop$population_2022)),
  transmute(dw, area = division, week_start, epi_year, admitted, population = population_2022)) %>%
  group_by(area, epi_year) %>% arrange(week_start, .by_group = TRUE) %>% mutate(epi_week = row_number()) %>% ungroup()
AREAS <- c("Bangladesh", dw %>% group_by(division) %>% summarise(n = sum(admitted)) %>% arrange(desc(n)) %>% pull(division))
weeks <- mutate(weeks, area = factor(area, AREAS))
LAST <- max(weeks$week_start)
COMPLETE <- weeks %>% count(area, epi_year) %>% filter(n == 52) %>% distinct(epi_year) %>% pull()
cat(n_distinct(weeks$week_start), "weeks,", length(AREAS) - 1, "divisions, latest week", format(LAST, "%d %b %Y"), "; complete years:", COMPLETE, "\n")

# 2. STL: split each series into trend, yearly season and remainder (log scale) ----
decompose <- function(d, ...) {
  parts <- stl(ts(log1p(d$admitted), frequency = 52), s.window = "periodic", robust = TRUE)$time.series
  tibble(week_start = d$week_start, epi_week = d$epi_week, admitted = d$admitted, trend = as.numeric(parts[, "trend"]), seasonal = as.numeric(parts[, "seasonal"]), remainder = as.numeric(parts[, "remainder"]))
}
stl_all <- weeks %>% arrange(area, week_start) %>% group_by(area) %>% group_modify(decompose) %>% ungroup()
strength <- stl_all %>% group_by(area) %>% summarise(
  seasonal_strength = round(max(0, 1 - var(remainder) / var(seasonal + remainder)), 2),
  trend_strength = round(max(0, 1 - var(remainder) / var(trend + remainder)), 2),
  peak_to_low_ratio = signif(exp(max(seasonal) - min(seasonal)), 2),
  seasonal_peak_week = epi_week[which.max(seasonal)], seasonal_low_week = epi_week[which.min(seasonal)], .groups = "drop")
cat("\nSTL by area. Strength runs from 0 (none) to 1 (the whole series). peak_to_low_ratio: how many times higher the seasonal peak is than the seasonal low.\n")
save_table(strength, "06_stl_strength")

nat <- filter(stl_all, area == "Bangladesh")
panels <- bind_rows(
  transmute(nat, week_start, part = "Weekly admissions", value = admitted),
  transmute(nat, week_start, part = "Trend: the level with the yearly cycle removed", value = expm1(trend)),
  transmute(nat, week_start, part = "Season: how many times the trend level, by time of year", value = exp(seasonal)),
  transmute(nat, week_start, part = "Remainder: what trend and season do not explain (1 = fully explained)", value = exp(remainder))) %>%
  mutate(part = factor(part, unique(part)))
p <- ggplot(panels, aes(week_start, value)) + geom_line(colour = BLUE, linewidth = 0.7) + facet_wrap(~part, ncol = 1, scales = "free_y") +
  scale_y_log10(labels = scales::label_comma(drop0trailing = TRUE)) + scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(x = NULL, y = "log scale", title = sprintf("The yearly cycle is strong (strength %.2f): the seasonal peak is about %s times the seasonal low", strength$seasonal_strength[1], num(strength$peak_to_low_ratio[1])),
       subtitle = "STL decomposition of national weekly admissions on the log scale, robust fit. The one fixed yearly shape rests on four years, so its small bumps are noise")
save_plot(p, "06_stl_national", 10, 8)
findings <- c(findings, sprintf("STL, Bangladesh: seasonal strength %.2f, trend strength %.2f, seasonal peak in week %d and low in week %d, peak about %s times the low",
  strength$seasonal_strength[1], strength$trend_strength[1], strength$seasonal_peak_week[1], strength$seasonal_low_week[1], num(strength$peak_to_low_ratio[1])))
findings <- c(findings, paste0("Seasonal strength by division: ", paste(sprintf("%s %.2f", strength$area[-1], strength$seasonal_strength[-1]), collapse = ", ")))

# 3. Season timing by a fixed rate: 1,000 admissions a week nationally, the same rate per person in each division ----
# Onset: first week that starts three weeks in a row at or above the threshold (same rule as query q05 in notebook 03).
RATE <- 1000 / sum(pop$population_2022) * 1e5
timing <- weeks %>% mutate(threshold = RATE * population / 1e5, in_season = admitted >= threshold) %>%
  group_by(area) %>% arrange(week_start, .by_group = TRUE) %>% mutate(starts_run = in_season & lead(in_season, 1, default = FALSE) & lead(in_season, 2, default = FALSE)) %>%
  group_by(area, epi_year) %>% summarise(
    threshold = round(first(threshold)), year_admitted = sum(admitted),
    onset_week = if (any(starts_run)) epi_week[which(starts_run)[1]] else NA_integer_, onset_date = if (any(starts_run)) week_start[which(starts_run)[1]] else as.Date(NA),
    peak_week = epi_week[which.max(admitted)], peak_date = week_start[which.max(admitted)], peak_admitted = max(admitted),
    last_week = if (any(starts_run)) max(epi_week[in_season]) else NA_integer_, weeks_in_season = if (any(starts_run)) sum(in_season) else 0L,
    share_in_season = if (any(starts_run)) round(100 * sum(admitted[in_season]) / sum(admitted), 1) else 0,
    still_running = any(in_season & week_start == LAST), .groups = "drop") %>%
  mutate(onset_to_peak_weeks = peak_week - onset_week)
cat(sprintf("\nSeason timing. Threshold: %.2f admissions per 100,000 people per week. A division with no three-week run above it has no sustained season that year.\n", RATE))
save_table(timing, "06_season_timing")
nat_t <- filter(timing, area == "Bangladesh")
findings <- c(findings, paste0("National season (1,000 a week): ", paste(sprintf("%d: onset %s, %s %s at %s, %d weeks%s", nat_t$epi_year, format(nat_t$onset_date, "%d %b"), ifelse(nat_t$still_running, "highest so far", "peak"),
  format(nat_t$peak_date, "%d %b"), num(nat_t$peak_admitted), nat_t$weeks_in_season, ifelse(nat_t$still_running, " so far", "")), collapse = "; ")))
first <- timing %>% filter(area != "Bangladesh", !is.na(onset_week)) %>% group_by(epi_year) %>% filter(onset_week == min(onset_week)) %>% summarise(who = paste(area, collapse = ", "), week = first(onset_week))
findings <- c(findings, paste0("Earliest onset among divisions: ", paste(sprintf("%d: %s (week %d)", first$epi_year, first$who, first$week), collapse = "; ")))
none <- timing %>% filter(area != "Bangladesh", is.na(onset_week)) %>% group_by(area) %>% summarise(years = paste(epi_year, collapse = ", "))
findings <- c(findings, if (nrow(none)) paste0("No sustained season: ", paste(sprintf("%s (%s)", none$area, none$years), collapse = "; ")) else "Every division had a sustained season in every year")

shown <- timing %>% filter(!is.na(onset_week)) %>% mutate(area = factor(area, rev(AREAS)), year = paste0(epi_year, ifelse(still_running, " (still running)", "")))
p <- ggplot(shown, aes(y = area)) + geom_segment(aes(x = onset_week, xend = last_week, yend = area), colour = BLUE, linewidth = 2.6, lineend = "round") +
  geom_point(aes(x = peak_week), colour = DARK, fill = SURFACE, shape = 21, size = 2.6, stroke = 1.2) + facet_wrap(~year, ncol = 1) +
  scale_x_continuous(limits = c(1, 52), breaks = seq(4, 52, 4)) + scale_y_discrete(drop = FALSE) +
  labs(x = "week of the year", y = NULL, title = sprintf("The national season began between week %d and week %d and peaked between week %d and week %d",
    min(nat_t$onset_week), max(nat_t$onset_week), min(nat_t$peak_week[!nat_t$still_running]), max(nat_t$peak_week[!nat_t$still_running])),
    subtitle = sprintf("Bar: onset to the last week at or above %.2f admissions per 100,000. Circle: peak week (highest so far in a running year). No bar: no sustained season", RATE))
save_plot(p, "06_season_timeline", 10, 9)

# 4. Timing without a threshold: the weeks by which 10%, 50% and 90% of the year's admissions had arrived (complete years) ----
cumulative <- weeks %>% filter(epi_year %in% COMPLETE) %>% group_by(area, epi_year) %>% mutate(cum_pct = 100 * cumsum(admitted) / sum(admitted)) %>% ungroup()
centre <- cumulative %>% group_by(area, epi_year) %>% summarise(week_10 = min(epi_week[cum_pct >= 10]), week_50 = min(epi_week[cum_pct >= 50]), week_90 = min(epi_week[cum_pct >= 90]), .groups = "drop") %>%
  mutate(weeks_10_to_90 = week_90 - week_10)
cat("\nWeeks by which 10%, 50% and 90% of each year's admissions had arrived. week_50 is the middle of the season; weeks_10_to_90 is its width.\n")
save_table(centre, "06_cumulative_timing")
nat_c <- filter(centre, area == "Bangladesh")
findings <- c(findings, paste0("Middle of the national season (half of the year's admissions reached): ", paste(sprintf("%d: week %d", nat_c$epi_year, nat_c$week_50), collapse = ", "),
  "; width from 10% to 90%: ", paste(sprintf("%d: %d weeks", nat_c$epi_year, nat_c$weeks_10_to_90), collapse = ", ")))

p <- ggplot(filter(cumulative, area == "Bangladesh"), aes(epi_week, cum_pct, colour = factor(epi_year))) + geom_hline(yintercept = c(10, 50, 90), colour = MUTED, linetype = "22", linewidth = 0.4) +
  geom_line(linewidth = 1) + scale_colour_manual(values = YEAR_COLOR, name = "year") + scale_x_continuous(breaks = seq(4, 52, 4)) + scale_y_continuous(breaks = c(0, 10, 50, 90, 100)) +
  labs(x = "week of the year", y = "share of the year's admissions so far, %", title = sprintf("Half of the year's admissions had arrived by week %s", paste(sprintf("%d in %d", nat_c$week_50, nat_c$epi_year), collapse = ", ")),
       subtitle = "National admissions added up through each year. A curve further right means a later season")
save_plot(p, "06_cumulative_share", 9, 4.6)

# 5. Do the divisions run behind Dhaka? Weeks after Dhaka for the onset and for the middle of the season ----
behind <- function(d, col) d %>% filter(area != "Bangladesh") %>% group_by(epi_year) %>% mutate(v = .data[[col]] - .data[[col]][area == "Dhaka"]) %>% ungroup() %>%
  filter(area != "Dhaka") %>% select(area, epi_year, v) %>% arrange(epi_year) %>% pivot_wider(names_from = epi_year, values_from = v) %>% arrange(area)
cat("\nOnset: weeks after Dhaka's onset (negative = before Dhaka, NA = no sustained season).\nA later onset here can mean a smaller season, not a later one, because the threshold is the same rate for every division. The middle of the season below is the fairer comparison.\n")
onset_gap <- save_table(behind(timing, "onset_week"), "06_onset_weeks_after_dhaka")
cat("\nMiddle of the season: weeks after Dhaka's (complete years)\n")
middle_gap <- save_table(behind(centre, "week_50"), "06_middle_weeks_after_dhaka")
gaps <- unlist(middle_gap[, -1])
findings <- c(findings, sprintf("Middle of the season against Dhaka, all divisions and complete years: median %+.0f weeks, range %+d to %+d", median(gaps), min(gaps), max(gaps)))

# 6. How much does the onset depend on the threshold? National onset week at half and double the threshold ----
onset_at <- function(level) nw %>% arrange(week_start) %>% mutate(run = admitted >= level & lead(admitted, 1, default = 0) >= level & lead(admitted, 2, default = 0) >= level) %>%
  group_by(epi_year) %>% mutate(epi_week = row_number()) %>% summarise(onset = if (any(run)) epi_week[which(run)[1]] else NA_integer_) %>% mutate(threshold = level)
sensitivity <- bind_rows(lapply(c(500, 1000, 2000), onset_at)) %>% pivot_wider(names_from = epi_year, values_from = onset, names_prefix = "onset_week_")
cat("\nNational onset week at three thresholds. If the order of the years changes with the threshold, the onset comparison is fragile.\n")
save_table(sensitivity, "06_onset_sensitivity")
years <- sub("onset_week_", "", names(sensitivity)[-1])
pick <- function(f) apply(sensitivity[, -1], 1, function(r) years[f(r)])
same <- function(v, word) if (n_distinct(v) == 1) sprintf("%s had the %s onset at every threshold", v[1], word) else sprintf("the %s year depends on the threshold", word)
findings <- c(findings, paste0("National onset week at 500, 1,000 and 2,000 a week: ", paste(sprintf("%s: %s", years, sapply(sensitivity[, -1], paste, collapse = "/")), collapse = ", "),
  "; ", same(pick(which.max), "latest"), "; ", same(pick(which.min), "earliest")))

# Findings ----
writeLines(findings, file.path(out, "06_findings.txt"))
cat("\nFINDINGS\n"); cat(paste0("- ", findings), sep = "\n")
