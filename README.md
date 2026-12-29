# Forecasting Dengue Hospital Admissions in Bangladesh

Weekly forecasts one to four weeks ahead for the eight divisions, built on DGHS dashboard data from 2023 to 2026, with data repair, seasonality, a weather lag model, five forecasting models and a Power BI dashboard.

DGHS publishes dengue counts every day, but only as charts on a dashboard. I pulled the numbers out of those charts for 2023 to 2026, checked them against each other, repaired the parts that did not add up, and built a weekly series for each of the eight divisions: 592,614 hospital admissions and 2,912 deaths over 195 weeks, up to the week of 20 September 2026. Then I asked a practical question. How many dengue admissions should each division expect in the next one to four weeks, and how far can that forecast be trusted?

This README is written around two things: what I found, and why I did each step the way I did. The full write-up with code, figures and tables is in [`Bangladesh Dengue Forecasting Analysis Report.pdf`](Bangladesh%20Dengue%20Forecasting%20Analysis%20Report.pdf).

## What I found

**1. The data needed repair before any model could be trusted.**
About 105,000 admissions were missing from the 2023 division series. From late July 2023 the dashboard's Dhaka series stopped counting Dhaka's two city corporations, and Barishal reported exactly zero for three weeks at its own peak. I rebuilt both from 176 daily DGHS press releases. In the one week where the dashboard's own Barishal number was intact, both sources give 2,342. After the repair 791 admissions could not be assigned to a division.

**2. 2023 was about three times the size of the years after it, and 2026 is running ahead of 2025.**
316,906 admissions and 1,703 deaths in 2023, against 100,971 in 2024 and 102,788 in 2025. By week 39, 2026 had 71,949 admissions, which is 1.58 times 2025 at the same week. In 2024 only 28.4% of the year's admissions had arrived by that week and in 2025 only 44.3%, so the final size of 2026 is still open.

**3. One yearly cycle dominates, and the peak moves more than the onset.**
Seasonal strength is 0.82 on a scale of 0 to 1. The season began between mid June and late July in all four years. The peak came in mid September in 2023 but in early November in 2024 and 2025. Only one statement about onset holds at every threshold I tried: the 2024 season started latest.

**4. Per person, Barishal is hit hardest, not Dhaka.**
Barishal had the highest admission rate in three of the four years (401 per 100,000 people in 2023). Dhaka division's share of national admissions fell from 53.5% in 2023 to 40.3% in 2026 so far, against a population share of 26.8%. The other divisions do not run behind Dhaka in any steady way: the median delay is zero weeks.

**5. Young men are admitted most, but women and older people die more often.**
Ages 16 to 30 are 40% of admissions and 61% of admissions are male. Women are 37% to 40% of admissions in each year but 48% to 57% of deaths. Deaths per 100 admissions rose from 0.31 below age 16 to 1.75 above age 60 in 2023.

**6. Most of the weather signal was the calendar.**
Admissions correlate at 0.5 to 0.8 with rain, temperature and dew point six to ten weeks earlier. Once the yearly cycle is removed from both, the strongest correlation left is 0.12. In the main weather model, a cool spell is followed by 0.23 times the admissions of typical weeks (95% CI 0.093 to 0.57) and a dry spell by 0.64 times (0.46 to 0.90). Hot and wet spells show no clear effect. The largest single-week effect arrives about five to six weeks later.

**7. No model won both years.**

| Forecast | MAE 2025 | MAE 2026 |
|---|---|---|
| Ensemble (median of the five models) | 60.7 | 49.3 |
| XGBoost | 53.1 | 61.6 |
| Random forest | 57.4 | 70.1 |
| ARIMA with Fourier terms | 105.4 | 44.3 |
| ETS | 99.1 | 58.4 |
| Negative binomial | 142.3 | 61.1 |
| Last value (no model) | 90.6 | 96.5 |
| Same week last year (no model) | 118.9 | 141.3 |

XGBoost led in 2025 and ARIMA with Fourier terms led in 2026. The three statistical models were worse than repeating the latest week in 2025 and clearly better in 2026. The ensemble was never the best, but it was third and then second and has the lowest error over the two years together.

**8. Only XGBoost was clearly better than "same as last week" in both years.**
Diebold-Mariano test, p = 0.028 in 2025 and 0.025 in 2026. Head to head, XGBoost and ARIMA cannot be separated in either year (p = 0.053 and 0.15).

**9. The weather features did not survive the test year.**
They lowered the XGBoost error by 5.9% in 2025, the year they were chosen on, and by 0.8% in 2026.

**10. The forecast ranges were honest, but the forecasts ran low while cases were rising.**
The 80% ranges held 81% to 92% of actual values across models, years and horizons. In 2026 every forecast except the negative binomial model was too low on average, XGBoost by 52.9 admissions per division and week.

**11. The next four weeks.**
From the week of 20 September 2026, which had 11,157 admissions, the ensemble expects 11,612, 12,673, 13,097 and 12,499 in the four weeks after. The single models spread from 9,161 to 15,529 by the fourth week and do not agree on direction.

MAE = mean absolute error in admissions per division and week, over all four horizons. 2025 is the validation year and 2026 the test year.

## Dashboard

Eight report pages, a division profile that opens by drill-through and a glossary tooltip, built on 47 tables written by the last R script. The dashboard only displays the results of the notebooks and scripts, so its numbers match the report. Open [`Dengue Dashboard.pbix`](Dengue%20Dashboard.pbix) in Power BI Desktop, or view [`Dengue Dashboard.pdf`](Dengue%20Dashboard.pdf).

| | |
|---|---|
| ![Executive summary](images/dashboard_01_executive_summary.png) | ![Burden and trends](images/dashboard_02_burden_trends.png) |
| Executive summary | Burden and trends |
| ![Season timing](images/dashboard_03_season_timing.png) | ![Geography](images/dashboard_04_geography.png) |
| Season timing | Geography |
| ![Who is affected](images/dashboard_05_who_is_affected.png) | ![Weather and dengue](images/dashboard_06_weather_dengue.png) |
| Who is affected | Weather and dengue |
| ![Forecasts](images/dashboard_07_forecasts.png) | ![Model comparison](images/dashboard_08_model_comparison.png) |
| Forecasts | Model comparison |

## Why I did it this way

Each step below says what I did, why, and what I decided against.

### Data and tools

**Why the DGHS dashboard.** It is the official source, and it has what the question needs in one place: daily national admissions and deaths, weekly admissions by division, and age and sex. It has no export button, so the notebook reads the numbers out of the chart code in the page. The project starts in 2023 because the server returns nothing for earlier years.

**Why hospital admissions, by division and by week.** Admissions are what DGHS counts and what a hospital has to plan for. Divisions are the finest level the dashboard gives every week. I did not model days: reporting drops on Fridays to between 42% and 69% of an average day, so a daily model would mostly learn the reporting rhythm.

**Why Python for the data and R for the time series.** Python handled the download, cleaning, SQL, figures and the machine learning models. The seasonal decomposition, the weather lag model and the ARIMA work are in R, because the `forecast` and `dlnm` packages are more complete for them.

**Why Open-Meteo for weather.** It is free, needs no key, and serves the same reanalysis model (ERA5) for every division and every day. Station data from the Bangladesh Meteorological Department is not openly downloadable. Each division is one point at its headquarters city, which is a proxy and is listed under the limitations.

### 01 Data collection

One request per year, the raw page saved untouched with the download date in its name, and a check that the server really returned the requested year. The dashboard changes every day and can revise past numbers, so a dated snapshot is the only way to trace a result back. Everything here rests on the snapshot of 1 October 2026. I did not copy numbers by hand from the browser, because nobody could rerun that.

### 02 Audit and cleaning

| Problem in the source | What I did | Not done |
|---|---|---|
| Some charts show the current year whatever year is asked | Kept only the 8 charts that really change with the year | Trusting every chart on the page |
| 27 days have no report | Kept them as missing | Filling with zero (no report is not no patients) |
| Week labels do not follow a calendar (ten-day labels, one week of 2025 split in two) | Matched labels to Sunday weeks by the daily data | A fixed rule from label number to date |
| 2023: Dhaka loses its city corporations, Barishal reports zeros | Rebuilt both from the daily press releases, with reads that check themselves against the national total | Dropping 2023, or scaling all divisions up to the national total |
| A few neighbouring weeks have days on the wrong side of the week boundary | Pooled each run of weeks and split it by the national daily data | Leaving gaps above 3% |
| Age groups turned into dates by a spreadsheet (`Nov-15`, `42309`) | Mapped back by rule, 30,111 people | Dropping those rows |

I did not drop 2023 because it is the largest outbreak on record and half of the training data. Scaling all divisions up would have spread Dhaka city's patients over the other seven divisions. Every rule is logged in `data/processed/cleaning_log.csv` with the number of cases it touched. 119 of the 1,560 division-weeks carry an adjusted value, and they are flagged in the data.

**Split.** Train on 2023 and 2024, choose everything on 2025, test once on 2026. No random split: shuffling weeks lets a model learn from the future of the week it is forecasting.

### 03 SQL

Eleven DuckDB queries on the Parquet files answer the questions that are counts, shares and ranks: burden by year, each year cut at the same week, months, divisions, age and sex. The last query sets the benchmark. It scores two forecasts that need no model, the latest week repeated and the same week of last year. A model that cannot beat "same as last week" is not worth running, however advanced it is.

### 04 EDA

I set the modelling rules here, before fitting any model, and used 2023 to 2025 only, so the test year stayed out of every choice.

| What the EDA showed | What I did in the models |
|---|---|
| The series moves in proportions, and its variance is 14 to 4,628 times its mean | Log counts or a negative binomial distribution, never plain Poisson |
| One yearly cycle, but only three seasons to learn it from | Two smooth yearly waves (Fourier terms, week of the year), no 52-week seasonal ARIMA |
| The last 1 to 4 weeks correlate 0.96 to 0.85 with the present, the same week last year 0.79 | Lag features from the recent weeks first |
| Divisions match Dhaka best in the same week or one week later | One model for all divisions with the division as a feature. Dhaka's recent weeks were tested as features and did not help |
| Weather correlations fall to about 0.1 without the yearly cycle | Weather is an optional extra, kept only if it improves 2025 by more than 2% |

### 05 Machine learning forecasts

**One row is one forecast.** One division, one week in which the forecast is made, one horizon, and only what was known in that week. The notebook tests this in code: it rebuilds the features from data cut at a week in mid 2025 and stops if anything differs from the full table.

**Models.** XGBoost with a quantile objective, so each forecast comes with the 10th and 90th percentile as an 80% range, and a random forest. One model per horizon. I left out LSTM and other neural networks: 1,560 division-weeks and three seasons are too little data for them.

**Level or change.** A tree model that predicts the level can never forecast above the highest level it was trained on. One that predicts the change from the latest week can. I let 2025 decide, and XGBoost did better predicting the change.

**Choosing.** 80 candidates scored on 2025, with the rule fixed before looking: lowest mean error wins, and extra features stay only if they lower the error by more than 2%. The gap between the best and the fifth best XGBoost candidate is 2.3 admissions, so the choice among the leaders is within noise and I do not read more into it.

**Rolling forecasts.** Every week from December 2024 to September 2026 the model is retrained on everything known and forecasts the next four weeks, the way it would be used in practice. After the test I reran it without weather to see whether the 2025 gain was real (finding 9). That check changed nothing in the saved forecasts.

**Error measure.** Mean absolute error in admissions. I left out MAPE because many weeks in the small divisions are at or near zero, and a percentage error blows up there.

### 06 Seasonality

STL decomposition on the log scale for the strength of the cycle. For timing I used two measures. The first is a fixed rate: a week is in season at 1,000 admissions nationally, the same rate per person in each division, and the onset is the first of three in-season weeks in a row so one busy week does not count. The second needs no threshold: the week by which half of the year's admissions had arrived. A threshold favours large seasons, so I wanted both. I reran the onset at half and double the threshold, and I ran no trend test, because three complete seasons cannot support one.

### 07 Weather

**Why a distributed lag non-linear model.** Weather acts with a delay and not in a straight line. A DLNM estimates the shape of the effect and its lag together, here over 0 to 12 weeks, in a negative binomial model with population as the offset.

**Why three models.** M1 has weather only, M2 adds each division's season and year, M3 adds last week's admissions. Watching one number move shows how much of the "weather effect" was season: the relative risk after a wet spell went 9.46, 2.57, 1.17. The residual autocorrelation went 0.79, 0.69, 0.05, so only M3 has confidence intervals that can be trusted, and M3 is the main model.

**What I decided against.** Humidity alongside rainfall, because both mark the wet season; it is tested in place of rainfall. And reading the results causally: one weather point per division and weekly counts support associations, not more.

**Do the results hold?** Under seven model choices the cool-spell result keeps its direction (0.12 to 0.49, clear in five) and so does the dry-spell result (0.50 to 0.75, clear in four of six). The hot and wet results change direction, so I do not report them as findings.

### 08 Statistical forecasts

**ARIMA with Fourier terms, by Box-Jenkins.** One model per division on the log scale. The steps are in the script and the report: KPSS for differencing with ADF as the second opinion, ACF and PACF plots, every order up to p = 3 and q = 3 ranked by AICc, and a Ljung-Box check on the residuals, which all eight divisions pass. AIC, AICc and BIC agreed in only two divisions. I kept AICc as one fixed rule and did not pick per division.

**ETS and a pooled negative binomial model** as two more classical forecasts. ETS has no seasonal part, because a 52-week season needs more years than the data has. Nothing in this script is tuned on 2025 or 2026, so both years are fair tests for these models.

### 09 Model comparison

All models are scored on exactly the same 2,912 forecasts. The ensemble (the median of the five models) was defined before any score was looked at, so it was not chosen to look good.

One number is not enough to compare forecasts, so I report several: error, bias, how often the 80% range held the actual value, the weighted interval score for forecast and range together, Diebold-Mariano tests for whether a difference is more than noise, and how well each model saw the 2025 peak coming.

The peak check gives the most likely reason for the turn between the years. Four weeks ahead, the two models with a fixed yearly shape (ARIMA and the negative binomial model) put the 2025 peak about ten weeks too early and 27% to 34% too high. The 2025 season rose slowly for 20 weeks, which did not fit the shape learned from 2023 and 2024. This is a reading of two years, not a tested result.

### Power BI

The last R script writes 47 tables (dimension, fact, result and model tables plus a glossary) and a checked list of relationships. Power BI only displays them. Recomputing model results in DAX would be a second version of the analysis that could drift away from the first.

## Files

| Step | Tool | File |
|---|---|---|
| 01 | Python | [`01_data_collection.ipynb`](notebooks/01_data_collection.ipynb) |
| 02 | Python | [`02_data_audit_cleaning.ipynb`](notebooks/02_data_audit_cleaning.ipynb) |
| 03 | Python, SQL | [`03_duckdb_sql_analysis.ipynb`](notebooks/03_duckdb_sql_analysis.ipynb) |
| 04 | Python | [`04_exploratory_analysis.ipynb`](notebooks/04_exploratory_analysis.ipynb) |
| 05 | Python | [`05_ml_forecasts.ipynb`](notebooks/05_ml_forecasts.ipynb) |
| 06 | R | [`06_seasonality.R`](r/06_seasonality.R) |
| 07 | R | [`07_weather_dlnm.R`](r/07_weather_dlnm.R) |
| 08 | R | [`08_statistical_forecasts.R`](r/08_statistical_forecasts.R) |
| 09 | R | [`09_model_comparison_powerbi.R`](r/09_model_comparison_powerbi.R) |

## Report

49 pages: executive summary, then one section per notebook or script with the code, figures and result tables, then the dashboard, discussion, limitations and references. The tables are built from the output CSVs.

![Report preview](images/report_preview.png)

## Limitations

- The data counts people admitted to hospitals that report to DGHS. It is not the number of infections, and a rise can reflect more reporting as well as more disease.
- Everything rests on one dashboard snapshot (1 October 2026). The dashboard revises past numbers, so a rerun on a later date can change the results.
- The 2023 values of Dhaka and Barishal from mid July are estimates rebuilt from press releases. The national series is not affected.
- The age pattern of the 2025 deaths in the source looks wrong (almost the same death rate in every age band) and could not be confirmed elsewhere. No conclusion uses it.
- The models learned from three seasons, and 2023 was about three times the size of the others.
- The 2026 test year ends while cases are still rising. It covers the quiet months and the rise, not the peak and the decline, and the model ranking could change again.
- Features and settings were chosen on one validation year, and the leading candidates were close.
- Mean absolute error is in admissions, so Dhaka weighs most in every pooled score.
- Ninety Diebold-Mariano tests were run without a correction for multiple testing.
- Weather is one reanalysis point per division, and the weather results are associations, not causal estimates.
- Reporting delays are not modelled. A live forecast would start from a latest week that may still be revised upward.

## Project structure

```
Bangladesh Dengue Forecasting Project/
├── data/
│   ├── raw/                dashboard pages and charts per year, weather, population, download_manifest.csv
│   │                       (the 2023 press release PDFs are not in the repo)
│   ├── parquet/            dghs_charts_long.parquet, weather_daily.parquet
│   └── processed/          national_daily, national_weekly, division_weekly, age_sex, splits.csv, cleaning_log.csv
├── notebooks/              01 to 05, Python (Google Colab)
├── r/                      06 to 09, R scripts (RStudio)
├── outputs/
│   ├── sql_results/        q01 to q11
│   ├── tables/             tables and findings of notebooks 02, 04 and 05
│   ├── figures/            figures of notebooks 02, 04 and 05
│   ├── models/             forecasts of every model, XGBoost models
│   ├── R/                  one folder per R script with its CSVs, figures and findings
│   └── powerbi/            47 tables, _relationships.csv, _table_dictionary.csv
├── images/                 README screenshots
├── Bangladesh Dengue Forecasting Analysis Report.pdf
├── Dengue Dashboard.pbix
├── Dengue Dashboard.pdf
├── CITATION.cff
└── requirements.txt
```

## How to run

**What is not in the repo.** The 176 DGHS press release PDFs for 2023 (`data/raw/dghs_pdfs`, about 200 MB) are left out. Notebook 02 downloads them again on its first run. Everything else is included, so notebooks 03 to 05 and all R scripts run without downloading anything.

**Python (notebooks 01 to 05).**

1. In Google Colab: copy the folder to `MyDrive/Bangladesh Dengue Forecasting Project` and run the notebooks in order. The first cell mounts Drive.
2. Locally: `pip install -r requirements.txt`, then run the notebooks from inside `notebooks/`. The first cell falls back to the parent folder when it is not in Colab.
3. Notebook 01 needs internet access to `dashboard.dghs.gov.bd` and `archive-api.open-meteo.com`. Skip it unless you want a newer snapshot. The dashboard updates every day, so a rerun changes the numbers.
4. Notebook 05 takes about six minutes. My run used pandas 2.2.3, scikit-learn 1.6.1 and xgboost 3.4.1; the numbers can move a little with another xgboost version. The random seed is 1.

**R (scripts 06 to 09).**

1. R with `arrow`, `dplyr`, `tidyr`, `ggplot2`, `scales`, `dlnm`, `MASS`, `forecast` and `urca` installed.
2. Change `root` at the top of each script to your project path.
3. Run 06 to 09 in order. Script 08 needs the forecast file written by notebook 05, and script 09 needs the outputs of everything before it. Each script prints its results and saves them in its own folder under `outputs/R/`.
4. Script 08 takes a few minutes, because every model is refitted for every week.

**Power BI.** The data is embedded in the `.pbix`. To refresh from the CSVs, change the `DataFolder` parameter to your `outputs/powerbi` path.

## Data

- Directorate General of Health Services (DGHS), Health Emergency Operation Center and Control Room. [Dengue Dynamic Dashboard](https://dashboard.dghs.gov.bd/pages/heoc_dengue_v1.php), 2023 to 2026, and the daily dengue press releases of 2023. Downloaded 1 October 2026.
- [Open-Meteo](https://open-meteo.com/) historical weather API (ERA5 reanalysis), 1 September 2022 to 24 September 2026. Weather data by Open-Meteo.com, licensed under CC BY 4.0.
- Bangladesh Bureau of Statistics. Population and Housing Census 2022, enumerated population by division.

## Citation and use

If you use the data, the code or the results in your own work, please cite this repository:

> Khan, M. A. R. (2026). *Bangladesh Dengue Forecasting Analysis: weekly division-level hospital admissions, 2023 to 2026* [Data set and code]. GitHub. https://github.com/Ashiq-r-khan/Bangladesh-Dengue-Forecasting-Analysis

GitHub can also export it from [`CITATION.cff`](CITATION.cff), through "Cite this repository" on the repo page. Add the date you downloaded the data, because I may correct it later.

**Credit DGHS too.** The original counts are theirs. Cite the Dengue Dynamic Dashboard listed under [Data](#data).

**Say which admissions column you used.** [`outputs/powerbi/fact_division_week.csv`](outputs/powerbi/fact_division_week.csv) has both versions:

| Column | What it holds |
|---|---|
| `admitted` | Weekly admissions after my corrections |
| `admitted_dashboard` | Weekly admissions from the DGHS dashboard, before my corrections |
| `adjusted` | `TRUE` for the 119 of 1,560 rows where the two differ |

If you use `admitted`, please describe the corrections in your methods. The 35 corrected rows of 2023 are Dhaka and Barishal estimates, rebuilt mostly from the DGHS daily press releases. The other 84, from 2024 to 2026, are neighbouring weeks where I moved admissions between weeks to match the national daily data. A sentence like this is enough:

> We used the weekly division-level dengue admissions compiled by Md. Ashiqur Rahman Khan [1] from the DGHS Dengue Dynamic Dashboard [2]. We used the corrected series, in which 119 of 1,560 division-weeks were adjusted using DGHS press releases and national daily counts.

**If you build on the forecasts or the method,** please cite the [report](Bangladesh%20Dengue%20Forecasting%20Analysis%20Report.pdf) as well, and say what you changed or added.

**Link here, please do not upload a separate copy.** If I fix something, readers will then find the corrected version. The same file also has weather columns from Open-Meteo, which need their own credit under CC BY 4.0.

**Licence.** I have not chosen a formal licence for this repository yet. If you want to use the data and are not sure about something, email me at the address below.

## Author

**Md. Ashiqur Rahman Khan**, B.Sc. in Statistics, Mawlana Bhashani Science and Technology University

[LinkedIn](https://www.linkedin.com/in/md-ashiqur-rahman-khan-b475b1316/) · ashiqurrahmankhan04@gmail.com
