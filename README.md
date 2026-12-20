# Olympic Participation, Medal Success, and Career Duration

Statistical analysis of 120+ years of Olympic data in R. The central question is:

> **Is Olympic medal success associated with the length of an athlete's Olympic career?**

Alongside it, the project studies medal counts per athlete and per country using count regression and time series models.

## Data

**Source:** [120 Years of Olympic History: Athletes and Results](https://www.kaggle.com/datasets/heesoo37/120-years-of-olympic-history-athletes-and-results) (Kaggle), covering the Summer and Winter Games from Athens 1896 to Rio 2016. The files are external CSVs, not from an R package. The data are extended to Paris 2024 and Winter 2022 (see Data sources and credits).

| File | Observations | Variables | Description |
| --- | --- | --- | --- |
| `athlete_events.csv` | 271,116 | 15 | One row per athlete per event (135,571 distinct athletes) |
| `noc_regions.csv` | 230 | 3 | Links National Olympic Committee codes to countries or regions |

Because an athlete appears in several rows when they competed in more than one event or Games, the analyses first aggregate the data to the unit each model needs (athlete, athlete per Games, or country per Games).

### Variables in `athlete_events.csv`

| Variable | Description |
| --- | --- |
| ID | Unique athlete identifier |
| Name | Athlete's name |
| Sex | Recorded sex: M or F |
| Age | Age in years at the Games |
| Height | Height in centimeters |
| Weight | Weight in kilograms |
| Team | Team or delegation represented |
| NOC | Three-letter National Olympic Committee code |
| Games | Olympic edition (year and season) |
| Year | Year of the Games |
| Season | Summer or Winter |
| City | Host city |
| Sport | Sport in which the athlete competed |
| Event | Specific event within the sport |
| Medal | Gold, Silver or Bronze; NA means no medal |

**Missing values:** Age is missing in 9,474 rows, Height in 60,171 and Weight in 62,875. This is considered when choosing predictors.

## Analyses

**1. Survival analysis (main question).** Career duration runs from first Olympic appearance to inferred career exit. Predictors are previous gold, silver and bronze medals, sex, age at debut and sport. Medal counts are updated over time, so future success is not used to explain earlier career continuation. The data does not record retirement, so a last appearance counts as an exit only with enough follow-up afterwards. Otherwise the athlete is right-censored. The outcome therefore concerns Olympic participation, not confirmed retirement from competitive sport. Two survival analyses are in the repository: the main analysis (`R/05_survival_analysis.R`) and a second one that repairs the athlete IDs across the 2016-2020 break, compares women and men with log-rank tests (all sports and artistic gymnastics), compares Latin America with other countries in artistic gymnastics by sex, and fits Cox models (`R/03_survival.R`, report `reports/survival_sex.Rmd`).

**2. Count regression.** Medals an athlete wins at one Games, with one observation per athlete per Games and an offset of log(events entered), so the coefficients are medals per event entered. Predictors are region, sport, sex, age (with a quadratic term), era and host country. A Poisson regression is the main model. The Pearson dispersion (quasi-Poisson φ ≈ 0.95) shows slight underdispersion, so a negative binomial, which can only add variance, is not appropriate and collapses to the Poisson. The report also checks excess zeros (hurdle and zero-inflated models) and uses cluster-robust standard errors because the same athlete appears at several Games. The report is `reports/05_count_regression.Rmd`.

**3. Time series.** Summer Olympic medal counts of six regions (Europe, Russia / USSR, Asia, Africa, Oceania, Americas), 19 Games from 1952 to 2024. Medals are counts, so the model is a Poisson regression, not a regression on log medals. A regular Poisson regression is compared with a dynamic Poisson regression (GLARMA), which adds an ARMA error term for the correlation between consecutive Games. The six series are pooled into one model with region as a predictor (114 observations). Predictors are region, log(1 + delegation size), host-country status and boycott years (sports entered is left out because of collinearity with delegation size). The ARMA order is chosen by AIC and the residuals are checked with the Ljung-Box test. The report is `reports/time_series_count_regions.Rmd`; the earlier version with log medals and ARIMA errors is `reports/time_series_regions.Rmd`.

The full data description is in [`reports/Project_Data_Description.docx`](reports/Project_Data_Description.docx).

| Report | Analysis |
| --- | --- |
| `reports/05_count_regression.Rmd` | Count regression: Poisson with offset, quasi-Poisson, zero checks, cluster-robust standard errors |
| `reports/survival_sex.Rmd` | Survival: women vs men and Latin America vs other countries (artistic gymnastics), Cox models |
| `reports/time_series_count_regions.Rmd` | Time series: regular and dynamic Poisson regression (GLARMA), six regions pooled |
| `reports/time_series_regions.Rmd` | Earlier time series version: log medals with ARIMA errors |

## Repository structure

```
.
├── README.md
├── Olympics-Atlhetes-analysis.Rproj
├── data/
│   ├── raw/          original CSV files (athlete_events.csv, noc_regions.csv) and the 2018-2024 extension
│   └── processed/    analysis tables built by the R scripts
├── R/                R scripts (added step by step)
├── outputs/          figures and tables produced by the analyses
└── reports/          project write-ups
```

## How to run

1. Clone the repository and open `Olympics-Atlhetes-analysis.Rproj` in RStudio, so the working directory is the project root.
2. Put `athlete_events.csv` and `noc_regions.csv` in `data/raw/`.
3. Run the scripts in `R/` in numeric order (`01_build_extended_data.R`, `01b_fix_medals_olympedia.R`, `01c_link_athlete_ids.R`, `02_make_tables.R`, `02b_make_regions.R`, `03_survival.R`, `07_make_region_series.R`). Each script reads from `data/` and writes to `data/processed/` or `outputs/`.
4. Knit the reports in `reports/` (`05_count_regression.Rmd`, `survival_sex.Rmd`, `time_series_count_regions.Rmd`) with the Knit button in RStudio, after the scripts above have run. `05_count_regression.Rmd` takes about 2 minutes and about 1.8 GB of memory; its zero-inflated Poisson is off by default because it is slow (set `fit_zip <- TRUE` in the `zeros_models` chunk to include it).

## Scripts and processed tables

| Script | What it does |
| --- | --- |
| `R/00_setup.R` | Loads packages, sets paths and the survival parameters (follow-up needed to infer an exit) and whether to use the 2018-2024 extension |
| `R/01_build_extended_data.R` | Downloads Winter 2018 and 2022 and Summer 2020 and 2024 (all sports) from the `olympicAthletes` package and saves them in the Kaggle format as `data/raw/athlete_events_2018_2024.csv` |
| `R/01b_fix_medals_olympedia.R` | Repairs the missing medals and missing country codes in the 2018-2024 extension using Olympedia's event result pages (about 900 requests, around 20 minutes, cached). Saves `data/raw/athlete_events_2018_2024_fixed.csv`, which `02_make_tables.R` uses automatically |
| `R/01c_link_athlete_ids.R` | Repairs the athlete IDs of the 2018-2024 extension, which do not match the Kaggle IDs, by linking athletes across the 2016-2020 break (same sex and NOC, birth year within 1.5 years, similar name, one-to-one links). Saves `data/raw/athlete_events_2018_2024_linked.csv` and the list of links `data/processed/athlete_id_links.csv` |
| `R/02_make_tables.R` | Combines the Kaggle data with the extension (the linked file if it exists), removes exact duplicate rows, groups NOCs (never-medal, top 30, Pareto bins, with historical lineages merged) and builds the tables below in `data/processed/`. Adds `latam`, 1 if the athlete's first Games was for a Latin American NOC |
| `R/02b_make_regions.R` | Assigns every NOC to one of the regions (Africa, Americas, Asia, Europe, Oceania, Russia / USSR) and adds `region` to the processed tables. Saves `data/processed/noc_regions_rings.csv` |
| `R/00_region_colors.R` | Region colors for the plots (sourced by the other scripts) |
| `R/03_survival.R` | Kaplan-Meier curves and log-rank tests of women vs men (all sports and artistic gymnastics), Latin America vs other countries in artistic gymnastics by sex, and Cox models with the proportional hazards test (`cox.zph`). Writes figures and tables to `outputs/survival/` |
| `R/04_check_gymnastics.R` | Lists every gymnastics medal of Tokyo 2020 and Paris 2024 (event, medal, country, number of rows) in `reports/` to compare by hand with the official results |
| `R/07_make_region_series.R` | Builds the regional Summer series for the time series analysis: one row per region per Games with medals, athletes, delegation size, host and boycott indicators. Saves `data/processed/region_games_summer.csv` |
| `R/05_survival_analysis.R` | Survival analysis from the preliminary plan: Kaplan-Meier curves, Cox model `gold * sex + silver + bronze + debut_age + debut_sport + debut_season + debut_era` (debut-Games medals), LRTs, gold HR by sex, `cox.zph`, held-out Harrell's C. Writes slide PNGs and `survival_metrics.md` to `outputs/survival/` |
| `R/05_survival_functions.R` | Plot helpers (slide theme, Kaplan-Meier with numbers at risk) used by the two survival scripts |
| `R/05b_survival_app.R` | Shiny app to explore Kaplan-Meier curves by group, sex and sport and download PNGs at any size: `shiny::runApp("R/05b_survival_app.R")` |

| Table | One row per | Used for |
| --- | --- | --- |
| `athlete_games.csv` | athlete per Games | Count regression (medals per athlete per Games); includes `noc_group` and `era` |
| `noc_groups.csv` | NOC lineage | Ranking of countries by medals and the Pareto group of each (never-medal, top 30, three bins) |
| `survival_athletes.csv` | athlete | Kaplan-Meier curves and simple Cox models; includes `latam` and `latam_group` |
| `survival_cp.csv` | interval between two appearances of an athlete | Cox model with medals that update over time |
| `noc_games_summer.csv` | NOC per Summer Games | Country-level Summer series |
| `region_games_summer.csv` | region per Summer Games | Time series (regular and dynamic Poisson regression) |
| `noc_regions_rings.csv` | NOC | Region of each NOC |
| `athlete_id_links.csv` | repaired link between two athlete IDs | Audit of the 2016-2020 ID repair |

**Survival design.** An athlete's career starts at their first Games year. A last appearance counts as an exit only if it was at least 8 years before the last observed year (2016, or 2024 with the extension); otherwise the athlete is right-censored. An exit is dated 4 years after the last appearance, one Olympic cycle later. Both settings are in `R/00_setup.R`.

**Athlete ID repair.** In the 2018-2024 extension the athlete IDs do not match the Kaggle IDs, so athletes who competed both before and after 2016 appeared as two different people and looked like one-Games careers. `R/01c_link_athlete_ids.R` links them (2,197 links; 25 ambiguous pairs are dropped), which raises the share returning after 2016 from 14% to 27% (Summer) and after 2014 from 22% to 35% (Winter). The athlete counts of the repaired data (about 147.3k athletes) are lower than those of the unrepaired data (about 149.2k).

**Time series table.** Art competitions (held until 1948) are excluded because the IOC does not count their medals. Each team medal counts once. The regional series start in 1952, and boycott years (Africa 1976, Americas and Asia 1980, Europe 1984, Russia / USSR 1984 and 2024) are marked with an indicator; a region with no medals in a boycott year is handled as a structural zero.

## Data sources and credits

- Kaggle dataset *120 Years of Olympic History: Athletes and Results* (athlete data originally scraped from sports-reference.com).
- Extension to Winter 2018 and 2022 and Summer 2020 and 2024 (all sports), using the `olympicAthletes` R package (CC BY 4.0), which combines the rgriff23 dataset with data from [Olympedia](https://www.olympedia.org). Run `citation("olympicAthletes")` for the full citation. Set `include_extension <- FALSE` in `R/00_setup.R` to use the Kaggle data only. Height and weight are mostly missing for Paris 2024 (about 34% and 29% complete).
- **Medal repair for 2018-2024.** In the package data, about 25% of medals and about 9% of country codes (NOC) for 2018-2024 were missing (for example USA 2020 showed 96 medals instead of 113). `R/01b_fix_medals_olympedia.R` fills them from Olympedia's event result pages, matching athletes by event and normalized name. After the repair, 868 of 868 package events match an Olympedia event, 14 rows still have no NOC (they are dropped from country tables), and the unique medals total 2,735 against 2,759 in the package's official `medal_table` (99%). The remaining differences are small (mostly 1 to 3 per country, due to ties and shared medals). Examples: USA 2020 has 112 medals (official 113) and USA 2024 has 125 (official 126). Gymnastics was checked by hand against the official results for Tokyo 2020 and Paris 2024 (`R/04_check_gymnastics.R`). Medal counts for 2018-2024 can be used, but a difference of a few medals per country against the official tables is expected.
- Olympedia data is used only to repair the extension. Please respect Olympedia's terms of use: the script waits 1 second between requests and caches every page. Credit: [Olympedia](https://www.olympedia.org).
