# Olympic Participation, Medal Success, and Career Duration

Statistical analysis of 120+ years of Olympic data in R. The central question is:

> **Is Olympic medal success associated with the length of an athlete's Olympic career?**

Alongside it, the project studies medal counts per athlete and per country using count regression and time series models.

## Data

**Source:** [120 Years of Olympic History: Athletes and Results](https://www.kaggle.com/datasets/heesoo37/120-years-of-olympic-history-athletes-and-results) (Kaggle), covering the Summer and Winter Games from Athens 1896 to Rio 2016. The files are external CSVs, not from an R package.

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

## Planned analyses

**1. Survival analysis (main question).** Career duration runs from first Olympic appearance to inferred career exit. Predictors are previous gold, silver and bronze medals, sex, age at debut and sport. Medal counts are updated over time, so future success is not used to explain earlier career continuation. The data does not record retirement, so a last appearance counts as an exit only with enough follow-up afterwards. Otherwise the athlete is right-censored. The outcome therefore concerns Olympic participation, not confirmed retirement from competitive sport.

**2. Count regression.** Poisson or negative binomial regression for the number of medals an athlete earns at each Games, with one observation per athlete per Games. Candidate predictors are age, sex, sport and number of events entered.

**3. Time series.** Forecast a selected country's Summer Olympic medal count with an ARIMA model, and compare it with dynamic regression with ARIMA errors. Candidate predictors are delegation size, host-country status and number of sports entered. Each observation is one Games, with team medals counted once per team-event award. This shows whether participation and hosting help explain medal totals beyond historical patterns.

The full data description is in [`reports/Project_Data_Description.docx`](reports/Project_Data_Description.docx).

## Repository structure

```
.
├── README.md
├── Olympics-Atlhetes-analysis.Rproj
├── data/
│   ├── raw/          original CSV files (athlete_events.csv, noc_regions.csv)
│   └── processed/    analysis tables built by the R scripts
├── R/                R scripts (added step by step)
├── outputs/          figures and tables produced by the analyses
└── reports/          project write-ups
```

## How to run

1. Clone the repository and open `Olympics-Atlhetes-analysis.Rproj` in RStudio, so the working directory is the project root.
2. Put `athlete_events.csv` and `noc_regions.csv` in `data/raw/`.
3. Run the scripts in `R/` in numeric order. Each script reads from `data/` and writes to `data/processed/` or `outputs/`.

## Data sources and credits

- Kaggle dataset *120 Years of Olympic History: Athletes and Results* (athlete data originally scraped from sports-reference.com).
- Optional extension to Tokyo 2020 and Paris 2024 and all sports, using the `olympicAthletes` R package (CC BY 4.0), which combines the rgriff23 dataset with data from [Olympedia](https://www.olympedia.org). Run `citation("olympicAthletes")` for the full citation.
