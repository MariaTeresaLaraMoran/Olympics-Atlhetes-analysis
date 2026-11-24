# 04_check_gymnastics.R
# Lists every gymnastics medal row for Tokyo 2020 and Paris 2024 so they can be
# compared by hand with the official results.
# Run from the project root:  Rscript R/04_check_gymnastics.R

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
})

path <- "data/raw/athlete_events_2018_2024_fixed.csv"
if (!file.exists(path)) path <- "data/raw/athlete_events_2018_2024.csv"
cat("Reading:", path, "\n")

ev <- read_csv(path, show_col_types = FALSE, na = c("", "NA"))

gym <- ev %>%
  filter(Year %in% c(2020, 2024), grepl("Gymnastics", Sport)) %>%
  mutate(Medal = factor(Medal, levels = c("Gold", "Silver", "Bronze")))

cat("\nGymnastics rows:", nrow(gym), "\n")
cat("Sports found:", paste(unique(gym$Sport), collapse = ", "), "\n")

# Rows with a missing country code (should be 0 after the repair)
cat("Rows with missing NOC:", sum(is.na(gym$NOC)), "\n")

medals <- gym %>%
  filter(!is.na(Medal)) %>%
  arrange(Year, Sport, Event, Medal, NOC, Name) %>%
  select(Year, Sport, Event, Medal, NOC, Name, Sex)

# Medal rows per event (a team medal has one row per team member)
per_event <- medals %>%
  group_by(Year, Sport, Event, Medal, NOC) %>%
  summarise(rows = n(), athletes = paste(Name, collapse = "; "), .groups = "drop")

dir.create("reports", showWarnings = FALSE)
write_csv(medals,    "reports/gymnastics_medal_check_athletes.csv")
write_csv(per_event, "reports/gymnastics_medal_check_events.csv")

for (yr in c(2020, 2024)) {
  cat("\n==========", yr, "==========\n")
  d <- per_event %>% filter(Year == yr)
  for (e in unique(d$Event)) {
    cat("\n", e, "\n", sep = "")
    x <- d %>% filter(Event == e)
    for (i in seq_len(nrow(x))) {
      cat(sprintf("  %-6s %-4s (%d rows)\n", x$Medal[i], x$NOC[i], x$rows[i]))
    }
  }
}

cat("\nWritten: reports/gymnastics_medal_check_events.csv (one line per event/medal/country)\n")
cat("         reports/gymnastics_medal_check_athletes.csv (one line per athlete)\n")
