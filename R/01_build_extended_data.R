# =============================================================================
# 01_build_extended_data.R: adds Winter 2018 and 2022 and Summer 2020 and 2024
# (all sports) in the same 15-column format as Kaggle's athlete_events.csv:
#   ID, Name, Sex, Age, Height, Weight, Team, NOC, Games, Year, Season,
#   City, Sport, Event, Medal
#
# Source: R package olympicAthletes (CRAN, v0.5.10, license CC BY 4.0).
#   - 1896-2016: rgriff23 dataset (same origin as the Kaggle data).
#   - 2018-2026: olympedia.org.
#   - Athletes already in Kaggle keep their ID (1-135,571); new athletes get
#     IDs above 135,571, so careers can be followed across Games.
#
# KNOWN LIMITATION: participation (who competed) looks complete for 2018-2024,
# but medal records are incomplete (only about 75% of events have medal rows).
# Do not use medals from these editions for medal counts; see the check below.
# Citation: citation("olympicAthletes")
#
# Output: data/raw/athlete_events_2018_2024.csv
# Winter 2018 and 2022 are included along with Summer 2020 and 2024 so that
# athletes who compete in Winter sports are followed up to the same year as
# the rest. Tokyo 2020 is coded as 2020 although it was held in 2021.
# =============================================================================
source(file.path("R", "00_setup.R"))

ext_years <- c(2018, 2020, 2022, 2024)

# ---- 1. Load the package ----------------------------------------------------------
if (!requireNamespace("olympicAthletes", quietly = TRUE)) {
  install.packages("olympicAthletes")
}
data("olympic_athletes", package = "olympicAthletes")
g <- olympic_athletes
cat("Rows in the package (all sports, 1896-2026):", nrow(g), "\n")

# ---- 2. Keep the new editions, all sports, Kaggle columns ----------------------------------
# Sport and Event are kept as they come in the package (the event already
# includes the sport prefix). Event names for 2018-2024 may be worded
# differently from the Kaggle ones; the analyses do not depend on this.
out <- g %>%
  filter(year %in% ext_years) %>%
  transmute(
    ID     = as.integer(id),
    Name   = name,
    Sex    = sex,
    Age    = age,
    Height = height,
    Weight = weight,
    Team   = team,
    NOC    = noc,
    Games  = games,
    Year   = as.integer(year),
    Season = season,
    City   = city_english,
    Sport  = sport,
    Event  = event,
    Medal  = medal
  ) %>%
  distinct() %>%
  arrange(Year, ID, Sport, Event)

# ---- 3. Checks -----------------------------------------------------------------------------------
cat("\n=== Summary ===\n")
cat("Rows:", nrow(out), "\n")
cat("Athletes per Games and sex:\n")
print(with(distinct(out, ID, Games, Sex), table(Games, Sex)))

cat("\nDistinct events per Games:\n")
print(tapply(out$Event, out$Games, function(x) length(unique(x))))

cat("\nMedal rows per Games (every member of a team has a row):\n")
print(table(out$Games[!is.na(out$Medal)], out$Medal[!is.na(out$Medal)]))

cat("\nCompleteness (%): Age, Height, Weight\n")
print(round(colMeans(!is.na(out[, c("Age", "Height", "Weight")])) * 100, 1))

cat("\nAthletes already in Kaggle (ID <= 135,571):",
    n_distinct(out$ID[out$ID <= 135571]), "of", n_distinct(out$ID), "\n")

# Medal completeness: every event should have a Gold, a Silver and a Bronze row
cat("\nEvents with medal rows vs all events, per Games:\n")
medal_check <- out %>%
  group_by(Games) %>%
  summarise(events = n_distinct(Event),
            events_with_gold = n_distinct(Event[Medal %in% "Gold"]))
print(as.data.frame(medal_check))

# Sports in the new data that do not appear in the Kaggle file (new or renamed)
if (file.exists(f_events)) {
  kaggle_sports <- unique(read_csv(f_events, col_select = Sport,
                                   show_col_types = FALSE)$Sport)
  new_sports <- setdiff(unique(out$Sport), kaggle_sports)
  if (length(new_sports) > 0) {
    cat("\nSports not in Kaggle 1896-2016 (new or renamed):\n")
    print(sort(new_sports))
  }
}

# Compare unique medals per NOC with the package's official medal table.
# Small differences can come from ties or shared events.
mt <- tryCatch({
  data("medal_table", package = "olympicAthletes", envir = environment())
  medal_table
}, error = function(e) NULL)

if (!is.null(mt)) {
  mt <- mt %>% filter(year %in% ext_years)
  mine <- out %>%
    filter(!is.na(Medal)) %>%
    distinct(Games, NOC, Event, Medal) %>%
    count(Games, NOC, name = "medals_here")
  cmp <- full_join(mine, select(mt, Games = games, NOC = noc, total),
                   by = c("Games", "NOC")) %>%
    mutate(medals_here = replace_na(medals_here, 0L),
           total       = replace_na(total, 0L),
           diff        = medals_here - total)
  cat("\nNOCs where unique medals differ from medal_table:\n")
  print(as.data.frame(filter(cmp, diff != 0)))
  cat("Total medals here:", sum(cmp$medals_here), "| medal_table:", sum(cmp$total), "\n")
}

# ---- 4. Save ----------------------------------------------------------------------------------------
f_out <- file.path(path_raw, "athlete_events_2018_2024.csv")
write_csv(out, f_out, na = "NA")
cat("\nSaved:", f_out, "\n")
