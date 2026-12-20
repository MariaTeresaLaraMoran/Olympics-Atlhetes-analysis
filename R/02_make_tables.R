# =============================================================================
# 02_make_tables.R: builds the analysis tables from data/raw
#
# Outputs in data/processed/:
#   athlete_games.csv       one row per athlete per Games (count regression),
#                           with noc_lineage, noc_group (Pareto) and era
#   noc_groups.csv          NOC lineages ranked by medals, with their group
#   survival_athletes.csv   one row per athlete (Kaplan-Meier, simple Cox)
#   survival_cp.csv         counting-process format, medals that update over
#                           time (Cox with time-varying covariates)
#   noc_games_summer.csv    one row per NOC per Summer Games (time series)
# =============================================================================
source(file.path("R", "00_setup.R"))

# ---- 1. Read and clean -----------------------------------------------------------
ev  <- read_csv(f_events, show_col_types = FALSE)
noc <- read_csv(f_noc, show_col_types = FALSE)

cat("Kaggle rows read (1896-2016):", nrow(ev), "\n")

# Optional extension: Winter 2018 and 2022, Summer 2020 and 2024
# Prefer the extension with repaired athlete IDs (R/01c_link_athlete_ids.R), then the one with
# repaired medals (R/01b_fix_medals_olympedia.R), then the original
f_ext_fixed  <- file.path(path_raw, "athlete_events_2018_2024_fixed.csv")
f_ext_linked <- file.path(path_raw, "athlete_events_2018_2024_linked.csv")   # athlete IDs repaired by R/01c_link_athlete_ids.R
f_ext <- if (file.exists(f_ext_linked)) f_ext_linked else
         if (file.exists(f_ext_fixed))  f_ext_fixed  else file.path(path_raw, "athlete_events_2018_2024.csv")
if (include_extension) {
  if (file.exists(f_ext)) {
    ext <- read_csv(f_ext, show_col_types = FALSE)
    stopifnot(identical(names(ext), names(ev)))
    ev <- bind_rows(ev, ext)
    cat("Extension rows added (2018-2024) from", basename(f_ext), ":", nrow(ext), "\n")
  } else {
    warning("include_extension is TRUE but ", f_ext, " was not found. ",
            "Run R/01_build_extended_data.R first. Using Kaggle data only.")
  }
}

ev <- distinct(ev)   # the Kaggle file contains fully repeated rows
last_obs_year <- max(ev$Year)   # last year with data (2016 or 2024)
cat("Rows after removing exact duplicates:", nrow(ev), "\n")
cat("Last observed year:", last_obs_year, "\n")
cat("Distinct athletes:", n_distinct(ev$ID), "\n\n")

# ---- 2. Athlete x Games table ---------------------------------------------------------
# Main sport at that Games = the sport with the most events (ties: first one)
sport_games <- ev %>%
  count(ID, Games, Sport) %>%
  group_by(ID, Games) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(ID, Games, Sport)

athlete_games <- ev %>%
  group_by(ID, Games, Year, Season) %>%
  summarise(
    Name     = first(Name),
    Sex      = first(Sex),
    Age      = first(Age),
    Height   = first(Height),
    Weight   = first(Weight),
    Team     = first(Team),
    NOC      = first(NOC),
    n_events = n(),
    n_sports = n_distinct(Sport),
    n_gold   = sum(Medal == "Gold",   na.rm = TRUE),
    n_silver = sum(Medal == "Silver", na.rm = TRUE),
    n_bronze = sum(Medal == "Bronze", na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  mutate(n_medals  = n_gold + n_silver + n_bronze,
         any_medal = as.integer(n_medals > 0)) %>%
  left_join(sport_games, by = c("ID", "Games")) %>%
  select(ID, Name, Sex, Age, Height, Weight, Team, NOC, Games, Year, Season,
         Sport, n_events, n_sports, n_gold, n_silver, n_bronze, n_medals, any_medal)

# ---- 2b. Country (NOC) lineages and Pareto groups ---------------------------------------
# Historical codes are merged with their successors for the ranking:
#   FRG -> GER (West Germany became unified Germany); GDR stays separate
#   EUN, ROC, AIN -> RUS (Unified Team, Russian Olympic Committee, neutral athletes);
#   URS stays separate (era 1952-1988)
#   TCH, BOH -> CZE; YUG, SCG -> SRB. SVK, SLO and CRO are new countries and stay separate.
lineage_map <- c(FRG = "GER", EUN = "RUS", ROC = "RUS", AIN = "RUS",
                 TCH = "CZE", BOH = "CZE", SCG = "SRB", YUG = "SRB")
to_lineage <- function(x) {
  y <- unname(lineage_map[x])
  ifelse(is.na(y), x, y)
}

# Pareto groups from total medals (each team medal counted once; no art competitions):
#   never_medal      lineages that never won a medal (lambda = 0)
#   top 30           each lineage is its own group
#   bin_A_to_95pct   the next lineages, until 95% of all medals are covered
#   bin_B_to_99pct   the next, until 99%
#   bin_C_rest       all remaining lineages
# The groups describe past medal success; they are not a prediction.
medals_lineage <- ev %>%
  filter(!is.na(Medal), !is.na(NOC), Sport != "Art Competitions") %>%
  mutate(lineage = to_lineage(NOC)) %>%
  distinct(Games, lineage, Event, Medal) %>%
  count(lineage, name = "medals")

noc_groups <- ev %>%
  filter(!is.na(NOC)) %>%
  distinct(lineage = to_lineage(NOC)) %>%
  left_join(medals_lineage, by = "lineage") %>%
  mutate(medals = replace_na(medals, 0L)) %>%
  arrange(desc(medals), lineage) %>%
  mutate(rank      = row_number(),
         cum_share = cumsum(medals) / sum(medals),
         noc_group = case_when(
           medals == 0        ~ "never_medal",
           rank <= 30         ~ lineage,
           cum_share <= 0.95  ~ "bin_A_to_95pct",
           cum_share <= 0.99  ~ "bin_B_to_99pct",
           TRUE               ~ "bin_C_rest"))
write_csv(noc_groups, file.path(path_processed, "noc_groups.csv"))

# Era: before 1952, Cold War era, and 1992 onwards
athlete_games <- athlete_games %>%
  mutate(noc_lineage = to_lineage(NOC),
         era = case_when(Year < 1952  ~ "1896-1948",
                         Year <= 1988 ~ "1952-1988",
                         TRUE         ~ "1992-2024")) %>%
  left_join(select(noc_groups, noc_lineage = lineage, noc_group), by = "noc_lineage")

cat("\nNOC lineages:", nrow(noc_groups), "| never won a medal:", sum(noc_groups$medals == 0),
    "| top 30 share of medals:", round(noc_groups$cum_share[30] * 100, 1), "%\n")
cat("Athlete-Games per group type:\n")
print(athlete_games %>%
        mutate(group_type = ifelse(noc_group %in% noc_groups$lineage, "top 30", noc_group)) %>%
        count(group_type) %>% mutate(pct = round(100 * n / sum(n), 1)))

write_csv(athlete_games, file.path(path_processed, "athlete_games.csv"))
cat("athlete_games.csv:", nrow(athlete_games), "rows\n")

# ---- 3. Survival: one row per athlete and year ---------------------------------------------
# If an athlete competes in two Games in the same year (e.g. Summer and Winter
# 1992), they are treated as a single appearance, since career length is
# measured in years.
appearances <- athlete_games %>%
  group_by(ID, Year) %>%
  summarise(n_gold = sum(n_gold), n_silver = sum(n_silver), n_bronze = sum(n_bronze),
            .groups = "drop") %>%
  arrange(ID, Year)

debut <- athlete_games %>%
  arrange(ID, Year, Season) %>%    # within the same year, Summer comes before Winter
  group_by(ID) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(ID, Name, Sex, age_debut = Age, debut_sport = Sport,
            debut_noc = NOC, debut_season = Season)

main_sport <- ev %>%
  count(ID, Sport) %>%
  group_by(ID) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(ID, main_sport = Sport)

career <- appearances %>%
  group_by(ID) %>%
  summarise(first_year = min(Year), last_year = max(Year), n_games = n(),
            total_gold = sum(n_gold), total_silver = sum(n_silver),
            total_bronze = sum(n_bronze), .groups = "drop")

latam_noc <- c("ARG", "BOL", "BRA", "CHI", "COL", "CRC", "CUB", "DOM", "ECU", "ESA", "GUA",
               "HAI", "HON", "MEX", "NCA", "PAN", "PAR", "PER", "PUR", "URU", "VEN")

survival_athletes <- career %>%
  left_join(debut, by = "ID") %>%
  left_join(main_sport, by = "ID") %>%
  left_join(select(noc, NOC, region), by = c("debut_noc" = "NOC")) %>%
  mutate(
    # Latin America = Spanish, Portuguese and French speaking countries of the Americas (IOC codes)
    latam         = as.integer(debut_noc %in% latam_noc),
    latam_group   = ifelse(latam == 1, "Latin America", "Other countries"),
    total_medals  = total_gold + total_silver + total_bronze,
    medalist_ever = as.integer(total_medals > 0),
    exit_inferred = last_year <= last_obs_year - followup_years,
    status        = as.integer(exit_inferred),
    time_years    = ifelse(exit_inferred,
                           last_year - first_year + gap_years,
                           last_obs_year - first_year)
  ) %>%
  filter(time_years > 0)   # drops athletes who debut in the last year (no follow-up)

write_csv(survival_athletes, file.path(path_processed, "survival_athletes.csv"))
cat("survival_athletes.csv:", nrow(survival_athletes), "rows;",
    sum(survival_athletes$status), "inferred exits;",
    sum(survival_athletes$status == 0), "censored\n")

# ---- 4. Survival: counting-process format with cumulative medals --------------------------------
# Each row is the interval (start, stop] between two consecutive appearances.
# Cumulative medals include those won at that appearance, so they only explain
# what happens afterwards (future success is never used).
# start/stop are measured in years since the athlete's debut.
survival_cp <- appearances %>%
  inner_join(select(survival_athletes, ID, first_year, exit_inferred, Sex,
                    age_debut, debut_sport, debut_noc, debut_season),
             by = "ID") %>%
  group_by(ID) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    cum_gold   = cumsum(n_gold),
    cum_silver = cumsum(n_silver),
    cum_bronze = cumsum(n_bronze),
    cum_medals = cum_gold + cum_silver + cum_bronze,
    next_year  = lead(Year)
  ) %>%
  ungroup() %>%
  mutate(
    start   = Year - first_year,
    is_last = is.na(next_year),
    stop = case_when(
      !is_last      ~ next_year - first_year,
      exit_inferred ~ start + gap_years,
      TRUE          ~ last_obs_year - first_year
    ),
    event = as.integer(is_last & exit_inferred)
  ) %>%
  filter(stop > start) %>%
  select(ID, Sex, age_debut, debut_sport, debut_noc, debut_season,
         Year, start, stop, event, cum_gold, cum_silver, cum_bronze, cum_medals)

write_csv(survival_cp, file.path(path_processed, "survival_cp.csv"))
cat("survival_cp.csv:", nrow(survival_cp), "rows;", sum(survival_cp$event), "events\n")

# ---- 5. Time series: NOC x Summer Games ------------------------------------------------------------
# Art competitions (held until 1948) do not count in the IOC medal table, so
# they are excluded from this table. Each team medal counts once: we count
# unique combinations of Games + NOC + Event + Medal.
cat("Rows with missing NOC (dropped from the country table):", sum(is.na(ev$NOC)), "\n")
summer <- ev %>%
  filter(Season == "Summer", Sport != "Art Competitions", !is.na(NOC))

medals_noc <- summer %>%
  filter(!is.na(Medal)) %>%
  distinct(Games, Year, NOC, Event, Medal) %>%
  group_by(Games, Year, NOC) %>%
  summarise(medals = n(),
            gold   = sum(Medal == "Gold"),
            silver = sum(Medal == "Silver"),
            bronze = sum(Medal == "Bronze"),
            .groups = "drop")

participation_noc <- summer %>%
  group_by(Games, Year, NOC) %>%
  summarise(n_athletes = n_distinct(ID),
            n_women    = n_distinct(ID[Sex == "F"]),
            n_sports   = n_distinct(Sport),
            n_events   = n_distinct(Event),
            n_entries  = n(),                       # athlete-event entries
            mean_age   = mean(Age, na.rm = TRUE),
            .groups = "drop")

# Host country (NOC code as it appears in the Kaggle data)
hosts <- tribble(
  ~Year, ~host_noc,
  1896, "GRE", 1900, "FRA", 1904, "USA", 1906, "GRE", 1908, "GBR", 1912, "SWE",
  1920, "BEL", 1924, "FRA", 1928, "NED", 1932, "USA", 1936, "GER", 1948, "GBR",
  1952, "FIN", 1956, "AUS", 1960, "ITA", 1964, "JPN", 1968, "MEX", 1972, "FRG",
  1976, "CAN", 1980, "URS", 1984, "USA", 1988, "KOR", 1992, "ESP", 1996, "USA",
  2000, "AUS", 2004, "GRE", 2008, "CHN", 2012, "GBR", 2016, "BRA",
  2020, "JPN", 2024, "FRA"   # Tokyo 2020 is coded as 2020 (held in 2021)
)

noc_games_summer <- participation_noc %>%
  left_join(medals_noc, by = c("Games", "Year", "NOC")) %>%
  mutate(across(c(medals, gold, silver, bronze), ~ replace_na(.x, 0L))) %>%
  left_join(hosts, by = "Year") %>%
  mutate(host = as.integer(!is.na(host_noc) & NOC == host_noc),
         medals_per_athlete = medals / n_athletes) %>%
  left_join(select(noc, NOC, region), by = "NOC") %>%
  select(-host_noc) %>%
  arrange(NOC, Year)

write_csv(noc_games_summer, file.path(path_processed, "noc_games_summer.csv"))
cat("noc_games_summer.csv:", nrow(noc_games_summer), "rows;",
    n_distinct(noc_games_summer$Games), "Summer Games\n")

# ---- 6. Checks ---------------------------------------------------------------------------------------
cat("\n=== Checks (expected values in parentheses) ===\n")
usa16 <- noc_games_summer %>% filter(NOC == "USA", Year == 2016)
chn12 <- noc_games_summer %>% filter(NOC == "CHN", Year == 2012)
cat("USA medals 2016:", usa16$medals, "(121: 46 gold, 37 silver, 38 bronze)\n")
cat("CHN medals 2012:", chn12$medals, "(88: 38 gold, 27 silver, 23 bronze)\n")
cat("Host rows marked (host = 1):", sum(noc_games_summer$host),
    "(one per Summer Games:", n_distinct(noc_games_summer$Games), ")\n")
if (any(noc_games_summer$Year == 2024)) {
  for (y in c(2020, 2024)) {
    r <- noc_games_summer %>% filter(NOC == "USA", Year == y)
    cat("USA medals", y, ":", r$medals, "(IOC table: 2020 = 113, 2024 = 126)\n")
  }
}
cat("Athletes with more than one Games:", sum(survival_athletes$n_games > 1),
    "of", nrow(survival_athletes), "\n")
cat("Missing Age in athlete_games (%):",
    round(mean(is.na(athlete_games$Age)) * 100, 1), "\n")
