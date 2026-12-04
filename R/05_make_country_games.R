# =============================================================================
# 05_make_country_games.R: country-level table for the time series analysis
# (Poisson dynamic regression)
#
# Output in data/processed/:
#   country_games.csv   one row per country (NOC) per Games, Summer and Winter
#
# Columns:
#   Games, Year, season   the Games (e.g. "2016 Summer"), its year, Summer or Winter
#   NOC, country          country code as in the data, and its name
#   noc_lineage           NOC with historical codes merged (FRG -> GER, EUN/ROC/AIN -> RUS, ...)
#   n_sports              number of different sports the country entered
#   n_women, n_men        number of different athletes by sex
#   medals                Y: medals of any type (gold, silver or bronze), each team medal counted once
#   host                  1 if the country hosted those Games, 0 otherwise
#
# Only the Games a country took part in have a row (no rows with zero athletes).
# Art competitions are excluded because the IOC does not count their medals.
# Run from the project root:  Rscript R/05_make_country_games.R
# =============================================================================
source(file.path("R", "00_setup.R"))

# ---- 1. Read the events (same steps as 02_make_tables.R) -----------------------------
ev  <- read_csv(f_events, show_col_types = FALSE)
noc <- read_csv(f_noc, show_col_types = FALSE)

f_ext_fixed <- file.path(path_raw, "athlete_events_2018_2024_fixed.csv")
f_ext <- if (file.exists(f_ext_fixed)) f_ext_fixed else file.path(path_raw, "athlete_events_2018_2024.csv")
if (include_extension && file.exists(f_ext)) {
  ext <- read_csv(f_ext, show_col_types = FALSE)
  stopifnot(identical(names(ext), names(ev)))
  ev <- bind_rows(ev, ext)
  cat("Extension read from", basename(f_ext), "\n")
}
ev <- distinct(ev)

cat("Rows with missing NOC (dropped):", sum(is.na(ev$NOC)), "\n")
ev <- ev %>% filter(Sport != "Art Competitions", !is.na(NOC))

# ---- 2. Participation: sports and athletes by sex -----------------------------------------
participation <- ev %>%
  group_by(Games, Year, Season, NOC) %>%
  summarise(n_sports = n_distinct(Sport),
            n_women  = n_distinct(ID[Sex %in% "F"]),
            n_men    = n_distinct(ID[Sex %in% "M"]),
            .groups  = "drop")

# ---- 3. Medals: one Y, any medal, each team medal counted once ----------------------------
medals <- ev %>%
  filter(!is.na(Medal)) %>%
  distinct(Games, Year, Season, NOC, Event, Medal) %>%
  count(Games, Year, Season, NOC, name = "medals")

# ---- 4. Host country (NOC code as it appears in the data) ---------------------------------
hosts <- bind_rows(
  tribble(
    ~Year, ~host_noc,
    1896, "GRE", 1900, "FRA", 1904, "USA", 1906, "GRE", 1908, "GBR", 1912, "SWE",
    1920, "BEL", 1924, "FRA", 1928, "NED", 1932, "USA", 1936, "GER", 1948, "GBR",
    1952, "FIN", 1956, "AUS", 1960, "ITA", 1964, "JPN", 1968, "MEX", 1972, "FRG",
    1976, "CAN", 1980, "URS", 1984, "USA", 1988, "KOR", 1992, "ESP", 1996, "USA",
    2000, "AUS", 2004, "GRE", 2008, "CHN", 2012, "GBR", 2016, "BRA",
    2020, "JPN", 2024, "FRA"
  ) %>% mutate(Season = "Summer"),
  tribble(
    ~Year, ~host_noc,
    1924, "FRA", 1928, "SUI", 1932, "USA", 1936, "GER", 1948, "SUI", 1952, "NOR",
    1956, "ITA", 1960, "USA", 1964, "AUT", 1968, "FRA", 1972, "JPN", 1976, "AUT",
    1980, "USA", 1984, "YUG", 1988, "CAN", 1992, "FRA", 1994, "NOR", 1998, "JPN",
    2002, "USA", 2006, "ITA", 2010, "CAN", 2014, "RUS", 2018, "KOR", 2022, "CHN"
  ) %>% mutate(Season = "Winter")
)

# ---- 5. Country lineages (same rule as 02_make_tables.R) ----------------------------------
lineage_map <- c(FRG = "GER", EUN = "RUS", ROC = "RUS", AIN = "RUS",
                 TCH = "CZE", BOH = "CZE", SCG = "SRB", YUG = "SRB")
to_lineage <- function(x) {
  y <- unname(lineage_map[x])
  ifelse(is.na(y), x, y)
}

# ---- 6. Put the table together -----------------------------------------------------------------
country_games <- participation %>%
  left_join(medals, by = c("Games", "Year", "Season", "NOC")) %>%
  mutate(medals = replace_na(medals, 0L)) %>%
  left_join(hosts, by = c("Year", "Season")) %>%
  mutate(host        = as.integer(!is.na(host_noc) & NOC == host_noc),
         noc_lineage = to_lineage(NOC),
         season      = Season) %>%
  left_join(select(noc, NOC, country = region), by = "NOC") %>%
  select(Games, Year, season, NOC, country, noc_lineage,
         n_sports, n_women, n_men, medals, host) %>%
  arrange(NOC, Year, season)

write_csv(country_games, file.path(path_processed, "country_games.csv"))
cat("country_games.csv:", nrow(country_games), "rows;",
    n_distinct(country_games$NOC), "NOC codes;",
    n_distinct(country_games$Games), "Games\n")

# ---- 7. Checks -----------------------------------------------------------------------------------
cat("\n=== Checks ===\n")
chk <- function(noc_code, games, expected) {
  r <- country_games %>% filter(NOC == noc_code, Games == games)
  cat(noc_code, games, "medals:", r$medals, "(expected", expected, ")\n")
}
chk("USA", "2016 Summer", 121)
chk("CHN", "2012 Summer", 88)
chk("USA", "2020 Summer", 113)
chk("USA", "2024 Summer", 126)
chk("USA", "2018 Winter", 23)

hosts_found <- country_games %>% group_by(Games) %>% summarise(hosts = sum(host), .groups = "drop")
cat("Games with exactly one host row:", sum(hosts_found$hosts == 1), "of", nrow(hosts_found), "\n")
if (any(hosts_found$hosts != 1)) {
  cat("Games without a host row (the host may be missing from that Games, or its code differs):\n")
  print(hosts_found %>% filter(hosts != 1))
}
cat("Rows with no athletes of known sex (n_women + n_men = 0):",
    sum(country_games$n_women + country_games$n_men == 0), "\n")
cat("Summer rows:", sum(country_games$season == "Summer"),
    "| Winter rows:", sum(country_games$season == "Winter"), "\n")
