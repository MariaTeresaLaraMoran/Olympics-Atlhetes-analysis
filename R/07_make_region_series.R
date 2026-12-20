# =============================================================================
# 07_make_region_series.R: regional Summer series for the time series analysis
#
# One row per Summer Games per region (six regions: Europe, Russia / USSR, Asia, Africa,
# Oceania, Americas), so each region is one time series. Regions come from
# 02b_make_regions.R (data/processed/noc_regions_rings.csv). "Mixed or Other" is left out
# (a handful of medals) and its medals are reported in the checks.
#
# Output in data/processed/:  region_games_summer.csv
#
# Columns:
#   Games, Year, t     the Summer Games, its year, and its order (1 = 1896; Games are indexed by
#                      edition because they are 4 years apart with gaps in 1916, 1940 and 1944)
#   region             one of the six regions
#   gold, silver, bronze, medals   medals of each type and in total, each team medal counted once
#                                  per country and event (summed over the countries of the region)
#   n_athletes, n_women, n_men     different athletes of the region at those Games
#   n_countries        countries (NOC codes) of the region at those Games
#   n_sports           different sports entered by at least one country of the region
#   n_entries          sum over the countries of the sports each entered (country-sport entries)
#   host               1 if the host country of those Games belongs to the region
#   total_athletes     athletes of all regions at those Games (size of the Games)
#   athlete_share      n_athletes / total_athletes
#
# A region with no athletes at a Games has a row of zeros (for example Africa before 1904).
# Run from the project root:  Rscript R/07_make_region_series.R
# =============================================================================
source(file.path("R", "00_setup.R"))
source(file.path("R", "00_region_colors.R"))
suppressPackageStartupMessages(library(tidyr))

# ---- 1. Events (same steps as 05_make_country_games.R) -----------------------------------
ev <- read_csv(f_events, show_col_types = FALSE)
f_ext_fixed <- file.path(path_raw, "athlete_events_2018_2024_fixed.csv")
f_ext <- if (file.exists(f_ext_fixed)) f_ext_fixed else file.path(path_raw, "athlete_events_2018_2024.csv")
if (include_extension && file.exists(f_ext)) {
  ext <- read_csv(f_ext, show_col_types = FALSE)
  stopifnot(identical(names(ev), names(ext)))
  ev <- bind_rows(ev, ext)
}
ev <- distinct(ev) %>% filter(Sport != "Art Competitions", !is.na(NOC), Season == "Summer")

# ---- 2. Region of each NOC -----------------------------------------------------------------------
f_reg <- file.path(path_processed, "noc_regions_rings.csv")
if (!file.exists(f_reg)) stop("Run R/02b_make_regions.R first (it writes noc_regions_rings.csv).")
noc_region <- read_csv(f_reg, show_col_types = FALSE) %>% select(NOC, region)
ev <- ev %>% left_join(noc_region, by = "NOC")
cat("Summer rows without a region:", sum(is.na(ev$region)), "\n")
ev <- ev %>% filter(!is.na(region))

# ---- 3. Participation by region and Games ---------------------------------------------------------
participation <- ev %>%
  group_by(Games, Year, region) %>%
  summarise(n_athletes = n_distinct(ID),
            n_women    = n_distinct(ID[Sex %in% "F"]),
            n_men      = n_distinct(ID[Sex %in% "M"]),
            n_countries = n_distinct(NOC),
            n_sports   = n_distinct(Sport),
            .groups = "drop")

entries <- ev %>%
  distinct(Games, Year, region, NOC, Sport) %>%
  count(Games, Year, region, name = "n_entries")

# ---- 4. Medals by type: each team medal once per country and event, then summed by region ------------
medals <- ev %>%
  filter(!is.na(Medal)) %>%
  distinct(Games, Year, region, NOC, Event, Medal) %>%
  count(Games, Year, region, Medal) %>%
  pivot_wider(names_from = Medal, values_from = n, values_fill = 0L) %>%
  rename_with(tolower, any_of(c("Gold", "Silver", "Bronze")))
for (m in c("gold", "silver", "bronze")) if (!m %in% names(medals)) medals[[m]] <- 0L

# ---- 5. Host region -----------------------------------------------------------------------------------------
hosts <- tribble(
  ~Year, ~host_noc,
  1896, "GRE", 1900, "FRA", 1904, "USA", 1906, "GRE", 1908, "GBR", 1912, "SWE",
  1920, "BEL", 1924, "FRA", 1928, "NED", 1932, "USA", 1936, "GER", 1948, "GBR",
  1952, "FIN", 1956, "AUS", 1960, "ITA", 1964, "JPN", 1968, "MEX", 1972, "FRG",
  1976, "CAN", 1980, "URS", 1984, "USA", 1988, "KOR", 1992, "ESP", 1996, "USA",
  2000, "AUS", 2004, "GRE", 2008, "CHN", 2012, "GBR", 2016, "BRA",
  2020, "JPN", 2024, "FRA"
) %>% left_join(noc_region, by = c("host_noc" = "NOC")) %>% rename(host_region = region)

# ---- 6. Full grid: every Summer Games x every region -------------------------------------------------------------
games <- ev %>% distinct(Games, Year) %>% arrange(Year) %>% mutate(t = row_number())
regions <- setdiff(region_levels, "Mixed or Other")

region_games <- tidyr::crossing(games, region = regions) %>%
  left_join(participation, by = c("Games", "Year", "region")) %>%
  left_join(entries, by = c("Games", "Year", "region")) %>%
  left_join(medals, by = c("Games", "Year", "region")) %>%
  left_join(hosts, by = "Year") %>%
  mutate(across(c(n_athletes, n_women, n_men, n_countries, n_sports, n_entries, gold, silver, bronze),
                ~ replace_na(as.integer(.x), 0L)),
         medals = gold + silver + bronze,
         host   = as.integer(!is.na(host_region) & region == host_region)) %>%
  group_by(Games) %>%
  mutate(total_athletes = sum(n_athletes),
         athlete_share  = n_athletes / total_athletes) %>%
  ungroup() %>%
  mutate(region = factor(region, levels = regions)) %>%
  select(Games, Year, t, region, gold, silver, bronze, medals,
         n_athletes, n_women, n_men, n_countries, n_sports, n_entries,
         host, total_athletes, athlete_share) %>%
  arrange(region, t)

write_csv(region_games, file.path(path_processed, "region_games_summer.csv"))
cat("region_games_summer.csv:", nrow(region_games), "rows;",
    n_distinct(region_games$Games), "Summer Games x", n_distinct(region_games$region), "regions\n")

# ---- 7. Checks ----------------------------------------------------------------------------------------------------
cat("\n=== Checks ===\n")
cat("Medals by region (Summer):\n")
print(region_games %>% group_by(region) %>%
        summarise(gold = sum(gold), silver = sum(silver), bronze = sum(bronze), medals = sum(medals),
                  first_games_with_athletes = if (any(n_athletes > 0)) min(Year[n_athletes > 0]) else NA_real_, .groups = "drop"))

f_cg <- file.path(path_processed, "country_games.csv")
if (file.exists(f_cg)) {
  cg <- read_csv(f_cg, show_col_types = FALSE) %>% filter(season == "Summer") %>%
    select(-any_of(c("region", "region_color"))) %>%
    left_join(noc_region, by = "NOC")
  cat("\nSummer medals in country_games.csv:", sum(cg$medals),
      "| regional table:", sum(region_games$medals),
      "| 'Mixed or Other':", sum(cg$medals[cg$region %in% "Mixed or Other"]), "\n")
}
cat("Games with exactly one host region:",
    sum(tapply(region_games$host, region_games$Games, sum) == 1), "of", n_distinct(region_games$Games), "\n")
cat("Check: USA is in Americas; Americas 2016 medals =", region_games$medals[region_games$region == "Americas" & region_games$Year == 2016], "\n")
cat("Check: Russia / USSR 1980 medals =", region_games$medals[region_games$region == "Russia / USSR" & region_games$Year == 1980], "(Moscow Games, boycott)\n")
