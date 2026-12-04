# =============================================================================
# 06_eda_country_games.R: exploratory analysis for the time series
# (Poisson dynamic regression of medals per country)
#
# Input:  data/processed/country_games.csv   (R/05_make_country_games.R)
# Output: outputs/time_series_eda/  (tables as csv, plots as png)
#
# What it looks at, in order:
#   1. How many Games each country has (series length), Summer and Winter
#   2. Medals over time for the leading countries (host years in red)
#   3. Count behavior: mean, variance, zeros, Poisson dispersion
#   4. Autocorrelation (ACF and PACF) of each series
#   5. Predictors: correlations between medals, women, men, sports and host
#   6. Gaps in the calendar of Games
#
# The country is the NOC lineage (FRG with GER, EUN/ROC/AIN with RUS, ...), so
# the series continue through historical changes. URS and GDR stay separate.
# Summer and Winter are kept apart: each is its own series with its own spacing.
# Run from the project root:  Rscript R/06_eda_country_games.R
# =============================================================================
source(file.path("R", "00_setup.R"))

f_in <- file.path(path_processed, "country_games.csv")
if (!file.exists(f_in)) stop("Run R/05_make_country_games.R first.")
out_dir <- file.path(path_outputs, "time_series_eda")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cg <- read_csv(f_in, show_col_types = FALSE)

# One row per country lineage per Games (a few historical codes can share a Games)
ts_data <- cg %>%
  group_by(Games, Year, season, country = noc_lineage) %>%
  summarise(n_sports = max(n_sports), n_women = sum(n_women), n_men = sum(n_men),
            medals = sum(medals), host = max(host), .groups = "drop") %>%
  mutate(n_athletes = n_women + n_men) %>%
  group_by(Games) %>%
  mutate(total_athletes_games = sum(n_athletes),   # athletes of all countries at those Games
         total_medals_games   = sum(medals),       # medals awarded at those Games
         athlete_share        = n_athletes / total_athletes_games) %>%
  ungroup() %>%
  arrange(season, country, Year)
cat("Rows in country_games.csv:", nrow(cg), "| rows after merging lineages:", nrow(ts_data), "\n")

# ---- 1. Length of the series -----------------------------------------------------------------
series_summary <- ts_data %>%
  group_by(season, country) %>%
  summarise(n_games = n(), first_year = min(Year), last_year = max(Year),
            total_medals = sum(medals), games_with_medal = sum(medals > 0),
            mean_medals = mean(medals),
            mean_athletes = mean(n_athletes),
            n_male = sum(n_men), n_female = sum(n_women),
            n_athletes = sum(n_athletes), .groups = "drop") %>%
  select(season, country, n_games, first_year, last_year, total_medals,
         games_with_medal, mean_medals, n_athletes, n_male, n_female, mean_athletes) %>%
  arrange(season, desc(total_medals))
# n_athletes, n_male, n_female: athlete participations summed over all the Games of the
# country (an athlete at three Games counts three times); mean_athletes: per Games.
write_csv(series_summary, file.path(out_dir, "1_series_summary.csv"))

cat("\n=== 1. Series length ===\n")
for (s in c("Summer", "Winter")) {
  x <- filter(series_summary, season == s)
  cat(s, ": ", nrow(x), " countries; with at least 10 Games: ", sum(x$n_games >= 10),
      "; 15: ", sum(x$n_games >= 15), "; 20: ", sum(x$n_games >= 20),
      "; with a medal in at least 10 Games: ", sum(x$games_with_medal >= 10), "\n", sep = "")
  cat("Top countries by medals (at least 10 Games):\n")
  print(as.data.frame(head(filter(x, n_games >= 10), 10)), row.names = FALSE)
}

top_summer <- series_summary %>% filter(season == "Summer", n_games >= 10) %>% slice_head(n = 8) %>% pull(country)
top_winter <- series_summary %>% filter(season == "Winter", n_games >= 10) %>% slice_head(n = 8) %>% pull(country)

# ---- 2. Medals over time ---------------------------------------------------------------------------
plot_series <- function(season_name, countries, file) {
  d <- filter(ts_data, season == season_name)
  png(file, width = 1500, height = 400 * ceiling(length(countries) / 2), res = 120)
  par(mfrow = c(ceiling(length(countries) / 2), 2), mar = c(3, 4, 2, 1))
  for (cn in countries) {
    x <- filter(d, country == cn)
    plot(x$Year, x$medals, type = "b", pch = 19, xlab = "", ylab = "Medals",
         main = paste(cn, season_name, "(red = host)"), xlim = range(d$Year))
    points(x$Year[x$host == 1], x$medals[x$host == 1], col = "red", pch = 19, cex = 1.8)
    abline(v = c(1980, 1984), lty = 3, col = "grey50")   # boycott Games
  }
  dev.off()
}
plot_series("Summer", top_summer, file.path(out_dir, "2_medals_over_time_summer.png"))
plot_series("Winter", top_winter, file.path(out_dir, "2_medals_over_time_winter.png"))

# ---- 3. Count behavior --------------------------------------------------------------------------------------
# A Poisson variable has variance = mean. Raw variance over time is inflated by trends,
# so we also fit a simple Poisson regression with the predictors and report the
# Pearson dispersion (near 1 is fine, much larger than 1 means overdispersion)
# and the lag-1 correlation of its residuals (autocorrelation left over).
# Model A: women, men, sports and host. Model B: the country's athletes, the athletes of
# all countries at those Games, and host (medals are shared among all competitors).
one_fit <- function(d, form) {
  f <- tryCatch(suppressWarnings(glm(form, family = poisson, data = d)), error = function(e) NULL)
  if (is.null(f)) return(c(NA_real_, NA_real_))
  r <- residuals(f, type = "pearson")
  c(sum(r^2) / f$df.residual, cor(r[-1], r[-length(r)]))
}
fit_check <- function(d) {
  d <- arrange(d, Year)
  out <- tibble(dispersion_A = NA_real_, resid_lag1_A = NA_real_,
                dispersion_B = NA_real_, resid_lag1_B = NA_real_)
  if (nrow(d) < 12) return(out)
  a <- one_fit(d, medals ~ n_women + n_men + n_sports + host)
  b <- one_fit(d, medals ~ n_athletes + total_athletes_games + host)
  tibble(dispersion_A = a[1], resid_lag1_A = a[2], dispersion_B = b[1], resid_lag1_B = b[2])
}

count_behavior <- bind_rows(
  lapply(list(list("Summer", top_summer), list("Winter", top_winter)), function(z) {
    d <- filter(ts_data, season == z[[1]], country %in% z[[2]])
    d %>% group_by(season, country) %>%
      group_modify(~ bind_cols(
        tibble(n_games = nrow(.x), mean_medals = mean(.x$medals), var_medals = var(.x$medals),
               share_zeros = mean(.x$medals == 0), poisson_zeros = exp(-mean(.x$medals))),
        fit_check(.x))) %>% ungroup()
  }))
write_csv(count_behavior, file.path(out_dir, "3_count_behavior.csv"))

pooled <- ts_data %>% group_by(season) %>%
  summarise(rows = n(), mean_medals = mean(medals), var_medals = var(medals),
            share_zeros = mean(medals == 0), poisson_zeros = exp(-mean(medals)), .groups = "drop")
write_csv(pooled, file.path(out_dir, "3_count_behavior_pooled.csv"))

cat("\n=== 3. Count behavior ===\n")
cat("All countries pooled (zeros: observed against what one Poisson predicts):\n")
print(as.data.frame(pooled), row.names = FALSE)
cat("\nLeading countries (Pearson dispersion and lag-1 residual correlation of two Poisson fits;")
cat(" A = women, men, sports, host; B = country athletes, athletes of all countries, host):\n")
print(as.data.frame(mutate(count_behavior, across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ---- 4. Autocorrelation ---------------------------------------------------------------------------------------------
plot_acf <- function(season_name, countries, file) {
  png(file, width = 1400, height = 330 * length(countries), res = 120)
  par(mfrow = c(length(countries), 2), mar = c(3, 4, 2, 1))
  for (cn in countries) {
    x <- ts_data %>% filter(season == season_name, country == cn) %>% arrange(Year) %>% pull(medals)
    acf(x, lag.max = 8, main = paste(cn, season_name, "ACF"))
    pacf(x, lag.max = 8, main = paste(cn, season_name, "PACF"))
  }
  dev.off()
}
acf_summer <- head(top_summer[top_summer %in% (series_summary %>% filter(season == "Summer", n_games >= 15) %>% pull(country))], 6)
acf_winter <- head(top_winter[top_winter %in% (series_summary %>% filter(season == "Winter", n_games >= 15) %>% pull(country))], 6)
plot_acf("Summer", acf_summer, file.path(out_dir, "4_acf_pacf_summer.png"))
plot_acf("Winter", acf_winter, file.path(out_dir, "4_acf_pacf_winter.png"))

lag1 <- ts_data %>%
  filter((season == "Summer" & country %in% acf_summer) | (season == "Winter" & country %in% acf_winter)) %>%
  group_by(season, country) %>% arrange(Year, .by_group = TRUE) %>%
  summarise(n_games = n(), lag1_cor = cor(medals[-1], medals[-n()]), .groups = "drop")
write_csv(lag1, file.path(out_dir, "4_lag1_correlation.csv"))
cat("\n=== 4. Lag-1 correlation of medals (one Games to the next, same season) ===\n")
print(as.data.frame(mutate(lag1, lag1_cor = round(lag1_cor, 2))), row.names = FALSE)

# ---- 5. Predictors --------------------------------------------------------------------------------------------------------------
vars <- c("medals", "n_athletes", "total_athletes_games", "n_women", "n_men", "n_sports", "host")
cors <- bind_rows(lapply(c("Summer", "Winter"), function(s) {
  m <- cor(as.matrix(filter(ts_data, season == s)[, vars]), method = "spearman")
  data.frame(season = s, variable = rownames(m), round(m, 2), row.names = NULL)
}))
write_csv(cors, file.path(out_dir, "5_predictor_correlations_spearman.csv"))
cat("\n=== 5. Spearman correlations between medals and the predictors (all countries, all Games) ===\n")
print(cors, row.names = FALSE)

png(file.path(out_dir, "5_medals_vs_athletes.png"), width = 1400, height = 650, res = 120)
par(mfrow = c(1, 2))
for (s in c("Summer", "Winter")) {
  d <- filter(ts_data, season == s)
  plot(log1p(d$n_athletes), log1p(d$medals), pch = 19, col = rgb(0, 0, 0, 0.25),
       xlab = "log(1 + athletes)", ylab = "log(1 + medals)", main = s)
  points(log1p(d$n_athletes[d$host == 1]), log1p(d$medals[d$host == 1]), col = "red", pch = 19)
}
dev.off()

# ---- 6. Calendar of Games -----------------------------------------------------------------------------------------------------
cat("\n=== 6. Games in the data ===\n")
for (s in c("Summer", "Winter")) {
  yrs <- sort(unique(ts_data$Year[ts_data$season == s]))
  cat(s, ":", length(yrs), "Games:", paste(yrs, collapse = " "), "\n")
  cat("  Gaps longer than 4 years:", paste(yrs[-1][diff(yrs) > 4], collapse = " "), "(year after the gap)\n")
}
cat("\nFiles saved in", out_dir, "\n")
