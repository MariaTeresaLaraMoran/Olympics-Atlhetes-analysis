# =============================================================================
# 03_survival.R: Kaplan-Meier curves and log-rank tests, women vs men
#
# Question: how long do Olympic careers last, and do women and men differ?
#   time   = years from the first Games until the inferred exit (or censoring)
#   status = 1 if the athlete left the Olympics (no return within 8 years),
#            0 if still possibly competing at the end of the data (censored)
#   (both come from R/02_make_tables.R -> data/processed/survival_athletes.csv)
#
# Two groups of athletes:
#   - all sports
#   - artistic gymnastics only (debut_sport == "Gymnastics"; rhythmic gymnastics
#     and trampolining are separate sports in the data and are not included)
#
# Run order: R/01c_link_athlete_ids.R, then R/02_make_tables.R, then this script.
# Output: outputs/survival/ (PNG curves, km_summary.csv, logrank_sex.csv)
# =============================================================================
source(file.path("R", "00_setup.R"))

suppressPackageStartupMessages({
  library(survival)
  library(ggplot2)
})

f_surv <- file.path(path_processed, "survival_athletes.csv")
if (!file.exists(f_surv)) stop("Run R/02_make_tables.R first (", f_surv, " not found).")
dir_out <- file.path(path_outputs, "survival")
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

sa <- read_csv(f_surv, show_col_types = FALSE) %>%
  filter(Sex %in% c("F", "M"), !is.na(time_years))

cat("Athletes:", nrow(sa), "| exits:", sum(sa$status), "| censored:", sum(sa$status == 0), "\n")

groups <- list(
  "All sports"          = sa,
  "Artistic gymnastics" = filter(sa, debut_sport == "Gymnastics")
)
sex_labels <- c(F = "Women", M = "Men")
sex_colors <- c(Women = "#DF0024", Men = "#0085C7")      # ring red and blue

# ---- Kaplan-Meier and log-rank for one group --------------------------------------------------
fit_group <- function(d) {
  d <- mutate(d, Sex = factor(Sex, levels = c("F", "M")))
  list(fit = survfit(Surv(time_years, status) ~ Sex, data = d),
       lr  = survdiff(Surv(time_years, status) ~ Sex, data = d),
       d   = d)
}
fits <- lapply(groups, fit_group)

# ---- Log-rank test table ------------------------------------------------------------------------------
logrank_tab <- bind_rows(lapply(names(fits), function(g) {
  lr <- fits[[g]]$lr
  tibble(group = g,
         n_women = lr$n[1], n_men = lr$n[2],
         exits_women = lr$obs[1], exits_men = lr$obs[2],
         expected_women = round(lr$exp[1], 1), expected_men = round(lr$exp[2], 1),
         chisq = round(lr$chisq, 2), df = 1,
         p_value = signif(1 - pchisq(lr$chisq, df = 1), 3))
}))
cat("\n=== Log-rank test: women vs men ===\n")
print(as.data.frame(logrank_tab))
write_csv(logrank_tab, file.path(dir_out, "logrank_sex.csv"))

# ---- Survival at 4, 8, 12 and 16 years and median ------------------------------------------------------
km_tab <- bind_rows(lapply(names(fits), function(g) {
  fit <- fits[[g]]$fit
  sm  <- summary(fit, times = c(4, 8, 12, 16), extend = TRUE)
  tibble(group = g,
         Sex   = unname(sex_labels[sub("Sex=", "", as.character(sm$strata))]),
         years = sm$time,
         share_still_competing = round(sm$surv, 3),
         lower_95 = round(sm$lower, 3), upper_95 = round(sm$upper, 3),
         athletes_at_risk = sm$n.risk)
}))
cat("\n=== Share of athletes still competing after t years (Kaplan-Meier) ===\n")
print(as.data.frame(km_tab))
write_csv(km_tab, file.path(dir_out, "km_summary.csv"))

# median career length (first time the curve falls to 0.5 or below)
medians <- bind_rows(lapply(names(fits), function(g) {
  tb <- summary(fits[[g]]$fit)$table
  tibble(group = g, Sex = unname(sex_labels[sub("Sex=", "", rownames(tb))]), median_years = unname(tb[, "median"]))
}))
cat("\n=== Median time until exit (years; NA = the curve never falls to 50%) ===\n")
print(as.data.frame(medians))

# ---- Curves -----------------------------------------------------------------------------------------------------
curve_data <- function(fit, g) {
  st <- rep(names(fit$strata), fit$strata)
  out <- tibble(Sex = unname(sex_labels[sub("Sex=", "", st)]), time = fit$time, surv = fit$surv)
  bind_rows(tibble(Sex = unique(out$Sex), time = 0, surv = 1), out) %>%
    mutate(group = g)
}
curves <- bind_rows(lapply(names(fits), function(g) curve_data(fits[[g]]$fit, g))) %>%
  mutate(Sex = factor(Sex, levels = c("Women", "Men")))

plot_curve <- function(g) {
  p  <- logrank_tab$p_value[logrank_tab$group == g]
  ptxt <- ifelse(p < 0.0001, "log-rank p < 0.0001", paste0("log-rank p = ", format(p, digits = 3)))
  ggplot(filter(curves, group == g), aes(time, surv, color = Sex)) +
    geom_step(linewidth = 1.2) +
    scale_color_manual(values = sex_colors, name = NULL) +
    scale_x_continuous(breaks = seq(0, 40, 4)) +
    scale_y_continuous(labels = scales::percent) +
    coord_cartesian(xlim = c(0, 40), ylim = c(0, 1)) +
    annotate("text", x = 38, y = 0.95, label = ptxt, hjust = 1, size = 4) +
    labs(x = "Years since the first Games", y = "Share still competing",
         title = paste0("Olympic career length by sex: ", tolower(g))) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom")
}
for (g in names(groups)) {
  fn <- paste0("km_sex_", gsub(" ", "_", tolower(g)), ".png")
  ggsave(file.path(dir_out, fn), plot_curve(g), width = 8, height = 5, dpi = 300, bg = "transparent")
  cat("Saved:", file.path(dir_out, fn), "\n")
}
print(plot_curve("All sports"))
print(plot_curve("Artistic gymnastics"))

# =============================================================================
# Artistic gymnastics: Latin America vs other countries, by sex
# latam = 1 if the NOC of the first Games is Latin American (list in R/02_make_tables.R).
# One log-rank test per sex (women and men are not mixed).
# =============================================================================
if (!"latam" %in% names(sa)) stop("Re-run R/02_make_tables.R: survival_athletes.csv has no latam column.")
gym <- filter(sa, debut_sport == "Gymnastics") %>%
  mutate(latam_group = factor(ifelse(latam == 1, "Latin America", "Other countries"),
                              levels = c("Latin America", "Other countries")))

lat_lr <- list(); lat_km <- list(); lat_curves <- list()
for (sx in c("F", "M")) {
  d   <- filter(gym, Sex == sx)
  fit <- survfit(Surv(time_years, status) ~ latam_group, data = d)
  lr  <- survdiff(Surv(time_years, status) ~ latam_group, data = d)
  lab <- unname(sex_labels[sx])
  lat_lr[[lab]] <- tibble(sex = lab,
    n_latam = lr$n[1], n_other = lr$n[2],
    exits_latam = lr$obs[1], exits_other = lr$obs[2],
    expected_latam = round(lr$exp[1], 1), expected_other = round(lr$exp[2], 1),
    chisq = round(lr$chisq, 2), df = 1, p_value = signif(1 - pchisq(lr$chisq, df = 1), 3))
  sm <- summary(fit, times = c(4, 8, 12), extend = TRUE)
  lat_km[[lab]] <- tibble(sex = lab, region = sub("latam_group=", "", as.character(sm$strata)),
    years = sm$time, share_still_competing = round(sm$surv, 3),
    lower_95 = round(sm$lower, 3), upper_95 = round(sm$upper, 3), athletes_at_risk = sm$n.risk)
  st <- rep(names(fit$strata), fit$strata)
  cv <- tibble(region = sub("latam_group=", "", st), time = fit$time, surv = fit$surv)
  lat_curves[[lab]] <- bind_rows(tibble(region = unique(cv$region), time = 0, surv = 1), cv) %>%
    mutate(sex = lab)
}
lat_lr <- bind_rows(lat_lr); lat_km <- bind_rows(lat_km); lat_curves <- bind_rows(lat_curves)
cat("\n=== Artistic gymnastics: Latin America vs other countries (log-rank, by sex) ===\n")
print(as.data.frame(lat_lr))
cat("\n=== Share still competing ===\n"); print(as.data.frame(lat_km))
write_csv(lat_lr, file.path(dir_out, "logrank_latam_gymnastics.csv"))
write_csv(lat_km, file.path(dir_out, "km_latam_gymnastics.csv"))

p_lat <- ggplot(mutate(lat_curves, sex = factor(sex, levels = c("Women", "Men"))),
                aes(time, surv, color = region)) +
  geom_step(linewidth = 1.2) + facet_wrap(~ sex) +
  scale_color_manual(values = c("Latin America" = "#009F3D", "Other countries" = "#7B3FA0"), name = NULL) +
  scale_x_continuous(breaks = seq(0, 40, 4)) + scale_y_continuous(labels = scales::percent) +
  coord_cartesian(xlim = c(0, 24), ylim = c(0, 1)) +
  labs(x = "Years since the first Games", y = "Share still competing",
       title = "Artistic gymnastics: Latin America vs other countries") +
  theme_minimal(base_size = 13) + theme(legend.position = "bottom")
ggsave(file.path(dir_out, "km_latam_gymnastics.png"), p_lat, width = 9, height = 5, dpi = 300, bg = "transparent")
cat("Saved:", file.path(dir_out, "km_latam_gymnastics.png"), "\n")
print(p_lat)

# =============================================================================
# Cox proportional hazards model
#   h(t | x) = h0(t) * exp(b1 Sex + b2 Latin America + b3 age at debut (per 10 years) [+ b4 Winter])
# exp(b) is the hazard ratio of leaving the Olympics: above 1 = leaves sooner, below 1 = stays longer.
# Times are multiples of 4 years, so there are many ties (Efron method). Athletes without age at debut are dropped.
# =============================================================================
cox_data <- function(d) {
  d %>% filter(!is.na(age_debut)) %>%
    mutate(Sex = factor(Sex, levels = c("M", "F"), labels = c("Men", "Women")),   # reference = men
           latam = factor(latam, levels = c(0, 1), labels = c("Other", "Latin America")),
           age10 = age_debut / 10,
           winter = factor(debut_season, levels = c("Summer", "Winter")))
}
hr_table <- function(fit, model) {
  sm <- summary(fit)
  tibble(model = model, term = rownames(sm$coefficients),
         hazard_ratio = round(sm$conf.int[, "exp(coef)"], 3),
         lower_95 = round(sm$conf.int[, "lower .95"], 3),
         upper_95 = round(sm$conf.int[, "upper .95"], 3),
         p_value = signif(sm$coefficients[, "Pr(>|z|)"], 3))
}
d_all <- cox_data(sa)
d_gym <- cox_data(filter(sa, debut_sport == "Gymnastics"))

cox_all <- coxph(Surv(time_years, status) ~ Sex + latam + age10 + winter, data = d_all)
cox_gym <- coxph(Surv(time_years, status) ~ Sex + latam + age10, data = d_gym)
cox_gym_int <- coxph(Surv(time_years, status) ~ Sex * latam + age10, data = d_gym)

cox_tab <- bind_rows(hr_table(cox_all, "All sports"),
                     hr_table(cox_gym, "Artistic gymnastics"),
                     hr_table(cox_gym_int, "Artistic gymnastics, with Sex x Latin America"))
cat("\n=== Cox proportional hazards: hazard ratios of leaving ===\n"); print(as.data.frame(cox_tab))
write_csv(cox_tab, file.path(dir_out, "cox_hazard_ratios.csv"))

# proportional hazards assumption (Schoenfeld residuals)
zph_tab <- bind_rows(lapply(list("All sports" = cox_all, "Artistic gymnastics" = cox_gym), function(f) {
  z <- cox.zph(f)$table
  tibble(term = rownames(z), chisq = round(z[, "chisq"], 2), p_value = signif(z[, "p"], 3))
}), .id = "model")
cat("\n=== Test of proportional hazards (cox.zph) ===\n"); print(as.data.frame(zph_tab))
write_csv(zph_tab, file.path(dir_out, "cox_ph_test.csv"))
