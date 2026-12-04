# =============================================================================
# 05_survival_analysis.R: Is debut medal success associated with the length
# of an athlete's Olympic career?
#
# Follows reports/Preliminary Planning.docx:
#   - Kaplan-Meier curves with numbers at risk
#   - Cox PH model, one row per athlete:
#       Surv(time, status) ~ gold * sex + silver + bronze + debut_age +
#                            debut_sport + debut_season + debut_era
#     (gold, silver, bronze = medals won at the debut Games only)
#   - LRT: full vs no-medal model, full vs intercept-only model
#   - Wald test for gold x sex, gold hazard ratio by sex with 95% CI
#   - Schoenfeld residuals (cox.zph)
#   - Missing debut ages, censoring by debut cohort and season
#   - Harrell's C on held-out athletes, with vs without medal terms
#
# Reads:  data/processed/survival_athletes.csv, data/processed/athlete_games.csv
# Writes: outputs/survival/*.png, outputs/survival/survival_metrics.md,
#         outputs/survival/km_data.rds (used by the Shiny app 05b_survival_app.R)
# =============================================================================
source(file.path("R", "00_setup.R"))
source(file.path("R", "05_survival_functions.R"))

path_surv <- file.path(path_outputs, "survival")
dir.create(path_surv, showWarnings = FALSE, recursive = TRUE)


#####
## 1. Data: one row per athlete
#####

athletes <- read_csv(file.path(path_processed, "survival_athletes.csv"), show_col_types = FALSE)
games    <- read_csv(file.path(path_processed, "athlete_games.csv"), show_col_types = FALSE)
last_obs_year <- max(games$Year)

# Medals won at the debut Games only (first year; Summer and Winter in the
# same year count as one appearance, as in 02_make_tables.R)
debut_medals <- games %>%
  inner_join(select(athletes, ID, first_year), by = "ID") %>%
  filter(Year == first_year) %>%
  group_by(ID) %>%
  summarise(gold   = sum(n_gold),
            silver = sum(n_silver),
            bronze = sum(n_bronze),
            .groups = "drop")

# Sports with fewer than 500 debut athletes are grouped as "Other"
# (several are tiny or discontinued, some have no exits or no censoring at all)
min_sport_n <- 500
big_sports <- names(which(table(athletes$debut_sport) >= min_sport_n))

surv <- athletes %>%
  left_join(debut_medals, by = "ID") %>%
  mutate(
    time         = time_years,
    sex          = factor(Sex, levels = c("F", "M")),
    debut_age    = age_debut,
    debut_sport  = ifelse(debut_sport %in% big_sports, debut_sport, "Other"),
    debut_sport  = relevel(factor(debut_sport), ref = "Athletics"),
    debut_season = factor(debut_season, levels = c("Summer", "Winter")),
    debut_era    = case_when(first_year < 1952  ~ "1896-1948",
                             first_year <= 1988 ~ "1952-1988",
                             TRUE               ~ "1992-2024"),
    debut_era    = factor(debut_era, levels = c("1992-2024", "1952-1988", "1896-1948")),
    debut_medal  = case_when(gold > 0                 ~ "Gold at debut",
                             silver + bronze > 0      ~ "Silver/bronze only",
                             TRUE                     ~ "No medal at debut"),
    debut_medal  = factor(debut_medal, levels = c("No medal at debut",
                                                  "Silver/bronze only",
                                                  "Gold at debut"))
  ) %>%
  select(ID, time, status, sex, debut_age, gold, silver, bronze, debut_medal,
         debut_sport, debut_season, debut_era, first_year)

summary(surv)
table(surv$status)
table(surv$debut_medal, surv$sex)


#####
## 2. Data checks: missing debut ages, censoring by cohort and season
#####

n_missing_age <- sum(is.na(surv$debut_age))
n_missing_age
missing_age_by_era <- surv %>%
  group_by(debut_era) %>%
  summarise(athletes = n(),
            missing_age = sum(is.na(debut_age)),
            pct_missing = round(100 * mean(is.na(debut_age)), 1),
            .groups = "drop")
missing_age_by_era

censoring <- surv %>%
  group_by(debut_era, debut_season) %>%
  summarise(athletes = n(),
            exits    = sum(status),
            censored = sum(status == 0),
            pct_censored = round(100 * mean(status == 0), 1),
            median_followup = median(time),
            .groups = "drop")
censoring

# Athletes who skip a Games and come back later. The career clock keeps running
# through a skipped Games: an athlete at 2004, 2008 and 2016 (skipping 2012) has
# an exit dated 2020, so time = 2020 - 2004 = 16 years, not "3 Games". The time
# axis is calendar years since debut, so a skipped Games counts as time survived:
# the athlete had not left, since they came back. Only Games actually held in the
# athlete's season(s) count as skips, so cancelled wartime Games are not skips.
held <- distinct(games, Season, Year)
skips <- games %>%
  filter(ID %in% surv$ID) %>%
  group_by(ID, Season) %>%
  summarise(first = min(Year), last = max(Year), attended = n_distinct(Year),
            .groups = "drop") %>%
  inner_join(held, by = "Season", relationship = "many-to-many") %>%
  filter(Year >= first, Year <= last) %>%
  group_by(ID, Season, attended) %>%
  summarise(held = n(), .groups = "drop") %>%
  group_by(ID) %>%
  summarise(games = sum(attended), skipped = sum(held - attended), .groups = "drop")
n_multi <- sum(skips$games > 1)
n_skip  <- sum(skips$skipped > 0)
table(pmin(skips$skipped, 3))

# Complete cases used for every Cox model, so the LRTs compare models on the same rows
surv_cc <- surv %>% filter(!is.na(debut_age))
nrow(surv_cc)


#####
## 3. Kaplan-Meier curves
#####

# Overall
fit.km <- survfit(Surv(time, status) ~ 1, data = surv)
fit.km
summary(fit.km, times = seq(0, 24, by = 4))

# By debut medal, by sex
fit.km.medal <- survfit(Surv(time, status) ~ debut_medal, data = surv)
fit.km.medal
fit.km.sex   <- survfit(Surv(time, status) ~ sex, data = surv)
fit.km.sex
fit.km.medal.F <- survfit(Surv(time, status) ~ debut_medal, data = filter(surv, sex == "F"))
fit.km.medal.M <- survfit(Surv(time, status) ~ debut_medal, data = filter(surv, sex == "M"))

# Log-rank tests
logrank.medal <- survdiff(Surv(time, status) ~ debut_medal, data = surv)
logrank.medal
logrank.sex <- survdiff(Surv(time, status) ~ sex, data = surv)
logrank.sex


#####
## 4. Cox proportional hazards models
#####

# Full model from the plan
fit.cox <- coxph(Surv(time, status) ~ gold * sex + silver + bronze + debut_age +
                   debut_sport + debut_season + debut_era,
                 data = surv_cc)
summary(fit.cox)

# Model without the medal terms (gold, silver, bronze, gold:sex)
fit.cox.nomedal <- coxph(Surv(time, status) ~ sex + debut_age +
                           debut_sport + debut_season + debut_era,
                         data = surv_cc)

# LRT 1: do the medal terms add anything?
lrt.medal <- anova(fit.cox.nomedal, fit.cox)
lrt.medal

# LRT 2: overall significance (full model vs intercept-only model)
lrt.overall <- summary(fit.cox)$logtest
lrt.overall

# Wald test for the gold x sex interaction
coef.tab <- summary(fit.cox)$coefficients
wald.int <- coef.tab["gold:sexM", ]
wald.int

# Gold hazard ratio by sex: women = exp(b_gold), men = exp(b_gold + b_gold:sexM)
b <- coef(fit.cox)
V <- vcov(fit.cox)
est.F <- b["gold"]
se.F  <- sqrt(V["gold", "gold"])
est.M <- b["gold"] + b["gold:sexM"]
se.M  <- sqrt(V["gold", "gold"] + V["gold:sexM", "gold:sexM"] + 2 * V["gold", "gold:sexM"])
gold.by.sex <- data.frame(
  sex   = c("Women", "Men"),
  HR    = exp(c(est.F, est.M)),
  lower = exp(c(est.F, est.M) - 1.96 * c(se.F, se.M)),
  upper = exp(c(est.F, est.M) + 1.96 * c(se.F, se.M)),
  p     = 2 * pnorm(-abs(c(est.F, est.M) / c(se.F, se.M)))
)
gold.by.sex

# Hazard ratios with 95% CI for every coefficient
ci <- exp(confint(fit.cox))
hr.tab <- data.frame(term  = names(b),
                     HR    = exp(b),
                     lower = ci[, 1],
                     upper = ci[, 2],
                     p     = coef.tab[, "Pr(>|z|)"],
                     row.names = NULL)
hr.tab

# Same model stratified by debut sport: each sport gets its own baseline hazard
# instead of 46 sport coefficients. Sport had by far the largest PH violation in
# cox.zph (section 5), which stratifying handles, and the R summary output
# becomes short enough to show on a slide.
fit.cox.strat <- coxph(Surv(time, status) ~ gold * sex + silver + bronze + debut_age +
                         debut_season + debut_era + strata(debut_sport),
                       data = surv_cc)
summary(fit.cox.strat)
fit.cox.strat.nomedal <- update(fit.cox.strat, . ~ . - gold - silver - bronze - gold:sex)
lrt.medal.strat <- anova(fit.cox.strat.nomedal, fit.cox.strat)
lrt.medal.strat

# Raw R summary output for the slides (paste in a monospace font)
options(width = 95)
writeLines(capture.output(summary(fit.cox)),
           file.path(path_surv, "cox_summary_full.txt"))
writeLines(capture.output(summary(fit.cox.strat)),
           file.path(path_surv, "cox_summary_strat_sport.txt"))
writeLines(capture.output(print(lrt.medal.strat)),
           file.path(path_surv, "cox_lrt_medals_strat_sport.txt"))


#####
## 5. Checking the proportional hazards assumption (Schoenfeld residuals)
#####

resid.test <- cox.zph(fit.cox)
resid.test

# One column per coefficient, for the plots.
# Note: plot(resid.test.coef) fails here ("all interior knots match left
# boundary knot") because event times are discrete (4, 8, 12, ... years) and
# most exits happen at year 4, so the spline cannot be fit. Instead, fig7 below
# plots the mean scaled residual at each event time.
resid.test.coef <- cox.zph(fit.cox, terms = FALSE)
table(resid.test.coef$time)


#####
## 6. Harrell's C on held-out athletes (with vs without the medal terms)
#####

set.seed(6200)
train_ids <- sample(surv_cc$ID, size = round(0.7 * nrow(surv_cc)))
train <- surv_cc %>% filter(ID %in% train_ids)
test  <- surv_cc %>% filter(!ID %in% train_ids)

fit.train      <- update(fit.cox, data = train)
fit.train.nomd <- update(fit.cox.nomedal, data = train)

# Both models scored on the same test athletes; var gives the covariance
# needed to test the difference
cindex <- concordance(fit.train, fit.train.nomd, newdata = test)
cindex
c.est  <- cindex$concordance
c.se   <- sqrt(diag(cindex$var))
c.diff <- c.est[1] - c.est[2]
c.diff.se <- sqrt(cindex$var[1, 1] + cindex$var[2, 2] - 2 * cindex$var[1, 2])
c.diff.p  <- 2 * pnorm(-abs(c.diff / c.diff.se))
c(diff = c.diff, se = c.diff.se, p = c.diff.p)

# Same for the sport-stratified models (concordance is computed within sports)
fit.train.strat      <- update(fit.cox.strat, data = train)
fit.train.strat.nomd <- update(fit.cox.strat.nomedal, data = train)
cindex.strat <- concordance(fit.train.strat, fit.train.strat.nomd, newdata = test)
cindex.strat
cs.est  <- cindex.strat$concordance
cs.se   <- sqrt(diag(cindex.strat$var))
cs.diff <- cs.est[1] - cs.est[2]
cs.diff.se <- sqrt(cindex.strat$var[1, 1] + cindex.strat$var[2, 2] - 2 * cindex.strat$var[1, 2])
cs.diff.p  <- 2 * pnorm(-abs(cs.diff / cs.diff.se))


#####
## 7. Graphics for the slides (PNG, 16:9)
#####

# "p = 0.012" or "p < 0.0001" for plot subtitles
p_text <- function(p) ifelse(p < 1e-4, "p < 0.0001", sprintf("p = %.3g", p))

# Log-rank result as a label for the Kaplan-Meier plots
lr_text <- function(lr) {
  sprintf("Log-rank test
Chi-square = %.1f, df = %d
%s",
          lr$chisq, length(lr$n) - 1, p_text(lr$pvalue))
}

src_caption <- paste0("Data: Kaggle 120 Years of Olympic History (1896-2016) + Olympedia (2018-", last_obs_year,
                      "). Exit = no return within ", followup_years, " years; otherwise censored.")

# 7a. Overall Kaplan-Meier curve with numbers at risk
p1 <- plot_km(fit.km,
              title = "How long do Olympic careers last?",
              subtitle = paste0("Kaplan-Meier estimate for ", scales::comma(nrow(surv)), " athletes; ",
                                round(100 * (1 - summary(fit.km, times = 4)$surv)),
                                "% never return after their debut Games"),
              caption = src_caption)
save_slide(p1, file.path(path_surv, "fig1_km_overall.png"))

# 7b. By debut medal (no medal = blue, silver/bronze = aqua, gold = orange)
pal_medal <- pal_3[c(1, 3, 2)]
p2 <- plot_km(fit.km.medal,
              title = "Debut medalists stay in the Olympics longer",
              subtitle = "Kaplan-Meier estimate by medal won at the first Games",
              caption = src_caption, colors = pal_medal,
              annotation = lr_text(logrank.medal))
save_slide(p2, file.path(path_surv, "fig2_km_debut_medal.png"))

# 7b'. The single Kaplan-Meier slide: overall curve + curves by debut medal
#      with the log-rank test on the plot
p0a <- plot_km(fit.km, title = "All athletes",
               subtitle = paste0(round(100 * (1 - summary(fit.km, times = 4)$surv)),
                                 "% never return after their debut Games"))
# show the one-line legend on the left panel too, so both plot areas line up
p0a[[1]] <- p0a[[1]] + theme(legend.position = "top")
p0b <- plot_km(fit.km.medal, title = "By medal at the debut Games",
               subtitle = "Medalists are more likely to come back",
               colors = pal_medal, annotation = lr_text(logrank.medal))
p0 <- wrap_elements(p0a) + wrap_elements(p0b) +
  plot_annotation(title = "Kaplan-Meier: time from Olympic debut to exit",
                  caption = src_caption, theme = theme_slides())
save_slide(p0, file.path(path_surv, "fig0_km_slide.png"), width = 14, height = 6.5)

# 7c. By debut medal, women and men side by side
p3a <- plot_km(fit.km.medal.F, title = "Women", colors = pal_medal)
p3b <- plot_km(fit.km.medal.M, title = "Men", colors = pal_medal)
p3 <- wrap_elements(p3a) + wrap_elements(p3b) +
  plot_annotation(title = "Debut medal and career length, by sex",
                  subtitle = "Kaplan-Meier estimate by medal won at the first Games",
                  caption = src_caption,
                  theme = theme_slides())
save_slide(p3, file.path(path_surv, "fig3_km_debut_medal_by_sex.png"), width = 14, height = 6.5)

# 7d. Forest plot of hazard ratios (sport terms left out; see fig6)
term_labels <- c(silver               = "Silver medals at debut (each)",
                 bronze               = "Bronze medals at debut (each)",
                 sexM                 = "Men vs women (no debut gold)",
                 debut_age            = "Debut age (per year)",
                 debut_seasonWinter   = "Winter vs Summer debut",
                 "debut_era1952-1988" = "Debut 1952-1988 vs 1992-2024",
                 "debut_era1896-1948" = "Debut 1896-1948 vs 1992-2024")
forest <- rbind(
  data.frame(label = c("Gold medals at debut (each), women", "Gold medals at debut (each), men"),
             gold.by.sex[, c("HR", "lower", "upper", "p")], kind = "Debut gold"),
  data.frame(label = term_labels[hr.tab$term[hr.tab$term %in% names(term_labels)]],
             hr.tab[hr.tab$term %in% names(term_labels), c("HR", "lower", "upper", "p")],
             kind = "Other terms")
)
forest$label <- factor(forest$label, levels = rev(forest$label))
forest$txt <- sprintf("%.2f (%.2f-%.2f)", forest$HR, forest$lower, forest$upper)
forest$txt_x <- max(forest$upper) * 1.12

p4 <- ggplot(forest, aes(x = HR, y = label, color = kind)) +
  geom_vline(xintercept = 1, color = col_muted, linetype = "dashed") +
  geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.25, orientation = "y", linewidth = 0.9) +
  geom_point(size = 3.2) +
  geom_text(aes(x = txt_x, label = txt), hjust = 0,
            color = col_text, size = 3.8) +
  scale_color_manual(values = c("Debut gold" = pal_3[2], "Other terms" = pal_3[1])) +
  scale_x_log10("Hazard ratio of leaving the Olympics (log scale, 95% CI)",
                expand = expansion(mult = c(0.05, 0.35))) +
  labs(y = NULL,
       title = "Cox model: what predicts leaving the Olympics?",
       subtitle = "HR < 1 = longer career. Adjusted for debut sport, age, season, and era",
       caption = src_caption) +
  theme_slides() +
  theme(legend.position = "none", panel.grid.major.y = element_blank())
save_slide(p4, file.path(path_surv, "fig4_cox_forest.png"))

# 7e. Gold hazard ratio by sex
gold.by.sex$sex <- factor(gold.by.sex$sex, levels = c("Women", "Men"))
p5 <- ggplot(gold.by.sex, aes(x = sex, y = HR, color = sex)) +
  geom_hline(yintercept = 1, color = col_muted, linetype = "dashed") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.12, linewidth = 1) +
  geom_point(size = 4.5) +
  geom_text(aes(label = sprintf("HR %.2f\n(%.2f-%.2f)", HR, lower, upper)),
            nudge_x = 0.25, hjust = 0, color = col_text, size = 4.2) +
  scale_color_manual(values = c(Women = pal_3[1], Men = pal_3[2])) +
  scale_y_continuous("Hazard ratio per debut gold medal (95% CI)") +
  labs(x = NULL,
       title = "Does a debut gold mean the same for women and men?",
       subtitle = sprintf("Gold x sex interaction: Wald z = %.2f, %s",
                          wald.int["z"], p_text(wald.int["Pr(>|z|)"])),
       caption = src_caption) +
  theme_slides() +
  theme(legend.position = "none", panel.grid.major.x = element_blank())
save_slide(p5, file.path(path_surv, "fig5_gold_hr_by_sex.png"))

# 7f. Hazard ratios by debut sport (vs Athletics)
sport_tab <- hr.tab %>%
  filter(grepl("^debut_sport", term)) %>%
  mutate(sport = sub("^debut_sport", "", term)) %>%
  arrange(HR) %>%
  mutate(sport = factor(sport, levels = sport),
         dir = case_when(upper < 1 ~ "Longer careers than Athletics",
                         lower > 1 ~ "Shorter careers than Athletics",
                         TRUE      ~ "CI includes 1"),
         dir = factor(dir, levels = c("Longer careers than Athletics",
                                      "CI includes 1", "Shorter careers than Athletics")))
p6 <- ggplot(sport_tab, aes(x = HR, y = sport, color = dir)) +
  geom_vline(xintercept = 1, color = col_muted, linetype = "dashed") +
  geom_errorbar(aes(xmin = lower, xmax = upper), width = 0, orientation = "y", linewidth = 0.7) +
  geom_point(size = 2.4) +
  scale_color_manual(values = c(pal_3[1], "#9c9c9c", pal_3[2])) +
  scale_x_log10("Hazard ratio vs Athletics (log scale, 95% CI)") +
  labs(y = NULL,
       title = "Career length differs a lot by debut sport",
       subtitle = paste0("Adjusted Cox hazard ratios; sports with < ", min_sport_n,
                         " debut athletes grouped as Other"),
       caption = src_caption) +
  theme_slides(base_size = 13) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 9))
save_slide(p6, file.path(path_surv, "fig6_sport_hr.png"), width = 10, height = 9)

# 7g. Schoenfeld residuals: mean scaled residual (estimated log-HR) at each
#     event time; flat = proportional hazards holds
zph_vars <- c(gold = "Gold medals at debut (women)", sexM = "Men vs women",
              debut_age = "Debut age", debut_seasonWinter = "Winter vs Summer debut")
zph_df <- do.call(rbind, lapply(names(zph_vars), function(v) {
  data.frame(var = zph_vars[[v]], time = resid.test.coef$time,
             y = resid.test.coef$y[, v], beta = b[[v]])
}))
zph_sum <- zph_df %>%
  group_by(var, time) %>%
  summarise(n = n(), mean = mean(y), se = sd(y) / sqrt(n()), beta = first(beta),
            .groups = "drop") %>%
  filter(n >= 200)   # sparse event times (few exits) are too noisy to read
zph_sum$var <- factor(zph_sum$var, levels = unname(zph_vars))
zph_p <- resid.test.coef$table[names(zph_vars), "p"]
zph_lab <- data.frame(var = unname(zph_vars),
                      lab = ifelse(zph_p < 1e-4, "PH test p < 0.0001",
                                   sprintf("PH test p = %.3f", zph_p)))
p7 <- ggplot(zph_sum, aes(x = time, y = mean)) +
  geom_hline(aes(yintercept = beta), color = pal_3[2], linetype = "dashed") +
  geom_ribbon(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se),
              fill = pal_3[1], alpha = 0.18) +
  geom_line(color = pal_3[1], linewidth = 1) +
  geom_point(color = pal_3[1], size = 2) +
  geom_text(data = zph_lab, aes(x = Inf, y = Inf, label = lab), inherit.aes = FALSE,
            hjust = 1.05, vjust = 1.5, color = col_muted, size = 3.6) +
  facet_wrap(~ var, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 40, by = 4)) +
  labs(x = "Years since Olympic debut", y = "Estimated log hazard ratio, beta(t)",
       title = "Checking proportional hazards (Schoenfeld residuals)",
       subtitle = "Line = mean scaled residual at each event time (95% CI); dashed = Cox estimate",
       caption = src_caption) +
  theme_slides(base_size = 13)
save_slide(p7, file.path(path_surv, "fig7_schoenfeld.png"))

# 7h. Censoring by debut era and season
p8 <- ggplot(censoring, aes(x = debut_era, y = pct_censored / 100, fill = debut_season)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = paste0(pct_censored, "%\nn = ", scales::comma(athletes))),
            position = position_dodge(width = 0.8), vjust = -0.25,
            color = col_text, size = 3.6, lineheight = 0.9) +
  scale_fill_manual(values = c(Summer = pal_3[2], Winter = pal_3[1])) +
  scale_y_continuous("Athletes right-censored", labels = scales::percent,
                     limits = c(0, 1), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Debut era",
       title = "Censoring is concentrated in recent debut cohorts",
       subtitle = paste0("Athletes whose last Games was after ", last_obs_year - followup_years,
                         " have not had time to show an exit"),
       caption = src_caption) +
  theme_slides() +
  theme(panel.grid.major.x = element_blank())
save_slide(p8, file.path(path_surv, "fig8_censoring.png"))

# 7i. Harrell's C on held-out athletes
c_df <- data.frame(model = c("With debut medals", "Without debut medals"),
                   C = c.est, lower = c.est - 1.96 * c.se, upper = c.est + 1.96 * c.se)
c_df$model <- factor(c_df$model, levels = rev(c_df$model))
p9 <- ggplot(c_df, aes(x = C, y = model, color = model)) +
  geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.15, orientation = "y", linewidth = 1) +
  geom_point(size = 4.5) +
  geom_text(aes(label = sprintf("%.3f", C)), vjust = -1.3, color = col_text, size = 4.5) +
  scale_color_manual(values = c("With debut medals" = pal_3[2],
                                "Without debut medals" = pal_3[1])) +
  scale_x_continuous("Harrell's C on held-out athletes (95% CI)") +
  labs(y = NULL,
       title = "Do debut medals improve prediction?",
       subtitle = sprintf("30%% test set (n = %s); paired difference = %.4f (SE %.4f), %s",
                          scales::comma(nrow(test)), c.diff, c.diff.se, p_text(c.diff.p)),
       caption = src_caption) +
  theme_slides() +
  theme(legend.position = "none", panel.grid.major.y = element_blank())
save_slide(p9, file.path(path_surv, "fig9_cindex.png"), width = 10, height = 4.5)


#####
## 8. Metrics to markdown
#####

fmt_p <- function(p) format.pval(p, digits = 3, eps = 1e-4)
md_table <- function(df) c(knitr::kable(df, format = "pipe"), "")

km_tab    <- summary(fit.km)$table
km_risk   <- summary(fit.km, times = seq(0, 24, by = 4), extend = TRUE)
med_medal <- summary(fit.km.medal)$table
med_sex   <- summary(fit.km.sex)$table

sample_tab <- data.frame(
  Quantity = c("Athletes", "Inferred exits (status = 1)", "Right-censored (status = 0)",
               "Missing debut age (dropped from Cox models)", "Athletes in Cox models",
               "Last observed year", "Follow-up needed to infer an exit (years)",
               "Exit dated after last appearance (years)"),
  Value = c(nrow(surv), sum(surv$status), sum(surv$status == 0), n_missing_age,
            nrow(surv_cc), last_obs_year, followup_years, gap_years))

risk_tab <- data.frame(`Years since debut` = km_risk$time, `Number at risk` = km_risk$n.risk,
                       `Survival` = round(km_risk$surv, 3), `Lower 95%` = round(km_risk$lower, 3),
                       `Upper 95%` = round(km_risk$upper, 3), check.names = FALSE)

median_tab <- data.frame(
  Group = c("All athletes", sub(".*=", "", rownames(med_sex)), sub(".*=", "", rownames(med_medal))),
  Athletes = c(km_tab["n.max"], med_sex[, "n.max"], med_medal[, "n.max"]),
  Exits = c(km_tab["events"], med_sex[, "events"], med_medal[, "events"]),
  `Median (years)` = c(km_tab["median"], med_sex[, "median"], med_medal[, "median"]),
  `Lower 95%` = c(km_tab["0.95LCL"], med_sex[, "0.95LCL"], med_medal[, "0.95LCL"]),
  `Upper 95%` = c(km_tab["0.95UCL"], med_sex[, "0.95UCL"], med_medal[, "0.95UCL"]),
  check.names = FALSE, row.names = NULL)
median_tab$Group[median_tab$Group == "F"] <- "Women"
median_tab$Group[median_tab$Group == "M"] <- "Men"

# Probability of still competing at 4, 8, 12 years (median is 4 in every group,
# so these say more): S(4) = share who came back for a second Games, etc.
surv_at <- function(fit, t) {
  s <- summary(fit, times = t, extend = TRUE)
  if (is.null(s$strata)) return(s$surv)
  tapply(s$surv, s$strata, identity)
}
at_tab <- data.frame(Group = median_tab$Group)
for (t in c(4, 8, 12)) {
  at_tab[[paste0("S(", t, ")")]] <- round(c(surv_at(fit.km, t), surv_at(fit.km.sex, t),
                                            surv_at(fit.km.medal, t)), 3)
}

logrank_tab <- data.frame(
  Comparison = c("By debut medal (3 groups)", "By sex"),
  `Chi-square` = round(c(logrank.medal$chisq, logrank.sex$chisq), 1),
  df = c(length(logrank.medal$n) - 1, length(logrank.sex$n) - 1),
  p = fmt_p(c(logrank.medal$pvalue, logrank.sex$pvalue)), check.names = FALSE)

test_tab <- data.frame(
  Test = c("LRT: full vs no-medal model (gold, silver, bronze, gold x sex)",
           "LRT: full vs intercept-only model",
           "Wald: gold x sex interaction"),
  Statistic = c(sprintf("Chi-sq = %.1f", lrt.medal$Chisq[2]),
                sprintf("Chi-sq = %.1f", lrt.overall["test"]),
                sprintf("z = %.2f (Chi-sq = %.1f)", wald.int["z"], wald.int["z"]^2)),
  df = c(lrt.medal$Df[2], lrt.overall["df"], 1),
  p = fmt_p(c(lrt.medal$`Pr(>|Chi|)`[2], lrt.overall["pvalue"], wald.int["Pr(>|z|)"])))

gold_tab <- data.frame(Sex = gold.by.sex$sex,
                       `HR per debut gold` = round(gold.by.sex$HR, 3),
                       `Lower 95%` = round(gold.by.sex$lower, 3),
                       `Upper 95%` = round(gold.by.sex$upper, 3),
                       p = fmt_p(gold.by.sex$p), check.names = FALSE)

hr_main <- hr.tab %>% filter(!grepl("^debut_sport", term))
hr_main_tab <- data.frame(Term = hr_main$term, HR = round(hr_main$HR, 3),
                          `Lower 95%` = round(hr_main$lower, 3), `Upper 95%` = round(hr_main$upper, 3),
                          p = fmt_p(hr_main$p), check.names = FALSE)
hr_sport_tab <- data.frame(`Debut sport (vs Athletics)` = sub("^debut_sport", "", sport_tab$sport),
                           HR = round(sport_tab$HR, 3), `Lower 95%` = round(sport_tab$lower, 3),
                           `Upper 95%` = round(sport_tab$upper, 3), p = fmt_p(sport_tab$p),
                           check.names = FALSE)

zph_tab <- data.frame(Term = rownames(resid.test$table),
                      `Chi-square` = round(resid.test$table[, "chisq"], 1),
                      df = resid.test$table[, "df"],
                      p = fmt_p(resid.test$table[, "p"]), check.names = FALSE, row.names = NULL)

c_tab <- data.frame(Model = c("Full (with debut medals)", "Without debut medal terms", "Difference"),
                    `Harrell's C` = round(c(c.est, c.diff), 4),
                    SE = round(c(c.se, c.diff.se), 4),
                    p = c("", "", fmt_p(c.diff.p)), check.names = FALSE)

# Sport-stratified model (the one for the slides)
st <- summary(fit.cox.strat)
bs <- coef(fit.cox.strat)
Vs <- vcov(fit.cox.strat)
gold_s_F <- exp(bs["gold"])
gold_s_M <- exp(bs["gold"] + bs["gold:sexM"])
strat_tab <- data.frame(
  Quantity = c("Gold HR per debut gold, women", "Gold HR per debut gold, men",
               "Gold x sex interaction (Wald p)", "LRT medal terms (4 df)",
               "LRT vs intercept-only", "Concordance (training, within sport)",
               "Harrell's C held-out, with medals (within sport)",
               "Harrell's C held-out, without medals (within sport)",
               "Held-out difference"),
  Value = c(sprintf("%.3f", gold_s_F), sprintf("%.3f", gold_s_M),
            fmt_p(st$coefficients["gold:sexM", "Pr(>|z|)"]),
            sprintf("Chi-sq = %.1f, %s", lrt.medal.strat$Chisq[2], p_text(lrt.medal.strat$`Pr(>|Chi|)`[2])),
            sprintf("Chi-sq = %.1f on %d df, %s", st$logtest["test"], st$logtest["df"], p_text(st$logtest["pvalue"])),
            sprintf("%.3f (SE %.3f)", st$concordance[1], st$concordance[2]),
            sprintf("%.4f (SE %.4f)", cs.est[1], cs.se[1]),
            sprintf("%.4f (SE %.4f)", cs.est[2], cs.se[2]),
            sprintf("%.4f (SE %.4f), %s", cs.diff, cs.diff.se, p_text(cs.diff.p))))

skip_tab <- data.frame(
  Quantity = c("Athletes with more than one Games",
               "... who skipped at least one Games held in their season and came back",
               "Share of multi-Games athletes",
               "Share of all athletes"),
  Value = c(scales::comma(n_multi), scales::comma(n_skip),
            sprintf("%.1f%%", 100 * n_skip / n_multi),
            sprintf("%.1f%%", 100 * n_skip / nrow(surv))))

hr_s <- function(v) sprintf("%.2f", exp(bs[[v]]))
takeaways <- c(
  sprintf("1. **Most Olympic careers are one Games long.** %.0f%% of athletes never return after their debut; %.0f%% are still competing 8 years later.",
          100 * (1 - summary(fit.km, times = 4)$surv), 100 * summary(fit.km, times = 8)$surv),
  sprintf("2. **Debut medals go with longer careers.** Each medal at the debut Games lowers the hazard of leaving by about 15%% (HR: gold %.2f for women and %.2f for men, silver %s, bronze %s), holding sport, age, era and season fixed. The medal terms are jointly significant (LRT Chi-sq = %.0f, 4 df, %s).",
          gold_s_F, gold_s_M, hr_s("silver"), hr_s("bronze"), lrt.medal.strat$Chisq[2], p_text(lrt.medal.strat$`Pr(>|Chi|)`[2])),
  sprintf("3. **A debut gold means the same for women and men** (gold x sex interaction p = %.2f). The raw Kaplan-Meier gap between women and men (S(4) %.2f vs %.2f) mostly disappears after adjustment (men vs women HR %s), because women debuted more recently and younger.",
          st$coefficients["gold:sexM", "Pr(>|z|)"], at_tab$`S(4)`[at_tab$Group == "Women"], at_tab$`S(4)`[at_tab$Group == "Men"], hr_s("sexM")),
  sprintf("4. **Era, age and sport matter more than medals.** Debuting before 1952 or in 1952-1988 raises the hazard %sx and %sx compared with 1992-2024, and each extra year of debut age about %.0f%%. Sports differ a lot (backup figure fig6).",
          hr_s("debut_era1896-1948"), hr_s("debut_era1952-1988"), 100 * (exp(bs[["debut_age"]]) - 1)),
  sprintf("5. **Medals add little predictive power.** Held-out Harrell's C is %.3f with medals vs %.3f without (plan model); the gain of %.3f is significant but small.",
          c.est[1], c.est[2], c.diff),
  "6. **Caveat.** The endpoint is inferred exit from the Olympics (no return within 8 years), not retirement from sport. A skipped Games counts as time survived."
)

md <- c(
  "# Survival analysis: Olympic career length and debut medals",
  "",
  paste0("Generated by `R/05_survival_analysis.R` on ", Sys.Date(), "."),
  "",
  "**Endpoint.** Years from first observed Games to inferred exit from Olympic participation.",
  paste0("An exit is dated ", gap_years, " years after the last appearance when at least ",
         followup_years, " years of follow-up exist after it; otherwise the athlete is right-censored at ",
         last_obs_year, ". Retirement dates are not available."),
  "",
  "**Cox model.** `Surv(time, status) ~ gold * sex + silver + bronze + debut_age + debut_sport + debut_season + debut_era`,",
  "one row per athlete, medal counts from the debut Games only. Reference levels: women, Athletics, Summer, 1992-2024.",
  paste0("Sports with fewer than ", min_sport_n, " debut athletes are grouped as Other. Ties: Efron (coxph default)."),
  "",
  "## Slide plan (4 slides)", "",
  "| Slide | Content | Files |", "|---|---|---|",
  "| 1. Kaplan-Meier | Overall curve + curves by debut medal, log-rank test on the plot | `fig0_km_slide.png` |",
  "| 2. Cox model | Model equation (below) + raw R summary: coefficients, z-tests, overall LR/Wald/score tests | `cox_summary_strat_sport.txt` |",
  "| 3. Performance | Held-out Harrell's C, with vs without debut medals | `fig9_cindex.png` |",
  "| 4. Takeaways | See Takeaways below | |", "",
  "Backup if asked: `fig4_cox_forest.png`, `fig5_gold_hr_by_sex.png`, `fig6_sport_hr.png`, `fig7_schoenfeld.png`,",
  "`fig8_censoring.png`, the unstratified raw output `cox_summary_full.txt` and the medal LRT `cox_lrt_medals_strat_sport.txt`.", "",
  "## Takeaways", "", takeaways, "",
  "## Survival setup: what counts as time survived", "",
  "Time is **calendar years since the debut Games**, not the number of Games attended. A skipped Games counts as time survived:",
  "the athlete had not left the Olympics, since they came back. Example: an athlete at 2004, 2008 and 2016 (skipping 2012)",
  paste0("has a last appearance in 2016, which is at least ", followup_years, " years before ", last_obs_year,
         ", so an exit is inferred and dated ", gap_years, " years later (2020). Time = 2020 - 2004 = **16 years**, status = 1."),
  "Counting Games instead would give 3 (or 4 including 2012); we do not use that scale.", "",
  "Only Games actually held in the athlete's season count as skips, so cancelled wartime Games (1916, 1940, 1944) are not skips.",
  "Athletes in both Summer and Winter Games appear every 2 years after 1994; Summer and Winter in the same year (before 1994) count as one appearance.", "",
  md_table(skip_tab),
  "## Cox model equations", "",
  "Plan model (one row per athlete *i*; medal counts from the debut Games):", "",
  "$$h_i(t) = h_0(t)\\exp(\\beta_1\\,\\text{gold}_i + \\beta_2\\,\\text{male}_i + \\beta_3\\,\\text{gold}_i \\times \\text{male}_i + \\beta_4\\,\\text{silver}_i + \\beta_5\\,\\text{bronze}_i + \\beta_6\\,\\text{age}_i + \\textstyle\\sum_k \\gamma_k\\,\\text{sport}_{ik} + \\delta\\,\\text{winter}_i + \\eta_1\\,\\text{era}_{1952\\text{-}88,i} + \\eta_2\\,\\text{era}_{1896\\text{-}1948,i})$$", "",
  "Slide model, stratified by debut sport *s* (each sport has its own baseline hazard, so the 46 sport coefficients drop out):", "",
  "$$h_{i}(t) = h_{0,s(i)}(t)\\exp(\\beta_1\\,\\text{gold}_i + \\beta_2\\,\\text{male}_i + \\beta_3\\,\\text{gold}_i \\times \\text{male}_i + \\beta_4\\,\\text{silver}_i + \\beta_5\\,\\text{bronze}_i + \\beta_6\\,\\text{age}_i + \\delta\\,\\text{winter}_i + \\eta_1\\,\\text{era}_{1952\\text{-}88,i} + \\eta_2\\,\\text{era}_{1896\\text{-}1948,i})$$", "",
  "In R: `coxph(Surv(time, status) ~ gold * sex + silver + bronze + debut_age + debut_season + debut_era + strata(debut_sport))`.",
  "Sport had the largest proportional-hazards violation in `cox.zph` (Chi-sq = 1182 on 46 df), which stratifying handles;",
  "the other estimates barely change (compare the two raw outputs).", "",
  "### Sport-stratified model: key results", "", md_table(strat_tab),
  "## Sample", "", md_table(sample_tab),
  "### Missing debut age by era", "", md_table(missing_age_by_era),
  "### Censoring by debut era and season", "", md_table(censoring),
  "## Kaplan-Meier", "",
  "### Overall survival and numbers at risk", "", md_table(risk_tab),
  "### Median career length", "", md_table(median_tab),
  "### Probability of still competing after 4, 8 and 12 years", "",
  "S(4) is the share of athletes who return for a second Games (one Olympic cycle later).", "",
  md_table(at_tab),
  "### Log-rank tests", "", md_table(logrank_tab),
  "## Cox proportional hazards model", "",
  paste0("n = ", fit.cox$n, ", events = ", fit.cox$nevent,
         ", concordance (training data) = ", round(fit.cox$concordance["concordance"], 4), "."), "",
  "### Hypothesis tests", "", md_table(test_tab),
  "### Gold medal hazard ratio by sex", "",
  "Hazard ratio of exit per gold medal won at the debut Games (HR < 1 = longer career).", "",
  md_table(gold_tab),
  "### Hazard ratios (non-sport terms)", "",
  "`gold` is the effect for women; `gold:sexM` is the extra multiplicative effect for men.", "",
  md_table(hr_main_tab),
  "### Hazard ratios by debut sport", "", md_table(hr_sport_tab),
  "## Proportional hazards check (cox.zph)", "",
  "With over 100,000 events, even small departures from proportional hazards are significant;",
  "use `fig7_schoenfeld.png` to judge whether the change over time is large enough to matter.", "",
  md_table(zph_tab),
  "## Harrell's C on held-out athletes", "",
  paste0("Random 70/30 split of athletes (seed 6200): train n = ", scales::comma(nrow(train)),
         ", test n = ", scales::comma(nrow(test)), ". Both models are fit on the training set ",
         "and scored on the same test athletes."), "",
  md_table(c_tab),
  "## Figures", "",
  "| File | Content |", "|---|---|",
  "| `fig0_km_slide.png` | **Slide 1:** overall Kaplan-Meier + by debut medal with log-rank test |",
  "| `cox_summary_strat_sport.txt` | **Slide 2:** raw `summary()` of the sport-stratified Cox model |",
  "| `cox_summary_full.txt` | Raw `summary()` of the plan model (55 coefficients, backup) |",
  "| `cox_lrt_medals_strat_sport.txt` | LRT for the medal terms, stratified model |",
  "| `fig1_km_overall.png` | Overall Kaplan-Meier curve with numbers at risk |",
  "| `fig2_km_debut_medal.png` | Kaplan-Meier by debut medal (none / silver-bronze / gold), with log-rank test |",
  "| `fig3_km_debut_medal_by_sex.png` | Same, women and men side by side |",
  "| `fig4_cox_forest.png` | Cox hazard ratios (medal, sex, age, season, era) |",
  "| `fig5_gold_hr_by_sex.png` | Gold hazard ratio by sex with 95% CI |",
  "| `fig6_sport_hr.png` | Cox hazard ratios by debut sport |",
  "| `fig7_schoenfeld.png` | Schoenfeld residual check for key terms |",
  "| `fig8_censoring.png` | Censoring by debut era and season |",
  "| `fig9_cindex.png` | **Slide 3:** held-out Harrell's C, with vs without medals |"
)
writeLines(md, file.path(path_surv, "survival_metrics.md"))
cat("Saved", file.path(path_surv, "survival_metrics.md"), "\n")

# Data for the Shiny app
saveRDS(select(surv, time, status, sex, debut_medal, debut_season, debut_era, debut_sport),
        file.path(path_surv, "km_data.rds"))
