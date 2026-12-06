# =============================================================================
# 05_survival_functions.R: plot helpers shared by 05_survival_analysis.R and
# the Shiny app 05b_survival_app.R (Kaplan-Meier curves with a risk table,
# and a common slide theme).
# =============================================================================
library(ggplot2)
library(patchwork)
library(survival)

# ---- Colors and theme for the slides ----------------------------------------
col_text  <- "#191919"
col_muted <- "#666666"
col_grid  <- "#e6e6e6"
pal_3     <- c("#257de0", "#f47230", "#00b894")   # blue, orange, aqua

theme_slides <- function(base_size = 15) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title         = element_text(face = "bold", color = col_text),
      plot.subtitle      = element_text(color = col_muted, margin = margin(b = 10)),
      plot.caption       = element_text(color = col_muted, size = rel(0.7), hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.title         = element_text(color = col_muted),
      axis.text          = element_text(color = col_muted),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(color = col_grid, linewidth = 0.4),
      legend.position    = "top",
      legend.justification = "left",
      legend.title       = element_blank(),
      legend.text        = element_text(color = col_text),
      strip.text         = element_text(face = "bold", color = col_text, hjust = 0),
      plot.background    = element_rect(fill = "white", color = NA),
      plot.margin        = margin(15, 20, 10, 15)
    )
}

# Saves a plot at 16:9 slide size (2000 x 1125 px)
save_slide <- function(p, file, width = 10, height = 5.625) {
  ggsave(file, p, width = width, height = height, dpi = 200, bg = "white")
  cat("Saved", file, "\n")
}

# ---- Kaplan-Meier data -------------------------------------------------------
# Turns a survfit object into a data frame with one row per step,
# starting at time 0 with survival 1.
km_df <- function(fit) {
  s <- summary(fit, censored = FALSE)
  strata <- if (is.null(s$strata)) rep("All athletes", length(s$time)) else
    sub(".*=", "", as.character(s$strata))
  df <- data.frame(time = s$time, surv = s$surv, lower = s$lower,
                   upper = s$upper, group = strata)
  start <- data.frame(time = 0, surv = 1, lower = 1, upper = 1,
                      group = unique(strata))
  df <- rbind(start, df)
  # keep the order of the strata as in the fit (factor level order)
  lvls <- if (is.null(fit$strata)) "All athletes" else sub(".*=", "", names(fit$strata))
  df <- df[order(match(df$group, lvls), df$time), ]
  df$group <- factor(df$group, levels = lvls)
  # end of each step, used to draw the confidence band as rectangles
  df$time_end <- ave(df$time, df$group, FUN = function(t) c(t[-1], NA))
  df
}

# Numbers at risk at chosen times, one row per group and time
risk_df <- function(fit, times) {
  s <- summary(fit, times = times, extend = TRUE)
  strata <- if (is.null(s$strata)) rep("All athletes", length(s$time)) else
    sub(".*=", "", as.character(s$strata))
  data.frame(time = s$time, n_risk = s$n.risk, group = strata)
}

# ---- Kaplan-Meier plot with risk table ---------------------------------------
# fit:        survfit object (one or more strata)
# x_max:      last year shown on the x axis
# show_ci:    draw the 95% confidence band
# risk_table: add numbers at risk under the curve
# annotation: optional text in the top-right of the plot (e.g. a log-rank test)
plot_km <- function(fit, title, subtitle = NULL, caption = NULL,
                    x_max = 28, by = 4, show_ci = TRUE, risk_table = TRUE,
                    colors = pal_3, annotation = NULL) {
  df <- km_df(fit)
  df <- df[df$time <= x_max, ]
  df$time_end <- pmin(ifelse(is.na(df$time_end), x_max, df$time_end), x_max)
  groups <- levels(df$group)
  cols <- setNames(colors[seq_along(groups)], groups)
  breaks <- seq(0, x_max, by = by)

  p <- ggplot(df, aes(x = time, y = surv, color = group))
  if (show_ci) {
    p <- p + geom_rect(aes(xmin = time, xmax = time_end, ymin = lower,
                           ymax = upper, fill = group),
                       color = NA, alpha = 0.18, inherit.aes = FALSE)
  }
  p <- p +
    geom_step(linewidth = 1.1) +
    scale_color_manual(values = cols) +
    scale_fill_manual(values = cols, guide = "none") +
    scale_x_continuous("Years since Olympic debut", breaks = breaks,
                       limits = c(0, x_max), expand = expansion(mult = c(0.045, 0.045))) +
    scale_y_continuous("Still competing (probability)", limits = c(0, 1),
                       labels = scales::percent) +
    labs(title = title, subtitle = subtitle, caption = if (risk_table) NULL else caption) +
    theme_slides()
  if (length(groups) == 1) p <- p + theme(legend.position = "none")
  if (!is.null(annotation)) {
    p <- p + annotate("label", x = x_max, y = 0.97, label = annotation, hjust = 1,
                      vjust = 1, size = 4.2, color = col_text, fill = "white",
                      label.padding = unit(0.5, "lines"))
  }

  if (!risk_table) return(p)

  rk <- risk_df(fit, breaks)
  rk$group <- factor(rk$group, levels = rev(groups))
  # counts of 10,000+ are shortened (e.g. 33.2k) so they fit under the axis
  rk$lab <- ifelse(rk$n_risk >= 10000, paste0(round(rk$n_risk / 1000, 1), "k"),
                   scales::comma(rk$n_risk))
  tab <- ggplot(rk, aes(x = time, y = group, label = lab)) +
    geom_text(aes(color = group), size = 3.6, show.legend = FALSE) +
    scale_color_manual(values = cols) +
    scale_x_continuous(NULL, breaks = breaks, limits = c(0, x_max),
                       expand = expansion(mult = c(0.045, 0.045))) +
    labs(y = NULL, subtitle = "Number at risk", caption = caption) +
    theme_slides(base_size = 12) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(),
          axis.text.y = element_text(color = col_text),
          plot.subtitle = element_text(size = 11, margin = margin(b = 2)),
          plot.margin = margin(0, 20, 10, 15))
  if (length(groups) == 1) tab <- tab + theme(axis.text.y = element_blank())

  p / tab + plot_layout(heights = c(4, 0.35 + 0.3 * length(groups)))
}
