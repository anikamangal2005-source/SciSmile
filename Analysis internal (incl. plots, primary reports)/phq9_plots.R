# PHQ interaction + boxplots
# same sample/model as phq9_primary_analysis.R
# (107 stays SciMem, other stress kept)

library(dplyr)
library(tidyr)
library(nlme)
library(emmeans)
library(ggplot2)

proj_dir <- "/Users/anikamangal/Desktop/DATA SCISMILE"
input_file <- file.path(proj_dir, "PROCESSED", "DEMO", "Demographics_master_96.csv")
out_dir <- file.path(proj_dir, "PROCESSED", "ANALYSIS", "phq9", "plots")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

raw <- read.csv(input_file, stringsAsFactors = FALSE)

cond_colors <- c(
  Waitlist = "red",
  SciMem = "blue",
  SciSmile = "#009E73"
)

prep_sample <- function(dat) {
  dat %>%
    mutate(
      PID = factor(PID),
      condition = factor(
        Group,
        levels = c("WL", "SM", "SS"),
        labels = c("Waitlist", "SciMem", "SciSmile")
      ),
      Sex = factor(Sex, levels = c("Female", "Male"))
    )
}

to_long <- function(wide) {
  wide %>%
    pivot_longer(
      cols = c(PHQ_T1, PHQ_T2),
      names_to = "time",
      values_to = "PHQ_total"
    ) %>%
    mutate(
      time = factor(
        if_else(time == "PHQ_T1", "T1", "T2"),
        levels = c("T1", "T2")
      )
    )
}

fit_model <- function(long) {
  lme(
    PHQ_total ~ condition * time + Age + Sex,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )
}

make_plots <- function(wide, suffix, sample_label) {
  long <- to_long(wide)
  model <- fit_model(long)
  n <- n_distinct(wide$PID)
  emm <- as.data.frame(emmeans(model, ~ condition | time, data = long))

  interaction_plot <- ggplot(
    emm,
    aes(x = time, y = emmean, color = condition, group = condition)
  ) +
    geom_point(size = 3) +
    geom_line(linewidth = 1) +
    geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.1) +
    scale_color_manual(values = cond_colors) +
    labs(
      title = "Interaction Plot: Mood by Condition and Timepoint",
      subtitle = paste0(sample_label, ", N = ", n),
      x = "Timepoint",
      y = "PHQ-9 Score (estimated marginal mean)",
      color = "Condition"
    ) +
    theme_minimal()

  boxplot_mood <- ggplot(long, aes(x = time, y = PHQ_total, color = condition)) +
    geom_boxplot(alpha = 0.7, position = position_dodge(width = 0.8)) +
    geom_jitter(
      aes(color = condition),
      position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.8),
      alpha = 0.5
    ) +
    scale_color_manual(values = cond_colors) +
    labs(
      title = "Boxplot: Distribution of Mood",
      subtitle = paste0(sample_label, ", N = ", n),
      x = "Timepoint",
      y = "PHQ-9 Total Score",
      color = "Condition"
    ) +
    theme_minimal() +
    theme_bw()

  print(interaction_plot)
  print(boxplot_mood)

  stem_int <- if (suffix == "") "phq9_interaction_plot" else paste0("phq9_interaction_plot", suffix)
  stem_box <- if (suffix == "") "phq9_boxplot" else paste0("phq9_boxplot", suffix)

  ggsave(file.path(out_dir, paste0(stem_int, ".pdf")), interaction_plot, width = 7, height = 5)
  ggsave(file.path(out_dir, paste0(stem_int, ".png")), interaction_plot, width = 7, height = 5, dpi = 300)
  ggsave(file.path(out_dir, paste0(stem_box, ".pdf")), boxplot_mood, width = 7, height = 5)
  ggsave(file.path(out_dir, paste0(stem_box, ".png")), boxplot_mood, width = 7, height = 5, dpi = 300)

  invisible(list(n = n, emm = emm))
}

wide_pp <- raw %>%
  filter(
    Randomization == "Randomized",
    Major_event == "No",
    Non_compliant == "No",
    !is.na(PHQ_T1),
    !is.na(PHQ_T2)
  ) %>%
  prep_sample()

wide_itt <- raw %>%
  filter(
    Randomization == "Randomized",
    !is.na(PHQ_T1),
    !is.na(PHQ_T2)
  ) %>%
  prep_sample()

res_pp <- make_plots(wide_pp, suffix = "", sample_label = "Per-protocol")
res_itt <- make_plots(wide_itt, suffix = "_itt", sample_label = "ITT")

cat("Saved plots to:\n  ", out_dir, "\n", sep = "")
cat("Per-protocol N =", res_pp$n, "\n")
cat("ITT N =", res_itt$n, "\n")
