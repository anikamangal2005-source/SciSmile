# PSQ-30
# From the publication folder: Rscript R/psq30_analysis.R
#
# Per protocol: randomized, no major event, compliance >= 80%.
# ITT: randomized participants with T1 and T2, including major events
# and compliance under 80%.
# Model: score ~ condition * time + Age + Sex, random intercept.
# Baseline PSQ is only used in the T2 ANCOVA.


this_script <- (function() {
  cmd <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", cmd[grep("^--file=", cmd)])
  
  if (length(file_arg) == 1) {
    return(normalizePath(gsub("~+~", " ", file_arg, fixed = TRUE)))
  }
  
  for (i in rev(seq_len(sys.nframe()))) {
    ofile <- sys.frame(i)$ofile
    if (!is.null(ofile)) return(normalizePath(ofile))
  }
  
  normalizePath(file.path(getwd(), "psq30_analysis.R"))
})()

root <- dirname(this_script)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(nlme)
  library(car)
  library(emmeans)
})

# 95% CI for independent-groups Cohen's d (noncentral t).
ci_cohens_d <- function(d, n1, n2, conf = 0.95) {
  df <- n1 + n2 - 2
  k <- sqrt((n1 * n2) / (n1 + n2))
  t_obs <- d * k
  alpha <- 1 - conf
  ncp_at <- function(target_p) {
    f <- function(ncp) stats::pt(t_obs, df, ncp = ncp) - target_p
    stats::uniroot(
      f,
      interval = c(t_obs - 30, t_obs + 30),
      extendInt = "yes"
    )$root
  }
  c(ncp_at(1 - alpha / 2) / k, ncp_at(alpha / 2) / k)
}

cohens_d_change <- function(wide, change_col, g1, g2) {
  d1 <- wide[[change_col]][wide$condition == g1]
  d2 <- wide[[change_col]][wide$condition == g2]
  n1 <- sum(!is.na(d1))
  n2 <- sum(!is.na(d2))
  s1 <- sd(d1, na.rm = TRUE)
  s2 <- sd(d2, na.rm = TRUE)
  sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
  d <- (mean(d1, na.rm = TRUE) - mean(d2, na.rm = TRUE)) / sp
  ci <- ci_cohens_d(d, n1, n2)
  data.frame(
    contrast = paste(g1, "vs", g2),
    n1 = n1,
    n2 = n2,
    d = d,
    ci_low = ci[1],
    ci_high = ci[2],
    stringsAsFactors = FALSE
  )
}

prepare_wide <- function(dat, t1, t2) {
  dat %>%
    mutate(
      PID = factor(PID),
      condition = factor(
        Group,
        levels = c("WL", "SM", "SS"),
        labels = c("Waitlist", "SciMem", "SciSmile")
      ),
      Sex = factor(Sex, levels = c("Female", "Male")),
      score_T1 = .data[[t1]],
      score_T2 = .data[[t2]],
      score_change = score_T2 - score_T1
    )
}

to_long <- function(wide) {
  wide %>%
    pivot_longer(
      cols = c(score_T1, score_T2),
      names_to = "time",
      values_to = "score"
    ) %>%
    mutate(
      time = factor(
        if_else(time == "score_T1", "T1", "T2"),
        levels = c("T1", "T2")
      )
    )
}

fit_lme <- function(long) {
  lme(
    score ~ condition * time + Age + Sex,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )
}

pairwise_change_contrasts <- function(fit, long) {
  emm <- emmeans(fit, ~ condition * time, data = long)
  grd <- emm@grid
  specs <- list(
    "SciSmile vs Waitlist (T2-T1 change)" = c("SciSmile", "Waitlist"),
    "SciMem vs Waitlist (T2-T1 change)" = c("SciMem", "Waitlist"),
    "SciSmile vs SciMem (T2-T1 change)" = c("SciSmile", "SciMem")
  )
  coefs <- lapply(specs, function(ab) {
    vapply(seq_len(nrow(grd)), function(i) {
      cond <- as.character(grd$condition[i])
      tm <- as.character(grd$time[i])
      w_grp <- if (identical(cond, ab[1])) 1 else if (identical(cond, ab[2])) -1 else 0
      w_time <- if (identical(tm, "T2")) 1 else if (identical(tm, "T1")) -1 else 0
      w_grp * w_time
    }, numeric(1))
  })
  ct <- contrast(emm, method = coefs)
  df_ct <- as.data.frame(ct)
  ci <- as.data.frame(confint(ct))
  data.frame(
    contrast = as.character(df_ct$contrast),
    estimate = df_ct$estimate,
    SE = df_ct$SE,
    df = df_ct$df,
    t = df_ct$t.ratio,
    p = df_ct$p.value,
    ci_low = ci$lower.CL,
    ci_high = ci$upper.CL,
    stringsAsFactors = FALSE
  )
}

active_vs_waitlist <- function(fit, long) {
  emm <- emmeans(fit, ~ condition * time, data = long)
  grd <- emm@grid
  coef <- vapply(seq_len(nrow(grd)), function(i) {
    cond <- as.character(grd$condition[i])
    tm <- as.character(grd$time[i])
    w_cond <- switch(cond, Waitlist = -1, SciMem = 0.5, SciSmile = 0.5, 0)
    w_time <- if (identical(tm, "T2")) 1 else if (identical(tm, "T1")) -1 else 0
    w_cond * w_time
  }, numeric(1))
  ct <- contrast(emm, method = list("Active apps vs waitlist (T2-T1 change)" = coef))
  df_ct <- as.data.frame(ct)
  ci <- as.data.frame(confint(ct))
  data.frame(
    contrast = as.character(df_ct$contrast),
    estimate = df_ct$estimate,
    SE = df_ct$SE,
    df = df_ct$df,
    t = df_ct$t.ratio,
    p = df_ct$p.value,
    ci_low = ci$lower.CL,
    ci_high = ci$upper.CL,
    stringsAsFactors = FALSE
  )
}

followups <- function(fit, long) {
  emm_ct <- emmeans(fit, ~ condition | time, data = long)
  emm_tc <- emmeans(fit, ~ time | condition, data = long)
  planned <- list(
    "SciSmile vs SciMem" = c(0, -1, 1),
    "SciSmile vs Waitlist" = c(-1, 0, 1),
    "SciMem vs Waitlist" = c(-1, 1, 0)
  )
  at_time <- as.data.frame(contrast(emm_ct, method = planned, adjust = "holm"))
  ci_at <- as.data.frame(confint(contrast(emm_ct, method = planned, adjust = "none")))
  at_time$ci_low <- ci_at$lower.CL
  at_time$ci_high <- ci_at$upper.CL
  list(
    emm = as.data.frame(emm_ct),
    at_time = at_time,
    within = as.data.frame(
      test(pairs(emm_tc), by = NULL, adjust = "holm")
    )
  )
}

sample_pp <- function(dat) {
  dat %>%
    filter(
      Randomization == "Randomized",
      Major_event == "No",
      Non_compliant == "No",
      !is.na(PSQ_T1),
      !is.na(PSQ_T2)
    )
}

sample_itt <- function(dat) {
  dat %>%
    filter(
      Randomization == "Randomized",
      !is.na(PSQ_T1),
      !is.na(PSQ_T2)
    )
}

run_mixed_model <- function(wide) {
  long <- to_long(wide)
  fit <- fit_lme(long)
  anova_ii <- as.data.frame(Anova(fit, type = "II"))
  anova_ii$term <- rownames(anova_ii)
  post <- followups(fit, long)
  d <- bind_rows(
    cohens_d_change(wide, "score_change", "SciSmile", "Waitlist"),
    cohens_d_change(wide, "score_change", "SciMem", "Waitlist"),
    cohens_d_change(wide, "score_change", "SciSmile", "SciMem")
  )
  list(
    n = n_distinct(wide$PID),
    n_by_group = table(wide$condition),
    fit = fit,
    anova = anova_ii,
    change = pairwise_change_contrasts(fit, long),
    cohens_d = d,
    emm = post$emm,
    at_time = post$at_time,
    within = post$within,
    long = long
  )
}

print_sample <- function(label, res) {
  cat("\n==== ", label, " (N = ", res$n, ") ====\n", sep = "")
  print(res$n_by_group)
  cat("\nType II ANOVA\n")
  print(res$anova[, c("term", "Chisq", "Df", "Pr(>Chisq)")], row.names = FALSE)
  cat("\nT1-T2 change contrasts (nominal 95% CI)\n")
  print(res$change, row.names = FALSE)
  cat("\nCohen's d on T2-T1 change (95% CI)\n")
  print(res$cohens_d, row.names = FALSE)
  cat("\nWithin-group T1 minus T2 (Holm)\n")
  print(res$within, row.names = FALSE)
}

data_file <- file.path(root, "scismile_analysis.csv")

if (!file.exists(data_file)) {
  stop("Cannot find scismile_analysis.csv.", call. = FALSE)
}

raw <- read.csv(data_file, stringsAsFactors = FALSE)

out_dir <- file.path(root, "output", "psq30")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

pp <- run_mixed_model(prepare_wide(sample_pp(raw), "PSQ_T1", "PSQ_T2"))
itt <- run_mixed_model(prepare_wide(sample_itt(raw), "PSQ_T1", "PSQ_T2"))

cat("PSQ-30\n")
cat("Model: score ~ condition * time + Age + Sex, random intercept\n")
print_sample("Per-protocol", pp)
print_sample("ITT", itt)

apps_pp <- active_vs_waitlist(pp$fit, pp$long)
apps_itt <- active_vs_waitlist(itt$fit, itt$long)
cat("\n==== Exploratory: active apps vs waitlist ====\n")
print(rbind(cbind(sample = "per-protocol", apps_pp), cbind(sample = "ITT", apps_itt)), row.names = FALSE)

wide_pp <- prepare_wide(sample_pp(raw), "PSQ_T1", "PSQ_T2")
ancova <- lm(score_T2 ~ condition + score_T1 + Age + Sex, data = wide_pp)
ancova_tab <- as.data.frame(Anova(ancova, type = "II"))
ancova_tab$term <- rownames(ancova_tab)
cat("\n==== T2 ANCOVA (per-protocol) ====\n")
print(ancova_tab, row.names = FALSE)

write.csv(pp$anova, file.path(out_dir, "anova_per_protocol.csv"), row.names = FALSE)
write.csv(pp$change, file.path(out_dir, "change_contrasts_per_protocol.csv"), row.names = FALSE)
write.csv(pp$cohens_d, file.path(out_dir, "cohens_d_per_protocol.csv"), row.names = FALSE)
write.csv(pp$within, file.path(out_dir, "within_group_per_protocol.csv"), row.names = FALSE)
write.csv(pp$at_time, file.path(out_dir, "contrasts_at_time_per_protocol.csv"), row.names = FALSE)
write.csv(itt$anova, file.path(out_dir, "anova_itt.csv"), row.names = FALSE)
write.csv(itt$change, file.path(out_dir, "change_contrasts_itt.csv"), row.names = FALSE)
write.csv(itt$cohens_d, file.path(out_dir, "cohens_d_itt.csv"), row.names = FALSE)
write.csv(itt$within, file.path(out_dir, "within_group_itt.csv"), row.names = FALSE)
write.csv(apps_pp, file.path(out_dir, "active_vs_waitlist_per_protocol.csv"), row.names = FALSE)
write.csv(apps_itt, file.path(out_dir, "active_vs_waitlist_itt.csv"), row.names = FALSE)
write.csv(ancova_tab, file.path(out_dir, "ancova_t2_per_protocol.csv"), row.names = FALSE)

cat("\nTables written to ", out_dir, "\n", sep = "")

