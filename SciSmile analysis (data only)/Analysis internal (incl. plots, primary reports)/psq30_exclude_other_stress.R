# PSQ, restricted sample (drop other stress techniques)
# output goes to PROCESSED/ANALYSIS/no_other_stress/ so it doesn't
# overwrite the primary results
#
# also recodes PID 107 SM -> SS here only (Jana's grouping);
# master csv is left alone
#
# lme includes baseline PSQ
# ITT here = randomized, no major event, no other stress (non-compliant in)

library(dplyr)
library(tidyr)
library(nlme)
library(car)
library(emmeans)
library(jsonlite)

proj_dir <- "/Users/anikamangal/Desktop/DATA SCISMILE"
input_file <- file.path(proj_dir, "PROCESSED", "DEMO", "Demographics_master_96.csv")
out_dir <- file.path(proj_dir, "PROCESSED", "ANALYSIS", "no_other_stress")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# filters
EXCLUDE_MAJOR_EVENT    <- TRUE
EXCLUDE_NON_COMPLIANT  <- TRUE
EXCLUDE_OTHER_STRESS   <- TRUE
EXCLUDE_NON_RANDOMIZED <- TRUE
EXCLUDE_PIDS           <- c()

ALPHA <- 0.05
RETAIN_AGE_SEX <- TRUE  # leave age/sex in even if ns

# helpers
fmt_p <- function(p) {
  ifelse(is.na(p), NA_character_,
         ifelse(p < 0.001, "< .001", sprintf("%.3f", p)))
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), NA_character_, sprintf(paste0("%.", digits, "f"), x))
}

sig_star <- function(p) {
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "***",
                ifelse(p < 0.01, "**",
                       ifelse(p < 0.05, "*", ""))))
}

label_term <- function(x) {
  map <- c(
    "(Intercept)" = "Intercept (waitlist, T1, female)",
    "conditionSciMem" = "SciMem vs waitlist at T1",
    "conditionSciSmile" = "SciSmile vs waitlist at T1",
    "timeT2" = "Time T2 (waitlist change)",
    "Age" = "Age (per year)",
    "SexMale" = "Sex: male vs female",
    "Sex" = "Sex",
    "PSQ_baseline" = "PSQ at T1 (baseline)",
    "PSQ_T1" = "PSQ at T1 (baseline)",
    "conditionSciMem:timeT2" = "SciMem x T2 (extra change vs waitlist)",
    "conditionSciSmile:timeT2" = "SciSmile x T2 (extra change vs waitlist)",
    "condition" = "Condition",
    "time" = "Time",
    "condition:time" = "Condition x time",
    "condition:Age" = "Condition x age",
    "time:Age" = "Time x age",
    "condition:Sex" = "Condition x sex",
    "time:Sex" = "Time x sex",
    "Non_compliant" = "Non-compliant",
    "Residuals" = "Residuals"
  )
  out <- unname(map[as.character(x)])
  ifelse(is.na(out), as.character(x), out)
}

pretty_fixed <- function(df) {
  data.frame(
    Effect = label_term(df$term),
    b = fmt_num(df$estimate, 2),
    SE = fmt_num(df$SE, 2),
    df = as.integer(df$df),
    t = fmt_num(df$t, 2),
    p = df$p_fmt,
    stringsAsFactors = FALSE
  )
}

pretty_anova <- function(df) {
  keep <- df$term != "Residuals"
  df <- df[keep, , drop = FALSE]
  data.frame(
    Term = label_term(df$term),
    Chisq = fmt_num(df$Chisq, 2),
    df = as.integer(df$df),
    p = df$p_fmt,
    stringsAsFactors = FALSE
  )
}

pretty_ancova <- function(df) {
  keep <- df$term != "Residuals"
  df <- df[keep, , drop = FALSE]
  f_col <- if ("F" %in% names(df)) df[["F"]] else df[["F.value"]]
  data.frame(
    Term = label_term(df$term),
    F = fmt_num(f_col, 2),
    df = as.integer(df$df),
    p = df$p_fmt,
    stringsAsFactors = FALSE
  )
}

html_esc <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

html_table <- function(df) {
  if (is.null(df) || nrow(df) == 0) return("<p><em>No rows.</em></p>")
  hdr <- paste0("<th>", html_esc(names(df)), "</th>", collapse = "")
  body <- apply(df, 1, function(row) {
    paste0("<tr>", paste0("<td>", html_esc(row), "</td>", collapse = ""), "</tr>")
  })
  paste0(
    "<table><thead><tr>", hdr, "</tr></thead><tbody>",
    paste(body, collapse = ""),
    "</tbody></table>"
  )
}

extract_fixed <- function(fit) {
  fe <- as.data.frame(summary(fit)$tTable)
  data.frame(
    term = rownames(fe),
    estimate = fe$Value,
    SE = fe$Std.Error,
    df = fe$DF,
    t = fe$`t-value`,
    p = fe$`p-value`,
    p_fmt = fmt_p(fe$`p-value`),
    sig = sig_star(fe$`p-value`),
    stringsAsFactors = FALSE
  )
}

anova_rows <- function(fit, model_name) {
  a <- as.data.frame(Anova(fit, type = "II"))
  data.frame(
    model = model_name,
    term = rownames(a),
    Chisq = a$Chisq,
    df = a$Df,
    p = a$`Pr(>Chisq)`,
    p_fmt = fmt_p(a$`Pr(>Chisq)`),
    sig = sig_star(a$`Pr(>Chisq)`),
    stringsAsFactors = FALSE
  )
}

cohens_d_change <- function(wide, g1, g2) {
  d1 <- wide$PSQ_change[wide$condition == g1]
  d2 <- wide$PSQ_change[wide$condition == g2]
  n1 <- sum(!is.na(d1)); n2 <- sum(!is.na(d2))
  m1 <- mean(d1, na.rm = TRUE); m2 <- mean(d2, na.rm = TRUE)
  s1 <- sd(d1, na.rm = TRUE); s2 <- sd(d2, na.rm = TRUE)
  sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
  d <- (m1 - m2) / sp
  data.frame(
    contrast = paste(g1, "vs", g2),
    n1 = n1, n2 = n2,
    mean_change_g1 = m1, mean_change_g2 = m2,
    d = d,
    stringsAsFactors = FALSE
  )
}

apply_filters <- function(dat, exclude_non_compliant) {
  n_start <- nrow(dat)
  dropped <- list()
  if (EXCLUDE_NON_RANDOMIZED) {
    n0 <- nrow(dat)
    dat <- dat %>% filter(Randomization == "Randomized")
    dropped$non_randomized <- n0 - nrow(dat)
  }
  if (EXCLUDE_MAJOR_EVENT) {
    n0 <- nrow(dat)
    dat <- dat %>% filter(Major_event == "No")
    dropped$major_event <- n0 - nrow(dat)
  }
  if (exclude_non_compliant) {
    n0 <- nrow(dat)
    dat <- dat %>% filter(Non_compliant == "No")
    dropped$non_compliant <- n0 - nrow(dat)
  }
  if (EXCLUDE_OTHER_STRESS) {
    n0 <- nrow(dat)
    dat <- dat %>% filter(Other_stress_management == "No")
    dropped$other_stress <- n0 - nrow(dat)
  }
  if (length(EXCLUDE_PIDS) > 0) {
    dat <- dat %>% filter(!PID %in% EXCLUDE_PIDS)
  }
  n0 <- nrow(dat)
  dat <- dat %>% filter(!is.na(PSQ_T1), !is.na(PSQ_T2))
  dropped$missing_psq <- n0 - nrow(dat)
  list(data = dat, n_start = n_start, dropped = dropped)
}

to_long <- function(dat) {
  dat %>%
    mutate(
      PID = factor(PID),
      condition = factor(
        Group,
        levels = c("WL", "SM", "SS"),
        labels = c("Waitlist", "SciMem", "SciSmile")
      ),
      Sex = factor(Sex, levels = c("Female", "Male")),
      PSQ_baseline = PSQ_T1
    ) %>%
    pivot_longer(
      cols = c(PSQ_T1, PSQ_T2),
      names_to = "time",
      values_to = "PSQ_total"
    ) %>%
    mutate(
      time = factor(if_else(time == "PSQ_T1", "T1", "T2"), levels = c("T1", "T2"))
    )
}

fit_primary <- function(long) {
  lme(
    PSQ_total ~ condition * time + Age + Sex + PSQ_baseline,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )
}

fit_reduced <- function(long) {
  lme(
    PSQ_total ~ condition * time,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )
}

fit_cov_int <- function(long) {
  lme(
    PSQ_total ~ condition * time + Age * condition + Age * time +
      Sex * condition + Sex * time + PSQ_baseline,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )
}

emm_tables <- function(fit, dat) {
  emm_ct <- emmeans(fit, ~ condition | time, data = dat)
  emm_tc <- emmeans(fit, ~ time | condition, data = dat)

  planned <- list(
    "SciSmile vs SciMem" = c(0, -1, 1),
    "SciSmile vs Waitlist" = c(-1, 0, 1),
    "SciMem vs Waitlist" = c(-1, 1, 0)
  )

  cond_at_time <- as.data.frame(
    contrast(emm_ct, method = planned, adjust = "holm")
  )
  # Holm across the three conditions, not separately inside each condition.
  time_within <- as.data.frame(test(pairs(emm_tc), by = NULL, adjust = "holm"))
  emm_df <- as.data.frame(emm_ct)

  list(
    emm = emm_df,
    cond_at_time = cond_at_time,
    time_within = time_within
  )
}

run_pipeline <- function(wide_in, sample_label, extra_covariate = NULL) {
  long <- to_long(wide_in)
  n_pid <- n_distinct(long$PID)
  n_by_cond <- as.list(table(wide_in$Group))

  desc <- long %>%
    group_by(condition, time) %>%
    summarise(
      n = n(),
      mean = mean(PSQ_total, na.rm = TRUE),
      sd = sd(PSQ_total, na.rm = TRUE),
      .groups = "drop"
    )

  wide <- wide_in %>%
    mutate(
      condition = factor(
        Group,
        levels = c("WL", "SM", "SS"),
        labels = c("Waitlist", "SciMem", "SciSmile")
      ),
      PSQ_change = PSQ_T2 - PSQ_T1
    )

  change_desc <- wide %>%
    group_by(condition) %>%
    summarise(
      n = n(),
      mean_T1 = mean(PSQ_T1, na.rm = TRUE),
      sd_T1 = sd(PSQ_T1, na.rm = TRUE),
      mean_T2 = mean(PSQ_T2, na.rm = TRUE),
      sd_T2 = sd(PSQ_T2, na.rm = TRUE),
      mean_change = mean(PSQ_change, na.rm = TRUE),
      sd_change = sd(PSQ_change, na.rm = TRUE),
      .groups = "drop"
    )

  form_extra <- if (is.null(extra_covariate)) {
    PSQ_total ~ condition * time + Age + Sex + PSQ_baseline
  } else {
    as.formula(paste(
      "PSQ_total ~ condition * time + Age + Sex + PSQ_baseline +",
      extra_covariate
    ))
  }

  model <- lme(
    form_extra,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )

  model_red <- fit_reduced(long)
  model_int <- fit_cov_int(long)

  anova_primary <- anova_rows(model, "primary")
  anova_red <- anova_rows(model_red, "reduced")
  anova_int <- anova_rows(model_int, "covariate_interactions")
  fixed_primary <- extract_fixed(model)
  fixed_reduced <- extract_fixed(model_red)

  cov_terms <- c("Age", "Sex")
  cov_int_terms <- grep("Age:|Sex:|:Age|:Sex", anova_int$term, value = TRUE)

  cov_main_p <- anova_primary$p[anova_primary$term %in% cov_terms]
  cov_int_p <- anova_int$p[anova_int$term %in% cov_int_terms]
  covariates_nonsignificant <- all(c(cov_main_p, cov_int_p) > ALPHA, na.rm = TRUE)
  drop_covariates <- if (RETAIN_AGE_SEX) FALSE else covariates_nonsignificant

  interaction_p <- anova_primary$p[anova_primary$term == "condition:time"]
  interaction_sig <- !is.na(interaction_p) && interaction_p < ALPHA

  post <- emm_tables(model, long)
  post_red <- emm_tables(model_red, long)

  # T2 ANCOVA, baseline as covariate
  ancova <- lm(PSQ_T2 ~ condition + PSQ_T1 + Age + Sex, data = wide)
  ancova_anova <- as.data.frame(Anova(ancova, type = "II"))
  ancova_rows_df <- data.frame(
    term = rownames(ancova_anova),
    F = ancova_anova$`F value`,
    df = ancova_anova$Df,
    p = ancova_anova$`Pr(>F)`,
    p_fmt = fmt_p(ancova_anova$`Pr(>F)`),
    sig = sig_star(ancova_anova$`Pr(>F)`),
    stringsAsFactors = FALSE
  )
  ancova_emm <- as.data.frame(
    contrast(
      emmeans(ancova, ~ condition),
      method = list(
        "SciSmile vs SciMem" = c(0, -1, 1),
        "SciSmile vs Waitlist" = c(-1, 0, 1),
        "SciMem vs Waitlist" = c(-1, 1, 0)
      ),
      adjust = "holm"
    )
  )

  d_ss_sm <- cohens_d_change(wide, "SciSmile", "SciMem")
  d_ss_wl <- cohens_d_change(wide, "SciSmile", "Waitlist")
  d_sm_wl <- cohens_d_change(wide, "SciMem", "Waitlist")
  cohens <- bind_rows(d_ss_sm, d_ss_wl, d_sm_wl)

  vc <- VarCorr(model)
  sigma_pid <- as.numeric(vc[1, "StdDev"])
  sigma_res <- as.numeric(vc[2, "StdDev"])
  icc <- sigma_pid^2 / (sigma_pid^2 + sigma_res^2)

  list(
    sample = sample_label,
    n = n_pid,
    n_by_group = list(
      Waitlist = as.integer(sum(wide_in$Group == "WL")),
      SciMem = as.integer(sum(wide_in$Group == "SM")),
      SciSmile = as.integer(sum(wide_in$Group == "SS"))
    ),
    desc = desc,
    change_desc = change_desc,
    anova_primary = anova_primary,
    anova_reduced = anova_red,
    anova_cov_int = anova_int,
    fixed_primary = fixed_primary,
    fixed_reduced = fixed_reduced,
    drop_covariates = drop_covariates,
    covariates_nonsignificant = covariates_nonsignificant,
    interaction_p = interaction_p,
    interaction_sig = interaction_sig,
    emm = post$emm,
    cond_at_time = post$cond_at_time,
    time_within = post$time_within,
    emm_reduced = post_red$emm,
    cond_at_time_reduced = post_red$cond_at_time,
    time_within_reduced = post_red$time_within,
    ancova_anova = ancova_rows_df,
    ancova_contrasts = ancova_emm,
    cohens_d = cohens,
    icc = icc,
    sigma_pid = sigma_pid,
    sigma_res = sigma_res,
    model_summary = capture.output(summary(model))
  )
}

df_to_list <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(list())
  lapply(seq_len(nrow(df)), function(i) {
    row <- as.list(df[i, , drop = FALSE])
    lapply(row, function(x) {
      if (is.factor(x)) as.character(x) else unname(x)
    })
  })
}

# load / filter
raw <- read.csv(input_file, stringsAsFactors = FALSE)
stopifnot(all(c("PID", "Age", "Sex", "Group", "PSQ_T1", "PSQ_T2") %in% names(raw)))

# 107: SciMem -> SciSmile for this run only
pid_107 <- raw$PID == 107
if (!any(pid_107)) {
  stop("PID 107 not found in the master file; cannot recode SM -> SS.")
}
cat("PID 107 original Group:", as.character(raw$Group[pid_107]), "\n")
raw$Group[pid_107] <- "SS"
cat("PID 107 recoded Group: ", as.character(raw$Group[pid_107]),
    " (SM -> SS for this analysis only)\n", sep = "")

pp <- apply_filters(raw, exclude_non_compliant = TRUE)
itt <- apply_filters(raw, exclude_non_compliant = FALSE)

cat("Master N:", nrow(raw), "\n")
cat("Restricted sample N:", nrow(pp$data), "\n")
print(pp$dropped)
cat("ITT in this script (still excludes other stress) N:", nrow(itt$data), "\n")
print(itt$dropped)
cat("Group counts (restricted sample):\n")
print(table(pp$data$Group))

if (nrow(pp$data) == 0) stop("Primary sample is empty — check filters.")

# models
res_pp <- run_pipeline(pp$data, "per-protocol")
res_itt <- run_pipeline(itt$data, "ITT")

itt_long <- to_long(itt$data) %>%
  mutate(Non_compliant = factor(Non_compliant, levels = c("No", "Yes")))
res_itt_comp <- run_pipeline(itt$data, "ITT + Non_compliant")
# ITT with non-compliance as a covariate
model_comp <- lme(
  PSQ_total ~ condition * time + Age + Sex + PSQ_baseline + Non_compliant,
  random = ~ 1 | PID,
  data = itt_long,
  method = "REML",
  na.action = na.omit
)
anova_comp <- anova_rows(model_comp, "ITT_plus_noncompliant")

# tables for console / html
descriptives_psq <- res_pp$change_desc %>%
  transmute(
    Condition = as.character(condition),
    n = n,
    `T1 mean (SD)` = paste0(fmt_num(mean_T1), " (", fmt_num(sd_T1), ")"),
    `T2 mean (SD)` = paste0(fmt_num(mean_T2), " (", fmt_num(sd_T2), ")"),
    `Change T2-T1` = paste0(fmt_num(mean_change), " (", fmt_num(sd_change), ")")
  )

lme_coefficients <- pretty_fixed(res_pp$fixed_primary)
anova_primary <- pretty_anova(res_pp$anova_primary)
anova_covariates <- pretty_anova(res_pp$anova_cov_int)
anova_no_covariates <- pretty_anova(res_pp$anova_reduced)

contrasts_at_time <- data.frame(
  Contrast = as.character(res_pp$cond_at_time$contrast),
  Time = as.character(res_pp$cond_at_time$time),
  Estimate = fmt_num(res_pp$cond_at_time$estimate, 2),
  SE = fmt_num(res_pp$cond_at_time$SE, 2),
  t = fmt_num(res_pp$cond_at_time$t.ratio, 2),
  `p (Holm)` = fmt_p(res_pp$cond_at_time$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

change_within_group <- data.frame(
  Condition = as.character(res_pp$time_within$condition),
  `T1 minus T2` = fmt_num(res_pp$time_within$estimate, 2),
  SE = fmt_num(res_pp$time_within$SE, 2),
  t = fmt_num(res_pp$time_within$t.ratio, 2),
  `p (Holm)` = fmt_p(res_pp$time_within$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

cohens_d <- data.frame(
  Contrast = res_pp$cohens_d$contrast,
  n = paste(res_pp$cohens_d$n1, "vs", res_pp$cohens_d$n2),
  d = fmt_num(res_pp$cohens_d$d, 2),
  stringsAsFactors = FALSE
)

ancova_table <- pretty_ancova(res_pp$ancova_anova)
lme_coefficients_itt <- pretty_fixed(res_itt$fixed_primary)
anova_itt <- pretty_anova(res_itt$anova_primary)
anova_itt_compliance <- pretty_anova(anova_comp)
sample_primary <- pp$data
sample_itt <- itt$data

print_block <- function(title, df) {
  cat("\n", title, "\n", sep = "")
  print(df, row.names = FALSE, right = FALSE)
}

cat("\n========== PSQ-30 RESTRICTED SAMPLE ==========\n")
cat("Excludes: non-randomized, major events, non-compliance, other stress management\n")
cat("PID 107 recoded SM -> SS (this script only)\n")
cat("Model: PSQ ~ condition x time + age + sex + PSQ_T1\n")
cat("Sample: per-protocol N = ", res_pp$n,
    "  (Waitlist ", res_pp$n_by_group$Waitlist,
    " / SciMem ", res_pp$n_by_group$SciMem,
    " / SciSmile ", res_pp$n_by_group$SciSmile, ")\n", sep = "")
cat("Condition x time: p = ", fmt_p(res_pp$interaction_p),
    if (res_pp$interaction_sig) "  (significant)" else "  (not significant)",
    "\n", sep = "")

print_block("Observed PSQ-30", descriptives_psq)
print_block("Linear mixed model", lme_coefficients)
print_block("Type II ANOVA", anova_primary)
print_block("Change within each group (Holm)", change_within_group)
print_block("Group contrasts at each time (Holm)", contrasts_at_time)
print_block("Cohen's d on change (T2-T1)", cohens_d)
print_block("T2 ANCOVA (baseline PSQ)", ancova_table)

cat("\n---------- ITT sensitivity (N = ", res_itt$n, ") ----------\n", sep = "")
print_block("Type II ANOVA — ITT", anova_itt)
print_block("Type II ANOVA — ITT + non-compliant", anova_itt_compliance)

# csv / html / json
write.csv(res_pp$fixed_primary, file.path(out_dir, "lme_fixed_primary.csv"), row.names = FALSE)
write.csv(res_pp$fixed_reduced, file.path(out_dir, "lme_fixed_sensitivity_nocov.csv"), row.names = FALSE)
write.csv(res_itt$fixed_primary, file.path(out_dir, "lme_fixed_itt.csv"), row.names = FALSE)
write.csv(extract_fixed(model_comp), file.path(out_dir, "lme_fixed_itt_noncompliant.csv"), row.names = FALSE)
write.csv(res_pp$anova_primary, file.path(out_dir, "anova_primary_perprotocol.csv"), row.names = FALSE)
write.csv(res_pp$anova_cov_int, file.path(out_dir, "anova_covariate_interactions.csv"), row.names = FALSE)
write.csv(res_pp$anova_reduced, file.path(out_dir, "anova_reduced_perprotocol.csv"), row.names = FALSE)
write.csv(res_pp$emm, file.path(out_dir, "emm_primary.csv"), row.names = FALSE)
write.csv(res_pp$cond_at_time, file.path(out_dir, "posthoc_condition_at_time.csv"), row.names = FALSE)
write.csv(res_pp$time_within, file.path(out_dir, "posthoc_time_within_condition.csv"), row.names = FALSE)
write.csv(res_pp$ancova_anova, file.path(out_dir, "ancova_T2_baseline.csv"), row.names = FALSE)
write.csv(res_pp$ancova_contrasts, file.path(out_dir, "ancova_T2_contrasts.csv"), row.names = FALSE)
write.csv(res_pp$cohens_d, file.path(out_dir, "cohens_d_change.csv"), row.names = FALSE)
write.csv(res_pp$change_desc, file.path(out_dir, "descriptives_psq_by_group.csv"), row.names = FALSE)
write.csv(anova_comp, file.path(out_dir, "anova_itt_plus_noncompliant.csv"), row.names = FALSE)
write.csv(res_itt$anova_primary, file.path(out_dir, "anova_primary_itt.csv"), row.names = FALSE)

payload <- list(
  date = as.character(Sys.Date()),
  protocol = "PSQ-30 restricted sample (no other stress, no major event, compliant): condition * time + age + sex + PSQ_T1; ANOVA Type II",
  filters = list(
    exclude_major_event = EXCLUDE_MAJOR_EVENT,
    exclude_non_compliant = EXCLUDE_NON_COMPLIANT,
    exclude_other_stress = EXCLUDE_OTHER_STRESS,
    exclude_non_randomized = EXCLUDE_NON_RANDOMIZED
  ),
  master_n = nrow(raw),
  dropped_pp = pp$dropped,
  dropped_itt = itt$dropped,
  primary = list(
    sample = res_pp$sample,
    n = res_pp$n,
    n_by_group = res_pp$n_by_group,
    icc = res_pp$icc,
    drop_covariates = res_pp$drop_covariates,
    covariates_nonsignificant = res_pp$covariates_nonsignificant,
    interaction_p = res_pp$interaction_p,
    interaction_sig = res_pp$interaction_sig,
    desc = df_to_list(res_pp$desc),
    change_desc = df_to_list(res_pp$change_desc),
    fixed_primary = df_to_list(res_pp$fixed_primary),
    fixed_reduced = df_to_list(res_pp$fixed_reduced),
    anova_primary = df_to_list(res_pp$anova_primary),
    anova_cov_int = df_to_list(res_pp$anova_cov_int),
    anova_reduced = df_to_list(res_pp$anova_reduced),
    emm = df_to_list(res_pp$emm),
    cond_at_time = df_to_list(res_pp$cond_at_time),
    time_within = df_to_list(res_pp$time_within),
    emm_reduced = df_to_list(res_pp$emm_reduced),
    cond_at_time_reduced = df_to_list(res_pp$cond_at_time_reduced),
    time_within_reduced = df_to_list(res_pp$time_within_reduced),
    ancova_anova = df_to_list(res_pp$ancova_anova),
    ancova_contrasts = df_to_list(res_pp$ancova_contrasts),
    cohens_d = df_to_list(res_pp$cohens_d)
  ),
  itt = list(
    sample = res_itt$sample,
    n = res_itt$n,
    n_by_group = res_itt$n_by_group,
    interaction_p = res_itt$interaction_p,
    interaction_sig = res_itt$interaction_sig,
    drop_covariates = res_itt$drop_covariates,
    change_desc = df_to_list(res_itt$change_desc),
    fixed_primary = df_to_list(res_itt$fixed_primary),
    anova_primary = df_to_list(res_itt$anova_primary),
    emm = df_to_list(res_itt$emm),
    cond_at_time = df_to_list(res_itt$cond_at_time),
    time_within = df_to_list(res_itt$time_within),
    anova_plus_noncompliant = df_to_list(anova_comp)
  )
)

html_out <- file.path(out_dir, "psq30_restricted_report.html")
headline <- if (res_pp$interaction_sig) {
  paste0(
    "Condition x time is significant (p = ", fmt_p(res_pp$interaction_p), ")."
  )
} else {
  paste0(
    "Condition x time is not significant at alpha = .05 ",
    "(chi-square(2) = ", fmt_num(res_pp$anova_primary$Chisq[res_pp$anova_primary$term == "condition:time"], 2),
    ", p = ", fmt_p(res_pp$interaction_p), ")."
  )
}

html <- paste0(
  "<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'>",
  "<title>PSQ-30 restricted sample (no other stress)</title><style>",
  "body{font-family:-apple-system,BlinkMacSystemFont,Segoe UI,Helvetica,Arial,sans-serif;",
  "max-width:920px;margin:32px auto;padding:0 24px;line-height:1.45;color:#1a1a1a;}",
  "h1{font-size:22px;margin-bottom:4px;} h2{font-size:16px;margin-top:32px;}",
  "p.sub{color:#555;margin-top:0;} .note{background:#f4f4f5;padding:12px 14px;border-radius:6px;}",
  "table{border-collapse:collapse;width:100%;font-size:14px;margin:12px 0 8px;}",
  "th,td{border-bottom:1px solid #ddd;padding:6px 8px;text-align:left;}",
  "th{font-weight:600;color:#333;} td:not(:first-child),th:not(:first-child){text-align:right;}",
  "code{font-size:13px;background:#f4f4f5;padding:1px 5px;border-radius:3px;}",
  "</style></head><body>",
  "<h1>PSQ-30 restricted sample</h1>",
  "<p class='sub'>Excludes other stress-management techniques, major events, and non-compliance. N = ", res_pp$n,
  " (Waitlist ", res_pp$n_by_group$Waitlist,
  " / SciMem ", res_pp$n_by_group$SciMem,
  " / SciSmile ", res_pp$n_by_group$SciSmile,
  "). Randomized, no major event, &ge;80% compliant, no other stress management.</p>",
  "<p class='note'><strong>PID 107:</strong> recoded SM &rarr; SS in this script only ",
  "(master file and primary analysis unchanged).</p>",
  "<p class='note'><strong>Result.</strong> ", html_esc(headline),
  " Model: <code>PSQ_total ~ condition * time + Age + Sex + PSQ_T1</code>,",
  " random intercept per person, REML, Type II ANOVA.</p>",
  "<h2>Observed PSQ-30</h2>", html_table(descriptives_psq),
  "<h2>Linear mixed model</h2>", html_table(lme_coefficients),
  "<p class='sub'>Reference: waitlist, T1, female. Random intercept SD &approx; 0 because baseline PSQ accounts for between-person differences.</p>",
  "<h2>Type II ANOVA</h2>", html_table(anova_primary),
  "<h2>Change within each group</h2>", html_table(change_within_group),
  "<h2>Group contrasts at each time (Holm)</h2>", html_table(contrasts_at_time),
  "<h2>Cohen's d on change (T2 &minus; T1)</h2>", html_table(cohens_d),
  "<h2>T2 ANCOVA with baseline PSQ</h2>", html_table(ancova_table),
  "<h2>ITT sensitivity (N = ", res_itt$n, ")</h2>",
  "<p class='sub'>Same model; still excludes other stress; includes non-compliant. Condition x time p = ",
  fmt_p(res_itt$interaction_p), ".</p>",
  html_table(anova_itt),
  "<p class='sub'>Generated ", html_esc(as.character(Sys.time())),
  " from psq30_exclude_other_stress.R</p>",
  "</body></html>"
)
writeLines(html, html_out)

json_out <- file.path(out_dir, "psq30_primary_results.json")
write(
  toJSON(payload, auto_unbox = TRUE, pretty = TRUE, na = "null", digits = 6),
  json_out
)

write.csv(lme_coefficients, file.path(out_dir, "readable_lme_coefficients.csv"), row.names = FALSE)
write.csv(anova_primary, file.path(out_dir, "readable_anova_primary.csv"), row.names = FALSE)
write.csv(descriptives_psq, file.path(out_dir, "readable_descriptives.csv"), row.names = FALSE)
write.csv(contrasts_at_time, file.path(out_dir, "readable_contrasts.csv"), row.names = FALSE)

sink(file.path(out_dir, "psq30_primary_model_summary.txt"))
cat("=== Primary per-protocol model ===\n")
print(summary(fit_primary(to_long(pp$data))))
cat("\n=== Sensitivity without age/sex ===\n")
print(summary(fit_reduced(to_long(pp$data))))
cat("\n=== ITT + Non_compliant ===\n")
print(summary(model_comp))
sink()

cat("\n----------------------------------------\n")
cat("report:\n  ", html_out, "\n", sep = "")
cat("----------------------------------------\n")

if (interactive()) {
  utils::browseURL(html_out)
}
