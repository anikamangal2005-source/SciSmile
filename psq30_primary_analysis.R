# PSQ-30 mixed models (per-protocol + ITT)
# lme: PSQ ~ condition * time + age + sex, random intercept
# baseline only goes into the T2 ANCOVA
# additional model: same formula + number of completed sessions
# data: PROCESSED/DEMO/Demographics_master_96.csv
# sessions: PROCESSED/all_participants_complete_sessions.csv
# writes to PROCESSED/ANALYSIS/

library(dplyr)
library(tidyr)
library(nlme)
library(car)
library(emmeans)
library(jsonlite)

proj_dir <- "/Users/anikamangal/Desktop/DATA SCISMILE"
input_file <- file.path(proj_dir, "PROCESSED", "DEMO", "Demographics_master_96.csv")
sessions_file <- file.path(proj_dir, "PROCESSED", "all_participants_complete_sessions.csv")
out_dir <- file.path(proj_dir, "PROCESSED", "ANALYSIS")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# same sample as Table 1
EXCLUDE_MAJOR_EVENT    <- TRUE
EXCLUDE_NON_COMPLIANT  <- TRUE   # PP
EXCLUDE_OTHER_STRESS   <- FALSE
EXCLUDE_NON_RANDOMIZED <- TRUE
EXCLUDE_PIDS           <- c()

ALPHA <- 0.05
RETAIN_AGE_SEX <- TRUE  # leave age/sex in even if ns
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
    "n_sessions" = "Completed sessions",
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

# CI on d (noncentral t)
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
  ncp_low <- ncp_at(1 - alpha / 2)
  ncp_high <- ncp_at(alpha / 2)
  c(ncp_low / k, ncp_high / k)
}

cohens_d_change <- function(wide, g1, g2) {
  d1 <- wide$PSQ_change[wide$condition == g1]
  d2 <- wide$PSQ_change[wide$condition == g2]
  n1 <- sum(!is.na(d1)); n2 <- sum(!is.na(d2))
  m1 <- mean(d1, na.rm = TRUE); m2 <- mean(d2, na.rm = TRUE)
  s1 <- sd(d1, na.rm = TRUE); s2 <- sd(d2, na.rm = TRUE)
  sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
  d <- (m1 - m2) / sp
  ci <- ci_cohens_d(d, n1, n2)
  data.frame(
    contrast = paste(g1, "vs", g2),
    n1 = n1, n2 = n2,
    mean_change_g1 = m1, mean_change_g2 = m2,
    d = d,
    ci_low = ci[1],
    ci_high = ci[2],
    stringsAsFactors = FALSE
  )
}

apply_filters <- function(dat, exclude_non_compliant, exclude_major_event = EXCLUDE_MAJOR_EVENT) {
  n_start <- nrow(dat)
  dropped <- list()
  if (EXCLUDE_NON_RANDOMIZED) {
    n0 <- nrow(dat)
    dat <- dat %>% filter(Randomization == "Randomized")
    dropped$non_randomized <- n0 - nrow(dat)
  }
  if (exclude_major_event) {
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
    PSQ_total ~ condition * time + Age + Sex,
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
      Sex * condition + Sex * time,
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

  ct_holm <- contrast(emm_ct, method = planned, adjust = "holm")
  cond_at_time <- as.data.frame(ct_holm)
  ci_at_time <- as.data.frame(
    confint(contrast(emm_ct, method = planned, adjust = "none"))
  )
  cond_at_time$ci_low <- ci_at_time$lower.CL
  cond_at_time$ci_high <- ci_at_time$upper.CL
  # Holm across the three conditions, not separately inside each condition.
  time_within <- as.data.frame(test(pairs(emm_tc), by = NULL, adjust = "holm"))
  emm_df <- as.data.frame(emm_ct)

  list(
    emm = emm_df,
    cond_at_time = cond_at_time,
    time_within = time_within
  )
}

# extra T2-T1 change, unadjusted
pairwise_change_contrasts <- function(fit, dat) {
  emm <- emmeans(fit, ~ condition * time, data = dat)
  grd <- emm@grid
  specs <- list(
    "SciSmile vs Waitlist (T2-T1 change)" = c("SciSmile", "Waitlist"),
    "SciMem vs Waitlist (T2-T1 change)" = c("SciMem", "Waitlist"),
    "SciSmile vs SciMem (T2-T1 change)" = c("SciSmile", "SciMem")
  )
  coefs <- lapply(specs, function(ab) {
    a <- ab[1]
    b <- ab[2]
    vapply(seq_len(nrow(grd)), function(i) {
      cond <- as.character(grd$condition[i])
      tm <- as.character(grd$time[i])
      w_grp <- if (identical(cond, a)) 1 else if (identical(cond, b)) -1 else 0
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
    p_fmt = fmt_p(df_ct$p.value),
    ci_low = ci$lower.CL,
    ci_high = ci$upper.CL,
    stringsAsFactors = FALSE
  )
}

# exploratory: mean of the two apps vs waitlist
active_vs_waitlist_change <- function(fit, dat) {
  emm <- emmeans(fit, ~ condition * time, data = dat)
  grd <- emm@grid
  coef <- vapply(seq_len(nrow(grd)), function(i) {
    cond <- as.character(grd$condition[i])
    tm <- as.character(grd$time[i])
    w_cond <- switch(cond, Waitlist = -1, SciMem = 0.5, SciSmile = 0.5, 0)
    w_time <- if (identical(tm, "T2")) 1 else if (identical(tm, "T1")) -1 else 0
    w_cond * w_time
  }, numeric(1))
  if (abs(sum(coef)) > 1e-10) {
    stop("Active vs waitlist contrast coefficients do not sum to 0.")
  }
  ct <- contrast(
    emm,
    method = list("Active apps vs waitlist (T2-T1 change)" = coef)
  )
  df_ct <- as.data.frame(ct)
  ci <- as.data.frame(confint(ct))
  data.frame(
    contrast = as.character(df_ct$contrast),
    estimate = df_ct$estimate,
    SE = df_ct$SE,
    df = df_ct$df,
    t = df_ct$t.ratio,
    p = df_ct$p.value,
    p_fmt = fmt_p(df_ct$p.value),
    ci_low = ci$lower.CL,
    ci_high = ci$upper.CL,
    stringsAsFactors = FALSE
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
    PSQ_total ~ condition * time + Age + Sex
  } else {
    as.formula(paste(
      "PSQ_total ~ condition * time + Age + Sex +",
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
  active_contrast <- active_vs_waitlist_change(model, long)
  change_contrasts <- pairwise_change_contrasts(model, long)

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
    change_contrasts = change_contrasts,
    active_vs_waitlist = active_contrast,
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

# One row in the session file is one completed session.
# Waitlist participants did not use an app and are given 0 sessions.
count_completed_sessions <- function(path) {
  if (!file.exists(path)) {
    stop("Session file not found: ", path)
  }
  sess <- read.csv(path, sep = ";", stringsAsFactors = FALSE, dec = ",")
  stopifnot(all(c("PID", "Mood_Post", "Stress_Post") %in% names(sess)))
  sess <- sess[!is.na(sess$Mood_Post) & !is.na(sess$Stress_Post) &
                 sess$Mood_Post != "" & sess$Stress_Post != "", , drop = FALSE]
  counts <- as.data.frame(table(PID = sess$PID), stringsAsFactors = FALSE)
  names(counts)[2] <- "n_sessions"
  counts$PID <- as.integer(counts$PID)
  counts$n_sessions <- as.integer(counts$n_sessions)
  counts
}

# load / filter
raw <- read.csv(input_file, stringsAsFactors = FALSE)
stopifnot(all(c("PID", "Age", "Sex", "Group", "PSQ_T1", "PSQ_T2") %in% names(raw)))

session_counts <- count_completed_sessions(sessions_file)
raw <- raw %>%
  left_join(session_counts, by = "PID") %>%
  mutate(
    n_sessions = ifelse(Group == "WL", 0L, n_sessions)
  )
missing_sessions <- raw$PID[raw$Group %in% c("SM", "SS") & is.na(raw$n_sessions)]
if (length(missing_sessions) > 0) {
  stop("No completed-session rows for app PID(s): ", paste(missing_sessions, collapse = ", "))
}
write.csv(
  raw %>% select(PID, Group, Randomization, Major_event, Non_compliant, n_sessions),
  file.path(out_dir, "psq_session_counts.csv"),
  row.names = FALSE
)

pp <- apply_filters(raw, exclude_non_compliant = TRUE, exclude_major_event = TRUE)
itt <- apply_filters(raw, exclude_non_compliant = FALSE, exclude_major_event = FALSE)

cat("Master N:", nrow(raw), "\n")
cat("Primary (per-protocol) N:", nrow(pp$data), "\n")
print(pp$dropped)
cat("ITT N:", nrow(itt$data), "\n")
print(itt$dropped)
cat("Group counts (primary):\n")
print(table(pp$data$Group))

if (nrow(pp$data) == 0) stop("Primary sample is empty — check filters.")

# models
res_pp <- run_pipeline(pp$data, "per-protocol")
res_itt <- run_pipeline(itt$data, "ITT")
pp_sm_ss <- res_pp$change_contrasts[
  grepl("SciSmile vs SciMem", res_pp$change_contrasts$contrast), ,
  drop = FALSE
]
itt_sm_ss <- res_itt$change_contrasts[
  grepl("SciSmile vs SciMem", res_itt$change_contrasts$contrast), ,
  drop = FALSE
]

itt_long <- to_long(itt$data) %>%
  mutate(Non_compliant = factor(Non_compliant, levels = c("No", "Yes")))
res_itt_comp <- run_pipeline(itt$data, "ITT + Non_compliant")
# ITT with non-compliance as a covariate
model_comp <- lme(
  PSQ_total ~ condition * time + Age + Sex + Non_compliant,
  random = ~ 1 | PID,
  data = itt_long,
  method = "REML",
  na.action = na.omit
)
anova_comp <- anova_rows(model_comp, "ITT_plus_noncompliant")

# sessions as a covariate, same role as age and sex
fit_sessions <- function(dat) {
  long <- to_long(dat)
  lme(
    PSQ_total ~ condition * time + Age + Sex + n_sessions,
    random = ~ 1 | PID,
    data = long,
    method = "REML",
    na.action = na.omit
  )
}
model_sessions_pp <- fit_sessions(pp$data)
model_sessions_itt <- fit_sessions(itt$data)
anova_sessions_pp <- anova_rows(model_sessions_pp, "per_protocol_sessions")
anova_sessions_itt <- anova_rows(model_sessions_itt, "ITT_sessions")
fixed_sessions_pp <- extract_fixed(model_sessions_pp)
fixed_sessions_itt <- extract_fixed(model_sessions_itt)

session_summary <- function(dat) {
  dat %>%
    group_by(Group) %>%
    summarise(
      n = n(),
      mean_sessions = mean(n_sessions),
      sd_sessions = sd(n_sessions),
      min_sessions = min(n_sessions),
      max_sessions = max(n_sessions),
      .groups = "drop"
    )
}
sessions_pp <- session_summary(pp$data)
sessions_itt <- session_summary(itt$data)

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
  `95% CI` = paste0(
    fmt_num(res_pp$cond_at_time$ci_low, 2), " to ",
    fmt_num(res_pp$cond_at_time$ci_high, 2)
  ),
  `p (Holm)` = fmt_p(res_pp$cond_at_time$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

change_within_group <- data.frame(
  Condition = as.character(res_pp$time_within$condition),
  `T1 minus T2` = fmt_num(res_pp$time_within$estimate, 2),
  SE = fmt_num(res_pp$time_within$SE, 2),
  df = as.integer(res_pp$time_within$df),
  t = fmt_num(res_pp$time_within$t.ratio, 2),
  `p (Holm)` = fmt_p(res_pp$time_within$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

cohens_d <- data.frame(
  Contrast = res_pp$cohens_d$contrast,
  n = paste(res_pp$cohens_d$n1, "vs", res_pp$cohens_d$n2),
  d = fmt_num(res_pp$cohens_d$d, 2),
  `95% CI` = paste0(
    fmt_num(res_pp$cohens_d$ci_low, 2), " to ",
    fmt_num(res_pp$cohens_d$ci_high, 2)
  ),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

change_contrasts_tbl <- data.frame(
  Contrast = res_pp$change_contrasts$contrast,
  Estimate = fmt_num(res_pp$change_contrasts$estimate, 2),
  SE = fmt_num(res_pp$change_contrasts$SE, 2),
  df = as.integer(res_pp$change_contrasts$df),
  t = fmt_num(res_pp$change_contrasts$t, 2),
  `95% CI` = paste0(
    fmt_num(res_pp$change_contrasts$ci_low, 2), " to ",
    fmt_num(res_pp$change_contrasts$ci_high, 2)
  ),
  p = res_pp$change_contrasts$p_fmt,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

ancova_table <- pretty_ancova(res_pp$ancova_anova)
lme_coefficients_itt <- pretty_fixed(res_itt$fixed_primary)
anova_itt <- pretty_anova(res_itt$anova_primary)
anova_itt_compliance <- pretty_anova(anova_comp)

descriptives_psq_itt <- res_itt$change_desc %>%
  transmute(
    Condition = as.character(condition),
    n = n,
    `T1 mean (SD)` = paste0(fmt_num(mean_T1), " (", fmt_num(sd_T1), ")"),
    `T2 mean (SD)` = paste0(fmt_num(mean_T2), " (", fmt_num(sd_T2), ")"),
    `Change T2-T1` = paste0(fmt_num(mean_change), " (", fmt_num(sd_change), ")")
  )

contrasts_at_time_itt <- data.frame(
  Contrast = as.character(res_itt$cond_at_time$contrast),
  Time = as.character(res_itt$cond_at_time$time),
  Estimate = fmt_num(res_itt$cond_at_time$estimate, 2),
  SE = fmt_num(res_itt$cond_at_time$SE, 2),
  t = fmt_num(res_itt$cond_at_time$t.ratio, 2),
  `95% CI` = paste0(
    fmt_num(res_itt$cond_at_time$ci_low, 2), " to ",
    fmt_num(res_itt$cond_at_time$ci_high, 2)
  ),
  `p (Holm)` = fmt_p(res_itt$cond_at_time$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

change_within_group_itt <- data.frame(
  Condition = as.character(res_itt$time_within$condition),
  `T1 minus T2` = fmt_num(res_itt$time_within$estimate, 2),
  SE = fmt_num(res_itt$time_within$SE, 2),
  df = as.integer(res_itt$time_within$df),
  t = fmt_num(res_itt$time_within$t.ratio, 2),
  `p (Holm)` = fmt_p(res_itt$time_within$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

cohens_d_itt <- data.frame(
  Contrast = res_itt$cohens_d$contrast,
  n = paste(res_itt$cohens_d$n1, "vs", res_itt$cohens_d$n2),
  d = fmt_num(res_itt$cohens_d$d, 2),
  `95% CI` = paste0(
    fmt_num(res_itt$cohens_d$ci_low, 2), " to ",
    fmt_num(res_itt$cohens_d$ci_high, 2)
  ),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

change_contrasts_itt <- data.frame(
  Contrast = res_itt$change_contrasts$contrast,
  Estimate = fmt_num(res_itt$change_contrasts$estimate, 2),
  SE = fmt_num(res_itt$change_contrasts$SE, 2),
  df = as.integer(res_itt$change_contrasts$df),
  t = fmt_num(res_itt$change_contrasts$t, 2),
  `95% CI` = paste0(
    fmt_num(res_itt$change_contrasts$ci_low, 2), " to ",
    fmt_num(res_itt$change_contrasts$ci_high, 2)
  ),
  p = res_itt$change_contrasts$p_fmt,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

ancova_table_itt <- pretty_ancova(res_itt$ancova_anova)
ancova_contrasts_itt <- data.frame(
  Contrast = as.character(res_itt$ancova_contrasts$contrast),
  Estimate = fmt_num(res_itt$ancova_contrasts$estimate, 2),
  SE = fmt_num(res_itt$ancova_contrasts$SE, 2),
  t = fmt_num(res_itt$ancova_contrasts$t.ratio, 2),
  `p (Holm)` = fmt_p(res_itt$ancova_contrasts$p.value),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

sample_primary <- pp$data
sample_itt <- itt$data

print_block <- function(title, df) {
  cat("\n", title, "\n", sep = "")
  print(df, row.names = FALSE, right = FALSE)
}

cat("\n========== PSQ-30 PRIMARY ANALYSIS ==========\n")
cat("Model: PSQ ~ condition x time + age + sex\n")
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
print_block("Difference in T1-T2 change (nominal 95% CI)", change_contrasts_tbl)
print_block("Cohen's d on change (T2-T1)", cohens_d)
print_block("T2 ANCOVA (baseline PSQ)", ancova_table)

cat("\n---------- Exploratory: active apps vs waitlist (equal weight) ----------\n")
cat("Contrast: 0.5*(SciSmile + SciMem) T1→T2 change minus waitlist T1→T2 change\n")
print(res_pp$active_vs_waitlist, row.names = FALSE)
cat(
  "Difference in change = ", fmt_num(res_pp$active_vs_waitlist$estimate, 2),
  "  95% CI [", fmt_num(res_pp$active_vs_waitlist$ci_low, 2), ", ",
  fmt_num(res_pp$active_vs_waitlist$ci_high, 2), "]  p = ",
  res_pp$active_vs_waitlist$p_fmt, "\n",
  sep = ""
)

cat("\n---------- ITT sensitivity (N = ", res_itt$n, ") ----------\n", sep = "")
cat("Sample: ITT N = ", res_itt$n,
    "  (Waitlist ", res_itt$n_by_group$Waitlist,
    " / SciMem ", res_itt$n_by_group$SciMem,
    " / SciSmile ", res_itt$n_by_group$SciSmile, ")\n", sep = "")
cat("Condition x time: p = ", fmt_p(res_itt$interaction_p),
    if (res_itt$interaction_sig) "  (significant)" else "  (not significant)",
    "\n", sep = "")
print_block("Observed PSQ-30 — ITT", descriptives_psq_itt)
print_block("Linear mixed model — ITT", lme_coefficients_itt)
print_block("Type II ANOVA — ITT", anova_itt)
print_block("Change within each group (Holm) — ITT", change_within_group_itt)
print_block("Group contrasts at each time (Holm) — ITT", contrasts_at_time_itt)
print_block("Difference in T1-T2 change (nominal 95% CI) — ITT", change_contrasts_itt)
print_block("Cohen's d on change (T2-T1) — ITT", cohens_d_itt)
print_block("T2 ANCOVA (baseline PSQ) — ITT", ancova_table_itt)
print_block("T2 ANCOVA contrasts (Holm) — ITT", ancova_contrasts_itt)
print_block("Type II ANOVA — ITT + non-compliant", anova_itt_compliance)

cat("\n---------- Completed sessions as a covariate ----------\n")
cat("Count: one row in all_participants_complete_sessions.csv = one completed session.\n")
cat("Waitlist sessions = 0. Sessions entered as a main effect, like age and sex.\n")
cat("\nPer-protocol session counts:\n")
print(as.data.frame(sessions_pp), row.names = FALSE)
print_block("Type II ANOVA — per-protocol + sessions", pretty_anova(anova_sessions_pp))
print_block("Fixed effects — per-protocol + sessions", pretty_fixed(fixed_sessions_pp))
cat("\nITT session counts:\n")
print(as.data.frame(sessions_itt), row.names = FALSE)
print_block("Type II ANOVA — ITT + sessions", pretty_anova(anova_sessions_itt))
print_block("Fixed effects — ITT + sessions", pretty_fixed(fixed_sessions_itt))
cat("\nITT exploratory active apps vs waitlist:\n")
print(res_itt$active_vs_waitlist, row.names = FALSE)
cat(
  "ITT difference in change = ", fmt_num(res_itt$active_vs_waitlist$estimate, 2),
  "  95% CI [", fmt_num(res_itt$active_vs_waitlist$ci_low, 2), ", ",
  fmt_num(res_itt$active_vs_waitlist$ci_high, 2), "]  p = ",
  res_itt$active_vs_waitlist$p_fmt, "\n",
  sep = ""
)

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
write.csv(res_pp$change_contrasts, file.path(out_dir, "contrast_change_pairwise.csv"), row.names = FALSE)
write.csv(res_pp$change_desc, file.path(out_dir, "descriptives_psq_by_group.csv"), row.names = FALSE)
write.csv(anova_comp, file.path(out_dir, "anova_itt_plus_noncompliant.csv"), row.names = FALSE)
write.csv(anova_sessions_pp, file.path(out_dir, "anova_sessions_perprotocol.csv"), row.names = FALSE)
write.csv(anova_sessions_itt, file.path(out_dir, "anova_sessions_itt.csv"), row.names = FALSE)
write.csv(fixed_sessions_pp, file.path(out_dir, "lme_fixed_sessions_perprotocol.csv"), row.names = FALSE)
write.csv(fixed_sessions_itt, file.path(out_dir, "lme_fixed_sessions_itt.csv"), row.names = FALSE)
write.csv(sessions_pp, file.path(out_dir, "session_counts_perprotocol.csv"), row.names = FALSE)
write.csv(sessions_itt, file.path(out_dir, "session_counts_itt.csv"), row.names = FALSE)
write.csv(res_itt$anova_primary, file.path(out_dir, "anova_primary_itt.csv"), row.names = FALSE)
write.csv(res_pp$active_vs_waitlist, file.path(out_dir, "contrast_active_vs_waitlist.csv"), row.names = FALSE)
write.csv(res_itt$active_vs_waitlist, file.path(out_dir, "contrast_active_vs_waitlist_itt.csv"), row.names = FALSE)
write.csv(res_itt$emm, file.path(out_dir, "emm_itt.csv"), row.names = FALSE)
write.csv(res_itt$cond_at_time, file.path(out_dir, "posthoc_condition_at_time_itt.csv"), row.names = FALSE)
write.csv(res_itt$time_within, file.path(out_dir, "posthoc_time_within_condition_itt.csv"), row.names = FALSE)
write.csv(res_itt$ancova_anova, file.path(out_dir, "ancova_T2_baseline_itt.csv"), row.names = FALSE)
write.csv(res_itt$ancova_contrasts, file.path(out_dir, "ancova_T2_contrasts_itt.csv"), row.names = FALSE)
write.csv(res_itt$cohens_d, file.path(out_dir, "cohens_d_change_itt.csv"), row.names = FALSE)
write.csv(res_itt$change_contrasts, file.path(out_dir, "contrast_change_pairwise_itt.csv"), row.names = FALSE)
write.csv(res_itt$change_desc, file.path(out_dir, "descriptives_psq_by_group_itt.csv"), row.names = FALSE)
write.csv(contrasts_at_time_itt, file.path(out_dir, "readable_contrasts_itt.csv"), row.names = FALSE)
write.csv(change_within_group, file.path(out_dir, "readable_change_within.csv"), row.names = FALSE)
write.csv(change_within_group_itt, file.path(out_dir, "readable_change_within_itt.csv"), row.names = FALSE)
write.csv(descriptives_psq_itt, file.path(out_dir, "readable_descriptives_itt.csv"), row.names = FALSE)
write.csv(pp_sm_ss, file.path(out_dir, "contrast_scismile_vs_scimem_change.csv"), row.names = FALSE)
write.csv(itt_sm_ss, file.path(out_dir, "contrast_scismile_vs_scimem_change_itt.csv"), row.names = FALSE)

payload <- list(
  date = as.character(Sys.Date()),
  protocol = "PSQ-30 primary mixed model (nlme): condition * time + age + sex; ANOVA Type II",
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
    cohens_d = df_to_list(res_pp$cohens_d),
    change_contrasts = df_to_list(res_pp$change_contrasts),
    active_vs_waitlist = df_to_list(res_pp$active_vs_waitlist),
    scismile_vs_scimem_lme = df_to_list(pp_sm_ss)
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
    ancova_anova = df_to_list(res_itt$ancova_anova),
    ancova_contrasts = df_to_list(res_itt$ancova_contrasts),
    cohens_d = df_to_list(res_itt$cohens_d),
    change_contrasts = df_to_list(res_itt$change_contrasts),
    anova_plus_noncompliant = df_to_list(anova_comp),
    active_vs_waitlist = df_to_list(res_itt$active_vs_waitlist),
    scismile_vs_scimem_lme = df_to_list(itt_sm_ss)
  )
)

html_out <- file.path(out_dir, "psq30_primary_report.html")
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
  "<title>PSQ-30 primary analysis</title><style>",
  "body{font-family:-apple-system,BlinkMacSystemFont,Segoe UI,Helvetica,Arial,sans-serif;",
  "max-width:920px;margin:32px auto;padding:0 24px;line-height:1.45;color:#1a1a1a;}",
  "h1{font-size:22px;margin-bottom:4px;} h2{font-size:16px;margin-top:32px;}",
  "p.sub{color:#555;margin-top:0;} .note{background:#f4f4f5;padding:12px 14px;border-radius:6px;}",
  "table{border-collapse:collapse;width:100%;font-size:14px;margin:12px 0 8px;}",
  "th,td{border-bottom:1px solid #ddd;padding:6px 8px;text-align:left;}",
  "th{font-weight:600;color:#333;} td:not(:first-child),th:not(:first-child){text-align:right;}",
  "code{font-size:13px;background:#f4f4f5;padding:1px 5px;border-radius:3px;}",
  "</style></head><body>",
  "<h1>PSQ-30 primary analysis</h1>",
  "<p class='sub'>Per-protocol N = ", res_pp$n,
  " (Waitlist ", res_pp$n_by_group$Waitlist,
  " / SciMem ", res_pp$n_by_group$SciMem,
  " / SciSmile ", res_pp$n_by_group$SciSmile,
  "). Randomized, no major event, &ge;80% compliant.</p>",
  "<p class='note'><strong>Result.</strong> ", html_esc(headline),
  " Model: <code>PSQ_total ~ condition * time + Age + Sex</code>,",
  " random intercept per person, REML, Type II ANOVA.</p>",
  "<h2>Observed PSQ-30</h2>", html_table(descriptives_psq),
  "<h2>Linear mixed model</h2>", html_table(lme_coefficients),
  "<p class='sub'>Reference: waitlist, T1, female.</p>",
  "<h2>Type II ANOVA</h2>", html_table(anova_primary),
  "<h2>Change within each group</h2>", html_table(change_within_group),
  "<h2>Group contrasts at each time (Holm)</h2>", html_table(contrasts_at_time),
  "<h2>Difference in T1&rarr;T2 change</h2>",
  "<p class='sub'>Difference in T2-T1 change (unadjusted). Negative = more reduction in the first group.</p>",
  html_table(change_contrasts_tbl),
  "<h2>Cohen's d on change (T2 &minus; T1)</h2>",
  "<p class='sub'>Cohen's d on T2-T1 change scores.</p>",
  html_table(cohens_d),
  "<h2>T2 ANCOVA with baseline PSQ</h2>", html_table(ancova_table),
  "<h2>Exploratory: active apps vs waitlist</h2>",
  "<p class='sub'>Apps vs waitlist (equal weight). Exploratory.</p>",
  "<p>Per-protocol: ",
  fmt_num(res_pp$active_vs_waitlist$estimate, 2),
  " (95% CI ", fmt_num(res_pp$active_vs_waitlist$ci_low, 2),
  " to ", fmt_num(res_pp$active_vs_waitlist$ci_high, 2),
  "), p = ", res_pp$active_vs_waitlist$p_fmt, ".</p>",
  "<p>ITT: ",
  fmt_num(res_itt$active_vs_waitlist$estimate, 2),
  " (95% CI ", fmt_num(res_itt$active_vs_waitlist$ci_low, 2),
  " to ", fmt_num(res_itt$active_vs_waitlist$ci_high, 2),
  "), p = ", res_itt$active_vs_waitlist$p_fmt, ".</p>",
  "<h2>ITT sensitivity (N = ", res_itt$n, ")</h2>",
  "<p class='sub'>All randomized participants with T1 and T2 (includes non-compliant and major events; waitlist ",
  res_itt$n_by_group$Waitlist, " / SciMem ", res_itt$n_by_group$SciMem,
  " / SciSmile ", res_itt$n_by_group$SciSmile,
  "). Condition x time p = ",
  fmt_p(res_itt$interaction_p),
  if (res_itt$interaction_sig) " (significant)." else ".",
  "</p>",
  "<h3>Observed PSQ-30</h3>", html_table(descriptives_psq_itt),
  "<h3>Linear mixed model</h3>", html_table(lme_coefficients_itt),
  "<h3>Type II ANOVA</h3>", html_table(anova_itt),
  "<h3>Change within each group (Holm)</h3>", html_table(change_within_group_itt),
  "<h3>Group contrasts at each time (Holm)</h3>", html_table(contrasts_at_time_itt),
  "<h3>Difference in T1&rarr;T2 change</h3>",
  "<p class='sub'>Difference in T2-T1 change (unadjusted). Negative = more reduction in the first group.</p>",
  html_table(change_contrasts_itt),
  "<h3>Cohen's d on change (T2 &minus; T1)</h3>",
  "<p class='sub'>Cohen's d on T2-T1 change scores.</p>",
  html_table(cohens_d_itt),
  "<h3>T2 ANCOVA with baseline PSQ</h3>", html_table(ancova_table_itt),
  "<h3>T2 ANCOVA contrasts (Holm)</h3>", html_table(ancova_contrasts_itt),
  "<h2>Completed sessions as a covariate</h2>",
  "<p class='sub'>One row in all_participants_complete_sessions.csv is one completed session. Waitlist sessions are 0. Model: PSQ_total ~ condition * time + Age + Sex + n_sessions.</p>",
  "<h3>Per-protocol session counts</h3>", html_table(sessions_pp),
  "<h3>Type II ANOVA, per-protocol + sessions</h3>", html_table(pretty_anova(anova_sessions_pp)),
  "<h3>ITT session counts</h3>", html_table(sessions_itt),
  "<h3>Type II ANOVA, ITT + sessions</h3>", html_table(pretty_anova(anova_sessions_itt)),
  "<p class='sub'>Generated ", html_esc(as.character(Sys.time())),
  " from psq30_primary_analysis.R</p>",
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
write.csv(change_contrasts_tbl, file.path(out_dir, "readable_change_contrasts.csv"), row.names = FALSE)
write.csv(change_contrasts_itt, file.path(out_dir, "readable_change_contrasts_itt.csv"), row.names = FALSE)
write.csv(cohens_d, file.path(out_dir, "readable_cohens_d.csv"), row.names = FALSE)
write.csv(cohens_d_itt, file.path(out_dir, "readable_cohens_d_itt.csv"), row.names = FALSE)

sink(file.path(out_dir, "psq30_primary_model_summary.txt"))
cat("=== Primary per-protocol model ===\n")
print(summary(fit_primary(to_long(pp$data))))
cat("\n=== Sensitivity without age/sex ===\n")
print(summary(fit_reduced(to_long(pp$data))))
cat("\n=== ITT + Non_compliant ===\n")
print(summary(model_comp))
cat("\n=== Per-protocol + completed sessions ===\n")
print(summary(model_sessions_pp))
cat("\n=== ITT + completed sessions ===\n")
print(summary(model_sessions_itt))
sink()

cat("\n----------------------------------------\n")
cat("report:\n  ", html_out, "\n", sep = "")
cat("----------------------------------------\n")

if (interactive()) {
  utils::browseURL(html_out)
}
