# SciSmile

## Project Overview

The SciSmile study investigated whether a smartphone-based smiling intervention could reduce perceived stress and improve mood in adults with elevated stress. The study followed a four-week intervention design with three groups:

- **SciSmile (SS):** Smartphone-based smiling intervention.
- **SciMem (SM):** Memory-game intervention, serving as an active control condition.
- **Waitlist (WL):** Waitlist control condition.

Outcomes were assessed at baseline (T1) and following the four-week intervention period (T2). The analyses focused on perceived stress, measured using the Perceived Stress Questionnaire (PSQ-30), and mood, measured using the Patient Health Questionnaire (PHQ-9).

## Repository Structure and File Descriptions

**1. Primary outcome: PSQ-30 (`R/psq30_analysis.R`)**

Fits a linear mixed model of perceived stress, `PSQ ~ condition * time + Age + Sex`, with a random intercept for each participant (`nlme::lme`, REML). Baseline PSQ is not included in this model.

The per-protocol sample includes randomized participants with no major event and at least 80% compliance.

The intention-to-treat sample includes every randomized participant who has both a T1 and a T2 score. That includes participants who had a major event during the study and participants whose app compliance was below 80%. Participants without a T2 score are not in this sample, so it is a complete-case intention-to-treat analysis.

The same set of analyses is run in both samples: the condition × time interaction (Type II Wald chi-square), Holm-adjusted change within each group, the three pairwise differences in T2 − T1 change (SciSmile vs Waitlist, SciMem vs Waitlist, SciSmile vs SciMem) with 95% confidence intervals and Cohen's *d*, Holm-adjusted group differences at T1 and at T2, and an exploratory equal-weight contrast of the two apps versus waitlist.

The T2 ANCOVA is run on the per-protocol sample only. It predicts PSQ at T2 from condition, baseline PSQ, age, and sex.

Results are printed in the console and written as tables to `output/psq30/`.

**2. Secondary outcome: PHQ-9 (`R/phq9_analysis.R`)**

Fits the same form of mixed model for mood, `PHQ ~ condition * time + Age + Sex`, with a random intercept for each participant. Baseline PHQ is not included. The script uses the per-protocol sample only, defined as for the PSQ-30.

It tests the condition × time interaction, Holm-adjusted change in mood within each group, and the three pairwise differences in T2 − T1 change, with 95% confidence intervals and Cohen's *d*, and Holm-adjusted group differences at T1 and at T2.

Results are printed in the console and written as tables to `output/phq9/`.

**3. Participant file (`data/scismile_analysis.csv`)**

Analysis-ready scores and sample flags for the 96 participants who completed both time points. This file is not part of the repository. Place it in `data/` before running the scripts.

## Requirements

R packages: `dplyr`, `tidyr`, `nlme`, `car`, `emmeans`.

```r
install.packages(c("dplyr", "tidyr", "nlme", "car", "emmeans"))
```

From this folder:

```bash
Rscript R/psq30_analysis.R
Rscript R/phq9_analysis.R
```

## Data Availability

No participant-level datasets or raw study data are included in this repository. The dataset supporting the findings of this study is not publicly available due to data protection and ethical considerations. However, it may be made available by the corresponding author upon reasonable request.
