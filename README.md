# SciSmile

## Project Overview

The SciSmile study investigated whether a smartphone-based smiling intervention could reduce perceived stress and depressive symptoms in adults with elevated stress. The study followed a four-week intervention design with three groups:

SciSmile (SS): Smartphone-based smiling intervention.

SciMem (SM): Memory-game intervention, serving as an active control condition.

Waitlist (WL): Waitlist control condition.

Outcomes were assessed at baseline (T1) and following the four-week intervention period (T2). The analyses focused on perceived stress, measured using the Perceived Stress Questionnaire (PSQ-30), and depressive symptoms, measured using the Patient Health Questionnaire (PHQ-9).

## Repository Structure and File Descriptions

1. Data Preprocessing (sosci_preprocessing_scismile.R)

Processes the raw SoSci Survey questionnaire export. The script applies participant eligibility and exclusion criteria, cleans the data, derives demographic variables, calculates PHQ-9 and PSQ-30 total scores at baseline and follow-up, and incorporates intervention group assignments and compliance information. It also performs quality checks and exports the processed dataset.

3. Primary Outcome Analyses:

PHQ-9 (phq9_primary_analysis.R)

Conducts the statistical analyses of depressive symptoms measured using the PHQ-9. Analyses include mixed-effects models examining group-by-time differences, intention-to-treat and per-protocol analyses, sensitivity analyses, post-hoc comparisons and effect-size calculations.

PSQ-30 (psq30_primary_analysis.R)

Conducts the corresponding statistical analyses of perceived stress measured using the PSQ-30. The script includes mixed-effects models, intention-to-treat and per-protocol analyses, sensitivity analyses, post-hoc comparisons and effect-size calculations.

4. Data Visualisation

PHQ-9(phq9_plots.R)

Generates visualisations of PHQ-9 scores, including group-by-time interaction plots and boxplots. Figures are exported in PDF and high-resolution PNG formats.

PSQ-30 (psq30_plots.R)

Generates corresponding visualisations of PSQ-30 scores, including group-by-time interaction plots and boxplots. Figures are exported in PDF and high-resolution PNG formats.

# Data Availability

No participant-level datasets or raw study data are included in this repository. The dataset supporting the findings of this study is not publicly available due to data protection and ethical considerations. However, it may be made available by the corresponding author upon reasonable request.
