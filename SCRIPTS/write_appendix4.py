#!/usr/bin/env python3
"""Write Multimedia Appendix 4. Results already in the manuscript are not repeated."""

from pathlib import Path

from docx import Document
from docx.oxml.ns import qn
from docx.shared import Inches, Pt, RGBColor

OUT = Path("/Users/anikamangal/Desktop/DATA SCISMILE/Multimedia Appendix 4 - Statistical models and additional analyses.docx")


def set_run_font(run, size=11, bold=False, italic=False):
    run.font.name = "Times New Roman"
    run._element.rPr.rFonts.set(qn("w:eastAsia"), "Times New Roman")
    run.font.size = Pt(size)
    run.bold = bold
    run.italic = italic
    run.font.color.rgb = RGBColor(0, 0, 0)


def add_p(doc, text, *, italic=False, first_line=True):
    p = doc.add_paragraph()
    p.paragraph_format.space_after = Pt(8)
    p.paragraph_format.space_before = Pt(0)
    p.paragraph_format.line_spacing = 1.15
    if first_line:
        p.paragraph_format.first_line_indent = Inches(0.3)
    run = p.add_run(text)
    set_run_font(run, italic=italic)
    return p


def add_h(doc, text):
    p = doc.add_paragraph()
    p.paragraph_format.space_before = Pt(14)
    p.paragraph_format.space_after = Pt(6)
    run = p.add_run(text)
    set_run_font(run, size=13, bold=True)
    return p


def add_caption(doc, text):
    p = doc.add_paragraph()
    p.paragraph_format.space_before = Pt(10)
    p.paragraph_format.space_after = Pt(4)
    run = p.add_run(text)
    set_run_font(run, size=10, bold=True)
    return p


def shade_header(cell):
    tcPr = cell._tc.get_or_add_tcPr()
    shd = tcPr.makeelement(qn("w:shd"), {qn("w:fill"): "F2F2F2", qn("w:val"): "clear"})
    tcPr.append(shd)


def add_table(doc, headers, rows):
    table = doc.add_table(rows=1 + len(rows), cols=len(headers))
    table.style = "Table Grid"
    for j, h in enumerate(headers):
        cell = table.rows[0].cells[j]
        cell.text = ""
        run = cell.paragraphs[0].add_run(h)
        set_run_font(run, size=9, bold=True)
        shade_header(cell)
    for i, row in enumerate(rows):
        for j, val in enumerate(row):
            cell = table.rows[i + 1].cells[j]
            cell.text = ""
            run = cell.paragraphs[0].add_run(str(val))
            set_run_font(run, size=9)
    doc.add_paragraph().paragraph_format.space_after = Pt(4)


def main():
    doc = Document()
    section = doc.sections[0]
    section.top_margin = Inches(1)
    section.bottom_margin = Inches(1)
    section.left_margin = Inches(1)
    section.right_margin = Inches(1)

    title = doc.add_paragraph()
    r = title.add_run("Multimedia Appendix 4")
    set_run_font(r, size=14, bold=True)
    sub = doc.add_paragraph()
    r = sub.add_run("Statistical models and additional analyses")
    set_run_font(r, size=13, bold=True)

    add_p(
        doc,
        "This appendix describes the statistical models and reports analyses that are not in the main text. The manuscript already gives the per-protocol PSQ-30 and PHQ-9 condition-by-time tests, the exploratory change comparisons, Cohen’s d for the PSQ-30, the apps-versus-waitlist contrast, the modified intention-to-treat PSQ-30 results, and Figures 5 to 7. Those results are not repeated here.",
        first_line=False,
    )
    add_p(
        doc,
        "Condition names in the analysis files are SciSmile, SciMem, and waitlist. This appendix uses smiling, control, and waitlist, as in the manuscript.",
    )

    add_h(doc, "1. Model specification")
    add_p(
        doc,
        "PSQ-30 and PHQ-9 total scores were analyzed separately. Each score was put in long form, with one row per participant at T1 and one row at T2. The model was score ~ condition × time + age + sex, with a random intercept for participant. It was fitted with nlme::lme by restricted maximum likelihood.",
    )
    add_p(
        doc,
        "Waitlist was the reference condition, T1 was the reference time, and female was the reference for sex. Age was entered in years. Age and sex were kept in the model whether or not their own tests were significant.",
    )
    add_p(
        doc,
        "The baseline score was not entered as a covariate. At T1, the baseline score is the outcome on that row. The two scores from the same participant, and the random intercept, already carry the information that people who start higher tend to remain higher. Adjustment of the T2 score for the baseline score is reported in Section 7.",
    )
    add_p(
        doc,
        "Omnibus tests are Type II Wald chi-square tests from car::Anova. The condition-by-time interaction has 2 degrees of freedom. A likelihood-ratio test was not used, and the models were not refitted by maximum likelihood for that comparison.",
    )
    add_p(
        doc,
        "In the per-protocol PSQ-30 model, the random-intercept standard deviation was 6.47 and the residual standard deviation was 7.40. The intraclass correlation was .43. In the modified intention-to-treat PSQ-30 model, the corresponding values were 6.82, 7.25, and .47. In the per-protocol PHQ-9 model, they were 2.00, 1.78, and .56.",
    )

    add_h(doc, "2. How the follow-up comparisons were calculated")
    add_p(
        doc,
        "The protocol specified post-hoc comparisons if the condition-by-time interaction was significant. In the per-protocol PSQ-30 analysis that interaction was not significant, so the later comparisons are exploratory. The same comparisons were calculated for the PHQ-9 and for the PSQ-30 modified intention-to-treat sample.",
    )
    add_p(
        doc,
        "Within-group change is the estimated T1 score minus the estimated T2 score. A positive value is a decrease. The three within-group tests in a given model were adjusted with the Holm procedure.",
    )
    add_p(
        doc,
        "Group differences at T1 and at T2 compare the score at that one time point. They are not differences in change. The three contrasts at T1 were Holm-adjusted together, and the three contrasts at T2 were Holm-adjusted together. Their confidence intervals are unadjusted 95% intervals.",
    )
    add_p(
        doc,
        "Between-group change contrasts compare T2 minus T1. A negative estimate means a larger decrease in the first-named group. These tests used nominal P values and were not Holm-adjusted.",
    )
    add_p(
        doc,
        "Cohen’s d is the difference between two groups in the raw T2 minus T1 change score, divided by the pooled standard deviation of those change scores. It is not the mixed-model coefficient divided by the residual standard deviation. A negative d means a larger decrease in the first-named group. The 95% confidence interval uses the noncentral t distribution.",
    )
    add_p(
        doc,
        "The apps-versus-waitlist contrast gives the two app conditions equal weight, one half each, and compares their average T2 minus T1 change with the waitlist change. The contrast is not weighted by group size. Its P value is nominal.",
    )

    add_h(doc, "3. Additional per-protocol PSQ-30 output")
    add_p(
        doc,
        "The manuscript reports the condition-by-time interaction, the within-group changes, the three change contrasts, Cohen’s d, and the apps-versus-waitlist contrast. The tables below give only the remaining model output: the other Type II tests, the fixed effects that are not those reported contrasts, and the group differences at T1 and at T2.",
    )

    add_caption(doc, "Table A4.1. Type II Wald tests for the per-protocol PSQ-30 model.")
    add_table(
        doc,
        ["Term", "χ²", "df", "P"],
        [
            ["Condition", "0.25", "2", ".884"],
            ["Time", "42.55", "1", "< .001"],
            ["Age", "0.13", "1", ".719"],
            ["Sex", "1.49", "1", ".222"],
        ],
    )

    add_caption(doc, "Table A4.2. Fixed effects in the per-protocol PSQ-30 model. Reference levels are waitlist, T1, and female.")
    add_table(
        doc,
        ["Term", "b", "SE", "df", "t", "P"],
        [
            ["Intercept", "70.61", "7.98", "64", "8.85", "< .001"],
            ["Control vs waitlist at T1", "1.12", "3.09", "62", "0.36", ".718"],
            ["Smiling vs waitlist at T1", "2.82", "2.93", "62", "0.96", ".340"],
            ["Age", "0.11", "0.31", "62", "0.36", ".720"],
            ["Male vs female", "−3.00", "2.46", "62", "−1.22", ".227"],
        ],
    )

    add_caption(doc, "Table A4.3. PSQ-30 group differences at each time point, per-protocol sample. Holm-adjusted P values; confidence intervals are unadjusted.")
    add_table(
        doc,
        ["Contrast", "Time", "Estimate", "SE", "df", "t", "Holm P", "95% CI"],
        [
            ["Smiling vs control", "T1", "1.70", "3.10", "62", "0.55", "1.000", "−4.49 to 7.88"],
            ["Smiling vs waitlist", "T1", "2.82", "2.93", "62", "0.96", "1.000", "−3.04 to 8.67"],
            ["Control vs waitlist", "T1", "1.12", "3.09", "62", "0.36", "1.000", "−5.05 to 7.29"],
            ["Smiling vs control", "T2", "0.06", "3.10", "62", "0.02", ".984", "−6.13 to 6.25"],
            ["Smiling vs waitlist", "T2", "−3.65", "2.93", "62", "−1.25", ".651", "−9.51 to 2.20"],
            ["Control vs waitlist", "T2", "−3.72", "3.09", "62", "−1.20", ".651", "−9.89 to 2.45"],
        ],
    )
    add_p(
        doc,
        "No group difference at T1 or at T2 was significant after Holm adjustment.",
        first_line=False,
    )

    add_h(doc, "4. Additional per-protocol PHQ-9 output")
    add_p(
        doc,
        "The manuscript reports the PHQ-9 condition-by-time interaction and the three change contrasts. It does not report the other Type II tests, the remaining fixed effects, the within-group changes, Cohen’s d, or the group differences at each time point. Those are given below. Because the interaction was not significant, the within-group tests are exploratory.",
    )

    add_caption(doc, "Table A4.4. Type II Wald tests for the per-protocol PHQ-9 model.")
    add_table(
        doc,
        ["Term", "χ²", "df", "P"],
        [
            ["Condition", "0.33", "2", ".847"],
            ["Time", "1.46", "1", ".226"],
            ["Age", "0.93", "1", ".335"],
            ["Sex", "1.89", "1", ".169"],
        ],
    )

    add_caption(doc, "Table A4.5. Fixed effects in the per-protocol PHQ-9 model. Reference levels are waitlist, T1, and female.")
    add_table(
        doc,
        ["Term", "b", "SE", "df", "t", "P"],
        [
            ["Intercept", "7.64", "2.26", "64", "3.37", ".001"],
            ["Control vs waitlist at T1", "−0.18", "0.84", "62", "−0.21", ".831"],
            ["Smiling vs waitlist at T1", "0.86", "0.80", "62", "1.08", ".286"],
            ["T2 vs T1, waitlist", "0.08", "0.49", "64", "0.16", ".877"],
            ["Age", "−0.08", "0.09", "62", "−0.96", ".339"],
            ["Male vs female", "−0.96", "0.70", "62", "−1.37", ".174"],
        ],
    )

    add_caption(doc, "Table A4.6. Within-group PHQ-9 change, T1 minus T2. Holm-adjusted P values.")
    add_table(
        doc,
        ["Condition", "Decrease", "SE", "df", "t", "Holm P"],
        [
            ["Waitlist", "−0.08", "0.49", "64", "−0.16", ".877"],
            ["Control", "0.00", "0.58", "64", "0.00", "1.000"],
            ["Smiling", "1.23", "0.54", "64", "2.28", ".026"],
        ],
    )

    add_caption(doc, "Table A4.7. Cohen’s d for PHQ-9 change, T2 minus T1. A negative d means a larger decrease in the first group.")
    add_table(
        doc,
        ["Contrast", "n", "d", "95% CI"],
        [
            ["Smiling vs waitlist", "22 vs 26", "−0.50", "−1.07 to 0.08"],
            ["Control vs waitlist", "19 vs 26", "−0.03", "−0.62 to 0.56"],
            ["Smiling vs control", "22 vs 19", "−0.49", "−1.11 to 0.13"],
        ],
    )

    add_caption(doc, "Table A4.8. PHQ-9 group differences at each time point. Holm-adjusted P values; confidence intervals are unadjusted.")
    add_table(
        doc,
        ["Contrast", "Time", "Estimate", "SE", "df", "t", "Holm P", "95% CI"],
        [
            ["Smiling vs control", "T1", "1.04", "0.84", "62", "1.24", ".663", "−0.64 to 2.73"],
            ["Smiling vs waitlist", "T1", "0.86", "0.80", "62", "1.08", ".663", "−0.74 to 2.46"],
            ["Control vs waitlist", "T1", "−0.18", "0.84", "62", "−0.21", ".831", "−1.87 to 1.51"],
            ["Smiling vs control", "T2", "−0.18", "0.84", "62", "−0.22", "1.000", "−1.87 to 1.50"],
            ["Smiling vs waitlist", "T2", "−0.44", "0.80", "62", "−0.55", "1.000", "−2.04 to 1.16"],
            ["Control vs waitlist", "T2", "−0.26", "0.84", "62", "−0.31", "1.000", "−1.95 to 1.43"],
        ],
    )
    add_p(
        doc,
        "No PHQ-9 group difference at T1 or at T2 was significant after Holm adjustment. All three confidence intervals for d include zero.",
        first_line=False,
    )

    add_h(doc, "5. Additional modified intention-to-treat PSQ-30 output")
    add_p(
        doc,
        "The manuscript reports the modified intention-to-treat interaction, within-group changes, change contrasts, Cohen’s d, and the apps-versus-waitlist contrast. The other Type II tests, the remaining fixed effects, and the group differences at each time point are below.",
    )

    add_caption(doc, "Table A4.9. Type II Wald tests for the modified intention-to-treat PSQ-30 model.")
    add_table(
        doc,
        ["Term", "χ²", "df", "P"],
        [
            ["Condition", "0.25", "2", ".882"],
            ["Time", "51.70", "1", "< .001"],
            ["Age", "0.29", "1", ".589"],
            ["Sex", "1.13", "1", ".288"],
        ],
    )

    add_caption(doc, "Table A4.10. Fixed effects in the modified intention-to-treat PSQ-30 model.")
    add_table(
        doc,
        ["Term", "b", "SE", "df", "t", "P"],
        [
            ["Intercept", "69.73", "6.67", "75", "10.46", "< .001"],
            ["Control vs waitlist at T1", "2.97", "2.84", "73", "1.05", ".298"],
            ["Smiling vs waitlist at T1", "2.26", "2.89", "73", "0.78", ".436"],
            ["Age", "0.13", "0.25", "73", "0.54", ".591"],
            ["Male vs female", "−2.40", "2.26", "73", "−1.06", ".291"],
        ],
    )

    add_caption(doc, "Table A4.11. PSQ-30 group differences at each time point, modified intention-to-treat sample.")
    add_table(
        doc,
        ["Contrast", "Time", "Estimate", "SE", "df", "t", "Holm P", "95% CI"],
        [
            ["Smiling vs control", "T1", "−0.72", "2.80", "73", "−0.26", ".893", "−6.29 to 4.86"],
            ["Smiling vs waitlist", "T1", "2.26", "2.89", "73", "0.78", ".893", "−3.49 to 8.01"],
            ["Control vs waitlist", "T1", "2.97", "2.84", "73", "1.05", ".893", "−2.68 to 8.63"],
            ["Smiling vs control", "T2", "−1.48", "2.80", "73", "−0.53", ".653", "−7.06 to 4.10"],
            ["Smiling vs waitlist", "T2", "−4.28", "2.89", "73", "−1.48", ".426", "−10.03 to 1.47"],
            ["Control vs waitlist", "T2", "−2.80", "2.84", "73", "−0.99", ".653", "−8.46 to 2.85"],
        ],
    )
    add_p(
        doc,
        "No group difference at T1 or at T2 was significant after Holm adjustment.",
        first_line=False,
    )

    add_h(doc, "6. Models without age and sex")
    add_p(
        doc,
        "Age and sex were retained in the reported models. A further model was fitted without age and sex as a check. This check was not used to choose the reported model.",
    )
    add_p(
        doc,
        "For the per-protocol PSQ-30 model without age and sex, the condition-by-time interaction was χ²(2) = 4.99, P = .083. Time was χ²(1) = 42.55, P < .001. Condition was χ²(2) = 0.31, P = .856. For the per-protocol PHQ-9 model without age and sex, the interaction was χ²(2) = 3.76, P = .152, and time was χ²(1) = 1.46, P = .226.",
    )

    add_h(doc, "7. T2 ANCOVA with the baseline score")
    add_p(
        doc,
        "The protocol specified baseline scores as covariates in post-hoc analyses. The mixed model does not include the baseline score, for the reason given in Section 1. Baseline adjustment was done with an ANCOVA of the T2 score: T2 score ~ condition + T1 score + age + sex. This asks whether the groups differ at T2 after the T1 score, age, and sex are taken into account. It is a different question from the condition-by-time interaction, which compares change. The ANCOVA was fitted with ordinary least squares, and the terms were tested with Type II F tests.",
    )
    add_p(
        doc,
        "In the per-protocol PSQ-30 sample, condition was F(2, 61) = 1.34, P = .271. The T1 score predicted the T2 score, F(1, 61) = 15.54, P < .001. Age was F(1, 61) = 1.42, P = .238. Sex was F(1, 61) = 4.42, P = .040. With the other terms held constant, men scored about 5.5 points lower at T2 than women. That sex difference is not a treatment effect. Holm-adjusted comparisons of the T2 means gave smiling versus waitlist −4.05, P = .412; control versus waitlist −3.63, P = .412; and smiling versus control −0.41, P = .883.",
    )
    add_p(
        doc,
        "The same ANCOVA in the modified intention-to-treat sample gave a condition effect of F(2, 72) = 1.26, P = .289. The T1 score predicted T2, F(1, 72) = 22.71, P < .001. Age was F(1, 72) = 3.71, P = .058, and sex was F(1, 72) = 3.20, P = .078. Holm-adjusted T2 differences were smiling versus waitlist −3.98, P = .376; control versus waitlist −2.84, P = .534; and smiling versus control −1.14, P = .645.",
    )

    add_caption(doc, "Table A4.12. Type II ANCOVA of PSQ-30 at T2.")
    add_table(
        doc,
        ["Sample", "Term", "F", "df", "P"],
        [
            ["Per-protocol", "Condition", "1.34", "2, 61", ".271"],
            ["Per-protocol", "PSQ-30 at T1", "15.54", "1, 61", "< .001"],
            ["Per-protocol", "Age", "1.42", "1, 61", ".238"],
            ["Per-protocol", "Sex", "4.42", "1, 61", ".040"],
            ["Modified ITT", "Condition", "1.26", "2, 72", ".289"],
            ["Modified ITT", "PSQ-30 at T1", "22.71", "1, 72", "< .001"],
            ["Modified ITT", "Age", "3.71", "1, 72", ".058"],
            ["Modified ITT", "Sex", "3.20", "1, 72", ".078"],
        ],
    )

    add_h(doc, "8. Modified intention-to-treat model with non-compliance as a covariate")
    add_p(
        doc,
        "A further PSQ-30 model was fitted in the modified intention-to-treat sample: PSQ ~ condition × time + age + sex + non-compliance, with a random intercept for participant. Non-compliance was χ²(1) = 1.45, P = .229. The condition-by-time interaction was the same as in the modified intention-to-treat model reported in the manuscript.",
    )

    add_h(doc, "9. Analyses specified in the protocol and not reported")
    add_p(
        doc,
        "The protocol specified three ways of handling missing PSQ-30 outcomes: complete cases, last observation carried forward, and multiple imputation. Only the complete-case analyses are reported. Last observation carried forward and multiple imputation were not carried out. Four randomized participants had no T2 score and are absent from every model in this appendix.",
    )
    add_p(
        doc,
        "The reported models do not include the number of completed training sessions as a covariate.",
    )
    add_p(
        doc,
        "The protocol also listed exploratory analyses of social interactions, of stress and mood ratings immediately before and after training sessions, and of smile duration, extent, and onset. Those analyses are not included in this appendix.",
    )

    add_h(doc, "10. Software")
    add_p(
        doc,
        "Models were fitted in R 4.6.1 with nlme 3.1-170. Type II tests were obtained with car. Estimated marginal means and contrasts were obtained with emmeans. Data handling used dplyr and tidyr.",
        first_line=False,
    )

    doc.save(OUT)
    print(OUT)


if __name__ == "__main__":
    main()
