"""
build_supplement.py — JAMA Supplemental Material Typesetter
Generates supplemental_material.docx

Usage:
    python build_supplement.py
"""

import os
from docx import Document
from docx.shared import Pt, Inches, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

# ---------------------------------------------------------------------------
# Paths
# ---------------------------------------------------------------------------
BASE_DIR = os.path.dirname(os.path.abspath(__file__))
EFIG1 = os.path.join(BASE_DIR, "output", "supplement", "figures", "efigure1_flow.png")
EFIG2 = os.path.join(BASE_DIR, "output", "supplement", "figures", "efigure2_spline.png")
OUTPUT = os.path.join(BASE_DIR, "supplemental_material.docx")

FONT = "Times New Roman"
SIZE = Pt(12)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def fmt(para, font_size=None, bold=False, alignment=None, spacing=2.0):
    """Apply formatting to a paragraph and all its runs."""
    pf = para.paragraph_format
    pf.line_spacing = spacing
    pf.space_after = Pt(0)
    pf.space_before = Pt(0)
    if alignment is not None:
        para.alignment = alignment
    for run in para.runs:
        run.font.name = FONT
        run.font.size = font_size or SIZE
        if bold:
            run.bold = True


def add_text(doc, text, bold=False, font_size=None, alignment=None, spacing=2.0):
    """Add a simple paragraph."""
    para = doc.add_paragraph()
    run = para.add_run(text)
    run.font.name = FONT
    run.font.size = font_size or SIZE
    run.bold = bold
    para.paragraph_format.line_spacing = spacing
    para.paragraph_format.space_after = Pt(0)
    para.paragraph_format.space_before = Pt(0)
    if alignment is not None:
        para.alignment = alignment
    return para


def add_centered(doc, text, bold=False, font_size=None):
    """Add a centered paragraph."""
    return add_text(doc, text, bold=bold, font_size=font_size,
                    alignment=WD_ALIGN_PARAGRAPH.CENTER)


def add_superscript_line(doc, parts, alignment=WD_ALIGN_PARAGRAPH.CENTER):
    """Add a line with superscript numbers. parts = [(text, sup), ...]"""
    para = doc.add_paragraph()
    para.alignment = alignment
    para.paragraph_format.line_spacing = 2.0
    para.paragraph_format.space_after = Pt(0)
    for i, (text, sup) in enumerate(parts):
        r = para.add_run(text)
        r.font.name = FONT
        r.font.size = SIZE
        if sup:
            s = para.add_run(sup)
            s.font.name = FONT
            s.font.size = SIZE
            s.font.superscript = True
        if i < len(parts) - 1:
            sep = para.add_run("; ")
            sep.font.name = FONT
            sep.font.size = SIZE
    return para


def add_page_numbers(doc):
    """Add page numbers to the footer (center)."""
    for section in doc.sections:
        footer = section.footer
        footer.is_linked_to_previous = False
        p = footer.paragraphs[0] if footer.paragraphs else footer.add_paragraph()
        p.alignment = WD_ALIGN_PARAGRAPH.CENTER
        run = p.add_run()
        begin = OxmlElement("w:fldChar")
        begin.set(qn("w:fldCharType"), "begin")
        run._r.append(begin)
        instr = OxmlElement("w:instrText")
        instr.set(qn("xml:space"), "preserve")
        instr.text = " PAGE "
        run._r.append(instr)
        end = OxmlElement("w:fldChar")
        end.set(qn("w:fldCharType"), "end")
        run._r.append(end)
        run.font.name = FONT
        run.font.size = Pt(10)


def add_image_or_placeholder(doc, path, placeholder_text, width=Inches(6)):
    """Insert an image if it exists; otherwise add placeholder text."""
    if os.path.exists(path):
        doc.add_picture(path, width=width)
        doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
    else:
        add_text(doc, placeholder_text)


def set_margins(doc):
    """Set 1-inch margins on all sides."""
    for section in doc.sections:
        section.top_margin = Inches(1)
        section.bottom_margin = Inches(1)
        section.left_margin = Inches(1)
        section.right_margin = Inches(1)


def set_default_style(doc):
    """Set Normal style to Times New Roman 12pt double-spaced."""
    style = doc.styles["Normal"]
    style.font.name = FONT
    style.font.size = SIZE
    style.font.color.rgb = RGBColor(0, 0, 0)
    pf = style.paragraph_format
    pf.line_spacing = 2.0
    pf.space_after = Pt(0)
    pf.space_before = Pt(0)
    pf.alignment = WD_ALIGN_PARAGRAPH.LEFT


# ---------------------------------------------------------------------------
# Build
# ---------------------------------------------------------------------------

def build():
    doc = Document()
    set_default_style(doc)
    set_margins(doc)
    add_page_numbers(doc)

    # ==================================================================
    # 1. TITLE PAGE
    # ==================================================================
    add_text(doc, "")

    add_centered(
        doc,
        "Supplement to:",
        bold=True,
        font_size=Pt(14),
    )

    add_centered(
        doc,
        "Self-Medication with Nicotine and the Quit Paradox\n"
        "Among US Adolescent E-Cigarette Users:\n"
        "A Nationally Representative Analysis",
        bold=True,
        font_size=Pt(14),
    )

    add_text(doc, "")

    add_superscript_line(doc, [
        ("Mahmoud Komy, MD", "1"),
        ("Hasan Jamil, MD, MPH", "2,3"),
        ("Stuart Gilmour, PhD", "2"),
    ])

    add_text(doc, "")
    add_text(doc, "")

    add_text(
        doc,
        "This supplemental material has been provided by the authors to give "
        "readers additional information about their work.",
    )

    doc.add_page_break()

    # ==================================================================
    # 2. TABLE OF CONTENTS
    # ==================================================================
    add_text(doc, "Table of Contents", bold=True, font_size=Pt(14))
    add_text(doc, "")

    toc_items = [
        "eFigure 1. Analytic Sample Flow and Multiple Imputation Pathway",
        "eFigure 2. Restricted Cubic Spline of the Dose-Response Relationship "
        "Between Mental Health Score and Self-Medication",
        "eTable 1. Association of Self-Medication Motive With Nicotine "
        "Dependence and Quit Outcomes (Models A and B)",
        "eTable 2. Sensitivity Analyses for Key Outcomes",
        "eAppendix. Detailed Methods (Multiple Imputation by Chained Equations)",
    ]

    for item in toc_items:
        add_text(doc, item, spacing=1.5)

    doc.add_page_break()

    # ==================================================================
    # 3. eFIGURE 1
    # ==================================================================
    add_text(
        doc,
        "eFigure 1. Analytic Sample Flow and Multiple Imputation Pathway",
        bold=True,
    )
    add_text(doc, "")

    add_image_or_placeholder(
        doc, EFIG1,
        "[[Insert eFigure 1 Diagram Here: 22,069 NYTS respondents \u2192 "
        "1,565 current users \u2192 MICE imputation of missing MH scores]]",
    )

    add_text(doc, "")
    p = add_text(
        doc,
        "The analytic sample comprised all 1565 current e-cigarette users "
        "from the 2023 National Youth Tobacco Survey. Missing Patient Health "
        "Questionnaire 2-item (PHQ-2) and Generalized Anxiety Disorder 2-item "
        "(GAD-2) scores were imputed using Multiple Imputation by Chained "
        "Equations (m = 20 datasets). The final classification yielded 599 "
        "self-medicating and 966 non-self-medicating youth.",
        font_size=Pt(10),
    )

    doc.add_page_break()

    # ==================================================================
    # 4. eFIGURE 2
    # ==================================================================
    add_text(
        doc,
        "eFigure 2. Restricted Cubic Spline of the Dose-Response Relationship "
        "Between Mental Health Score and Self-Medication",
        bold=True,
    )
    add_text(doc, "")

    add_image_or_placeholder(
        doc, EFIG2,
        "[[Insert eFigure 2 Plot Here]]",
    )

    add_text(doc, "")
    p = add_text(
        doc,
        "Predicted probability of self-medication motive endorsement as a "
        "function of composite mental health score (PHQ-2 + GAD-2, range "
        "0\u201312). Blue solid line: restricted cubic spline (natural spline, "
        "3 df). Orange dashed line: linear model. Shaded area: 95% CI for the "
        "spline fit. Both models adjusted for age, sex, race and ethnicity, "
        "school level, sexual minority status, household tobacco use, and "
        "academic performance. Covariates held at reference values.",
        font_size=Pt(10),
    )

    doc.add_page_break()

    # ==================================================================
    # 5. eTABLE 1
    # ==================================================================
    add_text(
        doc,
        "eTable 1. Full Modified Poisson Regression Results for All "
        "Covariates (Models A and B)",
        bold=True,
    )
    add_text(doc, "")
    add_text(
        doc,
        "[[Insert eTable 1 here. This table contains the adjusted prevalence "
        "ratios (aPRs), 95% CIs, and the calculated attenuation from Model A "
        "to Model B for the primary exposure (self-medication motive) and all "
        "covariates across all 6 outcomes: strong craving, early morning urge, "
        "frequent use (\u226520 days), any quit intention, \u22651 quit attempt, "
        "and relapse cycling (\u22653 quit attempts). Model A adjusted for "
        "demographics and social factors. Model B additionally adjusted for "
        "continuous PHQ-2 and GAD-2 scores. Pooled across 20 multiply imputed "
        "datasets using Rubin\u2019s rules. Bold indicates 95% CI excludes 1.00.]]",
    )

    doc.add_page_break()

    # ==================================================================
    # 6. eTABLE 2
    # ==================================================================
    add_text(
        doc,
        "eTable 2. Sensitivity Analyses for Key Outcomes",
        bold=True,
    )
    add_text(doc, "")
    add_text(
        doc,
        "[[Insert eTable 2 here. This table summarizes the Model A prevalence "
        "ratios for frequent use (\u226520 days), strong craving, and relapse "
        "cycling across the following prespecified sensitivity subgroups: "
        "exclusive e-cigarette users (no concurrent combustible or other "
        "tobacco use), complete-case analysis (excluding respondents with "
        "imputed PHQ-2/GAD-2 data), restriction to high school students "
        "(grades 9\u201312), and exclusive self-medicators (those endorsing "
        "the anxiety/stress/depression motive but not flavor, peer, or "
        "nicotine buzz motives). Also includes the continuous dose-response "
        "estimate (PR per 1-unit increase in composite mental health score) "
        "and the continuous dose-response estimate.]]",
    )

    doc.add_page_break()

    # ==================================================================
    # 7. eAPPENDIX
    # ==================================================================
    add_text(doc, "eAppendix. Detailed Methods", bold=True, font_size=Pt(14))
    add_text(doc, "")

    # --- MICE specification ---
    add_text(
        doc,
        "Multiple Imputation by Chained Equations (MICE) Specification",
        bold=True,
    )
    add_text(doc, "")

    add_text(
        doc,
        "The NYTS branching logic skipped the PHQ-2 and GAD-2 items for "
        "about a third of respondents. Rather than drop them, we imputed "
        "the missing scores using predictive mean matching via the mice "
        "package in R. This method draws from observed values, so imputed "
        "scores stay within the 0-to-6 integer range. We generated 20 "
        "completed datasets (maxit = 10, seed = 12345).",
    )

    add_text(doc, "")

    add_text(
        doc,
        "The predictor matrix included age, sex, race and ethnicity, school "
        "level, e-cigarette use frequency, and self-medication status. "
        "PHQ-2 and GAD-2 predicted each other. We did not use outcome "
        "variables as predictors. After imputation, we recalculated the "
        "positive screen flags, the composite score, and the 4-level burden "
        "category in each dataset.",
    )

    add_text(doc, "")

    add_text(
        doc,
        "We then paired each dataset with the survey design (49 PSUs, "
        "11 strata, CDC weights), fit modified Poisson models separately "
        "in each, and pooled with Rubin's rules. Degrees of freedom used "
        "the Barnard-Rubin correction.",
    )

    # ==================================================================
    # Save
    # ==================================================================
    doc.save(OUTPUT)
    print(f"Supplemental material saved to: {OUTPUT}")


if __name__ == "__main__":
    build()
