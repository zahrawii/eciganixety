"""
build_manuscript.py — JAMA Manuscript Typesetter
Generates manuscript_draft.docx from methods.md and results.md

Usage:
    python build_manuscript.py

Requirements:
    pip install python-docx
"""

import os
import re
from docx import Document
from docx.shared import Pt, Inches, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

# ---------------------------------------------------------------------------
# Paths
# ---------------------------------------------------------------------------
BASE_DIR = os.path.dirname(os.path.abspath(__file__))
METHODS_MD = os.path.join(BASE_DIR, "methods.md")
RESULTS_MD = os.path.join(BASE_DIR, "results.md")
FIG1_PATH = os.path.join(BASE_DIR, "output", "figures", "figure1.png")
FIG2_PATH = os.path.join(BASE_DIR, "output", "figures", "figure2.png")
OUTPUT_DOCX = os.path.join(BASE_DIR, "manuscript_draft.docx")

FONT_NAME = "Times New Roman"
FONT_SIZE = Pt(12)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def set_default_style(doc):
    """Set document-wide defaults: Times New Roman 12pt, 1-inch margins."""
    style = doc.styles["Normal"]
    font = style.font
    font.name = FONT_NAME
    font.size = FONT_SIZE
    font.color.rgb = RGBColor(0, 0, 0)
    pf = style.paragraph_format
    pf.line_spacing = 2.0
    pf.space_after = Pt(0)
    pf.space_before = Pt(0)
    pf.alignment = WD_ALIGN_PARAGRAPH.LEFT

    for section in doc.sections:
        section.top_margin = Inches(1)
        section.bottom_margin = Inches(1)
        section.left_margin = Inches(1)
        section.right_margin = Inches(1)


def add_page_numbers(doc):
    """Add page numbers to the footer (center-aligned)."""
    for section in doc.sections:
        footer = section.footer
        footer.is_linked_to_previous = False
        p = footer.paragraphs[0] if footer.paragraphs else footer.add_paragraph()
        p.alignment = WD_ALIGN_PARAGRAPH.CENTER
        run = p.add_run()
        fld_char_begin = OxmlElement("w:fldChar")
        fld_char_begin.set(qn("w:fldCharType"), "begin")
        run._r.append(fld_char_begin)

        instr = OxmlElement("w:instrText")
        instr.set(qn("xml:space"), "preserve")
        instr.text = " PAGE "
        run._r.append(instr)

        fld_char_end = OxmlElement("w:fldChar")
        fld_char_end.set(qn("w:fldCharType"), "end")
        run._r.append(fld_char_end)

        run.font.name = FONT_NAME
        run.font.size = Pt(10)


def fmt_paragraph(para):
    """Apply standard formatting to a paragraph (does not override alignment)."""
    para.paragraph_format.line_spacing = 2.0
    para.paragraph_format.space_after = Pt(0)
    para.paragraph_format.space_before = Pt(0)
    for run in para.runs:
        run.font.name = FONT_NAME
        run.font.size = FONT_SIZE


def add_normal(doc, text, bold=False, alignment=None):
    """Add a plain paragraph with optional bold and alignment."""
    para = doc.add_paragraph()
    run = para.add_run(text)
    run.font.name = FONT_NAME
    run.font.size = FONT_SIZE
    run.bold = bold
    fmt_paragraph(para)
    if alignment:
        para.alignment = alignment
    return para


def add_heading_jama(doc, text):
    """Add a JAMA-style section heading (bold, left-aligned, same font)."""
    para = doc.add_paragraph()
    run = para.add_run(text)
    run.font.name = FONT_NAME
    run.font.size = FONT_SIZE
    run.bold = True
    fmt_paragraph(para)
    return para


def add_rich_paragraph(doc, text):
    """Add a paragraph that handles **bold** markdown inline formatting."""
    para = doc.add_paragraph()
    # Split on **...**  patterns
    parts = re.split(r"(\*\*.*?\*\*)", text)
    for part in parts:
        if part.startswith("**") and part.endswith("**"):
            run = para.add_run(part[2:-2])
            run.bold = True
        else:
            run = para.add_run(part)
            run.bold = False
        run.font.name = FONT_NAME
        run.font.size = FONT_SIZE
    fmt_paragraph(para)
    return para


def add_centered(doc, text, bold=False, size=None):
    """Add a centered paragraph."""
    para = doc.add_paragraph()
    run = para.add_run(text)
    run.font.name = FONT_NAME
    run.font.size = size or FONT_SIZE
    run.bold = bold
    para.alignment = WD_ALIGN_PARAGRAPH.CENTER
    fmt_paragraph(para)
    if size:
        run.font.size = size
    return para


def add_superscript_authors(doc):
    """Add the author line with superscript affiliation numbers."""
    para = doc.add_paragraph()
    para.alignment = WD_ALIGN_PARAGRAPH.CENTER

    authors = [
        ("Mahmoud Komy", "1"),
        ("Hasan Jamil", "2,3"),
        ("Stuart Gilmour", "2"),
    ]
    for i, (name, sups) in enumerate(authors):
        run = para.add_run(name)
        run.font.name = FONT_NAME
        run.font.size = FONT_SIZE
        sup_run = para.add_run(sups)
        sup_run.font.name = FONT_NAME
        sup_run.font.size = FONT_SIZE
        sup_run.font.superscript = True
        if i < len(authors) - 1:
            sep = para.add_run("; ")
            sep.font.name = FONT_NAME
            sep.font.size = FONT_SIZE

    fmt_paragraph(para)
    return para


def read_md(filepath):
    """Read a markdown file and return its lines."""
    with open(filepath, "r", encoding="utf-8") as f:
        return f.read()


def parse_methods(doc, md_text):
    """Parse methods.md and add formatted content to the document."""
    lines = md_text.split("\n")
    buffer = []

    def flush_buffer():
        if buffer:
            text = " ".join(buffer).strip()
            if text:
                add_rich_paragraph(doc, text)
            buffer.clear()

    for line in lines:
        stripped = line.strip()

        # Skip the top-level heading
        if stripped.startswith("# ") and not stripped.startswith("## "):
            continue

        # ## subheadings -> bold heading
        if stripped.startswith("## "):
            flush_buffer()
            heading_text = stripped[3:].strip()
            add_heading_jama(doc, heading_text)
            continue

        # Blank line -> paragraph break
        if not stripped:
            flush_buffer()
            continue

        # Accumulate text
        buffer.append(stripped)

    flush_buffer()


def parse_results(doc, md_text):
    """Parse results.md and add formatted content (no subheadings)."""
    lines = md_text.split("\n")
    buffer = []

    def flush_buffer():
        if buffer:
            text = " ".join(buffer).strip()
            if text:
                add_rich_paragraph(doc, text)
            buffer.clear()

    for line in lines:
        stripped = line.strip()

        # Skip the top-level heading
        if stripped.startswith("# "):
            continue

        if not stripped:
            flush_buffer()
            continue

        buffer.append(stripped)

    flush_buffer()


# ---------------------------------------------------------------------------
# Build the document
# ---------------------------------------------------------------------------

def build():
    doc = Document()
    set_default_style(doc)
    add_page_numbers(doc)

    # ==================================================================
    # 1. TITLE PAGE
    # ==================================================================
    # Blank line for spacing
    add_normal(doc, "")

    add_centered(
        doc,
        "Self-Medication with Nicotine and the Quit Paradox\n"
        "Among US Adolescent E-Cigarette Users:\n"
        "A Nationally Representative Analysis",
        bold=True,
        size=Pt(14),
    )

    add_normal(doc, "")
    add_superscript_authors(doc)
    add_normal(doc, "")

    # Affiliations
    affiliations = [
        "1 Independent Researcher, Manchester, United Kingdom",
        "2 Graduate School of Public Health, St. Luke\u2019s International University, Tokyo, Japan",
        "3 Division of Population Data Science, National Cancer Center Institute for Cancer Control, Tokyo, Japan",
    ]
    for aff in affiliations:
        p = add_normal(doc, aff)
        p.runs[0].font.size = Pt(11)

    add_normal(doc, "")
    add_normal(doc, "")

    corr = add_normal(
        doc,
        "Corresponding Author: Mahmoud Komy, MD, Independent Researcher, "
        "Manchester, United Kingdom (mahmood.wh.96@gmail.com).",
    )
    corr.runs[0].font.size = Pt(11)

    doc.add_page_break()

    # ==================================================================
    # 2. ABSTRACT
    # ==================================================================
    add_heading_jama(doc, "Abstract")
    add_normal(
        doc,
        "[[Abstract to be drafted. Must follow JAMA structured format: "
        "Importance, Objective, Design, Setting, and Participants, Exposures, "
        "Main Outcomes and Measures, Results, Conclusions and Relevance. "
        "Max 350 words.]]",
    )
    doc.add_page_break()

    # ==================================================================
    # 3. INTRODUCTION (no heading per JAMA style)
    # ==================================================================
    add_normal(
        doc,
        "[[Introduction to be drafted. Approximately 3-4 paragraphs establishing "
        "the clinical context of adolescent e-cigarette use, the self-medication "
        "hypothesis as a framework for understanding affect-driven nicotine use, "
        "the knowledge gap regarding the independence of self-medication from "
        "underlying psychiatric severity, and the three study objectives.]]",
    )

    # ==================================================================
    # 4. METHODS
    # ==================================================================
    add_heading_jama(doc, "Methods")
    methods_text = read_md(METHODS_MD)
    parse_methods(doc, methods_text)

    # ==================================================================
    # 5. RESULTS
    # ==================================================================
    add_heading_jama(doc, "Results")
    results_text = read_md(RESULTS_MD)
    parse_results(doc, results_text)

    # ==================================================================
    # 6. DISCUSSION
    # ==================================================================
    add_heading_jama(doc, "Discussion")
    add_normal(
        doc,
        "[[Discussion to be drafted. Begin with a 1-paragraph summary of the "
        "principal findings. Elaborate on the \u2018Quit Paradox\u2019 and the "
        "neuroadaptive trap mechanism. Compare with existing literature on "
        "adolescent self-medication and nicotine dependence. State the "
        "limitations (cross-sectional design, single-item exposure, structural "
        "missingness, craving items not e-cigarette-specific). Conclude with "
        "public health and clinical implications for pediatric practice.]]",
    )

    # ==================================================================
    # 7. ARTICLE INFORMATION / DECLARATIONS
    # ==================================================================
    doc.add_page_break()
    add_heading_jama(doc, "Article Information")

    declarations = [
        ("Accepted for Publication:", "[[Date]]"),
        (
            "Author Contributions:",
            "[[Dr Komy and Mr Jamil had full access to all the data in the study "
            "and take responsibility for the integrity of the data and the accuracy "
            "of the data analysis. Concept and design: Komy, Jamil. Acquisition, "
            "analysis, or interpretation of data: All authors. Drafting of the "
            "manuscript: Komy, Jamil. Critical review of the manuscript for "
            "important intellectual content: Gilmour. Statistical analysis: Jamil. "
            "Supervision: Gilmour.]]",
        ),
        (
            "Conflict of Interest Disclosures:",
            "[[None reported.]]",
        ),
        (
            "Funding/Support:",
            "[[Placeholder for funding statements.]]",
        ),
        (
            "Role of the Funder/Sponsor:",
            "[[Placeholder for sponsor role.]]",
        ),
        (
            "Data Sharing Statement:",
            "[[The 2023 National Youth Tobacco Survey is a public-use dataset "
            "available from the Centers for Disease Control and Prevention at "
            "https://www.cdc.gov/tobacco/data-statistics/surveys/nyts/. "
            "Analysis code is available upon reasonable request.]]",
        ),
    ]

    for label, content in declarations:
        para = doc.add_paragraph()
        run_label = para.add_run(label + " ")
        run_label.bold = True
        run_label.font.name = FONT_NAME
        run_label.font.size = FONT_SIZE
        run_content = para.add_run(content)
        run_content.font.name = FONT_NAME
        run_content.font.size = FONT_SIZE
        fmt_paragraph(para)

    # ==================================================================
    # 8. REFERENCES
    # ==================================================================
    doc.add_page_break()
    add_heading_jama(doc, "References")
    add_normal(doc, "[[References to be formatted in AMA style.]]")

    # ==================================================================
    # 9. TABLE 1
    # ==================================================================
    doc.add_page_break()
    add_normal(
        doc,
        "Table 1. Characteristics of US Adolescent Current E-Cigarette Users "
        "by Self-Medication Motive Status, National Youth Tobacco Survey, 2023",
        bold=True,
    )
    add_normal(doc, "")
    add_normal(doc, "[[Insert Table 1 here.]]")

    # ==================================================================
    # 10. FIGURE 1
    # ==================================================================
    doc.add_page_break()
    add_normal(
        doc,
        "Figure 1. Adjusted Predicted Probability of Self-Medication Motive "
        "Endorsement by Mental Health Burden Category Among US Adolescent "
        "Current E-Cigarette Users",
        bold=True,
    )
    add_normal(doc, "")

    if os.path.exists(FIG1_PATH):
        doc.add_picture(FIG1_PATH, width=Inches(6))
        last_para = doc.paragraphs[-1]
        last_para.alignment = WD_ALIGN_PARAGRAPH.CENTER
    else:
        add_normal(doc, "[[Insert Figure 1 here.]]")

    add_normal(doc, "")
    caption1 = add_normal(
        doc,
        "Adjusted marginal means from modified Poisson regression (Model A). "
        "Error bars indicate 95% CIs. Each point is colored and shaped by "
        "mental health burden category (4-level: Neither Positive, Depression "
        "Only, Anxiety Only, Both Positive). National Youth Tobacco Survey, 2023.",
    )
    caption1.runs[0].font.size = Pt(10)

    # ==================================================================
    # 11. FIGURE 2
    # ==================================================================
    doc.add_page_break()
    add_normal(
        doc,
        "Figure 2. Adjusted Prevalence Ratios for Nicotine Dependence Markers "
        "and Quit Outcomes Associated With Self-Medication Motive Among US "
        "Adolescent Current E-Cigarette Users",
        bold=True,
    )
    add_normal(doc, "")

    if os.path.exists(FIG2_PATH):
        doc.add_picture(FIG2_PATH, width=Inches(6))
        last_para = doc.paragraphs[-1]
        last_para.alignment = WD_ALIGN_PARAGRAPH.CENTER
    else:
        add_normal(doc, "[[Insert Figure 2 here.]]")

    add_normal(doc, "")
    caption2 = add_normal(
        doc,
        "Forest plot showing Model A (base) prevalence ratios with 95% CIs. "
        "Top panel: dependence markers (strong craving, early morning urge, "
        "frequent use). Bottom panel: quit outcomes (quit intention, quit "
        "attempt, relapse cycling). The dashed line indicates the null (PR = 1.0). "
        "Bold annotations denote statistically significant associations. "
        "National Youth Tobacco Survey, 2023. Multiple imputation (m = 20).",
    )
    caption2.runs[0].font.size = Pt(10)

    # ==================================================================
    # Save
    # ==================================================================
    doc.save(OUTPUT_DOCX)
    print(f"Manuscript saved to: {OUTPUT_DOCX}")


if __name__ == "__main__":
    build()
