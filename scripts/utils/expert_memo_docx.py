"""Word (.docx) files of the expert review memos (docs/expert_review_memos/README.md).

Run with `python -I` by scripts/83_build_expert_review_memos.R (scripts/utils/expert_memos_io.R):

    python -I expert_memo_docx.py --in <ID>.ast.json --out <ID>.docx --base <memo dir>
    python -I expert_memo_docx.py --pdf-pages <ID>.pdf --out pages.json     page texts of the PDF, for the page checks

The AST is erm_ast() of R/expert_memos/erm_doc.R (commonmark's structure: headings, paragraphs, lists, GFM
tables, images, inline bold/italic/links, small caption spans), plus the memo meta. US Letter, 0.75 in
margins, Arial (Word may not have Roboto), the NEIS orange accent; the review designation in the header, the
footer label and page numbers in the footer; editable throughout, for tracked changes and comments.
Needs python-docx >= 1.1 and pypdf.
"""

import argparse
import json
import os
import sys

from docx import Document
from docx.enum.section import WD_SECTION
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_BREAK
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Inches, Pt, RGBColor

INK = RGBColor(0x11, 0x18, 0x27)
MUTED = RGBColor(0x4B, 0x55, 0x63)
ACCENT = "F58229"
LINK = RGBColor(0x18, 0x89, 0xB0)


def border(par, side="top", color=ACCENT, size=12, space=4):
    ppr = par._p.get_or_add_pPr()
    pbdr = ppr.find(qn("w:pBdr"))
    if pbdr is None:
        pbdr = OxmlElement("w:pBdr")
        ppr.append(pbdr)
    el = OxmlElement(f"w:{side}")
    el.set(qn("w:val"), "single")
    el.set(qn("w:sz"), str(size))
    el.set(qn("w:space"), str(space))
    el.set(qn("w:color"), color)
    pbdr.append(el)


def shade(cell, fill):
    tcpr = cell._tc.get_or_add_tcPr()
    sh = OxmlElement("w:shd")
    sh.set(qn("w:val"), "clear")
    sh.set(qn("w:color"), "auto")
    sh.set(qn("w:fill"), fill)
    tcpr.append(sh)


def hyperlink(par, url, text, size=None, bold=False, italic=False):
    part = par.part
    rid = part.relate_to(url, "http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink", is_external=True)
    h = OxmlElement("w:hyperlink")
    h.set(qn("r:id"), rid)
    r = OxmlElement("w:r")
    rpr = OxmlElement("w:rPr")
    c = OxmlElement("w:color")
    c.set(qn("w:val"), "1889B0")
    rpr.append(c)
    if size:
        sz = OxmlElement("w:sz")
        sz.set(qn("w:val"), str(int(size.pt * 2)))
        rpr.append(sz)
    if bold:
        rpr.append(OxmlElement("w:b"))
    if italic:
        rpr.append(OxmlElement("w:i"))
    r.append(rpr)
    t = OxmlElement("w:t")
    t.text = text
    t.set(qn("xml:space"), "preserve")
    r.append(t)
    h.append(r)
    par._p.append(h)


def add_runs(par, runs, base, size=None, color=None):
    for n in runs:
        if "img" in n:
            continue
        sz = Pt(7.5) if n.get("small") else size
        if n.get("href"):
            hyperlink(par, n["href"], n["t"], sz, n.get("b", False), n.get("i", False))
            continue
        run = par.add_run(n["t"])
        run.bold = bool(n.get("b"))
        run.italic = bool(n.get("i"))
        if sz:
            run.font.size = sz
        if n.get("small"):
            run.font.color.rgb = MUTED
        elif color is not None:
            run.font.color.rgb = color


def field(par, instr):
    r = par.add_run()
    a = OxmlElement("w:fldChar")
    a.set(qn("w:fldCharType"), "begin")
    r._r.append(a)
    t = OxmlElement("w:instrText")
    t.set(qn("xml:space"), "preserve")
    t.text = instr
    r._r.append(t)
    b = OxmlElement("w:fldChar")
    b.set(qn("w:fldCharType"), "end")
    r._r.append(b)


def build(ast, out, base):
    meta = ast["meta"]
    d = Document()
    sec = d.sections[0]
    sec.page_width, sec.page_height = Inches(8.5), Inches(11)
    for side in ("left_margin", "right_margin"):
        setattr(sec, side, Inches(0.75))
    sec.top_margin, sec.bottom_margin = Inches(0.7), Inches(0.7)
    st = d.styles["Normal"]
    st.font.name = "Arial"
    st.element.rPr.rFonts.set(qn("w:eastAsia"), "Arial")
    st.font.size = Pt(10)
    st.font.color.rgb = INK
    st.paragraph_format.space_after = Pt(5)
    st.paragraph_format.line_spacing = 1.12
    for name, size in (("Heading 1", 18), ("Heading 2", 12.5), ("Heading 3", 10.5)):
        h = d.styles[name]
        h.font.name = "Arial"
        h.font.size = Pt(size)
        h.font.bold = True
        h.font.color.rgb = INK
        h.element.rPr.rFonts.set(qn("w:eastAsia"), "Arial")
        h.paragraph_format.space_before = Pt(12 if name != "Heading 1" else 4)
        h.paragraph_format.space_after = Pt(4)
        h.paragraph_format.keep_with_next = True
    # header and footer
    hp = sec.header.paragraphs[0]
    hp.text = ""
    r = hp.add_run(meta["series"] + "    ")
    r.font.size = Pt(7.5)
    r.font.color.rgb = MUTED
    r = hp.add_run(meta["release_label"].upper())
    r.font.size = Pt(7.5)
    r.bold = True
    r.font.color.rgb = RGBColor(0xB4, 0x53, 0x09)
    fp = sec.footer.paragraphs[0]
    r = fp.add_run(meta["footer"] + "  Page ")
    r.font.size = Pt(7)
    r.font.color.rgb = MUTED
    field(fp, "PAGE")
    cp = d.core_properties
    cp.title = meta["title_full"]
    cp.subject = meta["release_label"]
    cp.author = "NEIS Center"

    p = d.add_paragraph(style="Heading 1")
    p.add_run(meta["title_full"])
    p = d.add_paragraph()
    r = p.add_run(ast.get("subtitle", ""))
    r.font.size = Pt(11.5)
    r.font.color.rgb = MUTED
    p = d.add_paragraph()
    border(p, "top", "D1D5DB", 6, 2)
    border(p, "bottom", "D1D5DB", 6, 2)
    r = p.add_run(meta["release_label"] + ". ")
    r.bold = True
    r.font.size = Pt(7.5)
    r.font.color.rgb = RGBColor(0xB4, 0x53, 0x09)
    r = p.add_run(ast.get("prov", ""))
    r.font.size = Pt(7.5)
    r.font.color.rgb = MUTED

    for b in ast["blocks"]:
        t = b["type"]
        if t == "heading":
            p = d.add_paragraph(style=f"Heading {min(3, b['level'])}")
            add_runs(p, b["runs"], base)
            if b["level"] == 2:
                border(p, "top", ACCENT if "questionnaire" not in "".join(x.get("t", "") for x in b["runs"]).lower() else "1889B0", 12, 4)
        elif t == "p":
            imgs = [n for n in b["runs"] if "img" in n]
            texts = "".join(n.get("t", "") for n in b["runs"] if "img" not in n).strip()
            if texts == "@@PAGEBREAK@@":
                d.add_paragraph().add_run().add_break(WD_BREAK.PAGE)
                continue
            if imgs:
                for n in imgs:
                    path = os.path.join(base, n["img"])
                    if os.path.exists(path):
                        d.add_picture(path, width=Inches(6.95))
                        d.paragraphs[-1].paragraph_format.keep_with_next = True
                continue
            p = d.add_paragraph()
            small = all(n.get("small") for n in b["runs"] if n.get("t", "").strip())
            add_runs(p, b["runs"], base, Pt(7.5) if small else None)
            if len(b["runs"]) and all(n.get("b") for n in b["runs"] if n.get("t", "").strip()):
                p.paragraph_format.keep_with_next = True
        elif t == "list":
            style = "List Number" if b["ordered"] else "List Bullet"
            for it in b["items"]:
                p = d.add_paragraph(style=style)
                add_runs(p, it, base)
        elif t == "table":
            rows = b["rows"]
            ncol = max(len(r) for r in rows)
            tb = d.add_table(rows=len(rows), cols=ncol)
            tb.style = "Table Grid"
            tb.alignment = WD_TABLE_ALIGNMENT.CENTER
            for i, row in enumerate(rows):
                for j in range(ncol):
                    cell = tb.cell(i, j)
                    cell.text = ""
                    par = cell.paragraphs[0]
                    runs = row[j] if j < len(row) else []
                    add_runs(par, runs, base, Pt(8))
                    if i == 0:
                        shade(cell, "F3F4F6")
                        for r in par.runs:
                            r.bold = True
            d.add_paragraph().paragraph_format.space_after = Pt(0)
        elif t == "rule":
            p = d.add_paragraph()
            border(p, "bottom", "D1D5DB", 6, 1)
        elif t == "html":
            continue
    d.save(out)


def pdf_pages(path, out):
    from pypdf import PdfReader

    pages = [p.extract_text() or "" for p in PdfReader(path).pages]
    with open(out, "w", encoding="utf-8") as f:
        json.dump(pages, f)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--in", dest="inp")
    ap.add_argument("--out")
    ap.add_argument("--base", default=".")
    ap.add_argument("--pdf-pages")
    a = ap.parse_args()
    if a.pdf_pages:
        pdf_pages(a.pdf_pages, a.out)
        return 0
    with open(a.inp, encoding="utf-8") as f:
        ast = json.load(f)
    build(ast, a.out, a.base)
    return 0


if __name__ == "__main__":
    sys.exit(main())
