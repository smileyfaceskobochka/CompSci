"""Сборка ОТЧЁТ.docx из ОТЧЁТ.md.

Скрипт поддерживает подмножество Markdown, которое используется в отчёте:
заголовки, списки, таблицы, блоки кода, жирный текст, инлайн-код, картинки и
разрывы страниц.
"""

from __future__ import annotations

import re
from pathlib import Path

from docx import Document
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Cm, Pt

BASE_DIR = Path(__file__).resolve().parent
MD_PATH = BASE_DIR / "ОТЧЁТ.md"
DOCX_PATH = BASE_DIR / "ОТЧЁТ.docx"

IMAGE_RE = re.compile(r"!\[(.*?)\]\((.*?)\)")
INLINE_RE = re.compile(r"(\*\*.*?\*\*|`.*?`)")


def set_run_font(run, name: str = "Times New Roman", size: int = 12) -> None:
    run.font.name = name
    run.font.size = Pt(size)
    run._element.rPr.rFonts.set(qn("w:eastAsia"), name)


def add_inline(paragraph, text: str, size: int = 12) -> None:
    for part in INLINE_RE.split(text):
        if not part:
            continue
        if part.startswith("**") and part.endswith("**"):
            run = paragraph.add_run(part[2:-2])
            run.bold = True
            set_run_font(run, size=size)
        elif part.startswith("`") and part.endswith("`"):
            run = paragraph.add_run(part[1:-1])
            set_run_font(run, "Consolas", max(9, size - 1))
        else:
            run = paragraph.add_run(part)
            set_run_font(run, size=size)


def shade(paragraph, fill: str = "F2F2F2") -> None:
    p_pr = paragraph._p.get_or_add_pPr()
    shd = OxmlElement("w:shd")
    shd.set(qn("w:val"), "clear")
    shd.set(qn("w:color"), "auto")
    shd.set(qn("w:fill"), fill)
    p_pr.append(shd)


def add_code(doc: Document, lines: list[str]) -> None:
    for line in lines:
        p = doc.add_paragraph()
        p.paragraph_format.space_before = Pt(0)
        p.paragraph_format.space_after = Pt(0)
        p.paragraph_format.left_indent = Cm(0.6)
        run = p.add_run(line if line else " ")
        set_run_font(run, "Consolas", 9)
        shade(p)


def add_table(doc: Document, lines: list[str]) -> None:
    rows: list[list[str]] = []
    for line in lines:
        if re.fullmatch(r"\|?[\s:|-]+\|?", line):
            continue
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        rows.append(cells)
    if not rows:
        return
    cols = max(len(r) for r in rows)
    table = doc.add_table(rows=len(rows), cols=cols)
    table.style = "Table Grid"
    table.autofit = True
    for r_idx, row in enumerate(rows):
        for c_idx in range(cols):
            cell = table.cell(r_idx, c_idx)
            cell.text = ""
            p = cell.paragraphs[0]
            p.paragraph_format.space_after = Pt(0)
            text = row[c_idx] if c_idx < len(row) else ""
            if r_idx == 0:
                run = p.add_run(text)
                run.bold = True
                set_run_font(run, size=11)
            else:
                add_inline(p, text, size=11)
    doc.add_paragraph()


def add_image(doc: Document, alt: str, rel_path: str) -> None:
    path = (BASE_DIR / rel_path).resolve()
    if not path.exists():
        p = doc.add_paragraph()
        p.alignment = WD_ALIGN_PARAGRAPH.CENTER
        run = p.add_run(f"[Нет файла изображения: {rel_path}]")
        run.italic = True
        set_run_font(run, size=11)
        return
    p = doc.add_paragraph()
    p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p.add_run().add_picture(str(path), width=Cm(16.5))
    if alt:
        caption = doc.add_paragraph()
        caption.alignment = WD_ALIGN_PARAGRAPH.CENTER
        run = caption.add_run(alt)
        run.italic = True
        set_run_font(run, size=10)


def is_special(line: str) -> bool:
    s = line.lstrip()
    if not s:
        return True
    if s.startswith(("#", "|", "```", "- ", "* ", "> ", "![", "---")):
        return True
    return bool(re.match(r"^\d+\.\s+", s))


def join_continuations(lines: list[str]) -> list[str]:
    """Склеивает перенесённые строки абзацев и элементов списков.

    В Markdown перенос строки внутри абзаца не создаёт новый абзац. Наш
    простой парсер иначе делал бы из каждой перенесённой строки отдельный
    абзац. Строки с ведущими пробелами (кроме блоков кода) присоединяются к
    предыдущей, а соседние обычные строки без специальной разметки — тоже.
    """
    result: list[str] = []
    in_code = False
    for line in lines:
        if line.startswith("```"):
            in_code = not in_code
            result.append(line)
            continue
        if in_code:
            result.append(line)
            continue
        if not line.strip():
            result.append(line)
            continue

        # Продолжение элемента списка или абзаца с отступом.
        if (
            line.startswith(("  ", "\t"))
            and result
            and result[-1].strip()
            and not result[-1].lstrip().startswith(("```", "|", "#", "!["))
        ):
            result[-1] = result[-1].rstrip() + " " + line.strip()
            continue

        # Соседние строки обычного абзаца.
        if (
            result
            and result[-1].strip()
            and not is_special(result[-1])
            and not is_special(line)
        ):
            result[-1] = result[-1].rstrip() + " " + line.strip()
            continue

        result.append(line)
    return result


def build() -> None:
    lines = MD_PATH.read_text(encoding="utf-8").splitlines()
    lines = join_continuations(lines)
    doc = Document()

    section = doc.sections[0]
    section.top_margin = Cm(2.0)
    section.bottom_margin = Cm(2.0)
    section.left_margin = Cm(2.5)
    section.right_margin = Cm(1.5)

    normal = doc.styles["Normal"]
    normal.font.name = "Times New Roman"
    normal.font.size = Pt(12)
    normal.element.rPr.rFonts.set(qn("w:eastAsia"), "Times New Roman")
    normal.paragraph_format.space_after = Pt(4)
    normal.paragraph_format.line_spacing = 1.15

    for level in range(1, 4):
        style = doc.styles[f"Heading {level}"]
        style.font.name = "Times New Roman"
        style.font.size = Pt(16 - level * 2)
        style.font.bold = True
        style._element.rPr.rFonts.set(qn("w:eastAsia"), "Times New Roman")

    i = 0
    first_heading = True
    while i < len(lines):
        line = lines[i].rstrip()

        # Блок кода
        if line.startswith("```"):
            code: list[str] = []
            i += 1
            while i < len(lines) and not lines[i].startswith("```"):
                code.append(lines[i].rstrip("\n"))
                i += 1
            add_code(doc, code)
            i += 1
            continue

        # Таблица
        if line.startswith("|") and i + 1 < len(lines) and lines[i + 1].startswith("|"):
            table_lines: list[str] = []
            while i < len(lines) and lines[i].startswith("|"):
                table_lines.append(lines[i])
                i += 1
            add_table(doc, table_lines)
            continue

        # Картинка
        image_match = IMAGE_RE.search(line)
        if image_match:
            add_image(doc, image_match.group(1), image_match.group(2))
            i += 1
            continue

        # Горизонтальная линия — разрыв страницы
        if line.strip() == "---":
            doc.add_page_break()
            i += 1
            continue

        # Заголовки
        heading = re.match(r"^(#{1,4})\s+(.*)$", line)
        if heading:
            level = len(heading.group(1))
            text = heading.group(2)
            if first_heading and level == 1:
                p = doc.add_paragraph()
                p.alignment = WD_ALIGN_PARAGRAPH.CENTER
                run = p.add_run(text)
                run.bold = True
                set_run_font(run, "Times New Roman", 18)
                first_heading = False
            else:
                p = doc.add_heading(level=min(level - 1, 3))
                run = p.add_run(text)
                set_run_font(run, "Times New Roman", 16 - min(level - 1, 3) * 2)
                run.bold = True
            i += 1
            continue

        # Списки
        bullet = re.match(r"^\s*[-*]\s+(.*)$", line)
        if bullet:
            p = doc.add_paragraph(style="List Bullet")
            add_inline(p, bullet.group(1))
            i += 1
            continue

        numbered = re.match(r"^\s*\d+\.\s+(.*)$", line)
        if numbered:
            p = doc.add_paragraph(style="List Number")
            add_inline(p, numbered.group(1))
            i += 1
            continue

        # Цитата
        if line.startswith(">"):
            p = doc.add_paragraph()
            p.paragraph_format.left_indent = Cm(1.0)
            run = p.add_run(line.lstrip("> ").strip())
            run.italic = True
            set_run_font(run)
            i += 1
            continue

        # Пустая строка
        if not line.strip():
            i += 1
            continue

        # Обычный абзац
        p = doc.add_paragraph()
        p.alignment = WD_ALIGN_PARAGRAPH.JUSTIFY
        add_inline(p, line)
        i += 1

    doc.save(DOCX_PATH)
    print(f"Готово: {DOCX_PATH}")


if __name__ == "__main__":
    build()
