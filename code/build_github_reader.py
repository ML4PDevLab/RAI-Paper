"""Rebuild the GitHub page readers from the two rendered PDFs.

From the repository root, run: python code/build_github_reader.py
Dependencies: pypdf, pypdfium2, Pillow.
"""
from collections import defaultdict
import hashlib
from pathlib import Path
import re
from tempfile import TemporaryDirectory

from PIL import Image
import pypdfium2 as pdfium
from pypdf import PdfReader


WRITING = Path(__file__).resolve().parents[1] / "writing"
OUTPUT = WRITING / "reader"
WIDTH = 1300
DOCUMENTS = (
    ("manuscript", "Manuscript", "full_paper_short_submission_JPR_R-R.pdf", "Title and abstract"),
    ("supplement", "Supplement", "appendix_short.pdf", "Contents"),
)


def outline(reader, items, level=0):
    """Yield bookmark positions in reading order, retaining the hierarchy."""
    for item in items:
        if isinstance(item, list):
            yield from outline(reader, item, level + 1)
        else:
            page = reader.get_destination_page_number(item)
            if page is not None and page >= 0:
                yield page + 1, level, " ".join(item.title.split())


def page_link(number, label=None):
    return f"[{label or number}](#page-{number})"


def label(text):
    return re.sub(r"([\\\[\]|])", r"\\\1", text)


def page_index(bookmarks, front, n_pages):
    """Show major sections and jump links for every page, including front matter."""
    major = defaultdict(list)
    major[1].append(front)
    for page, level, title in bookmarks:
        if level == 0 and title not in major[page]:
            major[page].append(title)
    starts = sorted(major)
    lines = ["## Contents", "", "| Section | Go to page |", "|:---|:---|"]
    for start, stop in zip(starts, starts[1:] + [n_pages + 1]):
        titles = " · ".join(label(t) for t in major[start])
        pages = " · ".join(page_link(n) for n in range(start, stop))
        lines.append(f"| {titles} | {pages} |")
    subsections = [(p, t) for p, level, t in bookmarks if level > 0]
    if subsections:
        lines.extend(["", "<details>", "<summary>Subsections</summary>", ""])
        lines.extend(f"- {page_link(p, label(t))} (p. {p})" for p, t in subsections)
        lines.extend(["", "</details>"])
    return lines


def render_page(page, image_path):
    width, _ = page.get_size()
    bitmap = page.render(scale=WIDTH / width)
    try:
        image = bitmap.to_pil().convert("RGB")
        # Preserve color in figures. A compact palette retains antialiased text
        # and keeps a page small enough for GitHub's inline image viewer.
        image = image.quantize(colors=160, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE)
        image.save(image_path, optimize=True)
    finally:
        bitmap.close()
    text_page = page.get_textpage()
    try:
        body = text_page.get_text_bounded()
    finally:
        text_page.close()
    return re.findall(r"^(Figure|Table)\s+(\d+)\s*[:.]", body, re.MULTILINE)


def build(staging, slug, title, filename, front):
    source = WRITING / filename
    reader = PdfReader(source)
    bookmarks = list(outline(reader, reader.outline))
    starts = defaultdict(list)
    for p, _, text in bookmarks:
        starts[p].append(text)
    other = next((n, t) for n, t, _, _ in DOCUMENTS if n != slug)
    digest = hashlib.sha256(source.read_bytes()).hexdigest()
    lines = [
        f"# {title}",
        "",
        "*Foreign Influence by Authoritarian Governments: Introducing New Data and Evidence*",
        "",
        f"[Download {title.lower()} PDF](../{filename}?raw=true) · [{other[1]} reader]({other[0]}.md)",
        "",
        f"<!-- Rendered from {filename}, SHA-256 {digest}. -->",
        "",
    ]
    pictures = staging / slug
    pictures.mkdir()
    document = pdfium.PdfDocument(source)
    try:
        n_pages = len(document)
        lines.extend(page_index(bookmarks, front, n_pages))
        topic = front
        for number in range(1, n_pages + 1):
            if starts[number]:
                topic = " · ".join(starts[number])
            name = f"page-{number:03d}.png"
            page = document[number - 1]
            try:
                captions = render_page(page, pictures / name)
            finally:
                page.close()
            labels = ", ".join(f"{kind} {n}" for kind, n in dict.fromkeys(captions))
            alt = f"{title} page {number}. {topic}." + (f" {labels}." if labels else "")
            navigation = []
            if number > 1:
                navigation.append(page_link(number - 1, "Previous page"))
            navigation.append("[Contents](#contents)")
            if number < n_pages:
                navigation.append(page_link(number + 1, "Next page"))
            lines.extend([
                "", f"## Page {number}", "",
                f"*{label(topic)}*", "",
                f"![{label(alt)}]({slug}/{name})", "",
                " · ".join(navigation),
            ])
            if starts[number]:
                topic = starts[number][-1]
    finally:
        document.close()
    (staging / f"{slug}.md").write_text("\n".join(lines) + "\n", encoding="utf-8")


def main():
    OUTPUT.mkdir(exist_ok=True)
    with TemporaryDirectory(prefix=".render-", dir=OUTPUT) as tmp:
        staging = Path(tmp)
        for spec in DOCUMENTS:
            build(staging, *spec)
        for slug, _, _, _ in DOCUMENTS:
            destination = OUTPUT / slug
            destination.mkdir(exist_ok=True)
            fresh = {p.name for p in (staging / slug).glob("page-*.png")}
            for name in fresh:
                (staging / slug / name).replace(destination / name)
            (staging / f"{slug}.md").replace(OUTPUT / f"{slug}.md")
            for old in destination.glob("page-[0-9][0-9][0-9].png"):
                if old.name not in fresh:
                    old.unlink()
            print(f"writing/reader/{slug}.md: {len(fresh)} pages")


if __name__ == "__main__":
    main()
