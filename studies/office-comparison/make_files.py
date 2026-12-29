"""The files both programs open, made by libraries that belong to neither."""
import io, random, sys
from pathlib import Path
import docx, openpyxl, pptx
from docx.shared import Inches
from PIL import Image, ImageDraw
from pptx.util import Inches as In
out = Path(sys.argv[1]); R = random.Random(7)
W = "the agreement party notice service software licence shall not be used under this section and any copy of work that a person makes from it remains in force until either side ends it in writing with thirty days".split()
def sentence(n): return " ".join(R.choice(W) for _ in range(n)).capitalize() + ". "
def picture(i, size=(1600, 1000)):
    im = Image.effect_noise(size, 60).convert("RGB"); d = ImageDraw.Draw(im)
    for k in range(12): d.ellipse([k*120, 80*(k % 5), k*120+300, 80*(k % 5)+300], fill=(20*k, 90+i*5 % 160, 200-k*10))
    b = io.BytesIO(); im.save(b, "JPEG", quality=85); b.seek(0); return b
def document(paragraphs, tables, pictures, name):
    d = docx.Document()
    for i in range(paragraphs):
        if i % 12 == 0: d.add_heading(f"{i//12+1}. {sentence(4)}", 1 + (i // 12) % 2)
        p = d.add_paragraph(style="List Number" if i % 9 == 5 else None)
        p.add_run(sentence(18)); p.add_run(sentence(4)).bold = True; p.add_run(sentence(22)); p.add_run(sentence(5)).italic = True
        if tables and i % (paragraphs // tables) == 7:
            t = d.add_table(12, 4, style="Table Grid")
            for r in t.rows:
                for c in r.cells: c.text = sentence(3)
        if pictures and i % (paragraphs // pictures) == 9: d.add_picture(picture(i), width=Inches(5))
    d.save(out / name)
document(14, 1, 0, "short.docx"); document(1400, 20, 10, "long.docx")
wb = openpyxl.Workbook(); s = wb.active; s.title = "Orders"
s.append(["Order", "Customer", "Goods", "Count", "Price", "Total", "Tax", "Region", "Note", "Paid"])
for r in range(2, 20002):
    s.append([r, f"Customer {R.randrange(900)}", R.choice(W), R.randrange(1, 90), round(R.random()*400, 2), f"=D{r}*E{r}", f"=F{r}*0.13", R.choice(["East", "West", "North"]), sentence(4), "yes" if R.random() < .6 else "no"])
s.freeze_panes = "A2"; wb.save(out / "large.xlsx")
p = pptx.Presentation(); p.slide_width, p.slide_height = In(13.333), In(7.5)
for i in range(30):
    sl = p.slides.add_slide(p.slide_layouts[1]); sl.shapes.title.text = f"Slide {i+1}: {sentence(4)}"
    b = sl.placeholders[1]; b.width = In(6.5); b.left = In(.5); b.top = In(1.8); b.height = In(5)
    b.text_frame.text = sentence(8)
    for _ in range(4): b.text_frame.add_paragraph().text = sentence(9)
    sl.shapes.add_picture(picture(i), In(7.3), In(2), width=In(5.5))
p.save(out / "deck.pptx")
# the long document's words as plain text, Markdown and Org
def words(head, bold, italic):
    lines = []
    for q in docx.Document(out / "long.docx").paragraphs:
        kind = q.style.name
        if kind.startswith("Heading"): lines.append(head * int(kind[-1]) + (" " if head else "") + q.text.strip()); continue
        t = "".join(((m := bold if r.bold else italic if r.italic else "") + r.text.strip() + m + " ") for r in q.runs if r.text.strip())
        if t: lines.append(("1. " if "List" in kind else "") + t.strip())
    return "\n\n".join(lines) + "\n"
for name, marks in (("long.txt", ("", "", "")), ("long.md", ("#", "**", "*")), ("long.org", ("*", "*", "/"))): (out / name).write_text(words(*marks))
