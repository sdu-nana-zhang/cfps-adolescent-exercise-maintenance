import csv
import math
import os
from pathlib import Path

from reportlab.lib.colors import HexColor
from reportlab.pdfbase import pdfmetrics
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.pdfgen import canvas

HERE = Path(os.getenv("CFPS_OUT_DIR", "results")) / "figures"
with (HERE / "Figure3_data.csv").open(encoding="utf-8-sig", newline="") as handle:
    data = list(csv.DictReader(handle))

analyses = [
    ("primary", ["Primary analysis"], 657),
    ("same_prompt", ["Same PE prompt status", "across waves"], 434),
    ("no_prompt", ["No explicit PE prompt", "in either wave"], 404),
    ("inclusion_weighted", ["Inverse probability weighting", "for inclusion"], 657),
    ("survey_weighted", ["Official longitudinal", "survey weighting"], 558),
]
parents = ("Father", "Mother")
lookup = {}
for row in data:
    key = row["analysis"], row["parent"]
    assert key not in lookup
    values = tuple(float(row[col]) for col in ("aRR", "lower_ci", "upper_ci"))
    assert 0.75 < values[1] < values[0] < values[2] < 1.35
    lookup[key] = (int(row["n"]), values)
assert set(lookup) == {(key, parent) for key, _, _ in analyses for parent in parents}
assert all(lookup[(key,parent)][0] == n for key, _, n in analyses for parent in parents)

fonts = Path(os.environ["FIGURE_FONT_DIR"])
pdfmetrics.registerFont(TTFont("Arial", str(fonts / "arial.ttf")))
pdfmetrics.registerFont(TTFont("ArialBold", str(fonts / "arialbd.ttf")))

INK = HexColor("#22262B")
BLUE = HexColor("#244761")
GREY = HexColor("#58616B")
BORDER = HexColor("#969FA7")
PALE = HexColor("#F0F4F7")
DIVIDER = HexColor("#D8DDE1")
WIDTH, HEIGHT = 510.236, 246.614  # 180 × 87 mm
page = canvas.Canvas(str(HERE / "Figure3_CFPS.pdf"), pagesize=(WIDTH, HEIGHT),
                     pageCompression=1, initialFontName="Arial")
page.setTitle("Figure 3. Sensitivity analyses of the associations between parental exercise and weekly exercise at follow-up")
page.setSubject("CFPS 2020–2022 sensitivity analyses of the primary outcome")

def text(x, y, value, size=8.5, bold=False, align="left", color=INK):
    page.setFillColor(color)
    page.setFont("ArialBold" if bold else "Arial", size)
    draw = {"left":page.drawString, "center":page.drawCentredString, "right":page.drawRightString}
    draw[align](x,y,value)

def line(x1, y1, x2, y2, color=GREY, width=0.65, dash=None):
    page.saveState()
    page.setLineWidth(width)
    page.setStrokeColor(color)
    if dash:
        page.setDash(dash)
    page.line(x1, y1, x2, y2)
    page.restoreState()

def draw_panel(x0, x1, estimate_column, parent, panel_letter):
    lo, hi = math.log(0.75), math.log(1.35)
    def coordinate(value):
        return x0 + (math.log(value) - lo) / (hi - lo) * (x1 - x0)
    text(x0, 221, panel_letter, 11, True, color=BLUE)
    text(x0+17, 221, parent, 10.4, True)
    text(estimate_column, 199, "aRR (95% CI)", 8.3, True, "right")
    line(coordinate(1), 34, coordinate(1), 187, BORDER, 0.75, [3, 2.1])
    line(x0,34,x1,34)
    for tick in (0.8,1.0,1.2):
        x = coordinate(tick)
        line(x,34,x,31)
        text(x,21,f"{tick:.1f}",8.2,align="center")
    text((x0+x1)/2,8,"Adjusted risk ratio",8.3,align="center")
    for index, ((key, _, _), y) in enumerate(zip(analyses,ys)):
        _, (estimate, low, high) = lookup[(key,parent)]
        primary = index == 0
        color = BLUE if primary else GREY
        x_low, x_high = coordinate(low), coordinate(high)
        line(x_low, y, x_high, y, color, 1.0)
        for x in (x_low,x_high):
            line(x,y-2.25,x,y+2.25,color,0.8)
        x = coordinate(estimate)
        page.setFillColor(color)
        if primary:
            page.rect(x-2.4,y-2.4,4.8,4.8,stroke=0,fill=1)
        else:
            page.circle(x,y,2.3,stroke=0,fill=1)
        value = f"{estimate:.3f} ({low:.3f}–{high:.3f})"
        text(estimate_column,y-2.9,value,8.35,primary,"right",BLUE if primary else INK)

ys = [174,145,116,87,58]
page.setFillColor(PALE)
page.rect(10,160,490,27,stroke=0,fill=1)
line(10,191,500,191,DIVIDER,0.7)
line(164,35,164,210,DIVIDER,0.65)
line(332,35,332,210,DIVIDER,0.65)
text(13,199,"Analysis",8.6,True)
text(151,199,"n",8.6,True,"right")
for i, ((_, labels, n), y) in enumerate(zip(analyses,ys)):
    top = y + (len(labels)-1) * 5.4 - 3.0
    for j, label in enumerate(labels):
        text(13,top-j*10.8,label,8.6,i==0,color=BLUE if i==0 else INK)
    text(151,y-3,str(n),8.55,i==0,"right",BLUE if i==0 else INK)
draw_panel(175,250,324,"Father","A")
draw_panel(343,418,497,"Mother","B")
page.showPage()
page.save()

