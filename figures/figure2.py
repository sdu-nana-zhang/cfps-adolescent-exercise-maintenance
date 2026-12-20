import csv
import os
from pathlib import Path

from reportlab.lib.colors import HexColor, white
from reportlab.pdfbase import pdfmetrics
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.pdfgen import canvas

HERE = Path(os.getenv("CFPS_OUT_DIR", "results")) / "figures"
with (HERE / "Figure2_data.csv").open(encoding="utf-8-sig", newline="") as handle:
    rows = list(csv.DictReader(handle))
assert [r["parent"] for r in rows] == ["Father", "Mother"]
for row in rows:
    for key in ("below_weekly", "at_least_weekly", "difference", "lower_ci", "upper_ci"):
        row[key] = 100 * float(row[key])
    assert float(row["n"]) == 657
    assert abs(row["difference"] - (row["at_least_weekly"] - row["below_weekly"])) < 1e-10
    assert row["lower_ci"] < row["difference"] < row["upper_ci"]

fonts = Path(os.environ["FIGURE_FONT_DIR"])
pdfmetrics.registerFont(TTFont("Arial", str(fonts / "arial.ttf")))
pdfmetrics.registerFont(TTFont("ArialBold", str(fonts / "arialbd.ttf")))

INK = HexColor("#22262B")
BLUE = HexColor("#244761")
GREY = HexColor("#58616B")
BORDER = HexColor("#969FA7")
DIVIDER = HexColor("#D8DDE1")
WIDTH, HEIGHT = 510.236, 212.598  # 180 × 75 mm
page = canvas.Canvas(str(HERE / "Figure2_CFPS.pdf"), pagesize=(WIDTH, HEIGHT),
                     pageCompression=1, initialFontName="Arial")
page.setTitle("Figure 2. Standardized probabilities of weekly exercise at follow-up by parental exercise status")
page.setSubject("CFPS 2020–2022 primary analysis, n = 657")

def text(x, y, value, size=8.5, bold=False, centered=False, color=INK):
    page.setFillColor(color)
    page.setFont("ArialBold" if bold else "Arial", size)
    (page.drawCentredString if centered else page.drawString)(x, y, value)

def line(x1, y1, x2, y2, color=GREY, width=0.65, dash=None):
    page.saveState()
    page.setLineWidth(width)
    page.setStrokeColor(color)
    if dash:
        page.setDash(dash)
    page.line(x1, y1, x2, y2)
    page.restoreState()

def dot(x, y, filled, color=BLUE, radius=2.6):
    page.setFillColor(color if filled else white)
    page.setStrokeColor(color)
    page.setLineWidth(0.95)
    page.circle(x, y, radius, stroke=1, fill=1)

def axis(x0, x1, y, lo, hi, ticks, label):
    def coord(value):
        return x0 + (value - lo) * (x1 - x0) / (hi - lo)
    line(x0, y, x1, y)
    for tick in ticks:
        x = coord(tick)
        line(x, y, x, y-3)
        text(x, y-13, str(tick).replace("-", "−"), 8.2, centered=True)
    text((x0+x1)/2, y-27, label, 8.5, centered=True)
    return coord

def signed(value):
    return f"{value:+.1f}".replace("-", "−")

def plain(value):
    return f"{value:.1f}".replace("-", "−")

text(12, 193, "A", 11, True, color=BLUE)
text(29, 193, "Standardized probabilities", 10.4, True)
text(279, 193, "B", 11, True, color=BLUE)
text(296, 193, "Standardized probability differences", 10.4, True)
line(268, 44, 268, 174, DIVIDER, 0.65)

prob_x = axis(65, 251, 60, 70, 90, [70,75,80,85,90], "Probability of weekly exercise (%)")
diff_x = axis(291, 494, 60, -15, 20, [-15,-10,-5,0,5,10,15,20], "Probability difference (percentage points)")
line(diff_x(0), 60, diff_x(0), 172, BORDER, 0.75, [3, 2.1])

for row, y in zip(rows, (145, 96)):
    text(13, y-3, row["parent"], 9.0, True)
    lower = row["below_weekly"]
    upper = row["at_least_weekly"]
    line(prob_x(lower), y, prob_x(upper), y, BORDER, 1.0)
    for value, filled in ((lower, False), (upper, True)):
        dot(prob_x(value), y, filled)
        text(prob_x(value), y+9, f"{value:.1f}%", 8.7, bold=filled, centered=True, color=BLUE if filled else INK)
    low_x, high_x = diff_x(row["lower_ci"]), diff_x(row["upper_ci"])
    line(low_x,y,high_x,y,BLUE,1.0)
    for x in (low_x, high_x):
        line(x,y-2.5,x,y+2.5,BLUE,0.85)
    mid = diff_x(row["difference"])
    dot(mid,y,True)
    estimate = f'{signed(row["difference"])} ({plain(row["lower_ci"])}, {plain(row["upper_ci"])})'
    if row["parent"] == "Mother":
        label_width = pdfmetrics.stringWidth(estimate, "ArialBold", 8.7)
        page.setFillColor(white)
        page.rect(mid-label_width/2-2, y+7, label_width+4, 11, fill=1, stroke=0)
    text(mid,y+10,estimate,8.7,True,True,BLUE)

text(73, 20, "Baseline parental exercise", 8.2, True)
dot(76, 9, False, radius=2.3)
text(83, 6.2, "<1 time/week", 8.2)
dot(156, 9, True, radius=2.3)
text(163, 6.2, "≥1 time/week", 8.2)
text(291, 12.2, "Horizontal bars indicate 95% CI", 8.2, color=GREY)
page.showPage()
page.save()

