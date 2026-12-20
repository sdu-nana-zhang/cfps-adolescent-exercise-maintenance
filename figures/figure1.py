import csv
import os
from pathlib import Path

from reportlab.lib.colors import HexColor, white
from reportlab.pdfbase import pdfmetrics
from reportlab.pdfbase.ttfonts import TTFont
from reportlab.pdfgen import canvas

HERE = Path(os.getenv("CFPS_OUT_DIR", "results")) / "figures"
data = {}
with (HERE / "Figure1_data.csv").open(encoding="utf-8-sig", newline="") as file:
    for row in csv.DictReader(file):
        data[row["stage"]] = int(row["n"])

assert data["weekly_followup"] + data["below_weekly_followup"] == data["primary"]
assert data["same_or_higher"] + data["lower_frequency"] == data["weekly_followup"]

fonts = Path(os.environ["FIGURE_FONT_DIR"])
pdfmetrics.registerFont(TTFont("Arial", str(fonts / "arial.ttf")))
pdfmetrics.registerFont(TTFont("ArialBold", str(fonts / "arialbd.ttf")))

INK = HexColor("#22262B")
BLUE = HexColor("#244761")
GREY = HexColor("#58616B")
BORDER = HexColor("#969FA7")
PALE = HexColor("#F0F4F7")
DIVIDER = HexColor("#D8DDE1")
WIDTH, HEIGHT = 510.236, 297.638  # 180 × 105 mm

page = canvas.Canvas(str(HERE / "Figure1_CFPS.pdf"), pagesize=(WIDTH, HEIGHT), pageCompression=1, initialFontName="Arial")
page.setTitle("Figure 1. Participant selection and exercise status at follow-up")
page.setSubject("CFPS 2020–2022 primary analysis")
page.translate(0, -19.842)

def label(x, y, value, size=8.3, bold=False, centered=False, color=INK):
    page.setFont("ArialBold" if bold else "Arial", size)
    page.setFillColor(color)
    (page.drawCentredString if centered else page.drawString)(x, y, value)

def box(x, center_y, width, height, lines, count, detail=None, accent=False, filled=False, exclusion=False):
    page.setFillColor(PALE if filled else white)
    page.setStrokeColor(BLUE if accent else BORDER)
    page.setLineWidth(0.95 if accent else 0.58)
    page.rect(x, center_y - height/2, width, height, stroke=1, fill=1)
    entries = [(line, 8.1 if exclusion else 8.5, False) for line in lines]
    entries.append((count, 9.2 if exclusion else 10, True))
    if detail:
        entries.append((detail, 8.0, False))
    y = center_y + (len(entries)-1)*5.4 - 3.1
    for value, size, bold in entries:
        face = "ArialBold" if bold else "Arial"
        assert pdfmetrics.stringWidth(value, face, size) <= width - 8, value
        label(x + width/2, y, value, size, bold, True, BLUE if accent and bold else INK)
        y -= 10.8

def line(x1, y1, x2, y2, arrow=None, color=GREY):
    page.setStrokeColor(color)
    page.setFillColor(color)
    page.setLineWidth(0.68)
    page.line(x1,y1,x2,y2)
    if arrow:
        path = page.beginPath()
        path.moveTo(x2,y2)
        if arrow == "down":
            path.lineTo(x2-2,y2+4)
            path.lineTo(x2+2,y2+4)
        else:
            path.lineTo(x2-4,y2-2)
            path.lineTo(x2-4,y2+2)
        path.close()
        page.drawPath(path,fill=1,stroke=0)

def count(n):
    return f"n = {n:,}"

def fraction(n, denominator):
    return f"{n}/{denominator} ({100*n/denominator:.1f}%)"

label(12, 298, "A", 11, True, color=BLUE)
label(29, 298, "Participant selection", 10.4, True)
label(287, 298, "B", 11, True, color=BLUE)
label(304, 298, "Exercise status at follow-up", 10.4, True)
line(278, 52, 278, 280, color=DIVIDER)

selection = [
    ("eligible_2020", ["Aged 10–17 years with valid", "exercise frequency data in 2020"]),
    ("weekly_baseline", ["Exercised at least once", "per week at baseline"]),
    ("valid_followup", ["Valid exercise data at", "follow-up in 2022"]),
    ("both_parents", ["Baseline exercise data", "available for both parents"]),
    ("primary", ["Primary analysis sample"]),
]
exclusion_labels = [
    ["Baseline exercise less", "than once per week"],
    ["No valid follow-up", "exercise data"],
    ["Baseline exercise data", "missing for ≥1 parent"],
    ["Incomplete model", "covariates"],
]
ys = [263, 216, 169, 122, 75]
main_x, main_w, main_h = 12, 143, 37
axis_x = main_x + main_w/2
for i in range(len(ys)-1):
    upper, lower = ys[i], ys[i+1]
    line(axis_x, upper-main_h/2, axis_x, lower+main_h/2, "down")
    mid = (upper + lower)/2
    line(axis_x, mid, 169, mid, "right")
    excluded = data[selection[i][0]] - data[selection[i+1][0]]
    box(169, mid, 98, 35, exclusion_labels[i], count(excluded), exclusion=True)
for i, ((key, lines), y) in enumerate(zip(selection,ys)):
    last = i == len(selection)-1
    box(main_x,y,main_w,main_h,lines,count(data[key]),
        detail=f'{data["households"]:,} households' if last else None,
        accent=last,filled=last)

# Group both frequency-change boxes under the 505-person branch.
weekly_x, weekly_w = 288, 140
below_x, below_w = 434, 64
weekly_center = weekly_x + weekly_w/2
below_center = below_x + below_w/2
left_x, right_x, child_w = weekly_x, 361, 67
left_center = left_x + child_w/2
right_center = right_x + child_w/2
start_center = (weekly_center + below_center)/2
start_y, status_y, change_y = 263, 186, 95
status_h, change_h = 43, 56
split_upper, split_lower = 226, 142

line(start_center,start_y-17,start_center,split_upper)
line(weekly_center,split_upper,below_center,split_upper)
for cx in (weekly_center,below_center):
    line(cx,split_upper,cx,status_y+status_h/2,"down")

line(weekly_center,status_y-status_h/2,weekly_center,split_lower)
line(left_center,split_lower,right_center,split_lower)
for cx in (left_center,right_center):
    line(cx,split_lower,cx,change_y+change_h/2,"down")

box(start_center-65,start_y,130,34,["Primary analysis sample"],count(data["primary"]),accent=True,filled=True)
box(weekly_x,status_y,weekly_w,status_h,["At least once per week"],fraction(data["weekly_followup"],data["primary"]))

def split_fraction(n, denominator):
    return f"{n}/{denominator}", f"({100*n/denominator:.1f}%)"

count_text, percent_text = split_fraction(data["below_weekly_followup"],data["primary"])
box(below_x,status_y,below_w,status_h,["Below weekly","threshold"],count_text,detail=percent_text)
count_text, percent_text = split_fraction(data["same_or_higher"],data["weekly_followup"])
box(left_x,change_y,child_w,change_h,["Same or higher","frequency","category"],count_text,detail=percent_text)
count_text, percent_text = split_fraction(data["lower_frequency"],data["weekly_followup"])
box(right_x,change_y,child_w,change_h,["Lower","frequency","category"],count_text,detail=percent_text,accent=True,filled=True)

page.showPage()
page.save()

