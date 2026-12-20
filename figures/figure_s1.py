import csv
import os
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

out=Path(os.getenv('CFPS_OUT_DIR','results'))
with (out/'T26_IPW_balance.csv').open(encoding='utf-8-sig',newline='') as handle:
    bal=list(csv.DictReader(handle))
labels={'age_z':'Age (standardized)','male':'Boy','urban':'Urban residence','wording20':'Baseline PE prompt','y20_high':'Baseline exercise ≥3/week','income_z':'Income (standardized)','parent_college':'≥1 parent college or above','cesd_z':'CES-D 8 (standardized)','support_z':'Family support (standardized)','father_weekly20':'Paternal weekly exercise','mother_weekly20':'Maternal weekly exercise','age14_17':'Age 14–17 years','freq20_factor每周3-4次':'Frequency 3–4/week','freq20_factor每周5次及以上':'Frequency ≥5/week','freq20_factor每天1次':'Frequency once/day','freq20_factor每天2次及以上':'Frequency ≥2/day'}
img=Image.new('RGB',(1800,1300),'white');draw=ImageDraw.Draw(img)
fonts=Path(os.environ['FIGURE_FONT_DIR'])
fnt=fonts/'arial.ttf';bfont=fonts/'arialbd.ttf'
font=lambda size,b=False: ImageFont.truetype(str(bfont if b else fnt),size)
ink='#22262B';blue='#244761';grey='#68737c'
x0,x1=715,1715;y0,y1=105,1100
lim=.11
draw.line((x0,y1,x1,y1),fill=ink,width=3)
for t in [0,.02,.04,.06,.08,.10]:
 x=x0+(x1-x0)*t/lim;draw.line((x,y1,x,y1+12),fill=ink,width=2);draw.text((x,y1+18),f'{t:.2f}',font=font(25),fill=ink,anchor='mt')
 if t>0:draw.line((x,y0,x,y1),fill='#E8ECEF' if t<.1 else '#969FA7',width=2)
for i,b in enumerate(bal):
 y=y0+25+i*65
 draw.text((x0-25,y),labels[b['变量']],font=font(29),fill=ink,anchor='rm')
 a=x0+(x1-x0)*float(b['加权前绝对SMD'])/lim;c=x0+(x1-x0)*float(b['加权后绝对SMD'])/lim
 draw.line((a,y,c,y),fill='#9AA7AF',width=3)
 draw.ellipse((a-10,y-10,a+10,y+10),outline=grey,fill='white',width=4)
 draw.rectangle((c-9,y-9,c+9,y+9),fill=blue)
draw.text(((x0+x1)/2,y1+62),'Absolute standardized mean difference',font=font(29),fill=ink,anchor='mt')
draw.ellipse((790,1210,810,1230),outline=grey,width=4);draw.text((825,1220),'Before weighting',font=font(27),fill=ink,anchor='lm')
draw.rectangle((1240,1210,1260,1230),fill=blue);draw.text((1275,1220),'After weighting',font=font(27),fill=ink,anchor='lm')
figure=out/'figures'/'Figure_S1.png';img.save(figure,dpi=(300,300))
