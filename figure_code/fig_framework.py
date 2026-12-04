# -*- coding: utf-8 -*-
"""Fig. 1: methodological framework (flowchart)."""
import os
import matplotlib as mpl; mpl.use('Agg')
import matplotlib.pyplot as plt
from matplotlib import font_manager as fm
from matplotlib.patches import FancyBboxPatch
ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..'))
OUT = os.path.join(ROOT, 'outputs', 'figures') + os.sep
os.makedirs(OUT, exist_ok=True)
FONT_DIR = os.path.join(ROOT, 'figure_code', 'fonts')
for f in ['times.ttf', 'timesbd.ttf', 'timesi.ttf', 'timesbi.ttf']:
    fp = os.path.join(FONT_DIR, f)
    if os.path.exists(fp): fm.fontManager.addfont(fp)
mpl.rcParams.update({'font.family': 'serif', 'font.serif': ['Times New Roman', 'Times', 'Liberation Serif', 'DejaVu Serif'],
                     'font.size': 7.2, 'mathtext.fontset': 'custom', 'mathtext.rm': 'Times New Roman', 'mathtext.it': 'Times New Roman:italic'})
MM=1/25.4
fig=plt.figure(figsize=(190*MM,118*MM)); ax=fig.add_axes([0,0,1,1]); ax.set_xlim(0,190); ax.set_ylim(0,118); ax.axis('off')
C={'data':'#e8eef6','proc':'#eef5ea','rout':'#fdf1e2','ana':'#f6e9ef','rob':'#efefef'}
def box(x,y,w,h,title,body,c,bold=True):
    ax.add_patch(FancyBboxPatch((x,y),w,h,boxstyle='round,pad=0,rounding_size=1.2',fc=c,ec='#444',lw=0.6))
    ax.text(x+w/2,y+h-2.0,title,ha='center',va='top',fontweight='bold' if bold else 'normal',fontsize=7.4)
    if body: ax.text(x+w/2,y+h-6.0,body,ha='center',va='top',fontsize=6.6,linespacing=1.25)
def arr(x1,y1,x2,y2):
    ax.annotate('',xy=(x2,y2),xytext=(x1,y1),arrowprops=dict(arrowstyle='-|>',lw=0.7,color='#333',mutation_scale=7,shrinkA=0,shrinkB=0))
def band(y,h,label):
    ax.text(3.2,y+h/2,label,rotation=90,ha='center',va='center',fontsize=7.4,fontweight='bold',color='#333')
    ax.plot([6.2,6.2],[y+1,y+h-1],color='#999',lw=0.6)

band(97,20,'Data')
X0=8; W=(190-X0-2-6*1.6)/7
names=[('OpenStreetMap','roads, waterways'),('Health facilities','HOT export,\nreviewed'),('WorldPop 2026','100 m; scaled to\n2022 census'),('FABDEM V1-2','30 m elevation'),('Sentinel-1 GRD','3 Oct 2025;\nsame-orbit reference'),('News reports','59 locations,\nsix events'),('RWI','73 tiles\n(about 2.4 km)')]
xs=[]
for i,(t,b) in enumerate(names):
    x=X0+i*(W+1.6); xs.append(x+W/2)
    ax.add_patch(FancyBboxPatch((x,99),W,16,boxstyle='round,pad=0,rounding_size=1.2',fc=C['data'],ec='#444',lw=0.6))
    ax.text(x+W/2,113.3,t,ha='center',va='top',fontweight='bold',fontsize=7.0)
    ax.text(x+W/2,108.6,b,ha='center',va='top',fontsize=6.5,linespacing=1.2)
band(73,21,'Model inputs')
r2=[(8,'Routable network','Directed graph, largest strongly\nconnected component; speed by\nroad class; 2 km buffer'),
    (52,'Origins','250 m hexagons; 10.28 million\nresidents; centroid snapped\nto nearest node'),
    (96,'Destinations','275 hospitals, 100 with\n24-hour emergency; 309\nclinics (sensitivity only)'),
    (140,'Flood scenarios','S1 Sentinel-1 detection\nS2 FABDEM low ground or TPI\nS3 200 m around hotspots')]
for x,t,b in r2: box(x,74,40 if x<140 else 42,19,t,b,C['proc'])
arr(xs[0],99,28,93); arr(xs[1],99,116,93); arr(xs[2],99,72,93)
arr(xs[3],99,155,93); arr(xs[4],99,163,93); arr(xs[5],99,171,93)
box(140,64.5,42,7.5,'Slow (25% speed) or closure','',C['proc'],bold=False)
arr(161,74,161,72)
band(48,22,'Routing')
box(8,52,126,15,'Shortest travel time (Dijkstra; one inward search from a virtual sink)','Dry baseline S0 and each scenario variant, to the nearest hospital and the\nnearest emergency hospital, for every origin: $T_i^{S0}$ and $T_i^{s}$',C['rout'])
arr(28,74,28,67); arr(72,74,72,67); arr(116,74,116,67); arr(161,64.5,134,60)
band(24,22,'Analysis')
r4=[(8,'Access loss','$\\Delta T_i^{s}=T_i^{s}-T_i^{S0}$; population-hours\nlost (PH); residents cut off;\nshare beyond 30 min'),
    (68,'Critical links','Restore each flooded way in turn\n(5,403 under S2; 1,448 under S3);\nPH recovered, residents reconnected'),
    (128,'Equity','RWI quintiles; Gini and Lorenz\ncurves; SAR and SEM models\n(73 tiles); paired S2 minus S3')]
for x,t,b in r4: box(x,26,54,19,t,b,C['ana'])
arr(35,52,35,45); arr(95,52,95,45); arr(125,52,145,45)
# RWI line down right edge to Equity
ax.plot([xs[6],187.5,187.5],[99,97,40],color='#333',lw=0.7)
arr(187.5,40,182,40)
band(1,21,'Robustness')
box(8,3,114,18,'Sensitivity and validation','Speeds, residual speed, flood thresholds, TPI rule, crossing exemptions, S3 buffers,\naccess-node rule, 5 km buffer, full directed graph, hospital entrances,\npopulation weights; hotspot comparison; August 2020 river flood check','#efefef')
box(128,3,54,18,'Outputs','Roads for field appraisal; areas\nand wealth groups bearing the\nlargest losses','#ffffff')
arr(35,26,35,21); arr(95,26,95,21); arr(155,26,155,21)
fig.savefig(OUT + 'Fig1_framework.png', dpi=300)
fig.savefig(OUT + 'Fig1_framework.tif', dpi=600, pil_kwargs={'compression': 'tiff_lzw'})
fig.savefig(OUT + 'Fig1_framework.pdf')
print('saved Fig1_framework')
