# -*- coding: utf-8 -*-
"""Publication figures, Dhaka hospital access under flooding. Times New Roman, journal widths."""
import os, numpy as np, pandas as pd, geopandas as gpd
import matplotlib as mpl
import matplotlib.patheffects
mpl.use('Agg')
import matplotlib.pyplot as plt
from matplotlib import font_manager as fm
from matplotlib.patches import Patch, Rectangle, FancyArrow
from matplotlib.lines import Line2D
from matplotlib_scalebar.scalebar import ScaleBar
from shapely.geometry import box

# Paths relative to the repository root (run from figure_code/ or the root).
ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..'))
D = os.path.join(ROOT, 'outputs', 'figure_data') + os.sep
OUT = os.path.join(ROOT, 'outputs', 'figures') + os.sep
os.makedirs(OUT, exist_ok=True)
# Times New Roman is not redistributed. Put times*.ttf in figure_code/fonts/ if the
# font is not installed system-wide; otherwise matplotlib falls back to a serif font.
FONT_DIR = os.path.join(ROOT, 'figure_code', 'fonts')
for f in ['times.ttf', 'timesbd.ttf', 'timesi.ttf', 'timesbi.ttf']:
    fp = os.path.join(FONT_DIR, f)
    if os.path.exists(fp):
        fm.fontManager.addfont(fp)
mpl.rcParams.update({
    'font.family': 'serif', 'font.serif': ['Times New Roman', 'Times', 'Liberation Serif', 'DejaVu Serif'], 'font.size': 8, 'axes.titlesize': 9, 'axes.labelsize': 8.5,
    'legend.fontsize': 7.5, 'legend.title_fontsize': 8, 'xtick.labelsize': 7.5, 'ytick.labelsize': 7.5,
    'pdf.fonttype': 42, 'ps.fonttype': 42, 'axes.linewidth': 0.5, 'legend.frameon': False,
    'mathtext.fontset': 'custom', 'mathtext.rm': 'Times New Roman', 'mathtext.it': 'Times New Roman:italic'})
MM = 1 / 25.4
W2 = 190 * MM       # two-column width
W1 = 90 * MM        # one-column width

# ---------------- data ----------------
city = gpd.read_file(D + 'city.gpkg')
sa = gpd.read_file(D + 'study_area.gpkg')
cu = city.dissolve()
hexr = gpd.read_file(D + 'hex_results.gpkg')
hosp = gpd.read_file(D + 'hospitals.gpkg')
ww = gpd.read_file(D + 'waterways.gpkg')
rivers = ww[ww.waterway == 'river']; canals = ww[ww.waterway.isin(['canal', 'stream'])]
tiles = gpd.read_file(D + 'rwi_tiles.gpkg')
bgd = gpd.read_file(D + 'bangladesh.gpkg')
_roads = None
def roads():
    global _roads
    if _roads is None:
        _roads = gpd.read_file(D + 'roads.gpkg')
        _roads['major'] = _roads.highway.isin(['motorway', 'motorway_link', 'trunk', 'trunk_link', 'primary', 'primary_link', 'secondary', 'secondary_link'])
    return _roads

B = sa.total_bounds
PAD = 300
EXT = (B[0] - PAD, B[2] + PAD, B[1] - PAD, B[3] + PAD)
ASPECT = (EXT[3] - EXT[2]) / (EXT[1] - EXT[0])

# ---------------- colours ----------------
GREY_BG = '#efefef'      # buffer land
EXCL = '#d4d4d4'         # excluded hexagons
CUT = '#1a1a1a'          # cut off
RIVER = '#7fb2d9'; CANAL = '#a9cbe5'
EDGE = '#3a3a3a'

# ---------------- helpers ----------------
def map_ax(ax, extent=EXT):
    ax.set_xlim(extent[0], extent[1]); ax.set_ylim(extent[2], extent[3]); ax.set_aspect('equal')
    ax.set_xticks([]); ax.set_yticks([])
    for s in ax.spines.values(): s.set_linewidth(0.4); s.set_color('#808080')

def base(ax, water=True, buffer=True):
    if buffer: sa.plot(ax=ax, color=GREY_BG, edgecolor='#9a9a9a', linewidth=0.4, linestyle=(0, (3, 2)), zorder=0)
    cu.plot(ax=ax, color='white', edgecolor='none', zorder=0.5)
    if water:
        canals.plot(ax=ax, color=CANAL, linewidth=0.35, zorder=1)
        rivers.plot(ax=ax, color=RIVER, linewidth=0.9, zorder=1)

def outline(ax, corp=True, lw=0.6):
    if corp: city.boundary.plot(ax=ax, color=EDGE, linewidth=lw * 0.6, zorder=6)
    cu.boundary.plot(ax=ax, color=EDGE, linewidth=lw, zorder=6)

def scalebar(ax, loc='lower left', frac=0.28):
    ax.add_artist(ScaleBar(1, 'm', location=loc, length_fraction=frac, box_alpha=0, color='black', width_fraction=0.012,
                           font_properties={'family': 'Times New Roman', 'size': 7}, scale_loc='top', border_pad=0.6, sep=1.5,
                           fixed_value=5, fixed_units='km'))

def north(ax, x=0.93, y=0.86, size=0.07):
    ax.annotate('', xy=(x, y + size), xytext=(x, y), xycoords='axes fraction',
                arrowprops=dict(arrowstyle='-|>,head_width=0.25,head_length=0.5', lw=0.8, color='black'))
    ax.text(x, y + size + 0.015, 'N', transform=ax.transAxes, ha='center', va='bottom', fontsize=8, fontweight='bold')

def panel(ax, lab, x=0.02, y=0.98):
    ax.text(x, y, f'({lab})', transform=ax.transAxes, ha='left', va='top', fontsize=10, fontweight='bold', zorder=20)

def classify(v, breaks, labels):
    c = pd.cut(v, breaks, right=False, labels=labels, include_lowest=True)
    return c.astype(object)

def plot_classes(ax, gdf, col, colors, zorder=2):
    for lab, colr in colors.items():
        sub = gdf[gdf[col] == lab]
        if len(sub): sub.plot(ax=ax, color=colr, edgecolor=colr, linewidth=0.15, zorder=zorder)

def legend_patches(colors, title=None):
    return [Patch(facecolor=c, edgecolor='#8a8a8a', linewidth=0.3, label=l) for l, c in colors.items()]

def save(fig, name):
    fig.patch.set_facecolor('white')
    fig.savefig(OUT + name + '.pdf', bbox_inches='tight', pad_inches=0.02)
    fig.savefig(OUT + name + '.tif', dpi=600, bbox_inches='tight', pad_inches=0.02, pil_kwargs={'compression': 'tiff_lzw'})
    fig.savefig(OUT + name + '.png', dpi=300, bbox_inches='tight', pad_inches=0.02)
    plt.close(fig); print('saved', name)

def cmap_list(name, n, lo=0.08, hi=0.95):
    cm = plt.get_cmap(name); return [mpl.colors.to_hex(cm(x)) for x in np.linspace(lo, hi, n)]

# travel time classes
TT_BRK = [0, 5, 10, 15, 20, 30, 45, np.inf]
TT_LAB = ['< 5', '5–10', '10–15', '15–20', '20–30', '30–45', '≥ 45']
TT_COL = dict(zip(TT_LAB, cmap_list('YlGnBu', 7, 0.08, 1.0)))
# extra time classes
EX_BRK = [-np.inf, 0.5, 2, 5, 10, np.inf]
EX_LAB = ['> 0 to 0.5', '0.5–2', '2–5', '5–10', '≥ 10']
EX_COL = dict(zip(EX_LAB, cmap_list('OrRd', 5, 0.12, 0.95)))

PLACES = pd.DataFrame(dict(
    name=["Uttara", "Uttar Khan", "Mirpur", "Gulshan", "Badda", "Beraid", "Dhanmondi", "Old Dhaka", "Jatrabari", "Matuail", "Demra", "Sarulia"],
    lon=[90.398, 90.447, 90.366, 90.414, 90.428, 90.512, 90.375, 90.405, 90.434, 90.463, 90.494, 90.516],
    lat=[23.874, 23.880, 23.806, 23.792, 23.778, 23.786, 23.746, 23.712, 23.710, 23.702, 23.722, 23.712]))
PL = gpd.GeoDataFrame(PLACES, geometry=gpd.points_from_xy(PLACES.lon, PLACES.lat), crs=4326).to_crs(32646)

def grid_maps(nr, nc, width_mm, leg_mm=10, gap_mm=2.5, top_mm=0.5, ext=None):
    """Map panels with a legend strip under each row. Returns fig, map axes [r][c], legend axes [r][c]."""
    e = ext or EXT
    asp = (e[3] - e[2]) / (e[1] - e[0])
    pw = (width_mm - gap_mm * (nc - 1)) / nc
    ph = pw * asp
    H = nr * (ph + leg_mm) + (nr - 1) * gap_mm + top_mm
    fig = plt.figure(figsize=(width_mm * MM, H * MM))
    maps = []; legs = []
    for r in range(nr):
        rm = []; rl = []
        y_top = H - top_mm - r * (ph + leg_mm + gap_mm)
        for c in range(nc):
            x = c * (pw + gap_mm)
            ax = fig.add_axes([x / width_mm, (y_top - ph) / H, pw / width_mm, ph / H])
            lx = fig.add_axes([x / width_mm, (y_top - ph - leg_mm) / H, pw / width_mm, leg_mm / H]); lx.axis('off')
            map_ax(ax, e); rm.append(ax); rl.append(lx)
        maps.append(rm); legs.append(rl)
    return fig, maps, legs

def leg(lx, handles, ncol=2, title=None, fs=6.8, **kw):
    l = lx.legend(handles=handles, loc='upper center', ncol=ncol, fontsize=fs, title=title, title_fontsize=fs + 0.3,
                  handlelength=1.3, handleheight=0.8, columnspacing=1.0, handletextpad=0.4, borderaxespad=0.1, **kw)
    if title: l._legend_box.align = 'center'
    return l

def clean(ax):
    ax.set_xlabel(''); ax.set_ylabel('')

def leg_row(fig, lrow, handles, ncol=4, title=None, fs=6.8, **kw):
    """Legend centred across the full width spanned by a row of legend strips."""
    b0 = lrow[0].get_position(); b1 = lrow[-1].get_position()
    for a in lrow: a.remove()
    lx = fig.add_axes([b0.x0, b0.y0, b1.x1 - b0.x0, b0.height]); lx.axis('off')
    return leg(lx, handles, ncol=ncol, title=title, fs=fs, **kw)

def corner(ax, s, x=0.97, y=0.03, ha='right', va='bottom', fs=7.5):
    ax.text(x, y, s, transform=ax.transAxes, ha=ha, va=va, fontsize=fs, zorder=21,
            bbox=dict(boxstyle='square,pad=0.15', fc='white', ec='none', alpha=0.85))
