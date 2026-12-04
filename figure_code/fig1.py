from pf import *
from matplotlib.patches import ConnectionPatch
from pyproj import Transformer
TR = Transformer.from_crs(32646, 4326, always_xy=True)

def dms(v, ax_):
    d = int(np.floor(v + 1e-9)); m = int(round((v - d) * 60))
    if m == 60: d += 1; m = 0
    h = 'E' if ax_ == 'x' else 'N'
    return f'{d}°{m:02d}′{h}' if m else f'{d}°{h}'

def graticule(ax, lons, lats, fs=6.2, lines=False):
    x0, x1 = ax.get_xlim(); y0, y1 = ax.get_ylim()
    xs = np.linspace(x0, x1, 400); ys = np.linspace(y0, y1, 400)
    lon_b = TR.transform(xs, np.full_like(xs, y0))[0]; lat_l = TR.transform(np.full_like(ys, x0), ys)[1]
    xt = [np.interp(v, lon_b, xs) for v in lons if lon_b.min() < v < lon_b.max()]
    yt = [np.interp(v, lat_l, ys) for v in lats if lat_l.min() < v < lat_l.max()]
    ax.set_xticks(xt); ax.set_xticklabels([dms(v, 'x') for v in lons if lon_b.min() < v < lon_b.max()], fontsize=fs)
    ax.set_yticks(yt); ax.set_yticklabels([dms(v, 'y') for v in lats if lat_l.min() < v < lat_l.max()], fontsize=fs, rotation=90, va='center')
    ax.tick_params(length=2, width=0.4, pad=1.5, color='#606060')
    if lines:
        T2 = Transformer.from_crs(4326, 32646, always_xy=True)
        for v in lons:
            la = np.linspace(20, 27, 50); x, y = T2.transform(np.full_like(la, v), la); ax.plot(x, y, color='#c8c8c8', lw=0.3, zorder=0.2)
        for v in lats:
            lo = np.linspace(87, 93.5, 50); x, y = T2.transform(lo, np.full_like(lo, v)); ax.plot(x, y, color='#c8c8c8', lw=0.3, zorder=0.2)
        ax.set_xlim(x0, x1); ax.set_ylim(y0, y1)

W = 190; gap = 2.5; leg_a = 10; leg_b = 13; vgap = 3
# bottom row
pw = (W - 2 * gap) / 3; ph = pw * ASPECT
# top row: locator + study map
H1 = 104; wa = H1 / ASPECT
bx0, by0, bx1, by1 = bgd.total_bounds; padx = 40000; pady = 15000
lext = [bx0 - padx, bx1 + padx, by0 - pady, by1 + pady]
wl = H1 * (lext[1] - lext[0]) / (lext[3] - lext[2]); cgap = 16
x_l = (W - (wl + cgap + wa)) / 2 + 3
H = H1 + leg_a + vgap + ph + leg_b + 1
fig = plt.figure(figsize=(W * MM, H * MM))
def ax_at(x, ytop, w, h): return fig.add_axes([x / W, (H - ytop - h) / H, w / W, h / H])
loc = ax_at(x_l, 0.5, wl, H1)
a = ax_at(x_l + wl + cgap, 0.5, wa, H1); map_ax(a)
la = ax_at(x_l, 0.5 + H1, wl + cgap + wa, leg_a); la.axis('off')
yb = 0.5 + H1 + leg_a + vgap
b, c, d = [ax_at(k * (pw + gap), yb, pw, ph) for k in range(3)]
lb, lc, ld = [ax_at(k * (pw + gap), yb + ph, pw, leg_b) for k in range(3)]
for x in (b, c, d): map_ax(x)
for x in (lb, lc, ld): x.axis('off')

# ---- locator ----
loc.set_xlim(lext[0], lext[1]); loc.set_ylim(lext[2], lext[3]); loc.set_aspect('equal')
for s in loc.spines.values(): s.set_linewidth(0.4); s.set_color('#808080')
graticule(loc, [88, 89, 90, 91, 92], [21, 22, 23, 24, 25, 26], lines=True)
bgd.plot(ax=loc, color='#e6e6e6', edgecolor='#6f6f6f', linewidth=0.45, zorder=1)
rivers_l = None
cu.plot(ax=loc, color='#2c6fbb', edgecolor='none', zorder=3)
ex = EXT; rb = box(ex[0], ex[2], ex[1], ex[3])
gpd.GeoSeries([rb], crs=32646).plot(ax=loc, facecolor='none', edgecolor='#c0392b', linewidth=0.8, zorder=4)
cx_, cy_ = (ex[0] + ex[1]) / 2, (ex[2] + ex[3]) / 2
loc.annotate('Dhaka', (ex[0], cy_), xytext=(-4, 0), textcoords='offset points', ha='right', va='center', fontsize=7, fontweight='bold',
             path_effects=[mpl.patheffects.withStroke(linewidth=1.6, foreground='white')], zorder=6)
loc.text(0.36, 0.30, 'BANGLADESH', transform=loc.transAxes, fontsize=7.5, ha='center', color='#3a3a3a', zorder=6)
loc.text(0.10, 0.94, 'INDIA', transform=loc.transAxes, fontsize=6.8, ha='center', color='#8a8a8a', zorder=6)
loc.text(0.86, 0.93, 'INDIA', transform=loc.transAxes, fontsize=6.8, ha='center', color='#8a8a8a', zorder=6)
loc.text(0.975, 0.30, 'MYANMAR', transform=loc.transAxes, fontsize=6.8, ha='center', va='center', rotation=90, color='#8a8a8a', zorder=6)
loc.text(0.42, 0.05, 'Bay of Bengal', transform=loc.transAxes, fontsize=6.8, ha='center', color='#5a86b0', style='italic', zorder=6)
loc.add_artist(ScaleBar(1, 'm', location='lower left', length_fraction=0.3, box_alpha=0, color='black', width_fraction=0.01,
               font_properties={'family': 'Times New Roman', 'size': 6.5}, scale_loc='top', border_pad=0.6, sep=1.5, fixed_value=100, fixed_units='km'))

# connectors from red box to the study map
for (px, py), (qx, qy) in [((ex[1], ex[3]), (0, 1)), ((ex[1], ex[2]), (0, 0))]:
    fig.add_artist(ConnectionPatch(xyA=(px, py), coordsA=loc.transData, xyB=(qx, qy), coordsB=a.transAxes,
                                   color='#c0392b', lw=0.5, zorder=10))

# ---- (a) study area ----
base(a)
cols = {'Dhaka North City Corporation': '#d7e6f3', 'Dhaka South City Corporation': '#f6e0cf'}
for n, col in cols.items(): city[city.name == n].plot(ax=a, color=col, edgecolor=EDGE, linewidth=0.45, zorder=2)
canals.plot(ax=a, color=CANAL, linewidth=0.35, zorder=2.5); rivers.plot(ax=a, color=RIVER, linewidth=0.9, zorder=2.5)
PL.plot(ax=a, color='black', markersize=2.5, zorder=7)
for _, r in PL.iterrows():
    a.annotate(r['name'], (r.geometry.x, r.geometry.y), xytext=(0, 3), textcoords='offset points', ha='center', va='bottom',
               fontsize=7, zorder=8, path_effects=[mpl.patheffects.withStroke(linewidth=1.6, foreground='white')])
map_ax(a); graticule(a, [90.30, 90.35, 90.40, 90.45, 90.50, 90.55], [23.70, 23.75, 23.80, 23.85, 23.90])
for s in a.spines.values(): s.set_color('#606060')
scalebar(a, frac=0.25); north(a); panel(a, 'a')
for s in loc.spines.values(): s.set_color('#606060')
leg(la, [Patch(facecolor=cols['Dhaka North City Corporation'], edgecolor=EDGE, linewidth=0.4, label='Dhaka North (DNCC)'),
         Patch(facecolor=cols['Dhaka South City Corporation'], edgecolor=EDGE, linewidth=0.4, label='Dhaka South (DSCC)'),
         Patch(facecolor=GREY_BG, edgecolor='#9a9a9a', linewidth=0.4, linestyle='--', label='2 km routing buffer'),
         Line2D([], [], color=RIVER, lw=1.2, label='River'), Line2D([], [], color=CANAL, lw=0.6, label='Canal')], ncol=5)
la.get_legend().set_bbox_to_anchor((0.5, 0.55)); la.get_legend()._loc = 9

# ---- (b) roads ----
base(b, water=False)
R = roads()
R[~R.major].plot(ax=b, color='#a3a3a3', linewidth=0.13, zorder=2)
R[R.major].plot(ax=b, color='#b2182b', linewidth=0.4, zorder=3)
outline(b, corp=False)
leg(lb, [Line2D([], [], color='#b2182b', lw=1.2, label='Trunk, primary and secondary roads'),
         Line2D([], [], color='#a3a3a3', lw=0.8, label='Other roads'),
         Line2D([], [], color=EDGE, lw=0.8, label='City corporation boundary')], ncol=1)
scalebar(b, frac=0.33); panel(b, 'b')

# ---- (c) facilities ----
base(c); outline(c)
h = hosp
cl = h[h['type'] != 'hospital']; ho = h[(h['type'] == 'hospital') & (~h.emergency)]; he = h[(h['type'] == 'hospital') & (h.emergency)]
cl.plot(ax=c, color='#a3a3a3', markersize=1.4, linewidth=0, zorder=4)
ho.plot(ax=c, color='#2c6fbb', markersize=4.5, edgecolor='white', linewidth=0.2, zorder=5)
he.plot(ax=c, color='#c0392b', marker='^', markersize=8, edgecolor='white', linewidth=0.25, zorder=6)
leg(lc, [Line2D([], [], marker='^', ls='', markerfacecolor='#c0392b', markeredgecolor='white', markersize=5.5, label=f'Hospital with 24-h emergency (n = {len(he)})'),
         Line2D([], [], marker='o', ls='', markerfacecolor='#2c6fbb', markeredgecolor='white', markersize=4.5, label=f'Other hospital (n = {len(ho)})'),
         Line2D([], [], marker='o', ls='', markerfacecolor='#a3a3a3', markeredgecolor='none', markersize=3, label=f'Clinic, sensitivity analysis only (n = {len(cl)})')], ncol=1)
scalebar(c, frac=0.33); panel(c, 'c')

# ---- (d) population ----
base(d)
POP_BRK = [0, 250, 500, 1000, 1500, 2000, 2500, 3000, np.inf]
POP_LAB = ['< 250', '250–500', '500–1,000', '1,000–1,500', '1,500–2,000', '2,000–2,500', '2,500–3,000', '≥ 3,000']
POP_COL = dict(zip(POP_LAB, cmap_list('YlOrBr', 8, 0.05, 0.95)))
hx = hexr.copy(); hx['cls'] = classify(hx['pop'], POP_BRK, POP_LAB)
plot_classes(d, hx, 'cls', POP_COL)
outline(d)
leg(ld, legend_patches(POP_COL), ncol=3, title='Residents per 250 m hexagon', fs=6.5)
scalebar(d, frac=0.33); panel(d, 'd')
for x in [a, b, c, d, loc]: x.set_xlabel(''); x.set_ylabel('')
save(fig, 'Fig1_study_area')
