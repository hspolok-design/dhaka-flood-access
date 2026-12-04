from pf import *
from matplotlib.ticker import PercentFormatter, MultipleLocator
C2 = '#0072B2'; C3 = '#D55E00'

def chart_ax(ax):
    for s in ['top', 'right']: ax.spines[s].set_visible(False)
    for s in ['left', 'bottom']: ax.spines[s].set_linewidth(0.5); ax.spines[s].set_color('black')
    ax.tick_params(width=0.5, length=2.5, direction='out')

# ---------------- Fig 6: concentration of single-road benefit ----------------
fig, axs = plt.subplots(1, 2, figsize=(160 * MM, 64 * MM), sharey=True)
fig.subplots_adjust(left=0.10, right=0.99, bottom=0.27, top=0.86, wspace=0.16)
for ax, s, lab in zip(axs, ['S2', 'S3'], 'ab'):
    c = pd.read_csv(D + f'09_critical_links_{s}.csv')
    chart_ax(ax)
    for col, colr, ls, name in [('ph_recovered', C2, '-', 'Population-hours recovered'), ('pop_reconnected', C3, (0, (4, 1.6)), 'Residents reconnected')]:
        v = np.sort(c[col].values)[::-1]; cs = np.r_[0, np.cumsum(v) / v.sum() * 100]
        ax.plot(np.arange(1, len(cs)), cs[1:], color=colr, ls=ls, lw=1.1, label=name)
        ax.plot([10], [cs[10]], marker='o', ms=3.2, color=colr, mec='white', mew=0.4, zorder=5)
        ax.annotate(f'{cs[10]:.0f}%', (10, cs[10]), xytext=(-5, 0), textcoords='offset points',
                    fontsize=7, color=colr, va='center', ha='right', bbox=dict(boxstyle='square,pad=0.05', fc='white', ec='none'))
    ax.axvline(10, color='#9a9a9a', lw=0.5, ls=':', zorder=0)
    ax.set_xscale('log'); ax.set_xlim(1, 1000); ax.set_ylim(0, 102)
    ax.set_xticks([1, 10, 100, 1000]); ax.set_xticklabels(['1', '10', '100', '1,000'])
    ax.text(0.98, 0.13, f'{len(c):,} flooded ways', transform=ax.transAxes, fontsize=7, ha='right', va='bottom', color='#555555')
    ax.yaxis.set_major_formatter(PercentFormatter(decimals=0))
    ax.set_xlabel('Flooded ways restored one at a time,\nranked by individual gain (log scale)')
    ax.text(-0.04 if lab == 'b' else -0.16, 1.16, f'({lab})', transform=ax.transAxes, fontsize=10, fontweight='bold', va='top', ha='left')
    ax.text(0.98, 0.04, s + ', closure', transform=ax.transAxes, fontsize=7.5, ha='right', va='bottom')
    ax.text(10, 2, ' Top ten', fontsize=6.8, color='#6a6a6a', ha='left', va='bottom')
axs[0].set_ylabel('Cumulative share of the summed\nsingle-road gain of all flooded ways')
h, l = axs[0].get_legend_handles_labels()
fig.legend(h, l, loc='lower center', ncol=2, fontsize=7.5, handlelength=2.6, bbox_to_anchor=(0.53, 0.0))
save(fig, 'Fig6_benefit_concentration')

# ---------------- Fig 7: RWI and tile-level loss ----------------
RWI_BRK = [-np.inf, 0.75, 1.0, 1.25, 1.5, np.inf]; RWI_LAB = ['< 0.75', '0.75–1.00', '1.00–1.25', '1.25–1.50', '≥ 1.50']
RWI_COL = dict(zip(RWI_LAB, cmap_list('YlGn', 5, 0.12, 0.92)))
XM_BRK = [0, 0.25, 0.5, 1, 2, 4, np.inf]; XM_LAB = ['< 0.25', '0.25–0.5', '0.5–1', '1–2', '2–4', '≥ 4']
XM_COL = dict(zip(XM_LAB, ['#fbf6ee'] + cmap_list('OrRd', 5, 0.3, 0.95)))
CO_BRK = [0, 1, 5, 10, 25, 50, 100.0001]; CO_LAB = ['< 1', '1–5', '5–10', '10–25', '25–50', '≥ 50']
CO_COL = dict(zip(CO_LAB, ['#f7f7f7'] + cmap_list('Greys', 5, 0.25, 0.95)))

W, gap = 190, 3.0
pw = (W - 2 * gap) / 3; ph = pw * ASPECT; H = 2 * ph + gap + 0.5
fig = plt.figure(figsize=(W * MM, H * MM))
def pax(r, c):
    ax = fig.add_axes([c * (pw + gap) / W, (H - 0.5 - (r + 1) * ph - r * gap) / H, pw / W, ph / H]); map_ax(ax); return ax
def tile_map(ax, col, brk, labs, cols, scale=1.0, lab='', txt=''):
    base(ax, water=False)
    t = tiles.assign(cls=classify(tiles[col] * scale, brk, labs))
    for k, cc in cols.items():
        sub = t[t.cls == k]
        if len(sub): sub.plot(ax=ax, color=cc, edgecolor='white', linewidth=0.35, zorder=2)
    rivers.plot(ax=ax, color=RIVER, linewidth=0.7, zorder=3)
    outline(ax, corp=False); clean(ax); panel(ax, lab); corner(ax, txt, fs=7.2)
tile_map(pax(0, 0), 'rwi', RWI_BRK, RWI_LAB, RWI_COL, lab='a', txt='Relative Wealth Index')
tile_map(pax(0, 1), 'L_S2_slow', XM_BRK, XM_LAB, XM_COL, lab='b', txt='S2$_{\\mathrm{slow}}$: mean extra time')
tile_map(pax(0, 2), 'cut_S2', CO_BRK, CO_LAB, CO_COL, 100, lab='c', txt='S2 closure: residents cut off')
tile_map(pax(1, 1), 'L_S3_slow', XM_BRK, XM_LAB, XM_COL, lab='d', txt='S3$_{\\mathrm{slow}}$: mean extra time')
a5 = pax(1, 2); tile_map(a5, 'cut_S3', CO_BRK, CO_LAB, CO_COL, 100, lab='e', txt='S3 closure: residents cut off')
scalebar(a5, frac=0.3); north(a5, x=0.92)
lx = fig.add_axes([0, (H - 0.5 - 2 * ph - gap) / H, pw / W, ph / H]); lx.axis('off')
kw = dict(loc='upper left', ncol=1, fontsize=7.2, title_fontsize=7.6, handlelength=1.6, handleheight=1.0, labelspacing=0.3, borderaxespad=0.2)
for y, cols, ttl in [(0.98, RWI_COL, 'Relative Wealth Index (a)'), (0.665, XM_COL, 'Mean extra travel time, min (b, d)'), (0.335, CO_COL, 'Residents cut off, % (c, e)')]:
    l = lx.legend(handles=legend_patches(cols), title=ttl, bbox_to_anchor=(0.12, y), **kw); l._legend_box.align = 'left'; lx.add_artist(l)
save(fig, 'Fig7_wealth_and_loss')

# ---------------- Fig 8: Lorenz curves and loss concentration ----------------
def lorenz(t, w):
    o = np.argsort(t); t = t[o]; w = w[o]
    x = np.r_[0, np.cumsum(w) / w.sum()]; y = np.r_[0, np.cumsum(t * w) / np.sum(t * w)]
    return x, y, 1 - np.sum((x[1:] - x[:-1]) * (y[1:] + y[:-1]))
fig, axs = plt.subplots(1, 2, figsize=(160 * MM, 80 * MM))
fig.subplots_adjust(left=0.08, right=0.99, bottom=0.14, top=0.93, wspace=0.28)
ax = axs[0]; chart_ax(ax)
h = hexr[hexr.has_road.astype(bool)]
ax.plot([0, 1], [0, 1], color='#9a9a9a', lw=0.6, ls=':')
for s, colr, ls, name in [('S0', 'black', '-', 'S0, dry'), ('S2_slow', C2, '-', 'S2$_{\\mathrm{slow}}$'), ('S2', C2, (0, (4, 1.6)), 'S2 closure'),
                          ('S3_slow', C3, '-', 'S3$_{\\mathrm{slow}}$'), ('S3', C3, (0, (4, 1.6)), 'S3 closure')]:
    t = h['T_all_' + s].astype(float).values; w = h['pop'].values; k = np.isfinite(t)
    x, y, g = lorenz(t[k], w[k]); ax.plot(x, y, color=colr, ls=ls, lw=1.0, label=f'{name} (Gini {g:.2f})')
ax.set_xlim(0, 1); ax.set_ylim(0, 1); ax.set_aspect('equal')
ax.xaxis.set_major_formatter(PercentFormatter(1, decimals=0)); ax.yaxis.set_major_formatter(PercentFormatter(1, decimals=0))
ax.set_xlabel('Cumulative share of residents,\nranked by travel time (shortest first)'); ax.set_ylabel('Cumulative share of travel time')
ax.legend(loc='upper left', fontsize=7, handlelength=2.4, bbox_to_anchor=(0.02, 0.92))
ax.text(-0.17, 1.07, '(a)', transform=ax.transAxes, fontsize=10, fontweight='bold', va='top')
ax = axs[1]; chart_ax(ax)
lc = pd.read_csv(D + '13J_loss_concentration.csv')
ax.plot([0, 1], [0, 1], color='#9a9a9a', lw=0.6, ls=':')
for s, colr, name in [('S2_slow', C2, 'S2$_{\\mathrm{slow}}$'), ('S3_slow', C3, 'S3$_{\\mathrm{slow}}$')]:
    d = lc[lc.scenario == s].sort_values('pop_share'); ax.plot(d.pop_share, d.loss_share, color=colr, lw=1.1, label=name)
    y10 = np.interp(0.10, d.pop_share, d.loss_share)
    ax.plot([0.10], [y10], marker='o', ms=3.2, color=colr, mec='white', mew=0.4, zorder=5)
    ax.annotate(f'{y10 * 100:.0f}%', (0.10, y10), xytext=(5, -7 if s == 'S2_slow' else 4), textcoords='offset points', fontsize=7, color=colr)
ax.axvline(0.10, color='#9a9a9a', lw=0.5, ls=':', zorder=0)
ax.set_xlim(0, 1); ax.set_ylim(0, 1.02); ax.set_aspect('equal', adjustable='box')
ax.xaxis.set_major_formatter(PercentFormatter(1, decimals=0)); ax.yaxis.set_major_formatter(PercentFormatter(1, decimals=0))
ax.set_xlabel('Cumulative share of residents,\nranked by extra time (largest first)'); ax.set_ylabel('Cumulative share of extra travel time')
ax.legend(loc='lower right', fontsize=7, handlelength=2.4)
ax.text(-0.17, 1.07, '(b)', transform=ax.transAxes, fontsize=10, fontweight='bold', va='top')
save(fig, 'Fig8_inequality')
