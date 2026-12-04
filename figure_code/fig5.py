from pf import *
from adjustText import adjust_text
R = roads()
TOP = '#08306b'
FL = '#f4b6a6'
ZX, ZY = (239200, 246400), (2622500, 2628900)     # Demra zoom (S2)

def draw(ax, s, rcol, zoom=False, lw=1.0):
    base(ax)
    sub = R.cx[ZX[0]:ZX[1], ZY[0]:ZY[1]] if zoom else R
    sub[~sub[s]].plot(ax=ax, color='#cfcfcf', linewidth=0.1 * lw * (3 if zoom else 1), zorder=2)
    sub[sub[s]].plot(ax=ax, color=FL, linewidth=0.45 * lw * (1.8 if zoom else 1), zorder=3)
    top = R[R[rcol].notna()].dissolve(rcol).reset_index()
    ways = R[R.way_id.isin(top.way_id.unique())]
    k = 1.6 if zoom else 1.0
    ways.plot(ax=ax, color='white', linewidth=2.0 * k, zorder=4)
    ways.plot(ax=ax, color=TOP, linewidth=0.8 * k, zorder=4.5)
    top.plot(ax=ax, color='white', linewidth=3.2 * k, zorder=4)
    top.plot(ax=ax, color=TOP, linewidth=1.9 * k, zorder=5)
    outline(ax, corp=False); clean(ax)
    if zoom:
        ax.set_xlim(*ZX); ax.set_ylim(*ZY)
        top = top[top.intersects(box(ZX[0], ZY[0], ZX[1], ZY[1]))]
    texts = []
    for _, r in top.iterrows():
        g = r.geometry.intersection(box(ZX[0], ZY[0], ZX[1], ZY[1])) if zoom else r.geometry
        p = g.interpolate(0.5, normalized=True) if g.geom_type == 'LineString' else g.representative_point()
        t = ax.text(p.x, p.y, str(int(r[rcol])), fontsize=7.2 if zoom else 6.8, fontweight='bold', ha='center', va='center', zorder=12,
                    bbox=dict(boxstyle='circle,pad=0.18', fc='white', ec=TOP, lw=0.6))
        t._anchor = (p.x, p.y); texts.append(t)
    adjust_text(texts, x=[t._anchor[0] for t in texts], y=[t._anchor[1] for t in texts], ax=ax, expand=(1.6, 1.8),
                force_text=(0.6, 0.8), force_static=(0.3, 0.4), ensure_inside_axes=True, time_lim=3,
                arrowprops=dict(arrowstyle='-', color=TOP, lw=0.5, shrinkA=0, shrinkB=0))

def make(s, name, zoom):
    W, gap, legh = 190, 3.0, 7.0
    pw = (W - gap) / 2; ph = pw * ASPECT
    zh = pw * (ZY[1] - ZY[0]) / (ZX[1] - ZX[0]) if zoom else 0
    H = ph + legh + (gap + zh if zoom else 0) + 0.5
    fig = plt.figure(figsize=(W * MM, H * MM))
    ax_at = lambda x, ytop, w, h: fig.add_axes([x / W, (H - ytop - h) / H, w / W, h / H])
    A = [ax_at(0, 0.5, pw, ph), ax_at(pw + gap, 0.5, pw, ph)]
    for a in A: map_ax(a)
    caps = ['Ranked by population-hours', 'Ranked by residents reconnected']
    for k, (a, rc) in enumerate(zip(A, [f'rank_ph_{s}', f'rank_rc_{s}'])):
        draw(a, s, rc); panel(a, 'ab'[k]); corner(a, caps[k], fs=7.2)
        if zoom: a.add_patch(Rectangle((ZX[0], ZY[0]), ZX[1] - ZX[0], ZY[1] - ZY[0], fill=False, ec='black', lw=0.7, zorder=15))
    scalebar(A[0], frac=0.3); north(A[0], x=0.92)
    lx = ax_at(0, 0.5 + ph, W, legh); lx.axis('off')
    h = [Line2D([], [], color=TOP, lw=2, label='Top-ten road, flooded section'), Line2D([], [], color=TOP, lw=0.8, label='Top-ten road, dry section'),
         Line2D([], [], color=FL, lw=1.4, label=f'Other flooded road ({s})'), Line2D([], [], color='#cfcfcf', lw=0.8, label='Dry road'),
         Line2D([], [], color=RIVER, lw=1.2, label='River')]
    leg(lx, h, ncol=5)
    if zoom:
        Z = [ax_at(0, 0.5 + ph + legh + gap, pw, zh), ax_at(pw + gap, 0.5 + ph + legh + gap, pw, zh)]
        for k, (z, rc) in enumerate(zip(Z, [f'rank_ph_{s}', f'rank_rc_{s}'])):
            map_ax(z, (ZX[0], ZX[1], ZY[0], ZY[1])); draw(z, s, rc, zoom=True)
            for sp in z.spines.values(): sp.set_color('black'); sp.set_linewidth(0.7)
            panel(z, 'cd'[k]); corner(z, 'Demra, enlarged from ' + '(ab)'[0] + 'ab'[k] + ')', fs=7.2)
            z.add_artist(ScaleBar(1, 'm', location='lower left', length_fraction=0.25, box_alpha=0, color='black', width_fraction=0.012,
                                  font_properties={'family': 'Times New Roman', 'size': 7}, scale_loc='top', border_pad=0.6, sep=1.5,
                                  fixed_value=1, fixed_units='km'))
    save(fig, name)

make('S2', 'Fig5_critical_links_S2', zoom=True)
make('S3', 'FigS2_critical_links_S3', zoom=False)
