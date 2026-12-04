from pf import *
hx = hexr.copy()
hosp_h = hosp[hosp['type'] == 'hospital']
TT_ALL = dict(TT_COL); TT_ALL['Excluded (no road within 500 m)'] = EXCL

def tt_map(ax, col, cut_label=True):
    base(ax)
    v = hx[col].astype(float)
    cls = classify(v.replace(np.inf, np.nan), TT_BRK, TT_LAB)
    cls[np.isinf(v)] = 'Cut off by flooding'
    cls[~hx.has_road.astype(bool)] = 'Excluded (no road within 500 m)'
    g = hx.assign(cls=cls)
    plot_classes(ax, g, 'cls', {**TT_COL, 'Cut off by flooding': CUT, 'Excluded (no road within 500 m)': EXCL})
    outline(ax); clean(ax)

# ---- Fig 2: dry-day travel time ----
fig, M, L = grid_maps(1, 1, 110, leg_mm=17)
ax = M[0][0]; tt_map(ax, 'T_all_S0')
hosp_h.plot(ax=ax, marker='+', color='black', markersize=7, linewidth=0.45, zorder=9)
scalebar(ax); north(ax); clean(ax)
h = legend_patches(TT_ALL) + [Line2D([], [], marker='+', ls='', color='black', markersize=5, label='Hospital')]
leg(L[0][0], h, ncol=3, title='Modeled travel time to the nearest hospital (min)')
save(fig, 'Fig2_baseline_travel_time')

# ---- Fig 3: flooded roads ----
R = roads()
fig, M, L = grid_maps(1, 3, 190, leg_mm=7)
for k, (s, lab) in enumerate([('S1', 'a'), ('S2', 'b'), ('S3', 'c')]):
    ax = M[0][k]; base(ax, water=True)
    R[~R[s]].plot(ax=ax, color='#c9c9c9', linewidth=0.1, zorder=2)
    R[R[s]].plot(ax=ax, color='#c0392b', linewidth=0.55, zorder=3)
    outline(ax, corp=False); clean(ax); panel(ax, lab)
    km = R.loc[R[s], 'len_m'].sum() / 1000
    corner(ax, f'{s}: {km:,.0f} km flooded' if km >= 10 else f'{s}: {km:.1f} km flooded')
    if k == 0:
        scalebar(ax, frac=0.35); north(ax, x=0.9)
        # inset: north-western cluster of S1-flagged segments
        zx, zy = (228300, 230500), (2642700, 2645500)
        ax.add_patch(Rectangle((zx[0], zy[0]), zx[1] - zx[0], zy[1] - zy[0], fill=False, ec='black', lw=0.6, zorder=15))
        ia = ax.inset_axes([0.56, 0.31, 0.41, 0.41 * (zy[1] - zy[0]) / (zx[1] - zx[0]) / ASPECT])
        ia.set_xlim(*zx); ia.set_ylim(*zy); ia.set_aspect('equal'); ia.set_xticks([]); ia.set_yticks([])
        for sp in ia.spines.values(): sp.set_linewidth(0.6); sp.set_color('black')
        ia.set_facecolor(GREY_BG)
        cu.plot(ax=ia, color='white', edgecolor='none', zorder=0.5)
        canals.plot(ax=ia, color=CANAL, linewidth=0.8, zorder=1); rivers.plot(ax=ia, color=RIVER, linewidth=1.6, zorder=1)
        sub = R.cx[zx[0]:zx[1], zy[0]:zy[1]]
        sub[~sub[s]].plot(ax=ia, color='#b5b5b5', linewidth=0.35, zorder=2)
        sub[sub[s]].plot(ax=ia, color='#c0392b', linewidth=1.4, zorder=3)
        cu.boundary.plot(ax=ia, color=EDGE, linewidth=0.8, zorder=4)
        ia.set_xlim(*zx); ia.set_ylim(*zy); clean(ia)
        ia.add_artist(ScaleBar(1, 'm', location='lower left', length_fraction=0.35, box_alpha=0.8, box_color='white', color='black',
                               width_fraction=0.015, font_properties={'family': 'Times New Roman', 'size': 6}, scale_loc='top',
                               border_pad=0.3, sep=1, fixed_value=500, fixed_units='m'))
leg_row(fig, L[0], [Line2D([], [], color='#c0392b', lw=1.3, label='Flooded road segment'), Line2D([], [], color='#c9c9c9', lw=0.8, label='Other road'),
              Line2D([], [], color=RIVER, lw=1.2, label='River'), Line2D([], [], color=EDGE, lw=0.8, label='City boundary')], ncol=4)
save(fig, 'Fig3_flooded_roads')

# ---- Fig 4: extra travel time under closure ----
fig, M, L = grid_maps(1, 3, 190, leg_mm=9)
for k, (s, lab) in enumerate([('S1', 'a'), ('S2', 'b'), ('S3', 'c')]):
    ax = M[0][k]; base(ax)
    v = hx['L_all_' + s].astype(float)
    cls = classify(v, EX_BRK, EX_LAB)
    cls[(v.abs() < 1e-9).values] = 'No change'
    cls[hx['cut_all_' + s].astype(bool)] = 'Cut off by flooding'
    cls[~hx.has_road.astype(bool)] = 'Excluded (no road within 500 m)'
    plot_classes(ax, hx.assign(cls=cls), 'cls', {'No change': '#ffffff', **EX_COL, 'Cut off by flooding': CUT, 'Excluded (no road within 500 m)': EXCL})
    outline(ax); clean(ax); panel(ax, lab)
    corner(ax, s + ', closure')
    if k == 0: scalebar(ax, frac=0.35); north(ax, x=0.9)
leg_row(fig, L[0], legend_patches({'No change': '#ffffff', **EX_COL, 'Cut off by flooding': CUT, 'Excluded (no road within 500 m)': EXCL}), ncol=8,
    title='Extra travel time to the nearest hospital (min)')
save(fig, 'Fig4_extra_travel_time')

# ---- Fig S1: travel time under all scenarios (closure) ----
fig, M, L = grid_maps(1, 4, 190, leg_mm=10)
for k, (s, lab, t) in enumerate([('S0', 'a', 'S0, dry'), ('S1', 'b', 'S1, closure'), ('S2', 'c', 'S2, closure'), ('S3', 'd', 'S3, closure')]):
    ax = M[0][k]; tt_map(ax, 'T_all_' + s); panel(ax, lab)
    corner(ax, t, fs=7.2)
    if k == 0: scalebar(ax, frac=0.4)
leg_row(fig, L[0], legend_patches({**TT_COL, 'Cut off by flooding': CUT, 'Excluded (no road within 500 m)': EXCL}), ncol=9,
    title='Modeled travel time to the nearest hospital (min)', fs=6.5)
save(fig, 'FigS1_travel_time_scenarios')
