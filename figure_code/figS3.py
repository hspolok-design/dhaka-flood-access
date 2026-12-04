from pf import *
hx = hexr[hexr.has_road.astype(bool)].copy()
c = hx.copy(); c['geometry'] = hx.geometry.centroid
inside = gpd.sjoin(c, tiles[['geometry']], how='left', predicate='within')
um_ids = inside[inside.index_right.isna()].index.unique()
um = hx.loc[um_ids]
print(len(um), round(um['pop'].sum()))
fig, M, L = grid_maps(1, 1, 110, leg_mm=9)
ax = M[0][0]; base(ax)
tiles.plot(ax=ax, facecolor='#f6f3ea', edgecolor='#9a9a9a', linewidth=0.35, zorder=2)
um.plot(ax=ax, color='#c0392b', edgecolor='#c0392b', linewidth=0.2, zorder=3)
outline(ax); clean(ax); scalebar(ax); north(ax)
leg(L[0][0], [Patch(facecolor='#f6f3ea', edgecolor='#9a9a9a', linewidth=0.4, label='RWI tile (n = 73)'),
              Patch(facecolor='#c0392b', edgecolor='#c0392b', label=f'Hexagon outside all tiles (n = {len(um)})')], ncol=2)
save(fig, 'FigS3_unmatched_hexagons')
