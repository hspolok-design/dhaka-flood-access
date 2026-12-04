// =====================================================================
// gee_flood_depth_check.js  —  বাস্তব বন্যার পানি কত উঁচু/গভীর ছিল, আর
//                              S2 নিয়ম সেটার সাথে মেলে কি না
// ---------------------------------------------------------------------
// কোথায় চালাবেন: https://code.earthengine.google.com  (browser-এ)
//
// কী করে:
//   1. একটা বড় নদী-বন্যার সময়ের (default: জুলাই-আগস্ট 2020, যখন ডেমরায়
//      বালু নদী বিপদসীমা ছাড়িয়েছিল) Sentinel-1 ছবি থেকে পানি বের করে।
//   2. পানির কিনারার FABDEM উচ্চতা থেকে পানির উপরিতল (water surface
//      elevation, WSE) অনুমান করে (FwDET পদ্ধতি; Cohen et al., 2018)।
//   3. গভীরতা = WSE - মাটির উচ্চতা।
//   4. প্রতিটা রাস্তার বিন্দুতে: বাস্তবে ডুবেছিল কি না, কত গভীর, WSE কত
//      — CSV হিসেবে Google Drive-এ পাঠায়। তারপর 11b_flood_depth_check.R।
//
// আপনাকে যা করতে হবে:
//   1. আগে R-এ 11a_export_roads_for_gee.R চালিয়ে road_points_gee.csv বানান,
//      GEE-তে Assets > NEW > CSV দিয়ে upload করুন (X = longitude,
//      Y = latitude)। নিচে ROADS_ASSET-এ সেই asset-এর path দিন।
//   2. STEP = 'list' রেখে Run। Console-এ বন্যার সময়ের ছবির তারিখ দেখাবে।
//      FFWC bulletin-এ ডেমরা (বালু), মিরপুর (তুরাগ), টঙ্গী খালের পানির
//      সর্বোচ্চ দিনের সবচেয়ে কাছের তারিখ বাছুন, FLOOD_START/END-এ বসান।
//   3. STEP = 'map' করে Run। নীল = বন্যার পানি, লাল-হলুদ = গভীরতা।
//      Inspector দিয়ে কয়েকটা জায়গায় ক্লিক করে দেখুন যুক্তিসঙ্গত কি না।
//   4. STEP = 'export' করে Run, Tasks tab-এ RUN চাপুন।
//      Drive-এ gee_road_flood_depth.csv আসবে। নামিয়ে data/raw/-এ রাখুন।
//
// সতর্কতা: ঘন বাড়িঘরের মাঝে SAR পানি প্রায়ই দেখে না। তাই এই তুলনা মূলত
// শহরের প্রান্তের খোলা এলাকার জন্য নির্ভরযোগ্য, ঘন core-এর জন্য নয়।
// =====================================================================

var STEP = 'list';          // 'list' -> 'map' -> 'export'

// Study area: [west, south, east, north]  (gee_sentinel1_flood.js-এর মতোই)
var REGION = ee.Geometry.Rectangle([90.309, 23.651, 90.532, 23.919]);

// R থেকে upload করা রাস্তার বিন্দু (11a_export_roads_for_gee.R)
var ROADS_ASSET = 'projects/YOUR-CLOUD-PROJECT/assets/road_points_gee';

// বন্যার সময় (end দিনটা বাদ যায়)। 2020-এ ঢাকার চারপাশের নদী
// জুলাইয়ের শেষ থেকে আগস্টের শুরু পর্যন্ত বিপদসীমার কাছে/উপরে ছিল।
var LIST_START  = '2020-07-10';
var LIST_END    = '2020-08-31';
var FLOOD_START = '2020-07-25';
var FLOOD_END   = '2020-08-10';

// শুকনো reference: একই বছরের শুষ্ক মৌসুম
var DRY_START = '2020-01-01';
var DRY_END   = '2020-03-31';

// S1-এর মতো একই threshold
var WATER_DB   = -18;
var CHANGE_DB  = -3;
var MIN_PIXELS = 8;

// পানির উপরিতল অনুমানের জন্য কিনারার কত দূর পর্যন্ত দেখা হবে (30 m pixel)
var WSE_RADIUS_PX = 17;      // ~500 m
var PAPER_THRESHOLD_M = 3.47;  // S2: সবচেয়ে নিচু 15% রাস্তা

// ---------------------------------------------------------------------
var s1 = ee.ImageCollection('COPERNICUS/S1_GRD')
  .filterBounds(REGION)
  .filter(ee.Filter.eq('instrumentMode', 'IW'))
  .filter(ee.Filter.listContains('transmitterReceiverPolarisation', 'VV'))
  .select('VV');

if (STEP === 'list') {
  var info = s1.filterDate(LIST_START, LIST_END).map(function (im) {
    return ee.Feature(null, {
      date: im.date().format('YYYY-MM-dd HH:mm'),
      pass: im.get('orbitProperties_pass'),
      platform: im.get('platform_number')
    });
  });
  print('Sentinel-1 images (UTC):', info.aggregate_array('date'), info.aggregate_array('pass'));
  print('Dry-season images:', s1.filterDate(DRY_START, DRY_END).size());
}

// ---- 1. পানি (10 m), তারপর 30 m-এ ----------------------------------
var smooth = function (im) { return im.focal_median(50, 'circle', 'meters'); };
// [Revision 2, Dec 2026] flood image (6 Aug 2020) ascending, relative orbit 114;
// dry reference একই orbit থেকে (আগে descending 150-ও মিশে ছিল)
var s1o = s1.filter(ee.Filter.eq('relativeOrbitNumber_start', 114))
            .filter(ee.Filter.eq('orbitProperties_pass', 'ASCENDING'));
var floodImg = smooth(s1o.filterDate(FLOOD_START, FLOOD_END).min()).clip(REGION);
var dryImg   = smooth(s1o.filterDate(DRY_START, DRY_END).median()).clip(REGION);

var permanent = ee.Image('JRC/GSW1_4/GlobalSurfaceWater').select('occurrence')
  .gt(50).unmask(0);

var flood10 = floodImg.lt(WATER_DB)
  .and(floodImg.subtract(dryImg).lt(CHANGE_DB))
  .and(permanent.not());
var big = flood10.selfMask().connectedPixelCount(MIN_PIXELS + 1, true).gte(MIN_PIXELS);
flood10 = flood10.updateMask(big).unmask(0);

var UTM = 'EPSG:32646';
var flood30 = flood10.reduceResolution({reducer: ee.Reducer.mean(), maxPixels: 64})
  .reproject({crs: UTM, scale: 30}).gte(0.5).rename('obs_flood');
var perm30 = permanent.reproject({crs: UTM, scale: 30});

// ---- 2. FABDEM আর TPI (R-এর 06-এর মতো 11 x 11 cell window) ---------
var dem = ee.ImageCollection('projects/sat-io/open-datasets/FABDEM')
  .filterBounds(REGION).mosaic()
  .reproject({crs: UTM, scale: 30}).rename('elev_gee');
var tpi = dem.subtract(dem.focal_mean({radius: 5, kernelType: 'square', units: 'pixels'}))
  .rename('tpi_gee');

// ---- 3. পানির উপরিতল (WSE) আর গভীরতা ------------------------------
// কিনারা = পানির ঠিক পাশের শুকনো (নদী নয় এমন) pixel। তাদের উচ্চতাই
// মোটামুটি পানির উপরিতল। আশেপাশের কিনারার median দিয়ে প্রতিটা pixel-এর WSE।
var ring = flood30.not().and(perm30.not())
  .and(flood30.focal_max({radius: 1, kernelType: 'square', units: 'pixels'}));
var ringElev = dem.updateMask(ring);
var wse = ringElev.reduceNeighborhood({
  reducer: ee.Reducer.median(),
  kernel: ee.Kernel.circle(WSE_RADIUS_PX, 'pixels'),
  skipMasked: false
}).rename('wse_m');
var depth = wse.subtract(dem).max(0).updateMask(flood30).rename('depth_m');

// ---- 4. Map আর শহরব্যাপী সারাংশ -----------------------------------
if (STEP === 'map' || STEP === 'export') {
  Map.centerObject(REGION, 12);
  Map.addLayer(dem, {min: 0, max: 15, palette: ['08306b', '4292c6', 'c7e9c0', 'fee391', '993404']}, 'FABDEM (m)', false);
  Map.addLayer(dem.lte(PAPER_THRESHOLD_M).selfMask(), {palette: ['ff00ff']}, 'Below 3.47 m (S2 elevation rule)', false);
  Map.addLayer(tpi.lte(-1).selfMask(), {palette: ['800080']}, 'TPI <= -1 m (S2 depression rule)', false);
  Map.addLayer(floodImg, {min: -25, max: 0}, 'Flood-period VV', false);
  Map.addLayer(flood30.selfMask(), {palette: ['00BFFF']}, 'Observed flood water');
  Map.addLayer(depth, {min: 0, max: 2, palette: ['ffffb2', 'fd8d3c', 'bd0026']}, 'Estimated depth (m)');

  var stats = ee.Image.cat(dem.updateMask(flood30), depth, wse.updateMask(flood30))
    .reduceRegion({
      reducer: ee.Reducer.percentile([10, 25, 50, 75, 90]).combine(ee.Reducer.mean(), '', true),
      geometry: REGION, scale: 30, maxPixels: 1e10, tileScale: 4
    });
  print('Flooded land: ground elevation, depth and water surface (m)', stats);
  var areaKm2 = flood30.multiply(ee.Image.pixelArea()).reduceRegion({
    reducer: ee.Reducer.sum(), geometry: REGION, scale: 30, maxPixels: 1e10
  });
  print('Observed flooded area (km2):', ee.Number(areaKm2.get('obs_flood')).divide(1e6));
}

// ---- 5. রাস্তার বিন্দুতে মান বের করে Drive-এ ------------------------
if (STEP === 'export') {
  var roads = ee.FeatureCollection(ROADS_ASSET);
  var stack = ee.Image.cat(
    flood30.unmask(0),
    depth.unmask(0),
    wse.unmask(-999),
    dem.unmask(-999),
    tpi.unmask(-999)
  );
  var samples = stack.sampleRegions({
    collection: roads,
    properties: ['seg_id', 'way_id', 'highway', 'len_m', 'elev', 'tpi', 'S2'],
    scale: 30, projection: ee.Projection(UTM), tileScale: 4, geometries: false
  });
  Export.table.toDrive({
    collection: samples,
    description: 'gee_road_flood_depth',
    fileNamePrefix: 'gee_road_flood_depth',
    fileFormat: 'CSV'
  });
  print('Export ready: open the Tasks tab and press RUN.');
}
