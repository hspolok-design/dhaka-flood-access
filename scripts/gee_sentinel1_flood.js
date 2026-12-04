// =====================================================================
// gee_sentinel1_flood.js  —  Sentinel-1 দিয়ে flood mask (S1 scenario)
// ---------------------------------------------------------------------
// কোথায় চালাবেন: https://code.earthengine.google.com  (browser-এ)
//
// আপনাকে যা করতে হবে:
//   1. Google Earth Engine account খুলুন (non-commercial / research,
//      BUET email দিয়ে)। একটা Cloud project বানাতে বলবে, বানান।
//   2. Code Editor-এ New Script খুলে এই পুরো ফাইল paste করুন।
//   3. নিচে REGION-এর সংখ্যাগুলো 01_study_area.R যা print করেছে সেগুলো দিয়ে বদলান।
//   4. প্রথমে STEP = 'list' রেখে Run চাপুন। Console-এ প্রতিটা event-এর
//      আশেপাশে কোন তারিখে Sentinel-1 image আছে দেখাবে। সেখান থেকে বৃষ্টির
//      দিনের সবচেয়ে কাছের তারিখ বাছুন।
//   5. EVENT_START / EVENT_END সেই তারিখে বসান, STEP = 'map' করে Run চাপুন।
//      Map-এ নীল = নতুন পানি। Layer চালু/বন্ধ করে দেখুন যুক্তিসঙ্গত কি না।
//   6. STEP = 'export' করে Run চাপুন। ডানদিকে Tasks tab-এ RUN চাপুন।
//      Google Drive-এ s1_flood_mask.tif আসবে। নামিয়ে data/raw/-এ রাখুন।
//
// সতর্কতা: ঘন বাড়িঘরের মাঝে রাস্তার পানি SAR প্রায়ই দেখে না
// (দেয়ালে signal প্রতিফলিত হয়)। তাই S1 সাধারণত কম flood দেখাবে।
// এটা paper-এর limitation-এ লিখবেন; S2 আর validation এটা পূরণ করে।
// =====================================================================

var STEP = 'list';          // 'list' -> 'map' -> 'export'

// Study area: [west, south, east, north]  (01_study_area.R যা print করে)
var REGION = ee.Geometry.Rectangle([90.309, 23.651, 90.532, 23.919]);

// প্রার্থী event (সংবাদপত্রে রিপোর্ট করা ঢাকার বড় জলাবদ্ধতা)
//   E1: 1 Oct 2025  — 24 ঘণ্টায় 203 mm (bdnews24)
//   E2: 22 Sep 2025 — 9 ঘণ্টায় 105 mm (Financial Express)
//   E3: 12 Jul 2026 — 24 ঘণ্টায় 97 mm (Prothom Alo)
var CANDIDATES = [
  ['E1', '2025-09-28', '2025-10-05'],
  ['E2', '2025-09-19', '2025-09-26'],
  ['E3', '2026-07-09', '2026-07-16']
];

// STEP 'map' আর 'export'-এর জন্য বাছাই করা তারিখ (end দিনটা বাদ যায়)
var EVENT_START = '2025-10-01';
var EVENT_END   = '2025-10-04';   // [Revision 2] end দিন বাদ যায়, তাই 4 Oct দিলে 3 Oct 18:04-এর image ধরা পড়ে

// শুকনো reference: একই বছরের শুষ্ক মৌসুম
var DRY_START = '2025-01-01';
var DRY_END   = '2025-03-31';

// Threshold (dB). সাহিত্যে সাধারণত -15 থেকে -20; map দেখে ঠিক করুন
var WATER_DB  = -18;   // এর নিচে = পানি
var CHANGE_DB = -3;    // event - dry এর চেয়ে কম হলে = নতুন পানি
var MIN_PIXELS = 8;    // এর চেয়ে ছোট বিচ্ছিন্ন পানির টুকরো = noise, বাদ

// [Revision 2, Dec 2026] Event আর dry reference একই orbit থেকে নেওয়া হয়।
// Event image (3 Oct 2025, 18:04 local) ascending, relative orbit 114।
// আগে dry reference-এ ascending (114) আর descending (150) দুটোই মিশে ছিল,
// তাই look angle আলাদা হয়ে backscatter-এর তুলনা দুর্বল হতো।
var ORBIT = 114;
var PASS  = 'ASCENDING';
// Mask sensitivity: threshold একটু ঢিলা ও কড়া করে আরও দুটো mask export হয়
var SENS = [['lenient', WATER_DB + 2, CHANGE_DB + 1], ['strict', WATER_DB - 2, CHANGE_DB - 1]];

// ---------------------------------------------------------------------
var s1 = ee.ImageCollection('COPERNICUS/S1_GRD')
  .filterBounds(REGION)
  .filter(ee.Filter.eq('instrumentMode', 'IW'))
  .filter(ee.Filter.listContains('transmitterReceiverPolarisation', 'VV'))
  .select('VV');

if (STEP === 'list') {
  CANDIDATES.forEach(function (c) {
    var col = s1.filterDate(c[1], c[2]);
    var info = col.map(function (im) {
      return ee.Feature(null, {
        date: im.date().format('YYYY-MM-dd HH:mm'),
        pass: im.get('orbitProperties_pass'),
        platform: im.get('platform_number')
      });
    });
    print(c[0] + ' (' + c[1] + ' to ' + c[2] + '), UTC time:', info.aggregate_array('date'),
          info.aggregate_array('pass'));
  });
  print('বাংলাদেশ সময় = UTC + 6 ঘণ্টা। বৃষ্টি থামার পর যত কাছের সময়, তত ভালো।');
}

// Speckle কমাতে 50 m focal median
var smooth = function (im) { return im.focal_median(50, 'circle', 'meters'); };

var s1o = s1.filter(ee.Filter.eq('relativeOrbitNumber_start', ORBIT))
            .filter(ee.Filter.eq('orbitProperties_pass', PASS));
var eventImg = smooth(s1o.filterDate(EVENT_START, EVENT_END).min()).clip(REGION);
var dryImg   = smooth(s1o.filterDate(DRY_START, DRY_END).median()).clip(REGION);
print('Event images (same orbit):', s1o.filterDate(EVENT_START, EVENT_END).size(),
      'Dry reference images (same orbit):', s1o.filterDate(DRY_START, DRY_END).size());

// স্থায়ী পানি (নদী, লেক) বাদ: JRC Global Surface Water occurrence > 50%
var permanent = ee.Image('JRC/GSW1_4/GlobalSurfaceWater').select('occurrence').gt(50).unmask(0);

var makeMask = function (wdb, cdb) {
  var f = eventImg.lt(wdb).and(eventImg.subtract(dryImg).lt(cdb)).and(permanent.not());
  var big = f.selfMask().connectedPixelCount(MIN_PIXELS + 1, true).gte(MIN_PIXELS);
  return f.updateMask(big).unmask(0).rename('flood').toByte();
};
var flood = makeMask(WATER_DB, CHANGE_DB);

if (STEP === 'map' || STEP === 'export') {
  Map.centerObject(REGION, 12);
  Map.addLayer(dryImg, {min: -25, max: 0}, 'Dry reference VV', false);
  Map.addLayer(eventImg, {min: -25, max: 0}, 'Event VV', false);
  Map.addLayer(permanent.selfMask(), {palette: ['000080']}, 'Permanent water', false);
  Map.addLayer(flood.selfMask(), {palette: ['00BFFF']}, 'New flood water');
  var areaKm2 = flood.multiply(ee.Image.pixelArea()).reduceRegion({
    reducer: ee.Reducer.sum(), geometry: REGION, scale: 10, maxPixels: 1e10
  });
  print('Flooded area (km2):', ee.Number(areaKm2.get('flood')).divide(1e6));
}

if (STEP === 'export') {
  Export.image.toDrive({
    image: flood,
    description: 's1_flood_mask',
    fileNamePrefix: 's1_flood_mask',
    region: REGION,
    scale: 10,
    crs: 'EPSG:4326',
    maxPixels: 1e10
  });
  // [Revision 2] sensitivity mask: data/raw/-এ s1_flood_mask_lenient.tif, s1_flood_mask_strict.tif রাখুন
  SENS.forEach(function (v) {
    Export.image.toDrive({
      image: makeMask(v[1], v[2]), description: 's1_flood_mask_' + v[0],
      fileNamePrefix: 's1_flood_mask_' + v[0], region: REGION, scale: 10,
      crs: 'EPSG:4326', maxPixels: 1e10
    });
  });
}
