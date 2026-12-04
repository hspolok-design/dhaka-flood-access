// =====================================================================
// gee_s1_scene_list.js  —  Reviewer comment: Sentinel-1 scene-এর তালিকা
// ---------------------------------------------------------------------
// S1 (Oct 2025) আর 2020 check-এ ঠিক কোন কোন scene ব্যবহার হয়েছে, তার
// ID, orbit, pass আর স্থানীয় সময় (UTC+6) print করে। নিচের তারিখগুলো
// আপনার আসল script-এ যা ছিল, ঠিক তাই বসান (filterDate-এ শেষ তারিখ
// বাদ যায়)। Console-এর table-গুলো CSV হিসেবে download করে পাঠান।
// =====================================================================
var REGION = ee.Geometry.Rectangle([90.309, 23.651, 90.532, 23.919]);
var WINDOWS = [
  ['S1 event 2025',      '2025-10-01', '2025-10-03'],   // gee_sentinel1_flood.js: EVENT_START, EVENT_END
  ['S1 dry ref 2025',    '2025-01-01', '2025-03-31'],   // DRY_START, DRY_END
  ['2020 flood',         '2020-08-05', '2020-08-07'],   // gee_flood_depth_check.js: FLOOD_START, FLOOD_END
  ['2020 dry reference', '2020-01-01', '2020-03-31']    // DRY_START, DRY_END
];
var s1 = ee.ImageCollection('COPERNICUS/S1_GRD')
  .filterBounds(REGION)
  .filter(ee.Filter.eq('instrumentMode', 'IW'))
  .filter(ee.Filter.listContains('transmitterReceiverPolarisation', 'VV'));

WINDOWS.forEach(function (w) {
  var col = s1.filterDate(w[1], w[2]).map(function (im) {
    var t = ee.Date(im.get('system:time_start'));
    return ee.Feature(null, {
      window: w[0],
      scene_id: im.get('system:index'),
      platform: im.get('platform_number'),
      pass: im.get('orbitProperties_pass'),
      relative_orbit: im.get('relativeOrbitNumber_start'),
      utc: t.format('YYYY-MM-dd HH:mm'),
      local_utc6: t.advance(6, 'hour').format('YYYY-MM-dd HH:mm'),
      resolution_m: im.get('resolution_meters'),
      covers_region_pct: im.geometry().intersection(REGION, 100).area(100).divide(REGION.area(100)).multiply(100)
    });
  });
  print(w[0] + ': ' + w[1] + ' to ' + w[2] + ' (end date excluded)', ee.FeatureCollection(col));
  Export.table.toDrive({collection: ee.FeatureCollection(col), description: 's1_scenes_' + w[0].replace(/ /g, '_'),
                        fileFormat: 'CSV'});
});
