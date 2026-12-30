// Google Earth Engine script: yearly crop greenness for every Andhra Pradesh village.
// First upload the village map made by cut_village_map.py, then change the asset path below.
var villages = ee.FeatureCollection('projects/YOUR-PROJECT/assets/ap_villages');
var modis = ee.ImageCollection('MODIS/061/MOD13Q1').select('NDVI');

var tables = ee.List.sequence(2000, 2013).map(function(y) {
  var greenest = modis
    .filterDate(ee.Date.fromYMD(y, 6, 1), ee.Date.fromYMD(y, 12, 1))  // main crop season
    .max().multiply(0.0001);
  return greenest.reduceRegions({collection: villages, reducer: ee.Reducer.mean(), scale: 250})
    .map(function(f) { return f.set('year', y); });
});

Export.table.toDrive({
  collection: ee.FeatureCollection(tables).flatten(),
  description: 'ap_village_greenness',
  selectors: ['shrid2', 'year', 'mean'],
  fileFormat: 'CSV'
});
