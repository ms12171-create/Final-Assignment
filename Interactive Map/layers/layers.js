var wms_layers = [];


        var lyr_POSITRONnolabel_0 = new ol.layer.Tile({
            'title': 'POSITRON no label',
            'opacity': 1.000000,
            
            
            source: new ol.source.XYZ({
            attributions: ' ',
                url: 'https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=cb1_3usm_1_0d7e153a37374395c55bee13'
            })
        });
var format_Gentrification_1 = new ol.format.GeoJSON();
var features_Gentrification_1 = format_Gentrification_1.readFeatures(json_Gentrification_1, 
            {dataProjection: 'EPSG:4326', featureProjection: 'EPSG:3857'});
var jsonSource_Gentrification_1 = new ol.source.Vector({
    attributions: ' ',
});
jsonSource_Gentrification_1.addFeatures(features_Gentrification_1);
var lyr_Gentrification_1 = new ol.layer.Vector({
                declutter: false,
                source:jsonSource_Gentrification_1, 
                style: style_Gentrification_1,
                popuplayertitle: 'Gentrification',
                interactive: true,
    title: 'Gentrification<br />\
    <img src="styles/legend/Gentrification_1_0.png" /> Advanced Gentrification<br />\
    <img src="styles/legend/Gentrification_1_1.png" /> Gentrifying<br />\
    <img src="styles/legend/Gentrification_1_2.png" /> Experiencing Market Appreciation or Demographic Change<br />\
    <img src="styles/legend/Gentrification_1_3.png" /> At Risk of Gentrification<br />\
    <img src="styles/legend/Gentrification_1_4.png" /> Less Significant Change<br />\
    <img src="styles/legend/Gentrification_1_5.png" /> Insufficient Data<br />\
    <img src="styles/legend/Gentrification_1_6.png" /> <br />' });
var format_DotDensityLayer1Dot250Trees_2 = new ol.format.GeoJSON();
var features_DotDensityLayer1Dot250Trees_2 = format_DotDensityLayer1Dot250Trees_2.readFeatures(json_DotDensityLayer1Dot250Trees_2, 
            {dataProjection: 'EPSG:4326', featureProjection: 'EPSG:3857'});
var jsonSource_DotDensityLayer1Dot250Trees_2 = new ol.source.Vector({
    attributions: ' ',
});
jsonSource_DotDensityLayer1Dot250Trees_2.addFeatures(features_DotDensityLayer1Dot250Trees_2);
var lyr_DotDensityLayer1Dot250Trees_2 = new ol.layer.Vector({
                declutter: false,
                source:jsonSource_DotDensityLayer1Dot250Trees_2, 
                style: style_DotDensityLayer1Dot250Trees_2,
                popuplayertitle: 'Dot Density Layer (1 Dot = 250 Trees)',
                interactive: true,
                title: '<img src="styles/legend/DotDensityLayer1Dot250Trees_2.png" /> Dot Density Layer (1 Dot = 250 Trees)'
            });

lyr_POSITRONnolabel_0.setVisible(true);lyr_Gentrification_1.setVisible(true);lyr_DotDensityLayer1Dot250Trees_2.setVisible(true);
var layersList = [lyr_POSITRONnolabel_0,lyr_Gentrification_1,lyr_DotDensityLayer1Dot250Trees_2];
lyr_Gentrification_1.set('fieldAliases', {'BoroCode': 'BoroCode', 'BoroName': 'BoroName', 'CountyFIPS': 'CountyFIPS', 'NTA2020': 'NTA2020', 'Neighborhood Tabulation Area (NTA)': 'Neighborhood Tabulation Area (NTA)', 'NTAAbbrev': 'NTAAbbrev', 'NTAType': 'NTAType', 'CDTA2020': 'CDTA2020', 'CDTAName': 'CDTAName', 'Shape_Leng': 'Shape_Leng', 'Shape_Area': 'Shape_Area', 'Gentrification Level': 'Gentrification Level', });
lyr_DotDensityLayer1Dot250Trees_2.set('fieldAliases', {'fid': 'fid', 'rand_point_id': 'rand_point_id', 'BoroCode': 'BoroCode', 'BoroName': 'BoroName', 'CountyFIPS': 'CountyFIPS', 'NTA Code': 'NTA Code', 'Neighborhood Tabulation Area (NTA)': 'Neighborhood Tabulation Area (NTA)', 'NTAAbbrev': 'NTAAbbrev', 'NTAType': 'NTAType', 'CDTA2020': 'CDTA2020', 'CDTAName': 'CDTAName', 'Shape_Leng': 'Shape_Leng', 'Shape_Area': 'Shape_Area', 'GentrificationStatus_by_NTA_Gentrification_Status': 'GentrificationStatus_by_NTA_Gentrification_Status', 'Tree Count': 'Tree Count', 'temp_count': 'temp_count', 'temp_sum': 'temp_sum', 'temp_mean': 'temp_mean', 'temp_median': 'temp_median', 'HISTO_NODATA': 'HISTO_NODATA', 'HISTO_1': 'HISTO_1', 'HISTO_2': 'HISTO_2', 'HISTO_3': 'HISTO_3', 'HISTO_4': 'HISTO_4', 'HISTO_5': 'HISTO_5', 'HISTO_6': 'HISTO_6', 'HISTO_7': 'HISTO_7', 'HISTO_8': 'HISTO_8', 'Trees Per Acre': 'Trees Per Acre', 'Tree Canopy Percentage': 'Tree Canopy Percentage', });
lyr_Gentrification_1.set('fieldImages', {'BoroCode': 'Range', 'BoroName': 'TextEdit', 'CountyFIPS': 'TextEdit', 'NTA2020': 'TextEdit', 'Neighborhood Tabulation Area (NTA)': 'TextEdit', 'NTAAbbrev': 'TextEdit', 'NTAType': 'TextEdit', 'CDTA2020': 'TextEdit', 'CDTAName': 'TextEdit', 'Shape_Leng': 'TextEdit', 'Shape_Area': 'TextEdit', 'Gentrification Level': 'TextEdit', });
lyr_DotDensityLayer1Dot250Trees_2.set('fieldImages', {'fid': 'TextEdit', 'rand_point_id': 'TextEdit', 'BoroCode': 'Range', 'BoroName': 'TextEdit', 'CountyFIPS': 'TextEdit', 'NTA Code': 'TextEdit', 'Neighborhood Tabulation Area (NTA)': 'TextEdit', 'NTAAbbrev': 'TextEdit', 'NTAType': 'TextEdit', 'CDTA2020': 'TextEdit', 'CDTAName': 'TextEdit', 'Shape_Leng': 'TextEdit', 'Shape_Area': 'TextEdit', 'GentrificationStatus_by_NTA_Gentrification_Status': 'TextEdit', 'Tree Count': 'TextEdit', 'temp_count': 'TextEdit', 'temp_sum': 'TextEdit', 'temp_mean': 'TextEdit', 'temp_median': 'TextEdit', 'HISTO_NODATA': 'TextEdit', 'HISTO_1': 'TextEdit', 'HISTO_2': 'TextEdit', 'HISTO_3': 'TextEdit', 'HISTO_4': 'TextEdit', 'HISTO_5': 'TextEdit', 'HISTO_6': 'TextEdit', 'HISTO_7': 'TextEdit', 'HISTO_8': 'TextEdit', 'Trees Per Acre': 'TextEdit', 'Tree Canopy Percentage': 'TextEdit', });
lyr_Gentrification_1.set('fieldLabels', {'BoroCode': 'hidden field', 'BoroName': 'hidden field', 'CountyFIPS': 'hidden field', 'NTA2020': 'hidden field', 'Neighborhood Tabulation Area (NTA)': 'inline label - visible with data', 'NTAAbbrev': 'hidden field', 'NTAType': 'hidden field', 'CDTA2020': 'hidden field', 'CDTAName': 'hidden field', 'Shape_Leng': 'hidden field', 'Shape_Area': 'hidden field', 'Gentrification Level': 'inline label - visible with data', });
lyr_DotDensityLayer1Dot250Trees_2.set('fieldLabels', {'fid': 'hidden field', 'rand_point_id': 'hidden field', 'BoroCode': 'hidden field', 'BoroName': 'hidden field', 'CountyFIPS': 'hidden field', 'NTA Code': 'hidden field', 'Neighborhood Tabulation Area (NTA)': 'inline label - visible with data', 'NTAAbbrev': 'hidden field', 'NTAType': 'hidden field', 'CDTA2020': 'hidden field', 'CDTAName': 'hidden field', 'Shape_Leng': 'hidden field', 'Shape_Area': 'hidden field', 'GentrificationStatus_by_NTA_Gentrification_Status': 'hidden field', 'Tree Count': 'inline label - visible with data', 'temp_count': 'hidden field', 'temp_sum': 'hidden field', 'temp_mean': 'hidden field', 'temp_median': 'hidden field', 'HISTO_NODATA': 'hidden field', 'HISTO_1': 'hidden field', 'HISTO_2': 'hidden field', 'HISTO_3': 'hidden field', 'HISTO_4': 'hidden field', 'HISTO_5': 'hidden field', 'HISTO_6': 'hidden field', 'HISTO_7': 'hidden field', 'HISTO_8': 'hidden field', 'Trees Per Acre': 'inline label - visible with data', 'Tree Canopy Percentage': 'inline label - visible with data', });
lyr_DotDensityLayer1Dot250Trees_2.on('precompose', function(evt) {
    evt.context.globalCompositeOperation = 'normal';
});