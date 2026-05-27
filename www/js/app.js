/* CDC WONDER Shiny-Plotly Bridge */
(function() {
  'use strict';

  Shiny.addCustomMessageHandler('cdc_trend', function(msg) {
    var el = document.getElementById('plotly_trend');
    if (el) CDCCharts.renderTrend(el, msg);
  });

  Shiny.addCustomMessageHandler('cdc_multi_trend', function(msg) {
    var el = document.getElementById('plotly_multi_trend');
    if (el) CDCCharts.renderMultiTrend(el, msg);
  });

  Shiny.addCustomMessageHandler('cdc_ranking', function(msg) {
    var el = document.getElementById('plotly_ranking');
    if (el) CDCCharts.renderRanking(el, msg);
  });

  Shiny.addCustomMessageHandler('cdc_forest_race', function(msg) {
    var el = document.getElementById('plotly_forest_race');
    if (el) CDCCharts.renderForest(el, msg);
  });

  Shiny.addCustomMessageHandler('cdc_forest_sex', function(msg) {
    var el = document.getElementById('plotly_forest_sex');
    if (el) CDCCharts.renderForest(el, msg);
  });

  Shiny.addCustomMessageHandler('cdc_heatmap', function(msg) {
    var el = document.getElementById('plotly_heatmap');
    if (el) CDCCharts.renderHeatmap(el, msg);
  });

  Shiny.addCustomMessageHandler('cdc_age', function(msg) {
    var el = document.getElementById('plotly_age');
    if (el) CDCCharts.renderAgeGradient(el, msg);
  });
})();
