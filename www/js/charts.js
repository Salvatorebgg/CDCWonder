/* CDC WONDER Plotly Chart Renderer */
(function() {
  'use strict';

  var COLORS = {
    teal: '#0E7C7B',
    navy: '#274C77',
    red: '#B34D3E',
    amber: '#C58725',
    violet: '#665C9E',
    mint: '#55998b',
    blue: '#4D86B8',
    green: '#5F8D4E',
    orange: '#C76E52',
    slate: '#59788E'
  };
  var PALETTE = [COLORS.teal, COLORS.red, COLORS.navy, COLORS.amber, COLORS.violet,
                 COLORS.blue, COLORS.green, COLORS.orange, COLORS.slate, COLORS.mint];

  var LAYOUT_BASE = {
    font: { family: "'Noto Sans SC', 'Microsoft YaHei', sans-serif", size: 12, color: '#36454a' },
    paper_bgcolor: '#ffffff',
    plot_bgcolor: '#ffffff',
    margin: { t: 50, r: 30, b: 60, l: 70 },
    hoverlabel: { bgcolor: '#fff', bordercolor: '#dfe8e5', font: { size: 12 } },
    legend: { orientation: 'h', y: -0.15, x: 0.5, xanchor: 'center' }
  };

  function mergeLayout(custom) {
    var base = JSON.parse(JSON.stringify(LAYOUT_BASE));
    for (var k in custom) { base[k] = custom[k]; }
    return base;
  }

  function renderTrend(el, data) {
    if (!data || !data.years || data.years.length < 2) {
      el.innerHTML = '<div class="empty-state"><h4>趋势数据不足</h4><p>需要至少两个年份</p></div>';
      return;
    }
    var traces = [{
      x: data.years,
      y: data.values,
      type: 'scatter',
      mode: 'lines+markers',
      name: data.metric_label || '指标值',
      line: { color: COLORS.teal, width: 2.5 },
      marker: { color: COLORS.teal, size: 7, line: { color: '#fff', width: 1.5 } }
    }];
    if (data.smooth_values) {
      traces.push({
        x: data.years,
        y: data.smooth_values,
        type: 'scatter',
        mode: 'lines',
        name: 'LOESS',
        line: { color: COLORS.red, width: 1.5, dash: 'dot' },
        opacity: 0.7
      });
    }
    var layout = mergeLayout({
      title: { text: data.title || '', font: { size: 16, color: '#0f1e22' } },
      xaxis: { title: '', gridcolor: '#e8efec', dtick: data.years.length > 15 ? 2 : 1 },
      yaxis: { title: data.y_label || '', gridcolor: '#e8efec' }
    });
    Plotly.newPlot(el, traces, layout, { responsive: true, displayModeBar: false });
  }

  function renderMultiTrend(el, data) {
    if (!data || !data.series || data.series.length === 0) {
      el.innerHTML = '<div class="empty-state"><h4>分组趋势数据不足</h4></div>';
      return;
    }
    var traces = data.series.map(function(s, i) {
      return {
        x: s.years,
        y: s.values,
        type: 'scatter',
        mode: 'lines+markers',
        name: s.name,
        line: { color: PALETTE[i % PALETTE.length], width: 2 },
        marker: { size: 5, line: { color: '#fff', width: 1 } }
      };
    });
    var layout = mergeLayout({
      title: { text: data.title || '', font: { size: 16, color: '#0f1e22' } },
      xaxis: { title: '', gridcolor: '#e8efec' },
      yaxis: { title: data.y_label || '', gridcolor: '#e8efec' },
      legend: { orientation: 'v', x: 1.02, y: 1 }
    });
    Plotly.newPlot(el, traces, layout, { responsive: true, displayModeBar: false });
  }

  function renderRanking(el, data) {
    if (!data || !data.labels || data.labels.length === 0) {
      el.innerHTML = '<div class="empty-state"><h4>排序数据不足</h4></div>';
      return;
    }
    var traces = [{
      y: data.labels.slice().reverse(),
      x: data.values.slice().reverse(),
      type: 'bar',
      orientation: 'h',
      marker: {
        color: data.values.slice().reverse().map(function(v, i) {
          var t = i / Math.max(data.values.length - 1, 1);
          return 'rgba(14,124,123,' + (0.4 + 0.6 * (1 - t)).toFixed(2) + ')';
        })
      },
      text: data.values.slice().reverse().map(function(v) { return v.toFixed(1); }),
      textposition: 'outside',
      textfont: { size: 11, color: '#36454a' }
    }];
    var layout = mergeLayout({
      title: { text: data.title || '', font: { size: 16, color: '#0f1e22' } },
      xaxis: { title: data.x_label || '', gridcolor: '#e8efec' },
      yaxis: { title: '' },
      margin: { l: 160 }
    });
    Plotly.newPlot(el, traces, layout, { responsive: true, displayModeBar: false });
  }

  function renderForest(el, data) {
    if (!data || !data.groups || data.groups.length === 0) {
      el.innerHTML = '<div class="empty-state"><h4>差异数据不足</h4></div>';
      return;
    }
    var groups = data.groups.slice().reverse();
    var ratios = data.ratios.slice().reverse();
    var lows = data.lows.slice().reverse();
    var highs = data.highs.slice().reverse();

    var traces = [
      { x: [1, 1], y: [-0.5, groups.length - 0.5], type: 'scatter', mode: 'lines',
        line: { color: COLORS.navy, width: 1, dash: 'dash' }, showlegend: false },
      { x: ratios, y: groups, type: 'scatter', mode: 'markers',
        marker: { color: COLORS.red, size: 9, line: { color: '#fff', width: 1.5 } },
        error_x: {
          type: 'data', symmetric: false,
          array: highs.map(function(h, i) { return h - ratios[i]; }),
          arrayminus: ratios.map(function(r, i) { return r - lows[i]; }),
          color: COLORS.red, thickness: 1.5, width: 4
        },
        name: '相对比'
      }
    ];
    var layout = mergeLayout({
      title: { text: data.title || '', font: { size: 16, color: '#0f1e22' } },
      xaxis: { title: '相对比 (Rate Ratio)', type: 'log', gridcolor: '#e8efec' },
      yaxis: { title: '' },
      margin: { l: 140 },
      showlegend: false
    });
    Plotly.newPlot(el, traces, layout, { responsive: true, displayModeBar: false });
  }

  function renderHeatmap(el, data) {
    if (!data || !data.z || data.z.length === 0) {
      el.innerHTML = '<div class="empty-state"><h4>热图数据不足</h4></div>';
      return;
    }
    var traces = [{
      z: data.z,
      x: data.x,
      y: data.y,
      type: 'heatmap',
      colorscale: [[0, '#f3f8f6'], [0.25, '#b7ddd4'], [0.5, '#5caea0'], [0.75, '#0E7C7B'], [1, '#274C77']],
      hoverongaps: false
    }];
    var layout = mergeLayout({
      title: { text: data.title || '', font: { size: 16, color: '#0f1e22' } },
      xaxis: { title: '' },
      yaxis: { title: '' },
      margin: { l: 140 }
    });
    Plotly.newPlot(el, traces, layout, { responsive: true, displayModeBar: false });
  }

  function renderAgeGradient(el, data) {
    if (!data || !data.age_groups || data.age_groups.length === 0) {
      el.innerHTML = '<div class="empty-state"><h4>年龄数据不足</h4></div>';
      return;
    }
    var traces = [];
    if (data.by_sex) {
      data.by_sex.forEach(function(s, i) {
        traces.push({
          x: data.age_groups,
          y: s.values,
          type: 'bar',
          name: s.name,
          marker: { color: i === 0 ? COLORS.navy : COLORS.red }
        });
      });
    } else {
      traces.push({
        x: data.age_groups,
        y: data.values,
        type: 'bar',
        marker: { color: COLORS.teal }
      });
    }
    var layout = mergeLayout({
      title: { text: data.title || '', font: { size: 16, color: '#0f1e22' } },
      xaxis: { title: '', tickangle: -30 },
      yaxis: { title: data.y_label || '', gridcolor: '#e8efec' },
      barmode: 'group'
    });
    Plotly.newPlot(el, traces, layout, { responsive: true, displayModeBar: false });
  }

  // Public API
  window.CDCCharts = {
    renderTrend: renderTrend,
    renderMultiTrend: renderMultiTrend,
    renderRanking: renderRanking,
    renderForest: renderForest,
    renderHeatmap: renderHeatmap,
    renderAgeGradient: renderAgeGradient
  };
})();
