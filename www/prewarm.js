(function () {
  'use strict';
  var JOIN = /[?&]join=/.test(window.location.search);

  function ready(fn) {
    if (window.Shiny && window.jQuery && Shiny.addCustomMessageHandler) return fn();
    setTimeout(function () { ready(fn); }, 25);
  }

  function boundIds() {
    var ids = [];
    document.querySelectorAll('.shiny-bound-output').forEach(function (el) { if (el.id) ids.push(el.id); });
    return ids;
  }

  function fixSizes(root) {
    var $ = window.jQuery;
    root = root || document;
    requestAnimationFrame(function () {
      if (window.Plotly && Plotly.Plots && Plotly.Plots.resize) {
        root.querySelectorAll('.js-plotly-plot').forEach(function (gd) {
          if (gd.offsetWidth > 0) { try { Plotly.Plots.resize(gd); } catch (e) {  } }
        });
      }
      if ($ && $.fn && $.fn.dataTable && $.fn.dataTable.tables) {
        try { $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust(); } catch (e) {  }
      }
      window.dispatchEvent(new Event('resize'));
    });
  }

  ready(function () {
    window.__prewarm_done = false;
    Shiny.addCustomMessageHandler('prewarm-collect', function () {
      if (JOIN) return;
      Shiny.setInputValue('prewarm_ids', boundIds(), { priority: 'event' });
    });
    Shiny.addCustomMessageHandler('prewarm-done', function () { window.__prewarm_done = true; });

    document.addEventListener('shown.bs.tab', function (e) {
      var target = e.target && (e.target.getAttribute('data-bs-target') || e.target.getAttribute('href'));
      var pane = null;
      try { if (target && target.charAt(0) === '#') pane = document.querySelector(target); } catch (err) { pane = null; }
      if (!pane) pane = document.querySelector('.tab-pane.active');
      fixSizes(pane || document);
    });

    window.jQuery(document).on('shiny:value', function (e) {
      var el = e.target;
      if (el && el.classList && el.classList.contains('html-widget-output')) {
        setTimeout(function () { if (el.offsetWidth > 0) fixSizes(el); }, 60);
      }
    });

    window.prewarmReport = function () {
      var blank = [];
      document.querySelectorAll('.tab-pane.active .shiny-bound-output').forEach(function (el) {
        if (!el.innerHTML.trim() || el.classList.contains('shiny-output-error')) blank.push(el.id);
      });
      return blank;
    };
  });
})();
