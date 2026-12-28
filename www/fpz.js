// Layout helpers: fit the open tab to the window, keep the map square, and
// tell the server how tall the data table can be.
(function () {
  var tableTimer = null, lastTable = null;

  function isNarrow() {
    return window.matchMedia('(max-width: 991.98px)').matches;
  }

  // The open tab reaches from where it starts to the bottom of the window.
  // Setting this directly keeps the layout independent of how a given version
  // of Shiny or bslib nests its containers.
  function fitTab(tab) {
    if (isNarrow()) return;
    var top = tab.getBoundingClientRect().top + window.pageYOffset;
    var h = Math.max(420, Math.floor(window.innerHeight - top - 14));
    var value = h + 'px';
    if (tab.style.getPropertyValue('--tab-h') !== value) tab.style.setProperty('--tab-h', value);
  }

  // The largest square that fits the height, up to about half the width so the
  // plots beside the map stay readable.
  function fitMap(tab) {
    var header = tab.querySelector('.fpz-map-card .card-header');
    var side = isNarrow()
      ? tab.clientWidth
      : Math.min(tab.clientHeight - header.offsetHeight - 2, tab.clientWidth * 0.52);
    var value = Math.max(260, Math.floor(side)) + 'px';
    if (tab.style.getPropertyValue('--map-side') !== value) tab.style.setProperty('--map-side', value);
  }

  function reportTable(tab) {
    clearTimeout(tableTimer);
    tableTimer = setTimeout(function () {
      var h = tab.clientHeight;
      if (h > 0 && h !== lastTable && window.Shiny && Shiny.setInputValue) {
        lastTable = h;
        Shiny.setInputValue('table_height', h);
      }
    }, 150);
  }

  function fitAll() {
    document.querySelectorAll('.fpz-tab').forEach(function (tab) {
      if (!tab.offsetParent) return;            // only the open tab
      fitTab(tab);
      if (tab.classList.contains('fpz-overview')) fitMap(tab);
      if (tab.classList.contains('fpz-data')) reportTable(tab);
    });
  }

  document.addEventListener('DOMContentLoaded', function () {
    var observer = new ResizeObserver(fitAll);
    document.querySelectorAll('.fpz-tab, .fpz-kpis, .fpz-header').forEach(function (el) {
      observer.observe(el);
    });
    window.addEventListener('resize', fitAll);
    document.addEventListener('shown.bs.tab', fitAll);
    if (window.Shiny) {
      Shiny.addCustomMessageHandler('fpz-stale', function (stale) {
        document.getElementById('run').classList.toggle('fpz-stale', stale);
      });
    }
    fitAll();
  });
})();
