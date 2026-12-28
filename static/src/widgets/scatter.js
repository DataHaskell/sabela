// scatterSelect widget renderer. Runs inside a cell's sandboxed output
// iframe; reports the lasso selection to the editor via parent.postMessage,
// where 22-widget-bridge.js POSTs it to /api/widget. The Haskell side
// (Sabela.Output.Scatter) embeds this file and emits a sabelaScatter(cfg)
// bootstrap call carrying the per-render data. Framing and zoom maths live in
// scatter-view.js, painting in scatter-draw.js, both embedded just ahead.
function sabelaScatter(cfg) {
  var PTS = cfg.pts;
  var CVAL = cfg.cval;
  var cv = document.getElementById(cfg.elId);
  if (!cv || !PTS.length) return;
  var hasC = CVAL.length === PTS.length;
  var N = PTS.length;

  var cmin = Infinity,
    cmax = -Infinity;
  var distinctC = {};
  var distinctCount = 0;
  var allIntC = hasC;
  for (var i = 0; hasC && i < N; i++) {
    var cvv = CVAL[i];
    if (cvv < cmin) cmin = cvv;
    if (cvv > cmax) cmax = cvv;
    if (!Number.isInteger(cvv) || cvv < 0 || cvv > 5) allIntC = false;
    else if (!distinctC[cvv]) {
      distinctC[cvv] = true;
      distinctCount++;
    }
  }
  var isCat = hasC && allIntC && distinctCount >= 2 && distinctCount <= 6;
  if (cmin === cmax) {
    cmin -= 1;
    cmax += 1;
  }

  var box = { l: cfg.ylab ? 58 : 44, t: cfg.title ? 26 : 12 };
  box.w = cfg.w - box.l - (hasC && !isCat ? 56 : 18);
  box.h = cfg.h - box.t - (cfg.xlab ? 44 : 28);

  var DX = new Float64Array(N),
    DY = new Float64Array(N);
  for (var i = 0; i < N; i++) {
    DX[i] = PTS[i][0];
    DY[i] = PTS[i][1];
  }

  // Explicit bounds are the caller's frame; otherwise the bulk of the cloud
  // sets it, so a few stragglers cannot shrink everything else to a dot.
  var xr = cfg.xb ? cfg.xb.slice() : sabelaScatterPad(sabelaScatterRobustRange(DX, true), 0.04);
  var yr = cfg.yb ? cfg.yb.slice() : sabelaScatterPad(sabelaScatterRobustRange(DY, true), 0.04);
  var home = sabelaScatterFit(box, xr, yr, !!cfg.eq);

  var plot = {
    box: box,
    view: { ux: home.ux, uy: home.uy, cx: home.cx, cy: home.cy },
    n: N,
    xs: new Float64Array(N),
    ys: new Float64Array(N),
    selected: new Set(cfg.sel),
    isCat: isCat,
    colorOf: function (i) {
      if (!hasC) return cfg.color;
      return isCat
        ? sabelaScatterCatColor(CVAL[i])
        : sabelaScatterRamp((CVAL[i] - cmin) / (cmax - cmin));
    },
    shapeOf: function (i) {
      return isCat ? CVAL[i] : 0;
    },
    r: cfg.r,
    alpha: cfg.alpha,
    selColor: cfg.selColor,
    title: cfg.title,
    xlab: cfg.xlab,
    ylab: cfg.ylab,
    hasC: hasC,
    cmin: cmin,
    cmax: cmax,
    w: cfg.w,
    h: cfg.h,
  };

  // A backing store at device resolution, with every coordinate below still in
  // CSS pixels: the difference is what makes text and dots crisp on a HiDPI
  // screen rather than an upscaled 1x image.
  var dpr = Math.max(1, Math.min(3, window.devicePixelRatio || 1));
  var base = document.createElement('canvas');
  cv.width = base.width = Math.round(cfg.w * dpr);
  cv.height = base.height = Math.round(cfg.h * dpr);
  cv.style.width = cfg.responsive ? '100%' : cfg.w + 'px';
  cv.style.height = cfg.responsive ? 'auto' : cfg.h + 'px';
  var ctx = cv.getContext('2d');
  var bctx = base.getContext('2d');
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  bctx.setTransform(dpr, 0, 0, dpr, 0, 0);

  function drawBase() {
    for (var i = 0; i < N; i++) {
      plot.xs[i] = sabelaScatterToX(plot.view, box, DX[i]);
      plot.ys[i] = sabelaScatterToY(plot.view, box, DY[i]);
    }
    bctx.clearRect(0, 0, cfg.w, cfg.h);
    sabelaScatterPaintAxes(bctx, plot);
    sabelaScatterPaintPoints(bctx, plot);
    sabelaScatterPaintLabels(bctx, plot);
  }

  function repaint(poly) {
    ctx.clearRect(0, 0, cfg.w, cfg.h);
    ctx.drawImage(base, 0, 0, cfg.w, cfg.h);
    if (!poly || poly.length < 2) return;
    ctx.beginPath();
    ctx.moveTo(poly[0][0], poly[0][1]);
    for (var i = 1; i < poly.length; i++) ctx.lineTo(poly[i][0], poly[i][1]);
    ctx.closePath();
    ctx.save();
    ctx.globalAlpha = 0.12;
    ctx.fillStyle = cfg.selColor;
    ctx.fill();
    ctx.restore();
    ctx.strokeStyle = cfg.selColor;
    ctx.lineWidth = 1.5;
    ctx.stroke();
  }

  // Zoom and pan arrive faster than the screen refreshes, so coalesce redraws.
  var frame = 0;
  function redraw() {
    if (frame) return;
    frame = requestAnimationFrame(function () {
      frame = 0;
      drawBase();
      repaint(null);
    });
  }

  function onPlot(i) {
    return (
      plot.xs[i] >= box.l &&
      plot.xs[i] <= box.l + box.w &&
      plot.ys[i] >= box.t &&
      plot.ys[i] <= box.t + box.h
    );
  }

  // Pointer position in CSS pixels, which is the space every draw works in
  // even when the iframe has scaled the canvas down.
  function pt(e) {
    var r = cv.getBoundingClientRect();
    return [((e.clientX - r.left) * cfg.w) / r.width, ((e.clientY - r.top) * cfg.h) / r.height];
  }

  var targetOrigin =
    window.location && window.location.origin && window.location.origin !== 'null'
      ? window.location.origin
      : '*';

  function post(idx) {
    if (typeof cfg.onSelect === 'function') {
      cfg.onSelect(idx);
      return;
    }
    parent.postMessage(
      { type: 'widget', cellId: cfg.cid, name: cfg.name, value: '[' + idx.join(',') + ']' },
      targetOrigin
    );
  }

  // Two-tier stateless widget bridge: 60fps drag/lasso stays local; committed
  // view/selection is lifted to host `widgetUi` and hydrated on reload.
  function commitUi() {
    if (parent === window) return;
    parent.postMessage(
      {
        type: 'widgetUiCommit',
        cellId: cfg.cid,
        widgetId: cfg.elId,
        kind: 'scatter',
        state: {
          view: { ux: plot.view.ux, uy: plot.view.uy, cx: plot.view.cx, cy: plot.view.cy },
          selected: Array.from(plot.selected),
        },
      },
      targetOrigin
    );
  }

  function hydrateUi(ui) {
    if (!ui || typeof ui !== 'object') return;
    if (
      ui.view &&
      isFinite(ui.view.ux) &&
      isFinite(ui.view.uy) &&
      isFinite(ui.view.cx) &&
      isFinite(ui.view.cy)
    ) {
      plot.view = { ux: ui.view.ux, uy: ui.view.uy, cx: ui.view.cx, cy: ui.view.cy };
    }
    if (Array.isArray(ui.selected)) {
      plot.selected = new Set(ui.selected.filter(function (i) { return i >= 0 && i < N; }));
    }
    drawBase();
    repaint(null);
  }

  if (cfg.uiState) hydrateUi(cfg.uiState);
  else {
    drawBase();
    repaint(null);
  }

  if (parent !== window) {
    if (!window._sabelaScatterHydrators) {
      window._sabelaScatterHydrators = {};
      window.addEventListener('message', function (e) {
        if (e.source !== parent) return;
        var d = e.data;
        if (!d || d.type !== 'widgetHydrate' || d.kind !== 'scatter') return;
        var fn = window._sabelaScatterHydrators[d.widgetId];
        if (fn) fn(d.state);
      });
    }
    window._sabelaScatterHydrators[cfg.elId] = hydrateUi;
    parent.postMessage(
      { type: 'widgetReady', cellId: cfg.cid, widgetId: cfg.elId, kind: 'scatter' },
      targetOrigin
    );
  }

  var mode = null,
    poly = [],
    last = null,
    zoomCommit = 0;
  cv.addEventListener('contextmenu', function (e) {
    e.preventDefault();
  });
  cv.addEventListener('pointerdown', function (e) {
    if (e.button !== 0 && e.button !== 2) return;
    mode = e.button === 2 || e.shiftKey ? 'pan' : 'lasso';
    last = pt(e);
    poly = mode === 'lasso' ? [last] : [];
    cv.setPointerCapture(e.pointerId);
    e.preventDefault();
  });
  cv.addEventListener('pointermove', function (e) {
    if (!mode) return;
    var p = pt(e);
    if (mode === 'pan') {
      plot.view = sabelaScatterPan(plot.view, p[0] - last[0], p[1] - last[1]);
      last = p;
      redraw();
    } else {
      poly.push(p);
      repaint(poly);
    }
    e.preventDefault();
  });
  cv.addEventListener('pointerup', function (e) {
    if (!mode) return;
    var wasPan = mode === 'pan';
    var lassoed = mode === 'lasso' && poly.length >= 3;
    mode = null;
    if (wasPan) {
      commitUi();
      return;
    }
    if (!lassoed) {
      repaint(null);
      return;
    }
    var idx = [];
    for (var i = 0; i < N; i++) {
      if (onPlot(i) && sabelaScatterInPoly(plot.xs[i], plot.ys[i], poly)) idx.push(i);
    }
    plot.selected = new Set(idx);
    drawBase();
    repaint(null);
    post(idx);
    commitUi();
  });
  cv.addEventListener(
    'wheel',
    function (e) {
      var p = pt(e);
      var next = sabelaScatterZoom(plot.view, box, p[0], p[1], Math.pow(1.0015, e.deltaY));
      if (next.ux < home.ux / 5000 || next.ux > home.ux * 200) return;
      plot.view = next;
      redraw();
      clearTimeout(zoomCommit);
      zoomCommit = setTimeout(commitUi, 150);
      e.preventDefault();
    },
    { passive: false }
  );
  cv.addEventListener('dblclick', function () {
    plot.view = { ux: home.ux, uy: home.uy, cx: home.cx, cy: home.cy };
    plot.selected = new Set();
    redraw();
    post([]);
    commitUi();
  });

  return {
    zoomBy: function (factor) {
      var next = sabelaScatterZoom(plot.view, box, box.l + box.w / 2, box.t + box.h / 2, factor);
      if (next.ux < home.ux / 5000 || next.ux > home.ux * 200) return;
      plot.view = next;
      redraw();
      commitUi();
    },
    resetView: function () {
      plot.view = { ux: home.ux, uy: home.uy, cx: home.cx, cy: home.cy };
      redraw();
      commitUi();
    },
    clearSelection: function () {
      plot.selected = new Set();
      drawBase();
      repaint(null);
      post([]);
      commitUi();
    },
  };
}
