// AUTO-GENERATED from static/src/ — do not edit. Edit the partials and run: node tools/build-frontend.mjs
const _SWASM_SCATTER_JS = "// Framing, zoom and tick maths for the scatterSelect widget. Pure functions\n// over numbers; scatter.js owns the canvas, the pointer events and the\n// selection. Sabela.Output.Scatter embeds this file ahead of scatter.js.\n\n// Below this many points the tail of a distribution is not meaningful, so\n// robust framing falls back to the full extent.\nvar SABELA_SCATTER_MIN_ROBUST = 200;\n\n// The 1st to 99th percentile of one axis, so that a handful of outliers cannot\n// squash the cloud into the middle of the canvas.\nfunction sabelaScatterRobustRange(values, robust) {\n  var n = values.length;\n  if (!n) return [0, 1];\n  if (!robust || n < SABELA_SCATTER_MIN_ROBUST) {\n    var lo = Infinity,\n      hi = -Infinity;\n    for (var i = 0; i < n; i++) {\n      if (values[i] < lo) lo = values[i];\n      if (values[i] > hi) hi = values[i];\n    }\n    return [lo, hi];\n  }\n  var sorted = Array.prototype.slice.call(values).sort(function (a, b) {\n    return a - b;\n  });\n  return [sorted[Math.floor(0.01 * (n - 1))], sorted[Math.ceil(0.99 * (n - 1))]];\n}\n\n// Widens a range by a fraction of its width on each side, and gives a\n// degenerate range something to span.\nfunction sabelaScatterPad(range, frac) {\n  var lo = range[0],\n    hi = range[1];\n  if (!(hi > lo)) {\n    lo -= 1;\n    hi += 1;\n  }\n  var margin = (hi - lo) * frac;\n  return [lo - margin, hi + margin];\n}\n\n// A view is data units per pixel on each axis plus the data point sitting at\n// the centre of the plot box. Equal aspect is one shared units-per-pixel, which\n// is what keeps distances in an embedding honest.\nfunction sabelaScatterFit(box, xr, yr, equalAspect) {\n  var ux = (xr[1] - xr[0]) / Math.max(1, box.w);\n  var uy = (yr[1] - yr[0]) / Math.max(1, box.h);\n  if (equalAspect) {\n    ux = Math.max(ux, uy);\n    uy = ux;\n  }\n  return { ux: ux, uy: uy, cx: (xr[0] + xr[1]) / 2, cy: (yr[0] + yr[1]) / 2 };\n}\n\nfunction sabelaScatterToX(view, box, x) {\n  return box.l + box.w / 2 + (x - view.cx) / view.ux;\n}\n\nfunction sabelaScatterToY(view, box, y) {\n  return box.t + box.h / 2 - (y - view.cy) / view.uy;\n}\n\nfunction sabelaScatterFromX(view, box, px) {\n  return view.cx + (px - box.l - box.w / 2) * view.ux;\n}\n\nfunction sabelaScatterFromY(view, box, py) {\n  return view.cy - (py - box.t - box.h / 2) * view.uy;\n}\n\n// Zooms about a pixel, keeping the data point under the cursor where it is.\nfunction sabelaScatterZoom(view, box, px, py, factor) {\n  var dx = sabelaScatterFromX(view, box, px);\n  var dy = sabelaScatterFromY(view, box, py);\n  var zoomed = { ux: view.ux * factor, uy: view.uy * factor, cx: 0, cy: 0 };\n  zoomed.cx = dx - (px - box.l - box.w / 2) * zoomed.ux;\n  zoomed.cy = dy + (py - box.t - box.h / 2) * zoomed.uy;\n  return zoomed;\n}\n\nfunction sabelaScatterPan(view, dxPx, dyPx) {\n  return {\n    ux: view.ux,\n    uy: view.uy,\n    cx: view.cx - dxPx * view.ux,\n    cy: view.cy + dyPx * view.uy,\n  };\n}\n\nfunction sabelaScatterBounds(view, box) {\n  return {\n    minX: sabelaScatterFromX(view, box, box.l),\n    maxX: sabelaScatterFromX(view, box, box.l + box.w),\n    minY: sabelaScatterFromY(view, box, box.t + box.h),\n    maxY: sabelaScatterFromY(view, box, box.t),\n  };\n}\n\n// Tick values on a 1-2-5 ladder, about `target` of them across lo..hi.\nfunction sabelaScatterTicks(lo, hi, target) {\n  if (!(hi > lo)) return [lo];\n  var raw = (hi - lo) / Math.max(1, target);\n  var mag = Math.pow(10, Math.floor(Math.log(raw) / Math.LN10));\n  var norm = raw / mag;\n  var step = mag * (norm < 1.5 ? 1 : norm < 3 ? 2 : norm < 7 ? 5 : 10);\n  var out = [];\n  for (var v = Math.ceil(lo / step) * step; v <= hi + step * 1e-9; v += step) out.push(v);\n  return out;\n}\n\n// Enough decimals to tell neighbouring ticks apart, and no negative zero.\nfunction sabelaScatterTickLabel(v, step) {\n  var decimals = Math.max(0, Math.min(6, -Math.floor(Math.log(Math.abs(step)) / Math.LN10)));\n  var s = v.toFixed(decimals);\n  return /^-0(\\.0*)?$/.test(s) ? s.slice(1) : s;\n}\n\n// Winding test for the lasso, in pixel space.\nfunction sabelaScatterInPoly(px, py, poly) {\n  var c = false;\n  for (var i = 0, j = poly.length - 1; i < poly.length; j = i++) {\n    var xi = poly[i][0],\n      yi = poly[i][1],\n      xj = poly[j][0],\n      yj = poly[j][1];\n    if (yi > py !== yj > py && px < ((xj - xi) * (py - yi)) / (yj - yi) + xi) c = !c;\n  }\n  return c;\n}\n\n// Painting for the scatterSelect widget. Every function here takes a 2d\n// context plus the plot record scatter.js builds (box, view, projected pixel\n// arrays, colours, labels) and draws; none of them touch the DOM or the\n// selection. Sabela.Output.Scatter embeds this file between scatter-view.js\n// and scatter.js.\n\nvar SABELA_SCATTER_STOPS = [\n  [68, 1, 84],\n  [59, 82, 139],\n  [33, 145, 140],\n  [94, 201, 98],\n  [253, 231, 37],\n];\n\n// The viridis ramp at t in 0..1, as a css colour.\nfunction sabelaScatterRamp(t) {\n  if (t < 0) t = 0;\n  if (t > 1) t = 1;\n  var s = t * 4,\n    i = Math.floor(s),\n    f = s - i;\n  if (i >= 4) {\n    i = 3;\n    f = 1;\n  }\n  var a = SABELA_SCATTER_STOPS[i],\n    b = SABELA_SCATTER_STOPS[i + 1];\n  return (\n    'rgb(' +\n    Math.round(a[0] + (b[0] - a[0]) * f) +\n    ',' +\n    Math.round(a[1] + (b[1] - a[1]) * f) +\n    ',' +\n    Math.round(a[2] + (b[2] - a[2]) * f) +\n    ')'\n  );\n}\n\nvar SABELA_SCATTER_CAT_COLORS = [\n  '#a78bfa',\n  '#4fd1c5',\n  '#f6ad55',\n  '#60a5fa',\n  '#f472b6',\n  '#34d399',\n];\n\nfunction sabelaScatterCatColor(catIdx) {\n  var k = Math.max(0, Math.round(catIdx)) % SABELA_SCATTER_CAT_COLORS.length;\n  return SABELA_SCATTER_CAT_COLORS[k];\n}\n\nfunction sabelaScatterShapePath(c, shape, x, y, r) {\n  var k = Math.max(0, Math.round(shape)) % 4;\n  if (k === 1) {\n    var d = r * 1.18;\n    c.moveTo(x, y - d);\n    c.lineTo(x + d, y);\n    c.lineTo(x, y + d);\n    c.lineTo(x - d, y);\n    c.closePath();\n  } else if (k === 2) {\n    var h = r * 1.25;\n    c.moveTo(x, y - h);\n    c.lineTo(x + h * 0.95, y + h * 0.8);\n    c.lineTo(x - h * 0.95, y + h * 0.8);\n    c.closePath();\n  } else if (k === 3) {\n    var s = r * 0.92;\n    c.rect(x - s, y - s, s * 2, s * 2);\n  } else {\n    c.moveTo(x + r, y);\n    c.arc(x, y, r, 0, 6.283185307179586);\n  }\n}\n\nvar SABELA_SCATTER_FONT = \"'Lato', -apple-system, BlinkMacSystemFont, system-ui, sans-serif\";\n\nfunction sabelaScatterTheme() {\n  var root = typeof document !== 'undefined' && document.documentElement\n    ? getComputedStyle(document.documentElement)\n    : null;\n  var v = function (n, d) {\n    return (root && root.getPropertyValue(n) ? root.getPropertyValue(n) : d).trim();\n  };\n  return {\n    grid: v('--sabela-border', '#eeecec'),\n    axis: v('--sabela-input-border', '#dde2e7'),\n    dim: v('--sabela-dim', '#949aab'),\n    fg: v('--sabela-fg', '#696e7b'),\n    title: v('--sabela-fg-bright', '#4c5773'),\n  };\n}\n\n// Gridlines, axis rules and tick labels for whatever the view currently frames.\nfunction sabelaScatterPaintAxes(c, p) {\n  var t = sabelaScatterTheme();\n  var box = p.box;\n  var b = sabelaScatterBounds(p.view, box);\n  var xt = sabelaScatterTicks(b.minX, b.maxX, 6);\n  var yt = sabelaScatterTicks(b.minY, b.maxY, 5);\n  var xstep = xt.length > 1 ? xt[1] - xt[0] : 1;\n  var ystep = yt.length > 1 ? yt[1] - yt[0] : 1;\n  var i;\n  c.strokeStyle = t.grid;\n  c.lineWidth = 1;\n  c.beginPath();\n  for (i = 0; i < xt.length; i++) {\n    var gx = Math.round(sabelaScatterToX(p.view, box, xt[i])) + 0.5;\n    c.moveTo(gx, box.t);\n    c.lineTo(gx, box.t + box.h);\n  }\n  for (i = 0; i < yt.length; i++) {\n    var gy = Math.round(sabelaScatterToY(p.view, box, yt[i])) + 0.5;\n    c.moveTo(box.l, gy);\n    c.lineTo(box.l + box.w, gy);\n  }\n  c.stroke();\n  c.strokeStyle = t.axis;\n  c.beginPath();\n  c.moveTo(box.l + 0.5, box.t);\n  c.lineTo(box.l + 0.5, box.t + box.h + 0.5);\n  c.lineTo(box.l + box.w, box.t + box.h + 0.5);\n  c.stroke();\n  c.fillStyle = t.fg;\n  c.font = '11.5px ' + SABELA_SCATTER_FONT;\n  c.textAlign = 'center';\n  for (i = 0; i < xt.length; i++) {\n    var lx = sabelaScatterToX(p.view, box, xt[i]);\n    c.fillText(sabelaScatterTickLabel(xt[i], xstep), lx, box.t + box.h + 16);\n  }\n  c.textAlign = 'end';\n  for (i = 0; i < yt.length; i++) {\n    var ly = sabelaScatterToY(p.view, box, yt[i]);\n    c.fillText(sabelaScatterTickLabel(yt[i], ystep), box.l - 7, ly + 4);\n  }\n}\n\n// Title, axis names and the colour bar, all outside the clipped plot area.\nfunction sabelaScatterPaintLabels(c, p) {\n  var t = sabelaScatterTheme();\n  var box = p.box;\n  if (p.title) {\n    c.fillStyle = t.title;\n    c.font = '700 13px ' + SABELA_SCATTER_FONT;\n    c.textAlign = 'center';\n    c.fillText(p.title, p.w / 2, 17);\n  }\n  c.fillStyle = t.title;\n  c.font = '600 11.5px ' + SABELA_SCATTER_FONT;\n  c.textAlign = 'center';\n  if (p.xlab) c.fillText(p.xlab, box.l + box.w / 2, p.h - 6);\n  if (p.ylab) {\n    c.save();\n    c.translate(14, box.t + box.h / 2);\n    c.rotate(-Math.PI / 2);\n    c.fillText(p.ylab, 0, 0);\n    c.restore();\n  }\n  if (!p.hasC || p.isCat) return;\n  var bx = box.l + box.w + 18;\n  var grad = c.createLinearGradient(0, box.t, 0, box.t + box.h);\n  for (var s = 0; s <= 8; s++) {\n    grad.addColorStop(s / 8, sabelaScatterRamp(1 - s / 8));\n  }\n  c.fillStyle = grad;\n  c.fillRect(bx, box.t, 10, box.h);\n  c.fillStyle = t.fg;\n  c.font = '10px ' + SABELA_SCATTER_FONT;\n  c.textAlign = 'start';\n  c.fillText(String(+p.cmax.toFixed(1)), bx - 3, box.t - 3);\n  c.fillText(String(+p.cmin.toFixed(1)), bx - 3, box.t + box.h + 11);\n}\n\n// The points themselves: unselected at the caller's alpha, selected on top and\n// highlighted with a crisp ring, everything clipped to the plot box.\nfunction sabelaScatterPaintPoints(c, p) {\n  var box = p.box;\n  var minX = box.l - p.r - 3;\n  var maxX = box.l + box.w + p.r + 3;\n  var minY = box.t - p.r - 3;\n  var maxY = box.t + box.h + p.r + 3;\n  var tau = 6.283185307179586;\n  c.save();\n  c.beginPath();\n  c.rect(box.l, box.t, box.w, box.h);\n  c.clip();\n  c.globalAlpha = p.selected.size > 0 ? Math.min(p.alpha, 0.52) : p.alpha;\n  if (!p.hasC) {\n    c.fillStyle = p.colorOf(0);\n    c.beginPath();\n    for (var i = 0; i < p.n; i++) {\n      if (p.selected.has(i)) continue;\n      var x = p.xs[i];\n      var y = p.ys[i];\n      if (x < minX || x > maxX || y < minY || y > maxY) continue;\n      c.moveTo(x + p.r, y);\n      c.arc(x, y, p.r, 0, tau);\n    }\n    c.fill();\n  } else {\n    for (var j = 0; j < p.n; j++) {\n      if (p.selected.has(j)) continue;\n      var cx = p.xs[j];\n      var cy = p.ys[j];\n      if (cx < minX || cx > maxX || cy < minY || cy > maxY) continue;\n      c.fillStyle = p.colorOf(j);\n      c.beginPath();\n      if (p.isCat) sabelaScatterShapePath(c, p.shapeOf(j), cx, cy, p.r);\n      else c.arc(cx, cy, p.r, 0, tau);\n      c.fill();\n    }\n  }\n  c.globalAlpha = 1;\n  var sr = p.r + 1.1;\n  p.selected.forEach(function (k) {\n    var sx = p.xs[k];\n    var sy = p.ys[k];\n    if (sx < minX || sx > maxX || sy < minY || sy > maxY) return;\n    c.fillStyle = p.isCat ? p.colorOf(k) : p.selColor;\n    c.beginPath();\n    if (p.isCat) sabelaScatterShapePath(c, p.shapeOf(k), sx, sy, sr);\n    else c.arc(sx, sy, sr, 0, tau);\n    c.fill();\n    if (p.isCat) {\n      c.strokeStyle = '#ffffff';\n      c.lineWidth = 1.5;\n      c.stroke();\n    }\n  });\n  c.restore();\n}\n\n// scatterSelect widget renderer. Runs inside a cell's sandboxed output\n// iframe; reports the lasso selection to the editor via parent.postMessage,\n// where 22-widget-bridge.js POSTs it to /api/widget. The Haskell side\n// (Sabela.Output.Scatter) embeds this file and emits a sabelaScatter(cfg)\n// bootstrap call carrying the per-render data. Framing and zoom maths live in\n// scatter-view.js, painting in scatter-draw.js, both embedded just ahead.\nfunction sabelaScatter(cfg) {\n  var PTS = cfg.pts;\n  var CVAL = cfg.cval;\n  var cv = document.getElementById(cfg.elId);\n  if (!cv || !PTS.length) return;\n  var hasC = CVAL.length === PTS.length;\n  var N = PTS.length;\n\n  var cmin = Infinity,\n    cmax = -Infinity;\n  var distinctC = {};\n  var distinctCount = 0;\n  var allIntC = hasC;\n  for (var i = 0; hasC && i < N; i++) {\n    var cvv = CVAL[i];\n    if (cvv < cmin) cmin = cvv;\n    if (cvv > cmax) cmax = cvv;\n    if (!Number.isInteger(cvv) || cvv < 0 || cvv > 5) allIntC = false;\n    else if (!distinctC[cvv]) {\n      distinctC[cvv] = true;\n      distinctCount++;\n    }\n  }\n  var isCat = hasC && allIntC && distinctCount >= 2 && distinctCount <= 6;\n  if (cmin === cmax) {\n    cmin -= 1;\n    cmax += 1;\n  }\n\n  var box = { l: cfg.ylab ? 58 : 44, t: cfg.title ? 26 : 12 };\n  box.w = cfg.w - box.l - (hasC && !isCat ? 56 : 18);\n  box.h = cfg.h - box.t - (cfg.xlab ? 44 : 28);\n\n  var DX = new Float64Array(N),\n    DY = new Float64Array(N);\n  for (var i = 0; i < N; i++) {\n    DX[i] = PTS[i][0];\n    DY[i] = PTS[i][1];\n  }\n\n  // Explicit bounds are the caller's frame; otherwise the bulk of the cloud\n  // sets it, so a few stragglers cannot shrink everything else to a dot.\n  var xr = cfg.xb ? cfg.xb.slice() : sabelaScatterPad(sabelaScatterRobustRange(DX, true), 0.04);\n  var yr = cfg.yb ? cfg.yb.slice() : sabelaScatterPad(sabelaScatterRobustRange(DY, true), 0.04);\n  var home = sabelaScatterFit(box, xr, yr, !!cfg.eq);\n\n  var plot = {\n    box: box,\n    view: { ux: home.ux, uy: home.uy, cx: home.cx, cy: home.cy },\n    n: N,\n    xs: new Float64Array(N),\n    ys: new Float64Array(N),\n    selected: new Set(cfg.sel),\n    isCat: isCat,\n    colorOf: function (i) {\n      if (!hasC) return cfg.color;\n      return isCat\n        ? sabelaScatterCatColor(CVAL[i])\n        : sabelaScatterRamp((CVAL[i] - cmin) / (cmax - cmin));\n    },\n    shapeOf: function (i) {\n      return isCat ? CVAL[i] : 0;\n    },\n    r: cfg.r,\n    alpha: cfg.alpha,\n    selColor: cfg.selColor,\n    title: cfg.title,\n    xlab: cfg.xlab,\n    ylab: cfg.ylab,\n    hasC: hasC,\n    cmin: cmin,\n    cmax: cmax,\n    w: cfg.w,\n    h: cfg.h,\n  };\n\n  // A backing store at device resolution, with every coordinate below still in\n  // CSS pixels: the difference is what makes text and dots crisp on a HiDPI\n  // screen rather than an upscaled 1x image.\n  var dpr = Math.max(1, Math.min(3, window.devicePixelRatio || 1));\n  var base = document.createElement('canvas');\n  cv.width = base.width = Math.round(cfg.w * dpr);\n  cv.height = base.height = Math.round(cfg.h * dpr);\n  cv.style.width = cfg.responsive ? '100%' : cfg.w + 'px';\n  cv.style.height = cfg.responsive ? 'auto' : cfg.h + 'px';\n  var ctx = cv.getContext('2d');\n  var bctx = base.getContext('2d');\n  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);\n  bctx.setTransform(dpr, 0, 0, dpr, 0, 0);\n\n  function drawBase() {\n    for (var i = 0; i < N; i++) {\n      plot.xs[i] = sabelaScatterToX(plot.view, box, DX[i]);\n      plot.ys[i] = sabelaScatterToY(plot.view, box, DY[i]);\n    }\n    bctx.clearRect(0, 0, cfg.w, cfg.h);\n    sabelaScatterPaintAxes(bctx, plot);\n    sabelaScatterPaintPoints(bctx, plot);\n    sabelaScatterPaintLabels(bctx, plot);\n  }\n\n  function repaint(poly) {\n    ctx.clearRect(0, 0, cfg.w, cfg.h);\n    ctx.drawImage(base, 0, 0, cfg.w, cfg.h);\n    if (!poly || poly.length < 2) return;\n    ctx.beginPath();\n    ctx.moveTo(poly[0][0], poly[0][1]);\n    for (var i = 1; i < poly.length; i++) ctx.lineTo(poly[i][0], poly[i][1]);\n    ctx.closePath();\n    ctx.save();\n    ctx.globalAlpha = 0.12;\n    ctx.fillStyle = cfg.selColor;\n    ctx.fill();\n    ctx.restore();\n    ctx.strokeStyle = cfg.selColor;\n    ctx.lineWidth = 1.5;\n    ctx.stroke();\n  }\n\n  // Zoom and pan arrive faster than the screen refreshes, so coalesce redraws.\n  var frame = 0;\n  function redraw() {\n    if (frame) return;\n    frame = requestAnimationFrame(function () {\n      frame = 0;\n      drawBase();\n      repaint(null);\n    });\n  }\n\n  function onPlot(i) {\n    return (\n      plot.xs[i] >= box.l &&\n      plot.xs[i] <= box.l + box.w &&\n      plot.ys[i] >= box.t &&\n      plot.ys[i] <= box.t + box.h\n    );\n  }\n\n  // Pointer position in CSS pixels, which is the space every draw works in\n  // even when the iframe has scaled the canvas down.\n  function pt(e) {\n    var r = cv.getBoundingClientRect();\n    return [((e.clientX - r.left) * cfg.w) / r.width, ((e.clientY - r.top) * cfg.h) / r.height];\n  }\n\n  var targetOrigin =\n    window.location && window.location.origin && window.location.origin !== 'null'\n      ? window.location.origin\n      : '*';\n\n  function post(idx) {\n    if (typeof cfg.onSelect === 'function') {\n      cfg.onSelect(idx);\n      return;\n    }\n    parent.postMessage(\n      { type: 'widget', cellId: cfg.cid, name: cfg.name, value: '[' + idx.join(',') + ']' },\n      targetOrigin\n    );\n  }\n\n  // Two-tier stateless widget bridge: 60fps drag/lasso stays local; committed\n  // view/selection is lifted to host `widgetUi` and hydrated on reload.\n  function commitUi() {\n    if (parent === window) return;\n    parent.postMessage(\n      {\n        type: 'widgetUiCommit',\n        cellId: cfg.cid,\n        widgetId: cfg.elId,\n        kind: 'scatter',\n        state: {\n          view: { ux: plot.view.ux, uy: plot.view.uy, cx: plot.view.cx, cy: plot.view.cy },\n          selected: Array.from(plot.selected),\n        },\n      },\n      targetOrigin\n    );\n  }\n\n  function hydrateUi(ui) {\n    if (!ui || typeof ui !== 'object') return;\n    if (\n      ui.view &&\n      isFinite(ui.view.ux) &&\n      isFinite(ui.view.uy) &&\n      isFinite(ui.view.cx) &&\n      isFinite(ui.view.cy)\n    ) {\n      plot.view = { ux: ui.view.ux, uy: ui.view.uy, cx: ui.view.cx, cy: ui.view.cy };\n    }\n    if (Array.isArray(ui.selected)) {\n      plot.selected = new Set(ui.selected.filter(function (i) { return i >= 0 && i < N; }));\n    }\n    drawBase();\n    repaint(null);\n  }\n\n  if (cfg.uiState) hydrateUi(cfg.uiState);\n  else {\n    drawBase();\n    repaint(null);\n  }\n\n  if (parent !== window) {\n    if (!window._sabelaScatterHydrators) {\n      window._sabelaScatterHydrators = {};\n      window.addEventListener('message', function (e) {\n        if (e.source !== parent) return;\n        var d = e.data;\n        if (!d || d.type !== 'widgetHydrate' || d.kind !== 'scatter') return;\n        var fn = window._sabelaScatterHydrators[d.widgetId];\n        if (fn) fn(d.state);\n      });\n    }\n    window._sabelaScatterHydrators[cfg.elId] = hydrateUi;\n    parent.postMessage(\n      { type: 'widgetReady', cellId: cfg.cid, widgetId: cfg.elId, kind: 'scatter' },\n      targetOrigin\n    );\n  }\n\n  var mode = null,\n    poly = [],\n    last = null,\n    zoomCommit = 0;\n  cv.addEventListener('contextmenu', function (e) {\n    e.preventDefault();\n  });\n  cv.addEventListener('pointerdown', function (e) {\n    if (e.button !== 0 && e.button !== 2) return;\n    mode = e.button === 2 || e.shiftKey ? 'pan' : 'lasso';\n    last = pt(e);\n    poly = mode === 'lasso' ? [last] : [];\n    cv.setPointerCapture(e.pointerId);\n    e.preventDefault();\n  });\n  cv.addEventListener('pointermove', function (e) {\n    if (!mode) return;\n    var p = pt(e);\n    if (mode === 'pan') {\n      plot.view = sabelaScatterPan(plot.view, p[0] - last[0], p[1] - last[1]);\n      last = p;\n      redraw();\n    } else {\n      poly.push(p);\n      repaint(poly);\n    }\n    e.preventDefault();\n  });\n  cv.addEventListener('pointerup', function (e) {\n    if (!mode) return;\n    var wasPan = mode === 'pan';\n    var lassoed = mode === 'lasso' && poly.length >= 3;\n    mode = null;\n    if (wasPan) {\n      commitUi();\n      return;\n    }\n    if (!lassoed) {\n      repaint(null);\n      return;\n    }\n    var idx = [];\n    for (var i = 0; i < N; i++) {\n      if (onPlot(i) && sabelaScatterInPoly(plot.xs[i], plot.ys[i], poly)) idx.push(i);\n    }\n    plot.selected = new Set(idx);\n    drawBase();\n    repaint(null);\n    post(idx);\n    commitUi();\n  });\n  cv.addEventListener(\n    'wheel',\n    function (e) {\n      var p = pt(e);\n      var next = sabelaScatterZoom(plot.view, box, p[0], p[1], Math.pow(1.0015, e.deltaY));\n      if (next.ux < home.ux / 5000 || next.ux > home.ux * 200) return;\n      plot.view = next;\n      redraw();\n      clearTimeout(zoomCommit);\n      zoomCommit = setTimeout(commitUi, 150);\n      e.preventDefault();\n    },\n    { passive: false }\n  );\n  cv.addEventListener('dblclick', function () {\n    plot.view = { ux: home.ux, uy: home.uy, cx: home.cx, cy: home.cy };\n    plot.selected = new Set();\n    redraw();\n    post([]);\n    commitUi();\n  });\n\n  return {\n    zoomBy: function (factor) {\n      var next = sabelaScatterZoom(plot.view, box, box.l + box.w / 2, box.t + box.h / 2, factor);\n      if (next.ux < home.ux / 5000 || next.ux > home.ux * 200) return;\n      plot.view = next;\n      redraw();\n      commitUi();\n    },\n    resetView: function () {\n      plot.view = { ux: home.ux, uy: home.uy, cx: home.cx, cy: home.cy };\n      redraw();\n      commitUi();\n    },\n    clearSelection: function () {\n      plot.selected = new Set();\n      drawBase();\n      repaint(null);\n      post([]);\n      commitUi();\n    },\n  };\n}\n";
// ── Shared MIME-aware output rendering ───────────────────────────
// Pure renderer shared by the editor (07-output.js) and the WASM-mode
// share runtime (sabela-wasm-run.js) so browser output matches the editor.
// Runtime globals it relies on are provided by whichever page hosts it:
//   iframeBaseStyle()        — editor: 19-theme.js; wasm-run: its own shim
//   renderMathInMarkdown()   — editor: 17-render-prose.js; wasm-run: shim
//   _activeTextInput         — editor only; wasm-run leaves it undefined
//   marked, katex            — loaded from CDN on every hosting page
function isWidgetHtml(html) {
  return (
    typeof html === 'string' &&
    (/sabela(?:Slider|Dropdown|Checkbox|TextInput|Button)\(\{/.test(html) ||
      html.includes('class="sabela-anywidget"') ||
      html.includes('sabelaUi({'))
  );
}

function mergeOutputs(outputs) {
  const merged = [];
  for (const item of outputs) {
    const last = merged[merged.length - 1];
    if (
      last &&
      last.oiMime === item.oiMime &&
      item.oiMime === 'text/html' &&
      isWidgetHtml(last.oiOutput) === isWidgetHtml(item.oiOutput)
    ) {
      merged[merged.length - 1] = {
        oiMime: item.oiMime,
        oiOutput: last.oiOutput + '\n' + item.oiOutput,
      };
    } else {
      merged.push({ ...item });
    }
  }
  return merged;
}

// Tight CSP inside rendered cell output iframes: allows chart/widget rendering
// while blocking direct fetch/EventSource/form exfiltration and <base>/plugin abuse.
const OUTPUT_IFRAME_CSP =
  '<meta http-equiv="Content-Security-Policy" content="' +
  "default-src 'self' data: blob:; " +
  "script-src 'self' 'unsafe-inline' 'unsafe-eval' blob: https://cdnjs.cloudflare.com https://cdn.jsdelivr.net https://esm.sh; " +
  "style-src 'self' 'unsafe-inline' https://cdn.jsdelivr.net https://fonts.googleapis.com; " +
  "font-src 'self' data: https://cdn.jsdelivr.net https://fonts.gstatic.com; " +
  "img-src 'self' data: blob: https:; " +
  "connect-src 'none'; form-action 'none'; base-uri 'none'; object-src 'none'" +
  '">';

const OUTPUT_MODEL_VIEWER_CSP =
  '<meta http-equiv="Content-Security-Policy" content="' +
  "default-src 'self' data: blob:; " +
  "script-src 'self' 'unsafe-inline' 'unsafe-eval' blob: https://cdnjs.cloudflare.com https://cdn.jsdelivr.net https://esm.sh https://ajax.googleapis.com; " +
  "style-src 'self' 'unsafe-inline' https://cdn.jsdelivr.net https://fonts.googleapis.com; " +
  "font-src 'self' data: https://cdn.jsdelivr.net https://fonts.gstatic.com; " +
  "img-src 'self' data: blob: https:; " +
  "connect-src data: blob: https://raw.githubusercontent.com https://ajax.googleapis.com; " +
  "form-action 'none'; base-uri 'none'; object-src 'none'" +
  '">';

const OUTPUT_HEIGHT_REPORTER =
  '<scr' +
  'ipt>(function(){var l=0;function r(){try{var b=document.body;var h=b?Math.ceil(Math.max(b.scrollHeight,b.offsetHeight)):0;if(!h||h===l)return;l=h;parent.postMessage({type:"sabelaResize",height:h},"*")}catch(e){}}window.__sabelaReportHeight=r;if(document.readyState==="loading")document.addEventListener("DOMContentLoaded",r);else r();window.addEventListener("load",r);setTimeout(r,60);if(window.ResizeObserver&&document.body)new ResizeObserver(r).observe(document.body)})();</scr' +
  'ipt>';

function buildOutputSrcdoc(content) {
  const csp =
    typeof content === 'string' && content.includes('<model-viewer')
      ? OUTPUT_MODEL_VIEWER_CSP
      : OUTPUT_IFRAME_CSP;
  return '<meta charset="utf-8">' + csp + iframeBaseStyle() + content + OUTPUT_HEIGHT_REPORTER;
}

// The editor loads output through /sandbox-frame (19b-sandbox-frame.js); hosts
// without that route (WASM playground, shared notebooks) use a plain srcdoc.
function loadOutputFrame(iframe, content, onDone) {
  const doc = buildOutputSrcdoc(content);
  if (!window.__SABELA_WASM_BACKEND__ && typeof loadSandboxFrame === 'function') {
    return loadSandboxFrame(iframe, doc, onDone);
  }
  if (onDone) iframe.addEventListener('load', onDone, { once: true });
  iframe.srcdoc = doc;
}

const SANITIZE_DROP_TAGS = new Set([
  'script',
  'iframe',
  'object',
  'embed',
  'applet',
  'base',
  'meta',
  'link',
  'form',
  'input',
  'button',
  'textarea',
  'select',
  'foreignobject',
]);
const SANITIZE_URL_ATTRS = new Set(['href', 'src', 'xlink:href', 'action', 'poster', 'background']);
const SANITIZE_DANGEROUS_CSS = /@import|url\s*\(|expression\s*\(|javascript:|vbscript:|behavior\s*:/i;

function isUnsafeUrl(val) {
  const norm = String(val || '')
    .replace(/[\u0000-\u0020]+/g, '')
    .toLowerCase();
  if (norm.startsWith('javascript:') || norm.startsWith('vbscript:')) return true;
  if (norm.startsWith('data:')) {
    return !/^data:image\/(?:png|jpe?g|gif|webp);base64,/i.test(norm);
  }
  return false;
}

function sanitizeDomTree(root) {
  const toRemove = [];
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_ELEMENT);
  let node = walker.nextNode();
  while (node) {
    const tag = node.tagName.toLowerCase();
    if (SANITIZE_DROP_TAGS.has(tag)) {
      toRemove.push(node);
    } else if (tag === 'style' && SANITIZE_DANGEROUS_CSS.test(node.textContent || '')) {
      toRemove.push(node);
    } else {
      for (const attr of Array.from(node.attributes)) {
        const name = attr.name.toLowerCase();
        if (name.startsWith('on') || name === 'srcdoc' || name === 'formaction') {
          node.removeAttribute(attr.name);
        } else if (SANITIZE_URL_ATTRS.has(name) && isUnsafeUrl(attr.value)) {
          node.removeAttribute(attr.name);
        } else if (name === 'style' && SANITIZE_DANGEROUS_CSS.test(attr.value)) {
          node.removeAttribute(attr.name);
        }
      }
    }
    node = walker.nextNode();
  }
  for (const el of toRemove) el.remove();
}

function sanitizeHtml(html) {
  const tpl = document.createElement('template');
  tpl.innerHTML = String(html == null ? '' : html);
  sanitizeDomTree(tpl.content);
  const box = document.createElement('div');
  box.appendChild(tpl.content);
  return box.innerHTML;
}

function widgetSkeleton(html) {
  if (!isWidgetHtml(html)) return null;
  return html
    .replace(
      /(sabela(?:Slider|Dropdown|Checkbox|TextInput)\(\{[^}]*?),(?:value|checked):[^}]+(\}\);)/g,
      '$1$2'
    )
    .replace(
      /(<script type="application\/json" class="sabela-aw-(?:state|props)">)[\s\S]*?(<\/script>)/g,
      '$1$2'
    );
}

function extractAnyWidgetSync(html) {
  if (typeof html !== 'string' || !html.includes('class="sabela-anywidget"')) return [];
  const updates = [];
  const re =
    /data-aw-name="([^"]+)"[\s\S]*?<script type="application\/json" class="sabela-aw-state">([\s\S]*?)<\/script>\s*<script type="application\/json" class="sabela-aw-props">([\s\S]*?)<\/script>/g;
  let m;
  while ((m = re.exec(html)) !== null) {
    try {
      updates.push({ name: m[1], state: JSON.parse(m[2]), props: JSON.parse(m[3]) });
    } catch (_e) {}
  }
  return updates;
}

function registerFrame(iframe, cellId) {
  if (typeof registerOutputFrame !== 'function') return;
  registerOutputFrame(iframe, cellId);
}

function renderHtmlOutput(container, content) {
  container.className = 'cell-output mime-html';
  const frames = Array.from(container.querySelectorAll('iframe'));
  const live = frames.find((f) => f.dataset.staging !== '1') || null;
  const nextGen = (container._frameGen || 0) + 1;
  container._frameGen = nextGen;
  for (const old of frames) {
    if (old.dataset.staging === '1') {
      if (old._swapTimer) clearTimeout(old._swapTimer);
      old.remove();
    }
  }
  if (!live) {
    const iframe = document.createElement('iframe');
    iframe.setAttribute('sandbox', 'allow-scripts');
    iframe.style.height = '80px';
    iframe.dataset.lastContent = content;
    container.appendChild(iframe);
    registerFrame(iframe, container.dataset.cellId);
    loadOutputFrame(iframe, content, () => registerFrame(iframe, container.dataset.cellId));
    return;
  }
  // A widget-only iframe whose only change is its current value keeps its live
  // DOM so dragging a slider never loses pointer capture or flashes blank.
  const prevSkel = widgetSkeleton(live.dataset.lastContent);
  if (prevSkel !== null && prevSkel === widgetSkeleton(content)) {
    live.dataset.lastContent = content;
    const updates = extractAnyWidgetSync(content);
    if (updates.length && live.contentWindow) {
      try {
        live.contentWindow.postMessage({ type: 'sabelaModelSync', updates }, '*');
      } catch (_e) {}
    }
    return;
  }
  // Double-buffer HTML updates: render into a hidden staging iframe while the
  // live iframe stays painted at its current height, then swap atomically on load.
  const staging = document.createElement('iframe');
  staging.setAttribute('sandbox', 'allow-scripts');
  staging.dataset.staging = '1';
  staging.dataset.lastContent = content;
  const prevH = live.style.height || (live.offsetHeight ? live.offsetHeight + 'px' : '80px');
  Object.assign(staging.style, {
    height: prevH, position: 'absolute', top: '0', left: '0',
    width: '100%', visibility: 'hidden', pointerEvents: 'none',
  });
  container.appendChild(staging);
  registerFrame(staging, container.dataset.cellId);
  let committed = false;
  const commit = () => {
    if (committed) return;
    committed = true;
    if (staging._swapTimer) { clearTimeout(staging._swapTimer); staging._swapTimer = null; }
    if (container._frameGen !== nextGen) { staging.remove(); return; }
    delete staging.dataset.staging;
    Object.assign(staging.style, {
      position: '', top: '', left: '', width: '', visibility: '', pointerEvents: '',
    });
    if (live.parentNode === container) live.remove();
    registerFrame(staging, container.dataset.cellId);
  };
  staging._swapTimer = setTimeout(commit, 1500);
  loadOutputFrame(staging, content, () => {
    registerFrame(staging, container.dataset.cellId);
    commit();
  });
}

function swapOutputImage(container, className, nextSrc, alt) {
  const existing = container.className === className && container.querySelector('img');
  const gen = (container._imgGen || 0) + 1;
  container._imgGen = gen;
  if (!existing) {
    container.innerHTML = '';
    container.className = className;
    const img = document.createElement('img');
    if (alt) img.alt = alt;
    img.src = nextSrc;
    container.appendChild(img);
    return;
  }
  if (existing.src === nextSrc) return;
  if (typeof Image === 'undefined') {
    existing.src = nextSrc;
    return;
  }
  const preloader = new Image();
  let applied = false;
  const apply = () => {
    if (applied || container._imgGen !== gen) return;
    applied = true;
    existing.src = nextSrc;
  };
  preloader.onload = apply;
  preloader.onerror = apply;
  preloader.src = nextSrc;
  if (typeof preloader.decode === 'function') {
    preloader.decode().then(apply, apply);
  }
}

function renderMimeOutput(container, content, mime) {
  if (mime === 'text/html') {
    renderHtmlOutput(container, content);
  } else if (mime === 'text/markdown') {
    container.innerHTML = '';
    container.className = 'cell-output mime-markdown';
    // Render KaTeX before marked so $$...$$/$...$ survive marked's
    // underscore/star handling; code spans are protected so dollar signs
    // inside them are never treated as math delimiters.
    const md = renderMathInMarkdown(content);
    container.innerHTML = sanitizeHtml(marked.parse(md));
    container.querySelectorAll('table').forEach((t) => {
      const w = document.createElement('div');
      w.className = 'table-wrapper';
      t.parentNode.insertBefore(w, t);
      w.appendChild(t);
    });
  } else if (mime === 'image/svg+xml') {
    swapOutputImage(
      container,
      'cell-output mime-svg',
      'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(content),
      'SVG output'
    );
  } else if (mime.startsWith('image/') && mime.includes('base64')) {
    const mimeClean = mime.replace(';base64', '').trim();
    if (/^image\/[a-z0-9.+-]+$/i.test(mimeClean)) {
      swapOutputImage(
        container,
        'cell-output mime-image',
        `data:${mimeClean};base64,${content.trim()}`,
        ''
      );
    } else {
      container.innerHTML = '';
      container.className = 'cell-output mime-image';
    }
  } else if (mime === 'application/json') {
    container.innerHTML = '';
    container.className = 'cell-output mime-json';
    try {
      container.textContent = JSON.stringify(JSON.parse(content), null, 2);
    } catch {
      container.textContent = content;
    }
  } else if (mime === 'text/latex') {
    container.innerHTML = '';
    container.className = 'cell-output mime-latex';
    try {
      katex.render(content, container, { displayMode: true, throwOnError: false });
    } catch (e) {
      container.textContent = content;
    }
  } else {
    container.innerHTML = '';
    container.className = 'cell-output';
    container.textContent = content;
  }
}
// sabela-wasm-run.js — in-browser MicroHs runtime for WASM-mode shares.
//
// Runs on a published share's static export page. The page has, right after
// <body>: an inert source island
//   <script type="application/notebook+markdown" id="sabela-nb-source"
//           data-slug="…">…HTML-escaped markdown…</script>
// a defer-loaded reference to this file, and window.SABELA_WASM_SLUG.
//
// This file is a plain (non-module) script: all partials share one global
// scope, exactly like the editor bundles. It REUSES the shared MIME renderer
// (renderMimeOutput / mergeOutputs, concatenated ahead of these partials).
//
// ── MicroHs embed: the ONE place the real artifact is named ──────────────
// The ~2.6MB emscripten/web build of MicroHs (0.16.5.0, augustss's web-mhs) is
// a single self-contained file — wasm + base library are INLINED, no .wasm/.data
// companions. It is a vendored binary (gitignored), dropped at static/mhs-embed.js
// and served by the hub at /_hub/assets/mhs-embed.js.
//
// GLOBAL-MODULE CONTRACT (not a MODULARIZE factory): the embed begins with
//   var Module = typeof Module != "undefined" ? Module : {};
// so it ADOPTS a `Module` you set up BEFORE its <script> loads. We run it as ONE
// persistent interactive `mhsi` REPL (Module.arguments=[]): base loads once, then
// each input evaluates in ~90ms (vs ~2s re-instantiating `mhs -r` per run). See
// 03-mhs-engine.js for the session + the non-obvious requirement that its iframe
// stay RENDERED (real area, not display:none) or Chrome throttles it and the
// REPL stalls.
const MHS_EMBED = {
  // URL the runtime lazy-injects to boot the session.
  url: '/_hub/assets/mhs-embed.js',
  // Optional precompiled MicroHs .pkg containing Sabela.Display/Picture/Widgets
  // (built with native `mhs -Psabela-prelude-0.1.0`). When absent, the runtime
  // compiles from the embedded .hs sources lazily.
  preludePkgUrl: '/_hub/assets/sabela-prelude.pkg',
  // Optional JSON bundle of extra MicroHs .hs packages (e.g. dataframe-mhs,
  // granite, containers) and datasets mounted into Module.FS at boot.
  packagesUrl: '/_hub/assets/mhs-packages.json',
  // CWD the base library is found relative to; preRun must chdir here.
  home: '/home/web_user',
};

// Packages currently available inside the MicroHs WASM session. Starts with the
// embedded packages and grows when mhs-packages.json or #sabela-wasm-files loads.
const WASM_BUNDLED_PACKAGES = new Set(['base', 'canvhs']);

// Signatures that mean "MicroHs cannot run this — needs full Sabela". Matched
// against REPL stderr. Kept conservative: a bare "undefined value" is a normal
// transient in a stateful REPL (a name not yet fed), NOT a reason to fork.
const UNSUPPORTED_STDERR = [
  /module .* not found/i,
  /cannot find module/i,
  /could not (find|load) module/i,
  /TemplateHaskell/i,
];
const UNSUPPORTED_IMPORTS = [
  { re: /^\s*import\s+(qualified\s+)?Data\.Map\b/m, pkg: 'containers' },
  { re: /^\s*import\s+(qualified\s+)?Data\.Set\b/m, pkg: 'containers' },
  { re: /^\s*import\s+(qualified\s+)?System\.Random\b/m, pkg: 'random' },
  { re: /^\s*import\s+(qualified\s+)?Control\.Monad\.State\b/m, pkg: 'mtl' },
  { re: /^\s*import\s+(qualified\s+)?Data\.Vector\b/m, pkg: 'vector' },
];
// A `-- cabal:` metadata header; allowed if every listed build-depends package
// is present in WASM_BUNDLED_PACKAGES.
const CABAL_META = /^\s*--\s*cabal:/m;

// Load optional mhs-packages.json + inline #sabela-wasm-files into Module.FS.
async function loadWasmBundledAssets(mountFiles, mountPkgModules) {
  const apply = (pkg) => {
    if (!pkg || typeof pkg !== 'object') return;
    if (Array.isArray(pkg.packages)) {
      for (const p of pkg.packages) WASM_BUNDLED_PACKAGES.add(String(p).toLowerCase());
    }
    if (Array.isArray(pkg.precompiledModules) && typeof mountPkgModules === 'function') {
      mountPkgModules(pkg.precompiledModules, pkg.precompiledPkg || 'sabela-prelude-0.1.0.pkg');
    }
    if (pkg.files) mountFiles(pkg.files);
    if (pkg.datasets) mountFiles(pkg.datasets);
  };
  if (typeof fetch === 'function' && MHS_EMBED.packagesUrl) {
    try {
      const resp = await fetch(MHS_EMBED.packagesUrl, { credentials: 'same-origin' });
      if (resp.ok) apply(await resp.json());
    } catch (_e) {
      // Optional asset — ignore when absent.
    }
  }
  const inline = typeof document !== 'undefined' && document.getElementById('sabela-wasm-files');
  if (inline && inline.textContent) {
    try {
      apply(JSON.parse(inline.textContent));
    } catch (_e) {
      // Ignore malformed inline island.
    }
  }
}
// ── Source island: read + parse the notebook markdown ────────────────────

// The hub HTML-escapes the markdown before embedding it in the <script> island
// (so a cell containing </script> or & can't break out). A <script> element's
// .textContent is RAW — the parser does NOT decode entities inside it — so we
// must reverse the escaping ourselves, or source like `a && b` arrives as
// `a &amp;&amp; b` and fails to compile. The textarea/innerHTML round-trip is the
// browser's own entity decoder.
function decodeEntities(s) {
  const ta = document.createElement('textarea');
  ta.innerHTML = s;
  return ta.value;
}
function readSourceIsland() {
  const el = document.getElementById('sabela-nb-source');
  if (!el) return { source: '', slug: resolveSlug(null) };
  return { source: decodeEntities(el.textContent || ''), slug: resolveSlug(el) };
}

// Slug from window.SABELA_WASM_SLUG, falling back to the island's data-slug.
function resolveSlug(islandEl) {
  if (typeof window !== 'undefined' && window.SABELA_WASM_SLUG) {
    return String(window.SABELA_WASM_SLUG);
  }
  return (islandEl && islandEl.getAttribute('data-slug')) || '';
}

// Parse fenced ```haskell blocks into ordered cells. A cell is { index, code }.
// Only haskell/hs fences become runnable cells; prose and other languages are
// ignored (the export DOM already renders them). Mirrors the notebook format:
// code blocks become executable cells.
function parseHaskellCells(source) {
  const lines = source.split('\n');
  const cells = [];
  let inFence = false;
  let buf = [];
  for (const line of lines) {
    const open = line.match(/^\s*```+\s*([A-Za-z0-9_+-]*)\s*$/);
    if (!inFence && open) {
      const lang = (open[1] || '').toLowerCase();
      if (lang === 'haskell' || lang === 'hs') {
        inFence = true;
        buf = [];
      }
      continue;
    }
    if (inFence && /^\s*```+\s*$/.test(line)) {
      inFence = false;
      const code = buf.join('\n');
      if (code.trim()) cells.push({ index: cells.length, code });
      buf = [];
      continue;
    }
    if (inFence) buf.push(line);
  }
  return cells;
}
// ── MicroHs Sabela.Display prelude + MIME output parser ──────────────────
//
// Preloaded into the MicroHs WASM virtual FS at /home/web_user/Sabela/Display.hs
// and imported into the persistent mhsi session on boot and after :clear.
//
// `Rich` implements `Show` by emitting Sabela's `<!-- MIME:... -->` envelope,
// so bare expression cells like `svg "<svg ...>"` or `table hs rows` render
// richly in mhsi (which lacks GHCi's `-interactive-print`) without needing an
// explicit `display` call.

const SABELA_DISPLAY_HS = [
  'module Sabela.Display (',
  '  Display(..), Rich(..),',
  '  md, html, svg, latex, json, png, jpeg, table, tableOf',
  ') where',
  '',
  'class Display a where',
  '  display :: a -> IO ()',
  '',
  'instance Display Int where display = print',
  'instance Display Integer where display = print',
  'instance Display Double where display = print',
  'instance Display Bool where display = print',
  'instance Display [Char] where display = print',
  '',
  'data Rich = Rich String String',
  '',
  'formatMime_ :: String -> String -> String',
  'formatMime_ t c = "<!-- MIME:" ++ t ++ " -->\\n" ++ c ++ "\\n<!-- MIME:text/plain -->"',
  '',
  'instance Show Rich where',
  '  show (Rich mime content) = formatMime_ mime content',
  '',
  'instance Display Rich where',
  '  display (Rich mime content) = putStrLn (formatMime_ mime content)',
  '',
  'md, html, svg, latex, json :: String -> Rich',
  'md = Rich "text/markdown"',
  'html = Rich "text/html"',
  'svg = Rich "image/svg+xml"',
  'latex = Rich "text/latex"',
  'json = Rich "application/json"',
  '',
  'png, jpeg :: String -> Rich',
  'png = Rich "image/png;base64"',
  'jpeg = Rich "image/jpeg;base64"',
  '',
  'escHtml_ :: String -> String',
  'escHtml_ = concatMap esc',
  '  where',
  "    esc '<' = \"&lt;\"",
  "    esc '>' = \"&gt;\"",
  "    esc '&' = \"&amp;\"",
  "    esc '\"' = \"&quot;\"",
  '    esc c = [c]',
  '',
  'table :: [String] -> [[String]] -> Rich',
  'table hs rs = tableOf hs (take 1000 rs) (length rs)',
  '',
  'tableOf :: [String] -> [[String]] -> Int -> Rich',
  'tableOf hs rows total = html $',
  '  "<style>table.st{border-collapse:collapse;width:100%;font-size:12px}" ++',
  '  "table.st th,table.st td{border:1px solid var(--sabela-border,#e2e2ea);padding:4px 8px;text-align:left}" ++',
  '  "table.st th{background:var(--sabela-raised,#f4f7f9);font-weight:600}" ++',
  '  ".st-meta{font-size:11px;color:var(--sabela-dim,#949aab);margin-top:4px}</style>" ++',
  '  "<table class=\\"st\\"><thead><tr>" ++ concatMap (\\h -> "<th>" ++ escHtml_ h ++ "</th>") hs ++',
  '  "</tr></thead><tbody>" ++',
  '  concatMap (\\r -> "<tr>" ++ concatMap (\\c -> "<td>" ++ escHtml_ c ++ "</td>") r ++ "</tr>") rows ++',
  '  "</tbody></table>" ++',
  '  (if total > length rows then "<div class=\\"st-meta\\">Showing " ++ show (length rows) ++ " of " ++ show total ++ " rows</div>" else "")',
].join('\n');

// Match Sabela.Output.parseMarker: `<!-- MIME:type -->` or `---MIME:type---`.
function parseMimeMarker(line) {
  const s = line.trim();
  if (s.startsWith('<!-- MIME:') && s.endsWith(' -->')) {
    const m = s.slice('<!-- MIME:'.length, -' -->'.length).trim();
    return m || null;
  }
  if (s.startsWith('---MIME:') && s.endsWith('---')) {
    const m = s.slice('---MIME:'.length, -'---'.length).trim();
    return m || null;
  }
  return null;
}

// Split raw stdout into [{ oiMime, oiOutput }] blocks, mirroring
// Sabela.Output.parseMimeOutputs. Empty/whitespace-only blocks are dropped.
function parseMimeOutputs(raw) {
  if (!raw) return [];
  const lines = raw.replace(/\r\n/g, '\n').split('\n');
  const out = [];
  let curMime = 'text/plain';
  let curLines = [];
  const flush = () => {
    const block = curLines.join('\n');
    if (block.trim()) out.push({ oiMime: curMime, oiOutput: block });
    curLines = [];
  };
  for (const line of lines) {
    const m = parseMimeMarker(line);
    if (m) {
      flush();
      curMime = m;
    } else {
      curLines.push(line);
    }
  }
  flush();
  return out;
}
// ── MicroHs Sabela.Picture prelude ───────────────────────────────────────
//
// Pure-base port of Sabela.Notebook.Picture (Types + Svg + combinators) mounted
// into /home/web_user/Sabela/Picture.hs and auto-imported in mhsi.
// `Show Picture` emits the `<!-- MIME:image/svg+xml -->` envelope so bare
// Picture expressions render immediately as inline SVG.

const SABELA_PICTURE_HS = [
  'module Sabela.Picture (',
  '  Picture(..), Point, Shape(..), Canvas(..), Color(..),',
  '  circle, rectangle, line, polyline, polygon, path, text, fromSvg,',
  '  rgb, red, green, blue, black, white, orange, purple, yellow,',
  '  fill, stroke, strokeWidth, opacity, translate, scale, rotate, group,',
  '  defaultCanvas, renderSvg, svgBody, pictureOn',
  ') where',
  '',
  'import Data.List (intercalate)',
  'import Sabela.Display (Display(..), Rich(..), svg)',
  '',
  'type Point = (Double, Double)',
  '',
  'data Picture',
  '  = Blank',
  '  | Prim Shape',
  '  | Over Picture Picture',
  '  | Attr [(String, String)] Picture',
  '  | Raw String',
  '',
  'instance Semigroup Picture where',
  '  Blank <> q = q',
  '  p <> Blank = p',
  '  p <> q = Over p q',
  '',
  'instance Monoid Picture where',
  '  mempty = Blank',
  '',
  'data Shape',
  '  = Circle Point Double',
  '  | Rectangle Point Double Double',
  '  | Line Point Point',
  '  | Polyline [Point]',
  '  | Polygon [Point]',
  '  | PathD String',
  '  | Label Point String',
  '',
  'data Canvas = Canvas { canvasWidth :: Double, canvasHeight :: Double }',
  '',
  'defaultCanvas :: Canvas',
  'defaultCanvas = Canvas 300 300',
  '',
  'num_ :: Double -> String',
  'num_ x = if x == fromIntegral r then show r else show x',
  '  where r = round x :: Integer',
  '',
  'circle :: Point -> Double -> Picture',
  'circle c r = Prim (Circle c r)',
  '',
  'rectangle :: Point -> Double -> Double -> Picture',
  'rectangle tl w h = Prim (Rectangle tl w h)',
  '',
  'line :: Point -> Point -> Picture',
  'line a b = Prim (Line a b)',
  '',
  'polyline :: [Point] -> Picture',
  'polyline = Prim . Polyline',
  '',
  'polygon :: [Point] -> Picture',
  'polygon = Prim . Polygon',
  '',
  'path :: String -> Picture',
  'path = Prim . PathD',
  '',
  'text :: Point -> String -> Picture',
  'text p s = Prim (Label p s)',
  '',
  'fromSvg :: String -> Picture',
  'fromSvg = Raw',
  '',
  'newtype Color = Color { colorText :: String }',
  '',
  'rgb :: Int -> Int -> Int -> Color',
  'rgb r g b = Color ("rgb(" ++ intercalate "," (map show [r, g, b]) ++ ")")',
  '',
  'red, green, blue, black, white, orange, purple, yellow :: Color',
  'red = Color "#ed6e6e"',
  'green = Color "#84bb4c"',
  'blue = Color "#509ee3"',
  'black = Color "#1e1e2e"',
  'white = Color "#ffffff"',
  'orange = Color "#f2a86f"',
  'purple = Color "#a989c5"',
  'yellow = Color "#f9d45c"',
  '',
  'fill :: Color -> Picture -> Picture',
  'fill c = Attr [("fill", colorText c)]',
  '',
  'stroke :: Color -> Picture -> Picture',
  'stroke c = Attr [("stroke", colorText c)]',
  '',
  'strokeWidth :: Double -> Picture -> Picture',
  'strokeWidth w = Attr [("stroke-width", num_ w)]',
  '',
  'opacity :: Double -> Picture -> Picture',
  'opacity o = Attr [("opacity", num_ o)]',
  '',
  'translate :: Point -> Picture -> Picture',
  'translate (dx, dy) = Attr [("transform", "translate(" ++ num_ dx ++ "," ++ num_ dy ++ ")")]',
  '',
  'scale :: Point -> Picture -> Picture',
  'scale (sx, sy) = Attr [("transform", "scale(" ++ num_ sx ++ "," ++ num_ sy ++ ")")]',
  '',
  'rotate :: Double -> Picture -> Picture',
  'rotate deg = Attr [("transform", "rotate(" ++ num_ deg ++ ")")]',
  '',
  'group :: [Picture] -> Picture',
  'group = mconcat',
  '',
  'renderSvg :: Canvas -> Picture -> String',
  'renderSvg (Canvas w h) p =',
  '  "<svg xmlns=\\"http://www.w3.org/2000/svg\\" width=\\"" ++ num_ w ++',
  '  "\\" height=\\"" ++ num_ h ++ "\\" viewBox=\\"0 0 " ++ num_ w ++ " " ++ num_ h ++',
  '  "\\">" ++ svgBody p ++ "</svg>"',
  '',
  'svgBody :: Picture -> String',
  'svgBody Blank = ""',
  'svgBody (Prim s) = shapeSvg_ s',
  'svgBody (Over a b) = svgBody a ++ svgBody b',
  'svgBody (Raw s) = s',
  'svgBody (Attr as p) = "<g" ++ concatMap attr_ as ++ ">" ++ svgBody p ++ "</g>"',
  '',
  'attr_ :: (String, String) -> String',
  'attr_ (k, v) = " " ++ k ++ "=\\"" ++ v ++ "\\""',
  '',
  'pointList_ :: [Point] -> String',
  'pointList_ = unwords . map (\\(x, y) -> num_ x ++ "," ++ num_ y)',
  '',
  'shapeSvg_ :: Shape -> String',
  'shapeSvg_ (Circle (x, y) r) = "<circle cx=\\"" ++ num_ x ++ "\\" cy=\\"" ++ num_ y ++ "\\" r=\\"" ++ num_ r ++ "\\"/>"',
  'shapeSvg_ (Rectangle (x, y) w h) = "<rect x=\\"" ++ num_ x ++ "\\" y=\\"" ++ num_ y ++ "\\" width=\\"" ++ num_ w ++ "\\" height=\\"" ++ num_ h ++ "\\"/>"',
  'shapeSvg_ (Line (x1, y1) (x2, y2)) = "<line x1=\\"" ++ num_ x1 ++ "\\" y1=\\"" ++ num_ y1 ++ "\\" x2=\\"" ++ num_ x2 ++ "\\" y2=\\"" ++ num_ y2 ++ "\\" stroke=\\"currentColor\\"/>"',
  'shapeSvg_ (Polyline ps) = "<polyline points=\\"" ++ pointList_ ps ++ "\\" fill=\\"none\\" stroke=\\"currentColor\\"/>"',
  'shapeSvg_ (Polygon ps) = "<polygon points=\\"" ++ pointList_ ps ++ "\\"/>"',
  'shapeSvg_ (PathD d) = "<path d=\\"" ++ d ++ "\\"/>"',
  'shapeSvg_ (Label (x, y) s) = "<text x=\\"" ++ num_ x ++ "\\" y=\\"" ++ num_ y ++ "\\" fill=\\"currentColor\\">" ++ s ++ "</text>"',
  '',
  'pictureOn :: Canvas -> Picture -> Rich',
  'pictureOn c p = svg (renderSvg c p)',
  '',
  'instance Show Picture where',
  '  show p = show (pictureOn defaultCanvas p)',
  '',
  'instance Display Picture where',
  '  display p = display (pictureOn defaultCanvas p)',
].join('\n');
// ── MicroHs Sabela.Widgets prelude + in-browser postMessage bridge ───────
//
// Mounts /home/web_user/Sabela/Widgets.hs with the canonical Widget controls
// (slider, dropdown, checkbox, textInput, button, htmlWidget, mkWidget,
// currentValue, showWidget, constWidget). Controls render inside output iframes
// and post `{ type: 'widget', cellId, name, value }` to the parent page, where
// `installWasmWidgetBridge` updates `_sabelaWidgetRef` in mhsi and reactively
// re-runs dependent cells without `:reload`.

const _SWASM_WIDGET_RUNTIME = [
  'function _swPost(cid,name,val){parent.postMessage({type:"widget",cellId:cid,name:name,value:String(val)},"*");}',
  'function sabelaSlider(c){var h=document.getElementById(c.elId);if(!h)return;h.innerHTML="";',
  'var w=document.createElement("label");w.style.cssText="display:inline-flex;align-items:center;gap:10px;font:700 13px/1.4 var(--sabela-font-sans,Lato,-apple-system,BlinkMacSystemFont,system-ui,sans-serif);color:var(--sabela-fg-bright,#4c5773)";',
  'var r=document.createElement("input");r.type="range";r.min=c.min;r.max=c.max;r.value=c.value;',
  'var v=document.createElement("span");v.style.cssText="font-size:12px;color:var(--sabela-fg,#696e7b);font-variant-numeric:tabular-nums";v.textContent=c.name+" = "+c.value;',
  'r.addEventListener("input",function(){v.textContent=c.name+" = "+r.value;_swPost(c.cid,c.name,r.value);});',
  'w.append(r,v);h.appendChild(w);}',
  'function sabelaDropdown(c){var h=document.getElementById(c.elId);if(!h)return;h.innerHTML="";',
  'var s=document.createElement("select");(c.options||[]).forEach(function(o){var op=document.createElement("option");op.value=o;op.textContent=o;if(o===c.value)op.selected=true;s.appendChild(op);});',
  's.addEventListener("change",function(){_swPost(c.cid,c.name,s.value);});h.appendChild(s);}',
  'function sabelaCheckbox(c){var h=document.getElementById(c.elId);if(!h)return;h.innerHTML="";',
  'var l=document.createElement("label");l.style.cssText="display:inline-flex;align-items:center;gap:8px;font:700 13px/1.4 var(--sabela-font-sans,Lato,-apple-system,BlinkMacSystemFont,system-ui,sans-serif);color:var(--sabela-fg-bright,#4c5773)";',
  'var b=document.createElement("input");b.type="checkbox";b.checked=!!c.checked;',
  'b.addEventListener("change",function(){_swPost(c.cid,c.name,b.checked?"true":"false");});l.append(b,c.name);h.appendChild(l);}',
  'function sabelaTextInput(c){var h=document.getElementById(c.elId);if(!h)return;h.innerHTML="";',
  'var i=document.createElement("input");i.type="text";i.value=c.value||"";',
  'i.addEventListener("input",function(){_swPost(c.cid,c.name,i.value);});h.appendChild(i);}',
  'function sabelaButton(c){var h=document.getElementById(c.elId);if(!h)return;h.innerHTML="";',
  'var b=document.createElement("button");b.type="button";b.textContent=c.label||c.name;',
  'b.addEventListener("click",function(){_swPost(c.cid,c.name,"clicked");});h.appendChild(b);}',
].join('');

const SABELA_WIDGETS_HS = [
  'module Sabela.Widgets (',
  '  Widget(..), showWidget, mkWidget, currentValue, constWidget,',
  '  widgetGet, widgetRead, htmlWidget,',
  '  slider, dropdown, checkbox, textInput, button,',
  '  _sabelaWidgetRef, _sabelaCellIdRef',
  ') where',
  '',
  'import Data.IORef (IORef, newIORef, readIORef)',
  'import System.IO.Unsafe (unsafePerformIO)',
  'import Sabela.Display (Display(..), html)',
  '',
  'data Widget a = Widget { widgetValue :: IO a, widgetHtml :: IO String, widgetSlots :: [String] }',
  '',
  'instance Functor Widget where',
  '  fmap f w = Widget (fmap f (widgetValue w)) (widgetHtml w) (widgetSlots w)',
  '',
  'instance Applicative Widget where',
  '  pure x = Widget (pure x) (pure "") []',
  '  wf <*> wx = Widget (widgetValue wf <*> widgetValue wx) joinH (widgetSlots wf ++ widgetSlots wx)',
  '    where joinH = do { a <- widgetHtml wf; b <- widgetHtml wx; pure (if null a then b else if null b then a else a ++ "\\n" ++ b) }',
  '',
  'instance Display (Widget a) where',
  '  display = showWidget',
  '',
  '_sabelaWidgetRef :: IORef [(String, String)]',
  '_sabelaWidgetRef = unsafePerformIO (newIORef [])',
  '',
  '_sabelaCellIdRef :: IORef String',
  '_sabelaCellIdRef = unsafePerformIO (newIORef "0")',
  '',
  'showWidget :: Widget a -> IO ()',
  'showWidget w = do',
  '  h <- widgetHtml w',
  '  if null h then pure () else display (html h)',
  '',
  'mkWidget :: Widget a -> IO a',
  'mkWidget w = showWidget w >> widgetValue w',
  '',
  'currentValue :: Widget a -> IO a',
  'currentValue = widgetValue',
  '',
  'constWidget :: a -> Widget a',
  'constWidget x = Widget (pure x) (pure "") []',
  '',
  'widgetGet :: String -> IO (Maybe String)',
  'widgetGet name = fmap (lookup name) (readIORef _sabelaWidgetRef)',
  '',
  '_sabelaUnwrapValueJson :: String -> Maybe String',
  '_sabelaUnwrapValueJson raw = case dropWhile (== \' \') raw of',
  '  (\'{\':r1) -> case dropWhile (== \' \') r1 of',
  '    (\'"\':\'v\':\'a\':\'l\':\'u\':\'e\':\'"\':r2) -> case dropWhile (== \' \') r2 of',
  '      (\':\':r3) -> case dropWhile (== \' \') (reverse r3) of',
  '        (\'}\':rv) -> Just (reverse (dropWhile (== \' \') rv))',
  '        _ -> Nothing',
  '      _ -> Nothing',
  '    _ -> Nothing',
  '  _ -> Nothing',
  '',
  'widgetRead :: Read a => String -> a -> IO a',
  'widgetRead name def = do',
  '  mv <- widgetGet name',
  '  pure $ case mv of',
  '    Nothing -> def',
  '    Just s -> case reads s of',
  '      [(v, "")] -> v',
  '      _ -> case _sabelaUnwrapValueJson s of',
  '        Just inner -> case reads inner of { [(v, "")] -> v; _ -> def }',
  '        Nothing -> def',
  '',
  '_swJs :: String',
  '_swJs = ' + JSON.stringify(_SWASM_WIDGET_RUNTIME),
  '',
  '_swBlock :: String -> String -> String',
  '_swBlock elId call = "<div id=\'" ++ elId ++ "\'></div><script>" ++ _swJs ++ call ++ "</script>"',
  '',
  '_swElId :: String -> String -> String',
  '_swElId cid name = "sw_" ++ cid ++ "_" ++ name',
  '',
  'htmlWidget :: String -> (String -> String -> [(String, String)] -> (String, a)) -> Widget a',
  'htmlWidget name build = Widget val htmlOut [name]',
  '  where',
  '    slots = do { cid <- readIORef _sabelaCellIdRef; st <- readIORef _sabelaWidgetRef; pure (cid, st) }',
  '    val = fmap (\\(cid, st) -> snd (build name cid st)) slots',
  '    htmlOut = fmap (\\(cid, st) -> fst (build name cid st)) slots',
  '',
  'slider :: String -> Int -> Int -> Int -> Widget Int',
  'slider name def lo hi = Widget (widgetRead name def) h [name]',
  '  where',
  '    h = do',
  '      val <- widgetRead name def',
  '      cid <- readIORef _sabelaCellIdRef',
  '      let elId = _swElId cid name',
  '      pure (_swBlock elId ("sabelaSlider({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",min:" ++ show lo ++ ",max:" ++ show hi ++ ",value:" ++ show val ++ "});"))',
  '',
  'dropdown :: String -> [String] -> String -> Widget String',
  'dropdown name opts def = Widget val h [name]',
  '  where',
  '    val = fmap (maybe def id) (widgetGet name)',
  '    h = do',
  '      v <- val',
  '      cid <- readIORef _sabelaCellIdRef',
  '      let elId = _swElId cid name',
  '      pure (_swBlock elId ("sabelaDropdown({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",options:" ++ show opts ++ ",value:" ++ show v ++ "});"))',
  '',
  'checkbox :: String -> Bool -> Widget Bool',
  'checkbox name def = Widget val h [name]',
  '  where',
  '    val = fmap (\\mv -> case mv of { Just "true" -> True; Just "false" -> False; _ -> def }) (widgetGet name)',
  '    h = do',
  '      v <- val',
  '      cid <- readIORef _sabelaCellIdRef',
  '      let elId = _swElId cid name',
  '      pure (_swBlock elId ("sabelaCheckbox({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",checked:" ++ (if v then "true" else "false") ++ "});"))',
  '',
  'textInput :: String -> String -> Widget String',
  'textInput name def = Widget val h [name]',
  '  where',
  '    val = fmap (maybe def id) (widgetGet name)',
  '    h = do',
  '      v <- val',
  '      cid <- readIORef _sabelaCellIdRef',
  '      let elId = _swElId cid name',
  '      pure (_swBlock elId ("sabelaTextInput({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",value:" ++ show v ++ "});"))',
  '',
  'button :: String -> String -> Widget (Maybe ())',
  'button label name = Widget val h [name]',
  '  where',
  '    val = fmap (\\mv -> case mv of { Just "clicked" -> Just (); _ -> Nothing }) (widgetGet name)',
  '    h = do',
  '      cid <- readIORef _sabelaCellIdRef',
  '      let elId = _swElId cid name',
  '      pure (_swBlock elId ("sabelaButton({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",label:" ++ show label ++ "});"))',
].join('\n');

// In-browser widget state map (name -> string value) + Haskell literal builder.
const SwasmWidgets = new Map();

function widgetStoreHaskellExpr() {
  const pairs = [];
  for (const [k, v] of SwasmWidgets.entries()) {
    pairs.push('(' + JSON.stringify(k) + ',' + JSON.stringify(v) + ')');
  }
  return '[' + pairs.join(',') + ']';
}
// ── MicroHs Sabela.Notebook prelude (FRP + Anim + Chart + Picture + Widgets) ─
//
// Pure-base port of Sabela.Notebook (Behavior, Event, Frp, Anim, Chart)
// mounted at /home/web_user/Sabela/Notebook.hs so `import Sabela.Notebook`
// runs examples/frp-tutorial.md verbatim in MicroHs WASM.

const SABELA_NOTEBOOK_HS = [
  'module Sabela.Notebook (',
  '  module Sabela.Display,',
  '  module Sabela.Picture,',
  '  module Sabela.Widgets,',
  '  Time, Behavior(..), time, always, sampleBetween,',
  '  Event(..), eventFromList, never, merge, filterE, mapE,',
  '  scanlE, accumE, countE, stepper, switcher, accumB, snapshot, tag,',
  '  integral, integralFrom, derivative,',
  '  AnimOpts(..), defaultAnim, animate, animateB, animateWith, renderAnimation, frameSvgs,',
  '  barChart, barChartOn, lineChart, lineChartOn, scatterChart, scatterChartOn',
  ') where',
  '',
  'import Control.Applicative (liftA2)',
  'import Data.List (intercalate, sortBy)',
  'import Data.Ord (comparing)',
  'import Sabela.Display',
  'import Sabela.Picture',
  'import Sabela.Widgets',
  '',
  'type Time = Double',
  '',
  'newtype Behavior a = Behavior { at :: Time -> a }',
  '',
  'time :: Behavior Time',
  'time = Behavior id',
  '',
  'always :: a -> Behavior a',
  'always x = Behavior (const x)',
  '',
  'sampleBetween :: Time -> Time -> Int -> Behavior a -> [(Time, a)]',
  'sampleBetween t0 t1 n b =',
  '  [ (t, at b t) | i <- [0 .. n], let t = t0 + (t1 - t0) * fromIntegral i / fromIntegral n ]',
  '',
  'instance Functor Behavior where',
  '  fmap f (Behavior g) = Behavior (f . g)',
  '',
  'instance Applicative Behavior where',
  '  pure = always',
  '  Behavior f <*> Behavior x = Behavior (\\t -> f t (x t))',
  '',
  'instance Num a => Num (Behavior a) where',
  '  (+) = liftA2 (+)',
  '  (-) = liftA2 (-)',
  '  (*) = liftA2 (*)',
  '  abs = fmap abs',
  '  signum = fmap signum',
  '  negate = fmap negate',
  '  fromInteger = always . fromInteger',
  '',
  'instance Fractional a => Fractional (Behavior a) where',
  '  (/) = liftA2 (/)',
  '  fromRational = always . fromRational',
  '',
  'instance Floating a => Floating (Behavior a) where',
  '  pi = always pi',
  '  exp = fmap exp',
  '  log = fmap log',
  '  sin = fmap sin',
  '  cos = fmap cos',
  '  asin = fmap asin',
  '  acos = fmap acos',
  '  atan = fmap atan',
  '  sinh = fmap sinh',
  '  cosh = fmap cosh',
  '  asinh = fmap asinh',
  '  acosh = fmap acosh',
  '  atanh = fmap atanh',
  '',
  'newtype Event a = Event { occurrencesOf :: [(Time, a)] }',
  '',
  'eventFromList :: [(Time, a)] -> Event a',
  'eventFromList = Event . sortBy (comparing fst)',
  '',
  'never :: Event a',
  'never = Event []',
  '',
  'merge :: Event a -> Event a -> Event a',
  'merge (Event xs) (Event ys) = Event (go xs ys)',
  '  where',
  '    go [] bs = bs',
  '    go as [] = as',
  '    go (a:as) (b:bs)',
  '      | fst a <= fst b = a : go as (b:bs)',
  '      | otherwise      = b : go (a:as) bs',
  '',
  'filterE :: (a -> Bool) -> Event a -> Event a',
  'filterE p (Event xs) = Event [o | o@(_, x) <- xs, p x]',
  '',
  'mapE :: (a -> b) -> Event a -> Event b',
  'mapE = fmap',
  '',
  'scanlE :: (b -> a -> b) -> b -> Event a -> Event b',
  'scanlE f z (Event xs) = Event (go z xs)',
  '  where',
  '    go _ [] = []',
  '    go acc ((t, x):rest) = let acc\' = f acc x in (t, acc\') : go acc\' rest',
  '',
  'accumE :: a -> Event (a -> a) -> Event a',
  'accumE z = scanlE (\\acc f -> f acc) z',
  '',
  'countE :: Event a -> Event Int',
  'countE = scanlE (\\n _ -> n + 1) 0',
  '',
  'stepper :: a -> Event a -> Behavior a',
  'stepper x0 (Event xs) = Behavior pick',
  '  where pick t = case [v | (te, v) <- xs, te <= t] of { [] -> x0; vs -> last vs }',
  '',
  'accumB :: a -> Event (a -> a) -> Behavior a',
  'accumB z e = stepper z (accumE z e)',
  '',
  'switcher :: Behavior a -> Event (Behavior a) -> Behavior a',
  'switcher b0 (Event xs) = Behavior pick',
  '  where pick t = case [b | (te, b) <- xs, te <= t] of { [] -> at b0 t; bs -> at (last bs) t }',
  '',
  'snapshot :: (a -> b -> c) -> Behavior a -> Event b -> Event c',
  'snapshot f b (Event xs) = Event [(t, f (at b t) x) | (t, x) <- xs]',
  '',
  'tag :: Behavior a -> Event b -> Event a',
  'tag = snapshot const',
  '',
  'instance Functor Event where',
  '  fmap f (Event xs) = Event [(t, f x) | (t, x) <- xs]',
  '',
  'instance Semigroup (Event a) where',
  '  (<>) = merge',
  '',
  'instance Monoid (Event a) where',
  '  mempty = never',
  '',
  'integral :: Behavior Double -> Behavior Double',
  'integral = integralFrom 0',
  '',
  'integralFrom :: Time -> Behavior Double -> Behavior Double',
  'integralFrom t0 b = Behavior area',
  '  where',
  '    dt = 0.02',
  '    area t = let n = max 0 (floor ((t - t0) / dt)) :: Int in sum [at b (t0 + fromIntegral i * dt) * dt | i <- [0 .. n - 1]]',
  '',
  'derivative :: Behavior Double -> Behavior Double',
  'derivative b = Behavior (\\t -> (at b (t + 0.001) - at b (t - 0.001)) / 0.002)',
  '',
  'data AnimOpts = AnimOpts { animCanvas :: Canvas, animFps :: Int }',
  '',
  'defaultAnim :: AnimOpts',
  'defaultAnim = AnimOpts defaultCanvas 20',
  '',
  'animate :: Time -> (Time -> Picture) -> IO ()',
  'animate = animateWith defaultAnim',
  '',
  'animateB :: Time -> Behavior Picture -> IO ()',
  'animateB seconds b = animate seconds (at b)',
  '',
  'animateWith :: AnimOpts -> Time -> (Time -> Picture) -> IO ()',
  'animateWith opts seconds f = display (html (renderAnimation opts seconds f))',
  '',
  'frameSvgs :: AnimOpts -> Time -> (Time -> Picture) -> [String]',
  'frameSvgs opts seconds f =',
  '  [ renderSvg (animCanvas opts) (f (seconds * fromIntegral i / fromIntegral n)) | i <- [0 .. n - 1] ]',
  '  where n = max 1 (round (seconds * fromIntegral (animFps opts)) :: Int)',
  '',
  'jsStr_ :: String -> String',
  'jsStr_ s = \'"\' : concatMap esc s ++ "\\""',
  '  where',
  '    esc \'\\\\\' = "\\\\\\\\"',
  '    esc \'"\'  = "\\\\\\""',
  '    esc \'\\n\' = "\\\\n"',
  '    esc \'\\r\' = "\\\\r"',
  '    esc \'/\'  = "\\\\/"',
  '    esc c    = [c]',
  '',
  'renderAnimation :: AnimOpts -> Time -> (Time -> Picture) -> String',
  'renderAnimation opts seconds f =',
  '  "<style>.sabela-anim-wrap{display:flex;flex-direction:column;gap:8px;width:100%}" ++',
  '  ".sabela-animation>svg{display:block;max-width:100%;max-height:360px;width:auto;height:auto;margin-inline:auto}" ++',
  '  ".sabela-anim-bar{display:flex;align-items:center;gap:10px;padding:4px 8px;border-top:1px solid var(--sabela-border,rgba(148,154,171,.25))}" ++',
  '  ".sabela-anim-btn{width:32px;height:32px;border:0;border-radius:6px;background:transparent;color:var(--sabela-fg-bright,currentColor);font-size:14px;cursor:pointer;flex-shrink:0}" ++',
  '  ".sabela-anim-scrub{flex:1;min-width:0;accent-color:var(--sabela-accent,#509ee3)}</style>" ++',
  '  "<div class=\\"sabela-anim-wrap\\"><div class=\\"sabela-animation\\"></div>" ++',
  '  "<div class=\\"sabela-anim-bar\\"><button type=\\"button\\" class=\\"sabela-anim-btn\\" aria-label=\\"Pause animation\\">&#9208;</button>" ++',
  '  "<input type=\\"range\\" class=\\"sabela-anim-scrub\\" min=\\"0\\" value=\\"0\\" step=\\"1\\" aria-label=\\"Animation timeline\\"></div></div>" ++',
  '  "<script>(function(){var frames=[" ++',
  '  intercalate "," (map jsStr_ (frameSvgs opts seconds f)) ++',
  '  "];var fps=" ++ show (animFps opts) ++',
  '  ";var wrap=document.currentScript.previousElementSibling;var host=wrap.firstChild;" ++',
  '  "var btn=wrap.querySelector(\\\".sabela-anim-btn\\\");var scrub=wrap.querySelector(\\\".sabela-anim-scrub\\\");" ++',
  '  "scrub.max=Math.max(0,frames.length-1);var idx=0,playing=true,last=null;" ++',
  '  "function show(i){idx=((i%frames.length)+frames.length)%frames.length;host.innerHTML=frames[idx];scrub.value=idx;}" ++',
  '  "btn.addEventListener(\\\"click\\\",function(){playing=!playing;last=null;btn.innerHTML=playing?\\\"&#9208;\\\":\\\"&#9654;\\\";btn.setAttribute(\\\"aria-label\\\",playing?\\\"Pause animation\\\":\\\"Play animation\\\");});" ++',
  '  "scrub.addEventListener(\\\"input\\\",function(){playing=false;btn.innerHTML=\\\"&#9654;\\\";show(Number(scrub.value));});" ++',
  '  "function step(t){if(playing){if(last===null)last=t;var adv=Math.floor((t-last)/1000*fps);if(adv>0){last=t;show(idx+adv);}}requestAnimationFrame(step);}" ++',
  '  "show(0);requestAnimationFrame(step);})();</script>"',
  '',
  'margin_ :: Double',
  'margin_ = 34',
  '',
  'barColour_ :: Color',
  'barColour_ = rgb 74 158 255',
  '',
  'axesAt_ :: Canvas -> Double -> Picture',
  'axesAt_ (Canvas w h) base = line (margin_, margin_) (margin_, h - margin_) <> line (margin_, base) (w - margin_, base)',
  '',
  'vScale_ :: Canvas -> [Double] -> (Double -> Double, Double)',
  'vScale_ (Canvas _ h) vs = (yOf, yOf 0)',
  '  where',
  '    lo = minimum (0 : vs)',
  '    hi = maximum (0 : vs)',
  '    rng = if hi == lo then 1 else hi - lo',
  '    yOf v = (h - margin_) - (v - lo) / rng * (h - 2 * margin_)',
  '',
  'barChart :: [(String, Double)] -> Picture',
  'barChart = barChartOn defaultCanvas',
  '',
  'barChartOn :: Canvas -> [(String, Double)] -> Picture',
  'barChartOn _ [] = mempty',
  'barChartOn c@(Canvas w h) bars = axesAt_ c base <> group (zipWith bar [0 ..] bars)',
  '  where',
  '    slot = (w - 2 * margin_) / fromIntegral (length bars)',
  '    bw = slot * 0.7',
  '    (yOf, base) = vScale_ c (map snd bars)',
  '    bar i (name, v) = fill barColour_ (rectangle (x, min base (yOf v)) bw (abs (yOf v - base))) <> text (x + bw / 2, h - margin_ + 14) name',
  '      where x = margin_ + fromIntegral i * slot + (slot - bw) / 2',
  '',
  'toPx_ :: Canvas -> [(Double, Double)] -> (Double, Double) -> Point',
  'toPx_ (Canvas w h) pts (x, y) = (margin_ + (x - x0) / xr * (w - 2 * margin_), (h - margin_) - (y - y0) / yr * (h - 2 * margin_))',
  '  where',
  '    xs = map fst pts; ys = map snd pts',
  '    x0 = minimum xs; y0 = minimum ys',
  '    xr = let d = maximum xs - x0 in if d == 0 then 1 else d',
  '    yr = let d = maximum ys - y0 in if d == 0 then 1 else d',
  '',
  'lineChart :: [(Double, Double)] -> Picture',
  'lineChart = lineChartOn defaultCanvas',
  '',
  'lineChartOn :: Canvas -> [(Double, Double)] -> Picture',
  'lineChartOn c@(Canvas w h) pts',
  '  | length pts < 2 = mempty',
  '  | otherwise = axesAt_ c (h - margin_) <> stroke barColour_ (strokeWidth 2 (polyline (map (toPx_ c pts) pts)))',
  '',
  'scatterChart :: [(Double, Double)] -> Picture',
  'scatterChart = scatterChartOn defaultCanvas',
  '',
  'scatterChartOn :: Canvas -> [(Double, Double)] -> Picture',
  'scatterChartOn _ [] = mempty',
  'scatterChartOn c@(Canvas w h) pts = axesAt_ c (h - margin_) <> group [fill barColour_ (circle (toPx_ c pts p) 3) | p <- pts]',
].join('\n');
// ── MicroHs Sabela.Scatter prelude (lasso-select scatter plot widget) ────
//
// Pure-base port of Sabela.Output.Scatter mounted at /home/web_user/Sabela/Scatter.hs.
// `_SWASM_SCATTER_JS` is injected at bundle time by `tools/build-frontend.mjs`
// from `static/src/widgets/scatter-{view,draw,}.js` so there is zero drift.

const SABELA_SCATTER_HS = [
  'module Sabela.Scatter (',
  '  ScatterOpts(..), defScatter, scatterSelect, scatterSelectWith',
  ') where',
  '',
  'import Data.IORef (readIORef)',
  'import Sabela.Widgets (Widget(..), widgetRead, _sabelaCellIdRef)',
  '',
  'data ScatterOpts = ScatterOpts',
  '  { soWidth :: Int, soHeight :: Int, soColor :: String, soAlpha :: Double',
  '  , soRadius :: Double, soSelColor :: String, soTitle :: String',
  '  , soXLabel :: String, soYLabel :: String',
  '  , soXBounds :: Maybe (Double, Double), soYBounds :: Maybe (Double, Double)',
  '  , soColorBy :: [Double], soEqualAspect :: Bool',
  '  }',
  '',
  'defScatter :: ScatterOpts',
  'defScatter = ScatterOpts',
  '  { soWidth = 560, soHeight = 360, soColor = "#509ee3", soAlpha = 0.65',
  '  , soRadius = 3, soSelColor = "#ed6e6e", soTitle = "", soXLabel = "", soYLabel = ""',
  '  , soXBounds = Nothing, soYBounds = Nothing, soColorBy = [], soEqualAspect = False',
  '  }',
  '',
  'scatterSelect :: String -> [(Double, Double)] -> Widget [Int]',
  'scatterSelect name = scatterSelectWith name defScatter',
  '',
  'scatterSelectWith :: String -> ScatterOpts -> [(Double, Double)] -> Widget [Int]',
  'scatterSelectWith name opts pts = Widget (widgetRead name ([] :: [Int])) htmlOut [name]',
  '  where',
  '    htmlOut = do',
  '      sel <- widgetRead name ([] :: [Int])',
  '      cid <- readIORef _sabelaCellIdRef',
  '      pure (scatterHtml_ name cid opts pts sel)',
  '',
  '_swScatterJs :: String',
  '_swScatterJs = ' + JSON.stringify(typeof _SWASM_SCATTER_JS === 'string' ? _SWASM_SCATTER_JS : ''),
  '',
  'scatterHtml_ :: String -> String -> ScatterOpts -> [(Double, Double)] -> [Int] -> String',
  'scatterHtml_ name cid opts pts sel = unlines',
  '  [ "<div style=\\"font-family:var(--sabela-font-sans,\'Lato\',-apple-system,BlinkMacSystemFont,system-ui,sans-serif)\\">"',
  '  , "<canvas id=\'" ++ elId ++ "\' width=\'" ++ show w ++ "\' height=\'" ++ show h ++ "\' style=\'border:1px solid var(--sabela-border,#eeecec);border-radius:8px;background:var(--sabela-raised,#fff);box-shadow:var(--sabela-shadow,0 1px 3px rgba(76,87,115,0.09));cursor:crosshair;max-width:100%;touch-action:none;display:block\'></canvas>"',
  '  , "<div style=\'color:var(--sabela-dim,#949aab);font-size:11.5px;margin-top:6px\'>drag to lasso-select &middot; scroll to zoom &middot; shift-drag to pan &middot; double-click to reset &middot; " ++ show (length pts) ++ " points" ++ (if null sel then "" else ", " ++ show (length sel) ++ " selected") ++ "</div>"',
  '  , "<script>"',
  '  , _swScatterJs',
  '  , "sabelaScatter({elId:\'" ++ elId ++ "\',name:\'" ++ name ++ "\',cid:" ++ cid ++ ",pts:" ++ ptsJs ++ ",sel:" ++ show sel ++ ",cval:" ++ cvalJs ++ ",w:" ++ show w ++ ",h:" ++ show h ++ ",r:" ++ show (soRadius opts) ++ ",alpha:" ++ show (soAlpha opts) ++ ",color:\'" ++ san (soColor opts) ++ "\',selColor:\'" ++ san (soSelColor opts) ++ "\',title:\'" ++ san (soTitle opts) ++ "\',xlab:\'" ++ san (soXLabel opts) ++ "\',ylab:\'" ++ san (soYLabel opts) ++ "\',xb:" ++ bnd (soXBounds opts) ++ ",yb:" ++ bnd (soYBounds opts) ++ ",eq:" ++ (if soEqualAspect opts then "true" else "false") ++ "});"',
  '  , "</script></div>"',
  '  ]',
  '  where',
  '    w = soWidth opts; h = soHeight opts',
  '    elId = "sc_" ++ cid ++ "_" ++ name',
  "    san = filter (\\c -> c /= '\\'' && c /= '\\\\' && c /= '<')",
  '    ptsJs = "[" ++ concatMap (\\(x, y) -> "[" ++ show x ++ "," ++ show y ++ "],") pts ++ "]"',
  '    cvalJs = "[" ++ concatMap (\\v -> show v ++ ",") (soColorBy opts) ++ "]"',
  '    bnd Nothing = "null"',
  '    bnd (Just (a, b)) = "[" ++ show a ++ "," ++ show b ++ "]"',
].join('\n');
// ── MhsEngine: ONE persistent interactive MicroHs (mhsi) session ─────────
//
// Runs MicroHs in a dedicated Web Worker by default so WASM boot + Prelude
// warmup (~2s) never blocks the main UI thread. Automatically falls back to a
// hidden iframe when `Worker` is blocked (e.g. opaque-origin sandboxed frames).
//
// If `/_hub/assets/sabela-prelude.pkg` is present (built with native
// `mhs -Psabela-prelude-0.1.0`), mhsi preloads it via `-p` in milliseconds;
// otherwise it writes the embedded `.hs` preludes into Module.FS and compiles
// them lazily (only Sabela.Display on boot; Picture/Widgets on demand).
//
//     MhsEngine.load()                  -> Promise<void>
//     MhsEngine.available               -> boolean
//     MhsEngine.feed(lines)             -> Promise<{ out, err }>
//     MhsEngine.loadModule(name, src)   -> Promise<{ out, err }>
//     MhsEngine.mountFiles(files)       -> void
//     MhsEngine.writeFile(path, text)   -> void
//     MhsEngine.reset()                 -> Promise<{ out, err }>

const MHS_BOOT_TIMEOUT_MS = 60000;
const MHS_FEED_TIMEOUT_MS = 60000;

const MhsEngine = (function () {
  let transport = null; // { post(msg), close() }
  let bootPromise = null;
  let ready = false;
  let feedId = 0;
  let chain = Promise.resolve();
  const loadedModules = new Set();

  let soBuf = '';
  let seBuf = '';
  let memBytes = 0;
  let peakMemBytes = 0;
  let readyWaiter = null;
  const soWaiters = [];

  function notifySo() {
    for (let i = soWaiters.length - 1; i >= 0; i--) {
      if (soWaiters[i].pred()) { const w = soWaiters.splice(i, 1)[0]; clearTimeout(w.to); w.resolve(); }
    }
  }

  function handleMsg(d) {
    if (!d || typeof d !== 'object' || typeof d.sws !== 'string') return;
    if (typeof d.mem === 'number' && d.mem > 0) {
      memBytes = d.mem;
      if (d.mem > peakMemBytes) peakMemBytes = d.mem;
    }
    if (d.sws === 'out') {
      soBuf = d.v;
      notifySo();
    } else if (d.sws === 'err') {
      seBuf = d.v;
    } else if (d.sws === 'ready') {
      if (typeof d.so === 'string') soBuf = d.so;
      if (readyWaiter) { const fn = readyWaiter; readyWaiter = null; fn(); }
      notifySo();
    }
  }

  function absUrl(u) {
    try {
      return new URL(u, window.location.href).href;
    } catch (_e) {
      return u;
    }
  }

  // Shared boot body executed inside either a Web Worker (`self`) or fallback
  // iframe (`window`). Supports split `.wasm` via `locateFile` and optional
  // precompiled `sabela-prelude.pkg`.
  function runtimeBody(isWorker) {
    const embedUrl = absUrl(MHS_EMBED.url);
    const pkgUrl = MHS_EMBED.preludePkgUrl ? absUrl(MHS_EMBED.preludePkgUrl) : '';
    const post = isWorker
      ? 'function post(m){self.postMessage(m);}'
      : 'function post(m){parent.postMessage(m,"*");}';
    const listen = isWorker
      ? 'self.onmessage=function(e){onCmd(e.data);};'
      : 'window.addEventListener("message",function(e){if(e.source===window.parent)onCmd(e.data);});';
    const bootScript = isWorker
      ? 'try{importScripts(EMBED_URL);}catch(ex){se+="failed to load MicroHs embed: "+ex+"\\n";flush("err",se);}'
      : 'var s=document.createElement("script");s.src=EMBED_URL;s.onerror=function(){se+="failed to load MicroHs embed\\n";flush("err",se);};document.body.appendChild(s);';
    const isW = isWorker;
    const rootObj = isW ? 'self' : 'window';
    return [
      '(function(){',
      '  var EMBED_URL=' + JSON.stringify(embedUrl) + ';',
      '  var PKG_URL=' + JSON.stringify(pkgUrl) + ';',
      '  var HOME=' + JSON.stringify(MHS_EMBED.home) + ';',
      '  var DISPLAY_HS=' + JSON.stringify(SABELA_DISPLAY_HS) + ';',
      '  var PICTURE_HS=' + JSON.stringify(SABELA_PICTURE_HS) + ';',
      '  var WIDGETS_HS=' + JSON.stringify(SABELA_WIDGETS_HS) + ';',
      '  var NOTEBOOK_HS=' + JSON.stringify(typeof SABELA_NOTEBOOK_HS === 'string' ? SABELA_NOTEBOOK_HS : '') + ';',
      '  var SCATTER_HS=' + JSON.stringify(typeof SABELA_SCATTER_HS === 'string' ? SABELA_SCATTER_HS : '') + ';',
      '  ' + post,
      '  var so="",se="",soB=[],seB=[],soP=false,seP=false;',
      '  var tdO=typeof TextDecoder==="function"?new TextDecoder("utf-8"):null;',
      '  var tdE=typeof TextDecoder==="function"?new TextDecoder("utf-8"):null;',
      '  function dec(td,b){return td?td.decode(new Uint8Array(b),{stream:true}):b.map(function(x){return String.fromCharCode(x&255);}).join("");}',
      '  function memNow(){var M=' + rootObj + '.Module;return M&&M.HEAPU8?M.HEAPU8.byteLength:0;}',
      '  function flush(k,v){post({sws:k,v:v,mem:memNow()});}',
      '  function so_(c){if(c!==null){soB.push(c&255);' +
        'if(!soP){soP=true;setTimeout(function(){soP=false;so+=dec(tdO,soB);soB=[];flush("out",so);},0);}}}',
      '  function se_(c){if(c!==null){seB.push(c&255);' +
        'if(!seP){seP=true;setTimeout(function(){seP=false;se+=dec(tdE,seB);seB=[];flush("err",se);},0);}}}',
      '  function onCmd(d){',
      '    if(!d||typeof d!=="object")return;',
      '    var M=' + rootObj + '.Module;',
      '    if(d.sws==="writeFile"&&typeof d.path==="string"&&typeof d.content==="string"){',
      '      if(M&&M.FS){var idx=d.path.lastIndexOf("/");if(idx>0)M.FS.mkdirTree(d.path.slice(0,idx));M.FS.writeFile(d.path,d.content);}',
      '      return;',
      '    }',
      '    if(d.sws!=="input"||typeof d.s!=="string")return;',
      '    if(!(M&&M._set_input_char))return;',
      '    for(var i=0;i<d.s.length;i++)M._set_input_char(d.s.charCodeAt(i));',
      '    M._set_input_char(10);',
      '  }',
      '  ' + listen,
      '  function start(pkgBytes){',
      '    var pkgRoot="/home/mhs-0.18.4.0";',
      '    ' + rootObj + '.Module={arguments:[],locateFile:function(p){try{return new URL(p,EMBED_URL).href;}catch(_){return p;}},preRun:[function(){',
      '      var M=' + rootObj + '.Module;',
      '      M.FS.init(function(){return null;},so_,se_);',
      '      M.FS.chdir(HOME);',
      '      if(pkgBytes){',
      '        M.FS.mkdirTree(pkgRoot+"/packages");M.FS.mkdirTree(pkgRoot+"/Sabela");',
      '        M.FS.writeFile(pkgRoot+"/packages/sabela-prelude-0.1.0.pkg",pkgBytes);',
      '        ["Display","Picture","Widgets","Notebook","Scatter"].forEach(function(m){',
      '          M.FS.writeFile(pkgRoot+"/Sabela/"+m+".txt","sabela-prelude-0.1.0.pkg");});',
      '      }else{M.FS.mkdirTree(HOME+"/Sabela");M.FS.writeFile(HOME+"/Sabela/Display.hs",DISPLAY_HS);' +
        'M.FS.writeFile(HOME+"/Sabela/Picture.hs",PICTURE_HS);M.FS.writeFile(HOME+"/Sabela/Widgets.hs",WIDGETS_HS);' +
        'if(NOTEBOOK_HS)M.FS.writeFile(HOME+"/Sabela/Notebook.hs",NOTEBOOK_HS);' +
        'if(SCATTER_HS)M.FS.writeFile(HOME+"/Sabela/Scatter.hs",SCATTER_HS);}',
      '    }],print:function(){},printErr:function(){}};',
      '    var rdy=setInterval(function(){',
      '      var M=' + rootObj + '.Module;',
      '      if(M&&typeof M._set_input_char==="function"&&so.indexOf("> ")>=0){',
      '        clearInterval(rdy);post({sws:"ready",so:so,mem:memNow()});}',
      '    },15);',
      '    ' + bootScript,
      '  }',
      '  if(PKG_URL&&typeof fetch==="function"){',
      '    fetch(PKG_URL,{credentials:"same-origin"}).then(function(r){return r.ok?r.arrayBuffer():null;},function(){return null;})',
      '      .then(function(buf){start(buf?new Uint8Array(buf):null);});',
      '  }else{start(null);}',
      '})();',
    ].join('\n');
  }

  function startWorker(onError) {
    if (typeof Worker !== 'function' || typeof Blob !== 'function') return null;
    try {
      const url = URL.createObjectURL(new Blob([runtimeBody(true)], { type: 'text/javascript' }));
      const w = new Worker(url);
      w.onmessage = (e) => handleMsg(e.data);
      w.onerror = () => { URL.revokeObjectURL(url); w.terminate(); onError(); };
      return {
        post: (m) => w.postMessage(m),
        close: () => { URL.revokeObjectURL(url); w.terminate(); },
      };
    } catch (_e) {
      return null;
    }
  }

  function startIframe() {
    const f = document.createElement('iframe');
    f.style.cssText = 'position:fixed;right:0;bottom:0;width:200px;height:120px;opacity:0.01;border:0;pointer-events:none;z-index:2147483647';
    document.body.appendChild(f);
    const onMsg = (e) => { if (e.source === f.contentWindow) handleMsg(e.data); };
    window.addEventListener('message', onMsg);
    f.srcdoc = '<!DOCTYPE html><html><head><meta charset="utf-8"></head><body><script>' + runtimeBody(false) + '<' + '/script></body></html>';
    return {
      post: (m) => f.contentWindow && f.contentWindow.postMessage(m, '*'),
      close: () => { window.removeEventListener('message', onMsg); f.remove(); },
    };
  }

  function load() {
    if (bootPromise) return bootPromise;
    bootPromise = new Promise((resolve, reject) => {
      soBuf = '';
      seBuf = '';
      const to = setTimeout(() => { readyWaiter = null; reject(new Error('MicroHs session boot timed out')); }, MHS_BOOT_TIMEOUT_MS);
      readyWaiter = () => {
        clearTimeout(to);
        loadWasmBundledAssets(mountFiles, mountPkgModules)
          .then(() => feedRaw(['import Sabela.Display', 'pure () :: IO ()']))
          .then(() => { ready = true; resolve(); }, reject);
      };
      transport = startWorker(() => { if (!ready) transport = startIframe(); }) || startIframe();
    });
    return bootPromise;
  }

  function sendLine(s) {
    if (transport) transport.post({ sws: 'input', s: s });
  }

  function writeFile(path, content) {
    if (transport) transport.post({ sws: 'writeFile', path: path, content: content });
  }

  function waitFor(pred, ms) {
    if (pred()) return Promise.resolve();
    return new Promise((resolve, reject) => {
      const entry = { pred, resolve, to: null };
      entry.to = setTimeout(() => {
        const idx = soWaiters.indexOf(entry);
        if (idx >= 0) soWaiters.splice(idx, 1);
        reject(new Error('MicroHs feed timed out'));
      }, ms);
      soWaiters.push(entry);
    });
  }

  function parseRegion(region) {
    const out = [];
    const err = [];
    for (const line of region.split('\n')) {
      if (line.startsWith('> ') || line.startsWith('mhs> ') || line.length === 0) continue;
      if (/^putStrLn "@@SW[SE]\d+@@"/.test(line)) continue;
      if (/^loaded .+ \(.+\.hs\)$/.test(line)) continue;
      if (/^Loading (?:embedded )?package /.test(line)) continue;
      if (/\*\*\* Exception|(^|\s)error:|no location:|\.hs:\d+:\d+:/.test(line)) err.push(line);
      else out.push(line);
    }
    return { out: out.join('\n'), err: err.join('\n') };
  }

  function isSentinelDone(E, mark) {
    if (soBuf.indexOf(E + '\n', mark) >= 0) return true;
    const echo = 'putStrLn "' + E + '"';
    const echoIdx = soBuf.indexOf(echo, mark);
    if (echoIdx < 0) return false;
    return /\n(?:mhs)?> $/.test(soBuf.slice(echoIdx + echo.length));
  }

  function sliceRegion(buf, S, E, mark) {
    const sStart = buf.indexOf(S + '\n', mark);
    const from = sStart >= 0 ? sStart + (S + '\n').length : mark;
    let end = buf.indexOf(E + '\n', from);
    if (end < 0) {
      const echoIdx = buf.indexOf('putStrLn "' + E + '"', from);
      end = echoIdx >= 0 ? echoIdx : buf.length;
    }
    return buf.slice(from, end);
  }

  async function feedRaw(lines) {
    const id = ++feedId;
    const S = '@@SWS' + id + '@@';
    const E = '@@SWE' + id + '@@';
    const mark = soBuf.length;
    sendLine('putStrLn "' + S + '"');
    for (const l of lines) if (l.trim().length) sendLine(l);
    sendLine('putStrLn "' + E + '"');
    await waitFor(() => isSentinelDone(E, mark), MHS_FEED_TIMEOUT_MS);
    return parseRegion(sliceRegion(soBuf, S, E, mark));
  }

  // Fast path: evaluate a single IO () expression in 2 lines (putStrLn S >> expr,
  // then putStrLn E on its own line so compile/runtime errors never hang).
  async function feedIORaw(expr) {
    const id = ++feedId;
    const S = '@@SWS' + id + '@@';
    const E = '@@SWE' + id + '@@';
    const mark = soBuf.length;
    sendLine('putStrLn "' + S + '" >> (' + expr + ')');
    sendLine('putStrLn "' + E + '"');
    await waitFor(() => isSentinelDone(E, mark), MHS_FEED_TIMEOUT_MS);
    return parseRegion(sliceRegion(soBuf, S, E, mark));
  }

  function feedIO(expr) {
    const run = async () => { await load(); return feedIORaw(expr); };
    chain = chain.then(run, run);
    return chain;
  }

  function feed(lines) {
    const run = async () => { await load(); return feedRaw(lines); };
    chain = chain.then(run, run);
    return chain;
  }

  async function loadModule(name, source) {
    await load();
    writeFile(MHS_EMBED.home + '/' + name.replace(/\./g, '/') + '.hs', source);
    const res = await feed([loadedModules.has(name) ? ':reload' : 'import ' + name]);
    if (!res.err) loadedModules.add(name);
    return res;
  }

  function mountFiles(files) {
    if (!files || typeof files !== 'object') return;
    for (const [rel, content] of Object.entries(files)) {
      if (typeof content === 'string') writeFile(MHS_EMBED.home + '/' + rel.replace(/^\/+/, ''), content);
    }
  }

  function mountPkgModules(mods, pkgFile) {
    if (!Array.isArray(mods)) return;
    const pkg = typeof pkgFile === 'string' && pkgFile ? pkgFile : 'sabela-prelude-0.1.0.pkg';
    for (const mod of mods) {
      if (typeof mod === 'string' && mod) {
        writeFile('/home/mhs-0.18.4.0/' + mod.replace(/^\/+/, '').replace(/\.txt$/, '') + '.txt', pkg);
      }
    }
  }

  async function reset() {
    while (soWaiters.length) {
      const w = soWaiters.pop();
      clearTimeout(w.to);
      w.resolve();
    }
    if (transport) {
      transport.close();
      transport = null;
    }
    bootPromise = null;
    ready = false;
    readyWaiter = null;
    chain = Promise.resolve();
    loadedModules.clear();
    soBuf = '';
    seBuf = '';
    await load();
    return { out: '', err: '' };
  }

  function getMemoryStats() {
    if (!memBytes) return null;
    return { msLiveBytes: memBytes, msMaxLiveBytes: peakMemBytes || memBytes, msMemInUseBytes: memBytes, msGcs: feedId };
  }

  return {
    load, feed, feedIO, reset, writeFile, loadModule, mountFiles, getMemoryStats,
    get available() { return ready; },
  };
})();
// ── Cell → REPL input + dependency tracking ──────────────────────────────
//
// The runner drives ONE persistent `mhsi` REPL (see 03-mhs-engine.js). Each cell
// is fed as REPL input — definitions accumulate, expressions print. Dependency
// tracking decides which cells to (re)feed so an edit only re-runs its dependents.

// A cell is a declaration if it binds/imports/declares rather than being a bare
// expression. (Kept for classification by other partials.)
function isDeclarationCell(code) {
  const lines = code.split('\n').filter((l) => l.trim() && !/^\s*--/.test(l));
  if (lines.length === 0) return true; // empty → nothing to print
  if (/^\s*import\b/m.test(code)) return true;
  if (/^(data|newtype|type|class|instance|infix|infixl|infixr)\b/m.test(code)) return true;
  if (/^\s*(let|if|case|do)\b/.test(lines[0])) return false;
  // A binding, top-level IO bind (`df <- ...`), or type signature at column 0,
  // ignoring `::` inside parens (`(65 :: Int)`), strings, and `==`.
  if (!/^\s/.test(lines[0])) {
    const firstNoStr = lines[0].replace(/"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'/g, '');
    if (/^[a-z_][\w']*(?:\s*,\s*[a-z_][\w']*)*\s*::/.test(firstNoStr)) return true;
    if (/^(?:[a-z_][\w']*|\([^)]+\))\s*<-/.test(firstNoStr)) return true;
    if (/^(?:[a-z_][\w']*|\([^)]+\))[^=]*(?<![><\/=!:@#$%^&*+\-.])=(?![=><])/.test(firstNoStr))
      return true;
  }
  return false;
}

// A ghci-style `let x = e` (no `in`): goes into main's do-block, not module
// scope (`let x = e` is illegal at the top level), and stays in scope for every
// later cell's statement.
function isLetCell(code) {
  return /^\s*let\b/.test(code) && !/\bin\b/.test(code);
}

// ── Dependency tracking (mirrors src/Sabela/Topo.hs) ─────────────────────────
// A cell depends on whichever cell first defines a name it uses; editing a cell
// only re-runs its transitive dependents, not the whole notebook.

// Top-level names a cell defines: bindings/signatures at column 0, data/newtype
// (+ their constructors), type/class names, and ghci `let x = …`.
function cellDefs(code) {
  const defs = new Set();
  for (const raw of code.split('\n')) {
    const line = raw.replace(/--.*$/, '');
    let m;
    if ((m = line.match(/^\s*(?:data|newtype)\s+([A-Z][\w']*)/))) {
      defs.add(m[1]);
      const rhs = line.slice(line.indexOf('=') + 1);
      if (line.includes('=')) for (const c of rhs.matchAll(/\b([A-Z][\w']*)\b/g)) defs.add(c[1]);
    } else if ((m = line.match(/^\s*(?:type|class)\s+([A-Z][\w']*)/))) {
      defs.add(m[1]);
    } else if ((m = line.match(/^\s*let\s+([a-z_][\w']*)\s*=/))) {
      defs.add(m[1]);
    } else if ((m = line.match(/^([a-z_][\w']*)\s*<-/))) {
      if (m[1] !== '_') defs.add(m[1]);
    } else if ((m = line.match(/^\(([^)]+)\)\s*<-/))) {
      for (const id of m[1].matchAll(/\b([a-z_][\w']*)\b/g)) {
        if (id[1] !== '_') defs.add(id[1]);
      }
    } else if ((m = line.match(/^([a-z_][\w']*)\s*(?:::|[^=]*=(?!=))/))) {
      defs.add(m[1]);
    }
  }
  return defs;
}

// Every identifier a cell references (comments stripped).
function cellUses(code) {
  const uses = new Set();
  for (const m of code.replace(/--.*$/gm, '').matchAll(/[A-Za-z_][\w']*/g)) uses.add(m[0]);
  return uses;
}

// Dependency graph in BOTH directions. First cell to define a name owns it
// (first-wins, like Topo's defMap). revDeps: definer → its dependents (downstream,
// for "what to re-run on edit"); fwdDeps: cell → cells it depends on (upstream,
// for "what must be fed first" in the stateful REPL).
function buildDeps(cells) {
  const defMap = new Map();
  cells.forEach((c, i) => {
    for (const name of cellDefs(c.code)) if (!defMap.has(name)) defMap.set(name, i);
  });
  const revDeps = new Map();
  const fwdDeps = new Map();
  cells.forEach((c, i) => {
    for (const name of cellUses(c.code)) {
      const dk = defMap.get(name);
      if (dk !== undefined && dk !== i) {
        if (!revDeps.has(dk)) revDeps.set(dk, new Set());
        revDeps.get(dk).add(i);
        if (!fwdDeps.has(i)) fwdDeps.set(i, new Set());
        fwdDeps.get(i).add(dk);
      }
    }
  });
  return { revDeps, fwdDeps };
}

// Transitive dependents of `root` (including root itself).
function affectedFrom(root, revDeps) {
  const seen = new Set([root]);
  const queue = [root];
  while (queue.length) {
    for (const d of revDeps.get(queue.shift()) || []) {
      if (!seen.has(d)) {
        seen.add(d);
        queue.push(d);
      }
    }
  }
  return seen;
}

// Turn a cell's source into REPL input lines (kept for compatibility/tests).
function cellToReplLines(code) {
  const units = [];
  for (const raw of code.split('\n')) {
    const line = raw.replace(/\s+$/, '');
    if (!line.trim() || /^\s*--/.test(line)) continue;
    if (/^\s/.test(line) && units.length) units[units.length - 1] += ' ' + line.trim();
    else units.push(line.trim());
  }
  return units.map((u) => {
    const m = u.match(/^let\s+(.+)$/);
    return m && !/\bin\b/.test(u) ? m[1] : u;
  });
}

// Assemble the ordered cell closure into a single Haskell module (`SabelaCells`)
// written to Module.FS so MicroHs parses full multi-line layout (`do`, `case`,
// `where`, multi-clause defs). Returns `{ source, evalCells, lineMap }`.
// Detect whether any cell in the closure uses Sabela.Picture or Sabela.Widgets
// so plain Haskell notebooks skip compiling unused preludes on cold start.
const PICTURE_RE =
  /\b(Sabela\.Picture|Picture|circle|rectangle|polyline|polygon|fromSvg|defaultCanvas|renderSvg|svgBody|pictureOn|strokeWidth|translate|rotate|group)\b/;
const WIDGETS_RE =
  /\b(Sabela\.Widgets|Sabela\.Scatter|Widget|showWidget|mkWidget|currentValue|constWidget|widgetGet|widgetRead|htmlWidget|slider|dropdown|checkbox|textInput|button|labeled|hstack|vstack|grid|panel|collapsible|collapsibleOpen|tab|tabs|form|widgetList|inputList|heading|caption|divider|editTable|buildWidget|buildAnyWidget|anyWidget|anyWidgetBuilder|scatterSelect|scatterSelectWith|defScatter|ScatterOpts)\b/;

// Split a line into `[code, comment]` where `--` starts outside string literals.
function splitLineComment(line) {
  let inStr = false;
  for (let i = 0; i < line.length; i++) {
    const ch = line[i];
    if (ch === '"' && line[i - 1] !== '\\') inStr = !inStr;
    else if (!inStr && ch === '-' && line[i + 1] === '-') {
      return [line.slice(0, i), line.slice(i)];
    }
  }
  return [line, ''];
}

// Desugar GHCi-style top-level `pat <- ioExpr` binds (preserving line count for
// error attribution) into `pat = SabelaUnsafe.unsafePerformIO (ioExpr)`.
function desugarTopBinds(codeLines) {
  const out = codeLines.slice();
  let usedUnsafe = false;
  for (let i = 0; i < out.length; i++) {
    const line = out[i];
    if (/^\s/.test(line) || /^\s*--/.test(line)) continue;
    const [codePart] = splitLineComment(line);
    const noStr = codePart.replace(/"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'/g, '');
    const m = noStr.match(/^([a-z_][\w']*|\([^)]+\))\s*<-/);
    if (!m) continue;
    const arrowIdx = codePart.indexOf('<-');
    if (arrowIdx < 0) continue;
    usedUnsafe = true;
    const pat = codePart.slice(0, arrowIdx).trimEnd();
    const rhsRest = line.slice(arrowIdx + 2);
    // Find the last indented continuation line belonging to this bind.
    let end = i;
    while (end + 1 < out.length) {
      const next = out[end + 1];
      if (next.trim() === '' || /^\s/.test(next)) end++;
      else break;
    }
    while (end > i && (out[end].trim() === '' || /^\s*--/.test(out[end]))) end--;
    if (end === i) {
      const [rhsCode, rhsComment] = splitLineComment(rhsRest);
      out[i] = pat + ' = SabelaUnsafe.unsafePerformIO (' + rhsCode.trim() + ')' + (rhsComment ? ' ' + rhsComment : '');
    } else {
      out[i] = pat + ' = SabelaUnsafe.unsafePerformIO (' + rhsRest;
      const [endCode, endComment] = splitLineComment(out[end]);
      out[end] = endCode.trimEnd() + ')' + (endComment ? ' ' + endComment : '');
    }
    i = end;
  }
  return { lines: out, usedUnsafe };
}

// Split a declaration cell into `{ decls, trailingExpr }` when its final
// top-level block is a bare expression (e.g. `fibs = ...\ntake n fibs`).
function splitTrailingExpr(codeLines) {
  let lastTop = -1;
  for (let idx = codeLines.length - 1; idx >= 0; idx--) {
    const l = codeLines[idx];
    if (!l.trim() || /^\s*--/.test(l)) continue;
    if (!/^\s/.test(l)) {
      lastTop = idx;
      break;
    }
  }
  if (lastTop <= 0) return { decls: codeLines, trailingExpr: null };
  const head = splitLineComment(codeLines[lastTop])[0].trim();
  const isDeclHead =
    /^(?:data|newtype|type|class|instance|infix[lr]?|default|foreign)\b/.test(head) ||
    /^[a-z_(][\w',\s()]*\s*::/.test(head) ||
    /^(?:[a-z_][\w']*|\([^)]+\))(?:\s+[^=<-]+)*\s*(?:=(?!=)|<-|\|)/.test(head);
  if (isDeclHead) return { decls: codeLines, trailingExpr: null };
  return {
    decls: codeLines.slice(0, lastTop),
    trailingExpr: codeLines.slice(lastTop),
  };
}

function assembleModule(live, order, affected) {
  const combined = order.map((i) => live[i].code).join('\n');
  const imports = ['import Sabela.Display'];
  if (PICTURE_RE.test(combined)) imports.push('import Sabela.Picture');
  if (WIDGETS_RE.test(combined)) imports.push('import Sabela.Widgets');
  if (/\b(scatterSelect|scatterSelectWith|defScatter|ScatterOpts)\b/.test(combined)) {
    imports.push('import Sabela.Scatter');
  }
  const seenImports = new Set(imports);
  const bodyLines = [];
  const evalCells = [];
  const lineMap = [];

  for (const i of order) {
    const rawLines = live[i].code.split('\n');
    const codeLines = [];
    for (const line of rawLines) {
      if (/^\s*--\s*(hide|cabal:)/i.test(line)) continue;
      if (/^\s*import\b/.test(line)) {
        const imp = line.trim();
        if (!seenImports.has(imp)) {
          seenImports.add(imp);
          imports.push(imp);
        }
      } else {
        codeLines.push(line);
      }
    }
    const body = codeLines.join('\n').trim();
    if (!body) continue;

    const startOffset = bodyLines.length;
    if (isLetCell(body)) {
      const stripped = body.replace(/^\s*let\s+/, '');
      for (const l of stripped.split('\n')) bodyLines.push(l);
    } else if (isDeclarationCell(body)) {
      const { decls, trailingExpr } = splitTrailingExpr(codeLines);
      const desugared = desugarTopBinds(decls);
      if (desugared.usedUnsafe) {
        const imp = 'import qualified System.IO.Unsafe as SabelaUnsafe';
        if (!seenImports.has(imp)) {
          seenImports.add(imp);
          imports.push(imp);
        }
      }
      for (const l of desugared.lines) bodyLines.push(l);
      if (trailingExpr) {
        bodyLines.push('_sabela_val_' + i + ' =');
        for (const l of trailingExpr) bodyLines.push('  ' + l);
        if (affected.has(i)) evalCells.push(i);
      }
    } else {
      bodyLines.push('_sabela_val_' + i + ' =');
      for (const l of codeLines) bodyLines.push('  ' + l);
      if (affected.has(i)) evalCells.push(i);
    }
    lineMap.push({ cellIndex: i, startOffset, endOffset: bodyLines.length - 1 });
    bodyLines.push('');
  }

  const header = ['module SabelaCells where', ...imports, ''];
  const headerLen = header.length;
  const adjustedMap = lineMap.map((m) => ({
    cellIndex: m.cellIndex,
    startLine: headerLen + m.startOffset + 1,
    endLine: headerLen + m.endOffset + 1,
  }));
  return {
    source: [...header, ...bodyLines].join('\n'),
    evalCells,
    lineMap: adjustedMap,
  };
}

// Attribute `SabelaCells.hs:LINE:COL:` compile errors back to the cell that
// owns that line. Returns a Map<cellIndex, string[]>; unmapped errors fall back
// to key -1.
function mapModuleErrors(errText, lineMap) {
  const byCell = new Map();
  if (!errText || !errText.trim()) return byCell;
  const push = (idx, line) => {
    if (!byCell.has(idx)) byCell.set(idx, []);
    byCell.get(idx).push(line);
  };
  let lastCell = -1;
  for (const line of errText.split('\n')) {
    const m = line.match(/SabelaCells\.hs(?::(\d+):|":\s*line\s*(\d+))/);
    if (m) {
      const ln = parseInt(m[1] || m[2], 10);
      const hit = lineMap.find((r) => ln >= r.startLine && ln <= r.endLine);
      lastCell = hit ? hit.cellIndex : -1;
    }
    push(lastCell, line);
  }
  return byCell;
}
// ── Fork nudge: route unsupported cells to the full toolchain ────────────

// Extract package names from `-- cabal: build-depends: ...` lines.
function parseCabalDeps(code) {
  const deps = [];
  for (const line of code.split('\n')) {
    const m = line.match(/^\s*--\s*cabal:\s*build-depends:\s*(.+)$/i);
    if (!m) continue;
    for (const part of m[1].split(',')) {
      const name = part.trim().split(/[\s<>=^&|]/)[0];
      if (name) deps.push(name.toLowerCase());
    }
  }
  return deps;
}

// Does this cell need full Sabela (a Hackage import MicroHs can't satisfy)?
// Checked up front, before compiling, on the cell's own source.
function cellNeedsFork(code) {
  if (CABAL_META.test(code)) {
    const deps = parseCabalDeps(code);
    if (deps.length === 0) return true;
    if (deps.some((p) => !WASM_BUNDLED_PACKAGES.has(p))) return true;
  }
  return UNSUPPORTED_IMPORTS.some(
    (entry) => !WASM_BUNDLED_PACKAGES.has(entry.pkg) && entry.re.test(code)
  );
}

// Does this compiler stderr look like an unsupported-feature/missing-package
// miss (vs an ordinary type error the author can fix in-browser)?
function stderrNeedsFork(stderr) {
  if (!stderr) return false;
  return UNSUPPORTED_STDERR.some((re) => re.test(stderr));
}

// A per-cell "needs full Sabela" prompt: a POST form to /_hub/fork/<slug>. The
// collection reader iframe already grants allow-forms, so the submit works
// inside it. Opens in a new tab to match the share banner's fork button.
function forkNudge(slug) {
  const wrap = document.createElement('div');
  wrap.className = 'swasm-fork';
  const msg = document.createElement('span');
  msg.className = 'swasm-fork-msg';
  msg.textContent = 'This needs full Sabela — ';
  const form = document.createElement('form');
  form.method = 'post';
  form.action = '/_hub/fork/' + encodeURIComponent(slug);
  form.target = '_blank';
  form.style.display = 'inline';
  const btn = document.createElement('button');
  btn.type = 'submit';
  btn.className = 'swasm-fork-btn';
  btn.textContent = 'Fork to run ▸';
  form.appendChild(btn);
  wrap.appendChild(msg);
  wrap.appendChild(form);
  return wrap;
}
// ── Shims for the shared MIME renderer (mime-render.js) ───────────────────
//
// The shared renderer calls a few globals that, in the editor, live in other
// partials (19-theme.js, 17-render-prose.js). The export page does not load
// those, so we provide minimal stand-ins with the same names. `_activeTextInput`
// is editor-only state; here it stays a permanently-null global so the
// renderer's focus-restore branch is simply skipped.
var _activeTextInput = null;

const IFRAME_CONTROL_CSS =
  'input[type=text],input[type=number],select{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:5px 10px;font-family:inherit;font-size:13px;line-height:1.4;outline:none;transition:border-color .15s,box-shadow .15s}' +
  'input[type=text]:focus,input[type=number]:focus,select:focus{border-color:var(--sabela-accent,#509ee3);box-shadow:0 0 0 3px rgba(var(--sabela-accent-rgb,80,158,227),.16)}' +
  'select{cursor:pointer;padding-right:24px}' +
  'button{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:6px 14px;font-family:inherit;font-size:13px;font-weight:700;line-height:1.35;cursor:pointer;transition:background .15s,border-color .15s,color .15s}' +
  'button:hover:not(:disabled){border-color:var(--sabela-accent,#509ee3);color:var(--sabela-accent,#509ee3);background:var(--sabela-accent-dim,#eef6fc)}' +
  'input[type=checkbox]{width:16px;height:16px;accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle}' +
  'input[type=range]{-webkit-appearance:none;appearance:none;height:4px;border-radius:999px;background:var(--sabela-input-border,#dde2e7);accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle;min-width:140px}' +
  'input[type=range]::-webkit-slider-thumb{-webkit-appearance:none;width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'input[type=range]::-moz-range-thumb{width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'code{font-family:var(--sabela-font-mono);font-size:12px;background:var(--sabela-surface,#f4f7f9);color:var(--sabela-fg-bright,#4c5773);padding:1px 5px;border-radius:4px}';

// Base style injected into every text/html output iframe — mirrors the editor's
// iframeBaseStyle so HTML/SVG widgets look the same in a share. Reads theme
// CSS vars when present, with editor-matching fallbacks.
function iframeBaseStyle() {
  const cs = getComputedStyle(document.documentElement);
  const v = (n, d) => (cs.getPropertyValue(n) || d).trim();
  const bg = v('--bg-cell', v('--output-html-bg', '#ffffff'));
  const fg = v('--fg-bright', v('--output-html-fg', '#4c5773'));
  const accent = v('--accent', '#509ee3');
  return (
    `<style>:root{${notebookPaletteVars(v, bg, fg, accent)}}*{box-sizing:border-box}` +
    `body{background:${bg};color:${fg};` +
    `font-family:var(--sabela-font-sans);font-size:13.5px;line-height:1.5;` +
    `margin:0;padding:8px 10px}` +
    `${IFRAME_CONTROL_CSS}</style>`
  );
}

// The page's palette, handed to the iframe so a grid renders in the share's
// theme rather than as a white card — the editor's notebookPaletteVars.
function notebookPaletteVars(v, bg, fg, accent) {
  const dark = document.documentElement.dataset.theme === 'dark';
  return [
    `--sabela-surface:${v('--bg-output', dark ? '#22282d' : '#f4f7f9')}`,
    `--sabela-raised:${v('--bg-cell', bg)}`,
    `--sabela-fg:${v('--fg', fg)}`,
    `--sabela-fg-bright:${v('--fg-bright', fg)}`,
    `--sabela-dim:${v('--fg-dim', dark ? '#7d8891' : '#949aab')}`,
    `--sabela-border:${v('--border', dark ? '#3b444c' : '#eeecec')}`,
    `--sabela-input-border:${dark ? '#48525b' : '#dde2e7'}`,
    `--sabela-accent:${accent}`,
    `--sabela-accent-soft:${v('--accent-soft', dark ? '#93c6f2' : '#2d86d4')}`,
    `--sabela-accent-dim:${v('--accent-dim', dark ? '#2f4357' : '#eef6fc')}`,
    `--sabela-accent-rgb:${v('--accent-rgb', dark ? '108,176,236' : '80,158,227')}`,
    `--sabela-danger:${v('--red', dark ? '#ef8c8c' : '#ed6e6e')}`,
    `--sabela-shadow:${v('--shadow-soft', dark ? '0 1px 3px rgba(0,0,0,0.3)' : '0 1px 3px rgba(76,87,115,0.09)')}`,
    "--sabela-font-sans:'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif",
    "--sabela-font-mono:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace",
  ].join(';');
}

// KaTeX-before-marked pass for text/markdown output. The export page loads
// marked + katex from CDN; if katex is absent this is a safe no-op that returns
// the source unchanged for marked to handle.
function renderMathInMarkdown(src) {
  let s = src || '';
  if (typeof katex === 'undefined') return s;
  s = s.replace(/\$\$([\s\S]+?)\$\$/g, (m, tex) => {
    try {
      return katex.renderToString(tex.trim(), { displayMode: true, throwOnError: false });
    } catch (_e) {
      return m;
    }
  });
  s = s.replace(/(^|[^\\$])\$([^\$\n]+?)\$(?!\d)/g, (m, pre, tex) => {
    try {
      return pre + katex.renderToString(tex, { displayMode: false, throwOnError: false });
    } catch (_e) {
      return m;
    }
  });
  return s;
}
// ── UI: decorate the export DOM with Run controls + editable sources ─────
//
// EVERY haskell code cell must get its own Run control, in place. The export DOM
// renders each ```haskell fence as one code-cell element, in source order, so
// the Nth code-cell element is the Nth haskell cell parsed from the island.
// Observed export shapes (see findCodeCellHosts):
//   - server seed/static export: <pre class="code"><code class="language-haskell">
//   - client notebook-mode (dashboard.html): <div class="dash-code">…</div>
// Only when NO per-cell code DOM exists (plain dashboard mode hides source) do we
// fall back to a single self-contained panel listing each cell. Each cell gets a
// <textarea> (lightly editable — NOT CodeMirror), a Run button, an output slot,
// and a status line.

// Styles for the injected controls — the Sabela editor's cell shape (white
// card, gutter with cell number + lang, run button, top-bordered output).
// Colours follow the export page's own tokens (hub page or dashboard), with
// the editor's light values as the fallback. Tokens are scoped to .swasm-cell
// so they don't leak into the export page.
function injectRunStyles() {
  if (document.getElementById('swasm-style')) return;
  const s = document.createElement('style');
  s.id = 'swasm-style';
  s.textContent = [
    '.swasm-cell{--sb:var(--bg-cell,var(--bg-card,#fff));',
    '--so:var(--bg-output,var(--bg-muted,#f4f7f9));--sf:var(--fg-bright,var(--fg,#4c5773));',
    '--sd:var(--fg-dim,#949aab);--sbd:var(--border,#eeecec);--sac:var(--accent,#509ee3);',
    '--sad:var(--accent-dim,#eef6fc);--sg:var(--green,#84bb4c);--sr:var(--red,#ed6e6e);',
    "--sm:var(--font-mono,'Nordwand Mono','JetBrains Mono',ui-monospace,monospace);",
    'position:relative;background:var(--sb);border:1px solid var(--sbd);border-radius:.5rem;',
    'box-shadow:0 1px 3px rgba(76,87,115,.09);overflow:hidden;margin:.75rem 0}',
    '.swasm-cell.running{border-color:var(--sac)}',
    '.swasm-cell.has-error{border-color:var(--sr)}',
    '.swasm-gutter{display:flex;align-items:center;gap:8px;padding:8px 12px 0;',
    'font-family:var(--sm);font-size:11px;color:var(--sd)}',
    '.swasm-num{min-width:14px;text-align:right;color:var(--sd)}',
    '.swasm-lang{color:var(--sd)}',
    '.swasm-status{color:var(--sac)}',
    // Always visible (not hover-revealed like the editor) — this is a runner, so
    // the run affordance stays in the cell at full opacity.
    '.swasm-actions{position:absolute;top:6px;right:8px;z-index:5}',
    '.swasm-run{display:inline-flex;align-items:center;gap:4px;height:1.5rem;padding:0 .5rem;',
    "font:700 .75rem var(--font-sans,'Lato',system-ui,sans-serif);border:0;border-radius:.25rem;",
    'background:transparent;color:var(--sf);cursor:pointer;line-height:1}',
    '.swasm-run svg{width:12px;height:12px;color:var(--sg)}',
    '.swasm-run:hover{color:var(--sac);background:var(--sad)}',
    '.swasm-run:disabled{opacity:.5;cursor:default}',
    '.swasm-ed{position:relative;overflow:hidden}',
    '.swasm-hl,.swasm-src{margin:0;border:0;box-sizing:border-box;font-family:var(--sm);',
    'font-size:.8125rem;line-height:1.65;padding:4px 14px 10px;tab-size:2;',
    'white-space:pre;overflow-wrap:normal;word-break:normal}',
    '.swasm-hl{position:absolute;inset:0;overflow:hidden;pointer-events:none;',
    'background:transparent;color:var(--sf)}',
    '.swasm-hl code{font:inherit;background:transparent;display:block;white-space:pre}',
    '.swasm-src{position:relative;display:block;width:100%;background:transparent;',
    'resize:vertical;overflow:auto;color:var(--sf)}',
    '.swasm-ed.has-hl .swasm-src{color:transparent;caret-color:var(--sf)}',
    '.swasm-ed.has-hl .swasm-src::selection{background:var(--selection,rgba(80,158,227,.3))}',
    '.swasm-src:focus{outline:none}',
    '.swasm-out{border-top:1px solid var(--sbd);padding:10px 14px;background:var(--so);',
    'font-family:var(--sm);font-size:.78rem;line-height:1.5;color:var(--sf);white-space:pre-wrap;',
    'word-break:break-word;max-height:500px;overflow:auto}',
    '.swasm-out:empty{display:none}',
    '.swasm-out .cell-output{white-space:pre-wrap;font-family:inherit;color:var(--sf)}',
    '.swasm-out .cell-output.error{color:var(--sr)}',
    '.swasm-fork{font-size:.8125rem;color:var(--sd)}',
    '.swasm-fork-btn{cursor:pointer;border:1px solid var(--sac);border-radius:.375rem;',
    'padding:.25rem .625rem;margin-left:6px;background:var(--sac);color:#fff;',
    "font:700 .75rem var(--font-sans,'Lato',system-ui,sans-serif)}",
  ].join('');
  document.head.appendChild(s);
}

// Build one cell's control block in the editor's shape: gutter (number + lang),
// hover-revealed Run action, editable source, output slot.
// Returns { root, textarea, out, status, runBtn } for the runner to drive.
function buildCellControls(cell) {
  const root = document.createElement('div');
  root.className = 'swasm-cell code';
  root.dataset.cellIndex = cell.index;

  const gutter = document.createElement('div');
  gutter.className = 'swasm-gutter';
  const num = document.createElement('span');
  num.className = 'swasm-num';
  num.textContent = cell.index + 1;
  const lang = document.createElement('span');
  lang.className = 'swasm-lang';
  lang.textContent = 'hs';
  const status = document.createElement('span');
  status.className = 'swasm-status';
  gutter.append(num, lang, status);

  const actions = document.createElement('div');
  actions.className = 'swasm-actions';
  const runBtn = document.createElement('button');
  runBtn.type = 'button';
  runBtn.className = 'swasm-run';
  // Sabela's run affordance: the #i-play triangle + "run" (inlined — a standalone
  // bundle has no icon sprite on the export page).
  runBtn.innerHTML =
    '<svg viewBox="0 0 24 24"><polygon points="6 4 20 12 6 20 6 4" fill="currentColor"/></svg>run';
  actions.appendChild(runBtn);

  const ed = document.createElement('div');
  ed.className = 'swasm-ed';
  const pre = document.createElement('pre');
  pre.className = 'swasm-hl';
  pre.setAttribute('aria-hidden', 'true');
  const codeEl = document.createElement('code');
  codeEl.className = 'hljs';
  pre.appendChild(codeEl);

  const cleanCode = (cell.code || '')
    .split('\n')
    .filter((l) => !/^\s*--\s*hide\s*$/.test(l))
    .join('\n');
  const textarea = document.createElement('textarea');
  textarea.className = 'swasm-src';
  textarea.spellcheck = false;
  textarea.value = cleanCode;
  textarea.rows = Math.min(20, Math.max(1, cleanCode.split('\n').length));

  function paintHighlight() {
    if (window.hljs && hljs.getLanguage('haskell')) {
      const v = textarea.value.endsWith('\n') ? textarea.value + ' ' : textarea.value;
      codeEl.innerHTML = hljs.highlight(v, { language: 'haskell' }).value;
      ed.classList.add('has-hl');
    } else {
      ed.classList.remove('has-hl');
      codeEl.textContent = '';
    }
  }
  paintHighlight();
  textarea.addEventListener('input', paintHighlight);
  textarea.addEventListener('scroll', () => {
    pre.scrollTop = textarea.scrollTop;
    pre.scrollLeft = textarea.scrollLeft;
  });
  ed.append(pre, textarea);

  const out = document.createElement('div');
  out.className = 'swasm-out';

  root.append(gutter, actions, ed, out);
  return { root, textarea, out, status, runBtn };
}

// The per-cell code-cell host elements in source order, or [] if this export
// shows no per-cell code DOM. Prefer client notebook `.dash-code` hosts first
// so prose ```haskell snippets never hijack the match.
function findCodeCellHosts() {
  const dash = document.querySelectorAll('.dash-code[data-lang="Haskell"]');
  if (dash.length) return Array.from(dash);
  const seed = document.querySelectorAll('code.language-haskell');
  if (seed.length) {
    return Array.from(seed).map((c) => c.closest('pre') || c.parentNode || c);
  }
  return [];
}

// Remove a cell's frozen export output — the `.out` block(s) the export rendered
// right after the code. The live runner owns output now, so the cached copy would
// just be a stale duplicate.
function dropPreseededOutput(block) {
  let sib = block.nextElementSibling;
  while (sib && sib.classList && sib.classList.contains('out')) {
    const next = sib.nextElementSibling;
    sib.remove();
    sib = next;
  }
}

// Map the N code-cell hosts 1:1 to the N parsed haskell cells in place.
// If the counts do not match, leave the rendered notebook untouched rather
// than appending a broken fallback panel at the bottom.
function mountCellControls(cells) {
  const hosts = findCodeCellHosts();
  if (hosts.length !== cells.length || cells.length === 0) return [];
  const controls = cells.map(buildCellControls);
  hosts.forEach((block, i) => {
    dropPreseededOutput(block);
    block.style.display = 'none';
    block.parentNode.insertBefore(controls[i].root, block.nextSibling);
  });
  return controls;
}

// Render a per-cell run result (or error) into its output slot, reusing the
// shared MIME renderer so output matches the editor. `outputs` is a list of
// { oiMime, oiOutput }; `error` is plain text (or empty).
function renderCellResult(slot, outputs, error) {
  slot.innerHTML = '';
  const merged = mergeOutputs(outputs || []).filter((o) => o.oiOutput && o.oiOutput.trim());
  for (const item of merged) {
    const block = document.createElement('div');
    slot.appendChild(block);
    renderMimeOutput(block, item.oiOutput, item.oiMime);
  }
  if (error && error.trim()) {
    const err = document.createElement('div');
    err.className = 'cell-output error';
    err.textContent = error;
    slot.appendChild(err);
  }
}
// ── Run orchestration: drive the persistent mhsi REPL, dependency-scoped ──
//
// Touching cell K marks it active and re-runs the AFFECTED set (K + its transitive
// dependents that are active). The REPL accumulates definitions (re-feeding a name
// ADDS a clause rather than replacing it), so each recompute `:clear`s and re-feeds
// the affected cells' dependency closure in order — bounded by what those cells
// actually need, not the whole notebook. Base stays loaded, so each feed is ~90ms.

const SwasmState = { controls: [], slug: '', active: new Set() };

// Live source of every cell, from its editable textarea.
function liveCells() {
  return SwasmState.controls.map((c, i) => ({ index: i, code: c.textarea.value }));
}

// Coalesced recompute: a run in flight collects further roots and reruns once.
let swasmBusy = false;
let swasmPending = new Set();
function recompute(idx) {
  if (idx !== undefined) {
    SwasmState.active.add(idx);
    swasmPending.add(idx);
  }
  if (swasmBusy || swasmPending.size === 0) return;
  swasmBusy = true;
  const roots = swasmPending;
  swasmPending = new Set();
  runNotebook(roots).finally(() => {
    swasmBusy = false;
    if (swasmPending.size) recompute();
  });
}

async function runNotebook(roots) {
  const live = liveCells();
  const slug = SwasmState.slug;
  const { revDeps, fwdDeps } = buildDeps(live);

  // affected = roots + their transitive dependents that are active.
  const affected = new Set(roots);
  for (const r of roots)
    for (const a of affectedFrom(r, revDeps)) if (SwasmState.active.has(a)) affected.add(a);

  const forkSet = new Set([...affected].filter((i) => cellNeedsFork(live[i].code)));

  // closure = the affected cells + their transitive upstream deps (the definitions
  // they need in scope), minus fork cells. Fed in source order after a :clear.
  const closure = new Set();
  const stack = [...affected];
  while (stack.length) {
    const i = stack.pop();
    if (forkSet.has(i) || closure.has(i)) continue;
    closure.add(i);
    for (const dep of fwdDeps.get(i) || []) stack.push(dep);
  }
  const order = [...closure].sort((a, b) => a - b);

  setRunning(true);
  for (const i of affected) {
    if (forkSet.has(i)) showForkOnly(SwasmState.controls[i], slug);
    else markCellRunning(SwasmState.controls[i]);
  }

  try {
    await MhsEngine.load();
  } catch (_e) {
    affected.forEach((i) => forkSet.has(i) || showEngineUnavailable(SwasmState.controls[i], slug));
    setRunning(false);
    return;
  }

  const runnable = order.filter((i) => !forkSet.has(i));
  if (runnable.length === 0) {
    setRunning(false);
    return;
  }

  const mod = assembleModule(live, runnable, affected);
  let loadRes;
  try {
    loadRes = await MhsEngine.loadModule('SabelaCells', mod.source);
  } catch (_e) {
    affected.forEach((i) => forkSet.has(i) || showEngineUnavailable(SwasmState.controls[i], slug));
    setRunning(false);
    return;
  }

  if (loadRes.err && loadRes.err.trim()) {
    const errByCell = mapModuleErrors(loadRes.err, mod.lineMap);
    const anyAffectedMatched = [...affected].some((i) => !forkSet.has(i) && errByCell.has(i));
    const fallbackErr = (errByCell.get(-1) || []).join('\n') || loadRes.err;
    for (const i of affected) {
      if (forkSet.has(i)) continue;
      const cellErr = errByCell.has(i)
        ? errByCell.get(i).join('\n')
        : anyAffectedMatched
          ? ''
          : fallbackErr;
      renderCell(SwasmState.controls[i], { out: '', err: cellErr }, slug);
    }
    setRunning(false);
    return;
  }

  const evalSet = new Set(mod.evalCells);
  const usesWidgets = mod.source.includes('import Sabela.Widgets');
  const storeExpr =
    usesWidgets && typeof widgetStoreHaskellExpr === 'function' ? widgetStoreHaskellExpr() : '[]';
  for (const i of affected) {
    if (forkSet.has(i)) continue;
    if (!evalSet.has(i)) {
      renderCell(SwasmState.controls[i], { out: '', err: '' }, slug);
      continue;
    }
    let res;
    try {
      const cmds = usesWidgets
        ? [
            'import Data.IORef (writeIORef)',
            'import Sabela.Widgets (_sabelaCellIdRef, _sabelaWidgetRef)',
            'writeIORef _sabelaCellIdRef ' + JSON.stringify(String(i)),
            'writeIORef _sabelaWidgetRef ' + storeExpr,
            '_sabela_val_' + i,
          ]
        : ['_sabela_val_' + i];
      res = await MhsEngine.feed(cmds);
    } catch (_e) {
      showEngineUnavailable(SwasmState.controls[i], slug);
      continue;
    }
    renderCell(SwasmState.controls[i], res, slug);
  }
  setRunning(false);
}

// Fast reactive update when a widget control changes: update _sabelaWidgetRef
// in mhsi and re-evaluate active downstream cells WITHOUT `:reload` (~120ms),
// keeping the widget's own iframe alive mid-drag.
async function recomputeFromWidget(cellIdx, name, value) {
  if (typeof SwasmWidgets !== 'undefined') SwasmWidgets.set(name, String(value));
  if (swasmBusy || !MhsEngine.available) return;
  const live = liveCells();
  const { revDeps } = buildDeps(live);
  const depSet = affectedFrom(cellIdx, revDeps);
  const quoted = JSON.stringify(name);
  const downstream = live
    .map((c) => c.index)
    .filter(
      (i) =>
        i !== cellIdx &&
        SwasmState.active.has(i) &&
        !cellNeedsFork(live[i].code) &&
        (depSet.has(i) || live[i].code.includes(quoted))
    );
  if (downstream.length === 0) return;
  swasmBusy = true;
  const storeExpr = widgetStoreHaskellExpr();
  try {
    await MhsEngine.feed([
      'import Data.IORef (writeIORef)',
      'import Sabela.Widgets (_sabelaCellIdRef, _sabelaWidgetRef)',
      'writeIORef _sabelaWidgetRef ' + storeExpr,
    ]);
    for (const i of downstream) {
      const res = await MhsEngine.feed([
        'writeIORef _sabelaCellIdRef ' + JSON.stringify(String(i)),
        '_sabela_val_' + i,
      ]);
      renderCell(SwasmState.controls[i], res, SwasmState.slug);
    }
  } finally {
    swasmBusy = false;
    if (swasmPending.size) recompute();
  }
}

// Render one re-run cell's REPL result. A missing-module error → Fork nudge;
// otherwise text output and/or the error text, with the error border.
function renderCell(ctrl, res, slug) {
  ctrl.status.textContent = '';
  ctrl.root.classList.remove('running');
  if (stderrNeedsFork(res.err)) {
    showForkOnly(ctrl, slug);
    return;
  }
  const outputs = parseMimeOutputs(res.out);
  ctrl.root.classList.toggle('has-error', !!res.err.trim());
  renderCellResult(ctrl.out, outputs, res.err);
}

function markCellRunning(ctrl) {
  ctrl.status.textContent = MhsEngine.available ? 'running…' : 'starting Haskell…';
  ctrl.root.classList.add('running');
}

function setRunning(on) {
  SwasmState.controls.forEach((c) => {
    c.runBtn.disabled = on;
    if (!on) c.root.classList.remove('running');
  });
}

// A cell MicroHs can't run shows only the Fork nudge.
function showForkOnly(ctrl, slug) {
  ctrl.status.textContent = '';
  ctrl.root.classList.remove('running');
  ctrl.out.innerHTML = '';
  ctrl.out.appendChild(forkNudge(slug));
}

// The engine could not boot (404 / timeout) — degrade the cell to a Fork nudge.
function showEngineUnavailable(ctrl, slug) {
  ctrl.status.textContent = '';
  ctrl.root.classList.remove('running');
  ctrl.out.innerHTML = '';
  const note = document.createElement('div');
  note.className = 'cell-output';
  note.style.cssText = 'margin-bottom:6px';
  note.textContent = "Couldn't start the in-browser Haskell engine.";
  ctrl.out.appendChild(note);
  ctrl.out.appendChild(forkNudge(slug));
}
// ── Bootstrap: wire everything up on DOMContentLoaded ────────────────────

function initWasmRun() {
  // Dashboard shares intentionally omit code cells; skip mounting the runner.
  if (typeof renderMode !== 'undefined' && renderMode === 'dashboard') return;
  const { source, slug } = readSourceIsland();
  const cells = parseHaskellCells(source);
  if (cells.length === 0) return; // nothing runnable (prose-only share)

  injectRunStyles();
  const controls = mountCellControls(cells);
  if (controls.length === 0) return;

  SwasmState.controls = controls;
  SwasmState.slug = slug;

  // Reactive: a Run click re-runs the cell + its active dependents; so does an
  // edit, after a short quiet period. Only affected cells re-run (dependency
  // scoped), each ~90ms against the warm persistent session.
  let editTimer = null;
  controls.forEach((ctrl, idx) => {
    ctrl.runBtn.addEventListener('click', () => {
      if (editTimer) clearTimeout(editTimer);
      recompute(idx);
    });
    ctrl.textarea.addEventListener('input', () => {
      if (editTimer) clearTimeout(editTimer);
      editTimer = setTimeout(() => recompute(idx), 700);
    });
  });

  // Widget bridge: controls inside output iframes post `{ type: 'widget',
  // cellId, name, value }`. Debounce rapid slider drags so intermediate ticks
  // coalesce while keeping reactive updates snappy (~120ms, no :reload).
  let widgetTimer = null;
  window.addEventListener('message', (e) => {
    const d = e.data;
    if (!d || d.type !== 'widget' || typeof d.name !== 'string') return;
    const cid = Number(d.cellId);
    if (!Number.isFinite(cid)) return;
    if (typeof SwasmWidgets !== 'undefined') SwasmWidgets.set(d.name, String(d.value ?? ''));
    if (widgetTimer) clearTimeout(widgetTimer);
    widgetTimer = setTimeout(() => recomputeFromWidget(cid, d.name, d.value ?? ''), 80);
  });

  // Start warming the MicroHs session immediately on page load so both the
  // WASM boot (~470ms) and Prelude warmup (~1.7s) finish before the first Run.
  MhsEngine.load().catch(() => {});
}

if (document.readyState === 'loading') {
  document.addEventListener('DOMContentLoaded', initWasmRun);
} else {
  initWasmRun();
}
