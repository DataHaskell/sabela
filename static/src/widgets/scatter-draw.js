// Painting for the scatterSelect widget. Every function here takes a 2d
// context plus the plot record scatter.js builds (box, view, projected pixel
// arrays, colours, labels) and draws; none of them touch the DOM or the
// selection. Sabela.Output.Scatter embeds this file between scatter-view.js
// and scatter.js.

var SABELA_SCATTER_STOPS = [
  [68, 1, 84],
  [59, 82, 139],
  [33, 145, 140],
  [94, 201, 98],
  [253, 231, 37],
];

// The viridis ramp at t in 0..1, as a css colour.
function sabelaScatterRamp(t) {
  if (t < 0) t = 0;
  if (t > 1) t = 1;
  var s = t * 4,
    i = Math.floor(s),
    f = s - i;
  if (i >= 4) {
    i = 3;
    f = 1;
  }
  var a = SABELA_SCATTER_STOPS[i],
    b = SABELA_SCATTER_STOPS[i + 1];
  return (
    'rgb(' +
    Math.round(a[0] + (b[0] - a[0]) * f) +
    ',' +
    Math.round(a[1] + (b[1] - a[1]) * f) +
    ',' +
    Math.round(a[2] + (b[2] - a[2]) * f) +
    ')'
  );
}

var SABELA_SCATTER_CAT_COLORS = [
  '#a78bfa',
  '#4fd1c5',
  '#f6ad55',
  '#60a5fa',
  '#f472b6',
  '#34d399',
];

function sabelaScatterCatColor(catIdx) {
  var k = Math.max(0, Math.round(catIdx)) % SABELA_SCATTER_CAT_COLORS.length;
  return SABELA_SCATTER_CAT_COLORS[k];
}

function sabelaScatterShapePath(c, shape, x, y, r) {
  var k = Math.max(0, Math.round(shape)) % 4;
  if (k === 1) {
    var d = r * 1.18;
    c.moveTo(x, y - d);
    c.lineTo(x + d, y);
    c.lineTo(x, y + d);
    c.lineTo(x - d, y);
    c.closePath();
  } else if (k === 2) {
    var h = r * 1.25;
    c.moveTo(x, y - h);
    c.lineTo(x + h * 0.95, y + h * 0.8);
    c.lineTo(x - h * 0.95, y + h * 0.8);
    c.closePath();
  } else if (k === 3) {
    var s = r * 0.92;
    c.rect(x - s, y - s, s * 2, s * 2);
  } else {
    c.moveTo(x + r, y);
    c.arc(x, y, r, 0, 6.283185307179586);
  }
}

var SABELA_SCATTER_FONT = "'Lato', -apple-system, BlinkMacSystemFont, system-ui, sans-serif";

function sabelaScatterTheme() {
  var root = typeof document !== 'undefined' && document.documentElement
    ? getComputedStyle(document.documentElement)
    : null;
  var v = function (n, d) {
    return (root && root.getPropertyValue(n) ? root.getPropertyValue(n) : d).trim();
  };
  return {
    grid: v('--sabela-border', '#eeecec'),
    axis: v('--sabela-input-border', '#dde2e7'),
    dim: v('--sabela-dim', '#949aab'),
    fg: v('--sabela-fg', '#696e7b'),
    title: v('--sabela-fg-bright', '#4c5773'),
  };
}

// Gridlines, axis rules and tick labels for whatever the view currently frames.
function sabelaScatterPaintAxes(c, p) {
  var t = sabelaScatterTheme();
  var box = p.box;
  var b = sabelaScatterBounds(p.view, box);
  var xt = sabelaScatterTicks(b.minX, b.maxX, 6);
  var yt = sabelaScatterTicks(b.minY, b.maxY, 5);
  var xstep = xt.length > 1 ? xt[1] - xt[0] : 1;
  var ystep = yt.length > 1 ? yt[1] - yt[0] : 1;
  var i;
  c.strokeStyle = t.grid;
  c.lineWidth = 1;
  c.beginPath();
  for (i = 0; i < xt.length; i++) {
    var gx = Math.round(sabelaScatterToX(p.view, box, xt[i])) + 0.5;
    c.moveTo(gx, box.t);
    c.lineTo(gx, box.t + box.h);
  }
  for (i = 0; i < yt.length; i++) {
    var gy = Math.round(sabelaScatterToY(p.view, box, yt[i])) + 0.5;
    c.moveTo(box.l, gy);
    c.lineTo(box.l + box.w, gy);
  }
  c.stroke();
  c.strokeStyle = t.axis;
  c.beginPath();
  c.moveTo(box.l + 0.5, box.t);
  c.lineTo(box.l + 0.5, box.t + box.h + 0.5);
  c.lineTo(box.l + box.w, box.t + box.h + 0.5);
  c.stroke();
  c.fillStyle = t.fg;
  c.font = '11.5px ' + SABELA_SCATTER_FONT;
  c.textAlign = 'center';
  for (i = 0; i < xt.length; i++) {
    var lx = sabelaScatterToX(p.view, box, xt[i]);
    c.fillText(sabelaScatterTickLabel(xt[i], xstep), lx, box.t + box.h + 16);
  }
  c.textAlign = 'end';
  for (i = 0; i < yt.length; i++) {
    var ly = sabelaScatterToY(p.view, box, yt[i]);
    c.fillText(sabelaScatterTickLabel(yt[i], ystep), box.l - 7, ly + 4);
  }
}

// Title, axis names and the colour bar, all outside the clipped plot area.
function sabelaScatterPaintLabels(c, p) {
  var t = sabelaScatterTheme();
  var box = p.box;
  if (p.title) {
    c.fillStyle = t.title;
    c.font = '700 13px ' + SABELA_SCATTER_FONT;
    c.textAlign = 'center';
    c.fillText(p.title, p.w / 2, 17);
  }
  c.fillStyle = t.title;
  c.font = '600 11.5px ' + SABELA_SCATTER_FONT;
  c.textAlign = 'center';
  if (p.xlab) c.fillText(p.xlab, box.l + box.w / 2, p.h - 6);
  if (p.ylab) {
    c.save();
    c.translate(14, box.t + box.h / 2);
    c.rotate(-Math.PI / 2);
    c.fillText(p.ylab, 0, 0);
    c.restore();
  }
  if (!p.hasC || p.isCat) return;
  var bx = box.l + box.w + 18;
  var grad = c.createLinearGradient(0, box.t, 0, box.t + box.h);
  for (var s = 0; s <= 8; s++) {
    grad.addColorStop(s / 8, sabelaScatterRamp(1 - s / 8));
  }
  c.fillStyle = grad;
  c.fillRect(bx, box.t, 10, box.h);
  c.fillStyle = t.fg;
  c.font = '10px ' + SABELA_SCATTER_FONT;
  c.textAlign = 'start';
  c.fillText(String(+p.cmax.toFixed(1)), bx - 3, box.t - 3);
  c.fillText(String(+p.cmin.toFixed(1)), bx - 3, box.t + box.h + 11);
}

// The points themselves: unselected at the caller's alpha, selected on top and
// highlighted with a crisp ring, everything clipped to the plot box.
function sabelaScatterPaintPoints(c, p) {
  var box = p.box;
  var minX = box.l - p.r - 3;
  var maxX = box.l + box.w + p.r + 3;
  var minY = box.t - p.r - 3;
  var maxY = box.t + box.h + p.r + 3;
  var tau = 6.283185307179586;
  c.save();
  c.beginPath();
  c.rect(box.l, box.t, box.w, box.h);
  c.clip();
  c.globalAlpha = p.selected.size > 0 ? Math.min(p.alpha, 0.52) : p.alpha;
  if (!p.hasC) {
    c.fillStyle = p.colorOf(0);
    c.beginPath();
    for (var i = 0; i < p.n; i++) {
      if (p.selected.has(i)) continue;
      var x = p.xs[i];
      var y = p.ys[i];
      if (x < minX || x > maxX || y < minY || y > maxY) continue;
      c.moveTo(x + p.r, y);
      c.arc(x, y, p.r, 0, tau);
    }
    c.fill();
  } else {
    for (var j = 0; j < p.n; j++) {
      if (p.selected.has(j)) continue;
      var cx = p.xs[j];
      var cy = p.ys[j];
      if (cx < minX || cx > maxX || cy < minY || cy > maxY) continue;
      c.fillStyle = p.colorOf(j);
      c.beginPath();
      if (p.isCat) sabelaScatterShapePath(c, p.shapeOf(j), cx, cy, p.r);
      else c.arc(cx, cy, p.r, 0, tau);
      c.fill();
    }
  }
  c.globalAlpha = 1;
  var sr = p.r + 1.1;
  p.selected.forEach(function (k) {
    var sx = p.xs[k];
    var sy = p.ys[k];
    if (sx < minX || sx > maxX || sy < minY || sy > maxY) return;
    c.fillStyle = p.isCat ? p.colorOf(k) : p.selColor;
    c.beginPath();
    if (p.isCat) sabelaScatterShapePath(c, p.shapeOf(k), sx, sy, sr);
    else c.arc(sx, sy, sr, 0, tau);
    c.fill();
    if (p.isCat) {
      c.strokeStyle = '#ffffff';
      c.lineWidth = 1.5;
      c.stroke();
    }
  });
  c.restore();
}
