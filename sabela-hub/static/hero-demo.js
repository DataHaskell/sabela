(function () {
  function initHeroDemo() {
    var sl = document.getElementById('sabela-hero-freq');
    var vl = document.getElementById('sabela-hero-val');
    var cv = document.getElementById('sabela-hero-curve');
    var ar = document.getElementById('sabela-hero-area');
    var st = document.getElementById('sabela-hero-stats');
    var dp = document.getElementById('sabela-hero-dep');
    if (!sl || !cv) return;
    var tm = 0;

    function draw(pulse) {
      var f = parseFloat(sl.value) || 3;
      if (vl) vl.textContent = f.toFixed(1);
      var pts = [];
      var peak = 0;
      var zeros = 0;
      var prev = 0;
      var n = 120;
      for (var i = 0; i <= n; i++) {
        var x = (6 * i) / n;
        var y = Math.sin(f * x) * Math.exp(-0.18 * x);
        if (Math.abs(y) > peak) peak = Math.abs(y);
        if (i > 1 && ((prev < 0 && y >= 0) || (prev > 0 && y <= 0))) zeros++;
        prev = y;
        var px = (10 + (340 * i) / n).toFixed(1);
        var py = (56 - 42 * y).toFixed(1);
        pts.push((i ? 'L' : 'M') + px + ' ' + py);
      }
      var d = pts.join(' ');
      cv.setAttribute('d', d);
      if (ar) ar.setAttribute('d', d + ' L350 56 L10 56 Z');
      if (st) st.textContent = 'peak = ' + peak.toFixed(2) + ' \u00b7 zeros = ' + zeros;
      if (pulse && dp) {
        dp.classList.add('is-recomputing');
        clearTimeout(tm);
        tm = setTimeout(function () {
          dp.classList.remove('is-recomputing');
        }, 260);
      }
    }

    sl.addEventListener('input', function () {
      draw(true);
    });
    draw(false);
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', initHeroDemo);
  } else {
    initHeroDemo();
  }
})();
