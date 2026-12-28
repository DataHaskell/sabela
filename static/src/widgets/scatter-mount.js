// ── AnyWidget mount adapter for sabelaScatter ────────────────────
// Mounts a responsive lasso-selectable scatter canvas inside an AnyWidget host
// with accessible zoom/reset/clear controls and syncs selection via model.

var _sabelaScatterMountSeq = window._sabelaScatterMountSeq || 0;

function sabelaScatterMountAnyWidget(el, model) {
  const renderPlot = () => {
    el.innerHTML = '';
    const wrap = document.createElement('div');
    wrap.style.cssText =
      "font-family:var(--sabela-font-sans,'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif);width:100%";

    const bar = document.createElement('div');
    bar.style.cssText =
      'display:flex;align-items:center;justify-content:space-between;gap:8px;margin-bottom:6px;flex-wrap:wrap';
    const status = document.createElement('div');
    status.style.cssText = 'color:var(--sabela-dim,#949aab);font-size:11.5px';

    const ctrls = document.createElement('div');
    ctrls.style.cssText = 'display:inline-flex;align-items:center;gap:4px';
    const mkBtn = (label, title) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.textContent = label;
      b.title = title;
      b.setAttribute('aria-label', title);
      b.style.cssText = 'padding:2px 8px;font-size:12px;min-width:26px;line-height:1.3';
      return b;
    };
    const btnOut = mkBtn('\u2212', 'Zoom out');
    const btnIn = mkBtn('+', 'Zoom in');
    const btnReset = mkBtn('\u21ba', 'Reset view');
    const btnClear = mkBtn('Clear', 'Clear selection');
    btnClear.style.display = 'none';
    const isTouch = window.matchMedia && window.matchMedia('(pointer: coarse)').matches;
    let lassoEnabled = !isTouch;
    const btnLasso = mkBtn('Lasso', 'Toggle lasso selection');
    if (isTouch) {
      btnLasso.setAttribute('aria-pressed', 'false');
      ctrls.append(btnLasso);
    }
    ctrls.append(btnOut, btnIn, btnReset, btnClear);
    bar.append(status, ctrls);

    const cv = document.createElement('canvas');
    const elId = 'saw_sc_' + ++_sabelaScatterMountSeq;
    cv.id = elId;
    const w = Number(model.get('w') || 640);
    const h = Number(model.get('h') || 380);
    cv.width = w;
    cv.height = h;
    cv.style.cssText =
      'border:1px solid var(--sabela-border,#eeecec);border-radius:8px;background:var(--sabela-raised,#fff);box-shadow:var(--sabela-shadow,0 1px 3px rgba(76,87,115,0.09));cursor:crosshair;width:100%;height:auto;touch-action:' +
      (lassoEnabled ? 'none' : 'pan-y') +
      ';display:block';
    if (isTouch) {
      btnLasso.addEventListener('click', () => {
        lassoEnabled = !lassoEnabled;
        cv.style.touchAction = lassoEnabled ? 'none' : 'pan-y';
        btnLasso.setAttribute('aria-pressed', lassoEnabled ? 'true' : 'false');
        btnLasso.style.background = lassoEnabled ? 'var(--sabela-accent,#509ee3)' : '';
        btnLasso.style.color = lassoEnabled ? '#fff' : '';
      });
    }

    const pts = model.get('pts') || [];
    const updateInfo = (sel) => {
      const nSel = Array.isArray(sel) ? sel.length : 0;
      status.textContent =
        'Drag to lasso-select \u00b7 ' +
        pts.length +
        ' points' +
        (nSel ? ' \u00b7 ' + nSel + ' selected' : '');
      btnClear.style.display = nSel ? '' : 'none';
    };
    updateInfo(model.get('value') || []);
    wrap.append(bar, cv);
    el.appendChild(wrap);

    const api = sabelaScatter({
      elId: elId,
      name: elId,
      cid: 0,
      pts: pts,
      sel: model.get('value') || [],
      cval: model.get('cval') || [],
      w: w,
      h: h,
      responsive: true,
      r: Number(model.get('r') ?? 3.5),
      alpha: Number(model.get('alpha') ?? 0.78),
      color: String(model.get('color') || '#509ee3'),
      selColor: String(model.get('selColor') || '#ed6e6e'),
      title: String(model.get('title') || ''),
      xlab: String(model.get('xlab') || ''),
      ylab: String(model.get('ylab') || ''),
      xb: model.get('xb') || null,
      yb: model.get('yb') || null,
      eq: !!model.get('eq'),
      onSelect: (idx) => {
        updateInfo(idx);
        model.set('value', idx);
        model.save_changes();
      },
    });
    if (api) {
      btnOut.addEventListener('click', () => api.zoomBy(1.25));
      btnIn.addEventListener('click', () => api.zoomBy(0.8));
      btnReset.addEventListener('click', () => api.resetView());
      btnClear.addEventListener('click', () => api.clearSelection());
    }
  };

  renderPlot();
  const onChange = (ev) => {
    const keys = ev && ev.changed ? Object.keys(ev.changed) : [];
    if (keys.some((k) => k !== 'value')) renderPlot();
  };
  model.on('change', onChange);
  return () => model.off('change', onChange);
}
