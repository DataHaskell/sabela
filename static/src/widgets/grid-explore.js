// ── Grid explore: Table/Summary switcher, column stats, code generation ──

function sabelaGridExploreStyle(t) {
  if (document.getElementById('sabela-grid-explore-style')) return;
  const s = document.createElement('style');
  s.id = 'sabela-grid-explore-style';
  s.textContent = `
.sg-tabs{display:inline-flex;border:1px solid ${t.inputBorder};border-radius:5px;overflow:hidden;flex-shrink:0}
.sg-tab{background:${t.raised};border:none;border-right:1px solid ${t.inputBorder};color:${t.dim};
  font:inherit;font-size:11.5px;font-weight:700;padding:4px 9px;cursor:pointer;line-height:1.3}
.sg-tab:last-child{border-right:none}
.sg-tab:hover{color:${t.fgBright}}
.sg-tab.active{background:rgba(${t.scale},${t.dark ? 0.2 : 0.12});color:${t.accent}}
.sg-code-bar{display:flex;align-items:center;gap:8px;flex-wrap:wrap;margin:0 0 8px;
  padding:5px 9px;border:1px solid ${t.border};border-radius:6px;background:${t.bg};font-size:11.5px}
.sg-code-label{color:${t.dim};font-weight:700;white-space:nowrap}
.sg-code-snippet{flex:1;min-width:140px;font-family:'Nordwand Mono','JetBrains Mono',ui-monospace,monospace;
  font-size:11.5px;color:${t.fgBright};white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.sg-summary-wrap{border:1px solid ${t.border};border-radius:6px;background:${t.raised};overflow-x:auto}
.sg-summary-table{width:100%;border-collapse:collapse;font-size:12px}
.sg-summary-table th,.sg-summary-table td{padding:7px 10px;border-bottom:1px solid ${t.border};
  text-align:left;vertical-align:middle}
.sg-summary-table tr:last-child td{border-bottom:none}
.sg-summary-table th{background:${t.bg};color:${t.dim};font-size:11px;font-weight:700;
  text-transform:uppercase;letter-spacing:.03em}
.sg-hist{display:inline-flex;align-items:flex-end;gap:1px;height:18px;vertical-align:middle;margin-right:8px}
.sg-hist i{display:block;width:3px;background:${t.accent};border-radius:1px 1px 0 0;opacity:.85}
.sg-stat-meta{color:${t.dim};font-size:11.5px;font-variant-numeric:tabular-nums}
.sg-miss-warn{color:${t.danger};font-weight:700}
.sg-viz-box{border:1px solid ${t.border};border-radius:6px;background:${t.raised};padding:12px 14px}
.sg-viz-head{display:flex;align-items:center;justify-content:space-between;gap:8px;margin-bottom:8px;
  font-size:12px;color:${t.dim}}
.sg-viz-head strong{color:${t.fgBright}}
.sg-viz-svg{width:100%;height:auto;display:block;max-height:260px}
`;
  document.head.appendChild(s);
}

function sabelaGridViewTabs(state, refresh) {
  const wrap = document.createElement('span');
  wrap.className = 'sg-tabs';
  wrap.setAttribute('role', 'tablist');
  const modes = [
    ['table', 'Table', 'View rows as a table'],
    ['summary', 'Summary', 'Inspect column types, missing values, and distributions'],
    ['viz', 'Visualize', 'Plot a chart from this table and edit it in the Visualize sidebar'],
  ];
  for (const [id, label, tip] of modes) {
    const b = document.createElement('button');
    b.type = 'button';
    b.className = 'sg-tab' + ((state.viewMode || 'table') === id ? ' active' : '');
    b.textContent = label;
    b.title = tip;
    b.setAttribute('role', 'tab');
    b.setAttribute('aria-selected', String((state.viewMode || 'table') === id));
    b.onclick = () => {
      state.viewMode = id;
      wrap.querySelectorAll('.sg-tab[role="tab"]').forEach((t) => {
        const on = t === b;
        t.classList.toggle('active', on);
        t.setAttribute('aria-selected', String(on));
      });
      refresh();
      if (id === 'viz' && typeof sabelaGridLive === 'function' && sabelaGridLive()) {
        try {
          parent.postMessage(
            { type: 'sabelaOpenViz' },
            typeof sabelaGridTargetOrigin === 'function' ? sabelaGridTargetOrigin() : '*'
          );
        } catch (_e) {}
      }
      if (typeof sabelaGridNotifyHeight === 'function') sabelaGridNotifyHeight();
    };
    wrap.appendChild(b);
  }
  return wrap;
}

function sabelaGridFormatStatNum(n) {
  if (n == null || !Number.isFinite(n)) return '—';
  const abs = Math.abs(n);
  if (abs !== 0 && (abs >= 1e6 || abs < 1e-3)) return n.toExponential(2);
  return Number.isInteger(n) ? n.toLocaleString() : n.toFixed(2);
}

function sabelaGridRenderSummary(state, host) {
  host.textContent = '';
  const total = state.raw.rows.length || 1;
  const wrap = document.createElement('div');
  wrap.className = 'sg-summary-wrap';
  const tbl = document.createElement('table');
  tbl.className = 'sg-summary-table';
  tbl.innerHTML =
    '<thead><tr><th>Column</th><th>Type</th><th>Missing</th><th>Unique</th><th>Distribution / Summary</th></tr></thead>';
  const tb = document.createElement('tbody');
  for (const col of state.cols) {
    const st = col.stats || { n: 0, missing: 0 };
    const pct = Math.round((st.missing / total) * 100);
    const tr = document.createElement('tr');
    const cName = document.createElement('td');
    cName.innerHTML = `<strong>${sabelaGridEsc(col.name)}</strong>`;
    const cType = document.createElement('td');
    cType.className = 'sg-stat-meta';
    cType.textContent = sabelaGridTypeLabel(col);
    const cMiss = document.createElement('td');
    cMiss.className = st.missing > 0 ? 'sg-miss-warn' : 'sg-stat-meta';
    cMiss.textContent = st.missing > 0 ? `${st.missing} (${pct}%)` : '0';
    const cUniq = document.createElement('td');
    cUniq.className = 'sg-stat-meta';
    cUniq.textContent = st.unique != null ? String(st.unique) : `${st.n} non-null`;
    const cDist = document.createElement('td');
    if (st.bins && st.bins.length) {
      const peak = Math.max(...st.bins, 1);
      const hist = document.createElement('span');
      hist.className = 'sg-hist';
      st.bins.forEach((v) => {
        const bar = document.createElement('i');
        bar.style.height = Math.max(2, Math.round((v / peak) * 18)) + 'px';
        hist.appendChild(bar);
      });
      cDist.appendChild(hist);
      const meta = document.createElement('span');
      meta.className = 'sg-stat-meta';
      meta.textContent =
        `min ${sabelaGridFormatStatNum(st.min)} · mean ${sabelaGridFormatStatNum(st.mean)} · max ${sabelaGridFormatStatNum(st.max)}`;
      cDist.appendChild(meta);
    } else if (st.top && st.top.length) {
      const meta = document.createElement('span');
      meta.className = 'sg-stat-meta';
      meta.textContent = st.top
        .slice(0, 3)
        .map(([k, v]) => `${k === '' ? '(blank)' : k.slice(0, 22)} (${v})`)
        .join(' · ');
      cDist.appendChild(meta);
    } else {
      cDist.textContent = '—';
    }
    tr.append(cName, cType, cMiss, cUniq, cDist);
    tb.appendChild(tr);
  }
  tbl.appendChild(tb);
  wrap.appendChild(tbl);
  host.appendChild(wrap);
}

function sabelaGridHsOp(op) {
  return { '>': '.>.', '<': '.<.', '>=': '.>=.', '<=': '.<=.', '!=': './=.', '=': '.==.' }[op] || '.==.';
}

function sabelaGridBuildCode(state) {
  const steps = [];
  const expr = (state.expr || '').trim();
  const q = (state.query || '').trim();
  if (expr) {
    steps.push(`D.filterWhere (${expr})`);
  } else if (q) {
    const m = q.match(/^\s*([\w ]+?)\s*(>=|<=|!=|>|<|=)\s*(.+?)\s*$/);
    const col = m && state.cols.find((c) => c.name.toLowerCase() === m[1].toLowerCase());
    if (col) {
      const rhs = col.numeric && Number.isFinite(Number(m[3])) ? m[3].trim() : JSON.stringify(m[3].trim());
      steps.push(`D.filterWhere (F.col @"${col.name}" ${sabelaGridHsOp(m[2])} D.lit ${rhs})`);
    } else {
      steps.push(`-- filter rows containing ${JSON.stringify(q)}`);
    }
  }
  if (state.sort) {
    const col = state.cols[state.sort.col];
    if (col) {
      const dir = state.sort.desc ? 'D.Descending' : 'D.Ascending';
      steps.push(`D.sortBy ${dir} [F.col @"${col.name}"]`);
    }
  }
  if (!steps.length) return '';
  return steps.join(' >>> ') + ' $ df';
}

function sabelaGridRenderCodeBar(state, host) {
  host.textContent = '';
  const code = sabelaGridBuildCode(state);
  if (!code) return;
  const bar = document.createElement('div');
  bar.className = 'sg-code-bar';
  const lbl = document.createElement('span');
  lbl.className = 'sg-code-label';
  lbl.textContent = 'Haskell:';
  const pre = document.createElement('code');
  pre.className = 'sg-code-snippet';
  pre.textContent = code;
  pre.title = code;
  const copy = document.createElement('button');
  copy.type = 'button';
  copy.className = 'sg-tool-btn';
  copy.textContent = 'Copy code';
  copy.onclick = () => {
    if (navigator.clipboard) navigator.clipboard.writeText(code).catch(() => {});
    copy.textContent = 'Copied';
    setTimeout(() => (copy.textContent = 'Copy code'), 1000);
  };
  bar.append(lbl, pre, copy);
  if (typeof sabelaGridLive === 'function' && sabelaGridLive()) {
    const ins = document.createElement('button');
    ins.type = 'button';
    ins.className = 'sg-tool-btn active';
    ins.textContent = '+ Insert cell';
    ins.title = 'Insert this reproducible transformation as a new code cell';
    ins.onclick = () => {
      try {
        parent.postMessage(
          { type: 'sabelaInsertCode', code },
          typeof sabelaGridTargetOrigin === 'function' ? sabelaGridTargetOrigin() : '*'
        );
      } catch (_e) {}
    };
    bar.appendChild(ins);
  }
  host.appendChild(bar);
}

function sabelaGridEsc(s) {
  return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
}

function sabelaGridShape(state) {
  const shape = document.createElement('span');
  shape.className = 'sg-shape';
  const total = state.raw.total ?? state.raw.rows.length;
  const n = state.cols.length;
  shape.textContent = `${total.toLocaleString()} rows × ${n} column${n === 1 ? '' : 's'}`;
  return shape;
}

function sabelaGridRenderViz(state, host) {
  host.textContent = '';
  const box = document.createElement('div');
  box.className = 'sg-viz-box';
  const rows = state.order.map((i) => state.raw.rows[i]);
  const numCols = state.cols.filter((c) => c.numeric);
  const catCols = state.cols.filter((c) => !c.numeric);
  const cat = catCols.find((c) => c.stats && c.stats.top && c.stats.top.length) || catCols[0];
  const num = numCols[0];
  const t = state.theme;
  let title = 'Chart preview';
  let bars = [];
  if (cat && num) {
    const agg = new Map();
    for (const r of rows) {
      const v = sabelaGridNum(r[num.index]);
      if (v !== null) {
        const k = String(r[cat.index] || '(blank)');
        agg.set(k, (agg.get(k) || 0) + v);
      }
    }
    bars = [...agg.entries()].sort((a, b) => b[1] - a[1]).slice(0, 10);
    title = `${num.name} by ${cat.name}`;
  } else if (cat) {
    const agg = new Map();
    for (const r of rows) {
      const k = String(r[cat.index] || '(blank)');
      agg.set(k, (agg.get(k) || 0) + 1);
    }
    bars = [...agg.entries()].sort((a, b) => b[1] - a[1]).slice(0, 10);
    title = `Count by ${cat.name}`;
  } else if (num && num.stats && num.stats.bins) {
    bars = num.stats.bins.map((v, i) => [String(i + 1), v]);
    title = `Distribution of ${num.name}`;
  }
  const head = document.createElement('div');
  head.className = 'sg-viz-head';
  head.innerHTML = `<strong>${sabelaGridEsc(title)}</strong><span>Edit mark, axes & filters in the Visualize panel</span>`;
  box.appendChild(head);
  const peak = Math.max(...bars.map((b) => Math.abs(b[1])), 1);
  const h = Math.max(120, bars.length * 24 + 16);
  const svgBars = bars
    .map(([lbl, val], i) => {
      const y = 8 + i * 24;
      const bw = Math.max(2, Math.round((Math.abs(val) / peak) * 320));
      const short = lbl.length > 18 ? lbl.slice(0, 17) + '…' : lbl;
      return `<text x="128" y="${y + 13}" text-anchor="end" fill="${t.fgBright}" font-size="11">${sabelaGridEsc(short)}</text><rect x="136" y="${y + 2}" width="${bw}" height="15" rx="3" fill="${t.accent}" opacity="0.88"/><text x="${142 + bw}" y="${y + 13}" fill="${t.dim}" font-size="11">${sabelaGridFormatStatNum(val)}</text>`;
    })
    .join('');
  box.insertAdjacentHTML(
    'beforeend',
    bars.length
      ? `<svg class="sg-viz-svg" viewBox="0 0 520 ${h}" role="img" aria-label="${sabelaGridEsc(title)}">${svgBars}</svg>`
      : `<div class="sg-stat-meta">No plottable rows in current view.</div>`
  );
  host.appendChild(box);
}

function sabelaGridSyncExplore(state, scrollWrap) {
  if (!state.codeBarHost || !state.summaryHost) return;
  sabelaGridRenderCodeBar(state, state.codeBarHost);
  const mode = state.viewMode || 'table';
  const showAlt = mode === 'summary' || mode === 'viz';
  scrollWrap.style.display = showAlt ? 'none' : '';
  if (state.utilBar) state.utilBar.style.display = showAlt ? 'none' : '';
  state.summaryHost.style.display = showAlt ? '' : 'none';
  if (mode === 'summary') sabelaGridRenderSummary(state, state.summaryHost);
  else if (mode === 'viz') sabelaGridRenderViz(state, state.summaryHost);
}
