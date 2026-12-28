// ── Grid pager and footer ────────────────────────────────────────
// Page count, range label, page-number list, and rows-per-page selector.

function sabelaGridCountText(state) {
  const shown = state.order.length;
  const carried = state.raw.rows.length;
  const total = state.raw.total ?? carried;
  if (!shown) return total > carried ? `0 of first ${carried} rows` : `0 of ${total} rows`;
  const a = state.page * state.pageSize + 1;
  const b = Math.min(shown, a + state.pageSize - 1);
  const span = a === b ? `${a}` : `${a}–${b}`;
  const of = shown === carried ? '' : ` (${shown} match)`;
  if (total > carried) return `${span} of first ${carried}${of} · ${total.toLocaleString()} rows`;
  return `${span} of ${shown.toLocaleString()} rows${of}`;
}

function sabelaGridPageList(page, pages) {
  if (pages <= 7) return Array.from({ length: pages }, (_, i) => i);
  const want = new Set([0, pages - 1, page - 1, page, page + 1]);
  if (page < 3) [1, 2, 3].forEach((i) => want.add(i));
  if (page > pages - 4) [pages - 4, pages - 3, pages - 2].forEach((i) => want.add(i));
  const out = [];
  let prev = -1;
  [...want]
    .filter((i) => i >= 0 && i < pages)
    .sort((a, b) => a - b)
    .forEach((i) => {
      if (prev >= 0 && i - prev > 1) out.push('gap');
      out.push(i);
      prev = i;
    });
  return out;
}

function sabelaGridPager(state) {
  const pager = document.createElement('div');
  pager.className = 'sg-pager';
  const pages = sabelaGridPages(state);
  const button = (label, target, title) => {
    const b = document.createElement('button');
    b.className = 'sg-page';
    b.type = 'button';
    b.textContent = label;
    if (title) b.title = title;
    b.disabled = target < 0 || target >= pages;
    if (target === state.page && typeof label === 'number') b.setAttribute('aria-current', 'page');
    b.onclick = () => {
      state.page = target;
      state.repaint();
      sabelaGridCommitUi(state);
    };
    pager.appendChild(b);
  };
  button('‹', state.page - 1, 'previous page');
  sabelaGridPageList(state.page, pages).forEach((p) => {
    if (p === 'gap') {
      const gap = document.createElement('span');
      gap.className = 'sg-gap';
      gap.textContent = '…';
      pager.appendChild(gap);
    } else button(p + 1, p);
  });
  button('›', state.page + 1, 'next page');
  return pager;
}

function sabelaGridFooter(state) {
  const foot = document.createElement('div');
  foot.className = 'sg-foot';
  const count = document.createElement('div');
  count.className = 'sg-count';
  const text = document.createElement('span');
  text.textContent = sabelaGridCountText(state);
  count.appendChild(text);
  if (state.selected.size) {
    const sel = document.createElement('span');
    sel.textContent = `${state.selected.size} selected`;
    count.appendChild(sel);
  }
  if (state.raw.rows.length > SABELA_GRID_PAGE_SIZES[0]) {
    const size = document.createElement('select');
    size.className = 'sg-size';
    size.title = 'rows per page';
    SABELA_GRID_PAGE_SIZES.forEach((n) => {
      const o = document.createElement('option');
      o.value = n;
      o.textContent = `${n} / page`;
      o.selected = n === state.pageSize;
      size.appendChild(o);
    });
    size.onchange = () => {
      const first = state.page * state.pageSize;
      state.pageSize = Number(size.value);
      state.page = Math.floor(first / state.pageSize);
      state.repaint();
      sabelaGridCommitUi(state);
    };
    count.appendChild(size);
  }
  foot.appendChild(count);
  if (sabelaGridPages(state) > 1) foot.appendChild(sabelaGridPager(state));
  return foot;
}
