// ── TEA View: Keyed O(1)-per-untouched-cell DOM reconciler ───────
// Updates `#notebook` in place without ever wiping `container.innerHTML = ''`.
// Untouched `.cell` nodes keep their exact DOM reference (`===`), preserving
// live CodeMirror instances and `<iframe srcdoc>` outputs with zero reloads.

// Longest increasing subsequence of integer indices (returns Set of kept array positions).
function lisKeepSet(indices) {
  const n = indices.length;
  const tails = [];
  const prev = new Int32Array(n).fill(-1);
  for (let i = 0; i < n; i++) {
    const val = indices[i];
    if (val < 0) continue;
    let lo = 0;
    let hi = tails.length;
    while (lo < hi) {
      const mid = (lo + hi) >> 1;
      if (indices[tails[mid]] < val) lo = mid + 1;
      else hi = mid;
    }
    if (lo > 0) prev[i] = tails[lo - 1];
    tails[lo] = i;
  }
  const keep = new Set();
  let k = tails.length ? tails[tails.length - 1] : -1;
  while (k >= 0) {
    keep.add(k);
    k = prev[k];
  }
  return keep;
}

function reconcileNotebookCells(container, nbCells, hooks) {
  const existingCells = new Map();
  const existingAddRows = new Map();
  const currentChildren = Array.from(container.children || []);

  for (const child of currentChildren) {
    if (child.classList && child.classList.contains('cell') && child.dataset) {
      const id = Number(child.dataset.id);
      if (!Number.isNaN(id)) existingCells.set(id, child);
    } else if (child.classList && child.classList.contains('add-cell-row') && child.dataset) {
      const after = Number(child.dataset.after);
      if (!Number.isNaN(after)) existingAddRows.set(after, child);
    }
  }

  const desired = [];
  const desiredSet = new Set();
  const notifiedRemoved = new Set();

  const leadRow = existingAddRows.get(-1) || hooks.makeAddRow(-1);
  desired.push(leadRow);
  desiredSet.add(leadRow);

  const cells = nbCells || [];
  for (let idx = 0; idx < cells.length; idx++) {
    const cell = cells[idx];
    const cellNum = idx + 1;
    const prev = existingCells.get(cell.cellId);
    const sameKind =
      prev &&
      prev.classList &&
      prev.classList.contains('code') === (cell.cellType === 'CodeCell');

    let el;
    if (sameKind) {
      el = prev;
      hooks.patchCell(el, cell, cellNum);
    } else {
      if (prev && hooks.onRemoveCell) {
        hooks.onRemoveCell(cell.cellId);
        notifiedRemoved.add(cell.cellId);
      }
      el = hooks.createCell(cell, cellNum);
    }
    desired.push(el);
    desiredSet.add(el);

    const row = existingAddRows.get(cell.cellId) || hooks.makeAddRow(cell.cellId);
    desired.push(row);
    desiredSet.add(row);
  }

  // Prune obsolete nodes BEFORE ordering so surviving siblings stay untouched
  // and type-changed cells never trigger onRemoveCell twice.
  for (const child of currentChildren) {
    if (!desiredSet.has(child)) {
      if (child.classList && child.classList.contains('cell') && child.dataset) {
        const id = Number(child.dataset.id);
        if (!Number.isNaN(id) && !notifiedRemoved.has(id) && hooks.onRemoveCell) {
          hooks.onRemoveCell(id);
          notifiedRemoved.add(id);
        }
      }
      child.remove();
    }
  }

  // Optimal minimal-move reconciliation via LIS: nodes in the longest
  // increasing subsequence of current DOM positions are never moved.
  const surviving = Array.from(container.children || []);
  const oldIndex = new Map();
  for (let i = 0; i < surviving.length; i++) oldIndex.set(surviving[i], i);
  const desiredOldIdx = desired.map((node) => (oldIndex.has(node) ? oldIndex.get(node) : -1));
  const keep = lisKeepSet(desiredOldIdx);

  for (let i = desired.length - 1; i >= 0; i--) {
    if (keep.has(i)) continue;
    const ref = i + 1 < desired.length ? desired[i + 1] : null;
    container.insertBefore(desired[i], ref);
  }
}
