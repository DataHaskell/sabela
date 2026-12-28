// ── Keeping the chart in view, links that give up, quiet tabs ────

// How much of the page's bottom the build log covers right now.
function coveredAtBottom() {
  const log = document.getElementById('build-modal');
  const shown = log && log.style.display !== 'none';
  return (shown ? log.offsetHeight : 0) + 40;
}

// Is a good part of the cell's output on screen and not under the toolbar
// or the build log?
function chartCellInView(el) {
  const out = el.querySelector('.cell-output') || el;
  const r = out.getBoundingClientRect();
  const top = 120;
  const bottom = window.innerHeight - coveredAtBottom();
  const visible = Math.min(r.bottom, bottom) - Math.max(r.top, top);
  // Scroll only when little of it shows: a chart mostly in view stays put.
  return visible >= Math.min(r.height, bottom - top) * 0.3;
}

/* The chart the panel is working on has just been drawn: bring it into view
if it is not, so the builder and its result are seen together. Only for the
cell the panel is on, so a notebook re-running in the background does not
move the page. */
function revealChartCell(cellId) {
  const mine = designer.cellId === cellId || (reuseForm && reuseForm.cellId === cellId);
  if (!mine) return;
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (el && !chartCellInView(el)) el.scrollIntoView({ block: 'center', behavior: 'smooth' });
}

// A fetch that gives up, so a link that never answers ends in a message
// instead of a spinner that never stops.
async function fetchWithTimeout(url, options, seconds) {
  const ctl = new AbortController();
  const timer = setTimeout(() => ctl.abort(), (seconds || 60) * 1000);
  try {
    return await fetch(url, Object.assign({}, options, { signal: ctl.signal }));
  } catch (e) {
    if (e.name === 'AbortError')
      throw new Error(
        'No answer after ' + (seconds || 60) + ' seconds. Check the link, or try again.'
      );
    throw e;
  } finally {
    clearTimeout(timer);
  }
}

/* A browser allows only a handful of connections to one server, and every
open tab holds one for live updates. A tab left in the background gives its
connection back after a while and takes it again, with a fresh copy of the
notebook, when it is looked at. */
const QUIET_TAB_AFTER_MS = 30000;
let quietTabTimer = null;
let quietTab = false;

function watchTabVisibility() {
  document.addEventListener('visibilitychange', () => {
    clearTimeout(quietTabTimer);
    if (document.hidden) {
      quietTabTimer = setTimeout(async () => {
        if (!document.hidden || buildRunning || document.querySelector('.cell.running')) return;
        if (typeof flushDirtyCells === 'function') await flushDirtyCells().catch(() => {});
        if (evtSource) evtSource.close();
        evtSource = null;
        quietTab = true;
      }, QUIET_TAB_AFTER_MS);
    } else if (quietTab) {
      quietTab = false;
      connectSSE();
      api('GET', 'notebook')
        .then((nb) => render(nb))
        .catch(() => {});
    }
  });
}
watchTabVisibility();
