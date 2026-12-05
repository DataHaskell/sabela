// ── Banners: one at a time, in one place ─────────────────────────
// Notices about the kernel and the workspace's components share a strip at
// the top of the notebook area, so they never move the toolbar. Only one
// shows: a more specific notice replaces the one it makes redundant, and a
// lesser one does not cover it.

const BANNER_RANK = {
  'crash-banner': 5,
  'components-banner': 4,
  'component-banner': 3,
  'epoch-banner': 1,
};

function bannerStrip() {
  let strip = document.getElementById('banner-strip');
  if (!strip) {
    strip = document.createElement('div');
    strip.id = 'banner-strip';
    const area = document.getElementById('notebook-area') || document.body;
    area.prepend(strip);
  }
  return strip;
}

// Show this banner unless a more important one is up; hide lesser ones.
function raiseBanner(el) {
  const strip = bannerStrip();
  const rank = BANNER_RANK[el.id] || 0;
  for (const other of [...strip.children]) {
    if (other === el || other.style.display === 'none') continue;
    if ((BANNER_RANK[other.id] || 0) > rank) {
      el.style.display = 'none';
      if (el.parentNode !== strip) strip.appendChild(el);
      return false;
    }
    other.style.display = 'none';
  }
  if (el.parentNode !== strip) strip.appendChild(el);
  el.style.display = 'flex';
  return true;
}

function lowerBanner(id) {
  const el = document.getElementById(id);
  if (el) el.style.display = 'none';
}

/* The kernel is up again. A notice that a component was changed has been
answered by the restart; one that components are off is kept only while the
server still says so. */
async function bannersAfterRestart() {
  lowerBanner('component-banner');
  try {
    const s = await api('GET', 'components/status');
    if (s.cstOff) showComponentsOff(s.cstModule, s.cstMessage);
    else lowerBanner('components-banner');
  } catch (_e) {
    /* unknown; leave what is shown */
  }
  if (typeof refreshPanel === 'function') refreshPanel();
}

// Bring the Visualize panel in line with the notebook and the kernel.
async function refreshPanel() {
  if (typeof designer === 'undefined' || activeTab !== 'design') return;
  designer.sources = await listVizSources();
  await refreshChartComponents();
  if (reuseForm && reuseForm.pending) await reuseLoadColumns();
  renderDesigner();
  updateDesignPreview();
}
