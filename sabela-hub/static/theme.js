// The editor's theme choice, applied to the hub's own pages (same origin,
// same 'sabela-theme' key). Sandboxed frames have no storage: stay light.
(() => {
  try {
    const stored = localStorage.getItem('sabela-theme');
    if (stored === 'dark' || stored === 'fall') {
      document.documentElement.dataset.theme = 'dark';
    }
  } catch (e) {
    /* storage unavailable */
  }
})();
