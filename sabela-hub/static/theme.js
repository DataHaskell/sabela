// The editor's theme choice, applied to the hub's own pages (same origin,
// same 'sabela-theme' key). Syncs both data-theme and Bootstrap's data-bs-theme.
(() => {
  const apply = (mode) => {
    const dark = mode === 'dark' || mode === 'fall';
    document.documentElement.dataset.theme = dark ? 'dark' : 'light';
    document.documentElement.setAttribute('data-bs-theme', dark ? 'dark' : 'light');
  };
  try {
    apply(localStorage.getItem('sabela-theme') || 'light');
  } catch (e) {
    apply('light');
  }
  window.sabelaToggleTheme = () => {
    const next = document.documentElement.dataset.theme === 'dark' ? 'light' : 'dark';
    apply(next);
    try {
      localStorage.setItem('sabela-theme', next);
    } catch (e) {
      /* storage unavailable */
    }
  };
})();
