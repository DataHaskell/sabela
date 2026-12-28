// Theme bootstrap & toggle — shared across sabela-hub pages via 'sabela-theme'.
(() => {
  const MAP = { default: 'default', dark: 'dark', summer: 'default', fall: 'dark' };
  const stored = localStorage.getItem('sabela-theme');
  document.documentElement.dataset.theme = MAP[stored] || 'default';
  window.__sabelaThemePinned = !!MAP[stored];
  window.sabelaToggleTheme = () => {
    const next = document.documentElement.dataset.theme === 'dark' ? 'default' : 'dark';
    document.documentElement.dataset.theme = next;
    localStorage.setItem('sabela-theme', next);
    window.__sabelaThemePinned = true;
  };
})();
