// ── When the workspace's components do not build ─────────────────
// The kernel then runs without them, so only notebooks that import one are
// affected. This says which component is at fault and offers the ways out.

function componentPathOf(moduleName) {
  return 'components/' + moduleName.replace(/\./g, '/') + '.hs';
}

function componentBanner() {
  let banner = document.getElementById('components-banner');
  if (!banner) {
    banner = document.createElement('div');
    banner.id = 'components-banner';
    banner.className = 'notebook-banner notice components-banner';
    bannerStrip().appendChild(banner);
  }
  banner.innerHTML = '';
  raiseBanner(banner);
  return banner;
}

function bannerButton(label, onClick) {
  const b = document.createElement('button');
  b.textContent = label;
  b.onclick = onClick;
  return b;
}

function bannerDetails(banner, message) {
  const pre = document.createElement('pre');
  pre.className = 'components-banner-detail';
  pre.textContent = message;
  pre.style.display = 'none';
  banner.appendChild(
    bannerButton('Details', () => {
      pre.style.display = pre.style.display === 'none' ? '' : 'none';
    })
  );
  return pre;
}

function hideComponentsBanner() {
  const banner = document.getElementById('components-banner');
  if (banner) banner.style.display = 'none';
}

// An empty module with no message means the components build again.
let componentsOffModule = null;

function showComponentsOff(moduleName, message) {
  componentsOffModule = moduleName || message ? moduleName || 'a component' : null;
  if (typeof refreshPanel === 'function') refreshPanel();
  if (!moduleName && !message) return hideComponentsBanner();
  const banner = componentBanner();
  const text = document.createElement('span');
  const short = (moduleName || '').replace(/^Components\./, '');
  text.textContent = short
    ? 'The component ' +
      short +
      ' does not build, so components are switched off. Cells that use one will fail until it is fixed or removed.'
    : 'A component does not build, so components are switched off.';
  banner.appendChild(text);
  if (moduleName) {
    banner.append(
      bannerButton('Open its code', () =>
        showFilePreview(short.split('.').pop() + '.hs', componentPathOf(moduleName))
      ),
      bannerButton('Remove it', async () => {
        const ok = await askConfirm({
          title: 'Remove the component ' + short + '?',
          message: 'Its file is deleted and the kernel restarts. You can bring it back with Undo.',
          confirmLabel: 'Remove',
          danger: true,
        });
        if (!ok) return;
        await api('POST', 'components/delete?module=' + encodeURIComponent(moduleName));
        hideComponentsBanner();
        if (typeof loadComponents === 'function') loadComponents();
        refreshUndoButtons();
      })
    );
  }
  const pre = bannerDetails(banner, message);
  banner.append(bannerButton('Dismiss', hideComponentsBanner), pre);
}

// A save that did not build was taken back: the notebook is as it was.
function showComponentSaveUndone(moduleName, message) {
  const banner = componentBanner();
  const text = document.createElement('span');
  text.textContent =
    'The component ' +
    moduleName.replace(/^Components\./, '') +
    ' did not build, so saving it was undone. Your notebook is as it was before.';
  banner.appendChild(text);
  const pre = bannerDetails(banner, message);
  banner.append(bannerButton('Dismiss', hideComponentsBanner), pre);
  api('GET', 'notebook')
    .then((nb) => render(nb))
    .catch(() => {});
  if (typeof loadComponents === 'function') loadComponents();
  refreshUndoButtons();
}

setTimeout(async () => {
  try {
    const s = await api('GET', 'components/status');
    if (s.cstOff) showComponentsOff(s.cstModule, s.cstMessage);
  } catch (_e) {
    /* not available; nothing to show */
  }
}, 1200);
