// ── The build log modal ──────────────────────────────────────────
// Driven by the sessionStatus / installLog / kernelError events in 04-sse.js.

// Long enough to read the verdict, short enough not to sit in the way.
const BUILD_MODAL_LINGER_MS = 1200;
let buildModalTimer = null;
// Whether a build is running. Log lines pop the modal open only while one is,
// so a line trailing in after the verdict cannot bring it back.
let buildRunning = false;

// While building, the log is one line with the time taken; the full log is
// a click away and opens by itself if the build fails.
let buildStartedAt = 0;
let buildClock = null;

function buildLogWanted() {
  try {
    return localStorage.getItem('sabela-build-log') === 'open';
  } catch (_e) {
    return false;
  }
}

function setBuildLogOpen(open, remember) {
  const modal = document.getElementById('build-modal');
  modal.classList.toggle('compact', !open);
  const toggle = document.getElementById('build-modal-toggle');
  if (toggle) toggle.textContent = open ? 'Hide log' : 'Show log';
  if (remember) {
    try {
      localStorage.setItem('sabela-build-log', open ? 'open' : 'compact');
    } catch (_e) {
      /* no storage; the choice lasts for this page */
    }
  }
}

function ensureBuildToggle() {
  if (document.getElementById('build-modal-toggle')) return;
  const header = document.querySelector('#build-modal .build-modal-header');
  const toggle = document.createElement('button');
  toggle.id = 'build-modal-toggle';
  toggle.className = 'build-modal-toggle';
  toggle.onclick = () =>
    setBuildLogOpen(document.getElementById('build-modal').classList.contains('compact'), true);
  header.insertBefore(toggle, header.querySelector('.build-modal-close'));
}

function openBuildModal(title) {
  const modal = document.getElementById('build-modal');
  const titleEl = document.getElementById('build-modal-title');
  clearTimeout(buildModalTimer);
  clearInterval(buildClock);
  buildRunning = true;
  buildStartedAt = Date.now();
  titleEl.textContent = title;
  titleEl.className = 'build-modal-title';
  buildClock = setInterval(() => {
    const s = Math.round((Date.now() - buildStartedAt) / 1000);
    if (buildRunning) titleEl.textContent = title + ' ' + s + ' s';
  }, 1000);
  document.getElementById('build-log').innerHTML = '';
  ensureBuildToggle();
  setBuildLogOpen(buildLogWanted(), false);
  modal.style.display = 'flex';
}

function closeBuildModal() {
  clearTimeout(buildModalTimer);
  document.getElementById('build-modal').style.display = 'none';
}

// Stop the running timer and hide the modal when a build was cancelled or reset.
function cancelBuildModal() {
  clearTimeout(buildModalTimer);
  clearInterval(buildClock);
  buildRunning = false;
  document.getElementById('build-modal').style.display = 'none';
}

// Level-triggered resync: if SSE dropped the terminal event, /api/kernel tells us.
// During a cold start state.state is 'cold' while buildingMs is present.
function reconcileBuildModal(status) {
  if (!buildRunning || !status) return;
  if (typeof status.buildingMs === 'number') return;
  const tag = status.state && status.state.state;
  if (tag === 'idle' || tag === 'executing') {
    finishBuildModal('Build succeeded', 'ok');
  } else if (tag === 'cold') {
    cancelBuildModal();
  }
}

/* The build's verdict. A build that succeeded has nothing left to read, so its
log dismisses itself; a failed one is shown and stays up, because it is the
diagnostic — and the failure may be the first thing worth opening it for. */
function finishBuildModal(text, cls) {
  const modal = document.getElementById('build-modal');
  const t = document.getElementById('build-modal-title');
  clearTimeout(buildModalTimer);
  clearInterval(buildClock);
  buildRunning = false;
  if (cls !== 'ok') setBuildLogOpen(true, false);
  t.textContent = text;
  t.className = 'build-modal-title ' + cls;
  if (cls === 'ok') {
    buildModalTimer = setTimeout(closeBuildModal, BUILD_MODAL_LINGER_MS);
  } else {
    modal.style.display = 'flex';
  }
}

function appendBuildLog(line) {
  const log = document.getElementById('build-log');
  const modal = document.getElementById('build-modal');
  if (buildRunning && modal.style.display === 'none') modal.style.display = 'flex';
  const el = document.createElement('div');
  if (/error:/i.test(line)) el.className = 'build-log-error';
  el.textContent = line;
  log.appendChild(el);
  log.scrollTop = log.scrollHeight;
}

// A build that ran out of time is worth retrying at a longer budget; the others are not.
function kernelErrorTitle(phase) {
  switch (phase) {
    case 'buildTimeout':
      return 'Build timed out';
    case 'buildFailed':
      return 'Build failed';
    case 'preludeFailed':
      return 'Kernel started but the prelude failed';
    case 'crashed':
      return 'Kernel crashed';
    default:
      return 'Kernel error';
  }
}

// Mark the cells whose dependencies the failure names, so the user knows where to edit.
function markBlamedCells(cellIds) {
  document.querySelectorAll('.cell.blamed').forEach((el) => el.classList.remove('blamed'));
  cellIds.forEach((cid) => {
    const el = document.querySelector(`.cell[data-id="${cid}"]`);
    if (el) el.classList.add('blamed');
  });
}
