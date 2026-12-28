// ── AnyWidget AFM host runtime & form batch controller ───────────
// Implements the AnyWidget Front-end Module (AFM) protocol:
//   export default { initialize({ model }), render({ model, el }) }
//   export default () => ({ initialize, render })
//   export function render({ model, el })
// Syncs trait updates in-place over postMessage without iframe reloads.

var _sabelaAwInstances = window._sabelaAwInstances || {};
var _sabelaAwModCache = window._sabelaAwModCache || {};
window._sabelaAwInstances = _sabelaAwInstances;
window._sabelaAwModCache = _sabelaAwModCache;

function _sabelaAwOrigin() {
  return window.location && window.location.origin && window.location.origin !== 'null'
    ? window.location.origin
    : '*';
}

function _sabelaAwHash(str) {
  let h = 2166136261;
  for (let i = 0; i < str.length; i++) {
    h ^= str.charCodeAt(i);
    h = Math.imul(h, 16777619);
  }
  return (h >>> 0).toString(36) + '_' + str.length;
}

function _sabelaAwClone(v) {
  if (v === null || typeof v !== 'object') return v;
  try {
    return JSON.parse(JSON.stringify(v));
  } catch (_e) {
    return v;
  }
}

function sabelaCreateAnyModel(opts) {
  const state = _sabelaAwClone(opts.state || {});
  const props = _sabelaAwClone(opts.props || {});
  const listeners = new Map();
  let dirty = {};

  const emit = (ev, arg) => {
    const set = listeners.get(ev);
    if (!set) return;
    for (const cb of [...set]) {
      try {
        cb(arg);
      } catch (_e) {}
    }
  };

  const model = {
    widget_manager: {},
    get(key) {
      if (Object.prototype.hasOwnProperty.call(state, key)) return _sabelaAwClone(state[key]);
      if (Object.prototype.hasOwnProperty.call(props, key)) return _sabelaAwClone(props[key]);
      return undefined;
    },
    set(key, val) {
      const next = _sabelaAwClone(val);
      const prev = state[key];
      state[key] = next;
      dirty[key] = next;
      if (JSON.stringify(prev) !== JSON.stringify(next)) {
        emit('change:' + key, next);
        emit('change', { changed: { [key]: next } });
      }
    },
    save_changes() {
      const payload = JSON.stringify(state);
      dirty = {};
      if (typeof opts.onSave === 'function') opts.onSave(payload, _sabelaAwClone(state));
    },
    on(ev, cb) {
      if (typeof cb !== 'function') return;
      let set = listeners.get(ev);
      if (!set) {
        set = new Set();
        listeners.set(ev, set);
      }
      set.add(cb);
    },
    off(ev, cb) {
      const set = listeners.get(ev);
      if (!set) return;
      if (!cb) set.clear();
      else set.delete(cb);
    },
    send(content) {
      if (typeof opts.onCustomMsg === 'function') opts.onCustomMsg(content);
    },
    _syncFromHost(nextState, nextProps) {
      const changed = {};
      let any = false;
      if (nextState && typeof nextState === 'object') {
        for (const k of Object.keys(nextState)) {
          if (JSON.stringify(state[k]) !== JSON.stringify(nextState[k])) {
            state[k] = _sabelaAwClone(nextState[k]);
            changed[k] = state[k];
            any = true;
          }
        }
      }
      if (nextProps && typeof nextProps === 'object') {
        for (const k of Object.keys(nextProps)) {
          if (JSON.stringify(props[k]) !== JSON.stringify(nextProps[k])) {
            props[k] = _sabelaAwClone(nextProps[k]);
            changed[k] = props[k];
            any = true;
          }
        }
      }
      if (!any) return;
      for (const k of Object.keys(changed)) emit('change:' + k, changed[k]);
      emit('change', { changed });
    },
    _stateSnapshot() {
      return _sabelaAwClone(state);
    },
  };
  return model;
}

async function _sabelaLoadEsm(source) {
  const key = _sabelaAwHash(source);
  if (_sabelaAwModCache[key]) return _sabelaAwModCache[key];
  const blob = new Blob([source], { type: 'text/javascript' });
  const url = URL.createObjectURL(blob);
  try {
    const mod = await import(url);
    _sabelaAwModCache[key] = mod;
    return mod;
  } finally {
    URL.revokeObjectURL(url);
  }
}

async function _sabelaResolveAfm(mod) {
  let target = mod && mod.default !== undefined ? mod.default : mod;
  if (typeof target === 'function') target = await target();
  if (target && (typeof target.render === 'function' || typeof target.initialize === 'function')) {
    return target;
  }
  return mod || {};
}

function _sabelaReadJsonTag(host, cls, fallback) {
  const tag = host.querySelector('script.' + cls);
  if (!tag) return fallback;
  try {
    return JSON.parse(tag.textContent || 'null');
  } catch (_e) {
    return fallback;
  }
}

function _sabelaAwPostOrBuffer(host, cid, name, value) {
  const form = host && host.closest ? host.closest('.sw-form[data-form-slot]') : null;
  if (form && typeof form._sabelaBuffer === 'function') {
    form._sabelaBuffer(name, value);
    return;
  }
  if (parent !== window) {
    parent.postMessage({ type: 'widget', cellId: cid, name: name, value: value }, _sabelaAwOrigin());
  }
}

async function sabelaMountAnyWidget(host) {
  const name = host.getAttribute('data-aw-name') || '';
  const cid = Number(host.getAttribute('data-aw-cid') || '0');
  const el = host.querySelector('.sabela-aw-el');
  if (!el) return;
  const initState = _sabelaReadJsonTag(host, 'sabela-aw-state', {});
  const initProps = _sabelaReadJsonTag(host, 'sabela-aw-props', {});
  const esmSource = _sabelaReadJsonTag(host, 'sabela-aw-esm', '');

  const model = sabelaCreateAnyModel({
    state: initState,
    props: initProps,
    onSave(payload) {
      _sabelaAwPostOrBuffer(host, cid, name, payload);
    },
  });

  const rec = { host, model, cleanups: [] };
  _sabelaAwInstances[name] = rec;

  try {
    const rawMod = await _sabelaLoadEsm(String(esmSource || ''));
    const afm = await _sabelaResolveAfm(rawMod);
    if (typeof afm.initialize === 'function') {
      const c1 = await afm.initialize({ model });
      if (typeof c1 === 'function') rec.cleanups.push(c1);
    }
    if (typeof afm.render === 'function') {
      const c2 = await afm.render({ model, el });
      if (typeof c2 === 'function') rec.cleanups.push(c2);
    }
    if (typeof window.__sabelaReportHeight === 'function') window.__sabelaReportHeight();
  } catch (err) {
    el.textContent = 'Widget load failed: ' + (err && err.message ? err.message : String(err));
    el.style.color = '#e05555';
  }
}

function sabelaAnyWidgetMountAll() {
  document.querySelectorAll('.sabela-anywidget:not([data-aw-mounted])').forEach((host) => {
    host.setAttribute('data-aw-mounted', '1');
    sabelaMountAnyWidget(host);
  });
  sabelaFormMountAll();
  sabelaTabsMountAll();
}

function sabelaTabsMountAll() {
  document.querySelectorAll('.sw-tabs:not([data-tabs-mounted])').forEach((box) => {
    box.setAttribute('data-tabs-mounted', '1');
    const panes = Array.from(box.children).filter((c) => c.classList.contains('sw-tab-pane'));
    if (!panes.length) return;
    const bar = document.createElement('div');
    bar.className = 'sw-tab-bar';
    bar.setAttribute('role', 'tablist');
    const btns = [];
    const show = (idx) => {
      panes.forEach((p, i) => {
        p.hidden = i !== idx;
      });
      btns.forEach((b, i) => {
        b.classList.toggle('active', i === idx);
        b.setAttribute('aria-selected', i === idx ? 'true' : 'false');
      });
      if (typeof window.__sabelaReportHeight === 'function') window.__sabelaReportHeight();
    };
    panes.forEach((p, i) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.className = 'sw-tab-btn';
      b.setAttribute('role', 'tab');
      b.textContent = p.getAttribute('data-tab-label') || 'Tab ' + (i + 1);
      b.addEventListener('click', () => show(i));
      btns.push(b);
      bar.appendChild(b);
    });
    box.insertBefore(bar, box.firstChild);
    show(0);
  });
}

function sabelaFormMountAll() {
  document.querySelectorAll('.sw-form[data-form-slot]:not([data-form-mounted])').forEach((form) => {
    form.setAttribute('data-form-mounted', '1');
    const slot = form.getAttribute('data-form-slot');
    const cid = Number(form.getAttribute('data-form-cid') || '0');
    const btn = form.querySelector('.sw-submit');
    const badge = form.querySelector('.sw-form-dirty');
    const buf = _sabelaReadJsonTag(form, 'sw-form-init', {}) || {};
    form._sabelaBuffer = function (k, v) {
      buf[k] = String(v);
      if (badge) badge.style.display = 'inline';
    };
    const submit = () => {
      if (badge) badge.style.display = 'none';
      if (parent !== window) {
        parent.postMessage(
          { type: 'widget', cellId: cid, name: slot, value: JSON.stringify(buf) },
          _sabelaAwOrigin()
        );
      }
    };
    if (btn) btn.addEventListener('click', submit);
    form.addEventListener('keydown', (ev) => {
      if ((ev.ctrlKey || ev.metaKey) && ev.key === 'Enter') {
        ev.preventDefault();
        submit();
      }
    });
  });
}

if (!window._sabelaAwListening) {
  window._sabelaAwListening = true;
  window.addEventListener('message', (e) => {
    if (e.source !== parent || !e.data) return;
    const d = e.data;
    if (d.type === 'sabelaModelSync' && Array.isArray(d.updates)) {
      for (const u of d.updates) {
        const rec = _sabelaAwInstances[u.name];
        if (rec) rec.model._syncFromHost(u.state, u.props);
      }
    } else if (d.type === 'widgetUpdate' && typeof d.name === 'string') {
      const rec = _sabelaAwInstances[d.name];
      if (!rec) return;
      try {
        const parsed = JSON.parse(d.value);
        if (parsed && typeof parsed === 'object') rec.model._syncFromHost(parsed, null);
      } catch (_e) {}
    }
  });
}
