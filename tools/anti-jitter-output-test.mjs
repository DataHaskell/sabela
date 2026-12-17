// Anti-jitter output swap regression tests (built-in node:test, AAA).
// Covers SVG <img> reuse + decode preloading, double-buffered iframe srcdoc
// swaps, widget-only iframe preservation, and active-drag protection.
//
//   node --test tools/anti-jitter-output-test.mjs

import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const read = (rel) => readFileSync(new URL('../' + rel, import.meta.url), 'utf8');

class FakeEl {
  constructor(tag) {
    this.tagName = tag.toUpperCase();
    this.className = '';
    this.dataset = {};
    this.style = {};
    this.attributes = {};
    this.children = [];
    this.parentNode = null;
    this.listeners = {};
    this.offsetHeight = 300;
    this.src = '';
    this.srcdoc = '';
    this.alt = '';
    this.value = '';
    this.checked = false;
    this.type = '';
    this.contentWindow = { _tag: tag };
    this.innerHTMLWipes = 0;
  }
  get innerHTML() {
    return '';
  }
  set innerHTML(v) {
    if (v === '') this.innerHTMLWipes++;
    this.children.forEach((c) => (c.parentNode = null));
    this.children = [];
  }
  setAttribute(k, v) {
    this.attributes[k] = String(v);
  }
  getAttribute(k) {
    return this.attributes[k] ?? null;
  }
  appendChild(child) {
    if (child.parentNode) child.remove();
    child.parentNode = this;
    this.children.push(child);
    return child;
  }
  remove() {
    if (!this.parentNode) return;
    const i = this.parentNode.children.indexOf(this);
    if (i >= 0) this.parentNode.children.splice(i, 1);
    this.parentNode = null;
  }
  addEventListener(ev, fn) {
    (this.listeners[ev] ||= []).push(fn);
  }
  dispatch(ev) {
    const fns = (this.listeners[ev] || []).slice();
    for (const fn of fns) fn({});
  }
  querySelectorAll(sel) {
    const tag = sel.toUpperCase();
    return this.children.filter((c) => c.tagName === tag);
  }
  querySelector(sel) {
    return this.querySelectorAll(sel)[0] || null;
  }
}

function loadMimeRender() {
  const preloaders = [];
  const registered = [];
  class FakeImage {
    constructor() {
      this.src = '';
      this.onload = null;
      this.onerror = null;
      this._resolve = null;
      preloaders.push(this);
    }
    decode() {
      return new Promise((res) => {
        this._resolve = res;
      });
    }
    finishDecode() {
      if (this._resolve) this._resolve();
    }
  }
  const fakeDoc = { createElement: (t) => new FakeEl(t) };
  const api = new Function(
    'document',
    'Image',
    'iframeBaseStyle',
    'renderMathInMarkdown',
    'marked',
    'katex',
    'registerOutputFrame',
    read('static/src/shared/mime-render.js') +
      '\nreturn { mergeOutputs, renderMimeOutput, buildOutputSrcdoc, OUTPUT_IFRAME_CSP };'
  )(
    fakeDoc,
    FakeImage,
    () => '<style>body{margin:0}</style>',
    (x) => x,
    { parse: (x) => x },
    { render: () => {} },
    (iframe, cellId) => registered.push({ iframe, cellId })
  );
  return { ...api, preloaders, registered };
}

describe('renderMimeOutput anti-jitter image/svg+xml swaps', () => {
  it('reuses the existing <img> and waits for preload decode before swapping src', async () => {
    const { renderMimeOutput, preloaders } = loadMimeRender();
    const box = new FakeEl('div');
    const svg1 = '<svg><circle r="50"/></svg>';
    const svg2 = '<svg><circle r="90"/></svg>';
    renderMimeOutput(box, svg1, 'image/svg+xml');
    const firstImg = box.querySelector('img');
    const firstSrc = firstImg.src;
    box.innerHTMLWipes = 0;

    renderMimeOutput(box, svg2, 'image/svg+xml');

    assert.equal(box.innerHTMLWipes, 0);
    assert.equal(box.querySelector('img'), firstImg);
    assert.equal(firstImg.src, firstSrc);
    assert.equal(preloaders.length, 1);

    preloaders[0].finishDecode();
    await Promise.resolve();

    assert.equal(box.querySelector('img'), firstImg);
    assert.equal(firstImg.src, 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(svg2));
  });

  it('drops stale out-of-order SVG decodes so only the latest slider frame paints', async () => {
    const { renderMimeOutput, preloaders } = loadMimeRender();
    const box = new FakeEl('div');
    renderMimeOutput(box, '<svg><circle r="20"/></svg>', 'image/svg+xml');
    const img = box.querySelector('img');
    const svgStale = '<svg><circle r="40"/></svg>';
    const svgLatest = '<svg><circle r="110"/></svg>';

    renderMimeOutput(box, svgStale, 'image/svg+xml');
    renderMimeOutput(box, svgLatest, 'image/svg+xml');
    preloaders[1].finishDecode();
    await Promise.resolve();
    preloaders[0].finishDecode();
    await Promise.resolve();

    assert.equal(img.src, 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(svgLatest));
  });
});

describe('renderMimeOutput anti-jitter text/html double-buffering', () => {
  it('stages HTML updates in a hidden sandboxed iframe and swaps atomically on load', () => {
    const { renderMimeOutput, OUTPUT_IFRAME_CSP } = loadMimeRender();
    const box = new FakeEl('div');
    box.dataset.cellId = '27';
    renderMimeOutput(box, '<p>frame 1</p>', 'text/html');
    const live = box.querySelector('iframe');
    live.style.height = '308px';

    renderMimeOutput(box, '<p>frame 2</p>', 'text/html');
    const framesBeforeLoad = box.querySelectorAll('iframe');
    const staging = framesBeforeLoad.find((f) => f.dataset.staging === '1');

    assert.equal(framesBeforeLoad.length, 2);
    assert.equal(framesBeforeLoad[0], live);
    assert.equal(staging.getAttribute('sandbox'), 'allow-scripts');
    assert.equal(staging.style.visibility, 'hidden');
    assert.equal(staging.style.height, '308px');
    assert.ok(staging.srcdoc.includes(OUTPUT_IFRAME_CSP));

    staging.dispatch('load');
    const framesAfterLoad = box.querySelectorAll('iframe');

    assert.equal(framesAfterLoad.length, 1);
    assert.equal(framesAfterLoad[0], staging);
    assert.equal(staging.dataset.staging, undefined);
    assert.equal(staging.style.visibility, '');
  });

  it('keeps widget-only slider iframe untouched when only the value changes', () => {
    const { renderMimeOutput } = loadMimeRender();
    const box = new FakeEl('div');
    const sliderAt = (v) =>
      `<div id='sw_27_size'></div><script>sabelaSlider({elId:"sw_27_size",cid:27,name:"size",min:10,max:120,value:${v}});</script>`;
    renderMimeOutput(box, sliderAt(50), 'text/html');
    const live = box.querySelector('iframe');
    const initialSrcdoc = live.srcdoc;

    renderMimeOutput(box, sliderAt(105), 'text/html');

    assert.equal(box.querySelectorAll('iframe').length, 1);
    assert.equal(box.querySelector('iframe'), live);
    assert.equal(live.srcdoc, initialSrcdoc);
  });

  it('keeps widget HTML separate from animation HTML in mergeOutputs so widgets survive re-runs', () => {
    const { mergeOutputs, renderMimeOutput } = loadMimeRender();
    const slider = (v) =>
      `<div id='sw_11_circles'></div><script>sabelaSlider({elId:"sw_11_circles",cid:11,name:"circles",min:1,max:15,value:${v}});</script>`;
    const dropdown = (w) =>
      `<div id='sw_11_waveform'></div><script>sabelaDropdown({elId:"sw_11_waveform",cid:11,name:"waveform",options:["Square wave","Sawtooth wave"],value:${JSON.stringify(w)}});</script>`;
    const anim = (n) => `<div></div><script>(function(){var frames=["<svg data-n='${n}'/>"];})();</script>`;

    const run1 = mergeOutputs([
      { oiMime: 'text/html', oiOutput: slider(5) },
      { oiMime: 'text/html', oiOutput: dropdown('Square wave') },
      { oiMime: 'text/html', oiOutput: anim(5) },
    ]);
    const run2 = mergeOutputs([
      { oiMime: 'text/html', oiOutput: slider(9) },
      { oiMime: 'text/html', oiOutput: dropdown('Sawtooth wave') },
      { oiMime: 'text/html', oiOutput: anim(9) },
    ]);

    assert.equal(run1.length, 2);
    assert.equal(run2.length, 2);

    const widgetBox = new FakeEl('div');
    renderMimeOutput(widgetBox, run1[0].oiOutput, 'text/html');
    const widgetFrame = widgetBox.querySelector('iframe');
    const widgetSrcdoc = widgetFrame.srcdoc;
    renderMimeOutput(widgetBox, run2[0].oiOutput, 'text/html');

    assert.equal(widgetBox.querySelector('iframe'), widgetFrame);
    assert.equal(widgetFrame.srcdoc, widgetSrcdoc);
  });
});

describe('sabelaSlider active-drag protection', () => {
  it('ignores stale widgetUpdate messages while dragging and resumes after pointerup', () => {
    const host = new FakeEl('div');
    const winListeners = {};
    const fakeParent = { postMessage() {} };
    const fakeWin = {
      location: { origin: 'http://localhost:3000' },
      addEventListener: (ev, fn) => (winListeners[ev] ||= []).push(fn),
    };
    const fakeDoc = {
      createElement: (t) => new FakeEl(t),
      getElementById: (id) => (id === 'sw_27_size' ? host : null),
    };
    const { sabelaSlider } = new Function(
      'window',
      'document',
      'parent',
      read('static/src/widgets/sabela-widgets.js') + '\nreturn { sabelaSlider };'
    )(fakeWin, fakeDoc, fakeParent);
    sabelaSlider({ elId: 'sw_27_size', cid: 27, name: 'size', min: 10, max: 120, value: 50 });
    const input = host.children[0];

    input.dispatch('pointerdown');
    input.value = '80';
    winListeners.message[0]({
      source: fakeParent,
      data: { type: 'widgetUpdate', name: 'size', value: '30' },
    });
    assert.equal(input.value, '80');

    input.dispatch('pointerup');
    winListeners.message[0]({
      source: fakeParent,
      data: { type: 'widgetUpdate', name: 'size', value: '95' },
    });
    assert.equal(input.value, '95');
  });
});

describe('dashboard mountStaticFrame anti-jitter reconciliation', () => {
  it('keeps widget iframes alive across value changes and double-buffers animation frames', () => {
    const byId = new Map();
    const fakeDoc = {
      createElement: (t) => {
        const el = new FakeEl(t);
        const origId = Object.getOwnPropertyDescriptor(el, 'id');
        Object.defineProperty(el, 'id', {
          get: () => el._id || '',
          set: (v) => {
            el._id = v;
            byId.set(v, el);
          },
          configurable: true,
        });
        if (origId && origId.value) el.id = origId.value;
        return el;
      },
      getElementById: (id) => byId.get(id) || null,
      querySelectorAll: () => [],
    };
    const fakeWin = {
      location: { origin: 'http://localhost:3000' },
      addEventListener: () => {},
    };
    const { mountStaticFrame } = new Function(
      'window',
      'document',
      'isStatic',
      'widgetIframeStyle',
      'iframeContentStyle',
      'applyTheme',
      'currentTheme',
      read('static/src/dashboard/js/02-sandbox.js') + '\nreturn { mountStaticFrame };'
    )(fakeWin, fakeDoc, false, () => '', () => '', () => {}, () => 'light');

    const widgetBox = new FakeEl('div');
    const sliderAt = (v) =>
      `<div id='sw_11_c'></div><script>sabelaSlider({elId:"sw_11_c",cid:11,name:"c",min:1,max:15,value:${v}});</script>`;
    mountStaticFrame(widgetBox, sliderAt(5), 'widget');
    const liveWidget = widgetBox.querySelector('iframe');
    const initialSrcdoc = liveWidget.srcdoc;
    mountStaticFrame(widgetBox, sliderAt(12), 'widget');
    assert.equal(widgetBox.querySelectorAll('iframe').length, 1);
    assert.equal(widgetBox.querySelector('iframe'), liveWidget);
    assert.equal(liveWidget.srcdoc, initialSrcdoc);

    const animBox = new FakeEl('div');
    mountStaticFrame(animBox, '<svg>frame1</svg>', 'content');
    const liveAnim = animBox.querySelector('iframe');
    liveAnim.style.height = '320px';
    mountStaticFrame(animBox, '<svg>frame2</svg>', 'content');
    const staging = animBox.querySelectorAll('iframe').find((f) => f.dataset.staging === '1');
    assert.equal(animBox.querySelectorAll('iframe').length, 2);
    assert.equal(staging.style.visibility, 'hidden');
    assert.equal(staging.style.height, '320px');
    staging._onReadyHeight();
    assert.equal(animBox.querySelectorAll('iframe').length, 1);
    assert.equal(animBox.querySelector('iframe'), staging);
    assert.equal(staging.style.visibility, '');
  });
});
