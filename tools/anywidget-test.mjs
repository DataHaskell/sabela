// Pure AAA tests for the AnyWidget AFM model, in-place sabelaModelSync, and
// form batching without a browser (node --test tools/anywidget-test.mjs).
import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const awSource = readFileSync(
  new URL('../static/src/widgets/sabela-anywidget.js', import.meta.url),
  'utf8'
);
const mimeSource = readFileSync(
  new URL('../static/src/shared/mime-render.js', import.meta.url),
  'utf8'
);

function loadAnyWidget() {
  const posted = [];
  const fakeParent = { postMessage: (m) => posted.push(m) };
  const fakeWin = {
    location: { origin: 'http://localhost:3000' },
    addEventListener: () => {},
  };
  const fakeDoc = { querySelectorAll: () => [] };
  const api = new Function(
    'window',
    'document',
    'parent',
    `${awSource}\nreturn { sabelaCreateAnyModel, _sabelaAwHash };`
  )(fakeWin, fakeDoc, fakeParent);
  return { ...api, posted };
}

function loadMimeHelpers() {
  return new Function(
    `${mimeSource}\nreturn { isWidgetHtml, widgetSkeleton, extractAnyWidgetSync, OUTPUT_IFRAME_CSP };`
  )();
}

describe('sabelaCreateAnyModel (AAA)', () => {
  it('reads state and read-only props, fires change listeners, and omits props from save_changes', () => {
    const { sabelaCreateAnyModel } = loadAnyWidget();
    const events = [];
    const saved = [];
    const model = sabelaCreateAnyModel({
      state: { verdict: 'pending', score: 0 },
      props: { snippet: 'f x = x + 1' },
      onSave: (payload) => saved.push(JSON.parse(payload)),
    });
    model.on('change:verdict', (v) => events.push(['verdict', v]));
    model.on('change', (e) => events.push(['any', e.changed]));

    model.set('verdict', 'pass');
    model.set('score', 5);
    model.save_changes();

    assert.equal(model.get('snippet'), 'f x = x + 1');
    assert.equal(model.get('verdict'), 'pass');
    assert.deepEqual(saved, [{ verdict: 'pass', score: 5 }]);
    assert.deepEqual(events[0], ['verdict', 'pass']);
    assert.equal(events.length, 3);
  });

  it('diffs host sync updates and only fires listeners for changed state or props', () => {
    const { sabelaCreateAnyModel } = loadAnyWidget();
    const seen = [];
    const model = sabelaCreateAnyModel({
      state: { count: 1 },
      props: { title: 'A' },
    });
    model.on('change:count', (v) => seen.push(['count', v]));
    model.on('change:title', (v) => seen.push(['title', v]));

    model._syncFromHost({ count: 1 }, { title: 'B' });

    assert.deepEqual(seen, [['title', 'B']]);
    assert.equal(model.get('title'), 'B');
  });
});

describe('AnyWidget live skeleton & CSP allow-list (AAA)', () => {
  it('treats AnyWidget state/props updates as skeleton-identical and extracts sync payloads', () => {
    const { isWidgetHtml, widgetSkeleton, extractAnyWidgetSync, OUTPUT_IFRAME_CSP } =
      loadMimeHelpers();
    const htmlAt = (n, label) =>
      `<div id="saw_1_w" class="sabela-anywidget" data-aw-name="w" data-aw-cid="1">` +
      `<div class="sabela-aw-el"></div>` +
      `<script type="application/json" class="sabela-aw-state">{"value":${n}}</script>` +
      `<script type="application/json" class="sabela-aw-props">{"label":"${label}"}</script>` +
      `<script type="application/json" class="sabela-aw-esm">"export function render(){}"</script>` +
      `</div>`;

    const skel1 = widgetSkeleton(htmlAt(1, 'first'));
    const skel2 = widgetSkeleton(htmlAt(2, 'second'));
    const updates = extractAnyWidgetSync(htmlAt(2, 'second'));

    assert.equal(isWidgetHtml(htmlAt(1, 'first')), true);
    assert.equal(skel1, skel2);
    assert.deepEqual(updates, [{ name: 'w', state: { value: 2 }, props: { label: 'second' } }]);
    assert.equal(OUTPUT_IFRAME_CSP.includes('blob:'), true);
    assert.equal(OUTPUT_IFRAME_CSP.includes('https://esm.sh'), true);
    assert.equal(OUTPUT_IFRAME_CSP.includes("connect-src 'none'"), true);
  });
});
