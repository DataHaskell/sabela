// Output frames load through /sandbox-frame (built-in node:test, AAA).
//
//   node --test tools/sandbox-frame-test.mjs

import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const src = readFileSync(
  new URL('../static/src/index/js/19b-sandbox-frame.js', import.meta.url),
  'utf8'
);

function setup() {
  const listeners = [];
  const win = {
    addEventListener: (_t, fn) => listeners.push(fn),
    removeEventListener: (_t, fn) => listeners.splice(listeners.indexOf(fn), 1),
  };
  const posted = [];
  const frameWin = { postMessage: (m, origin) => posted.push({ m, origin }) };
  const iframe = { isConnected: true, contentWindow: frameWin, src: '' };
  const loadSandboxFrame = new Function('window', `${src}; return loadSandboxFrame;`)(win);
  const deliver = (source, type) => [...listeners].forEach((fn) => fn({ source, data: { type } }));
  return { iframe, frameWin, posted, listeners, loadSandboxFrame, deliver };
}

describe('loadSandboxFrame', () => {
  it('navigates the iframe to /sandbox-frame and sends the document once it is ready', () => {
    const { iframe, frameWin, posted, loadSandboxFrame, deliver } = setup();

    loadSandboxFrame(iframe, '<p>hi</p>', null);
    deliver(frameWin, 'sabelaFrameReady');

    assert.equal(iframe.src, '/sandbox-frame');
    assert.deepEqual(posted, [
      { m: { type: 'sabelaFrameDoc', html: '<p>hi</p>' }, origin: '*' },
    ]);
  });

  it('ignores messages from windows other than its own frame', () => {
    const { iframe, posted, loadSandboxFrame, deliver } = setup();

    loadSandboxFrame(iframe, '<p>hi</p>', null);
    deliver({ other: true }, 'sabelaFrameReady');

    assert.deepEqual(posted, []);
  });

  it('calls onDone once the frame reports it rendered, then stops listening', () => {
    const { iframe, frameWin, listeners, loadSandboxFrame, deliver } = setup();
    let done = 0;

    loadSandboxFrame(iframe, '<p>hi</p>', () => done++);
    deliver(frameWin, 'sabelaFrameRendered');

    assert.equal(done, 1);
    assert.equal(listeners.length, 0);
  });
});
