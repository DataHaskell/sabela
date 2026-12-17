// ── Render a content output ──────────────────────────────────────
function renderOutput(container, content, mime) {
  if (mime === 'text/html') {
    mountStaticFrame(container, content, 'content');
  } else if (mime === 'text/markdown') {
    const div = document.createElement('div');
    div.className = 'mime-markdown';
    div.innerHTML = renderMarkdownWithMath(content);
    div.querySelectorAll('table').forEach((t) => {
      const w = document.createElement('div');
      w.style.overflowX = 'auto';
      t.parentNode.insertBefore(w, t);
      w.appendChild(t);
    });
    container.appendChild(div);
  } else if (mime === 'image/svg+xml') {
    const div = document.createElement('div');
    div.className = 'mime-svg';
    const img = document.createElement('img');
    img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(content);
    img.alt = 'SVG output';
    div.appendChild(img);
    container.appendChild(div);
  } else if (mime.startsWith('image/') && mime.includes('base64')) {
    const div = document.createElement('div');
    div.className = 'mime-image';
    const mimeClean = mime.replace(';base64', '').trim().toLowerCase();
    if (/^image\/(png|jpeg|jpg|gif|webp|avif)$/.test(mimeClean)) {
      const img = document.createElement('img');
      img.src = 'data:' + mimeClean + ';base64,' + content.trim();
      div.appendChild(img);
    }
    container.appendChild(div);
  } else if (mime === 'application/json') {
    const div = document.createElement('div');
    div.className = 'mime-json';
    try {
      div.textContent = JSON.stringify(JSON.parse(content), null, 2);
    } catch {
      div.textContent = content;
    }
    container.appendChild(div);
  } else if (mime === 'text/latex') {
    const div = document.createElement('div');
    div.className = 'mime-latex';
    try {
      katex.render(content, div, { displayMode: true, throwOnError: false });
    } catch {
      div.textContent = content;
    }
    container.appendChild(div);
  } else {
    const div = document.createElement('div');
    div.className = 'mime-plain';
    div.textContent = content;
    container.appendChild(div);
  }
}

// ── Render widget inline ─────────────────────────────────────────
function renderWidgetOutput(container, output, cellId) {
  if (isStatic) {
    // Script-drawn widgets (e.g. the scatter <canvas>) need their script to run to
    // render at all — do it in the opaque-origin, network-dead sandbox (see
    // mountStaticFrame), inert via pointer-events:none. Form controls have no such
    // need and stay as greyed-out, script-stripped placeholders.
    if (/<canvas|<script/i.test(output.oiOutput)) {
      mountStaticFrame(container, output.oiOutput, 'widget');
      return;
    }
    const wrapper = document.createElement('div');
    wrapper.className = 'static-widget';
    wrapper.innerHTML = sanitizeSafeHtml(output.oiOutput);
    wrapper.querySelectorAll('input,select,button').forEach((el) => {
      el.disabled = true;
    });
    container.appendChild(wrapper);
    return;
  }

  mountStaticFrame(container, output.oiOutput, 'widget');
}
