// ── Chat (AI Assistant) ──────────────────────────────────────────
let chatStreaming = false;
let currentAssistantBubble = null;

let aiConfigured = false;
let aiProviders = [];
let aiActiveProvider = 'ollama';
let aiCurrentModel = null;
const CUSTOM_MODEL_VALUE = '__custom__';

const FALLBACK_PROVIDERS = [
  {
    id: 'ollama',
    label: 'Ollama',
    defaultBaseUrl: 'http://localhost:11434',
    baseUrl: 'http://localhost:11434',
    hasApiKey: false,
    requiresApiKey: false,
    supportsNumCtx: true,
    reachable: false,
    models: [],
  },
  {
    id: 'openai',
    label: 'OpenAI-compatible (/v1)',
    defaultBaseUrl: 'https://api.openai.com/v1',
    baseUrl: 'https://api.openai.com/v1',
    hasApiKey: false,
    requiresApiKey: false,
    supportsNumCtx: false,
    reachable: false,
    models: [],
  },
  {
    id: 'anthropic',
    label: 'Anthropic (Claude)',
    defaultBaseUrl: 'https://api.anthropic.com',
    baseUrl: 'https://api.anthropic.com',
    hasApiKey: false,
    requiresApiKey: true,
    supportsNumCtx: false,
    reachable: true,
    models: [],
  },
];

async function updateChatContext() {
  const el = document.getElementById('chat-context');
  if (!el) return;
  try {
    const resp = await fetch('/api/config/ai');
    const cfg = await resp.json();
    aiConfigured = cfg.configured;
    aiActiveProvider = cfg.provider || aiActiveProvider;
    aiCurrentModel = cfg.model || null;
    if (Array.isArray(cfg.providers) && cfg.providers.length) {
      aiProviders = cfg.providers;
    }
    updateModelBadge();
  } catch (e) {
    aiConfigured = false;
  }
  if (!notebook) return;
  const codeCells = notebook.nbCells.filter((c) => c.cellType === 'CodeCell').length;
  el.textContent = `${notebook.nbTitle} — ${codeCells} code cells`;
}

function getProviderDescriptor(providerId) {
  const list = aiProviders.length ? aiProviders : FALLBACK_PROVIDERS;
  return list.find((p) => p.id === providerId) || list[0];
}

function renderProviderOptions(selectedId) {
  const sel = document.getElementById('ai-modal-provider');
  const list = aiProviders.length ? aiProviders : FALLBACK_PROVIDERS;
  sel.innerHTML = '';
  for (const p of list) {
    const opt = document.createElement('option');
    opt.value = p.id;
    opt.textContent = p.label;
    if (p.id === selectedId) opt.selected = true;
    sel.appendChild(opt);
  }
}

async function openAIModal() {
  const overlay = document.getElementById('ai-modal-overlay');
  overlay.style.display = 'flex';
  const keyInput = document.getElementById('ai-modal-key');
  const title = document.getElementById('ai-modal-title');
  const desc = document.getElementById('ai-modal-desc');
  const err = document.getElementById('ai-modal-error');
  keyInput.value = '';
  err.style.display = 'none';
  try {
    const resp = await fetch('/api/config/ai');
    const info = await resp.json();
    aiProviders = Array.isArray(info.providers) && info.providers.length ? info.providers : FALLBACK_PROVIDERS;
    aiActiveProvider = info.provider || 'ollama';
    aiCurrentModel = info.model || null;
    renderProviderOptions(aiActiveProvider);
    document.getElementById('ai-modal-toollimit').value = info.toolLimit ?? '';
    document.getElementById('ai-modal-numctx').value = info.numCtx ?? '';
    onProviderChange();
    if (info.configured) {
      title.textContent = 'AI settings';
      desc.textContent = 'Change the provider dialect, base URL, or model. Saved API keys are kept until replaced.';
    } else {
      title.textContent = 'Connect to AI';
      desc.textContent = 'Choose a provider dialect, endpoint URL, and model. Stored in your workspace only.';
    }
  } catch (e) {
    renderProviderOptions('ollama');
    onProviderChange();
  }
  setTimeout(() => document.getElementById('ai-modal-model').focus(), 50);
}

function onProviderChange() {
  const providerId = document.getElementById('ai-modal-provider').value;
  const p = getProviderDescriptor(providerId);
  const baseInput = document.getElementById('ai-modal-baseurl');
  if (baseInput) {
    baseInput.placeholder = p.defaultBaseUrl || '';
    baseInput.value = p.baseUrl && p.baseUrl !== p.defaultBaseUrl ? p.baseUrl : '';
  }
  const keyHint = document.getElementById('ai-modal-key-hint');
  if (keyHint) {
    keyHint.textContent = p.hasApiKey
      ? '(saved — leave blank to keep)'
      : p.requiresApiKey
        ? '(required)'
        : '(optional)';
  }
  document.getElementById('ai-modal-numctx-wrap').style.display = p.supportsNumCtx ? '' : 'none';
  document.getElementById('ai-modal-custom').placeholder = 'model-id';
  const models = Array.isArray(p.models) ? p.models : [];
  const preferred = providerId === aiActiveProvider ? aiCurrentModel : models[0] && models[0].id;
  const emptyNote = p.reachable
    ? 'No models reported by endpoint — choose Custom… to enter a model ID.'
    : `Endpoint (${p.baseUrl || p.defaultBaseUrl}) not queried or unreachable — choose Custom… to enter a model ID.`;
  populateModelSelect(models, preferred || (models[0] && models[0].id), {
    customDesc: `Type any model ID accepted by ${p.label}`,
    empty: emptyNote,
  });
}

function populateModelSelect(models, current, opts) {
  const sel = document.getElementById('ai-modal-model');
  sel.innerHTML = '';
  let matched = false;
  if (!models.length && opts && opts.empty) {
    const note = document.createElement('option');
    note.value = '';
    note.disabled = true;
    note.textContent = opts.empty;
    note.dataset.desc = opts.empty;
    sel.appendChild(note);
  }
  for (const m of models) {
    const opt = document.createElement('option');
    opt.value = m.id;
    opt.textContent = m.label === m.id ? m.id : m.label + ' — ' + m.id;
    opt.dataset.desc = m.description || '';
    if (m.id === current) {
      opt.selected = true;
      matched = true;
    }
    sel.appendChild(opt);
  }
  const customOpt = document.createElement('option');
  customOpt.value = CUSTOM_MODEL_VALUE;
  customOpt.textContent = 'Custom…';
  customOpt.dataset.desc = (opts && opts.customDesc) || '';
  sel.appendChild(customOpt);
  if (current && !matched) {
    customOpt.selected = true;
    document.getElementById('ai-modal-custom').value = current;
  } else if (!models.length) {
    customOpt.selected = true;
    document.getElementById('ai-modal-custom').value = '';
  }
  onModelChange();
}

function onModelChange() {
  const sel = document.getElementById('ai-modal-model');
  const opt = sel.options[sel.selectedIndex];
  const descEl = document.getElementById('ai-modal-model-desc');
  const customWrap = document.getElementById('ai-modal-custom-wrap');
  descEl.textContent = opt && opt.dataset.desc ? opt.dataset.desc : '';
  if (sel.value === CUSTOM_MODEL_VALUE) {
    customWrap.classList.add('shown');
  } else {
    customWrap.classList.remove('shown');
  }
}

function closeAIModal() {
  document.getElementById('ai-modal-overlay').style.display = 'none';
}

async function submitAIModal() {
  const keyInput = document.getElementById('ai-modal-key');
  const baseInput = document.getElementById('ai-modal-baseurl');
  const sel = document.getElementById('ai-modal-model');
  const customInput = document.getElementById('ai-modal-custom');
  const errEl = document.getElementById('ai-modal-error');
  const provider = document.getElementById('ai-modal-provider').value;
  const p = getProviderDescriptor(provider);
  const key = keyInput.value.trim();
  const baseUrl = baseInput ? baseInput.value.trim() : '';
  let model = sel.value;
  if (model === CUSTOM_MODEL_VALUE) model = customInput.value.trim();

  if (p.requiresApiKey && !p.hasApiKey && !key) {
    errEl.textContent = 'Please enter an API key';
    errEl.style.display = 'block';
    return;
  }
  if (!model) {
    errEl.textContent = 'Please pick or enter a model';
    errEl.style.display = 'block';
    return;
  }
  const body = { model, provider };
  if (baseUrl) body.baseUrl = baseUrl;
  if (key) body.apiKey = key;
  const toolLimit = parseInt(document.getElementById('ai-modal-toollimit').value, 10);
  if (Number.isFinite(toolLimit) && toolLimit > 0) body.toolLimit = toolLimit;
  if (p.supportsNumCtx) {
    const numCtx = parseInt(document.getElementById('ai-modal-numctx').value, 10);
    if (Number.isFinite(numCtx) && numCtx > 0) body.numCtx = numCtx;
  }
  try {
    const resp = await fetch('/api/config/ai', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(body),
    });
    const result = await resp.json();
    if (result.configured) {
      aiConfigured = true;
      aiActiveProvider = result.provider || provider;
      aiCurrentModel = result.model || model;
      closeAIModal();
      updateChatContext();
      updateModelBadge();
    } else {
      errEl.textContent = result.error || 'Failed to configure';
      errEl.style.display = 'block';
    }
  } catch (e) {
    errEl.textContent = 'Connection failed';
    errEl.style.display = 'block';
  }
}

function updateModelBadge() {
  const btn = document.getElementById('chat-model-btn');
  if (!btn) return;
  btn.textContent = aiCurrentModel ? shortModelLabel(aiCurrentModel) : 'model';
}

function shortModelLabel(mid) {
  if (mid.includes('haiku')) return 'haiku';
  if (mid.includes('opus')) return 'opus';
  if (mid.includes('sonnet')) return 'sonnet';
  const tag = mid.replace(/:latest$/, '');
  return tag.length > 22 ? tag.slice(0, 20) + '…' : tag;
}

document.addEventListener('keydown', (e) => {
  if (e.key === 'Enter' && document.getElementById('ai-modal-overlay').style.display === 'flex') {
    e.preventDefault();
    submitAIModal();
  }
  if (e.key === 'Escape' && document.getElementById('ai-modal-overlay').style.display === 'flex') {
    closeAIModal();
  }
});
