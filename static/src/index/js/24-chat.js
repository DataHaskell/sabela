async function sendChatMessage() {
  if (!aiConfigured) {
    openAIModal();
    return;
  }
  const input = document.getElementById('chat-input');
  const text = input.value.trim();
  if (!text || chatStreaming) return;
  input.value = '';
  // Show user message
  const container = document.getElementById('chat-messages');
  const userDiv = document.createElement('div');
  userDiv.className = 'chat-msg user';
  userDiv.textContent = text;
  container.appendChild(userDiv);
  container.scrollTop = container.scrollHeight;
  // Start streaming
  chatStreaming = true;
  currentAssistantBubble = null;
  document.getElementById('chat-send').style.display = 'none';
  document.getElementById('chat-cancel').style.display = 'inline-block';
  showChatThinking();
  // Send to backend
  try {
    await fetch('/api/chat', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({
        crMessage: text,
        crFocusCell: chatFocus ? chatFocus.cellId : null,
      }),
    });
  } catch (e) {
    showChatError('Failed to send message: ' + e.message);
    finishChatTurn();
  }
}

let _chatRenderTimer = 0;

function flushChatMarkdown() {
  if (_chatRenderTimer) {
    clearTimeout(_chatRenderTimer);
    _chatRenderTimer = 0;
  }
  const bubble = currentAssistantBubble;
  if (!bubble) return;
  const container = document.getElementById('chat-messages');
  if (typeof marked !== 'undefined') {
    const rawHtml = marked.parse(bubble._rawText);
    bubble.innerHTML = typeof sanitizeHtml === 'function' ? sanitizeHtml(rawHtml) : rawHtml;
    renderMath(bubble);
  } else {
    bubble.textContent = bubble._rawText;
  }
  if (container) container.scrollTop = container.scrollHeight;
}

function appendChatTextDelta(text) {
  removeChatThinking();
  const container = document.getElementById('chat-messages');
  if (!currentAssistantBubble) {
    currentAssistantBubble = document.createElement('div');
    currentAssistantBubble.className = 'chat-msg assistant';
    currentAssistantBubble._rawText = '';
    container.appendChild(currentAssistantBubble);
  }
  currentAssistantBubble._rawText += text;
  if (!_chatRenderTimer) {
    _chatRenderTimer = setTimeout(flushChatMarkdown, 60);
  }
}

function showChatToolCall(toolCallId, toolName, input) {
  flushChatMarkdown();
  removeChatThinking();
  const container = document.getElementById('chat-messages');
  const div = document.createElement('div');
  div.className = 'chat-tool-indicator active';
  div.id = 'tool-' + toolCallId;
  const label = toolName.replace(/_/g, ' ');
  div.textContent = label;
  container.appendChild(div);
  container.scrollTop = container.scrollHeight;
  // Start new assistant bubble for text after tools
  currentAssistantBubble = null;
}

function showChatToolResult(toolCallId, result) {
  const el = document.getElementById('tool-' + toolCallId);
  if (el) {
    el.classList.remove('active');
    el.textContent = el.textContent.replace('...', '') + ' done';
  }
}

// Surface proposals that arrive while the chat drawer is hidden (e.g.
// siza/CLI propose_edit): open the chat tab without the API-key modal.
function revealChatPanel() {
  const panel = document.getElementById('right-panel');
  if (panel.classList.contains('collapsed') || activeTab !== 'chat') {
    panel.classList.remove('collapsed');
    switchTab('chat', { quiet: true });
  }
}

function showChatEditProposal(editId, cellId, oldSource, newSource) {
  revealChatPanel();
  removeChatThinking();
  const container = document.getElementById('chat-messages');
  const div = document.createElement('div');
  div.className = 'chat-edit-proposal';
  div.dataset.editId = editId;
  div.innerHTML = `
    <div style="font-size:.625rem;color:var(--fg-dim);margin-bottom:.375rem">Proposed edit for cell ${cellId}</div>
    <pre style="color:var(--red);font-size:11px">${escapeHtml(oldSource.substring(0, 500))}</pre>
    <pre style="color:var(--green);font-size:11px">${escapeHtml(newSource.substring(0, 500))}</pre>
    <div class="chat-edit-actions">
      <button class="accept" data-action="accept-edit" data-edit-id="${editId}" data-cell-id="${cellId}">Accept</button>
      <button class="revert" data-action="revert-edit" data-edit-id="${editId}" data-cell-id="${cellId}">Revert</button>
    </div>
  `;
  container.appendChild(div);
  container.scrollTop = container.scrollHeight;
  // Mark cell as proposed
  const cellEl = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (cellEl) cellEl.classList.add('ai-proposed');
  currentAssistantBubble = null;
}

function escapeHtml(s) {
  return String(s == null ? '' : s)
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;')
    .replace(/'/g, '&#39;');
}

async function acceptEdit(editId, cellId) {
  try {
    await fetch(`/api/chat/edit/${editId}/accept`, { method: 'POST' });
    // Clear dirty flag so patchCodeCell updates the existing CodeMirror instance
    dirtyCells.delete(cellId);
    const nb = await api('GET', 'notebook');
    render(nb);
    resolveChatEditProposal(editId, cellId, 'accepted');
  } catch (e) {
    showChatError('Accept failed: ' + e.message);
  }
}

async function revertEdit(editId, cellId) {
  try {
    await fetch(`/api/chat/edit/${editId}/revert`, { method: 'POST' });
    const cellEl = document.querySelector(`.cell[data-id="${cellId}"]`);
    if (cellEl) cellEl.classList.remove('ai-proposed');
    resolveChatEditProposal(editId, cellId, 'reverted');
  } catch (e) {
    showChatError('Revert failed: ' + e.message);
  }
}

// Collapse a proposal card into a compact resolved status, removing its
// actionable diff/buttons so accepted edits read as done in the chat log.
function resolveChatEditProposal(editId, cellId, status) {
  const div = document.querySelector(`.chat-edit-proposal[data-edit-id="${editId}"]`);
  if (!div) return;
  div.classList.add('resolved', status);
  const label = status === 'accepted' ? 'Accepted edit' : 'Reverted edit';
  const mark = status === 'accepted' ? '✓' : '↩';
  div.innerHTML = `<div class="chat-edit-status">${mark} ${label} for cell ${cellId}</div>`;
}

function showChatError(message) {
  removeChatThinking();
  const container = document.getElementById('chat-messages');
  const div = document.createElement('div');
  div.className = 'chat-error';
  div.textContent = message;
  container.appendChild(div);
  container.scrollTop = container.scrollHeight;
}

// A placeholder bubble shown from turn start until the first content arrives, so
// a non-streaming provider (Ollama) doesn't look dead while it generates.
function showChatThinking() {
  const container = document.getElementById('chat-messages');
  if (!container || document.getElementById('chat-thinking')) return;
  const div = document.createElement('div');
  div.className = 'chat-msg assistant chat-thinking';
  div.id = 'chat-thinking';
  div.textContent = 'Thinking';
  container.appendChild(div);
  container.scrollTop = container.scrollHeight;
}

function removeChatThinking() {
  const el = document.getElementById('chat-thinking');
  if (el) el.remove();
}

function finishChatTurn(label) {
  flushChatMarkdown();
  removeChatThinking();
  chatStreaming = false;
  currentAssistantBubble = null;
  document.getElementById('chat-send').style.display = 'inline-block';
  document.getElementById('chat-cancel').style.display = 'none';
}

async function cancelChat() {
  try {
    await fetch('/api/chat/cancel', { method: 'POST' });
  } catch (e) {}
}

async function newChatConversation() {
  try {
    await fetch('/api/chat/clear', { method: 'POST' });
  } catch (e) {}
  document.getElementById('chat-messages').innerHTML = '';
  document
    .querySelectorAll('.cell.ai-proposed')
    .forEach((el) => el.classList.remove('ai-proposed'));
  resetSessionUsage();
}

// Chat input keyboard handling
document.addEventListener('DOMContentLoaded', () => {
  const chatInput = document.getElementById('chat-input');
  if (chatInput) {
    chatInput.addEventListener('keydown', (e) => {
      if (e.key === 'Enter' && !e.shiftKey) {
        e.preventDefault();
        sendChatMessage();
      }
    });
  }
});
