# LLM Providers (`Sabela.LLM.*` & `siza chat`)

Sabela's web assistant and the `siza chat` CLI share one generic LLM provider
interface in `src-ai-core/Sabela/LLM/`. Instead of branching on "Ollama vs
Anthropic", every backend is described by a `ProviderSpec` over a wire dialect
(`ollama`, `openai`, or `anthropic`) and accessed through a single
`ModelProvider` handle.

---

## Quick Usage (`siza chat`)

```bash
# 1. Local Ollama (default: http://localhost:11434, model gpt-oss:20b)
cabal run siza -- chat
cabal run siza -- chat --model qwen3:8b

# 2. OpenAI-compatible /v1 (OpenAI, W&B Inference, OpenRouter, vLLM, LiteLLM)
INFERENCE_API_KEY=... cabal run siza -- chat \
  --base-url https://api.inference.wandb.ai/v1 \
  --model openai/gpt-oss-120b

# Or via OLLAMA_HOST ending in /v1 (auto-detects the OpenAI /v1 dialect)
OLLAMA_HOST=https://api.inference.wandb.ai/v1 \
INFERENCE_API_KEY=... \
  cabal run siza -- chat --model openai/gpt-oss-120b

# 3. Anthropic Claude (via --provider or <dialect>:<model> prefix)
ANTHROPIC_API_KEY=sk-ant-... cabal run siza -- chat --model anthropic:claude-sonnet-4-6
ANTHROPIC_API_KEY=sk-ant-... cabal run siza -- chat --provider anthropic
```

### CLI Flags (`siza chat`)

| Flag | Purpose |
|---|---|
| `--provider PROVIDER` | Explicit dialect: `ollama`, `openai` (or `openai-compat`, `v1`), or `anthropic` (or `claude`). Inferred when omitted. |
| `--base-url URL` | Endpoint base URL (whitespace and trailing `/` are trimmed; bare `host:port` gets `http://`). |
| `--api-key KEY` | API key / bearer token (overrides environment variables). |
| `--model [PROVIDER:]MODEL` | Model ID, optionally prefixed with `ollama:`, `openai:`, or `anthropic:`. Preserves Ollama tags (`gpt-oss:20b`) and org-slashed IDs (`openai/gpt-oss-120b`). |
| `--url URL` | Target Sabela notebook server URL (overrides `$SABELA_URL`). |

---

## Resolution Rules & Environment Variables

`Sabela.LLM.Resolve.resolveProviderSpec` resolves a `ProviderSpec` purely and
deterministically in this order:

1. **Dialect**:
   1. Explicit `--provider` / saved `provider` / `LLM_PROVIDER`
   2. `<dialect>:` prefix on `--model` (e.g. `anthropic:claude-sonnet-4-6`)
   3. URL shape (`*anthropic.com*` → `anthropic`; `*/v1` → `openai`; otherwise `ollama`)
   4. Bare model prefix (`claude-*` → `anthropic`; `gpt-4*`, `o1-*`, `o3-*`, `o4-*` → `openai`)
   5. Default: `ollama`
2. **Base URL** (after selecting dialect):
   `--base-url` → `LLM_BASE_URL` → dialect env var → dialect default.
3. **API key** (after selecting dialect):
   `--api-key` → `LLM_API_KEY` → dialect env var.
4. **Model**:
   `--model` → `LLM_MODEL` → (`ANTHROPIC_MODEL` for Anthropic) → dialect default.

| Dialect | Wire endpoints | Default base URL | Env base URL | Env API key (in order) | Default model |
|---|---|---|---|---|---|
| `ollama` | `POST /api/chat`, `GET /api/tags` | `http://localhost:11434` | `OLLAMA_HOST` | `OLLAMA_API_KEY`, `INFERENCE_API_KEY` | `gpt-oss:20b` |
| `openai` | `POST /chat/completions`, `GET /models` | `https://api.openai.com/v1` | `OPENAI_BASE_URL`, `OLLAMA_HOST` (if `*/v1`) | `INFERENCE_API_KEY`, `OPENAI_API_KEY`, `OLLAMA_API_KEY` | `gpt-4.1` |
| `anthropic` | `POST /v1/messages` | `https://api.anthropic.com` | `ANTHROPIC_BASE_URL` | `ANTHROPIC_API_KEY` | `claude-sonnet-4-6` |

Additional Ollama tuning env vars: `OLLAMA_NUM_CTX` (default `32768`),
`OLLAMA_KEEP_ALIVE` (default `30m`), `OLLAMA_TEMPERATURE` (default `0.4`).

---

## Web UI & Workspace Config (`.sabela/config.json`)

The browser AI settings modal (`static/src/index/html/modals.html` +
`static/src/index/js/23-chat-modal.js`) is driven by `GET /api/config/ai`,
which returns a uniform `providers` array (one descriptor per dialect with its
`id`, `label`, `defaultBaseUrl`, `baseUrl`, `hasApiKey`, `requiresApiKey`,
`supportsNumCtx`, `reachable`, and `models`).

Saving settings via `POST /api/config/ai` writes `<workDir>/.sabela/config.json`:

```json
{
  "provider": "openai",
  "model": "openai/gpt-oss-120b",
  "baseUrl": "https://api.inference.wandb.ai/v1",
  "apiKey": "...",
  "numCtx": 32768,
  "toolLimit": 25
}
```

Legacy `.sabela/config.json` files using `anthropicKey` and `anthropicModel`
are still decoded automatically by `Sabela.State.Config.decodePersistedConfig`.

---

## Codebase Map

| Layer | Module | Role |
|---|---|---|
| Core algebra (`src-ai-core`) | `Sabela.LLM.Provider` | `ProviderDialect`, `ProviderSpec`, `ModelInfo`, `ModelCatalog`, and the `ModelProvider` handle (`mpComplete`, `mpListModels`). |
| Pure resolution (`src-ai-core`) | `Sabela.LLM.Resolve` | Pure `resolveProviderSpec`, `parseModelTarget`, URL/model inference, and `readEnvProviderInputs`. |
| Pure tool schema (`src-ai-core`) | `Sabela.LLM.Tool` | Generic `ToolSpec` (`toolName :: Text`, independent of server `ToolName`). |
| Wire adapters (`src-ai-core`) | `Sabela.LLM.Anthropic`, `Sabela.LLM.Ollama`, `Sabela.LLM.Ollama.Client.Wire` | Dialect-specific HTTP encoding/decoding (including OpenAI `/v1` `tool_call_id` pairing, stringified arguments, and harness-message demotion). |
| Factory (`src-ai-core`) | `Sabela.LLM.Registry` | `buildModelProvider :: Manager -> ProviderSpec -> ModelProvider` — the single dispatch point over `ProviderDialect`. |
| CLI bridge (`src-ai-core`) | `Sabela.LLM.Transcript` | Pure `transcriptToRequest` / `completionToTurn` and `completeTranscript`, allowing `siza chat`'s JSON transcript loop to run on any `ModelProvider`. |
| Runtime config (`src/runtime`) | `Sabela.AI.Store`, `Sabela.State.Config`, `Sabela.State.AIConfig`, `Sabela.State` | Stores `ProviderSpec` + `ModelProvider`, merges updates, and persists `.sabela/config.json`. |
| Web API & UI (`src/web`, `static/`) | `Sabela.Server.Ai`, `Sabela.Server.Ai.Models`, `static/src/index/js/23-chat-modal.js` | Serves `/api/config/ai` (`providers` metadata) and renders the provider/base-URL/model settings modal. |
| CLI (`siza-client`) | `Siza.Cli.Chat`, `Siza.Agent.Chat`, `Siza.Agent.Chat.Verify`, `Siza.Agent.ProviderCheck` | Parses flags, runs generic `ensureProvider` preflight, and drives `Siza.Agent.Loop` via `ModelProvider`. |

## Adding a New Dialect

1. Add a constructor to `ProviderDialect` in `Sabela.LLM.Provider` and fill in
   the total helper functions (`dialectId`, `dialectLabel`, `parseDialect`,
   `defaultBaseUrlFor`, `defaultModelForDialect`, `dialectRequiresApiKey`,
   `dialectSupportsNumCtx`).
2. Implement a `Manager -> ProviderSpec -> ModelProvider` builder (`mpComplete`
   + `mpListModels`) and wire it into `Sabela.LLM.Registry.buildModelProvider`.
3. Add env-var resolution in `Sabela.LLM.Resolve` if needed.

Because `Sabela.Server.Ai.Models`, `23-chat-modal.js`, `Siza.Cli.Chat`, and
`Siza.Agent.ProviderCheck` iterate over `allDialects` / `ModelProvider`, the
web UI modal, `/api/config/ai`, and `siza chat` pick up the new dialect
automatically.
