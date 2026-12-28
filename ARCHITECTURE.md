# Sabela Architecture: A 10-Minute Guided Tour

Sabela is a reactive notebook for Haskell. This guide is written so an engineer
with **~1 month of Haskell experience** (and ~2 years of general programming)
can navigate the repository in 10 minutes and understand *why* every file lives
where it does.

---

## 1. The 5-Layer Directory Map

Cabal internal sub-libraries (`sabela.cabal`) enforce a strict **one-way**
dependency graph. Lower layers **cannot** import upper layers—GHC refuses to
compile any violation.

```text
sabela/
├── src-contract/        # (sabela-contract) Pure wire DTOs, Model ADTs, AST parser, & Viz algebra
│   └── Sabela/Api/Viz/  #   Spec, Role, Default, Filter, Join, Advice (shared with siza)
├── src-ai-core/         # (sabela-ai-core)  Generic ModelProvider/ProviderSpec LLM clients & AI wire types
├── src/
│   ├── core/            # (sabela-core)     Pure Functional Core: Command, DAG, reactivity, history, errors (ZERO IO)
│   ├── runtime/         # (sabela-runtime)  Imperative Shell: KernelSlot STM, GHCi/Python sessions, cache, state
│   ├── ai/              # (sabela-ai)       Isolated AI & siza capabilities (never imported by core/runtime)
│   └── web/             # (sabela)          Handle-pattern Servant NamedRoutes, MDN CORS/CSP security, static embeds
├── app/Main.hs          # Process entry point: parses CLI flags, wires ServerEnv, starts Warp
├── static/src/index/js/ # Zero-build Elm Architecture (TEA): model/, update/, view/, runtime/
├── static/src/widgets/  # Stateless two-tier iframe widgets (grid, scatter, inputs) via postMessage
├── sabela-notebook/     # Support library imported by user notebooks (charts, FRP, pictures)
├── siza-client/         # Standalone CLI/MCP client talking to Sabela over /api/ai/*
├── test/Test/           # Mirrored HSpec + QuickCheck AAA suites: Core/, Viz/, Runtime/, Web/, AI/
└── tools/               # Zero-dependency Node (node:test) AAA suites & static CI stewards
```

**Start reading in `src/core/Sabela/Core/Command.hs`.** `src/core/` has 19
small, pure Haskell2010 files containing the entire reactive notebook engine
without a single `MVar`, subprocess, or HTTP route.

---

## 2. The Four Functional Design Patterns Used Here

1. **Functional Core, Imperative Shell** (`src/core/` → `src/runtime/`):
   Domain logic (`Sabela.Core.Command.stepNotebook`, `Sabela.Reactivity`,
   `Sabela.Topo`, `Sabela.History`, and `Sabela.Api.Viz.*`) lives in pure
   functions over algebraic data types. Side effects (`GHCi` subprocesses,
   atomic `TVar KernelRuntime` in `Sabela.State.KernelSlot`, disk I/O, SSE
   broadcasts) live in thin `IO` wrappers.
2. **The Handle Pattern** (`src/runtime/`, `src-ai-core/`, & `src/web/Sabela/Web/Env.hs`):
   Subsystems expose narrow records of functions (`SessionBackend`,
   `ReactiveNotebook`, `ModelProvider`, and `ServerEnv`'s 8 service handles)
   rather than deep monad-transformer stacks. Tests swap in fake records with
   zero mocking frameworks. See [docs/llm-providers.md](docs/llm-providers.md)
   for the unified LLM provider interface shared by the web UI and `siza chat`.
3. **Record-Based Web Routing & Security Middleware** (`src/web/Sabela/Web/`):
   Servant routes use `NamedRoutes` records matched by field name
   (`Routes/Types.hs` + `Routes.hs`, zero positional `:<|>` chains). WAI
   middlewares compose left-to-right (`securityMiddleware . aiAuthMiddleware .
   limitRequestBody`), enforcing MDN CORS, Fetch Metadata, SHA-256 hash-locked
   CSP (no `'unsafe-inline'` scripts), and defense-in-depth headers.
4. **The Elm Architecture (TEA) in Zero-Build JS** (`static/src/index/js/`):
   - `model/` & `update/`: pure tagged-union `panelModel` (`'idle' | 'design' |
     'join' | 'reuse'`) and `widgetUi` reducers (`(state, msg) -> { state, cmds }`,
     tested under `deepFreeze` with zero DOM/network globals).
   - `view/reconcile-cells.js`: keyed $O(1)$-per-untouched-cell DOM reconciler
     preserving live CodeMirror editors and `<iframe srcdoc>` outputs across
     sibling edits.
   - `runtime/`: central `store.js`, delegated `actions-delegate.js` (zero
     inline `onclick=`), and origin-validated `postMessage` two-tier widget
     hydration (`widgetReady` → `widgetHydrate`, `widgetUiCommit`).

---

## 3. Trace One Action End-to-End: "Edit Cell 1"

1. **Browser:** User edits Cell 1 → `PUT /api/cell/1` (or batched dirty drafts
   in one `POST /api/run-all`).
2. **Web layer:** `securityMiddleware` validates same-origin `Origin` &
   `Sec-Fetch-Site`; `Sabela.Web.Routes` dispatches `nsUpdateCell` on
   `ServerEnv` to `updateCellH`.
3. **Pure core:** `Sabela.Core.Command.stepNotebook` updates the notebook and
   returns `[RuntimeEffect]`; `Sabela.Reactivity.computeExecutionPlan` parses
   cells (`ghc-lib-parser`) and topologically orders dependents (`Sabela.Topo`).
4. **Imperative runtime:** `Sabela.Handlers` interprets `[RuntimeEffect]`,
   executing planned cells in GHCi and pushing `EvCellResult`, lightweight
   `EvNotebookSpine`, and `EvKernelSnapshot` events over SSE (`/api/events`).
5. **Browser update:** `04-sse.js` merges `EvNotebookSpine` preserving live
   outputs, `reconcileNotebookCells` patches only changed cells in place
   (zero iframe reloads), and `22-widget-bridge.js` re-hydrates committed
   widget presentation state after any re-render.

---

## 4. "1-Month Haskell" Coding Rules

- **Boring Haskell2010:** Prefer standard records, sum types (`data`),
  `Maybe`/`Either`, `case`, and explicit type signatures over type-level
  gymnastics, exotic extensions, or point-free puzzles.
- **Make illegal states unrepresentable:** Use sum types (`Cold | Building |
  Alive`, `ProseContent | CodeContent`, `'idle' | 'design' | 'join' | 'reuse'`)
  instead of parallel booleans or coupled `IORef`s.
- **Module size ≤ 300 lines** (`scripts/check-module-size.sh`), **top-level
  comments ≤ 3 lines** (`scripts/check-comments.sh`), and **zero warnings**
  under `-Wall`.

---

## 5. Testing Standard: Arrange–Act–Assert (AAA)

All new and mirrored tests (`test/Test/{Core,Viz,Runtime,Web,AI}/` and
`tools/*-test.mjs` using built-in `node:test`) follow
[Arrange–Act–Assert](https://automationpanda.com/2020/07/07/arrange-act-assert-a-pattern-for-writing-good-tests/):

- **Three blank-line-separated paragraphs** per `it` block: Arrange (inputs &
  fixtures), Act (one target call), Assert (expected outcome).
- **One behavior per test:** Split `Assert → Act → Assert` ping-pong sequences
  into separate `it` blocks with named Arrange helpers.
- **Zero `threadDelay` in pure `Core` and `Viz` tests:** Pure transitions and
  QuickCheck properties run in milliseconds.

---

## 6. Automated CI Stewards

Every architectural, performance, security, and testing rule has an automated
steward in `./scripts/presubmit.sh` and `.github/workflows/haskell-ci.yml`:

- **Layer, web & network-budget steward:** Cabal internal sub-libraries +
  `tools/check-architecture.mjs` (DAG isolation, zero `:<|>`, zero SSE
  `GET /api/kernel` storms, zero polling loops, zero wildcard CORS).
- **Frontend TEA & CSP steward:** `tools/check-frontend-arch.mjs` (pure
  `model/` & `update/`, zero top-level mutable state outside `runtime/`, zero
  `#notebook` `innerHTML` wipes, zero inline `on*=` attributes, origin-checked
  `isTrustedMessage` bridge).
- **AAA test steward:** `tools/check-aaa-tests.mjs` (zero `threadDelay` in
  `Core`/`Viz`, no `Assert → Act` ping-pong in mirrored suites, `node:test` +
  `node:assert/strict` required in all `tools/*-test.mjs`).
- **Domain, property, security & browser stewards:** `cabal test`, `make
  frontend-test` (`panel-update`, `reconcile-cells`, `grid-model`, `visualize`,
  `notebook-visibility`), and `make webdriver` (`sabela-webdriver`).
- **Code & style hygiene:** `fourmolu`, `hlint` (`.hlint.yaml`),
  `scripts/check-module-size.sh`, `scripts/check-comments.sh`, `prettier`, and
  `tools/build-frontend.mjs --check`.
