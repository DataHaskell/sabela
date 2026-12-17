// ── TEA Model: Visualize right-panel tagged union ──────────────────
// Collapses the three historically independent globals (`designer`, `joinForm`,
// `reuseForm`) into one discriminated union keyed by `mode`:
//   'idle' | 'design' | 'join' | 'reuse'
// Making overlapping form states (e.g. join + reuse open together) unrepresentable.

function initialDesignState() {
  return {
    cellId: null,
    afterId: null,
    spec: null,
    source: null,
    armed: null,
    timer: null,
    blocked: false,
    ownership: null,
    message: '',
    sources: [],
    columns: [],
    pickingSource: false,
    note: null,
    auto: [],
    markAsked: null,
    asked: false,
    awaiting: null,
    filterEdit: null,
    typeChange: null,
    typeNote: '',
    cameFrom: null,
  };
}

function initialPanelModel() {
  return {
    mode: 'idle',
    design: initialDesignState(),
    join: null,
    reuse: null,
  };
}

function makeJoinState(left, right, how) {
  return {
    left: left || '',
    right: right || '',
    how: how || 'innerJoin',
    keys: [],
    cols: {},
    error: '',
    name: '',
    nameEdited: false,
    keysEdited: false,
    estimate: null,
  };
}
