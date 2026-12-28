// ── TEA Model: Mobile interaction state ──────────────────────────
// Pure data model for mobile reading/editing states, focused cell editor,
// Haskell soft-wrapping preference, and the cell insertion bottom sheet.

function initialMobileModel(isPublicOrWasm) {
  return {
    mode: isPublicOrWasm ? 'reading' : 'editing',
    focusedCellId: null,
    softWrap: true,
    insertSheetAfterId: null,
    wasmSheetOpen: false,
  };
}
