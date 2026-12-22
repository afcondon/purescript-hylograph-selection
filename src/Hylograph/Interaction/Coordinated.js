// The triggers of coordinated interaction, as PureScript's constructors
// cannot be made from JavaScript without them.

// =============================================================================
// Trigger Constructors (for use from JavaScript)
// =============================================================================

// These create PureScript-compatible trigger objects

function hoverTrigger(id) {
  // HoverTrigger String
  return { tag: 'HoverTrigger', value0: id };
}

function brushTrigger(box) {
  // BrushTrigger BoundingBox
  return { tag: 'BrushTrigger', value0: box };
}

function selectionTrigger(ids) {
  // SelectionTrigger (Set String)
  // Note: PureScript Set is different from JS Set, handle conversion
  return { tag: 'SelectionTrigger', value0: ids };
}

function focusTrigger(maybeId) {
  // FocusTrigger (Maybe String)
  return { tag: 'FocusTrigger', value0: maybeId };
}

function clearTrigger() {
  return { tag: 'ClearTrigger' };
}

/**
 * Create a HoverTrigger
 */
export function mkHoverTrigger_(id) {
  return hoverTrigger(id);
}

/**
 * Create a BrushTrigger
 */
export function mkBrushTrigger_(box) {
  return brushTrigger(box);
}

/**
 * Create a ClearTrigger
 */
export function mkClearTrigger_() {
  return clearTrigger();
}

/**
 * Create a FocusTrigger
 */
export function mkFocusTrigger_(maybeId) {
  return focusTrigger(maybeId);
}
