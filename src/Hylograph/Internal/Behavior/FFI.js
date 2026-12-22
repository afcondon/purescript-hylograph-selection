// FFI for behaviours: zoom, the simulation registry, scrolling.
// No D3: native DOM and Pointer Events.
import {
  registerSimulationForPointer_,
  unregisterSimulationForPointer_
} from "../Hylograph.HATS.Drag/foreign.js";
import {
  attachZoomNative_,
  attachZoomWithTransformNative_,
  attachZoomWithCallbackNative_
} from "../Hylograph.Interaction.Zoom/foreign.js";

/**
 * Register a simulation by ID
 * @param {string} simId - Unique identifier for the simulation
 * @param {Function} reheatFn - PureScript Effect Unit function to reheat the simulation
 */
export function registerSimulation_(simId) {
  return reheatFn => () => {
    // Delegate to Pointer module's registry
    registerSimulationForPointer_(simId)(reheatFn)();
  };
}

/**
 * Unregister a simulation by ID
 * @param {string} simId - The simulation ID to remove
 */
export function unregisterSimulation_(simId) {
  return () => {
    // Delegate to Pointer module's registry
    unregisterSimulationForPointer_(simId)();
  };
}

/**
 * Attach zoom behavior to an element
 * DELEGATES to native Pointer Events implementation
 * @param {Element} element - The DOM element to attach zoom to (typically SVG)
 * @param {number} scaleMin - Minimum zoom scale
 * @param {number} scaleMax - Maximum zoom scale
 * @param {string} targetSelector - CSS selector for the element to transform
 * @returns {Element} The element (for chaining)
 */
export function attachZoom_(element) {
  return scaleMin => scaleMax => targetSelector => () => {
    // Delegate to native zoom implementation
    attachZoomNative_(element)(scaleMin)(scaleMax)(targetSelector)();
    return element;
  };
}

/**
 * Get the current zoom transform from an element
 * Returns {k, x, y} or identity transform if none set
 * Compatible with both native zoom and D3 zoom (both store __zoom property)
 * @param {Element} element - The DOM element with zoom behavior
 * @returns {{k: number, x: number, y: number}} The zoom transform
 */
export function getZoomTransform_(element) {
  return () => {
    // Native zoom stores transform on element.__zoom (same as D3 convention)
    const t = element.__zoom;
    if (t && typeof t.k === 'number') {
      return { k: t.k, x: t.x, y: t.y };
    }
    // Return identity if no transform exists
    return { k: 1, x: 0, y: 0 };
  };
}

/**
 * Attach zoom behavior and restore a previous transform
 * DELEGATES to native Pointer Events implementation
 * @param {Element} element - The DOM element to attach zoom to
 * @param {number} scaleMin - Minimum zoom scale
 * @param {number} scaleMax - Maximum zoom scale
 * @param {string} targetSelector - CSS selector for the element to transform
 * @param {{k: number, x: number, y: number}} transform - Transform to restore
 * @returns {Element} The element (for chaining)
 */
export function attachZoomWithTransform_(element) {
  return scaleMin => scaleMax => targetSelector => transform => () => {
    // Delegate to native zoom implementation
    attachZoomWithTransformNative_(element)(scaleMin)(scaleMax)(targetSelector)(transform)();
    return element;
  };
}

/**
 * Attach zoom behavior with callback on zoom events
 * DELEGATES to native Pointer Events implementation
 * Like attachZoomWithTransform_ but also calls a callback with the current transform
 * @param {Element} element - The DOM element to attach zoom to
 * @param {number} scaleMin - Minimum zoom scale
 * @param {number} scaleMax - Maximum zoom scale
 * @param {string} targetSelector - CSS selector for the element to transform
 * @param {{k: number, x: number, y: number}} initialTransform - Transform to restore
 * @param {Function} onZoom - PureScript (ZoomTransform -> Effect Unit) callback
 * @returns {Element} The element (for chaining)
 */
export function attachZoomWithCallback_(element) {
  return scaleMin => scaleMax => targetSelector => initialTransform => onZoom => () => {
    // Delegate to native zoom implementation
    attachZoomWithCallbackNative_(element)(scaleMin)(scaleMax)(targetSelector)(initialTransform)(onZoom)();
    return element;
  };
}

/**
 * Scroll to an element by ID with configurable behavior
 * @param {string} elementId - The ID of the element to scroll to
 * @param {string} behavior - Scroll behavior: "smooth", "instant", or "auto"
 * @param {string} block - Vertical alignment: "start", "center", "end", or "nearest"
 * @returns {Effect Unit}
 */
export function scrollToElementById_(elementId) {
  return behavior => block => () => {
    const el = document.getElementById(elementId);
    if (el) {
      el.scrollIntoView({ behavior, block });
    }
  };
}

