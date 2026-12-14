// @ts-check
/**
 * The bridge from the blocks' JS classes, written for Blockr.registerBlock()
 * of the Shiny version, to the block modules of js-state blockr.core.
 *
 * A block class keeps its old contract:
 *   new Block(el)        draws the block into el
 *   setState(state, silent)  rebuilds the UI from a state, never submits
 *   getValue()           the state to submit, or null before the first edit
 *   this._callback?.()   called on each edit of the user
 * blockModule() mounts it on the host: it hands the class the block's state,
 * submits what getValue() gives on each edit, and feeds the answers of the
 * class's requests to the methods that took R's custom messages before.
 *
 * Also the helpers of the old blockr-core.js that the classes use:
 * Blockr.reconcileColumn(s) and Blockr.stateKey.
 */
import { follow } from "@blockr/core/binding";
import Blockr from "./legacy-ui.js";

/**
 * R writes every vector of an answer as an array, a vector of length one
 * included. The classes were written against Shiny's messages, which
 * jsonlite wrote with auto_unbox. So a length-one array of a scalar becomes
 * the scalar, read from the outside in, as auto_unbox wrote it: a list of
 * one string stays an array of that string.
 * @param {unknown} x
 * @returns {unknown}
 */
export function unbox(x) {
  if (Array.isArray(x)) {
    if (x.length === 1 && (x[0] === null || typeof x[0] !== "object")) return x[0];
    return x.map(unbox);
  }
  if (x && typeof x === "object") {
    return Object.fromEntries(Object.entries(x).map(([k, v]) => [k, unbox(v)]));
  }
  return x;
}

/**
 * @typedef {Object} BlockSpec
 * @property {string} name Kebab-case block name, which the old CSS keys on
 *   as the class `<name>-block-container`.
 * @property {new (el: HTMLElement) => any} Block The block's JS class.
 * @property {Record<string, (block: any, answer: any, redraw: () => void) => void>} [requests]
 *   For each request that the module follows, what to do with its answer,
 *   as the old message handlers did with a message. redraw() hands the class
 *   the state again, for a class whose setState() reads the answer.
 */

/**
 * @param {BlockSpec} spec
 * @returns {import("@blockr/core").BlockModule<Record<string, unknown>>}
 */
export function blockModule({ name, Block, requests = {} }) {
  return {
    render({ el, host }) {
      const outer = document.createElement("div");
      outer.className = "block-container";
      const inner = document.createElement("div");
      inner.className = `${name}-block-container`;
      outer.appendChild(inner);
      el.replaceChildren(outer);

      const block = new Block(inner);

      // The key of the state the class shows, so that the echo of its own
      // submit does not rebuild it under the user's hands.
      /** @type {string | undefined} */
      let shown;

      const show = () => {
        const state = host.state();
        const key = Blockr.stateKey(state);
        if (key === shown) return;
        shown = key;
        // Silent: a class that would answer a state with its own reading of
        // it submits nothing, since a module submits only on a user's edit.
        block.setState(state, true);
      };

      // A class asks R on demand, as the filter block asks for the values of
      // a column, through block.request().
      block.request = (/** @type {string} */ req, /** @type {Record<string, unknown>} */ args = {}) =>
        host.request(req, args).then(unbox);

      block._callback = () => {
        const value = block.getValue();
        if (!value) return;
        const state = host.state();
        /** @type {Record<string, unknown>} */
        const change = {};
        let changed = false;
        for (const [k, v] of Object.entries(value)) {
          // null is how the classes say "not set".
          const next = v === null ? undefined : v;
          if (Blockr.stateKey(next) !== Blockr.stateKey(state[k])) changed = true;
          change[k] = next;
        }
        if (!changed) return;
        const next = { ...state, ...change };
        for (const k of Object.keys(change)) if (change[k] === undefined) delete next[k];
        shown = Blockr.stateKey(next);
        host.submit(change).catch(() => {
          // Refused: show the state the host holds.
          shown = undefined;
          show();
        });
      };

      const redraw = () => {
        shown = undefined;
        show();
      };

      show();
      const off = host.on("state", show);

      const follows = Object.entries(requests).map(([req, handle]) =>
        follow(host, req, { answer: (answer) => handle(block, unbox(answer), redraw) })
      );

      return () => {
        off();
        for (const f of follows) f.release();
        block._callback = null;
        block.destroy?.();
      };
    },
  };
}

/**
 * Point a column picker at a new option list without losing a deliberate
 * pick. A pinned column (restored or picked by the user) survives a list
 * that does not offer it; an unpinned one, the select's own pick of option
 * 0, follows the list. Returns the column the owner holds from here on.
 * @param {any} select
 * @param {Array<any>} options
 * @param {string} column
 * @param {boolean} pinned
 * @returns {string}
 */
Blockr.reconcileColumn = (select, options, column, pinned) => {
  const offered = (options || []).map((o) => (o && typeof o === "object" ? o.value : o));
  if (pinned && column && offered.indexOf(column) < 0) {
    select.updateOptions(options, column);
    return column;
  }
  select.setOptions(options, column || null);
  return select.getValue() || "";
};

/**
 * The same for a multi column picker, where everything picked is pinned.
 * @param {any} select
 * @param {Array<any>} options
 * @param {string[]} columns
 * @returns {string[]}
 */
Blockr.reconcileColumns = (select, options, columns) => {
  const cols = (columns || []).slice();
  select.updateOptions(options, cols);
  return cols;
};

/**
 * A comparable key for a state, insensitive to key order and to the
 * difference between a scalar and an array of it.
 * @param {unknown} state
 * @returns {string}
 */
Blockr.stateKey = (state) =>
  JSON.stringify(state ?? null, (_key, value) => {
    if (Array.isArray(value)) return value.length === 1 ? value[0] : value;
    return value && typeof value === "object"
      ? Object.keys(value)
          .sort()
          .reduce((sorted, k) => {
            sorted[k] = value[k];
            return sorted;
          }, /** @type {Record<string, unknown>} */ ({}))
      : value;
  });

export default Blockr;
