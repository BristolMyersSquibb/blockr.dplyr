// @ts-check
/**
 * The UI of the select block, drawn with the vanilla widgets of main
 * blockr.ui (legacy-ui.js): a reorderable multi-select of columns and two
 * checkboxes. Each widget is tied to its state arg by core's bind(), which
 * submits what the user picks and redraws the widget on a change it did not
 * make, such as undo or the assistant.
 */
import { bind, follow } from "@blockr/core/binding";
import Blockr from "./block-module.js";

export const api = 1;

/** @type {import("@blockr/core").BlockModule<{ columns: string[]; exclude: boolean; distinct: boolean }>} */
export default {
  render({ el, host }) {
    const card = document.createElement("div");
    card.className = "sb-card";
    const pickerWrap = document.createElement("div");
    pickerWrap.className = "sb-picker-wrap";
    card.appendChild(pickerWrap);
    el.replaceChildren(card);

    // The columns the input offers, from the request `columns`, and the ones
    // the state picks, which the select shows even before the offer arrives.
    /** @type {Array<{ value: string, label: string }>} */
    let options = [];
    /** @type {string[]} */
    let shown = [];

    const select = Blockr.Select.multi(pickerWrap, {
      bordered: true,
      options,
      selected: [],
      placeholder: "Select columns…",
      reorderable: true,
      onChange: (/** @type {string[]} */ picked) => {
        shown = picked.slice();
        void columns.commit(shown);
      },
    });

    const columns = bind(host, "columns", (value) => {
      shown = Array.isArray(value) ? value.map(String) : [];
      Blockr.reconcileColumns(select, options, shown);
    });

    const optionBar = document.createElement("div");
    optionBar.className = "blockr-checkbox-row sb-options";
    card.appendChild(optionBar);

    /** @param {"exclude" | "distinct"} key @param {string} label */
    const checkbox = (key, label) => {
      /** @type {import("@blockr/core/binding").Binding | undefined} */
      let binding;
      const box = Blockr.checkbox(label, false, (/** @type {boolean} */ checked) => {
        void binding?.commit(checked);
      });
      binding = bind(host, key, (value) => box.set(value === true));
      optionBar.appendChild(box.el);
      return binding;
    };
    const exclude = checkbox("exclude", "Exclude selected");
    const distinct = checkbox("distinct", "Distinct rows");

    const offer = follow(host, "columns", {
      answer(answer) {
        options = Array.isArray(answer)
          ? answer.map((/** @type {any} */ col) => ({ value: String(col.name), label: String(col.label ?? "") }))
          : [];
        Blockr.reconcileColumns(select, options, shown);
      },
    });

    return () => {
      offer.release();
      for (const b of [columns, exclude, distinct]) b.release();
      select.destroy?.();
    };
  },
};
