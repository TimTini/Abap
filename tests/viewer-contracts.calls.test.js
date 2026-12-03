"use strict";

const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  assert,
  findVisibleTemplateEditModal,
  getTemplateTableRows,
  renderFixture,
  waitForViewerUi
} = require("./helpers/viewer-contract-test-helpers");

defineFocusedTest(test, "Viewer keeps expression-style CALL METHOD tables non-empty", ["call-method-template"], async () => {
  const dom = await renderFixture([
    "DATA lv_text TYPE string.",
    "cl_demo_output=>display( ).",
    "cl_demo_output=>display( lv_text )."
  ].join("\n"));
  try {
    const { window } = dom;
    window.AbapViewerRuntime.els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);
    const tables = Array.from(window.AbapViewerRuntime.els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="CALL_METHOD"]'));
    assert.equal(tables.length, 2);
    assert.deepEqual(getTemplateTableRows(tables[0]), [["CALL METHOD", "cl_demo_output=>display"]]);
    assert.deepEqual(getTemplateTableRows(tables[1]), [
      ["CALL METHOD", "cl_demo_output=>display"],
      ["Argument", "lv_text"]
    ]);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Viewer renders multiline and chained method expressions", ["call-method-template"], async () => {
  const dom = await renderFixture([
    "m1( ).",
    "NEW cl( )->meth( ).",
    "cl_demo_output=>display(\n  `Hello ` && |{ sy-uname }!|\n)."
  ].join("\n"));
  try {
    const { window } = dom;
    window.AbapViewerRuntime.els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);
    const tables = Array.from(window.AbapViewerRuntime.els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="CALL_METHOD"]'));
    assert.equal(tables.length, 3);
    assert.deepEqual(getTemplateTableRows(tables[0]), [["CALL METHOD", "m1"]]);
    assert.deepEqual(getTemplateTableRows(tables[1]), [["CALL METHOD", "NEW cl( )->meth"]]);
    assert.deepEqual(getTemplateTableRows(tables[2]), [
      ["CALL METHOD", "cl_demo_output=>display"],
      ["Argument", "`Hello ` && |{ Current user name }!|"]
    ]);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "clearing a root field updates its FORM aliases and preserves the parent and sibling", ["call-method-template"], async () => {
  const dom = await renderFixture([
    "DATA: BEGIN OF order_row, price TYPE i, qty TYPE i, END OF order_row.",
    "PERFORM f USING order_row-price order_row-price order_row-qty.",
    "FORM f USING pa pb pc.", "IF pa + pb > pc.", "ENDIF.", "ENDFORM."
  ].join("\n"));
  const { window } = dom;
  try {
    const { els, state } = window.AbapViewerRuntime;
    state.descOverrides["GLOBAL:ORDER_ROW"] = "Order";
    state.descOverrides["GLOBAL:ORDER_ROW-QTY"] = "Units";
    const edit = async () => {
      els.rightTabDescBtn.click();
      await waitForViewerUi(window);
      els.declDescPanel.querySelector('tr[data-decl-name="order_row-price" i] [data-action="edit-description"]').click();
    };
    const check = async (price) => {
      els.rightTabTemplateBtn.click();
      await waitForViewerUi(window);
      const table = els.templatePreviewOutput.querySelector('table[data-object-type="IF"]');
      const cells = getTemplateTableRows(table).flat();
      assert(cells.includes(`Order-${price} + Order-${price}`), cells.join(" | "));
      assert(cells.includes("Order-Units"));
    };
    await edit();
    els.editItemDesc.value = "Amount";
    els.editSaveBtn.click();
    await check("Amount");
    await edit();
    els.editClearBtn.click();
    await check("price");
  } finally {
    window.close();
  }
});

defineFocusedTest(test, "PERFORM slice arguments preserve field candidates and callee scope", ["call-method-template"], async () => {
  const dom = await renderFixture([
    'DATA gv_text TYPE string. "Text', 'DATA off TYPE i. "Offset', 'DATA len TYPE i. "Length',
    'DATA gv_next TYPE string. "Next', "PERFORM f USING gv_text+off(len) gv_next.",
    "FORM f USING slice other.", "WRITE slice.", "ENDFORM."
  ].join("\n"));
  try {
    const { window } = dom;
    const { els } = window.AbapViewerRuntime;
    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);
    const table = type => els.templatePreviewOutput.querySelector(`table[data-object-type="${type}"]`);
    const actual = Array.from(table("PERFORM").querySelectorAll("td")).find(c => c.textContent === "Text+Offset(Length)");
    assert.deepEqual(Array.from(actual.__templateCellMeta.declCandidates, d => d.name), ["gv_text", "off", "len"]);
    assert.deepEqual(getTemplateTableRows(table("WRITE")), [["WRITE", "slice"]]);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Viewer traces compound named CALL METHOD/FUNCTION arguments", ["call-method-template"], async () => {
  const dom = await renderFixture([
    "DATA gv_one TYPE i. \"One",
    "DATA gv_two TYPE i. \"Two",
    "PERFORM outer USING gv_one gv_two.",
    "PERFORM outer USING gv_two gv_one.",
    "FORM outer USING p_left TYPE i p_right TYPE i.",
    "  CALL METHOD lcl=>run EXPORTING iv_value = p_left + p_right.",
    "  CALL FUNCTION 'Z_FORWARD' EXPORTING iv_value = p_left + p_right.",
    "ENDFORM."
  ].join("\n"));
  try {
    const { window } = dom;
    const runtime = window.AbapViewerRuntime;
    runtime.els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);

    const sourceSelect = runtime.els.templatePreviewOutput.querySelector("select.perform-source-select");
    assert(sourceSelect && sourceSelect.options.length === 2, "Expected both PERFORM sources in the FORM template.");
    sourceSelect.value = sourceSelect.options[0].value;
    sourceSelect.dispatchEvent(new window.Event("change", { bubbles: true }));
    await waitForViewerUi(window);

    for (const objectType of ["CALL_METHOD", "CALL_FUNCTION"]) {
      const table = runtime.els.templatePreviewOutput.querySelector(
        `.template-preview-table[data-object-type="${objectType}"]`
      );
      assert.deepEqual(getTemplateTableRows(table), [
        [objectType === "CALL_METHOD" ? "CALL METHOD" : "CALL FUNCTION", objectType === "CALL_METHOD" ? "lcl=>run" : "'Z_FORWARD'"],
        ["EXPORTING", "iv_value = One + Two"]
      ]);

      const cell = Array.from(table.querySelectorAll("td"))
        .find((item) => item.textContent.trim() === "iv_value = One + Two");
      cell.dispatchEvent(new window.MouseEvent("dblclick", { bubbles: true }));
      await waitForViewerUi(window);
      const modal = findVisibleTemplateEditModal(window);
      assert(modal, `Expected ${objectType} argument description editor.`);
      assert.deepEqual(
        Array.from(modal.querySelectorAll("select option"), (option) => option.textContent.trim()),
        ["p_left → gv_one @ GLOBAL", "p_right → gv_two @ GLOBAL"]
      );
      Array.from(modal.querySelectorAll("button"))
        .find((button) => button.textContent.trim() === "Close")
        ?.click();
      await waitForViewerUi(window);
    }
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Viewer keeps legacy C CALL pairs and same-line SQL/macro nodes", ["call-method-template"], async () => {
  const dom = await renderFixture([
    "CALL 'C_SAPGPARAM' ID 'NAME' FIELD name ID 'VALUE' FIELD out.",
    "EXEC SQL. SELECT 'X' FROM db ENDEXEC. WRITE out.",
    "DEFINE foo. WRITE / &1. END-OF-DEFINITION. foo val."
  ].join("\n"));
  try {
    const { window } = dom;
    window.AbapViewerRuntime.els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);
    const tables = Array.from(window.AbapViewerRuntime.els.templatePreviewOutput.querySelectorAll(".template-preview-table"));
    const rowsByType = new Map();
    for (const table of tables) {
      rowsByType.set(`${table.dataset.objectType}:${table.dataset.templateIndex}`, getTemplateTableRows(table));
    }
    assert.deepEqual(rowsByType.get("CALL_C_FUNCTION:0"), [
      ["CALL", "'C_SAPGPARAM'"],
      ["ID", "'NAME'"],
      ["FIELD", "name"],
      ["ID", "'VALUE'"],
      ["FIELD", "out"]
    ]);
    assert.deepEqual(rowsByType.get("EXEC_SQL:1"), [
      ["EXEC SQL", "SELECT 'X' FROM db"],
      ["ENDEXEC"]
    ]);
    assert.ok(rowsByType.has("WRITE:2"));
    assert.deepEqual(rowsByType.get("MACRO_CALL:5"), [["foo", "val"]]);
    assert.equal(window.AbapViewerRuntime.state.data.objects.at(-1).raw, "foo val.");
  } finally {
    dom.window.close();
  }
});
