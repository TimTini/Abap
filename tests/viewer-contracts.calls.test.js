"use strict";

const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  assert,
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
