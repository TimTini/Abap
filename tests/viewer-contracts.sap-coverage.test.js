"use strict";

const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  assert,
  findTemplateCellByText,
  getDeclOverrideStorageKeyFromRuntime,
  getTemplateTableRows,
  openTemplateCellDescriptionTab,
  renderFixture,
  saveTemplateCellDescription,
  waitForViewerUi
} = require("./helpers/viewer-contract-test-helpers");

defineFocusedTest(test, "Viewer renders SAP READ TABLE, grouped LOOP and SELECT additions", ["sap-viewer-coverage"], async () => {
  const source = [
    "DATA lt_rows TYPE STANDARD TABLE OF string WITH EMPTY KEY.",
    "DATA lv_package TYPE i.",
    "DATA lv_carrier TYPE string.",
    "DATA lv_skip TYPE string. \"Skip marker",
    "SELECT * INTO TABLE lt_rows PACKAGE SIZE lv_package FROM sflight.",
    "ENDSELECT.",
    "SELECT SINGLE carrid INTO lv_carrier FROM scarr.",
    "SELECT DISTINCT carrid INTO TABLE lt_rows FROM scarr.",
    "READ TABLE lt_rows ASSIGNING FIELD-SYMBOL(<line>) WHERE table_line <> lv_skip AND table_line IS NOT INITIAL.",
    "LOOP AT lt_rows INTO DATA(row) GROUP BY ( key = row+0(1) size = GROUP SIZE index = GROUP INDEX ) ASCENDING INTO DATA(group).",
    "  LOOP AT GROUP group INTO DATA(member) WHERE table_line <> lv_skip.",
    "    WRITE member.",
    "  ENDLOOP.",
    "ENDLOOP.",
    "CONCATENATE lv_carrier lv_skip INTO lv_carrier SEPARATED BY ' -> '.",
    "CONCATENATE LINES OF lt_rows INTO lv_carrier SEPARATED BY space."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const objects = state.data.objects;
  const read = objects.find((object) => object.objectType === "READ_TABLE");
  const selects = objects.filter((object) => object.objectType === "SELECT");
  const packageSelect = selects.find((object) => /PACKAGE SIZE/i.test(object.raw));
  const concatenates = objects.filter((object) => object.objectType === "CONCATENATE");
  const groupedLoop = objects.find((object) => object.objectType === "LOOP_AT_ITAB" && /GROUP BY/i.test(object.raw));
  const memberLoop = groupedLoop && groupedLoop.children.find((object) => /LOOP AT GROUP/i.test(object.raw));

  assert(read, "Expected the parser result to contain READ TABLE.");
  assert.equal(concatenates.length, 2);
  assert.deepEqual(concatenates[0].extras.concatenate.sources.map((entry) => entry.value), ["lv_carrier", "lv_skip"]);
  assert.equal(concatenates[0].extras.concatenate.targetDecl.name, "lv_carrier");
  assert.equal(concatenates[1].extras.concatenate.variant, "linesOf");
  assert.equal(concatenates[1].extras.concatenate.linesOfDecl.name, "lt_rows");
  assert.equal(read.extras.readTable.whereConditions.length, 2);
  assert.equal(selects.length, 3);
  assert.deepEqual(selects.map((object) => object.values.fields.value), ["*", "carrid", "carrid"]);
  assert(packageSelect, "Expected the parser result to contain the classic PACKAGE SIZE query.");
  assert.equal(packageSelect.values.packageSize.value, "lv_package");
  assert(groupedLoop, "Expected the parser result to contain the group loop.");
  assert.equal(groupedLoop.extras.loopAtItab.groupByRaw, "( key = row+0(1) size = GROUP SIZE index = GROUP INDEX ) ASCENDING");
  assert(memberLoop, "Expected LOOP AT GROUP to remain nested under its group loop.");
  assert.equal(memberLoop.extras.loopAtItab.group, "group");

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);
  const readTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  const selectTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="SELECT"]'));
  const loopTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="LOOP_AT_ITAB"]'));
  const groupTable = loopTables.find((table) => getTemplateTableRows(table).some((row) => row.join(" ").includes("GROUP BY")));
  const memberTable = loopTables.find((table) => table !== groupTable);
  assert(readTable, "Expected the Viewer to render a READ TABLE Template.");
  assert.equal(selectTables.length, 3, "Expected the Viewer to render all three SELECT variants.");
  assert(groupTable, "Expected the Viewer to render a grouped LOOP Template.");
  assert(memberTable, "Expected the Viewer to render a nested LOOP AT GROUP Template.");

  const readRows = getTemplateTableRows(readTable);
  const packageCells = getTemplateTableRows(selectTables[0]).flat().filter((cell) => cell.includes("lv_package"));
  const groupRows = getTemplateTableRows(groupTable);
  const memberRows = getTemplateTableRows(memberTable);
  assert(readRows.some((row) => row.includes("WHERE")), "Expected READ TABLE's WHERE section in Template.");
  assert(readRows.some((row) => row.includes("table_line") && row.includes("Skip marker")), "Expected editable WHERE operands in Template.");
  assert.equal(packageCells.length, 1, "Expected PACKAGE SIZE's operand to render once, without leaking into SELECT fields.");
  assert(groupRows.some((row) => row.includes("GROUP BY") && row.join(" ").includes("GROUP SIZE")), "Expected group-key syntax in Template.");
  assert(memberRows.some((row) => row.join(" ").includes("LOOP AT GROUP")), "Expected the nested loop's LOOP AT GROUP addition in Template.");
  assert(memberRows.some((row) => row.includes("group")), "Expected the group-result target in the nested loop Template.");
  assert(memberRows.some((row) => row.includes("WHERE")), "Expected the nested member filter clause in Template.");
  assert(memberRows.some((row) => row.join(" ").includes("Skip marker")), "Expected the nested member filter operand in Template.");

  els.templatePreviewOutput.scrollTop = els.templatePreviewOutput.scrollHeight - els.templatePreviewOutput.clientHeight;
  els.templatePreviewOutput.dispatchEvent(new window.Event("scroll"));
  await waitForViewerUi(window);
  const concatenateTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="CONCATENATE"]'));
  assert.equal(concatenateTables.length, 2, "Expected the Viewer to render both CONCATENATE variants.");
  const concatenateRows = getTemplateTableRows(concatenateTables[0]);
  const concatenateLinesRows = getTemplateTableRows(concatenateTables[1]);
  assert(concatenateRows.some((row) => row[0] === "Source" && row[1] === "lv_carrier"), "Expected CONCATENATE source operands to render as editable rows.");
  assert.equal(concatenateRows.filter((row) => row[0] === "Source").length, 2, "Expected both CONCATENATE sources to render separately.");
  assert(concatenateRows.some((row) => row[0] === "Source" && row[1] === "Skip marker"), "Expected source declaration descriptions to resolve in Template.");
  assert(concatenateRows.some((row) => row[0] === "Target" && row[1] === "lv_carrier"), "Expected CONCATENATE target to render in Template.");
  assert(concatenateRows.some((row) => row[0] === "Separator" && row[1] === "' -> '"), "Expected CONCATENATE separator to render in Template.");
  assert(concatenateLinesRows.some((row) => row[0] === "LINES OF" && row[1] === "lt_rows"), "Expected CONCATENATE LINES OF operand to render once.");
  assert.equal(concatenateLinesRows.filter((row) => row[0] === "LINES OF").length, 1, "Expected CONCATENATE LINES OF not to duplicate its table operand.");
  assert(concatenateLinesRows.some((row) => row[0] === "Target" && row[1] === "lv_carrier"), "Expected CONCATENATE LINES OF target to render in Template.");
  const sourceCell = findTemplateCellByText(concatenateTables[0], "lv_carrier");
  assert(sourceCell && sourceCell.classList.contains("template-preview-editable"), "Expected CONCATENATE source declaration to remain editable in Template.");

  const declaration = read.extras.readTable.whereConditions[0].rightOperandDecl;
  assert.equal(declaration.name, "lv_skip");
  const overrideKey = getDeclOverrideStorageKeyFromRuntime(window, declaration);
  assert(overrideKey, "Expected the WHERE operand to have a stable declaration override key.");
  const cell = findTemplateCellByText(readTable, "Skip marker");
  assert(cell, "Expected the WHERE operand description to be editable from Template.");
  const modal = await openTemplateCellDescriptionTab(window, cell);
  await saveTemplateCellDescription(window, modal, "Skip token");
  assert.equal(state.descOverrides[overrideKey], "Skip token");
  const updatedReadTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  assert(findTemplateCellByText(updatedReadTable, "Skip token"), "Expected saving a WHERE operand description to refresh Template.");

  const refreshedCell = findTemplateCellByText(updatedReadTable, "Skip token");
  const clearModal = await openTemplateCellDescriptionTab(window, refreshedCell);
  await saveTemplateCellDescription(window, clearModal, "");
  assert.equal(Object.hasOwn(state.descOverrides, overrideKey), false);
  const clearedReadTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  assert(findTemplateCellByText(clearedReadTable, "Skip marker"), "Expected clearing the override to restore the source description.");
});

defineFocusedTest(test, "Excel rows preserve LOOP bindings, dynamic filters and table additions", ["sap-viewer-coverage"], async () => {
  const dom = await renderFixture([
    "LOOP AT itab INTO wa FROM 1 TO 5 STEP 2 WHERE (cond).",
    "ENDLOOP.",
    "LOOP AT itab INTO wa GROUP BY wa-key DESCENDING WITHOUT MEMBERS INTO DATA(grp).",
    "ENDLOOP.",
    "APPEND ls_row TO lt_rows SORTED BY carrid.",
    "SELECT carrid, connid, COUNT( * ) AS total FROM sflight GROUP BY carrid, connid HAVING COUNT( * ) > 1 INTO TABLE @lt_rows."
  ].join("\n"));
  try {
    const tables = dom.window.document.querySelectorAll(".template-preview-table");
    const [range, group, append, select] = Array.from(tables, getTemplateTableRows);
    assert.deepEqual(range, [["LOOP AT", "itab"], ["INTO", "wa"], ["FROM", "1"], ["TO", "5"], ["STEP", "2"], ["WHERE", "(cond)"]]);
    assert.deepEqual(group, [["LOOP AT", "itab"], ["INTO", "wa"], ["GROUP BY", "wa-key DESCENDING WITHOUT MEMBERS"], ["INTO", "grp"]]);
    assert.deepEqual(append.find(row => row[0] === "SORTED BY"), ["SORTED BY", "carrid"]);
    assert.deepEqual(select.find(row => row[0] === "GROUP BY"), ["GROUP BY", "carrid, connid"]);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Excel rows preserve EML headers, modes and complete operands", ["sap-viewer-coverage"], async () => {
  const dom = await renderFixture([
    "READ ENTITIES OF zroot IN LOCAL MODE ENTITY calc ALL FIELDS WITH CORRESPONDING #( keys ) RESULT DATA(rows).",
    "MODIFY ENTITY IN LOCAL MODE zroot DELETE FROM CORRESPONDING #( rows )."
  ].join("\n"));
  try {
    const tables = dom.window.document.querySelectorAll(".template-preview-table");
    assert.deepEqual(Array.from(tables, t => t.dataset.objectType), ["READ_ENTITIES", "MODIFY_ENTITY"]);
    const [read, modify] = Array.from(tables, getTemplateTableRows);
    assert.equal(read.flat().join(" "), "READ ENTITIES OF zroot IN LOCAL MODE ENTITY calc ALL FIELDS WITH CORRESPONDING #( keys ) RESULT DATA(rows)");
    assert.equal(modify.flat().join(" "), "MODIFY ENTITY IN LOCAL MODE zroot DELETE FROM CORRESPONDING #( rows )");
  } finally {
    dom.window.close();
  }
});
