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

defineFocusedTest(test, "Viewer renders string processing operands in the default Excel Template", ["sap-viewer-coverage"], async () => {
  const source = [
    'DATA lv_text TYPE string. "Text description',
    'DATA lv_left TYPE string. "Left description',
    'DATA lv_right TYPE string. "Right description',
    'DATA lv_offset TYPE i. "Offset description',
    'DATA lv_length TYPE i. "Length description',
    'DATA lv_count TYPE i. "Count description',
    "CONDENSE lv_text NO-GAPS.",
    "SHIFT lv_text BY 2 PLACES LEFT.",
    "TRANSLATE lv_text TO UPPER CASE.",
    "SPLIT lv_text AT ',' INTO lv_left lv_right IN CHARACTER MODE.",
    "FIND FIRST OCCURRENCE OF 'x' IN lv_text MATCH OFFSET lv_offset MATCH LENGTH lv_length.",
    "REPLACE FIRST OCCURRENCE OF 'x' IN lv_text WITH 'y' REPLACEMENT COUNT lv_count."
  ].join("\n");
  const dom = await renderFixture(source);
  try {
    const { window } = dom;
    const { els, state } = window.AbapViewerRuntime;
    assert.deepEqual(
      state.data.objects.map((object) => object.objectType).filter((type) => ["CONDENSE", "SHIFT", "TRANSLATE", "SPLIT", "FIND", "REPLACE"].includes(type)),
      ["CONDENSE", "SHIFT", "TRANSLATE", "SPLIT", "FIND", "REPLACE"]
    );
    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);

    const tables = Array.from(els.templatePreviewOutput.querySelectorAll(".template-preview-table"));
    const rowsByType = new Map(tables.map((table) => [table.dataset.objectType, getTemplateTableRows(table)]));
    assert.deepEqual(rowsByType.get("CONDENSE"), [["Text", "Text description"], ["NO-GAPS", "NO-GAPS"]]);
    assert.deepEqual(rowsByType.get("SHIFT"), [["Text", "Text description"], ["Direction", "LEFT"], ["BY", "2"]]);
    assert.deepEqual(rowsByType.get("TRANSLATE"), [["Text", "Text description"], ["TO", "UPPER CASE"]]);
    assert.deepEqual(rowsByType.get("SPLIT"), [
      ["Source", "Text description"],
      ["AT", "','"],
      ["INTO", "Left description"],
      ["INTO", "Right description"],
      ["MODE", "CHARACTER MODE"]
    ]);
    assert.deepEqual(rowsByType.get("FIND"), [
      ["FIRST OCCURRENCE OF", "'x'"],
      ["IN", "Text description"],
      ["MATCH OFFSET", "Offset description"],
      ["MATCH LENGTH", "Length description"]
    ]);
    assert.deepEqual(rowsByType.get("REPLACE"), [
      ["FIRST OCCURRENCE OF", "'x'"],
      ["IN", "Text description"],
      ["WITH", "'y'"],
      ["REPLACEMENT COUNT", "Count description"]
    ]);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "named operands keep their meaning across optional clauses, repeated targets and JSON import", ["sap-viewer-coverage"], async () => {
  const dom = await renderFixture([
    'DATA lv_text TYPE string. "Original text',
    "FIND 'x' IN lv_text.",
    "FIND ALL OCCURRENCES OF PCRE 'x' IN lv_text MATCH COUNT lv_count.",
    "SPLIT lv_text AT ',' INTO lv_left lv_right."
  ].join("\n"));
  try {
    const runtime = dom.window.AbapViewerRuntime;
    const { state, services } = runtime;
    const config = state.templateConfig;
    config.templates.FIND = { A1: { text: "{operands.source.finalDesc}" }, B1: { text: "{operands.pattern.keyword}" } };
    config.templates.SPLIT = { A1: { text: "{operands.target[1].finalDesc}" } };
    runtime.els.rightTabTemplateBtn.click();
    runtime.api.renderTemplatePreview();
    await waitForViewerUi(dom.window);
    const tables = runtime.els.templatePreviewOutput.querySelectorAll('table[data-object-type="FIND"]');
    assert.equal(tables.length, 2);
    for (const [index, table] of Array.from(tables).entries()) {
      const cell = findTemplateCellByText(table, "Original text");
      assert.equal(cell.__templateCellMeta.sourcePath, "operands.source.finalDesc");
      assert(findTemplateCellByText(table, ["Pattern", "ALL OCCURRENCES OF"][index]));
    }
    const splitTable = runtime.els.templatePreviewOutput.querySelector('table[data-object-type="SPLIT"]');
    assert.equal(findTemplateCellByText(splitTable, "lv_right").__templateCellMeta.sourcePath, "operands.target[1].finalDesc");

    const old = JSON.parse(JSON.stringify(state.data.objects.find(obj => obj.objectType === "SPLIT")));
    old.extras.stringProcessing.rows = Object.values(old.values).flat().map(entry => {
      const row = { entry: { ...entry }, keywordText: entry.keywordText };
      delete entry.keywordText;
      return row;
    });
    const imported = services.output.normalizeParsedJson([old]).objects[0];
    assert.equal(imported.extras.stringProcessing.rows, undefined);
    assert.deepEqual(imported.values.target.map(entry => entry.keywordText), ["INTO", "INTO"]);
    const context = services.template.buildTemplateContextObject(imported, 1);
    assert.equal(Object.hasOwn(context, "rows"), false);
    assert.equal(context.operands.target[1].finalDesc, "lv_right");

    const oldConfig = { version: 1, templates: { FIND: { ranges: { A1: { text: "Label {rows.keyword}: {rows.finalDesc}" } } } } };
    services.runtimeState.mergeMissingDefaultTemplatesInPlace(oldConfig);
    assert.equal(oldConfig.templates.FIND.ranges.A1.text, "Label {operands.*.keyword}: {operands.*.finalDesc}");
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Viewer preserves extended string modes and table operands in Excel rows", ["sap-viewer-coverage"], async () => {
  const source = [
    "SHIFT get_text( lv_left + lv_right ) UP TO lv_marker CIRCULAR IN BYTE MODE.",
    "TRANSLATE get_text( lv_left + lv_right ) USING get_mask( lv_mask ).",
    "SPLIT get_text( lv_left + lv_right ) AT get_separator( ) INTO TABLE lt_parts IN BYTE MODE.",
    "FIND ALL OCCURRENCES OF find_pattern( lv_pattern ) IN TABLE lt_parts IN CHARACTER MODE RESULTS lt_results.",
    "REPLACE ALL OCCURRENCES OF find_pattern( lv_pattern ) IN TABLE lt_parts WITH make_replacement( lv_value ) IN CHARACTER MODE REPLACEMENT COUNT lv_count."
  ].join("\n");
  const dom = await renderFixture(source);
  try {
    const { window } = dom;
    const { els, state } = window.AbapViewerRuntime;
    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);
    const tables = Array.from(els.templatePreviewOutput.querySelectorAll(".template-preview-table"));
    const rowsByType = new Map(tables.map((table) => [table.dataset.objectType, getTemplateTableRows(table)]));
    assert.deepEqual(rowsByType.get("SHIFT"), [
      ["Text", "get_text( lv_left + lv_right )"],
      ["Direction", "CIRCULAR"],
      ["UP TO", "lv_marker"],
      ["MODE", "BYTE MODE"]
    ]);
    assert.deepEqual(rowsByType.get("TRANSLATE"), [
      ["Text", "get_text( lv_left + lv_right )"],
      ["USING", "get_mask( lv_mask )"]
    ]);
    assert.deepEqual(rowsByType.get("SPLIT"), [
      ["Source", "get_text( lv_left + lv_right )"],
      ["AT", "get_separator( )"],
      ["INTO TABLE", "lt_parts"],
      ["MODE", "BYTE MODE"]
    ]);
    assert.deepEqual(rowsByType.get("FIND"), [
      ["ALL OCCURRENCES OF", "find_pattern( lv_pattern )"],
      ["IN TABLE", "lt_parts"],
      ["MODE", "CHARACTER MODE"],
      ["RESULTS", "lt_results"]
    ]);
    assert.deepEqual(rowsByType.get("REPLACE"), [
      ["ALL OCCURRENCES OF", "find_pattern( lv_pattern )"],
      ["IN TABLE", "lt_parts"],
      ["WITH", "make_replacement( lv_value )"],
      ["MODE", "CHARACTER MODE"],
      ["REPLACEMENT COUNT", "lv_count"]
    ]);
    assert.equal(state.data.objects.filter((object) => ["SHIFT", "TRANSLATE", "SPLIT", "FIND", "REPLACE"].includes(object.objectType)).length, 5);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Viewer resolves SHIFT UP TO and DELETING operands", ["sap-viewer-coverage"], async () => {
  const dom = await renderFixture([
    'DATA lv_text TYPE string. "Text description',
    'DATA lv_marker TYPE string. "Marker description',
    'DATA lv_trim TYPE string. "Trim description',
    "SHIFT lv_text UP TO lv_marker CIRCULAR IN BYTE MODE.",
    "SHIFT lv_text LEFT DELETING LEADING lv_trim IN CHARACTER MODE."
  ].join("\n"));
  try {
    const tables = Array.from(dom.window.document.querySelectorAll(".template-preview-table"));
    const shiftRows = tables
      .filter((table) => table.dataset.objectType === "SHIFT")
      .map(getTemplateTableRows);
    assert.deepEqual(shiftRows, [
      [
        ["Text", "Text description"],
        ["Direction", "CIRCULAR"],
        ["UP TO", "Marker description"],
        ["MODE", "BYTE MODE"]
      ],
      [
        ["Text", "Text description"],
        ["Direction", "LEFT"],
        ["DELETING", "LEADING Trim description"],
        ["MODE", "CHARACTER MODE"]
      ]
    ]);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Viewer preserves string occurrence and table-range options", ["sap-viewer-coverage"], async () => {
  const dom = await renderFixture([
    "FIND ALL OCCURRENCES OF 'x' IN TABLE lt_parts FROM 2 OFFSET 5 TO 4 OFFSET 5 MATCH LINE lv_line.",
    "REPLACE FIRST OCCURRENCE OF 'x' IN TABLE lt_parts FROM lv_from TO lv_to WITH 'y' REPLACEMENT LINE lv_line."
  ].join("\n"));
  try {
    const rows = Array.from(dom.window.document.querySelectorAll('.template-preview-table[data-object-type="FIND"], .template-preview-table[data-object-type="REPLACE"]'))
      .map(getTemplateTableRows);
    assert.deepEqual(rows, [
      [
        ["ALL OCCURRENCES OF", "'x'"],
        ["IN TABLE", "lt_parts"],
        ["FROM", "2"],
        ["OFFSET", "5"],
        ["TO", "4"],
        ["OFFSET", "5"],
        ["MATCH LINE", "lv_line"]
      ],
      [
        ["FIRST OCCURRENCE OF", "'x'"],
        ["IN TABLE", "lt_parts"],
        ["FROM", "lv_from"],
        ["TO", "lv_to"],
        ["WITH", "'y'"],
        ["REPLACEMENT LINE", "lv_line"]
      ]
    ]);
  } finally {
    dom.window.close();
  }
});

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

defineFocusedTest(test, "Viewer renders SELECT tuple targets and WHEN alternatives as separate editable rows", ["sap-viewer-coverage"], async () => {
  const dom = await renderFixture([
    "TYPES: BEGIN OF ty_price, price TYPE decfloat16, END OF ty_price.",
    'DATA ls_old TYPE ty_price. "Old root',
    'DATA ls_new TYPE ty_price. "New root',
    'DATA lv_choice TYPE string. "Choice description',
    'SELECT SINGLE carrid, carrname FROM scarr INTO (@DATA(lv_a), @DATA(lv_b)). "Inline tuple',
    "SELECT SINGLE carrid, carrname FROM scarr INTO (@ls_old-price, @ls_new-price).",
    "CASE lv_choice.",
    "  WHEN lv_choice OR 'fallback' OR ( lv_choice && ls_old-price ).",
    "ENDCASE."
  ].join("\n"));
  try {
    const { window } = dom;
    const { els, state } = window.AbapViewerRuntime;
    const select = state.data.objects.find((object) => object.objectType === "SELECT");
    const when = state.data.objects.find((object) => object.objectType === "CASE").children.find((object) => object.objectType === "WHEN");
    const selects = state.data.objects.filter((object) => object.objectType === "SELECT");
    assert.equal(selects.length, 2);
    assert.deepEqual(selects[0].extras.select.intoTargets.map((entry) => entry.value), ["@DATA(lv_a)", "@DATA(lv_b)"]);
    assert.deepEqual(selects[1].extras.select.intoTargets.map((entry) => entry.value), ["@ls_old-price", "@ls_new-price"]);
    assert.deepEqual(when.extras.when.alternatives.map((entry) => entry.value), ["lv_choice", "'fallback'", "( lv_choice && ls_old-price )"]);
    const templateService = window.AbapViewerRuntime.services.template;
    const selectContext = templateService.buildTemplateContextObject(select, 1);
    const whenContext = templateService.buildTemplateContextObject(when, 2);
    assert.deepEqual(selectContext.operands.intoTarget.map((row) => row.keyword), ["INTO", "INTO"]);
    assert.deepEqual(whenContext.operands.alternative.map((row) => row.keyword), ["WHEN", "OR", "OR"]);

    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);
    const selectTable = window.document.querySelector('.template-preview-table[data-object-type="SELECT"]');
    const whenTable = window.document.querySelector('.template-preview-table[data-object-type="WHEN"]');
    const selectRows = getTemplateTableRows(selectTable);
    const whenRows = getTemplateTableRows(whenTable);
    const selectTables = Array.from(window.document.querySelectorAll('.template-preview-table[data-object-type="SELECT"]'));
    assert.equal(selectTables.length, 2);
    const structuredSelectRows = getTemplateTableRows(selectTables[1]);
    assert(structuredSelectRows.filter((row) => row[0] === "INTO").some((row) => row[1].includes("Old root")));
    assert(structuredSelectRows.filter((row) => row[0] === "INTO").some((row) => row[1].includes("New root")));
    assert.deepEqual(whenRows.filter((row) => ["WHEN", "OR"].includes(row[0])).map((row) => row.slice(0, 2)), [
      ["WHEN", "Choice description"], ["OR", "'fallback'"], ["OR", "( Choice description && Old root-price )"]
    ]);
    assert(whenRows.filter((row) => row[0] === "OR").some((row) => row[1].includes("Choice description") && row[1].includes("Old root")));
    assert.equal(selectRows.some((row) => row.join(" ").includes("@DATA(lv_a)")), false);
    assert.equal(whenRows.some((row) => row.join(" ").includes("lv_choice OR")), false);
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

defineFocusedTest(test, "SAP statement additions survive parsing and Excel rendering", ["sap-viewer-coverage"], async () => {
  const cases = [
    ["CLEAR buf WITH fill IN BYTE MODE.", { target: "buf", with: "fill" }, [["CLEAR", "buf"], ["WITH", "fill"], ["IN BYTE MODE"]]],
    ["CLEAR buf WITH fill IN CHARACTER MODE.", { with: "fill" }, [["CLEAR", "buf"], ["WITH", "fill"], ["IN CHARACTER MODE"]]],
    ["MOVE EXACT src TO dst.", { source: "src", target: "dst" }, [["MOVE EXACT", "src"], ["TO", "dst"]]],
    ["MOVE src ?TO dst.", { source: "src", target: "dst" }, [["MOVE", "src"], ["?TO", "dst"]]],
    ["DO n + 1 TIMES. ENDDO.", { times: "n + 1" }, [["DO", "n + 1"], ["TIMES"]]],
    ["CHECK a > 0 AND b < 2.", { condition: "a > 0 AND b < 2" }, [["Điều kiện trái", "Toán tử", "Điều kiện phải", "Kết nối"], ["a", ">", "0", "AND"], ["b", "<", "2"]]],
    ["UPDATE dbtab SET col1 = @v1 , col2 = @v2 WHERE id = @key.",
      { set: "col1 = @v1 , col2 = @v2", where: "id = @key" },
      [["UPDATE", "dbtab"], ["SET", "col1 = @v1 , col2 = @v2"], ["WHERE", "id = @key"]]],
    ["OPEN DATASET file FOR OUTPUT IN TEXT MODE ENCODING UTF-8.",
      { raw: "file FOR OUTPUT IN TEXT MODE ENCODING UTF-8" }, [["OPEN DATASET", "file FOR OUTPUT IN TEXT MODE ENCODING UTF-8"]]],
    ["GET PARAMETER ID pid FIELD out.", { raw: "ID pid FIELD out" }, [["GET PARAMETER", "ID pid FIELD out"]]],
    ["GET TIME FIELD time.", { raw: "FIELD time" }, [["GET TIME", "FIELD time"]]],
    ["CALL FUNCTION fn STARTING NEW TASK task DESTINATION IN GROUP grp CALLING cb ON END OF TASK.",
      { task: "task", destination: "IN GROUP grp" }, [["CALL FUNCTION", "fn"], ["STARTING NEW TASK", "task"],
        ["DESTINATION", "IN GROUP grp"], ["CALLING", "cb"], ["ON END OF TASK"]]],
    ["CALL TRANSACTION tcode USING bdc OPTIONS FROM opts MESSAGES INTO msgs.", { tcode: "tcode", options: "opts" },
      [["CALL TRANSACTION", "tcode"], ["USING", "bdc"], ["OPTIONS FROM", "opts"], ["MESSAGES INTO", "msgs"]]],
    ["SUBMIT (prog) WITH p_x = val WITH p_y = val2 AND RETURN.", { program: "(prog)" },
      [["SUBMIT", "(prog)"], ["WITH", "p_x = val"], ["WITH", "p_y = val2"], ["AND RETURN"]]],
    ["INSERT INTO db VALUES @row.", { target: "db", source: "@row" }, [["INSERT INTO", "db"], ["VALUES", "@row"]]],
    ["MODIFY db FROM TABLE @rows.", { target: "db", source: "TABLE @rows" }, [["MODIFY", "db"], ["FROM", "TABLE @rows"]]],
    ["UPDATE db SET col = 'a  b' WHERE id = @k.", { set: "col = 'a  b'" },
      [["UPDATE", "db"], ["SET", "col = 'a  b'"], ["WHERE", "id = @k"]]],
    ["UPDATE db SET col = @v WHERE id IN ( SELECT id FROM src WHERE flag = @f ).",
      { where: "id IN ( SELECT id FROM src WHERE flag = @f )" },
      [["UPDATE", "db"], ["SET", "col = @v"], ["WHERE", "id IN ( SELECT id FROM src WHERE flag = @f )"]]],
    ["DELETE FROM db WHERE id = @id ORDER BY id OFFSET @skip UP TO @n ROWS.", { offset: "@skip", upTo: "@n" },
      [["DELETE FROM", "db"], ["WHERE", "id = @id"], ["ORDER BY", "id"], ["OFFSET", "@skip"], ["UP TO", "@n"]]],
    ["WITH +cols AS ( SELECT id FROM db ) SELECT id FROM +cols INTO TABLE @rows.", {},
      [["WITH", "+cols AS ( SELECT id FROM db )"], ["SELECT", "id FROM +cols INTO TABLE @rows"]]],
    ["CALL TRANSFORMATION id SOURCE root = tab RESULT XML out.", { raw: "id SOURCE root = tab RESULT XML out" },
      [["CALL TRANSFORMATION", "id SOURCE root = tab RESULT XML out"]]]
  ];
  const dom = await renderFixture(cases.map(([source]) => source).join("\n"));
  try {
    const { state, services } = dom.window.AbapViewerRuntime;
    const objects = state.data.objects;
    const tables = services.template.getRenderableObjectListForTemplate().map((item, index) =>
      services.template.buildTemplateBlockElement(item, index, state.templateConfig, false).querySelector(".template-preview-table"));
    assert.equal(objects.length, cases.length);
    assert.equal(tables.length, cases.length);
    cases.forEach(([source, values, rows], index) => {
      for (const [name, expected] of Object.entries(values)) assert.equal(objects[index].values[name].value, expected, source);
      assert.deepEqual(getTemplateTableRows(tables[index]), rows, source);
    });
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "Excel rows preserve all six internal-table statement families", ["sap-viewer-coverage"], async () => {
  const cases = [
    [
      "INSERT ls_row INTO lt_rows INDEX lv_idx ASSIGNING FIELD-SYMBOL(<ins>).",
      "INSERT_ITAB",
      [["INSERT", "ls_row"], ["INTO", "lt_rows"], ["INDEX", "lv_idx"], ["ASSIGNING", "<ins>"]]
    ],
    [
      "INSERT LINES OF lt_src FROM lv_from TO lv_to STEP lv_step USING KEY primary_key INTO TABLE lt_rows.",
      "INSERT_ITAB",
      [["INSERT", "lt_src"], ["LINES OF", "lt_src"], ["FROM", "lv_from"], ["TO", "lv_to"], ["STEP", "lv_step"], ["USING KEY", "primary_key"], ["INTO TABLE", "lt_rows"]]
    ],
    [
      "READ TABLE lt_rows INDEX lv_idx USING KEY primary_key ASSIGNING FIELD-SYMBOL(<read>) ELSE UNASSIGN.",
      "READ_TABLE",
      [["READ TABLE", "lt_rows"], ["INDEX", "lv_idx"], ["USING KEY", "primary_key"], ["ASSIGNING", "<read>"], ["ELSE UNASSIGN"]]
    ],
    [
      "MODIFY lt_rows INDEX lv_idx USING KEY primary_key FROM ls_row TRANSPORTING col1 col2.",
      "MODIFY_ITAB",
      [["MODIFY", "lt_rows"], ["INDEX", "lv_idx"], ["USING KEY", "primary_key"], ["FROM", "ls_row"], ["TRANSPORTING", "col1"], ["TRANSPORTING", "col2"]]
    ],
    [
      "MODIFY TABLE lt_rows USING KEY primary_key FROM ls_row REFERENCE INTO DATA(ref).",
      "MODIFY_ITAB",
      [["MODIFY TABLE", "lt_rows"], ["USING KEY", "primary_key"], ["FROM", "ls_row"], ["REFERENCE INTO", "ref"]]
    ],
    [
      "DELETE lt_rows FROM lv_from TO lv_to STEP lv_step.",
      "DELETE_ITAB",
      [["DELETE", "lt_rows"], ["FROM", "lv_from"], ["TO", "lv_to"], ["STEP", "lv_step"]]
    ],
    [
      "DELETE TABLE lt_rows WITH TABLE KEY table_line = lv_value.",
      "DELETE_ITAB",
      [["DELETE TABLE", "lt_rows"], ["WITH TABLE KEY", "table_line = lv_value"]]
    ],
    [
      "SORT lt_rows STABLE BY col1 DESCENDING col2 ASCENDING AS TEXT.",
      "SORT_ITAB",
      [["SORT", "lt_rows"], ["STABLE"], ["BY", "col1 DESCENDING"], ["BY", "col2 ASCENDING AS TEXT"]]
    ],
    [
      "COLLECT ls_row INTO lt_rows.",
      "COLLECT",
      [["COLLECT", "ls_row"], ["INTO", "lt_rows"]]
    ]
  ];

  for (const [source, objectType, expectedRows] of cases) {
    const dom = await renderFixture(source);
    try {
      const table = dom.window.document.querySelector(`.template-preview-table[data-object-type="${objectType}"]`);
      assert(table, `Expected ${objectType} to render in the Excel Template.`);
      assert.deepEqual(getTemplateTableRows(table), expectedRows, source);
    } finally {
      dom.window.close();
    }
  }
});
