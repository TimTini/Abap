"use strict";

const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  assert,
  assertViewerFixtureDirectoriesStayInSync,
  findDataDeclGroup,
  findDataDeclRow,
  findTemplateCellByText,
  getDeclOverrideStorageKeyFromRuntime,
  getTemplateTableRows,
  openTemplateCellDescriptionTab,
  path,
  renderFixture,
  saveTemplateCellDescription,
  settleViewerUi,
  waitForViewerUi
} = require("./helpers/viewer-contract-test-helpers");

async function assertStructFieldFinalDescNormalizesParentOnly() {
  const source = [
    "TYPES: BEGIN OF ty_order,",
    "         item TYPE string,",
    "         BEGIN OF address,",
    "           city TYPE string,",
    "         END OF address,",
    "       END OF ty_order.",
    "DATA lds_order TYPE ty_order.",
    "DATA lv_result TYPE string.",
    "lv_result = lds_order-item && '-x'.",
    "PERFORM frm_outer USING lds_order CHANGING lv_result.",
    "FORM frm_outer USING ids_outer TYPE ty_order CHANGING cv_outer TYPE string.",
    "  PERFORM frm_inner USING ids_outer CHANGING cv_outer.",
    "ENDFORM.",
    "FORM frm_inner USING ids_inner TYPE ty_order CHANGING cv_inner TYPE string.",
    "  cv_inner = ids_inner-item.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const { getEffectiveDeclDesc, getFinalDeclDesc, resolveValueLevelFinalDesc } = runtime.api;
  const decls = Array.isArray(state.data && state.data.decls) ? state.data.decls : [];
  const findDecl = (name) => decls.find((decl) => String(decl && decl.name || "") === name);
  const parentDecl = findDecl("lds_order");
  const itemDecl = findDecl("lds_order-item");
  const nestedItemDecl = findDecl("lds_order-address-city");

  assert(parentDecl && itemDecl && nestedItemDecl, "Expected parent, direct item, and nested item declarations.");
  assert.strictEqual(typeof window.AbapViewerRuntime.services.descriptions.getDeclOverrideStorageKey, "function");

  state.settings.nameTemplatesByCode.DS = "PARENT[{{desc}}]";
  state.settings.structDescTemplate = "{{struct}}-{{item}}";
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, parentDecl)] = "Đơn hàng";
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, itemDecl)] = "Mặt hàng";
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, nestedItemDecl)] = "Địa chỉ-Thành phố";

  assert.strictEqual(getFinalDeclDesc(parentDecl), "PARENT[Đơn hàng]");
  assert.strictEqual(
    getFinalDeclDesc(itemDecl),
    "PARENT[Đơn hàng]-Mặt hàng",
    "Expected only the parent portion of a structure field finalDesc to use name normalization."
  );
  assert.strictEqual(
    getFinalDeclDesc(nestedItemDecl),
    "PARENT[Đơn hàng]-Địa chỉ-Thành phố",
    "Expected nested structure items not to apply name normalization."
  );

  const directAssignment = (Array.isArray(state.renderObjects) ? state.renderObjects : [])
    .find((obj) => String(obj && obj.raw || "").trim() === "lv_result = lds_order-item && '-x'.");
  assert(directAssignment && directAssignment.values && directAssignment.values.expr, "Expected direct assignment expression.");
  assert.strictEqual(
    resolveValueLevelFinalDesc(directAssignment.values.expr),
    "PARENT[Đơn hàng]-Mặt hàng && '-x'",
    "Expected expression finalDesc to preserve the expression while normalizing only the field parent."
  );

  assert.strictEqual(
    getEffectiveDeclDesc(itemDecl),
    "PARENT[Đơn hàng]-PARENT[Mặt hàng]",
    "Expected the existing .desc behavior to remain unchanged."
  );
  assert.strictEqual(
    /\{[^{}]*\.desc\}/i.test(JSON.stringify(state.templateConfig && state.templateConfig.templates || {})),
    false,
    "Expected committed Viewer templates to keep using finalDesc rather than desc."
  );

  const innerForm = (Array.isArray(state.renderObjects) ? state.renderObjects : [])
    .find((obj) => obj && obj.objectType === "FORM" && obj.extras?.form?.name === "frm_inner");
  assert(innerForm, "Expected source-shaped inner FORM root.");
  const findDescendantByRaw = (root, raw) => {
    const stack = root ? [root] : [];
    while (stack.length) {
      const current = stack.shift();
      if (String(current && current.raw || "").trim() === raw) {
        return current;
      }
      stack.unshift(...(Array.isArray(current && current.children) ? current.children : []));
    }
    return null;
  };
  const tracedAssignment = findDescendantByRaw(innerForm, "cv_inner = ids_inner-item.");
  assert(tracedAssignment, "Expected structure-field assignment inside FORM.");

  try {
    Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 100000 });
  } catch {
    // The small fixture still renders with JSDOM's default virtual viewport.
  }
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);
  const tracedBlock = Array.from(els.templatePreviewOutput.querySelectorAll(".template-block"))
    .find((block) => String(block.querySelector(".template-block-meta")?.textContent || "")
      .includes(`#${tracedAssignment.id}`));
  assert(tracedBlock, "Expected Template block for traced structure-field assignment.");
  assert.deepStrictEqual(getTemplateTableRows(tracedBlock.querySelector("table.template-preview-table")), [
    ["Đích", "Nguồn"],
    ["lv_result", "PARENT[Đơn hàng]-Mặt hàng"]
  ]);

  dom.window.close();
}

async function assertTemplateInlineDeclarationsShowInnerFinalDesc() {
  const source = [
    "DATA gt_items TYPE STANDARD TABLE OF string.",
    "LOOP AT gt_items INTO DATA(ls_data).",
    "IF ls_data = 1.",
    "ENDIF.",
    "ENDLOOP.",
    "LOOP AT gt_items ASSIGNING FIELD-SYMBOL(<ls_symbol>).",
    "ENDLOOP.",
    "DATA lv_result TYPE i.",
    "lv_result = DATA(lv_inline_expr) + 1."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const objects = Array.isArray(state.renderObjects) ? state.renderObjects : [];
  const loops = objects.filter((object) => object && object.objectType === "LOOP_AT_ITAB");
  const assignment = objects.find((object) => object && object.objectType === "ASSIGNMENT");
  assert.strictEqual(loops.length, 2, "Expected separate DATA and FIELD-SYMBOL LOOP targets.");
  assert(assignment && assignment.values && assignment.values.expr, "Expected an inline declaration in a larger expression.");
  const conditionObject = (loops[0].children || []).find((object) => object && object.objectType === "IF");
  const condition = conditionObject && conditionObject.extras && conditionObject.extras.ifCondition
    && conditionObject.extras.ifCondition.conditions && conditionObject.extras.ifCondition.conditions[0];
  assert(condition && condition.leftOperandDecl, "Expected the inline DATA declaration to resolve in its IF condition.");
  condition.leftOperand = "DATA(ls_data)";

  const dataDecl = loops[0].values.into.decl;
  const fieldSymbolDecl = loops[1].values.assigning.decl;
  const expressionDecl = assignment.values.expr.decl;
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, dataDecl)] = "Data item";
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, fieldSymbolDecl)] = "Field item";
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, expressionDecl)] = "Expression item";

  const options = {
    hideEmptyRows: true,
    hideRowsWithoutValues: false,
    expandMultilineRows: true
  };
  state.templateConfig.templates.LOOP_AT_ITAB = {
    _options: options,
    A1: { text: "{values.into.finalDesc}" },
    A2: { text: "{values.into.decl.finalDesc}" },
    A3: { text: "{values.assigning.finalDesc}" },
    A4: { text: "{values.assigning.decl.finalDesc}" },
    A5: { text: "{rows.finalDesc}" },
    A6: { text: "{values.into}" }
  };
  state.templateConfig.templates.IF = {
    _options: options,
    A1: { text: "{extras.ifCondition.conditions[0].leftOperandDecl.finalDesc}" },
    A2: { text: "{rows.finalDesc}" }
  };
  state.templateConfig.templates.ASSIGNMENT = {
    _options: options,
    A1: { text: "{values.expr.finalDesc}" },
    A2: { text: "{values.expr.decl.finalDesc}" }
  };
  runtime.api.renderTemplatePreview();
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const loopTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="LOOP_AT_ITAB"]'));
  assert.strictEqual(loopTables.length, 2, "Expected both LOOP templates to render.");
  const cellText = (table, key) => String(table.querySelector(`td[data-template-range-key="${key}"]`)?.textContent || "").trim();
  const cellTexts = (table, key) => Array.from(table.querySelectorAll(`td[data-template-range-key="${key}"]`), (cell) => String(cell.textContent || "").trim());
  const dataTable = loopTables[0];
  const fieldSymbolTable = loopTables[1];
  assert.strictEqual(cellText(dataTable, "A1"), "Data item");
  assert.strictEqual(cellText(dataTable, "A2"), "Data item");
  assert.strictEqual(cellText(fieldSymbolTable, "A3"), "Field item");
  assert.strictEqual(cellText(fieldSymbolTable, "A4"), "Field item");
  assert(cellTexts(dataTable, "A5").some((text) => text.includes("Data item")), "Expected rows.finalDesc to show the unwrapped DATA description.");
  assert(cellTexts(fieldSymbolTable, "A5").some((text) => text.includes("Field item")), "Expected rows.finalDesc to show the unwrapped FIELD-SYMBOL description.");
  assert.strictEqual(cellText(dataTable, "A6"), "Data item", "Expected a whole value-entry placeholder to use Template finalDesc.");
  assert(!dataTable.textContent.includes("DATA("), "Expected Template cells to omit a whole-value DATA wrapper.");
  assert(!fieldSymbolTable.textContent.includes("FIELD-SYMBOL("), "Expected Template cells to omit a whole-value FIELD-SYMBOL wrapper.");

  const assignmentTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="ASSIGNMENT"]');
  assert(assignmentTable, "Expected the inline expression assignment Template.");
  assert.strictEqual(cellText(assignmentTable, "A1"), "DATA(Expression item) + 1");
  assert.strictEqual(cellText(assignmentTable, "A2"), "DATA(Expression item) + 1");
  const ifTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="IF"]');
  assert(ifTable, "Expected the inline DATA condition Template.");
  assert.strictEqual(cellText(ifTable, "A1"), "Data item");
  assert(cellTexts(ifTable, "A2").some((text) => text.includes("Data item")), "Expected condition rows to use the unwrapped inline description.");
  assert.strictEqual(loops[0].values.into.value, "DATA(ls_data)");
  assert.strictEqual(loops[1].values.assigning.value, "FIELD-SYMBOL(<ls_symbol>)");
  assert.strictEqual(assignment.values.expr.value, "DATA(lv_inline_expr) + 1");

  const dataBlock = dataTable.closest(".template-block");
  assert(dataBlock, "Expected a Template block for the DATA inline declaration.");
  dataBlock.querySelector('[data-template-action="paths"]').click();
  await waitForViewerUi(window);
  const pathsModal = Array.from(window.document.querySelectorAll(".modal"))
    .find((modal) => !modal.hidden && String(modal.textContent || "").includes("Template Paths"));
  const pathDump = pathsModal && pathsModal.querySelector("pre")
    ? pathsModal.querySelector("pre").textContent
    : "";
  assert(pathDump.includes("values.into.value = DATA(ls_data)"));
  assert(pathDump.includes("values.into.finalDesc = Data item"));

  const fieldSymbolBlock = fieldSymbolTable.closest(".template-block");
  assert(fieldSymbolBlock, "Expected a Template block for the FIELD-SYMBOL inline declaration.");
  fieldSymbolBlock.querySelector('[data-template-action="paths"]').click();
  await waitForViewerUi(window);
  const fieldSymbolPathsModal = Array.from(window.document.querySelectorAll(".modal"))
    .find((modal) => !modal.hidden && String(modal.textContent || "").includes("Template Paths"));
  const fieldSymbolPathDump = fieldSymbolPathsModal && fieldSymbolPathsModal.querySelector("pre")
    ? fieldSymbolPathsModal.querySelector("pre").textContent
    : "";
  assert(fieldSymbolPathDump.includes("values.assigning.value = FIELD-SYMBOL(<ls_symbol>)"));
  assert(fieldSymbolPathDump.includes("values.assigning.finalDesc = Field item"));

  dom.window.close();
}

async function assertTemplatePathsFinalDescMatchPlaceholderValues() {
  const source = [
    "DATA gt_rows TYPE STANDARD TABLE OF string.",
    "DATA lv_left TYPE i.",
    "DATA lv_right TYPE i.",
    "DATA lv_result TYPE i.",
    "TYPES: BEGIN OF ty_order, item TYPE i, END OF ty_order.",
    "DATA gs_order TYPE ty_order.",
    "DATA gv_first TYPE string.",
    "DATA gv_second TYPE string.",
    "lv_result = lv_left + lv_right.",
    "gs_order-item = lv_result.",
    "LOOP AT gt_rows INTO DATA(ls_data).",
    "ENDLOOP.",
    "LOOP AT gt_rows ASSIGNING FIELD-SYMBOL(<ls_symbol>).",
    "ENDLOOP.",
    "PERFORM frm_clear USING gv_first.",
    "PERFORM frm_clear USING gv_second.",
    "FORM frm_clear USING iv_value TYPE string.",
    "  CLEAR iv_value.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const options = {
    hideEmptyRows: true,
    hideRowsWithoutValues: false,
    expandMultilineRows: true
  };
  const pathTokenByType = {
    ASSIGNMENT: ["values.expr.decl.finalDesc", "values.target.decl.finalDesc"],
    LOOP_AT_ITAB: ["values.into.decl.finalDesc", "values.assigning.decl.finalDesc"],
    CLEAR: ["values.target.decl.finalDesc"]
  };
  for (const [objectType, tokens] of Object.entries(pathTokenByType)) {
    state.templateConfig.templates[objectType] = {
      _options: options,
      ...Object.fromEntries(tokens.map((token, index) => [`A${index + 1}`, { text: `{${token}}` }]))
    };
  }

  const decls = Array.isArray(state.data && state.data.decls) ? state.data.decls : [];
  const setDescription = (name, description) => {
    const decl = decls.find((item) => String(item && item.name || "").toLowerCase() === name.toLowerCase());
    assert(decl, `Expected declaration ${name}.`);
    const key = getDeclOverrideStorageKeyFromRuntime(window, decl);
    assert(key, `Expected a description key for ${name}.`);
    state.descOverrides[key] = description;
  };
  setDescription("lv_left", "Left value");
  setDescription("lv_right", "Right value");
  setDescription("gs_order-item", "Order item");
  setDescription("ls_data", "Data row");
  setDescription("<ls_symbol>", "Symbol row");
  setDescription("gv_first", "First source");
  setDescription("gv_second", "Second source");

  try {
    Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 100000 });
  } catch {
    // The fixture still renders with JSDOM's default virtual viewport.
  }
  runtime.api.renderTemplatePreview();
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const assertPathMatchesCell = async (table, cellKey, pathExpression) => {
    assert(table, `Expected a ${pathExpression} Template table.`);
    const cell = table.querySelector(`td[data-template-range-key="${cellKey}"]`);
    assert(cell, `Expected Template cell ${cellKey} for ${pathExpression}.`);
    const expected = String(cell.textContent || "").trim();
    const block = table.closest(".template-block");
    assert(block, `Expected the Template block for ${pathExpression}.`);
    block.querySelector('[data-template-action="paths"]').click();
    await waitForViewerUi(window);
    const pathsModal = els.jsonModal;
    assert(pathsModal && !pathsModal.hidden, `Expected Paths modal for ${pathExpression}.`);
    const prefix = `${pathExpression} = `;
    const line = String(els.jsonPre.textContent || "").split(/\r?\n/).find((item) => item.startsWith(prefix));
    assert(line, `Expected Paths dump to contain ${pathExpression}.`);
    assert.strictEqual(line.slice(prefix.length), expected, `Expected Paths value for ${pathExpression} to equal its Template placeholder.`);
    els.jsonCloseBtn.click();
    await waitForViewerUi(window);
  };

  const assignmentTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="ASSIGNMENT"]'));
  assert.strictEqual(assignmentTables.length, 2, "Expected expression and structure-field assignments.");
  const expressionCell = assignmentTables[0].querySelector('td[data-template-range-key="A1"]');
  assert.strictEqual(
    String(expressionCell && expressionCell.textContent || "").trim(),
    "Left value + Right value",
    "Expected assignment expression Template text to resolve every bound operand while preserving the operator."
  );
  assert.strictEqual(
    (expressionCell && expressionCell.__templateCellMeta && expressionCell.__templateCellMeta.declCandidates || [])
      .map((decl) => decl.name)
      .filter((name) => ["lv_left", "lv_right"].includes(name))
      .sort()
      .join("|"),
    "lv_left|lv_right",
    "Expected assignment expression Template editing to expose both declaration operands."
  );
  await assertPathMatchesCell(assignmentTables[0], "A1", "values.expr.decl.finalDesc");
  await assertPathMatchesCell(assignmentTables[1], "A2", "values.target.decl.finalDesc");

  const loopTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="LOOP_AT_ITAB"]'));
  const renderedObjectTypes = Array.from(
    els.templatePreviewOutput.querySelectorAll(".template-preview-table"),
    (table) => table.dataset.objectType
  );
  assert.strictEqual(
    loopTables.length,
    2,
    `Expected whole inline DATA and FIELD-SYMBOL operands. Found ${renderedObjectTypes.join(", ")}.`
  );
  await assertPathMatchesCell(loopTables[0], "A1", "values.into.decl.finalDesc");
  await assertPathMatchesCell(loopTables[1], "A2", "values.assigning.decl.finalDesc");

  const getClearTable = () => els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="CLEAR"]');
  assert(getClearTable(), "Expected the FORM_PARAM CLEAR Template.");
  const candidates = state.performSourceRegistry.candidatesByFormUpper.get("FRM_CLEAR") || [];
  assert.strictEqual(candidates.length, 2, "Expected two selectable FORM_PARAM sources.");
  for (const [index, expected] of [[0, "First source"], [1, "Second source"]]) {
    runtime.api.selectPerformSourceCandidate("FRM_CLEAR", candidates[index].key);
    await waitForViewerUi(window);
    const clearTable = getClearTable();
    assert(clearTable, `Expected the FORM_PARAM CLEAR Template after selecting source ${index + 1}.`);
    assert.strictEqual(
      String(clearTable.querySelector('td[data-template-range-key="A1"]')?.textContent || "").trim(),
      expected,
      `Expected FORM_PARAM Template placeholder for source ${index + 1}.`
    );
    await assertPathMatchesCell(clearTable, "A1", "values.target.decl.finalDesc");
  }

  dom.window.close();
}

async function getTemplateSuggestionLists(source, key, query) {
  const dom = await renderFixture(source);
  const { window } = dom;
  window.AbapViewerRuntime.services.template.openTemplateConfigModal();
  await waitForViewerUi(window);

  const page = Array.from(window.document.querySelectorAll(".template-dynamic-page"))
    .find((node) => String(node.textContent || "").includes("Template Editor"));
  assert(page, "Expected Template Editor page.");
  const keySelect = page.querySelector(".template-builder-key-field select");
  assert(keySelect, "Expected Template Key selector.");
  keySelect.value = key;
  keySelect.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);

  const textArea = page.querySelector(".template-builder-textarea");
  assert(textArea, "Expected Template JSON editor.");
  const beforeCaret = `{"A1":{"text":"{${query}`;
  textArea.value = `${beforeCaret}"}}`;
  textArea.setSelectionRange(beforeCaret.length, beforeCaret.length);
  textArea.dispatchEvent(new window.Event("input", { bubbles: true }));
  await waitForViewerUi(window);
  const tokenSuggestions = Array.from(
    page.querySelectorAll(".template-config-token-option"),
    (button) => String(button.textContent || "").trim()
  );
  return { dom, tokenSuggestions };
}

async function assertTemplateSuggestionsPreferBoundDataDeclFinalDesc() {
  const { dom, tokenSuggestions } = await getTemplateSuggestionLists(
    [
      "DATA gv_target TYPE i.",
      "DATA gv_source TYPE i.",
      "gv_target = gv_source."
    ].join("\n"),
    "ASSIGNMENT",
    "values.target"
  );
  const declarationPath = "values.target.decl.finalDesc";
  const valuePath = "values.target.finalDesc";
  const tokenDeclarationPathIndex = tokenSuggestions.indexOf(declarationPath);
  const tokenValuePathIndex = tokenSuggestions.indexOf(valuePath);
  assert(tokenDeclarationPathIndex >= 0, `Expected autocomplete suggestion ${declarationPath}.`);
  assert(tokenValuePathIndex >= 0, `Expected autocomplete suggestion ${valuePath}.`);
  assert(
    tokenDeclarationPathIndex < tokenValuePathIndex,
    `Expected ${declarationPath} before ${valuePath} in token autocomplete.`
  );
  dom.window.close();
}

async function assertAppendTemplateSuggestionsPreferBoundDataDeclFinalDesc() {
  const source = [
    "DATA lt_source TYPE STANDARD TABLE OF i.",
    "DATA lt_target TYPE STANDARD TABLE OF i.",
    "APPEND LINES OF lt_source TO lt_target."
  ].join("\n");
  for (const operand of ["source", "target"]) {
    const { dom: tokenDom, tokenSuggestions } = await getTemplateSuggestionLists(
      source,
      "APPEND_LINES_OF",
      `extras.append.${operand}`
    );
    const declarationPath = `extras.append.${operand}.decl.finalDesc`;
    const valuePath = `extras.append.${operand}.finalDesc`;
    const tokenDeclarationPathIndex = tokenSuggestions.indexOf(declarationPath);
    const tokenValuePathIndex = tokenSuggestions.indexOf(valuePath);
    assert(tokenDeclarationPathIndex >= 0, `Expected autocomplete suggestion ${declarationPath}.`);
    assert(tokenValuePathIndex >= 0, `Expected autocomplete suggestion ${valuePath}.`);
    assert(
      tokenDeclarationPathIndex < tokenValuePathIndex,
      `Expected ${declarationPath} before ${valuePath} in token autocomplete.`
    );
    tokenDom.window.close();
  }
}

async function assertConcatenateSuggestionsPreferBoundDataDeclFinalDesc() {
  const source = [
    "DATA lv_a TYPE string.",
    "DATA lv_b TYPE string.",
    "DATA lv_result TYPE string.",
    "CONCATENATE lv_a lv_b INTO lv_result."
  ].join("\n");
  const { dom, tokenSuggestions } = await getTemplateSuggestionLists(
    source,
    "DEFAULT",
    "values.target"
  );
  const concatenate = dom.window.AbapViewerRuntime.state.renderObjects.find((object) => object.objectType === "CONCATENATE");
  assert.strictEqual(concatenate?.values?.target?.decl?.objectType, "DATA");

  const declarationPath = "values.target.decl.finalDesc";
  const valuePath = "values.target.finalDesc";
  const tokenDeclarationPathIndex = tokenSuggestions.indexOf(declarationPath);
  const tokenValuePathIndex = tokenSuggestions.indexOf(valuePath);
  assert(tokenDeclarationPathIndex >= 0, `Expected autocomplete suggestion ${declarationPath}.`);
  assert(tokenValuePathIndex >= 0, `Expected autocomplete suggestion ${valuePath}.`);
  assert(
    tokenDeclarationPathIndex < tokenValuePathIndex,
    `Expected ${declarationPath} before ${valuePath} in token autocomplete.`
  );
  dom.window.close();
}

async function assertAutocompleteUnrelatedSuggestionsKeepDepthOrder() {
  const { dom, tokenSuggestions } = await getTemplateSuggestionLists(
    [
      "DATA lt_source TYPE STANDARD TABLE OF i.",
      "DATA lt_target TYPE STANDARD TABLE OF i.",
      "APPEND LINES OF lt_source TO lt_target."
    ].join("\n"),
    "APPEND_LINES_OF",
    "finalDesc"
  );
  assert.deepStrictEqual(
    tokenSuggestions,
    [
      "values.to.decl.finalDesc",
      "values.source.decl.finalDesc",
      "extras.append.source.decl.finalDesc",
      "extras.append.target.decl.finalDesc",
      "values.to.finalDesc",
      "operands.to.finalDesc",
      "values.source.finalDesc",
      "operands.source[0].finalDesc",
      "operands.source[1].finalDesc",
      "extras.append.source.finalDesc",
      "extras.append.target.finalDesc"
    ],
    "Expected autocomplete to prioritize only bound declaration finalDesc paths, then keep depth/length/name order for the rest."
  );
  dom.window.close();
}

async function assertTemplateSuggestionsDoNotPromoteSyntheticDeclFinalDesc() {
  const cases = [
    {
      label: "literal",
      source: "DATA gv_target TYPE i.\ngv_target = 1.",
      key: "ASSIGNMENT",
      query: "values.expr",
      valuePath: "values.expr.finalDesc",
      declarationPath: "values.expr.decl.finalDesc"
    },
    {
      label: "keyword",
      source: "DATA gv_target TYPE i.\ngv_target = INITIAL.",
      key: "ASSIGNMENT",
      query: "values.expr",
      valuePath: "values.expr.finalDesc",
      declarationPath: "values.expr.decl.finalDesc"
    },
    {
      label: "unbound identifier",
      source: "DATA gv_target TYPE i.\ngv_target = gv_missing.",
      key: "ASSIGNMENT",
      query: "values.expr",
      valuePath: "values.expr.finalDesc",
      declarationPath: "values.expr.decl.finalDesc"
    },
    {
      label: "SYSTEM operand",
      source: "DATA gv_target TYPE abap_bool.\ngv_target = abap_true.",
      key: "ASSIGNMENT",
      query: "values.expr",
      valuePath: "values.expr.finalDesc",
      declarationPath: "values.expr.decl.finalDesc"
    },
    {
      label: "CONDITION_VALUE operand",
      source: "IF gv_missing = 1.\nENDIF.",
      key: "IF",
      query: "extras.ifCondition.conditions[0].leftOperand",
      valuePath: "extras.ifCondition.conditions[0].leftOperand",
      declarationPath: "extras.ifCondition.conditions[0].leftOperandDecl.finalDesc"
    }
  ];

  for (const item of cases) {
    const { dom, tokenSuggestions } = await getTemplateSuggestionLists(item.source, item.key, item.query);
    if (item.label === "SYSTEM operand") {
      const assignment = dom.window.AbapViewerRuntime.state.renderObjects.find((object) => object.objectType === "ASSIGNMENT");
      assert.strictEqual(assignment?.values?.expr?.decl?.objectType, "SYSTEM");
    }
    if (item.label === "CONDITION_VALUE operand") {
      const ifObject = dom.window.AbapViewerRuntime.state.renderObjects.find((object) => object.objectType === "IF");
      assert.strictEqual(ifObject?.extras?.ifCondition?.conditions?.[0]?.leftOperandDecl?.objectType, "CONDITION_VALUE");
    }
    const tokenDeclarationPathIndex = tokenSuggestions.indexOf(item.declarationPath);
    const tokenValuePathIndex = tokenSuggestions.indexOf(item.valuePath);
    assert(tokenValuePathIndex >= 0, `Expected autocomplete to retain the value-level path for ${item.label}.`);
    if (tokenDeclarationPathIndex >= 0) {
      assert(
        tokenValuePathIndex >= 0 && tokenValuePathIndex < tokenDeclarationPathIndex,
        `Expected autocomplete not to promote ${item.declarationPath} for ${item.label}.`
      );
    }
    dom.window.close();
  }
}

async function assertConstantInitializersAndEmptyTableBodiesShapeFinalDesc() {
  const source = [
    "CONSTANTS gc_max TYPE i VALUE 20. \"Maximum rows",
    "CONSTANTS gc_initial TYPE string VALUE IS INITIAL. \"Initial marker",
    "DATA lt_source TYPE TABLE OF string. \"Source table",
    "DATA lt_target TYPE TABLE OF string. \"Target table",
    "DATA lv_line TYPE string. \"Line",
    "DATA lv_total TYPE i. \"Total",
    "lv_total = gc_max + 1.",
    "lt_target[] = lt_source[].",
    "lv_line = lt_source[ 1 ].",
    "lv_line = '[]'."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { state } = runtime;
  const { getFinalDeclDesc, resolveValueLevelFinalDesc } = runtime.api;
  const decls = Array.isArray(state.data && state.data.decls) ? state.data.decls : [];
  const findDecl = (name) => decls.find((decl) => String(decl && decl.name || "") === name);
  const constantDecl = findDecl("gc_max");
  const initialDecl = findDecl("gc_initial");

  state.settings.normalizeDeclDesc = false;
  assert(constantDecl && initialDecl, "Expected constant declarations.");
  assert.strictEqual(getFinalDeclDesc(constantDecl), "20");
  assert.strictEqual(getFinalDeclDesc(initialDecl), "IS INITIAL");

  const objects = Array.isArray(state.renderObjects) ? state.renderObjects : [];
  const findByRaw = (raw) => objects.find((obj) => String(obj && obj.raw || "").trim() === raw);
  const constantAssignment = findByRaw("lv_total = gc_max + 1.");
  assert(constantAssignment && constantAssignment.values && constantAssignment.values.expr);
  assert.strictEqual(resolveValueLevelFinalDesc(constantAssignment.values.expr), "20 + 1");

  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, constantDecl)] = "Manual maximum";
  assert.strictEqual(
    resolveValueLevelFinalDesc(constantAssignment.values.expr),
    "Manual maximum + 1",
    "Expected an explicit Description override to stay above the constant initializer."
  );

  const tableBodyAssignment = findByRaw("lt_target[] = lt_source[].");
  assert(tableBodyAssignment && tableBodyAssignment.values);
  assert.strictEqual(tableBodyAssignment.values.target.value, "lt_target[]");
  assert.strictEqual(tableBodyAssignment.values.expr.value, "lt_source[]");
  assert.strictEqual(resolveValueLevelFinalDesc(tableBodyAssignment.values.target), "Target table");
  assert.strictEqual(resolveValueLevelFinalDesc(tableBodyAssignment.values.expr), "Source table");

  const tableExpressionAssignment = findByRaw("lv_line = lt_source[ 1 ].");
  assert(tableExpressionAssignment && tableExpressionAssignment.values && tableExpressionAssignment.values.expr);
  assert.strictEqual(
    resolveValueLevelFinalDesc(tableExpressionAssignment.values.expr),
    "Source table[ 1 ]",
    "Expected a non-empty table expression to keep its brackets."
  );

  const literalAssignment = findByRaw("lv_line = '[]'.");
  assert(literalAssignment && literalAssignment.values && literalAssignment.values.expr);
  assert.strictEqual(resolveValueLevelFinalDesc(literalAssignment.values.expr), "'[]'");

  dom.window.close();
}

async function assertConditionListsExpandRows() {
  const source = [
    "DATA gv_a TYPE string.",
    "DATA gv_b TYPE string.",
    "DATA lt_rows TYPE TABLE OF string.",
    "DATA ls_row TYPE string.",
    "READ TABLE lt_rows WITH KEY col1 = gv_a col2 = gv_b INTO ls_row.",
    "MODIFY lt_rows FROM ls_row TRANSPORTING col1 col2 WHERE col1 = gv_a AND col2 = gv_b.",
    "SELECT col1, col2 FROM dbtab INTO TABLE @lt_rows WHERE col1 = @gv_a AND col2 = @gv_b HAVING col3 = @gv_a OR col4 = @gv_b."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const readTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  assert.deepStrictEqual(getTemplateTableRows(readTable), [
    ["READ TABLE", "lt_rows"],
    ["INTO", "ls_row"],
    ["WITH KEY", "="],
    ["Điều kiện trái", "Toán tử", "Điều kiện phải", "="],
    ["col1", "=", "gv_a", "AND"],
    ["col2", "=", "gv_b"]
  ]);

  const modifyTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="MODIFY_ITAB"]');
  assert.deepStrictEqual(getTemplateTableRows(modifyTable), [
    ["MODIFY", "lt_rows"],
    ["FROM", "ls_row"],
    ["TRANSPORTING", "col1"],
    ["TRANSPORTING", "col2"],
    ["WHERE", "="],
    ["Điều kiện trái", "Toán tử", "Điều kiện phải", "="],
    ["col1", "=", "gv_a", "AND"],
    ["col2", "=", "gv_b"]
  ]);

  const selectTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SELECT"]');
  assert.deepStrictEqual(getTemplateTableRows(selectTable), [
    ["SELECT", "col1"],
    ["SELECT", "col2"],
    ["FROM", "dbtab"],
    ["INTO TABLE", "@lt_rows"],
    ["WHERE", "="],
    ["Điều kiện trái", "Toán tử", "Điều kiện phải", "="],
    ["col1", "=", "@gv_a", "AND"],
    ["col2", "=", "@gv_b"],
    ["HAVING", "="],
    ["Điều kiện trái", "Toán tử", "Điều kiện phải", "="],
    ["col3", "=", "@gv_a", "OR"],
    ["col4", "=", "@gv_b"]
  ]);

  dom.window.close();
}

async function assertSafeRawListsExpandWithoutSplittingExpressions() {
  const source = [
    "DATA lt_rows TYPE TABLE OF string.",
    "DATA ls_row TYPE string.",
    "SELECT col1, concat_with_space( col2, col3, 1 ) AS text, col4 FROM dbtab INTO TABLE @lt_rows.",
    "SORT lt_rows BY col1 col2.",
    "MODIFY lt_rows FROM ls_row TRANSPORTING col1 col2."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const selectTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SELECT"]');
  assert.deepStrictEqual(getTemplateTableRows(selectTable), [
    ["SELECT", "col1"],
    ["SELECT", "concat_with_space( col2, col3, 1 ) AS text"],
    ["SELECT", "col4"],
    ["FROM", "dbtab"],
    ["INTO TABLE", "@lt_rows"]
  ]);

  const sortTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SORT_ITAB"]');
  assert.deepStrictEqual(getTemplateTableRows(sortTable), [
    ["SORT", "lt_rows"],
    ["BY", "col1"],
    ["BY", "col2"]
  ]);

  const modifyTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="MODIFY_ITAB"]');
  assert.deepStrictEqual(getTemplateTableRows(modifyTable), [
    ["MODIFY", "lt_rows"],
    ["FROM", "ls_row"],
    ["TRANSPORTING", "col1"],
    ["TRANSPORTING", "col2"]
  ]);

  dom.window.close();
}

async function assertTemplateRowDescriptionEditsLocalLoopDecl() {
  const source = [
    "PERFORM frm_main.",
    "FORM frm_main.",
    "  DATA lt_abc TYPE TABLE OF string. \"Table local",
    "  DATA ls_abc TYPE string. \"Row local",
    "  LOOP AT lt_abc INTO ls_abc.",
    "  ENDLOOP.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  let loopTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="LOOP_AT_ITAB"]');
  assert(loopTable, "Expected the source-shaped FORM to render its LOOP template.");
  let modal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(loopTable, "Table local"));
  const modalText = String(modal.textContent || "");
  assert(!modalText.includes("Khong tim thay decl cho o nay."), "Expected the LOOP table row to retain its declaration target.");
  assert(modalText.includes("lt_abc"), "Expected the LOOP table row to target lt_abc.");
  assert(!modalText.includes("ls_abc"), "Expected the LOOP table row not to target the INTO declaration.");

  const tableDecl = (state.data && Array.isArray(state.data.decls) ? state.data.decls : [])
    .find((decl) => String(decl && decl.name || "") === "lt_abc");
  assert(tableDecl, "Expected the parser result to contain the local table declaration.");
  const tableDeclKey = getDeclOverrideStorageKeyFromRuntime(window, tableDecl);

  await saveTemplateCellDescription(window, modal, "Updated list");
  const storedOverride = state.descOverrides[tableDeclKey];
  assert.strictEqual(
    typeof storedOverride === "object" ? String(storedOverride.text || "") : String(storedOverride || ""),
    "Updated list",
    "Expected Save to persist the exact local table override."
  );
  loopTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="LOOP_AT_ITAB"]');
  assert(findTemplateCellByText(loopTable, "Updated list"), "Expected Template Preview to refresh after Save.");
  modal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(loopTable, "Updated list"));
  await saveTemplateCellDescription(window, modal, "");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, tableDeclKey), false, "Expected clearing the description to remove its override.");

  loopTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="LOOP_AT_ITAB"]');
  assert(findTemplateCellByText(loopTable, "Table local"), "Expected clearing the override to restore the code description.");
  const intoModal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(loopTable, "Row local"));
  const intoModalText = String(intoModal.textContent || "");
  assert(intoModalText.includes("ls_abc"), "Expected the INTO row to target ls_abc.");
  assert(!intoModalText.includes("lt_abc"), "Expected the INTO row not to target the table declaration.");

  dom.window.close();
}

async function assertTemplateRowDescriptionKeepsNestedPerformTrace() {
  const source = [
    "DATA gv_root_one TYPE string. \"Root one",
    "DATA gv_root_two TYPE string. \"Root two",
    "PERFORM frm_outer USING gv_root_one gv_root_two.",
    "PERFORM frm_literal USING 'X'.",
    "FORM frm_outer USING iv_outer_one TYPE string iv_outer_two TYPE string.",
    "  PERFORM frm_inner USING iv_outer_one iv_outer_two.",
    "ENDFORM.",
    "FORM frm_inner USING iv_inner_one TYPE string iv_inner_two TYPE string.",
    "  CLEAR iv_inner_one.",
    "ENDFORM.",
    "FORM frm_literal USING iv_literal TYPE string.",
    "  CLEAR iv_literal.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const performTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="PERFORM"]'));
  let nestedTable = performTables.find((table) => getTemplateTableRows(table).some((row) => row.includes("frm_inner")));
  assert(nestedTable, "Expected the nested PERFORM template table.");
  const rootTwoCell = findTemplateCellByText(nestedTable, "Root two");
  assert(rootTwoCell, "Expected Root two cell in nested PERFORM.");
  const cellCandidates = rootTwoCell.__templateCellMeta && Array.isArray(rootTwoCell.__templateCellMeta.declCandidates)
    ? rootTwoCell.__templateCellMeta.declCandidates
    : [];
  assert(cellCandidates.length > 1, "Expected the traced PERFORM row to keep the full decl chain in cell meta.");
  assert(
    cellCandidates.some((decl) => String(decl && decl.name || "").toLowerCase() === "gv_root_two"),
    "Expected chain to include gv_root_two."
  );
  assert(
    cellCandidates.some((decl) => String(decl && decl.name || "").toLowerCase() === "iv_outer_two"),
    "Expected chain to include iv_outer_two."
  );
  assert(
    !cellCandidates.some((decl) => {
      const name = String(decl && decl.name || "").toLowerCase();
      return name === "gv_root_one" || name === "iv_outer_one";
    }),
    "Expected the second PERFORM row not to inherit targets from the first row."
  );

  let modal = await openTemplateCellDescriptionTab(window, rootTwoCell);
  assert(
    !modal.querySelector("select"),
    `Expected a single PERFORM call chain not to show Description Target select. Keys: ${cellCandidates.map((decl) => getDeclOverrideStorageKeyFromRuntime(window, decl)).join(", ")}`
  );
  assert(String(modal.textContent || "").includes("gv_root_two"), "Expected Description tab to show the root decl label.");

  await saveTemplateCellDescription(window, modal, "Root two edited");
  const rootTwoDecl = cellCandidates.find((decl) => String(decl && decl.name || "").toLowerCase() === "gv_root_two");
  const rootTwoKey = getDeclOverrideStorageKeyFromRuntime(window, rootTwoDecl);
  assert(rootTwoKey, "Expected a storage key for gv_root_two.");
  const storedRoot = state.descOverrides[rootTwoKey];
  assert.strictEqual(
    typeof storedRoot === "object" ? String(storedRoot.text || "") : String(storedRoot || ""),
    "Root two edited",
    "Expected save to persist the root declaration override."
  );
  for (const decl of cellCandidates) {
    assert.strictEqual(
      getDeclOverrideStorageKeyFromRuntime(window, decl),
      rootTwoKey,
      "Expected every cloned declaration in the PERFORM chain to share the root override key."
    );
  }
  const globalFormParam = (state.data.decls || []).find((decl) => String(decl && decl.name || "").toLowerCase() === "iv_outer_two");
  const globalFormParamKey = getDeclOverrideStorageKeyFromRuntime(window, globalFormParam);
  assert.strictEqual(
    Object.prototype.hasOwnProperty.call(state.descOverrides || {}, globalFormParamKey),
    false,
    `Expected global FORM_PARAM ${globalFormParamKey} to stay free of root overrides.`
  );

  nestedTable = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="PERFORM"]'))
    .find((table) => getTemplateTableRows(table).some((row) => row.includes("frm_inner")));
  assert.deepStrictEqual(getTemplateTableRows(nestedTable), [
    ["PERFORM", "frm_inner"],
    ["USING", "Root one"],
    ["USING", "Root two edited"]
  ]);

  const literalTable = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="PERFORM"]'))
    .find((table) => getTemplateTableRows(table).some((row) => row.includes("frm_literal")));
  assert(literalTable, "Expected the literal PERFORM template table.");
  const literalCell = findTemplateCellByText(literalTable, "'X'");
  assert.strictEqual(literalCell && literalCell.__templateCellMeta && literalCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");
  modal = await openTemplateCellDescriptionTab(window, literalCell);
  assert(!String(modal.textContent || "").includes("Khong tim thay decl cho o nay."), "Expected the generic missing-declaration message to be replaced.");
  const literalTextarea = modal.querySelector("input.description-input[type=text]");
  assert(literalTextarea && literalTextarea.disabled, "Expected the literal Description input to stay disabled.");

  dom.window.close();
}

async function assertTemplatePerformSourceEditUsesSharedRoot() {
  const source = [
    'DATA gs_request TYPE string. "Request"',
    'DATA gs_preview TYPE string. "Preview request"',
    "PERFORM frm_validate_request USING gs_request.",
    "PERFORM frm_validate_request USING gs_preview.",
    "PERFORM frm_validate_request USING gs_request.",
    "FORM frm_validate_request USING iv_request TYPE string.",
    "  CLEAR iv_request.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const registry = state.performSourceRegistry;
  assert(registry && typeof registry.selectCandidate === "function", "Expected PERFORM source registry.");
  const candidates = registry.candidatesByFormUpper.get("FRM_VALIDATE_REQUEST") || [];
  assert.strictEqual(candidates.length, 3, "Expected three PERFORM sources for frm_validate_request.");

  assert(
    window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", candidates[2].key),
    "Expected switch to source 3."
  );
  await waitForViewerUi(window);

  const findClearChainCell = (rootName) => Array.from(els.templatePreviewOutput.querySelectorAll("td")).find((cell) => {
    const declCandidates = cell && cell.__templateCellMeta && Array.isArray(cell.__templateCellMeta.declCandidates)
      ? cell.__templateCellMeta.declCandidates
      : [];
    return String(cell && cell.textContent || "").trim().toUpperCase() !== "CLEAR"
      && declCandidates.length > 1
      && declCandidates.some((decl) => String(decl && decl.name || "").toLowerCase() === "iv_request")
      && declCandidates.some((decl) => String(decl && decl.name || "").toLowerCase() === rootName);
  });

  let clearCell = findClearChainCell("gs_request");
  assert(clearCell, "Expected expanded CLEAR cell with gs_request + iv_request chain under source 3.");
  const sourceThreeDecls = clearCell.__templateCellMeta.declCandidates;
  const sourceThreeKeys = new Set(sourceThreeDecls.map((decl) => getDeclOverrideStorageKeyFromRuntime(window, decl)));
  assert.strictEqual(sourceThreeKeys.size, 1, "Expected every declaration in one PERFORM chain to share one root key.");
  const sourceThreeKey = Array.from(sourceThreeKeys)[0];
  assert.strictEqual(sourceThreeKey, "GLOBAL:GS_REQUEST", "Expected every source using the same root declaration to share its root key.");

  const modal = await openTemplateCellDescriptionTab(window, clearCell);
  assert(!modal.querySelector("select.template-config-json"), "Expected no Description Target select for PERFORM chain.");
  await saveTemplateCellDescription(window, modal, "Shared root");

  const requestDecl = (state.data.decls || []).find((decl) => String(decl && decl.name || "").toLowerCase() === "gs_request");
  const previewDecl = (state.data.decls || []).find((decl) => String(decl && decl.name || "").toLowerCase() === "gs_preview");
  const formalDecl = (state.data.decls || []).find((decl) => String(decl && decl.name || "").toLowerCase() === "iv_request");
  assert.strictEqual(String(state.descOverrides[sourceThreeKey] || ""), "Shared root", "Expected the shared root override.");
  assert.strictEqual(
    getDeclOverrideStorageKeyFromRuntime(window, requestDecl),
    sourceThreeKey,
    "Expected the source clone and root declaration to share one key."
  );
  assert.notStrictEqual(
    getDeclOverrideStorageKeyFromRuntime(window, previewDecl),
    sourceThreeKey,
    "Expected a distinct root declaration to use a distinct key."
  );
  assert.strictEqual(String(state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, requestDecl)] || ""), "Shared root");
  for (const globalDecl of [previewDecl, formalDecl]) {
    const globalKey = getDeclOverrideStorageKeyFromRuntime(window, globalDecl);
    assert.strictEqual(
      Object.prototype.hasOwnProperty.call(state.descOverrides || {}, globalKey),
      false,
      `Expected distinct declaration ${globalKey} to stay untouched.`
    );
  }

  assert(
    window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", candidates[0].key),
    "Expected switch to source 1."
  );
  await waitForViewerUi(window);
  clearCell = findClearChainCell("gs_request");
  const sourceOneKey = getDeclOverrideStorageKeyFromRuntime(window, clearCell.__templateCellMeta.declCandidates[0]);
  assert.strictEqual(sourceOneKey, sourceThreeKey, "Expected source 1 and source 3 to share the same root declaration key.");
  assert(String(clearCell.textContent || "").includes("Shared root"), "Expected source 1 to use the shared root description.");

  assert(window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", candidates[1].key));
  await waitForViewerUi(window);
  clearCell = findClearChainCell("gs_preview");
  assert(clearCell, "Expected source 2 to trace the preview request.");
  assert(!String(clearCell.textContent || "").includes("Shared root"), "Expected a distinct root description to stay isolated.");
  assert(String(clearCell.textContent || "").includes("Preview request"), "Expected the distinct root to retain its code description.");

  assert(window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", candidates[2].key));
  await waitForViewerUi(window);
  clearCell = findClearChainCell("gs_request");
  const returnedSourceThreeDecl = clearCell.__templateCellMeta.declCandidates[0];
  assert(
    String(clearCell.textContent || "").includes("Shared root"),
    `Expected the shared root override to return after source switching. Text=${String(clearCell.textContent || "")} Key=${getDeclOverrideStorageKeyFromRuntime(window, returnedSourceThreeDecl)} Effective=${window.AbapViewerRuntime.api.getEffectiveDeclDesc(returnedSourceThreeDecl)}`
  );

  els.parseBtn.click();
  await waitForViewerUi(window);
  const reparsedCandidates = state.performSourceRegistry.candidatesByFormUpper.get("FRM_VALIDATE_REQUEST") || [];
  assert(window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", reparsedCandidates[2].key));
  await waitForViewerUi(window);
  clearCell = findClearChainCell("gs_request");
  assert(String(clearCell.textContent || "").includes("Shared root"), "Expected identical reparse to restore the shared root override.");

  const clearModal = await openTemplateCellDescriptionTab(window, clearCell);
  await saveTemplateCellDescription(window, clearModal, "");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides || {}, sourceThreeKey), false, "Expected clear to remove the shared root key.");
  clearCell = findClearChainCell("gs_request");
  assert(!String(clearCell.textContent || "").includes("Shared root"), "Expected clearing one source to clear the shared root everywhere.");

  assert(
    window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", candidates[0].key),
    "Expected switch to source 1 after clearing."
  );
  await waitForViewerUi(window);
  clearCell = findClearChainCell("gs_request");
  assert(!String(clearCell.textContent || "").includes("Shared root"), "Expected source 1 to observe the shared root clear.");

  assert(
    window.AbapViewerRuntime.api.selectPerformSourceCandidate("FRM_VALIDATE_REQUEST", candidates[1].key),
    "Expected switch to source 2 after clearing."
  );
  await waitForViewerUi(window);
  clearCell = findClearChainCell("gs_preview");
  assert(String(clearCell.textContent || "").includes("Preview request"), "Expected the distinct root to remain unchanged after clearing.");

  dom.window.close();
}

async function assertTemplateRowDescriptionTargetsExactConditionDecls() {
  const source = [
    "DATA gv_a TYPE string. \"A",
    "DATA gv_b TYPE string. \"B",
    "DATA lt_rows TYPE TABLE OF string.",
    "DATA ls_row TYPE string.",
    "READ TABLE lt_rows WITH KEY rk1 = gv_a rk2 = gv_b INTO ls_row.",
    "SELECT col1 FROM dbtab INTO TABLE @lt_rows WHERE wk1 = @gv_a AND wk2 = @gv_b."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  let readTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  assert(readTable, "Expected the READ TABLE condition template.");
  const readLeftRk2 = findTemplateCellByText(readTable, "rk2");
  assert(readLeftRk2, "Expected READ TABLE second-clause left operand.");
  assert.strictEqual(
    readLeftRk2.__templateCellMeta && readLeftRk2.__templateCellMeta.sourcePath,
    "extras.readTable.conditions[1].leftOperandDecl.finalDesc"
  );
  const readLeftRk1 = findTemplateCellByText(readTable, "rk1");
  assert(readLeftRk1, "Expected READ TABLE first-clause left operand.");
  const readKey1 = getDeclOverrideStorageKeyFromRuntime(window, readLeftRk1.__templateCellMeta.declCandidates[0]);
  const readKey2 = getDeclOverrideStorageKeyFromRuntime(window, readLeftRk2.__templateCellMeta.declCandidates[0]);
  assert.notStrictEqual(readKey1, readKey2, "Expected READ TABLE clause left operands to use distinct storage keys.");

  const readModal = await openTemplateCellDescriptionTab(window, readLeftRk2);
  const readModalText = String(readModal.textContent || "");
  assert(readModalText.includes("rk2"), "Expected READ TABLE second row to target rk2.");
  assert(!readModalText.includes("rk1"), "Expected READ TABLE second row not to target rk1.");
  await saveTemplateCellDescription(window, readModal, "rk2 edited");
  assert.strictEqual(String(state.descOverrides[readKey2] || ""), "rk2 edited");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, readKey1), false);
  readTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  assert(findTemplateCellByText(readTable, "rk1"), "Expected READ TABLE first left operand unchanged.");
  assert(findTemplateCellByText(readTable, "rk2 edited"), "Expected only READ TABLE second left operand refreshed.");

  let selectTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SELECT"]');
  assert(selectTable, "Expected the SELECT condition template.");
  const selectLeftWk2 = findTemplateCellByText(selectTable, "wk2");
  assert(selectLeftWk2, "Expected SELECT second WHERE left operand.");
  assert.strictEqual(
    selectLeftWk2.__templateCellMeta && selectLeftWk2.__templateCellMeta.sourcePath,
    "extras.select.whereConditions[1].leftOperandDecl.finalDesc"
  );
  const selectLeftWk1 = findTemplateCellByText(selectTable, "wk1");
  assert(selectLeftWk1, "Expected SELECT first WHERE left operand.");
  const selectKey1 = getDeclOverrideStorageKeyFromRuntime(window, selectLeftWk1.__templateCellMeta.declCandidates[0]);
  const selectKey2 = getDeclOverrideStorageKeyFromRuntime(window, selectLeftWk2.__templateCellMeta.declCandidates[0]);
  assert.notStrictEqual(selectKey1, selectKey2, "Expected SELECT WHERE clause left operands to use distinct storage keys.");
  assert.notStrictEqual(selectKey2, readKey2, "Expected SELECT and READ synthetic condition keys to stay distinct.");

  const selectModal = await openTemplateCellDescriptionTab(window, selectLeftWk2);
  await saveTemplateCellDescription(window, selectModal, "wk2 edited");
  assert.strictEqual(String(state.descOverrides[selectKey2] || ""), "wk2 edited");
  assert.strictEqual(String(state.descOverrides[readKey2] || ""), "rk2 edited", "Expected READ override to stay isolated.");
  selectTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SELECT"]');
  assert(findTemplateCellByText(selectTable, "wk1"), "Expected SELECT first WHERE left operand unchanged.");
  assert(findTemplateCellByText(selectTable, "wk2 edited"), "Expected only SELECT second WHERE left operand refreshed.");

  const selectRightB = findTemplateCellByText(selectTable, "@B");
  assert(selectRightB, "Expected SELECT WHERE right operand for @gv_b.");
  assert.strictEqual(
    selectRightB.__templateCellMeta && selectRightB.__templateCellMeta.status,
    "editable",
    "Expected SELECT WHERE right operand to stay editable."
  );
  assert.strictEqual(
    selectRightB.__templateCellMeta.sourcePath,
    "extras.select.whereConditions[1].rightOperandDecl.finalDesc"
  );

  dom.window.close();
}

async function assertCompoundConditionDescriptionsRoundTripBetweenDataAndTemplate() {
  const source = [
    'DATA gv_left TYPE string. "Left code',
    'DATA gv_right TYPE string. "Right code',
    'DATA gv_third TYPE string. "Third code',
    'DATA gv_fourth TYPE string. "Fourth code',
    "IF gv_left = gv_right + gv_third AND gv_fourth = gv_left.",
    "ENDIF."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;

  const dataTab = async () => {
    els.rightTabDescBtn.click();
    await waitForViewerUi(window);
  };
  const templateTab = async () => {
    els.rightTabTemplateBtn.click();
    runtime.api.renderTemplatePreview();
    await waitForViewerUi(window);
  };
  const dataRow = (name) => findDataDeclRow(findDataDeclGroup(els, "GLOBAL"), name);
  const editData = async (name, text) => {
    await dataTab();
    const row = dataRow(name);
    assert(row, `Expected Data row for ${name}.`);
    row.querySelector('button[data-action="edit-description"]').click();
    await waitForViewerUi(window);
    els.editDesc.value = text;
    els.editSaveBtn.click();
    await waitForViewerUi(window);
  };
  const clearData = async (name) => {
    await dataTab();
    const row = dataRow(name);
    assert(row, `Expected Data row for ${name}.`);
    row.querySelector('button[data-action="edit-description"]').click();
    await waitForViewerUi(window);
    els.editClearBtn.click();
    await waitForViewerUi(window);
  };
  const conditionTable = () => els.templatePreviewOutput.querySelector('table[data-object-type="IF"]');

  await editData("gv_left", "Left via Data");
  await editData("gv_right", "Right via Data");
  await templateTab();
  let table = conditionTable();
  assert(table, "Expected the compound IF Template table.");
  assert(findTemplateCellByText(table, "Left via Data"), "Expected Data edit of the first condition left operand in Template.");
  const firstRight = findTemplateCellByText(table, "Right via Data + Third code");
  assert(firstRight, "Expected multiple fields on one condition side to render as one editable expression.");
  assert.strictEqual(
    firstRight.__templateCellMeta.declCandidates.map((decl) => decl.name).join("|"),
    "gv_right|gv_third",
    "Expected one condition side to expose every expression declaration candidate."
  );

  const secondLeft = findTemplateCellByText(table, "Fourth code");
  const leftCells = Array.from(table.querySelectorAll("td"))
    .filter((cell) => String(cell.textContent || "").trim() === "Left via Data");
  const secondRight = leftCells[1];
  assert(secondLeft && secondRight, "Expected both operands of the second compound condition clause.");
  assert.strictEqual(
    secondLeft.__templateCellMeta.declCandidates.map((decl) => decl.name).join("|"),
    "gv_fourth",
    "Expected the second left operand to expose only its own declaration candidate."
  );
  assert.strictEqual(
    secondRight.__templateCellMeta.declCandidates.map((decl) => decl.name).join("|"),
    "gv_left",
    "Expected the second right operand to expose only its own declaration candidate."
  );

  let modal = await openTemplateCellDescriptionTab(window, firstRight);
  const selector = modal.querySelector("select");
  assert(selector && selector.options.length === 2, "Expected a selector for the two fields on the first condition right side.");
  selector.value = "1";
  selector.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  const thirdDescription = modal.querySelector("input.description-input[type=text]");
  assert(thirdDescription && thirdDescription.value === "Third code", "Expected selecting the second condition candidate to load gv_third.");
  thirdDescription.value = "Third via Template";
  thirdDescription.dispatchEvent(new window.Event("input", { bubbles: true }));
  modal.querySelector("button").click();
  await waitForViewerUi(window);
  await dataTab();
  let row = dataRow("gv_third");
  assert(row.querySelector('[data-column="effective-description"]').textContent.includes("Third via Template"),
    "Expected selecting and editing the second field on one condition side to reach Data.");

  await templateTab();
  table = conditionTable();
  modal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(table, "Right via Data + Third via Template"));
  const clearSelector = modal.querySelector("select");
  clearSelector.value = "1";
  clearSelector.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  const clearDescription = modal.querySelector("input.description-input[type=text]");
  clearDescription.value = "";
  clearDescription.dispatchEvent(new window.Event("input", { bubbles: true }));
  modal.querySelector("button").click();
  await waitForViewerUi(window);
  await dataTab();
  row = dataRow("gv_third");
  assert(!row.querySelector('[data-column="effective-description"]').textContent.includes("Third via Template"),
    "Expected clearing the selected second field to restore its code description in Data.");
  assert(dataRow("gv_right").textContent.includes("Right via Data"),
    "Expected clearing the selected second field not to clear the first field on the same condition side.");

  await clearData("gv_left");
  await templateTab();
  table = conditionTable();
  assert(findTemplateCellByText(table, "Left code"), "Expected Data clear to restore the first condition left code description in Template.");
  assert(findTemplateCellByText(table, "Right via Data + Third code"), "Expected clearing one compound-condition operand not to clear its sibling.");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, "GLOBAL:GV_LEFT"), false);

  dom.window.close();
}

async function assertExpressionStructCandidatesKeepDistinctKeysAndCopy() {
  const source = [
    "DATA: BEGIN OF alpha,",
    'zip TYPE i, "Alpha zip',
    "END OF alpha.",
    "DATA: BEGIN OF beta,",
    'zip TYPE i, "Beta zip',
    "END OF beta.",
    "DATA result TYPE i.",
    "result = alpha-zip + beta-zip.",
    "WRITE |{ alpha-zip }/{ beta-zip }|."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const alpha = state.data.decls.find((decl) => decl.name === "alpha-zip");
  const beta = state.data.decls.find((decl) => decl.name === "beta-zip");
  assert(alpha && beta, "Expected both same-leaf structure fields in Data.");
  const alphaKey = getDeclOverrideStorageKeyFromRuntime(window, alpha);
  const betaKey = getDeclOverrideStorageKeyFromRuntime(window, beta);
  assert(alphaKey && betaKey && alphaKey !== betaKey, "Expected structure-field override keys to include distinct roots.");
  state.descOverrides[alphaKey] = "Alpha edited";
  state.descOverrides[betaKey] = "Beta edited";

  els.rightTabTemplateBtn.click();
  runtime.api.renderTemplatePreview();
  await waitForViewerUi(window);
  const assignmentTable = els.templatePreviewOutput.querySelector('table[data-object-type="ASSIGNMENT"]');
  assert(assignmentTable, "Expected the structure expression assignment Template.");
  const expressionCell = findTemplateCellByText(assignmentTable, "alpha-Alpha edited + beta-Beta edited");
  assert(expressionCell, "Expected both structure-field descriptions in the expression Template cell.");
  assert.strictEqual(
    expressionCell.__templateCellMeta.declCandidates.map((decl) => decl.name).join("|"),
    "alpha-zip|beta-zip",
    "Expected an expression cell to expose both same-leaf structure fields."
  );

  const writeTable = els.templatePreviewOutput.querySelector('table[data-object-type="WRITE"]');
  const writeCell = findTemplateCellByText(writeTable, "|{ alpha-Alpha edited }/{ beta-Beta edited }|");
  assert(writeCell, "Expected WRITE string interpolation to resolve both structure-field descriptions.");
  assert.strictEqual(
    writeCell.__templateCellMeta.declCandidates.map((decl) => decl.name).join("|"),
    "alpha-zip|beta-zip",
    "Expected WRITE interpolation to retain both editable structure-field candidates."
  );

  const modal = await openTemplateCellDescriptionTab(window, expressionCell);
  const selector = modal.querySelector("select");
  assert(selector && selector.options.length === 2, "Expected a candidate selector for same-leaf structure fields.");
  assert.deepStrictEqual(Array.from(selector.options, (option) => option.textContent), [
    "alpha-zip @ GLOBAL",
    "beta-zip @ GLOBAL"
  ]);
  selector.value = "1";
  selector.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  const itemArea = modal.querySelectorAll("input.description-input[type=text]")[1];
  assert(itemArea && itemArea.value === "Beta edited", "Expected selecting beta to load only beta's struct-field item description.");
  itemArea.value = "Beta selected";
  itemArea.dispatchEvent(new window.Event("input", { bubbles: true }));
  modal.querySelector('button').click();
  await waitForViewerUi(window);
  assert.strictEqual(String(state.descOverrides[betaKey] || ""), "Beta selected");
  assert.strictEqual(String(state.descOverrides[alphaKey] || ""), "Alpha edited");

  const items = runtime.services.template.getRenderableObjectListForTemplate();
  const assignmentIndex = items.findIndex(({ obj }) => obj && obj.objectType === "ASSIGNMENT");
  assert(assignmentIndex >= 0, "Expected a copyable assignment Template item.");
  const payload = runtime.api.buildTemplateCollectionCopyPayload(items, [assignmentIndex], state.templateConfig, true);
  assert(payload && payload.text.includes("alpha-Alpha edited + beta-Beta selected"), "Expected copied Template text to include both selected expression descriptions.");

  const refreshedAssignment = els.templatePreviewOutput.querySelector('table[data-object-type="ASSIGNMENT"]');
  const selectedCell = findTemplateCellByText(refreshedAssignment, "alpha-Alpha edited + beta-Beta selected");
  const clearModal = await openTemplateCellDescriptionTab(window, selectedCell);
  const clearSelector = clearModal.querySelector("select");
  clearSelector.value = "1";
  clearSelector.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  const clearItemArea = clearModal.querySelectorAll("input.description-input[type=text]")[1];
  clearItemArea.value = "";
  clearItemArea.dispatchEvent(new window.Event("input", { bubbles: true }));
  clearModal.querySelector('button').click();
  await waitForViewerUi(window);
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, betaKey), false, "Expected clearing the selected beta item to remove only beta's override.");
  assert.strictEqual(String(state.descOverrides[alphaKey] || ""), "Alpha edited");
  assert(findTemplateCellByText(els.templatePreviewOutput.querySelector('table[data-object-type="ASSIGNMENT"]'), "alpha-Alpha edited + beta-Beta zip"),
    "Expected clearing beta to retain alpha's expression description and restore beta's code description.");

  dom.window.close();
}

async function assertBetweenConditionTemplateBindsBothBounds() {
  const source = [
    "DATA lv_value TYPE i.",
    "DATA lv_low TYPE i.",
    "DATA lv_high TYPE i.",
    "DATA lv_other TYPE i.",
    "DATA lv_expected TYPE i.",
    "IF lv_value BETWEEN lv_low AND lv_high AND lv_other = lv_expected.",
    "ENDIF."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const ifObject = (Array.isArray(state.renderObjects) ? state.renderObjects : [])
    .find((object) => object && object.objectType === "IF");
  const range = ifObject && ifObject.extras && ifObject.extras.ifCondition
    && ifObject.extras.ifCondition.conditions && ifObject.extras.ifCondition.conditions[0];
  assert(range && range.lowerOperandDecl && range.upperOperandDecl, "Expected both BETWEEN bound declarations.");
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, range.lowerOperandDecl)] = "Lower bound";
  state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, range.upperOperandDecl)] = "Upper bound";

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);
  const ifTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="IF"]');
  assert(ifTable, "Expected the IF range template preview table.");
  const rightCell = findTemplateCellByText(ifTable, "Lower bound AND Upper bound");
  assert(rightCell, "Expected the default right-operand row to render both BETWEEN bounds.");
  const candidates = rightCell.__templateCellMeta && rightCell.__templateCellMeta.declCandidates;
  assert(Array.isArray(candidates), "Expected condition row declaration candidates.");
  assert(candidates.some((decl) => decl && decl.name === "lv_low"), "Expected lower bound to be editable from the condition row.");
  assert(candidates.some((decl) => decl && decl.name === "lv_high"), "Expected upper bound to be editable from the condition row.");
  dom.window.close();
}

async function assertTemplateAppendDeclaredOperandsPreferRealDeclarations() {
  const source = [
    "DATA a TYPE i. \"Real A",
    "DATA b TYPE STANDARD TABLE OF i. \"Real B",
    "APPEND a TO b."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert(appendTable, "Expected the declared APPEND template table.");
  const sourceCell = findTemplateCellByText(appendTable, "Real A");
  assert(sourceCell, "Expected the declared APPEND source description.");
  const candidates = sourceCell.__templateCellMeta && sourceCell.__templateCellMeta.declCandidates;
  assert(Array.isArray(candidates) && candidates.length > 0, "Expected declared APPEND source provenance.");
  assert.strictEqual(String(candidates[0].name || ""), "a");
  assert.notStrictEqual(String(candidates[0].objectType || "").toUpperCase(), "PATH_DECL", "Expected the real declaration before any Viewer fallback.");

  const realDecl = (Array.isArray(state.data && state.data.decls) ? state.data.decls : [])
    .find((decl) => String(decl && decl.name || "") === "a");
  assert(realDecl, "Expected the parser declaration for a.");
  const realKey = getDeclOverrideStorageKeyFromRuntime(window, realDecl);
  const modal = await openTemplateCellDescriptionTab(window, sourceCell);
  await saveTemplateCellDescription(window, modal, "Real A edited");
  assert.strictEqual(String(state.descOverrides[realKey] || ""), "Real A edited", "Expected a declared APPEND source to retain its real declaration key.");

  dom.window.close();
}

async function assertTemplateAppendUnboundOperandsUseCanonicalTargets() {
  const dom = await renderFixture("APPEND a TO b.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const legacySourceKey = "PATH:OBJECTS/OBJECT[1]/VALUES/WHAT/DECL:A";
  state.descOverrides[legacySourceKey] = "Legacy A";
  runtime.api.renderTemplatePreview();

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  let appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert(appendTable, "Expected the APPEND template table.");
  let sourceModal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(appendTable, "Legacy A"));
  assert(!String(sourceModal.textContent || "").includes("Khong tim thay decl cho o nay."), "Expected unbound APPEND source a to stay editable.");
  assert(String(sourceModal.textContent || "").includes("a"), "Expected APPEND source cell to target a.");
  assert(!String(sourceModal.textContent || "").includes("b @"), "Expected APPEND source cell not to target b.");

  const sourceKey = "PATH:OBJECT:1/VALUES/WHAT/DECL:A";
  const targetKey = "PATH:OBJECT:1/VALUES/TO/DECL:B";
  await saveTemplateCellDescription(window, sourceModal, "Source A");
  assert.strictEqual(String(state.descOverrides[sourceKey] || ""), "Source A", "Expected APPEND source to save under the canonical PATH_DECL key.");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, legacySourceKey), false, "Expected canonical Save to remove the legacy Template alias.");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, targetKey), false, "Expected editing a not to modify b.");

  appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert(findTemplateCellByText(appendTable, "Source A"), "Expected Template to refresh the APPEND source override.");
  sourceModal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(appendTable, "Source A"));
  await saveTemplateCellDescription(window, sourceModal, "");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, sourceKey), false, "Expected clearing a to remove its canonical override.");

  state.descOverrides[legacySourceKey] = "Legacy clear";
  runtime.api.renderTemplatePreview();
  appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  sourceModal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(appendTable, "Legacy clear"));
  await saveTemplateCellDescription(window, sourceModal, "");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, legacySourceKey), false, "Expected Clear to remove the legacy Template alias without resurfacing it.");

  appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  const targetModal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(appendTable, "b"));
  assert(String(targetModal.textContent || "").includes("b"), "Expected APPEND target cell to target b.");
  await saveTemplateCellDescription(window, targetModal, "Target B");
  assert.strictEqual(String(state.descOverrides[targetKey] || ""), "Target B", "Expected APPEND target to save under its own canonical PATH_DECL key.");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, sourceKey), false, "Expected editing b not to recreate a.");

  dom.window.close();
}

async function assertLegacyPathAliasUsesSourceShapedTemplateIndex() {
  const source = [
    "PERFORM f.",
    "APPEND a TO b.",
    "FORM f.",
    "  CLEAR x.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const legacySourceKey = "PATH:OBJECTS/OBJECT[2]/VALUES/WHAT/DECL:A";

  const templateService = runtime && runtime.services ? runtime.services.template : null;
  const templateItems = templateService && typeof templateService.getRenderableObjectListForTemplate === "function"
    ? templateService.getRenderableObjectListForTemplate()
    : [];
  const appendIndex = templateItems.findIndex((item) => item && item.obj && item.obj.objectType === "APPEND");
  assert.strictEqual(appendIndex, 1, "Expected APPEND to stay before the later FORM definition in Template order.");

  state.descOverrides[legacySourceKey] = "Legacy shifted A";
  runtime.api.renderTemplatePreview();

  const appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert(findTemplateCellByText(appendTable, "Legacy shifted A"), "Expected Template to resolve the source-shaped legacy alias.");

  dom.window.close();
}

async function assertTemplateAppendLiteralKeepsOnlyTargetEditable() {
  const dom = await renderFixture("APPEND 'X' TO b.");
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert(appendTable, "Expected the literal APPEND template table.");
  const literalCell = findTemplateCellByText(appendTable, "'X'");
  assert(literalCell, "Expected the literal APPEND source cell.");
  assert.strictEqual(literalCell.__templateCellMeta && literalCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");
  const literalModal = await openTemplateCellDescriptionTab(window, literalCell);
  const literalTextarea = literalModal.querySelector("input.description-input[type=text]");
  assert(literalTextarea && literalTextarea.disabled, "Expected the literal APPEND source to stay locked.");

  const targetCell = findTemplateCellByText(appendTable, "b");
  assert(targetCell, "Expected the APPEND target cell.");
  assert.strictEqual(targetCell.__templateCellMeta && targetCell.__templateCellMeta.status, "editable");
  assert.strictEqual(targetCell.__templateCellMeta && targetCell.__templateCellMeta.reasonCode, "");
  assert.strictEqual(targetCell.__templateCellMeta && targetCell.__templateCellMeta.sourcePath, "operands.to.finalDesc");
  const targetModal = await openTemplateCellDescriptionTab(window, targetCell);
  const targetTextarea = targetModal.querySelector("input.description-input[type=text]");
  assert(targetTextarea && !targetTextarea.disabled, "Expected b to remain editable when APPEND source is a literal.");

  dom.window.close();

  const typedDom = await renderFixture("APPEND X'01' TO b.");
  const typedWindow = typedDom.window;
  const typedEls = typedWindow.AbapViewerRuntime.els;
  typedEls.rightTabTemplateBtn.click();
  await waitForViewerUi(typedWindow);
  const typedAppendTable = typedEls.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  const typedLiteralCell = findTemplateCellByText(typedAppendTable, "X'01'");
  assert(typedLiteralCell, "Expected the typed ABAP literal APPEND source cell.");
  assert.strictEqual(typedLiteralCell.__templateCellMeta && typedLiteralCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");
  assert.deepStrictEqual(Array.from(typedLiteralCell.__templateCellMeta.declCandidates || []), [], "Expected a typed ABAP literal not to create PATH_DECL.");
  const typedTargetCell = findTemplateCellByText(typedAppendTable, "b");
  assert(Array.isArray(typedTargetCell && typedTargetCell.__templateCellMeta && typedTargetCell.__templateCellMeta.declCandidates)
    && typedTargetCell.__templateCellMeta.declCandidates.length > 0, "Expected the APPEND target to remain editable beside a typed literal.");
  typedDom.window.close();

  const staticDom = await renderFixture("APPEND INITIAL LINE TO b.");
  const staticWindow = staticDom.window;
  const staticEls = staticWindow.AbapViewerRuntime.els;
  staticEls.rightTabTemplateBtn.click();
  await waitForViewerUi(staticWindow);
  const staticAppendTable = staticEls.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  const initialCell = findTemplateCellByText(staticAppendTable, "INITIAL");
  assert(initialCell, "Expected the APPEND INITIAL LINE marker.");
  assert.strictEqual(initialCell.__templateCellMeta && initialCell.__templateCellMeta.reasonCode, "NON_DECL_SCHEMA_VALUE");
  assert.deepStrictEqual(Array.from(initialCell.__templateCellMeta.declCandidates || []), [], "Expected INITIAL not to create a data declaration target.");
  staticDom.window.close();
}

async function assertTemplateIfArrayProvenanceIsPerRenderedLine() {
  const source = [
    "DATA a TYPE i. \"A",
    "DATA b TYPE i. \"B",
    "DATA c TYPE i. \"C",
    "DATA d TYPE i. \"D",
    "IF a = b OR c = d.",
    "ENDIF."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const ifTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="IF"]');
  assert(ifTable, "Expected the IF template table.");
  const secondLeftCell = findTemplateCellByText(ifTable, "C");
  assert(secondLeftCell, "Expected the second IF left operand row.");
  const modal = await openTemplateCellDescriptionTab(window, secondLeftCell);
  const modalText = String(modal.textContent || "");
  assert(modalText.includes("c"), "Expected the second IF line to target c.");
  assert(!modalText.includes("a @"), "Expected the second IF line not to inherit a.");
  assert.strictEqual(secondLeftCell.__templateCellMeta && secondLeftCell.__templateCellMeta.sourcePath, "extras.ifCondition.conditions[1].leftOperandDecl.finalDesc");

  await saveTemplateCellDescription(window, modal, "C edited");
  const refreshedIfTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="IF"]');
  assert(findTemplateCellByText(refreshedIfTable, "A"), "Expected the first IF left operand to stay unchanged.");
  assert(findTemplateCellByText(refreshedIfTable, "C edited"), "Expected only the second IF left operand to refresh.");

  dom.window.close();
}

async function assertTemplateIndexedAndCompositePlaceholdersKeepProvenance() {
  const dom = await renderFixture("APPEND a TO b.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;

  state.templateConfig.templates.APPEND = {
    _options: {
      hideEmptyRows: true,
      hideRowsWithoutValues: false,
      expandMultilineRows: true,
      squareCells: true,
      squareCellSize: 18
    },
    A1: { text: "{rows[0].finalDesc}" },
    U1: { text: "From {values.what.value} to {values.to.value}" },
    AO1: { text: "Static" },
    BI1: { text: "{values.missing.value}" }
  };
  runtime.api.renderTemplatePreview();
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert(appendTable, "Expected the custom APPEND template table.");
  const indexedCell = findTemplateCellByText(appendTable, "a");
  assert(indexedCell, "Expected indexed rows[0] output.");
  assert.strictEqual(indexedCell.__templateCellMeta && indexedCell.__templateCellMeta.sourcePath, "operands.what.finalDesc");
  const indexedModal = await openTemplateCellDescriptionTab(window, indexedCell);
  assert(String(indexedModal.textContent || "").includes("a"), "Expected indexed rows[0] to retain a provenance.");

  const compositeCell = findTemplateCellByText(appendTable, "From a to b");
  assert(compositeCell, "Expected the composite placeholder output.");
  const compositeModal = await openTemplateCellDescriptionTab(window, compositeCell);
  const targetSelect = compositeModal.querySelector("select");
  assert(targetSelect, "Expected composite placeholders to expose both targets.");
  const labels = Array.from(targetSelect.options, (option) => String(option.textContent || ""));
  assert(labels[0].includes("a"), "Expected the first placeholder target a to stay first.");
  assert(labels[1].includes("b"), "Expected the second placeholder target b to stay second.");
  assert.strictEqual(compositeCell.__templateCellMeta && compositeCell.__templateCellMeta.sourcePath, "values.what.value, values.to.value");

  const staticCell = appendTable.querySelector('td[data-template-range-key="AO1"]');
  assert(staticCell, "Expected the static custom template cell.");
  assert.strictEqual(staticCell.__templateCellMeta && staticCell.__templateCellMeta.reasonCode, "STATIC_TEXT");
  const staticModal = await openTemplateCellDescriptionTab(window, staticCell);
  assert(String(staticModal.textContent || "").includes("static text"), "Expected a clear static-text Description reason.");
  assert(staticModal.querySelector("input.description-input[type=text]").disabled, "Expected static text to stay non-editable.");
  const missingPathCell = appendTable.querySelector('td[data-template-range-key="BI1"]');
  assert(missingPathCell, "Expected the unresolved custom template cell.");
  assert.strictEqual(missingPathCell.__templateCellMeta && missingPathCell.__templateCellMeta.reasonCode, "UNRESOLVED_TEMPLATE_PATH");
  assert.strictEqual(missingPathCell.__templateCellMeta && missingPathCell.__templateCellMeta.sourcePath, "values.missing.value");
  const missingPathModal = await openTemplateCellDescriptionTab(window, missingPathCell);
  assert(String(missingPathModal.textContent || "").includes("Template path"), "Expected a clear unresolved-path Description reason.");
  assert(missingPathModal.querySelector("input.description-input[type=text]").disabled, "Expected an unresolved path to stay non-editable.");

  dom.window.close();
}

async function assertTemplateSemanticFallbacksUseStablePaths() {
  const source = [
    "PERFORM f USING x.",
    "CALL FUNCTION 'F' EXPORTING p = y.",
    "IF z = 1.",
    "ENDIF."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const performTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="PERFORM"]');
  assert(performTable, "Expected the unbound PERFORM template table.");
  const routineCell = findTemplateCellByText(performTable, "f");
  assert.strictEqual(routineCell && routineCell.__templateCellMeta && routineCell.__templateCellMeta.reasonCode, "NON_DECL_SCHEMA_VALUE");
  const performValueCell = findTemplateCellByText(performTable, "x");
  const performDecl = performValueCell && performValueCell.__templateCellMeta && performValueCell.__templateCellMeta.declCandidates[0];
  assert(performDecl, "Expected an unbound PERFORM parameter target.");
  assert.strictEqual(performValueCell.__templateCellMeta.reasonCode, "");
  assert.strictEqual(
    getDeclOverrideStorageKeyFromRuntime(window, performDecl),
    "PATH:OBJECT:1/EXTRAS/PERFORMCALL/USING/ITEM[1]/VALUEDECL:X"
  );

  const callTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="CALL_FUNCTION"]');
  assert(callTable, "Expected the unbound CALL FUNCTION template table.");
  const functionCell = findTemplateCellByText(callTable, "'F'");
  assert.strictEqual(functionCell && functionCell.__templateCellMeta && functionCell.__templateCellMeta.reasonCode, "NON_DECL_SCHEMA_VALUE");
  const callValueCell = findTemplateCellByText(callTable, "p = y");
  const callDecl = callValueCell && callValueCell.__templateCellMeta && callValueCell.__templateCellMeta.declCandidates[0];
  assert(callDecl, "Expected an unbound CALL parameter target.");
  assert.strictEqual(
    getDeclOverrideStorageKeyFromRuntime(window, callDecl),
    "PATH:OBJECT:2/EXTRAS/CALLFUNCTION/EXPORTING/ITEM[1]/VALUEDECL:Y"
  );

  const ifTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="IF"]');
  assert(ifTable, "Expected the unbound IF template table.");
  const conditionLeft = findTemplateCellByText(ifTable, "z");
  const conditionRight = findTemplateCellByText(ifTable, "1");
  assert(Array.isArray(conditionLeft && conditionLeft.__templateCellMeta && conditionLeft.__templateCellMeta.declCandidates)
    && conditionLeft.__templateCellMeta.declCandidates.length > 0, "Expected the existing condition synthetic target for z.");
  assert(Array.isArray(conditionRight && conditionRight.__templateCellMeta && conditionRight.__templateCellMeta.declCandidates)
    && conditionRight.__templateCellMeta.declCandidates.length > 0, "Expected the existing condition synthetic target for literal 1 to remain unchanged.");
  const conditionLeftDecl = conditionLeft.__templateCellMeta.declCandidates[0];
  const conditionLeftKey = "CONDITION:Z";
  assert.strictEqual(getDeclOverrideStorageKeyFromRuntime(window, conditionLeftDecl), conditionLeftKey, "Expected Template to keep the existing condition-operand synthetic key.");
  const conditionModal = await openTemplateCellDescriptionTab(window, conditionLeft);
  await saveTemplateCellDescription(window, conditionModal, "Z edited");
  assert.strictEqual(String(window.AbapViewerRuntime.state.descOverrides[conditionLeftKey] || ""), "Z edited");
  const refreshedIfTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="IF"]');
  assert(findTemplateCellByText(refreshedIfTable, "Z edited"), "Expected Template to refresh the same condition operand.");

  dom.window.close();
}

async function assertTemplateDirectSchemaPathsStayLocked() {
  const dom = await renderFixture("SELECT col FROM dbtab INTO TABLE out WHERE q = 1.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;

  state.templateConfig.templates.SELECT = {
    _options: {
      hideEmptyRows: true,
      hideRowsWithoutValues: false,
      expandMultilineRows: true,
      squareCells: true,
      squareCellSize: 18
    },
    A1: { text: "{extras.select.whereConditions.leftOperandDecl.finalDesc}" },
    U1: { text: "{values.fields.value}" },
    AO1: { text: "{values.from.value}" },
    BI1: { text: "{values.intoTable.value}" }
  };
  runtime.api.renderTemplatePreview();
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const selectTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SELECT"]');
  assert(selectTable, "Expected the custom SELECT template table.");
  const conditionCell = findTemplateCellByText(selectTable, "q");
  assert(Array.isArray(conditionCell && conditionCell.__templateCellMeta && conditionCell.__templateCellMeta.declCandidates)
    && conditionCell.__templateCellMeta.declCandidates.length > 0, "Expected direct condition paths to keep operand provenance.");

  const fieldsCell = findTemplateCellByText(selectTable, "col");
  assert.strictEqual(fieldsCell && fieldsCell.__templateCellMeta && fieldsCell.__templateCellMeta.reasonCode, "NON_DECL_SCHEMA_VALUE");
  assert.deepStrictEqual(Array.from(fieldsCell.__templateCellMeta.declCandidates || []), [], "Expected raw SELECT fields not to create PATH_DECL targets.");
  const fieldsModal = await openTemplateCellDescriptionTab(window, fieldsCell);
  assert(String(fieldsModal.textContent || "").includes("không phải data operand"), "Expected a clear schema-value Description reason.");
  assert(fieldsModal.querySelector("input.description-input[type=text]").disabled, "Expected raw SELECT fields to stay non-editable.");

  const dbCell = findTemplateCellByText(selectTable, "dbtab");
  assert.strictEqual(dbCell && dbCell.__templateCellMeta && dbCell.__templateCellMeta.reasonCode, "NON_DECL_SCHEMA_VALUE");
  assert.deepStrictEqual(Array.from(dbCell.__templateCellMeta.declCandidates || []), [], "Expected DB names not to create PATH_DECL targets.");

  const intoCell = findTemplateCellByText(selectTable, "out");
  const intoDecl = intoCell && intoCell.__templateCellMeta && intoCell.__templateCellMeta.declCandidates[0];
  assert(intoDecl, "Expected SELECT destination out to remain editable.");
  assert.strictEqual(getDeclOverrideStorageKeyFromRuntime(window, intoDecl), "PATH:OBJECT:1/VALUES/INTOTABLE/DECL:OUT");

  dom.window.close();
}

async function assertTemplateFallbackAllowlistCoversExistingItabOperands() {
  const cases = [
    {
      source: "MODIFY t FROM x INDEX i.",
      objectType: "MODIFY_ITAB",
      targets: [
        ["t", "PATH:OBJECT:1/VALUES/ITABORDBTAB/DECL:T"],
        ["x", "PATH:OBJECT:1/VALUES/FROM/DECL:X"],
        ["i", "PATH:OBJECT:1/VALUES/INDEX/DECL:I"]
      ]
    },
    {
      source: "DELETE t INDEX i.",
      objectType: "DELETE_ITAB",
      targets: [
        ["t", "PATH:OBJECT:1/VALUES/TARGET/DECL:T"],
        ["i", "PATH:OBJECT:1/VALUES/INDEX/DECL:I"]
      ]
    },
    {
      source: "INSERT a INTO TABLE t.",
      objectType: "INSERT_ITAB",
      targets: [
        ["a", "PATH:OBJECT:1/VALUES/WHAT/DECL:A"],
        ["t", "PATH:OBJECT:1/VALUES/INTOTABLE/DECL:T"]
      ]
    },
    {
      source: "INSERT a INTO t INDEX i.",
      objectType: "INSERT_ITAB",
      targets: [
        ["a", "PATH:OBJECT:1/VALUES/WHAT/DECL:A"],
        ["t", "PATH:OBJECT:1/VALUES/INTO/DECL:T"],
        ["i", "PATH:OBJECT:1/VALUES/INDEX/DECL:I"]
      ]
    },
    {
      source: "APPEND a TO t REFERENCE INTO r.",
      objectType: "APPEND",
      targets: [
        ["a", "PATH:OBJECT:1/VALUES/WHAT/DECL:A"],
        ["t", "PATH:OBJECT:1/VALUES/TO/DECL:T"],
        ["r", "PATH:OBJECT:1/VALUES/REFINTO/DECL:R"]
      ]
    },
    {
      source: "CLEAR a WITH b.",
      objectType: "CLEAR",
      targets: [
        ["a", "PATH:OBJECT:1/VALUES/TARGET/DECL:A"],
        ["b", "PATH:OBJECT:1/VALUES/WITH/DECL:B"]
      ]
    },
    {
      source: "READ TABLE t REFERENCE INTO r.",
      objectType: "READ_TABLE",
      targets: [
        ["t", "PATH:OBJECT:1/VALUES/ITAB/DECL:T"],
        ["r", "PATH:OBJECT:1/VALUES/REFINTO/DECL:R"]
      ]
    },
    {
      source: "LOOP AT t REFERENCE INTO r.\nENDLOOP.",
      objectType: "LOOP_AT_ITAB",
      targets: [
        ["t", "PATH:OBJECT:1/VALUES/ITAB/DECL:T"],
        ["r", "PATH:OBJECT:1/VALUES/REFINTO/DECL:R"]
      ]
    },
    {
      source: "SELECT col FROM db APPENDING TABLE t.",
      objectType: "SELECT",
      targets: [
        ["t", "PATH:OBJECT:1/VALUES/APPENDINGTABLE/DECL:T"]
      ]
    },
    {
      source: "INSERT a INTO TABLE t REFERENCE INTO r.",
      objectType: "INSERT_ITAB",
      targets: [
        ["r", "PATH:OBJECT:1/VALUES/REFINTO/DECL:R"]
      ]
    }
  ];

  for (const testCase of cases) {
    const dom = await renderFixture(testCase.source);
    const { window } = dom;
    const { els } = window.AbapViewerRuntime;
    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);

    const table = els.templatePreviewOutput.querySelector(`.template-preview-table[data-object-type="${testCase.objectType}"]`);
    assert(table, `Expected the ${testCase.objectType} template table.`);
    for (const [cellText, expectedKey] of testCase.targets) {
      const cell = findTemplateCellByText(table, cellText);
      const decl = cell && cell.__templateCellMeta && cell.__templateCellMeta.declCandidates[0];
      assert(decl, `Expected ${testCase.objectType} operand ${cellText} to be editable.`);
      assert.strictEqual(getDeclOverrideStorageKeyFromRuntime(window, decl), expectedKey);
    }
    dom.window.close();
  }
}

async function assertDeleteTableTargetKeepsPerformDescriptionInTemplate() {
  const source = [
    "TYPES ty_rows TYPE STANDARD TABLE OF i WITH EMPTY KEY.",
    'DATA A TYPE ty_rows. "Name',
    "PERFORM process_rows CHANGING A.",
    "FORM process_rows CHANGING FA TYPE ty_rows.",
    "  DELETE TABLE FA FROM 1.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const allObjects = state.renderObjects.flatMap((object) => [object, ...(object.children || [])]);
  const deletion = allObjects.find((object) => object.objectType === "DELETE_ITAB");
  assert(deletion, "Expected DELETE TABLE to render as DELETE_ITAB.");
  assert.strictEqual(deletion.values.target.value, "FA");
  const table = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="DELETE_ITAB"]');
  const cell = table && findTemplateCellByText(table, "Name");
  assert(cell, "Expected DELETE TABLE FA to display its caller description in Template.");
  assert.strictEqual(cell.__templateCellMeta?.declCandidates?.[0]?.name, "A");

  dom.window.close();
}

async function assertTemplateResolverWarnsOnceWithCellMetadata() {
  const dom = await renderFixture("APPEND a TO b.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  state.templateConfig.templates.APPEND = {
    _options: {
      hideEmptyRows: false,
      hideRowsWithoutValues: false,
      expandMultilineRows: true
    },
    A1: { text: "{values.what.value}" }
  };

  const outputService = runtime && runtime.services ? runtime.services.output : null;
  const originalNormalize = outputService && typeof outputService.normalizeEntryObjectForPath === "function"
    ? outputService.normalizeEntryObjectForPath
    : null;
  const originalWarn = window.console.warn;
  const provenanceWarnings = [];
  outputService.normalizeEntryObjectForPath = () => {
    throw new Error("forced provenance failure");
  };
  window.console.warn = (message, details) => {
    if (String(message || "").includes("Template description provenance resolution failed")) {
      provenanceWarnings.push(details);
    }
  };

  try {
    runtime.api.renderTemplatePreview();
    runtime.api.renderTemplatePreview();
    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);

    assert.strictEqual(provenanceWarnings.length, 1, "Expected the same resolver failure to warn only once.");
    const warning = provenanceWarnings[0] || {};
    assert.strictEqual(warning.objectId, 1);
    assert.strictEqual(warning.line, 1);
    assert.strictEqual(warning.template, "APPEND");
    assert.strictEqual(warning.range, "A1");
    assert.strictEqual(warning.token, "values.what.value");
    assert(!JSON.stringify(warning).includes("APPEND a TO b."), "Expected the resolver warning not to dump source code.");

    const cell = els.templatePreviewOutput.querySelector('td[data-template-range-key="A1"]');
    assert(cell, "Expected the resolver-error template cell.");
    assert.strictEqual(cell.__templateCellMeta && cell.__templateCellMeta.reasonCode, "RESOLUTION_ERROR");
    const modal = await openTemplateCellDescriptionTab(window, cell);
    assert(String(modal.textContent || "").includes("Resolver phát sinh lỗi"), "Expected a clear resolver-error Description reason.");
    assert(modal.querySelector("input.description-input[type=text]").disabled, "Expected a resolver-error cell to stay non-editable.");
  } finally {
    outputService.normalizeEntryObjectForPath = originalNormalize;
    window.console.warn = originalWarn;
    dom.window.close();
  }
}

async function assertAppendVariantsExposeStableExtrasAndDedicatedTemplate() {
  const source = [
    'DATA ls_row TYPE i. "Flight row',
    'DATA lt_source TYPE STANDARD TABLE OF i. "Source rows',
    'DATA lt_target TYPE STANDARD TABLE OF i. "Target rows',
    "FIELD-SYMBOLS <ls_target> TYPE i.",
    "APPEND ls_row TO lt_target.",
    "APPEND INITIAL LINE TO lt_target ASSIGNING <ls_target>.",
    "APPEND LINES OF lt_source FROM 2 TO 4 STEP 2 USING KEY primary_key TO lt_target."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;
  const appendObjects = (state.data && Array.isArray(state.data.objects) ? state.data.objects : [])
    .filter((obj) => obj && obj.objectType === "APPEND");
  assert.strictEqual(appendObjects.length, 3, "Expected all APPEND variants to keep objectType APPEND.");

  const [single, initialLine, linesOf] = appendObjects;
  assert.strictEqual(single.extras.append.variant, "single");
  assert.strictEqual(single.extras.append.source.value, "ls_row");
  assert.strictEqual(single.extras.append.target.value, "lt_target");
  assert.strictEqual(single.extras.append.result.assigning, null);

  assert.strictEqual(initialLine.extras.append.variant, "initialLine");
  assert.strictEqual(initialLine.extras.append.source, null);
  assert.strictEqual(initialLine.extras.append.target.value, "lt_target");
  assert.strictEqual(initialLine.extras.append.result.assigning.value, "<ls_target>");

  assert.strictEqual(linesOf.extras.append.variant, "linesOf");
  assert.strictEqual(single.values.what.value, "ls_row", "Expected legacy values.what compatibility for single-row APPEND.");
  assert.strictEqual(linesOf.values.source.value, "lt_source", "Expected legacy values.source compatibility.");
  assert.deepStrictEqual(
    Array.from(linesOf.values.to || []).map((entry) => entry.value),
    ["4", "lt_target"],
    "Expected the last legacy TO value to remain the target."
  );
  assert.strictEqual(linesOf.extras.append.source, linesOf.values.source);
  assert.strictEqual(linesOf.extras.append.target, linesOf.values.to[1]);
  assert.strictEqual(linesOf.extras.append.range.from.value, "2");
  assert.strictEqual(linesOf.extras.append.range.to.value, "4");
  assert.strictEqual(linesOf.extras.append.range.step.value, "2");
  assert.strictEqual(linesOf.extras.append.range.usingKey.value, "primary_key");
  assert.strictEqual(linesOf.extras.append.source.decl.name, "lt_source");
  assert.strictEqual(linesOf.extras.append.target.decl.name, "lt_target");

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);
  const linesTable = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="APPEND"]'))
    .find((table) => table.getAttribute("data-template-key") === "APPEND_LINES_OF");
  assert(linesTable, "Expected APPEND LINES OF to resolve the dedicated template key.");
  assert.deepStrictEqual(getTemplateTableRows(linesTable), [
    ["APPEND LINES OF", "Source rows"],
    ["FROM", "2"],
    ["TO", "4"],
    ["STEP", "2"],
    ["USING KEY", "primary_key"],
    ["TO", "Target rows"]
  ]);
  const sourceCell = findTemplateCellByText(linesTable, "Source rows");
  const targetCell = findTemplateCellByText(linesTable, "Target rows");
  assert.strictEqual(sourceCell.__templateCellMeta.declCandidates[0].name, "lt_source");
  assert.strictEqual(targetCell.__templateCellMeta.declCandidates[0].name, "lt_target");

  delete state.templateConfig.templates.APPEND_LINES_OF;
  window.AbapViewerRuntime.api.renderTemplatePreview();
  await waitForViewerUi(window);
  const fallbackAppendTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="APPEND"]'))
    .filter((table) => table.getAttribute("data-template-key") === "APPEND");
  assert.strictEqual(fallbackAppendTables.length, 3, "Expected missing APPEND_LINES_OF config to fall back to APPEND.");

  dom.window.close();
}

async function assertTemplateMultiSelectionAndClipboardSpacing() {
  const source = Array.from({ length: 45 }, (_, index) => `WRITE / 'Row ${String(index + 1).padStart(2, "0")}'.`)
    .join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  assert(els.templateCopySelectedBtn, "Expected Copy Selected toolbar button.");
  assert.strictEqual(els.templateCopySelectedBtn.disabled, true);
  assert.strictEqual(els.templateCopySelectedBtn.textContent.trim(), "Copy Selected (0)");

  const ensureBlock = async (index) => {
    assert.strictEqual(typeof runtime.api.ensureTemplateWindowContainsIndex, "function");
    runtime.api.ensureTemplateWindowContainsIndex(index);
    await waitForViewerUi(window);
    const block = els.templatePreviewOutput.querySelector(`.template-block[data-template-index="${index}"]`);
    assert(block, `Expected virtual Template block ${index}.`);
    return block;
  };
  const clickBlock = async (index, modifiers) => {
    const block = await ensureBlock(index);
    block.dispatchEvent(new window.MouseEvent("click", {
      bubbles: true,
      cancelable: true,
      ...(modifiers || {})
    }));
    await waitForViewerUi(window);
  };
  const selectedIndexes = () => Array.from(state.selectedTemplateIndexes || [])
    .map(String)
    .sort((left, right) => Number(left) - Number(right));

  await clickBlock(1);
  assert.deepStrictEqual(selectedIndexes(), ["1"]);
  assert.strictEqual(state.selectedTemplateIndex, "1");

  await clickBlock(3, { ctrlKey: true });
  assert.deepStrictEqual(selectedIndexes(), ["1", "3"]);

  await clickBlock(5, { shiftKey: true });
  assert.deepStrictEqual(selectedIndexes(), ["3", "4", "5"]);

  await clickBlock(7, { ctrlKey: true, shiftKey: true });
  assert.deepStrictEqual(selectedIndexes(), ["3", "4", "5", "6", "7"]);

  await clickBlock(5, { ctrlKey: true });
  assert.deepStrictEqual(selectedIndexes(), ["3", "4", "6", "7"]);

  await clickBlock(30, { ctrlKey: true });
  assert.deepStrictEqual(selectedIndexes(), ["3", "4", "6", "7", "30"]);
  let block = await ensureBlock(30);
  assert(block.classList.contains("selected"), "Expected offscreen selection to restore after virtual rerender.");
  assert.strictEqual(block.getAttribute("aria-selected"), "true");

  block = await ensureBlock(5);
  assert(!block.classList.contains("selected"), "Expected toggled-off block to stay unselected after virtual rerender.");
  assert.strictEqual(block.getAttribute("aria-selected"), "false");

  assert.strictEqual(els.templateCopySelectedBtn.disabled, false);
  assert.strictEqual(els.templateCopySelectedBtn.textContent.trim(), "Copy Selected (5)");

  const selectionBeforeRerender = selectedIndexes();
  runtime.api.renderTemplatePreview();
  await waitForViewerUi(window);
  assert.deepStrictEqual(selectedIndexes(), selectionBeforeRerender, "Expected config rerender to preserve valid selected indexes.");

  window.__clipboardWrites.length = 0;
  els.templateCopySelectedBtn.click();
  await waitForViewerUi(window);
  const selectedClipboard = window.__clipboardWrites[window.__clipboardWrites.length - 1];
  assert(selectedClipboard && selectedClipboard.type === "text", "Expected Copy Selected clipboard write.");
  const selectedText = selectedClipboard.text;
  for (const expected of ["Row 04", "Row 05", "Row 07", "Row 08", "Row 31"]) {
    assert(selectedText.includes(expected), `Expected selected clipboard text to include ${expected}.`);
  }
  assert(!selectedText.includes("Row 06"), "Expected toggled-off template not to be copied.");
  assert(
    selectedText.indexOf("Row 04") < selectedText.indexOf("Row 31"),
    "Expected clipboard order to follow document order, not click order."
  );

  const virtual = state.templateVirtual;
  const config = virtual.config;
  assert.strictEqual(typeof runtime.api.buildTemplateCollectionCopyPayload, "function");
  const tablePayload = runtime.api.buildTemplateCollectionCopyPayload(virtual.items, [30, 3, 7], config, true);
  const tableHost = window.document.createElement("div");
  tableHost.innerHTML = tablePayload.html;
  assert.strictEqual(tableHost.querySelectorAll("table").length, 1, "Expected one combined table for Excel paste.");
  assert.strictEqual(tableHost.querySelectorAll("tr[data-template-spacer]").length, 2, "Expected N-1 spacer rows.");
  const firstContentRow = tableHost.querySelector("tr:not([data-template-spacer])");
  const expectedSpacerWidth = Array.from(firstContentRow.cells)
    .reduce((sum, cell) => sum + Math.max(1, Number(cell.colSpan) || 1), 0);
  for (const spacer of tableHost.querySelectorAll("tr[data-template-spacer]")) {
    assert(!spacer.querySelector("td[colspan]"), "Spacer rows must not merge cells.");
    assert.strictEqual(spacer.querySelectorAll("td").length, expectedSpacerWidth, "Spacer rows must retain the full table width as independent blank cells.");
    assert(Array.from(spacer.querySelectorAll("td")).every((cell) => !cell.textContent.trim()), "Spacer cells must be blank.");
  }
  assert(!tableHost.querySelector("tr:last-child").hasAttribute("data-template-spacer"), "Expected no trailing spacer row.");
  assert.strictEqual(tablePayload.text.split("\n\n").length, 3, "Expected one blank plain-text line between templates.");

  const singlePayload = runtime.api.buildTemplateCollectionCopyPayload(virtual.items, [3], config, true);
  const singleHost = window.document.createElement("div");
  singleHost.innerHTML = singlePayload.html;
  assert.strictEqual(singleHost.querySelectorAll("tr[data-template-spacer]").length, 0);

  const fullPayload = runtime.api.buildTemplateCollectionCopyPayload(virtual.items, [3, 7, 30], config, false);
  const fullHost = window.document.createElement("div");
  fullHost.innerHTML = fullPayload.html;
  assert.strictEqual(fullHost.querySelectorAll("[data-template-spacer]").length, 2, "Expected one full-block separator node between templates.");
  assert(!fullHost.lastElementChild.hasAttribute("data-template-spacer"), "Expected no trailing full-block separator.");

  const allIndexes = virtual.items.map((_, index) => index);
  const allPayload = runtime.api.buildTemplateCollectionCopyPayload(virtual.items, allIndexes, config, true);
  const allHost = window.document.createElement("div");
  allHost.innerHTML = allPayload.html;
  assert.strictEqual(allHost.querySelectorAll("tr[data-template-spacer]").length, virtual.items.length - 1, "Expected Copy All builder to use the same spacing rule.");
  assert(!allHost.querySelector("tr[data-template-spacer] td[colspan]"), "Copy All spacer rows must not merge cells.");

  const nestedDom = await renderFixture([
    "DATA lv_value TYPE i.",
    "DATA lt_values TYPE TABLE OF i.",
    "IF lv_value = lv_value.",
    "LOOP AT lt_values INTO lv_value.",
    "WRITE lv_value.",
    "ENDLOOP.",
    "ENDIF."
  ].join("\n"));
  try {
    const nestedRuntime = nestedDom.window.AbapViewerRuntime;
    const nestedItems = nestedRuntime.services.template.getRenderableObjectListForTemplate();
    const nestedIndexes = nestedItems.map((_, index) => index);
    const nestedPayload = nestedRuntime.api.buildTemplateCollectionCopyPayload(
      nestedItems,
      nestedIndexes,
      nestedRuntime.state.templateConfig,
      true
    );
    const nestedHost = nestedDom.window.document.createElement("div");
    nestedHost.innerHTML = nestedPayload.html;
    const childRow = Array.from(nestedHost.querySelectorAll("tr"))
      .find((row) => row.textContent.includes("WRITE"));
    assert(childRow, "Expected a nested Template row in the copied table.");
    assert.deepStrictEqual(Array.from(childRow.cells).slice(0, 3).map(cell => cell.textContent.trim()), ["", "", "WRITE"]);
    assert(childRow.cells[0].colSpan === 1 && childRow.cells[1].colSpan === 1);
    const childIndex = nestedItems.findIndex((item) => Number(item.depth) === 2);
    assert(childIndex >= 0, "Expected a Template item nested two levels deep.");
    const childOnly = nestedRuntime.api.buildTemplateCollectionCopyPayload(
      nestedItems,
      [childIndex],
      nestedRuntime.state.templateConfig,
      true
    );
    const childLines = String(childOnly.text || "").split("\n");
    assert(childLines.length > 0 && childLines.every((line) => line.startsWith("\t\t")), "A depth-two Template copy must start every TSV row in column C.");
    assert(childLines.some((line) => line.includes("WRITE")), "A depth-two Template copy must retain its row text.");
  } finally {
    nestedDom.window.close();
  }

  window.__clipboardWrites.length = 0;
  els.templateCopyAllBtn.click();
  await waitForViewerUi(window);
  const allClipboard = window.__clipboardWrites[window.__clipboardWrites.length - 1];
  assert(allClipboard && allClipboard.text.includes("Row 01") && allClipboard.text.includes("Row 45"), "Expected Copy All to use the shared collection builder.");

  els.parseBtn.click();
  await waitForViewerUi(window);
  assert.deepStrictEqual(selectedIndexes(), [], "Expected reparse to clear multi-selection.");
  assert.strictEqual(state.selectedTemplateIndex, "");
  assert.strictEqual(els.templateCopySelectedBtn.disabled, true);

  dom.window.close();
}

async function assertTemplateClipboardModesShareExcelGrid() {
  const dom = await renderFixture([
    "DATA n TYPE i.",
    "IF n = 1.",
    "DO 2 TIMES.",
    "WRITE n.",
    "ENDDO.",
    "ENDIF."
  ].join("\n"));
  try {
    const { window } = dom;
    const runtime = window.AbapViewerRuntime;
    const items = runtime.services.template.getRenderableObjectListForTemplate();
    const selected = [];
    const seenDepths = new Set();
    for (let index = 0; index < items.length; index += 1) {
      const depth = Number(items[index].depth) || 0;
      if (!seenDepths.has(depth)) {
        selected.push(index);
        seenDepths.add(depth);
      }
      if (seenDepths.size === 3) break;
    }
    assert.deepStrictEqual(Array.from(seenDepths), [0, 1, 2], "Expected root, child, and grandchild Template blocks.");

    for (const tableOnly of [true, false]) {
      const payload = runtime.api.buildTemplateCollectionCopyPayload(
        items,
        selected,
        runtime.state.templateConfig,
        tableOnly
      );
      const host = window.document.createElement("div");
      host.innerHTML = payload.html;
      const table = host.querySelector("table");
      assert(table, `Expected one Excel table when tableOnly=${tableOnly}.`);
      assert.strictEqual(host.querySelectorAll("table").length, 1);
      assert.strictEqual(host.querySelectorAll("tr[data-template-spacer]").length, selected.length - 1);
      const contentRows = Array.from(table.querySelectorAll("tr:not([data-template-spacer])"));
      const width = Math.max(...contentRows.map(row => Array.from(row.cells)
        .reduce((sum, cell) => sum + Math.max(1, Number(cell.colSpan) || 1), 0)));
      for (const spacer of table.querySelectorAll("tr[data-template-spacer]")) {
        assert(!spacer.querySelector("td[colspan]"));
        assert.strictEqual(spacer.cells.length, width);
        assert(Array.from(spacer.cells).every(cell => !cell.textContent.trim()));
      }
      if (!tableOnly) {
        const titleRows = Array.from(table.querySelectorAll("tr"))
          .filter(row => row.querySelector(".template-block-title"));
        assert.strictEqual(titleRows.length, selected.length, "Full-block copy must keep each block title on its own row.");
      }

      const textBlocks = String(payload.text || "").split("\n\n");
      assert.strictEqual(textBlocks.length, selected.length);
      selected.forEach((index, blockIndex) => {
        const depth = Number(items[index].depth) || 0;
        assert(textBlocks[blockIndex].split("\n").every(line => line.startsWith("\t".repeat(depth))));
      });
    }
  } finally {
    dom.window.close();
  }
}

async function assertNestedBranchClipboardColumns() {
  // Leading spaces specify the expected Excel column independently of the parser.
  const fixture = [
    "CASE n.", " WHEN 1.", "  TRY.", "   WRITE n.", "  CATCH cx_root.",
    "   SELECT carrid FROM scarr INTO x.", "    SELECT SINGLE carrid FROM scarr INTO y.",
    "    SELECT carrid FROM scarr INTO y.", "     SELECT carrid FROM scarr INTO TABLE t.",
    "     WRITE y.", "    ENDSELECT.", "    WRITE x.", "   ENDSELECT.",
    "  CLEANUP.", "   WRITE n.", "ENDTRY.", " WHEN OTHERS.", "  ON CHANGE OF n.",
    "   IF n = 0.", "    WRITE n.", "   ELSE.", "    WRITE x.", "ENDIF.",
    "  ELSE.", "   WRITE y.", "ENDON.", "ENDCASE.", "WRITE n."
  ];
  const dom = await renderFixture(fixture.map(line => line.trim()).join("\n"));
  try {
    const runtime = dom.window.AbapViewerRuntime;
    // Imported legacy JSON can contain stray scalar entries.
    runtime.state.renderObjects.push("stray entry");
    const items = runtime.services.template.getRenderableObjectListForTemplate({ includeHidden: true });
    const indexes = Array.from(items.keys());
    const expected = fixture.flatMap((line, index) => /^(?:ENDTRY|ENDIF|ENDON|ENDCASE)\./.test(line)
      ? [] : [[index + 1, line.length - line.trimStart().length]]);
    assert.deepEqual(Array.from(items, item => [item.obj.lineStart, item.depth]), expected);
    for (const tableOnly of [true, false]) {
      for (const selected of [indexes, indexes.filter(i => items[i].obj.objectType === "WRITE")]) {
        const payload = runtime.api.buildTemplateCollectionCopyPayload(items, selected, runtime.state.templateConfig, tableOnly);
        const host = dom.window.document.createElement("div");
        host.innerHTML = payload.html;
        const rows = Array.from(host.querySelector("table").rows);
        const starts = rows.filter((row, i) => i === 0 || rows[i - 1].hasAttribute("data-template-spacer"));
        const text = payload.text.split("\n\n");
        assert.equal(starts.length, selected.length);
        assert.equal(text.length, selected.length);
        selected.forEach((index, i) => {
          const depth = expected[index][1];
          const cells = Array.from(starts[i].cells);
          assert.equal(cells.findIndex(cell => cell.textContent.trim()), depth);
          assert.equal(text[i].match(/^\t*/)[0].length, depth);
        });
      }
    }
  } finally {
    dom.window.close();
  }
}

async function assertMessageAndWriteViewerContracts() {
  const source = [
    "DATA lv_message TYPE string. \"Message text",
    "DATA lv_first TYPE string. \"First value",
    "DATA lv_output TYPE string. \"Output value",
    "DATA lv_destination TYPE string. \"Destination",
    "DATA lv_column TYPE i. \"Column",
    "DATA lv_length TYPE i. \"Length",
    "DATA lv_currency TYPE string. \"Currency",
    "MESSAGE lv_message TYPE lv_type WITH lv_first 'fixed' DISPLAY LIKE lv_like INTO lv_target RAISING static_error.",
    "MESSAGE 'literal message' TYPE 'I'.",
    "MESSAGE e001.",
    "WRITE AT /lv_column(lv_length) lv_output TO lv_destination NO-GAP CURRENCY lv_currency USING EDIT MASK '==XX'.",
    "WRITE 5(10) lv_output.",
    "WRITE 'literal output'.",
    "WRITE / 'Carrier'.",
    ""
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  assert(state.templateConfig.templates.MESSAGE, "Expected an explicit MESSAGE default template.");
  assert(state.templateConfig.templates.WRITE, "Expected an explicit WRITE default template.");
  const renderObjects = Array.isArray(state.renderObjects) ? state.renderObjects : [];
  assert.strictEqual(renderObjects.filter((obj) => obj && obj.objectType === "MESSAGE").length, 3);
  assert.strictEqual(renderObjects.filter((obj) => obj && obj.objectType === "WRITE").length, 4);

  Object.defineProperty(els.templatePreviewOutput, "clientHeight", {
    configurable: true,
    get() {
      return 100000;
    }
  });
  els.rightTabTemplateBtn.click();
  await settleViewerUi(window);

  const messageTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="MESSAGE"]'));
  const writeTables = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="WRITE"]'));
  assert.strictEqual(messageTables.length, 3, "Expected dynamic, literal, and static-reference MESSAGE blocks.");
  assert.strictEqual(writeTables.length, 4, "Expected positioned, numeric-position, literal, and newline-only WRITE blocks.");

  const messageRows = getTemplateTableRows(messageTables[0]);
  assert(messageRows.some((row) => row.includes("MESSAGE") && row.includes("Message text")), "MESSAGE primary row must map to values.message.");
  assert(messageRows.some((row) => row.includes("TYPE") && row.includes("lv_type")));
  assert(messageRows.some((row) => row.includes("WITH") && row.includes("First value")), "WITH operands must expand to editable rows.");
  assert(messageRows.some((row) => row.includes("WITH") && row.includes("'fixed'")), "Literal WITH operands must remain visible.");
  assert(messageRows.some((row) => row.includes("DISPLAY LIKE") && row.includes("lv_like")));
  assert(messageRows.some((row) => row.includes("INTO") && row.includes("lv_target")));
  assert(messageRows.some((row) => row.includes("RAISING") && row.includes("static_error")));

  const writeRows = getTemplateTableRows(writeTables[0]);
  assert(writeRows.some((row) => row.includes("WRITE") && row.includes("Output value")), "WRITE primary row must map to values.output.");
  assert(
    writeRows.some((row) => (row.includes("/") || row.includes("AT")) && row.includes("Column") && !row.includes("Length")),
    "WRITE column position must be its own editable row."
  );
  assert(
    writeRows.some((row) => row.includes("LENGTH") && row.includes("Length") && !row.includes("Column")),
    "WRITE length position must be a separate LENGTH row."
  );
  assert(writeRows.some((row) => row.includes("TO") && row.includes("Destination")));
  assert(writeRows.some((row) => row.includes("NO-GAP")), "Flag formatting must stay visible.");
  assert(writeRows.some((row) => row.includes("CURRENCY") && row.includes("Currency")), "Formatting data operands must retain provenance.");
  assert(writeRows.some((row) => row.includes("USING EDIT MASK") && row.includes("'==XX'")), "Literal format operands must stay visible.");
  const numericPositionRows = getTemplateTableRows(writeTables[1]);
  assert(
    numericPositionRows.some((row) => (row.includes("AT") || row.includes("/")) && row.includes("5") && !row.includes("10")),
    "WRITE numeric column must render on its own row."
  );
  assert(
    numericPositionRows.some((row) => row.includes("LENGTH") && row.includes("10")),
    "WRITE numeric length must render on a LENGTH row."
  );
  assert(numericPositionRows.some((row) => row.includes("WRITE") && row.includes("Output value")));

  const newlineOnlyRows = getTemplateTableRows(writeTables[3]);
  assert(newlineOnlyRows.some((row) => row.includes("WRITE") && row.includes("'Carrier'")));
  assert(
    newlineOnlyRows.some((row) => row[0] === "/" && (row.length === 1 || !row[1])),
    "Newline-only WRITE must not duplicate '/' as the value."
  );
  assert(
    !newlineOnlyRows.some((row) => row[0] === "/" && row[1] === "/"),
    "Newline-only WRITE must not render ['/','/']."
  );
  const messageCell = findTemplateCellByText(messageTables[0], "Message text");
  assert(messageCell, "Expected editable MESSAGE primary cell.");
  const messageCandidates = messageCell.__templateCellMeta && messageCell.__templateCellMeta.declCandidates;
  assert(Array.isArray(messageCandidates) && messageCandidates.length > 0);
  assert.strictEqual(String(messageCandidates[0].name || ""), "lv_message");
  const messageDeclKey = getDeclOverrideStorageKeyFromRuntime(window, messageCandidates[0]);
  let modal = await openTemplateCellDescriptionTab(window, messageCell);
  await saveTemplateCellDescription(window, modal, "Edited message");
  assert.strictEqual(String(state.descOverrides[messageDeclKey] || ""), "Edited message");
  assert(findTemplateCellByText(els.templatePreviewOutput, "Edited message"), "MESSAGE save must refresh Template.");

  const refreshedMessageTable = Array.from(els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="MESSAGE"]'))[0];
  modal = await openTemplateCellDescriptionTab(window, findTemplateCellByText(refreshedMessageTable, "Edited message"));
  await saveTemplateCellDescription(window, modal, "");
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, messageDeclKey), false);
  assert(findTemplateCellByText(els.templatePreviewOutput, "Message text"), "MESSAGE clear must restore declaration description.");

  const literalMessageCell = findTemplateCellByText(messageTables[1], "'literal message'");
  assert.strictEqual(literalMessageCell && literalMessageCell.__templateCellMeta && literalMessageCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");
  modal = await openTemplateCellDescriptionTab(window, literalMessageCell);
  assert(modal.querySelector("input.description-input[type=text]").disabled, "Literal MESSAGE must stay locked.");

  const literalWriteCell = findTemplateCellByText(writeTables[2], "'literal output'");
  assert.strictEqual(literalWriteCell && literalWriteCell.__templateCellMeta && literalWriteCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");
  modal = await openTemplateCellDescriptionTab(window, literalWriteCell);
  assert(modal.querySelector("input.description-input[type=text]").disabled, "Literal WRITE output must stay locked.");

  const staticReferenceCell = findTemplateCellByText(messageTables[2], "e001");
  assert(staticReferenceCell, "Expected the short MESSAGE reference cell.");
  assert.strictEqual(staticReferenceCell.__templateCellMeta && staticReferenceCell.__templateCellMeta.reasonCode, "NON_DECL_SCHEMA_VALUE");
  assert.deepStrictEqual(Array.from(staticReferenceCell.__templateCellMeta && staticReferenceCell.__templateCellMeta.declCandidates || []), []);
  modal = await openTemplateCellDescriptionTab(window, staticReferenceCell);
  assert(modal.querySelector("input.description-input[type=text]").disabled, "Short static MESSAGE reference must not create PATH_DECL.");

  const literalWithCell = findTemplateCellByText(messageTables[0], "'fixed'");
  assert.strictEqual(literalWithCell && literalWithCell.__templateCellMeta && literalWithCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");
  const literalMaskCell = findTemplateCellByText(writeTables[0], "'==XX'");
  assert.strictEqual(literalMaskCell && literalMaskCell.__templateCellMeta && literalMaskCell.__templateCellMeta.reasonCode, "LITERAL_NO_DECL");

  dom.window.close();
}

async function assertInlineFieldSymbolDescriptionFlowsIntoAssignment() {
  const source = [
    "DATA width TYPE i. \"Width description",
    "DATA gt_priority TYPE STANDARD TABLE OF string.",
    "FORM frm_prepare_priority_list.",
    "  READ TABLE gt_priority ASSIGNING FIELD-SYMBOL(<ls_first_priority>) INDEX 1.",
    "  <ls_first_priority>-route_text = |{ <ls_first_priority>-route_text } (priority lead)|.",
    "  <ls_first_priority>-route_text = |{ <ls_first_priority>-route_text } { <ls_first_priority>-carrier }|.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { state, els } = runtime;
  const form = state.renderObjects.find((object) => object.objectType === "FORM");
  const read = form.children.find((object) => object.objectType === "READ_TABLE");
  const assignment = form.children.find((object) => object.objectType === "ASSIGNMENT");
  const inlineDecl = read.values.assigning.decl;
  const overrideKey = getDeclOverrideStorageKeyFromRuntime(window, inlineDecl);
  assert(overrideKey, "Expected an editable inline field symbol declaration.");
  state.descOverrides[overrideKey] = "Priority lead";
  runtime.api.renderTemplatePreview();
  await waitForViewerUi(window);

  const table = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="ASSIGNMENT"]');
  assert(table, "Expected the assignment Template block.");
  const text = (key) => String(table.querySelector(`td[data-template-range-key="${key}"]`)?.textContent || "").trim();
  assert.strictEqual(text("A2"), "Priority lead-route_text");
  assert.strictEqual(text("U2"), "|{ Priority lead-route_text } (priority lead)|");
  const tables = els.templatePreviewOutput.querySelectorAll('.template-preview-table[data-object-type="ASSIGNMENT"]');
  assert.strictEqual(tables.length, 2);
  assert.strictEqual(
    String(tables[1].querySelector('td[data-template-range-key="U2"]')?.textContent || "").trim(),
    "|{ Priority lead-route_text } { Priority lead-carrier }|"
  );
  assert.strictEqual(assignment.values.target.decl?.structName, inlineDecl.name);
  assert.strictEqual(assignment.values.expr.decl, assignment.values.target.decl);
  assert.strictEqual(
    runtime.api.resolveValueLevelFinalDesc({
      ...assignment.values.expr,
      value: "|literal <ls_first_priority>-route_text \\{ <ls_first_priority>-route_text } { <ls_first_priority>-route_text }|"
    }),
    "|literal <ls_first_priority>-route_text \\{ <ls_first_priority>-route_text } { Priority lead-route_text }|",
    "Expected only active string-template interpolations to use the description."
  );
  assert.strictEqual(
    runtime.api.resolveValueLevelFinalDesc({
      ...assignment.values.expr,
      value: "|{ <ls_first_priority>-route_text } { <ls_first_priority>-carrier }|"
    }),
    "|{ Priority lead-route_text } { Priority lead-carrier }|",
    "Expected every field of the same inline symbol to use its root description."
  );
  assert.strictEqual(
    runtime.api.resolveValueLevelFinalDesc({
      ...assignment.values.expr,
      value: "|don't change literal names: { '}' && |field: { <ls_first_priority>-carrier }| }|"
    }),
    "|don't change literal names: { '}' && |field: { Priority lead-carrier }| }|"
  );
  for (const [raw, expected] of [
    ["|{ width WIDTH = width }|", "|{ Width description WIDTH = Width description }|"],
    ["format( width = width )", "format( width = Width description )"],
    ["xsdbool( width = 1 )", "xsdbool( Width description = 1 )"]
  ]) {
    assert.strictEqual(runtime.api.resolveValueLevelFinalDesc({
      value: raw, declRef: "width", decl: state.data.decls.find(decl => decl.name === "width")
    }), expected);
  }
  window.close();
}

async function assertInlineFieldSymbolDoesNotBindAcrossForms() {
  const source = [
    "FIELD-SYMBOLS <ls> TYPE any.",
    "DATA gt_rows TYPE STANDARD TABLE OF string.",
    "FORM frm_one.",
    "  READ TABLE gt_rows ASSIGNING FIELD-SYMBOL(<ls>) INDEX 1.",
    "ENDFORM.",
    "FORM frm_two.",
    "  <ls>-route_text = 1.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const globalDecl = runtime.state.data.decls.find((decl) => decl.name === "<ls>" && decl.scopeLabel === "GLOBAL");
  const inlineDecl = runtime.state.data.decls.find((decl) => decl.name === "<ls>" && decl.scopeLabel === "FORM:FRM_ONE");
  assert(globalDecl && inlineDecl, "Expected separate global and FORM field symbols.");
  runtime.state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, globalDecl)] = "Global row";
  runtime.state.descOverrides[getDeclOverrideStorageKeyFromRuntime(window, inlineDecl)] = "Local row";
  const secondForm = runtime.state.renderObjects.find((object) => object.objectType === "FORM" && object.values.name.value === "frm_two");
  const assignment = secondForm.children.find((object) => object.objectType === "ASSIGNMENT");
  assert.strictEqual(assignment.values.target.decl?.scopeLabel, "GLOBAL");
  assert.strictEqual(runtime.api.resolveValueLevelFinalDesc(assignment.values.target), "Global row-route_text");
  window.close();
}

async function assertFieldNamesInLiteralsHaveNoDeclaration() {
  const source = [
    "DATA gt_rows TYPE STANDARD TABLE OF string.",
    "DATA lv_text TYPE string.",
    "FORM frm_text.",
    "  READ TABLE gt_rows ASSIGNING FIELD-SYMBOL(<ls>) INDEX 1.",
    "  lv_text = |literal <ls>-route_text|.",
    "  lv_text = |\\{ <ls>-route_text }|.",
    "  lv_text = '<ls>-route_text'.",
    "  lv_text = `<ls>-route_text`.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const form = dom.window.AbapViewerRuntime.state.renderObjects.find((object) => object.objectType === "FORM");
  const assignments = form.children.filter((object) => object.objectType === "ASSIGNMENT");
  assert.strictEqual(assignments.length, 4);
  for (const assignment of assignments) {
    assert.strictEqual(assignment.values.expr.decl, undefined, "Literal text must not bind to the field symbol.");
  }
  dom.window.close();
}

defineFocusedTest(test, "viewer inline field symbol assignment description contract", ["inline-field-symbol-assignment"], async (t) => {
  await t.test("inline field symbol description reaches both assignment operands", assertInlineFieldSymbolDescriptionFlowsIntoAssignment);
  await t.test("inline field symbol does not bind in another FORM", assertInlineFieldSymbolDoesNotBindAcrossForms);
  await t.test("field names in literal text do not create declarations", assertFieldNamesInLiteralsHaveNoDeclaration);
});

defineFocusedTest(test, "viewer struct field finalDesc contract", ["struct-field-finaldesc"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("struct field final desc normalizes parent only", async () => {
    await assertStructFieldFinalDescNormalizesParentOnly();
  });
});

defineFocusedTest(test, "viewer inline declaration Template finalDesc contract", ["template-inline-declarations"], async (t) => {
  assertViewerFixtureDirectoriesStayInSync();

  await t.test("whole inline declarations unwrap while expression tails and Paths stay intact", async () => {
    await assertTemplateInlineDeclarationsShowInnerFinalDesc();
  });
});

defineFocusedTest(test, "viewer Template Paths finalDesc consistency contract", ["template-decl-paths"], async (t) => {
  await t.test("assignment keeps both operand descriptions across nested FORM aliases", async () => {
    const dom = await renderFixture([
      "DATA: BEGIN OF gs,", 'x TYPE i, "Width', 'y TYPE i, "Height', "END OF gs.",
      "PERFORM outer USING gs-x gs-y.",
      "FORM outer USING a b.", "PERFORM leaf USING a b.", "ENDFORM.",
      "FORM leaf USING q r.", "DATA result TYPE i.", "result = q + r.", "ENDFORM."
    ].join("\n"));
    try {
      const table = dom.window.document.querySelector('table[data-object-type="ASSIGNMENT"]');
      assert(table.textContent.includes("gs-Width + gs-Height"), table.textContent);
    } finally {
      dom.window.close();
    }
  });
  assertViewerFixtureDirectoriesStayInSync();

  await t.test("Paths values match rendered placeholders for bound decls", async () => {
    await assertTemplatePathsFinalDescMatchPlaceholderValues();
  });
  await t.test("bound data declaration finalDesc ranks first in JSON editor autocomplete", async () => {
    await assertTemplateSuggestionsPreferBoundDataDeclFinalDesc();
  });
  await t.test("APPEND LINES OF extras prefer bound declaration finalDesc paths", async () => {
    await assertAppendTemplateSuggestionsPreferBoundDataDeclFinalDesc();
  });
  await t.test("CONCATENATE target prefers its bound declaration finalDesc path", async () => {
    await assertConcatenateSuggestionsPreferBoundDataDeclFinalDesc();
  });
  await t.test("autocomplete keeps depth order for unrelated paths", async () => {
    await assertAutocompleteUnrelatedSuggestionsKeepDepthOrder();
  });
  await t.test("synthetic declaration finalDesc paths are not promoted", async () => {
    await assertTemplateSuggestionsDoNotPromoteSyntheticDeclFinalDesc();
  });
});

defineFocusedTest(test, "viewer constant finalDesc contract", ["constant-finaldesc"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("constant initializers and empty table bodies shape final desc", async () => {
    await assertConstantInitializersAndEmptyTableBodiesShapeFinalDesc();
  });
});

defineFocusedTest(test, "viewer condition multi value contract", ["template-multi-value-conditions"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("condition lists expand rows", async () => {
    await assertConditionListsExpandRows();
  });
});

defineFocusedTest(test, "viewer safe raw list contract", ["template-multi-value-safe-lists"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("safe raw lists expand without splitting expressions", async () => {
    await assertSafeRawListsExpandWithoutSplittingExpressions();
  });
});

defineFocusedTest(test, "viewer template row description loop contract", ["template-row-description-loop"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("template row description edits local loop decl", async () => {
    await assertTemplateRowDescriptionEditsLocalLoopDecl();
  });
});

defineFocusedTest(test, "viewer template row description perform contracts", ["template-row-description-perform"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("template row description keeps nested perform trace", async () => {
    await assertTemplateRowDescriptionKeepsNestedPerformTrace();
  });

  await t.test("DELETE TABLE template keeps the traced FORM parameter description", async () => {
    await assertDeleteTableTargetKeepsPerformDescriptionInTemplate();
  });

  await t.test("template perform source edit shares the root across sources", async () => {
    await assertTemplatePerformSourceEditUsesSharedRoot();
  });

  await t.test("assignment cell edits share the root across method call sources", async () => {
    const dom = await renderFixture([
      "DATA: BEGIN OF mail,", 'zip TYPE i, "Postal code', "END OF mail.",
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS show IMPORTING code TYPE i.", "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.", "METHOD show.", "DATA result TYPE i.",
      "result = code.", "ENDMETHOD.", "ENDCLASS.",
      "lcl=>show( mail-zip ).", "lcl=>show( mail-zip )."
    ].join("\n"));
    try {
      const { window } = dom;
      const { els, api, state } = window.AbapViewerRuntime;
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { value: 10000 });
      els.rightTabDescBtn.click();
      await waitForViewerUi(window);
      const globalField = els.declDescTable.querySelector('tr[data-decl-name="mail-zip" i]');
      globalField.querySelector('[data-action="edit-description"]').click();
      els.editItemDesc.value = "Shared postal description";
      els.editSaveBtn.click();
      els.rightTabTemplateBtn.click();
      await waitForViewerUi(window);
      api.renderTemplatePreview();
      const key = "METHOD:LCL=>SHOW";
      const sources = state.performSourceRegistry.getActiveCandidates(key);
      assert.strictEqual(sources.length, 2);
      const cell = () => Array.from(els.templatePreviewOutput.querySelectorAll('table[data-object-type="ASSIGNMENT"] td'))
        .find(td => td.__templateCellMeta?.declCandidates?.some(decl => decl.name === "mail-zip"));
      const select = async index => {
        assert(api.selectPerformSourceCandidate(key, sources[index].key));
        await waitForViewerUi(window);
      };
      const save = async text => {
        const modal = await openTemplateCellDescriptionTab(window, cell());
        assert.strictEqual(modal.querySelector("select"), null, "Expected one shared root target in the description picker.");
        await saveTemplateCellDescription(window, modal, text);
      };
      assert.match(cell().textContent, /Shared postal description/);
      await save("First call");
      assert.match(cell().textContent, /First call/);
      await select(1);
      assert.match(cell().textContent, /First call/);
      await save("Second call");
      await select(0);
      assert.match(cell().textContent, /Second call/);
      await save("");
      assert.match(cell().textContent, /Postal code/);
      await select(1);
      assert.match(cell().textContent, /Postal code/);
    } finally {
      dom.window.close();
    }
  });
});

defineFocusedTest(test, "viewer template row description condition contract", ["template-row-description-condition"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("template row description targets exact condition decls", async () => {
    await assertTemplateRowDescriptionTargetsExactConditionDecls();
  });
});

defineFocusedTest(test, "viewer BETWEEN condition contract", ["template-between-condition"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("condition row renders and exposes both range bounds", async () => {
    await assertBetweenConditionTemplateBindsBothBounds();
  });
});

defineFocusedTest(test, "viewer compound condition bidirectional contract", ["template-bidirectional-condition"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("a caller declaration named like another formal preserves both operand descriptions", async () => {
    const dom = await renderFixture([
      'DATA pb TYPE i. "First', 'DATA bb TYPE i. "Second',
      "PERFORM f USING pb bb.", "FORM f USING pa TYPE i pb TYPE i.",
      "IF pa + pb > 0.", "ENDIF.", "DATA result TYPE i.", "result = pa + pb.", "ENDFORM."
    ].join("\n"));
    try {
      const { els } = dom.window.AbapViewerRuntime;
      els.rightTabTemplateBtn.click();
      await waitForViewerUi(dom.window);
      for (const type of ["IF", "ASSIGNMENT"]) {
        const table = els.templatePreviewOutput.querySelector(`table[data-object-type="${type}"]`);
        assert(findTemplateCellByText(table, "First + Second"), type);
      }
    } finally {
      dom.window.close();
    }
  });
  await t.test("two formals bound to the same root share one editable target", async () => {
    const dom = await renderFixture([
      'DATA aa TYPE i. "First', 'DATA bb TYPE i. "Second',
      "PERFORM f USING aa aa.", "PERFORM f USING aa bb.",
      "FORM f USING pa TYPE i pb TYPE i.", "IF pa + pb > 0.", "ENDIF.", "ENDFORM."
    ].join("\n"));
    const { window } = dom;
    try {
      const { els } = window.AbapViewerRuntime;
      els.rightTabTemplateBtn.click();
      await waitForViewerUi(window);
      const table = () => els.templatePreviewOutput.querySelector('table[data-object-type="IF"]');
      const cell = findTemplateCellByText(table(), "First + First");
      const modal = await openTemplateCellDescriptionTab(window, cell);
      assert.strictEqual(modal.querySelector("select"), null, "Expected one shared root target in the description picker.");
      const area = modal.querySelector("input.description-input[type=text]");
      area.value = "Shared binding";
      area.dispatchEvent(new window.Event("input", { bubbles: true }));
      modal.querySelector("button").click();
      await waitForViewerUi(window);
      assert(findTemplateCellByText(table(), "Shared binding + Shared binding"));
    } finally {
      window.close();
    }
  });
  await t.test("compound condition operands round-trip between Data and Template", async () => {
    await assertCompoundConditionDescriptionsRoundTripBetweenDataAndTemplate();
  });
});

defineFocusedTest(test, "viewer expression structure candidate contract", ["template-expression-struct-candidates"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("same-leaf structure fields keep distinct keys, candidate edits, interpolation and copy", async () => {
    await assertExpressionStructCandidatesKeepDistinctKeysAndCopy();
  });
});

defineFocusedTest(test, "viewer template provenance contracts", ["template-provenance"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("template append declared operands prefer real declarations", async () => {
    await assertTemplateAppendDeclaredOperandsPreferRealDeclarations();
  });

  await t.test("template append unbound operands use canonical targets", async () => {
    await assertTemplateAppendUnboundOperandsUseCanonicalTargets();
  });

  await t.test("legacy path alias uses source shaped template index", async () => {
    await assertLegacyPathAliasUsesSourceShapedTemplateIndex();
  });

  await t.test("template append literal keeps only target editable", async () => {
    await assertTemplateAppendLiteralKeepsOnlyTargetEditable();
  });

  await t.test("template if array provenance is per rendered line", async () => {
    await assertTemplateIfArrayProvenanceIsPerRenderedLine();
  });

  await t.test("template indexed and composite placeholders keep provenance", async () => {
    await assertTemplateIndexedAndCompositePlaceholdersKeepProvenance();
  });

  await t.test("template semantic fallbacks use stable paths", async () => {
    await assertTemplateSemanticFallbacksUseStablePaths();
  });

  await t.test("template direct schema paths stay locked", async () => {
    await assertTemplateDirectSchemaPathsStayLocked();
  });

  await t.test("template fallback allowlist covers existing itab operands", async () => {
    await assertTemplateFallbackAllowlistCoversExistingItabOperands();
  });

  await t.test("template resolver warns once with cell metadata", async () => {
    await assertTemplateResolverWarnsOnceWithCellMetadata();
  });
});

defineFocusedTest(test, "viewer append variant contract", ["append-variants"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("append variants expose stable extras and dedicated template", async () => {
    await assertAppendVariantsExposeStableExtrasAndDedicatedTemplate();
  });
});

defineFocusedTest(test, "viewer template multi select contract", ["template-multi-select"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("template multi selection and clipboard spacing", async () => {
    await assertTemplateMultiSelectionAndClipboardSpacing();
  });

  await t.test("both clipboard modes share one indented Excel grid", async () => {
    await assertTemplateClipboardModesShareExcelGrid();
  });

  await t.test("nested branches and SELECT loops keep their Excel columns in both modes", async () => {
    await assertNestedBranchClipboardColumns();
  });
});

defineFocusedTest(test, "viewer message and write contract", ["message-write"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("message and write viewer contracts", async () => {
    await assertMessageAndWriteViewerContracts();
  });
});

defineFocusedTest(test, "viewer template Excel round-trip contracts", ["template-excel-roundtrip"], async (t) => {
  await t.test("blank cells preserve extent, explicit clears, whitespace and merge styles", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    try {
      const excel = dom.window.AbapViewerRuntime.services.templateExcel;
      const plain = (value) => JSON.parse(JSON.stringify(value));
      const tsv = excel.parseClipboardPayload({ text: "0\t\t \t\r\n" });
      assert.deepStrictEqual(plain(tsv.ranges), { A1: { text: "0" }, C1: { text: " " }, D2: {} });
      assert.strictEqual(excel.buildClipboardPayload("WRITE", tsv).text, "0\t\t \t\r\n\t\t\t");
      const html = excel.parseClipboardPayload({ html: '<table><tr><td colspan="2"></td><td style="background-color:#112233"></td></tr></table>' });
      assert.deepStrictEqual(plain(html.ranges), { "A1:B1": { merge: true }, C1: { background: "#112233" } });
      const ranges = { "A1:C1": { text: "repeat" }, B1: { text: "" }, A2: { bold: true }, B2: { bold: true }, C2: { wrap: false, italic: false } };
      const compact = excel.optimizeRanges(ranges);
      assert.deepStrictEqual(plain(compact), { "A1:C1": { text: "repeat" }, B1: { text: "" }, "A2:B2": { bold: true }, C2: { wrap: false } });
      assert.deepStrictEqual(plain(excel.optimizeRanges(compact)), plain(compact));
      const repeated = excel.buildClipboardPayload("WRITE", compact);
      assert.strictEqual(repeated.text.split("\r\n")[0], "repeat\t\trepeat");
      const copied = excel.parseClipboardPayload(repeated);
      assert.strictEqual(copied.ranges.C1.text, "repeat");
      assert.strictEqual(copied.ranges.B1?.text, undefined);
    } finally { dom.window.close(); }
  });
  await t.test("raw placeholders and supported formatting survive HTML round-trip", async () => {
    const dom = await renderFixture("DATA lv_target TYPE string.\nlv_target = 'X'.");
    const { window } = dom;
    const service = window.AbapViewerRuntime.services.templateExcel;
    assert(service, "Expected the templateExcel service to be registered.");

    const definition = {
      ranges: {
        "A1:B1": {
          text: "{values.target.finalDesc}",
          background: "#dbeef4",
          "font color": "#112233",
          font: "MS PGothic",
          "font size": 11,
          bold: true,
          italic: true,
          underline: true,
          align: "center",
          valign: "middle",
          wrap: true,
          border: "outside-thin",
          merge: true
        },
        A2: { text: "Plain" }
      },
      _options: { hideEmptyRows: true }
    };
    const payload = service.buildClipboardPayload("READ_TABLE", definition);
    assert(payload.html.includes("{values.target.finalDesc}"), "Expected raw placeholder text.");
    assert(payload.html.includes("0.5pt solid"), "Expected the Excel border to be one step thinner.");

    const parsed = service.parseClipboardPayload({
      html: payload.html,
      text: payload.text,
      currentOptions: definition._options
    });
    assert.strictEqual(parsed.source, "html");
    assert.strictEqual(parsed.stats.rows, 2);
    assert.strictEqual(parsed.stats.cols, 2);
    assert.strictEqual(JSON.stringify(parsed.options), JSON.stringify(definition._options));
    assert.strictEqual(parsed.ranges["A1:B1"].text, "{values.target.finalDesc}");
    assert.strictEqual(parsed.ranges["A1:B1"].merge, true);
    assert.strictEqual(parsed.ranges["A1:B1"].border, "outside-thin");
    assert.strictEqual(parsed.ranges.A2.border, undefined, "Expected plain cells to remain borderless.");
  });

  await t.test("text overlays do not shrink an enclosing border range during copy", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    const payload = service.buildClipboardPayload("READ_TABLE", {
      "A1:T1": {
        background: "#dbeef4",
        border: "outside-thin",
        font: "MS PGothic"
      },
      A1: { text: "{rows.keyword}", italic: true, "font color": "đen", valign: "center" }
    });
    const doc = new dom.window.DOMParser().parseFromString(payload.html, "text/html");
    const firstCellStyle = doc.querySelector("td").style;
    assert.strictEqual(firstCellStyle.color, "rgb(0, 0, 0)");
    assert.strictEqual(firstCellStyle.verticalAlign, "middle");
    assert.notStrictEqual(firstCellStyle.borderTopStyle, "none");
    assert.notStrictEqual(firstCellStyle.borderBottomStyle, "none");
    assert.notStrictEqual(firstCellStyle.borderLeftStyle, "none");
    assert.notStrictEqual(
      firstCellStyle.borderRightStyle,
      "solid",
      "A1 must not become a separately boxed cell inside the A1:T1 outline."
    );
    const parsed = service.parseClipboardPayload({ html: payload.html, text: payload.text });
    assert.strictEqual(parsed.ranges.A1.border, undefined);
    assert.strictEqual(parsed.ranges["A1:T1"].border, "outside-thin");
  });

  await t.test("TSV fallback keeps text and reports lost formatting", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    const parsed = service.parseClipboardPayload({
      text: "A\t{values.message.finalDesc}\r\nC\tD",
      currentOptions: { hideRowsWithoutValues: true }
    });
    assert.strictEqual(parsed.source, "tsv");
    assert.strictEqual(parsed.ranges.B1.text, "{values.message.finalDesc}");
    assert.strictEqual(JSON.stringify(parsed.options), JSON.stringify({ hideRowsWithoutValues: true }));
    assert(parsed.warnings.some((warning) => /format|merge|border/i.test(warning)));
  });

  await t.test("Excel CSS specificity and ignored colspan are respected", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    const parsed = service.parseClipboardPayload({
      html: [
        "<style>.excelCell { background-color:#abcdef; } td { background-color:#123456; }</style>",
        "<table><tr>",
        "<td class=\"excelCell\" colspan=\"2\" style=\"mso-ignore:colspan;border:none\">{values.name.finalDesc}</td>",
        "<td style=\"border:none\">Plain</td>",
        "</tr></table>"
      ].join(""),
      currentOptions: {}
    });
    assert.strictEqual(parsed.ranges["A1:B1"].background, "#abcdef");
    assert.strictEqual(parsed.ranges["A1:B1"].merge, undefined, "Expected mso-ignore:colspan not to create a merge.");
    assert.strictEqual(Object.values(parsed.ranges).some((config) => config.border === "outside-thin"), false);
  });

  await t.test("adjacent Excel outlines survive shared-edge border encoding", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    const parsed = service.parseClipboardPayload({
      html: [
        "<table><tr>",
        "<td style=\"border-top:1px solid;border-bottom:1px solid;border-left:1px solid\">A</td>",
        "<td style=\"border-top:1px solid;border-bottom:1px solid;border-right:1px solid\">B</td>",
        "<td style=\"border-top:1px solid;border-bottom:1px solid\">C</td>",
        "<td style=\"border-top:1px solid;border-bottom:1px solid;border-right:1px solid\">D</td>",
        "</tr></table>"
      ].join("")
    });
    const borders = Object.entries(parsed.ranges)
      .filter(([, config]) => config.border === "outside-thin")
      .map(([range]) => range);
    assert.deepStrictEqual(Array.from(borders), ["A1:B1", "C1:D1"]);
  });

  await t.test("benign CSS generated by Excel does not produce unsupported warnings", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    const parsed = service.parseClipboardPayload({
      html: [
        "<table><tr><td style=\"",
        "background-attachment:scroll;background-clip:border-box;background-image:none;",
        "background-origin:padding-box;background-position-x:0%;background-position-y:0%;",
        "background-repeat:repeat;background-size:auto;height:15pt;width:64pt;",
        "padding-left:1px;padding-right:1px;padding-top:1px;",
        "text-decoration-color:#000;text-decoration-style:solid;text-decoration-thickness:auto;",
        "text-wrap-mode:wrap;white-space-collapse:preserve;",
        "border:none\">Text</td></tr></table>"
      ].join("")
    });
    assert.deepStrictEqual(Array.from(parsed.warnings), []);
  });

  await t.test("JSON validation and Excel share the grid contract", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const { runtimeState, templateExcel } = dom.window.AbapViewerRuntime.services;
    const check = (definition) => runtimeState.validateTemplateConfig({ version: 1, templates: { WRITE: definition } });
    const flat = { A1: { text: "ok" }, squareCells: false };
    assert(check(flat).valid);
    assert.strictEqual(templateExcel.buildClipboardPayload("WRITE", flat).text, "ok");
    const text = 'first\nsecond\t"quoted"';
    const clipboard = templateExcel.buildClipboardPayload("WRITE", { A1: { text }, B1: { text: "end" } });
    const pasted = templateExcel.parseClipboardPayload({ text: clipboard.text });
    assert.strictEqual(pasted.ranges.A1.text, text);
    assert.strictEqual(pasted.ranges.B1.text, "end");
    assert.strictEqual(pasted.stats.rows, 1);
    for (const range of ["A1:", ":B2", "A1::B2"]) {
      assert.strictEqual(check({ [range]: {} }).valid, false, range);
    }
    const sparse = { A500: {}, AX1: {} };
    assert.strictEqual(check(sparse).valid, false);
    const stored = { version: 1, templates: { WRITE: sparse, CUSTOM: flat } };
    dom.window.localStorage.setItem(dom.window.AbapViewerRuntime.constants.TEMPLATE_CONFIG_STORAGE_KEY_V1, JSON.stringify(stored));
    assert.deepStrictEqual(JSON.parse(JSON.stringify(runtimeState.loadTemplateConfig())), stored);
    assert.throws(() => templateExcel.buildClipboardPayload("WRITE", sparse), /20000/);
    assert.throws(() => templateExcel.parseClipboardPayload({
      html: '<table><tr><td rowspan="500" colspan="50">x</td></tr></table>'
    }), /20000/);
    const fractionalSpan = templateExcel.parseClipboardPayload({
      html: '<table><tr><td colspan="2.5">x</td></tr></table>'
    });
    assert.strictEqual(fractionalSpan.stats.cols, 2);
    assert(check({ ranges: fractionalSpan.ranges }).valid);
    dom.window.close();
  });

  await t.test("oversized clipboard is rejected before draft import", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    assert.throws(
      () => service.parseClipboardPayload({ html: `<table><!--${"x".repeat(2000001)}--></table>` }),
      /safe limit/i
    );
  });

  await t.test("repeated Excel cell formatting is compacted into ranges", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const service = dom.window.AbapViewerRuntime.services.templateExcel;
    const cells = Array.from({ length: 8 }, (_, index) => (
      `<td style="background-color:#dbeef4;font-weight:bold;border:none">${index < 2 ? `T${index + 1}` : ""}</td>`
    ));
    const parsed = service.parseClipboardPayload({
      html: `<table><tr>${cells.slice(0, 4).join("")}</tr><tr>${cells.slice(4).join("")}</tr></table>`
    });
    assert(
      Object.keys(parsed.ranges).length <= 3,
      `Expected compact style and text overlays, got ${Object.keys(parsed.ranges).length} ranges.`
    );
    assert.strictEqual(parsed.ranges["A1:D2"].background, "#dbeef4");
  });

  await t.test("Template Editor locates escaped text, inserts paths, formats drafts, and diagnoses other keys", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const { window } = dom;
    const runtime = window.AbapViewerRuntime;
    const { state } = runtime;
    const escapedText = 'Value "quoted" \\ path {objectType}';
    state.templateConfig.templates.WRITE = { A1: { text: escapedText } };
    state.templateConfig.templates.READ_TABLE = { A1: { text: "Other key" } };
    const storageKey = runtime.constants.TEMPLATE_CONFIG_STORAGE_KEY_V1;
    const persistedBefore = window.localStorage.getItem(storageKey);

    try {
      runtime.services.template.openTemplateConfigModal();
      await waitForViewerUi(window);
      const currentPage = () => Array.from(window.document.querySelectorAll(".template-dynamic-page"))
        .find((node) => String(node.textContent || "").includes("Template Editor"));
      assert(currentPage(), "Expected Template Editor page.");
      const select = () => currentPage().querySelector(".template-builder-key-field select");
      const editor = () => currentPage().querySelector(".template-builder-textarea");
      const action = (label) => Array.from(currentPage().querySelectorAll("button"))
        .find((button) => String(button.textContent || "").trim() === label);
      const selectKey = async (key) => {
        select().value = key;
        select().dispatchEvent(new window.Event("change", { bubbles: true }));
        await waitForViewerUi(window);
      };

      await selectKey("WRITE");
      const previewCell = currentPage().querySelector('.template-config-live-preview td[data-template-range-key="A1"]');
      assert(previewCell, "Expected the live preview WRITE A1 cell.");
      previewCell.click();
      const textArea = editor();
      const selectedRawText = textArea.value.slice(textArea.selectionStart, textArea.selectionEnd);
      assert.strictEqual(selectedRawText, JSON.stringify(escapedText).slice(1, -1), "Expected preview navigation to select the escaped JSON string body.");

      action("Insert placeholder").click();
      const picker = currentPage().querySelector(".template-placeholder-picker");
      assert(picker && !picker.hidden, "Expected the placeholder picker to open.");
      const search = picker.querySelector('input[type="search"]');
      search.value = "objectType";
      search.dispatchEvent(new window.Event("input", { bubbles: true }));
      const pathOption = Array.from(picker.querySelectorAll("button"))
        .find((button) => String(button.textContent || "").trim().startsWith("{objectType}"));
      assert(pathOption, "Expected the objectType placeholder with a sample value.");
      pathOption.click();
      assert.strictEqual(JSON.parse(editor().value).A1.text, "{objectType}", "Expected the selected text to be replaced by the inserted placeholder.");

      editor().value = '{"A1":{"text":"{objectType}"}}';
      editor().dispatchEvent(new window.Event("input", { bubbles: true }));
      action("Format JSON").click();
      assert(editor().value.includes("\n"), "Expected Format JSON to pretty-print the current draft.");
      assert.strictEqual(JSON.parse(editor().value).A1.text, "{objectType}");
      assert.strictEqual(window.localStorage.getItem(storageKey), persistedBefore, "Draft edits must not persist before Apply.");

      await selectKey("READ_TABLE");
      const invalidEditor = editor();
      invalidEditor.value = "{";
      invalidEditor.dispatchEvent(new window.Event("input", { bubbles: true }));
      await selectKey("WRITE");
      action("Apply").click();
      const errorButtons = Array.from(currentPage().querySelectorAll("button.template-json-error-link"));
      assert(errorButtons.some((button) => String(button.textContent || "").includes("READ_TABLE")), "Expected Apply diagnostics to include the invalid non-selected key.");
      const readTableError = errorButtons.find((button) => String(button.textContent || "").includes("READ_TABLE"));
      assert(readTableError, "Expected a READ_TABLE diagnostic button. Buttons=" + errorButtons.map((button) => button.textContent).join(" | "));
      readTableError.click();
      assert.strictEqual(select().value, "READ_TABLE", "Expected an error link to navigate to the invalid key.");
      assert.strictEqual(editor().selectionStart, editor().value.length, "Expected the invalid JSON diagnostic to select the parse-error offset.");
      assert.strictEqual(window.localStorage.getItem(storageKey), persistedBefore, "A failed Apply must not persist any draft key.");
    } finally {
      dom.window.close();
    }
  });

  await t.test("Template Editor discards a draft on Back and persists it on Apply", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    try {
      const { document, Event, AbapViewerRuntime: runtime } = dom.window;
      const initial = JSON.stringify(runtime.state.templateConfig);
      for (const action of ["Back", "Apply"]) {
        document.querySelector("#templateApplyBtn").click();
        const page = document.querySelector(".template-dynamic-page");
        const editor = page.querySelector(".template-builder-textarea");
        editor.value = JSON.stringify({ squareCells: false, A1: { text: "Edited in Template Editor" } });
        editor.dispatchEvent(new Event("input", { bubbles: true }));
        assert.strictEqual(JSON.stringify(runtime.state.templateConfig), initial);
        Array.from(page.querySelectorAll(".modal-actions button"))
          .find((button) => button.textContent === action).click();
        assert.strictEqual(document.querySelector(".template-dynamic-page"), null);
        if (action === "Back") {
          assert.strictEqual(JSON.stringify(runtime.state.templateConfig), initial);
        }
      }
      assert(JSON.stringify(runtime.state.templateConfig).includes("Edited in Template Editor"));
      const stored = dom.window.localStorage.getItem(runtime.constants.TEMPLATE_CONFIG_STORAGE_KEY_V1);
      assert.deepStrictEqual(JSON.parse(stored), JSON.parse(JSON.stringify(runtime.state.templateConfig)));
    } finally {
      dom.window.close();
    }
  });

  await t.test("Template Editor validates unedited saved styles before Apply", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const { window } = dom;
    try {
      const runtime = window.AbapViewerRuntime;
      const key = Object.keys(runtime.state.templateConfig.templates)[0];
      runtime.state.templateConfig.templates[key] = { A1: { background: "#zzzzzz" } };
      runtime.services.template.openTemplateConfigModal();
      await waitForViewerUi(window);
      const page = Array.from(window.document.querySelectorAll(".template-dynamic-page"))
        .find((node) => String(node.textContent || "").includes("Template Editor"));
      assert(page, "Expected Template Editor page.");
      Array.from(page.querySelectorAll("button"))
        .find((button) => button.textContent.trim() === "Apply")
        .click();
      assert(page.isConnected, "Invalid saved styles must keep the editor open.");
      assert.match(page.querySelector(".template-error").textContent, /color|background/i);
      const editor = page.querySelector(".template-builder-textarea");
      editor.value = JSON.stringify({ A1: { "font size": 0 } });
      editor.dispatchEvent(new window.Event("input", { bubbles: true }));
      Array.from(page.querySelectorAll("button"))
        .find((button) => button.textContent.trim() === "Apply")
        .click();
      assert.match(page.querySelector(".template-error").textContent, /positive number/i);
    } finally {
      dom.window.close();
    }
  });

  await t.test("Template Editor names added and cloned keys and protects built-ins", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const { window } = dom;
    try {
      const runtime = window.AbapViewerRuntime;
      runtime.services.template.openTemplateConfigModal();
      await waitForViewerUi(window);
      const page = Array.from(window.document.querySelectorAll(".template-dynamic-page"))
        .find((node) => String(node.textContent || "").includes("Template Editor"));
      assert(page, "Expected Template Editor page.");
      const select = () => page.querySelector(".template-builder-key-field select");
      const button = (label) => Array.from(page.querySelectorAll("button"))
        .find((item) => item.textContent.trim() === label);
      select().value = "WRITE";
      select().dispatchEvent(new window.Event("change", { bubbles: true }));
      const builtInDelete = button("Delete Key");
      assert(builtInDelete.disabled, "Built-in keys must not expose a delete action that Apply will undo.");
      assert.match(builtInDelete.title, /restored on Apply/i);

      const prompts = ["missing-type", "missing-type-copy"];
      window.prompt = () => prompts.shift();
      button("Add Key").click();
      assert.strictEqual(select().value, "MISSING-TYPE");
      button("Clone Key").click();
      assert.strictEqual(select().value, "MISSING-TYPE-COPY");
      assert.strictEqual(button("Delete Key").disabled, false, "Custom keys must remain deletable.");
    } finally {
      dom.window.close();
    }
  });

  await t.test("optimization keeps clipboard geometry, styles and values across sparse inputs", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    try {
      const excel = dom.window.AbapViewerRuntime.services.templateExcel;
      let seed = 20261213;
      const choose = (items) => {
        seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
        return items[seed % items.length];
      };
      for (let sample = 0; sample < 32; sample++) {
        const ranges = { "B2:C2": { merge: true, text: choose(["", "x"]) } };
        for (const column of "DCBA") {
          for (const row of [3, 1]) {
            ranges[column + row] = choose([{}, { text: " " }, { text: "" }, { text: "0" }, { bold: true }, { italic: true }, { wrap: false }]);
          }
        }
        const compact = excel.optimizeRanges(ranges);
        assert.deepStrictEqual(excel.buildClipboardPayload("WRITE", compact), excel.buildClipboardPayload("WRITE", ranges), "sample " + sample);
        assert.strictEqual(JSON.stringify(excel.optimizeRanges(compact)), JSON.stringify(compact), "sample " + sample);
      }
    } finally { dom.window.close(); }
  });

  await t.test("partial paste preserves the other layer and rejects hidden text", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    try {
      const excel = dom.window.AbapViewerRuntime.services.templateExcel;
      const old = { ranges: { "A1:B1": { merge: true, bold: true, text: "{objectType}" }, A2: { text: "keep" } } };
      const fresh = excel.parseClipboardPayload({ html: '<table><tr><td style="color:#123456">New</td><td></td></tr></table>' });
      const format = excel.pasteRanges(old, fresh, "format");
      assert.strictEqual(format.A1.text, "{objectType}");
      assert.strictEqual(format.A1["font color"], "#123456");
      assert.strictEqual(format.A2.text, "keep");
      const text = excel.pasteRanges(old, fresh, "text");
      assert.deepStrictEqual({ ...text["A1:B1"] }, { merge: true, bold: true, text: "New" });
      const tsv = excel.parseClipboardPayload({ text: "one\ttwo" });
      assert.throws(() => excel.pasteRanges(old, tsv, "format"), /formatted/);
      assert.throws(() => excel.pasteRanges(old, tsv, "text"), /B1 inside merged/);
      assert.strictEqual(old.ranges["A1:B1"].text, "{objectType}");
    } finally { dom.window.close(); }
  });

  await t.test("paste comparison, explicit path correction, undo and cell editing stay in the draft", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    try {
      const { window } = dom;
      const runtime = window.AbapViewerRuntime;
      const original = { ranges: { A1: { text: "{objectType}", bold: true }, B1: { text: "keep" } } };
      runtime.state.templateConfig.templates.WRITE = original;
      runtime.services.template.openTemplateConfigModal();
      const page = window.document.querySelector(".template-dynamic-page");
      const find = (selector) => page.querySelector(selector);
      const click = (name) => Array.from(page.querySelectorAll("button")).find((item) => item.textContent === name).click();
      const editor = () => find(".template-builder-textarea");
      const key = find(".template-builder-key-field select");
      key.value = "WRITE";
      key.dispatchEvent(new window.Event("change"));
      click("Paste from Excel");
      const paste = new window.Event("paste", { bubbles: true, cancelable: true });
      Object.defineProperty(paste, "clipboardData", { value: { getData: (type) => type === "text/html"
        ? '<table><tr><td style="font-style:italic">{objectTypo}</td><td>{missingInSample}</td></tr></table>' : "" } });
      find(".template-excel-paste-zone").dispatchEvent(paste);
      assert.match(find(".template-excel-import-warnings").textContent, /Removed \{objectType\}/);
      assert.match(find(".template-excel-import-warnings").textContent, /Not found in sample/);
      assert.strictEqual(page.querySelectorAll(".template-excel-compare table").length, 2);
      assert(find(".template-excel-changed"));
      assert.deepStrictEqual(JSON.parse(editor().value), original);
      click("Use {objectType}");
      const mode = find('[aria-label="Paste mode"]');
      mode.value = "format";
      mode.dispatchEvent(new window.Event("change"));
      assert(!find(".template-excel-import-warnings"));
      click("Replace selected key");
      assert.deepStrictEqual(JSON.parse(editor().value).ranges.A1, { italic: true, text: "{objectType}" });
      click("Undo");
      assert.deepStrictEqual(JSON.parse(editor().value), original);
      click("Redo");
      const cell = find('.template-config-live-preview td[data-source-cell="A1"]');
      cell.click();
      assert(cell.classList.contains("template-range-selected"));
      cell.dispatchEvent(new window.MouseEvent("dblclick", { bubbles: true }));
      find(".template-cell-draft textarea").value = "After";
      click("Save cell");
      assert.strictEqual(JSON.parse(editor().value).ranges.A1.text, "After");
      editor().value = "{";
      editor().dispatchEvent(new window.Event("input"));
      click("Undo");
      assert.strictEqual(JSON.parse(editor().value).ranges.A1.text, "After");
      click("Redo");
      assert.strictEqual(editor().value, "{");
      window.confirm = () => false;
      click("Back");
      assert(page.isConnected);
      assert.strictEqual(runtime.state.templateConfig.templates.WRITE, original);
    } finally { dom.window.close(); }
  });

  await t.test("Text Only fixes the correct source when several merged cells have the same typo", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    try {
      const { window } = dom;
      const runtime = window.AbapViewerRuntime;
      runtime.state.templateConfig.templates.WRITE = { "A1:B1": { merge: true }, "C1:D1": { merge: true } };
      runtime.services.template.openTemplateConfigModal();
      const page = window.document.querySelector(".template-dynamic-page");
      const click = (name) => Array.from(page.querySelectorAll("button")).find((item) => item.textContent === name).click();
      const key = page.querySelector(".template-builder-key-field select");
      key.value = "WRITE";
      key.dispatchEvent(new window.Event("change"));
      click("Paste from Excel");
      const mode = page.querySelector('[aria-label="Paste mode"]');
      mode.value = "text";
      mode.dispatchEvent(new window.Event("change"));
      const paste = new window.Event("paste", { bubbles: true, cancelable: true });
      Object.defineProperty(paste, "clipboardData", { value: { getData: (type) => type === "text/plain" ? "{objectTypo}\t\t{objectTypo}" : "" } });
      page.querySelector(".template-excel-paste-zone").dispatchEvent(paste);
      const fixes = page.querySelectorAll(".template-excel-import-warnings button");
      assert.strictEqual(fixes.length, 2);
      fixes[1].click();
      click("Replace selected key");
      const result = JSON.parse(page.querySelector(".template-builder-textarea").value);
      assert.deepStrictEqual(result["A1:B1"], { merge: true, text: "{objectTypo}" });
      assert.deepStrictEqual(result["C1:D1"], { merge: true, text: "{objectType}" });
    } finally { dom.window.close(); }
  });

  await t.test("Template Editor exposes staged Excel actions", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const { window } = dom;
    window.AbapViewerRuntime.services.template.openTemplateConfigModal();
    await waitForViewerUi(window);
    const page = Array.from(window.document.querySelectorAll(".template-dynamic-page"))
      .find((node) => String(node.textContent || "").includes("Template Editor"));
    assert(page, "Expected Template Editor page.");
    const labels = Array.from(page.querySelectorAll("button")).map((button) => String(button.textContent || "").trim());
    assert(labels.includes("Copy to Excel"));
    assert(labels.includes("Paste from Excel"));
    assert(page.querySelector(".template-excel-status"), "Expected a dedicated Excel status message area.");

    const keySelect = page.querySelector(".template-builder-key-field select");
    keySelect.value = "READ_TABLE";
    keySelect.dispatchEvent(new window.Event("change", { bubbles: true }));
    await waitForViewerUi(window);
    const getDraft = () => JSON.parse(page.querySelector(".template-builder-textarea").value);
    const button = (label) => Array.from(page.querySelectorAll("button"))
      .find((item) => item.textContent.trim() === label);
    const original = getDraft();
    const originalRanges = original.ranges || original;
    assert.strictEqual(originalRanges["A1:T1"].border, "outside-thin");
    assert.strictEqual(originalRanges["U1:AN1"].border, "outside-thin");

    button("Paste from Excel").click();
    const clipboard = new window.Event("paste", { bubbles: true, cancelable: true });
    Object.defineProperty(clipboard, "clipboardData", {
      value: { getData: (type) => type === "text/html" ? "<table><tr><td>Imported draft</td></tr></table>" : "" }
    });
    page.querySelector(".template-excel-paste-zone").dispatchEvent(clipboard);
    assert.deepStrictEqual(getDraft(), original, "A clipboard preview must not change the editor draft.");
    button("Replace selected key").click();
    const imported = getDraft();
    assert.deepStrictEqual(imported._options, original._options);
    assert.strictEqual((imported.ranges || imported).A1.text, "Imported draft");
    const stored = window.AbapViewerRuntime.state.templateConfig.templates.READ_TABLE;
    assert.deepStrictEqual(JSON.parse(JSON.stringify(stored)), original);
    dom.window.close();
  });

  await t.test("Template Editor clears a staged Excel preview after a later paste fails", async () => {
    const dom = await renderFixture("WRITE 'X'.");
    const { window } = dom;
    try {
      window.AbapViewerRuntime.services.template.openTemplateConfigModal();
      await waitForViewerUi(window);
      const page = Array.from(window.document.querySelectorAll(".template-dynamic-page"))
        .find((node) => String(node.textContent || "").includes("Template Editor"));
      assert(page, "Expected Template Editor page.");
      const pasteButton = () => Array.from(page.querySelectorAll("button"))
        .find((button) => button.textContent.trim() === "Paste from Excel");
      const paste = (html, text = "") => {
        const event = new window.Event("paste", { bubbles: true, cancelable: true });
        Object.defineProperty(event, "clipboardData", {
          value: { getData: (type) => type === "text/html" ? html : text }
        });
        page.querySelector(".template-excel-paste-zone").dispatchEvent(event);
      };

      pasteButton().click();
      paste("<table><tr><td>First preview</td></tr></table>");
      assert(page.querySelector(".template-excel-import-preview"), "Expected the first Excel paste to create a preview.");
      assert(Array.from(page.querySelectorAll("button")).some((button) => button.textContent.trim() === "Replace selected key"));

      paste("", "");
      assert.strictEqual(page.querySelector(".template-excel-import-preview"), null, "A failed second paste must remove the stale preview.");
      assert.strictEqual(
        Array.from(page.querySelectorAll("button")).some((button) => button.textContent.trim() === "Replace selected key"),
        false,
        "A failed second paste must remove the stale Replace action."
      );
      assert.match(page.querySelector(".template-error").textContent, /no HTML or text/i);
      assert(page.querySelector(".template-excel-paste-zone"), "The paste panel should remain available after the error.");
    } finally {
      dom.window.close();
    }
  });
});

defineFocusedTest(test, "viewer template cell text editing contracts", ["template-cell-text-edit"], async (t) => {
  assertViewerFixtureDirectoriesStayInSync();

  await t.test("text edits update both flat and wrapped template ranges", async () => {
    const editCell = async (definition, readSavedDefinition) => {
      const dom = await renderFixture("WRITE 'X'.");
      const { window } = dom;
      const runtime = window.AbapViewerRuntime;
      const { els, state } = runtime;
      try {
        state.templateConfig.templates.WRITE = definition;
        runtime.api.renderTemplatePreview();
        els.rightTabTemplateBtn.click();
        await waitForViewerUi(window);

        const findCell = () => els.templatePreviewOutput
          .querySelector('table[data-object-type="WRITE"] td[data-template-range-key="A1"]');
        const initialCell = findCell();
        assert(initialCell, "Expected the WRITE A1 Template cell.");
        assert.strictEqual(String(initialCell.textContent || "").trim(), "before");

        initialCell.dispatchEvent(new window.MouseEvent("dblclick", { bubbles: true }));
        await waitForViewerUi(window);
        const modal = Array.from(window.document.querySelectorAll(".modal"))
          .find((item) => !item.hidden && String(item.textContent || "").includes("Edit Template Cell"));
        assert(modal, "Expected the Template cell editor modal.");
        const textTab = Array.from(modal.querySelectorAll("button"))
          .find((button) => String(button.textContent || "").trim() === "Template Text");
        assert(textTab, "Expected the Template Text editor tab.");
        textTab.click();
        await waitForViewerUi(window);
        const textarea = modal.querySelector("textarea.template-config-json");
        assert(textarea, "Expected the Template Text textarea.");
        textarea.value = "after";
        textarea.dispatchEvent(new window.Event("input", { bubbles: true }));
        const save = Array.from(modal.querySelectorAll("button"))
          .find((button) => String(button.textContent || "").trim() === "Save");
        assert(save, "Expected the Template cell Save button.");
        save.click();
        await waitForViewerUi(window);

        const savedDefinition = readSavedDefinition(state.templateConfig.templates.WRITE);
        assert.strictEqual(savedDefinition.text, "after");
        const updatedCell = findCell();
        assert(updatedCell, "Expected the edited WRITE A1 Template cell.");
        assert.strictEqual(String(updatedCell.textContent || "").trim(), "after");
      } finally {
        dom.window.close();
      }
    };

    await editCell(
      { A1: { text: "before" } },
      (definition) => definition.A1
    );
    await editCell(
      { ranges: { A1: { text: "before" } } },
      (definition) => definition.ranges.A1
    );
  });
});
