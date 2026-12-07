"use strict";

const fs = require("fs");
const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const { loadViewerDom } = require("./helpers/viewer-harness");
const {
  assert,
  assertViewerFixtureDirectoriesStayInSync,
  findDataDeclGroup,
  findDataDeclRow,
  getDeclOverrideStorageKeyFromRuntime,
  openTemplateCellDescriptionTab,
  path,
  renderFixture,
  saveTemplateCellDescription,
  waitForViewerUi,
  VIEWER_CONFIG_STORAGE_KEYS
} = require("./helpers/viewer-contract-test-helpers");

async function assertDataCatalogGroupsEverySourceDeclaration() {
  const source = [
    'TABLES sflight. "Flight work area description',
    "TYPES ty_code TYPE string.",
    "DATA gv_root TYPE ty_code. \"Root description",
    "CONSTANTS gc_kind TYPE string VALUE 'A'. \"Kind description",
    "PERFORM frm_catalog USING gv_root.",
    "FORM frm_catalog USING iv_value TYPE string.",
    "  DATA lv_local TYPE string. \"Local description",
    "  DATA(lv_inline) = iv_value.",
    "  FIELD-SYMBOLS <fs_value> TYPE string.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabDescBtn.click();
  await waitForViewerUi(window);

  assert.strictEqual(String(els.rightTabDescBtn.textContent || "").trim(), "Data");
  assert.strictEqual(String(els.rightPanelTitle.textContent || "").trim(), "Data");
  assert.strictEqual(els.declDescMissingOnly.checked, false, "Data must show every declaration by default.");

  const globalGroup = findDataDeclGroup(els, "GLOBAL");
  const formGroup = findDataDeclGroup(els, "FORM:FRM_CATALOG");
  assert(globalGroup, "Expected a Global declaration group.");
  assert(formGroup, "Expected a FORM:FRM_CATALOG declaration group.");
  assert(findDataDeclRow(globalGroup, "ty_code"), "Expected TYPES in the Global group.");
  const tablesRow = findDataDeclRow(globalGroup, "sflight");
  assert(tablesRow, "Expected TABLES work area in the Global group.");
  assert(String(tablesRow.querySelector('[data-column="code-description"]')?.textContent || "").includes("Flight work area description"));
  assert(findDataDeclRow(globalGroup, "gv_root"), "Expected DATA in the Global group.");
  assert(findDataDeclRow(globalGroup, "gc_kind"), "Expected CONSTANTS in the Global group.");
  assert(findDataDeclRow(formGroup, "iv_value"), "Expected FORM_PARAM in the FORM group.");
  assert(findDataDeclRow(formGroup, "lv_local"), "Expected local DATA in the FORM group.");
  assert(findDataDeclRow(formGroup, "lv_inline"), "Expected INLINE data in the FORM group.");
  assert(findDataDeclRow(formGroup, "<fs_value>"), "Expected FIELD-SYMBOLS in the FORM group.");

  const expectedKeys = new Set((state.data.decls || [])
    .filter((decl) => {
      const objectType = String(decl && decl.objectType || "").toUpperCase();
      const scopeType = String(decl && decl.scopeType || "").toUpperCase();
      return decl && decl.name
        && !["SYSTEM", "CONDITION", "PATH_DECL"].includes(objectType)
        && !["SYSTEM", "PATH"].includes(scopeType);
    })
    .map((decl) => getDeclOverrideStorageKeyFromRuntime(window, decl))
    .filter(Boolean));
  const renderedKeys = new Set(Array.from(els.declDescTable.querySelectorAll("tbody tr[data-source-decl-key]"))
    .map((row) => String(row.getAttribute("data-source-decl-key") || ""))
    .filter(Boolean));
  assert.deepStrictEqual(Array.from(renderedKeys).sort(), Array.from(expectedKeys).sort());

  const headerLabels = Array.from(globalGroup.querySelectorAll("thead th"))
    .map((cell) => String(cell.textContent || "").trim());
  assert.deepStrictEqual(headerLabels, [
    "Type",
    "Technical ID",
    "Trace → Root",
    "Code description",
    "User description",
    "Effective description",
    "Edit"
  ]);

  dom.window.close();
}

async function assertOutputFeatureRemoved() {
  const sourceFiles = [
    "viewer/index.html",
    "viewer/app/core/00-service-registry.js",
    "viewer/app/core/01-runtime-state.js",
    "viewer/app/descriptions/01-normalize-and-desc.js",
    "viewer/app/perform/01-perform-sources.js",
    "viewer/app/template/01-path-resolver.js",
    "viewer/app/output/01-output-render.js",
    "viewer/app/ui/01-navigation.js",
    "viewer/app/parser/01-parser-controller.js",
    "viewer/app/bootstrap/01-bootstrap.js"
  ];
  const removedRuntimeTokens = [
    "rightTabOutputBtn",
    'id="output"',
    "els.output",
    'rightTab === "output"',
    "renderOutput",
    "outputVirtual",
    "pendingOutputViewportAnchor",
    "expandAllBtn",
    "collapseAllBtn",
    "clearFiltersBtn"
  ];
  for (const sourceFile of sourceFiles) {
    const sourceText = fs.readFileSync(path.resolve(__dirname, "..", sourceFile), "utf8");
    for (const token of removedRuntimeTokens) {
      assert(!sourceText.includes(token), `Expected ${sourceFile} not to retain removed Output runtime token ${token}.`);
    }
  }

  const dom = await renderFixture('DATA gv_value TYPE string. "Value description');
  const { window } = dom;
  const { document } = window;
  const { els, state, api } = window.AbapViewerRuntime;

  assert.strictEqual(document.querySelector("#rightTabOutputBtn"), null);
  assert.strictEqual(document.querySelector("#output"), null);
  assert.strictEqual(document.querySelector("#expandAllBtn"), null);
  assert.strictEqual(document.querySelector("#collapseAllBtn"), null);
  assert.strictEqual(document.querySelector("#clearFiltersBtn"), null);
  assert.strictEqual(Object.prototype.hasOwnProperty.call(els, "rightTabOutputBtn"), false);
  assert.strictEqual(Object.prototype.hasOwnProperty.call(els, "output"), false);
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state, "collapsedIds"), false);
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state, "selectedId"), false);
  assert.strictEqual(Object.prototype.hasOwnProperty.call(state, "outputVirtual"), false);
  assert.strictEqual(typeof api.renderOutput, "undefined");

  api.setRightTab("output");
  await waitForViewerUi(window);
  assert.strictEqual(state.rightTab, "template");
  assert.strictEqual(els.templatePreviewPanel.hidden, false);
  assert.strictEqual(els.declDescPanel.hidden, true);

  els.rightTabDescBtn.click();
  await waitForViewerUi(window);
  assert.strictEqual(state.rightTab, "descriptions");
  assert.strictEqual(els.declDescPanel.hidden, false);

  dom.window.close();
}

async function assertSyntheticStructFieldScopeAndUnknownFallback() {
  const source = [
    'DATA amount TYPE i. "Amount',
    "TYPES: BEGIN OF ty_inner,",
    '         zip TYPE i, "Postcode',
    "       END OF ty_inner.",
    "TYPES: BEGIN OF ty_address,",
    "         inner TYPE ty_inner,",
    "       END OF ty_address.",
    "DATA: other TYPE ty_address, addr TYPE ty_address.",
    "DATA out TYPE i.",
    "out = addr-inner-zip + amount.",
    "out = addr-typo.",
    "FORM f.",
    "  DATA: BEGIN OF addr, local TYPE i, END OF addr.",
    "  out = addr-inner-zip.",
    "ENDFORM.",
    "out = addr-inner-zip."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;
  const assignments = [];
  const walk = (objects) => {
    for (const object of Array.isArray(objects) ? objects : []) {
      if (String(object.objectType || "").toUpperCase() === "ASSIGNMENT") {
        assignments.push(object);
      }
      walk(object.children);
    }
  };
  walk(state.data.objects);
  const localAssignment = assignments.find((object) => Number(object.lineStart) === 14);
  assert(localAssignment, "Expected the local assignment to remain in the FORM subtree.");
  assert.strictEqual(localAssignment.values.expr.decl.scopeLabel, "FORM:F");
  assert.strictEqual(localAssignment.values.expr.decl.structLineStart, 13);

  els.rightTabDescBtn.click();
  await waitForViewerUi(window);
  const globalFieldRow = els.declDescTable.querySelector('tr[data-decl-name="addr-inner-zip"][data-line-start="3"]');
  assert(globalFieldRow, "Expected the global field row to jump to the type field declaration.");
  const unknownFieldRow = els.declDescTable.querySelector('tr[data-decl-name="addr-typo"]');
  assert(unknownFieldRow, "Expected the synthetic unresolved field row in Data.");
  assert.notStrictEqual(unknownFieldRow.getAttribute("data-line-start"), "11");
  assert.strictEqual(unknownFieldRow.querySelector("td:nth-child(2) > div > div").style.cursor, "pointer");
  unknownFieldRow.querySelector("td:nth-child(2) > div > div").click();
  assert.equal(els.inputText.value.slice(els.inputText.selectionStart, els.inputText.selectionEnd), "addr TYPE ty_address");
  dom.window.close();

  const unknownDom = await renderFixture("IF gs_unknown-field = 1.\nENDIF.");
  const unknownRuntime = unknownDom.window.AbapViewerRuntime;
  const unknownDecl = unknownRuntime.state.data.decls.find((decl) => decl.sourceUnknown === true);
  assert(unknownDecl, "Expected an editable synthetic field when the source root is unknown.");
  assert(unknownRuntime.services.descriptions.getDeclOverrideStorageKey(unknownDecl));
  unknownRuntime.els.rightTabDescBtn.click();
  await waitForViewerUi(unknownDom.window);
  const unresolvedRow = unknownRuntime.els.declDescTable.querySelector('tr[data-decl-name="gs_unknown-field"]');
  assert(unresolvedRow, "Expected the unknown synthetic field in Data.");
  assert.strictEqual(unresolvedRow.hasAttribute("data-line-start"), false);
  assert.strictEqual(unresolvedRow.querySelector("td:nth-child(2) > div > div").style.cursor, "");
  unknownDom.window.close();
}

async function assertWholeStructTraceKeepsLeafRootsIndependent() {
  const source = [
    "DATA: BEGIN OF alpha,", 'zip TYPE i, "Postal A', 'city TYPE string, "City A', "END OF alpha.",
    "DATA: BEGIN OF beta,", 'zip TYPE i, "Postal B', 'city TYPE string, "City B', "END OF beta.",
    "CLASS lcl DEFINITION.", "PUBLIC SECTION.",
    "CLASS-METHODS relay IMPORTING payload LIKE alpha.", "ENDCLASS.",
    "CLASS lcl IMPLEMENTATION.", "METHOD relay.",
    "CALL FUNCTION 'Z_HUB' EXPORTING payload = payload.",
    "ENDMETHOD.", "ENDCLASS.",
    "PERFORM forward USING alpha.", "PERFORM forward USING beta.",
    "FORM forward USING item LIKE alpha.",
    "CALL METHOD lcl=>relay EXPORTING payload = item.", "ENDFORM.",
    "FUNCTION z_hub.", '*"*"Local Interface:', '*" IMPORTING',
    '*" VALUE(PAYLOAD) LIKE alpha', '*"------',
    "CALL FUNCTION 'Z_END' EXPORTING id = payload-zip city = payload-city.", "ENDFUNCTION.",
    "FUNCTION z_end.", '*"*"Local Interface:', '*" IMPORTING',
    '*" VALUE(ID) TYPE I', '*" VALUE(CITY) TYPE STRING', '*"------',
    "WRITE id.", "ENDFUNCTION."
  ].join("\n");
  const dom = await renderFixture(source);
  try {
    const { window } = dom;
    const { els } = window.AbapViewerRuntime;
    Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 20000 });

    const panelFor = async (tab) => {
      const isData = tab === "data";
      (isData ? els.rightTabDescBtn : els.rightTabTemplateBtn).click();
      await waitForViewerUi(window);
      return isData ? els.declDescPanel : els.templatePreviewOutput;
    };
    const selectCaller = async (tab, index) => {
      const picker = (await panelFor(tab)).querySelector('select[data-perform-form="FORWARD"]');
      picker.selectedIndex = index;
      picker.dispatchEvent(new window.Event("change", { bubbles: true }));
      await waitForViewerUi(window);
    };
    const row = name => findDataDeclRow(findDataDeclGroup(els, "FUNCTION:Z_END"), name);
    const setData = async (name, text) => {
      await panelFor("data");
      row(name).querySelector('[data-action="edit-description"]').click();
      const input = els.editStructWrap.hidden ? els.editDesc : els.editItemDesc;
      input.value = text;
      (text ? els.editSaveBtn : els.editClearBtn).click();
      await waitForViewerUi(window);
    };
    const cell = (param, expected) => {
      const call = Array.from(els.templatePreviewOutput.querySelectorAll('table[data-object-type="CALL_FUNCTION"]'))
        .find(table => table.textContent.includes("Z_END"));
      const match = Array.from(call.querySelectorAll("td")).find(td => td.textContent.includes(param + " = " + expected));
      assert(match, "Missing " + param + " = " + expected + " in " + call.textContent);
      return match;
    };
    const check = async (root, zip, city) => {
      await panelFor("data");
      for (const [param, field, desc] of [["id", "zip", zip], ["city", "city", city]]) {
        const entry = row(param);
        assert.strictEqual(entry.dataset.declKey, ("GLOBAL:" + root + "-" + field).toUpperCase());
        assert(entry.querySelector('[data-column="trace"]').textContent.endsWith(root + "-" + field));
        assert.strictEqual(entry.querySelector('[data-column="effective-description"]').textContent, root + "-" + desc);
      }
      await panelFor("template");
      cell("id", root + "-" + zip);
      cell("city", root + "-" + city);
    };
    const setTemplate = async (param, expected, text) => {
      const modal = await openTemplateCellDescriptionTab(window, cell(param, expected));
      await saveTemplateCellDescription(window, modal, text);
    };

    await selectCaller("data", 0);
    await check("alpha", "Postal A", "City A");
    await setData("id", "Dispatch");
    await check("alpha", "Dispatch", "City A");
    await setTemplate("city", "alpha-City A", "Destination");
    await check("alpha", "Dispatch", "Destination");
    await selectCaller("template", 1);
    await check("beta", "Postal B", "City B");
    await setTemplate("id", "beta-Postal B", "Billing");
    await check("beta", "Billing", "City B");
    await selectCaller("data", 0);
    await check("alpha", "Dispatch", "Destination");
    await setTemplate("city", "alpha-Destination", "");
    await setData("id", "");
    await check("alpha", "Postal A", "City A");
    await selectCaller("template", 1);
    await check("beta", "Billing", "City B");
  } finally {
    dom.window.close();
  }
}

defineFocusedTest(test, "viewer data catalog contract", ["data-catalog"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("description edit keeps draft on quota failure and retries save/clear", async () => {
    const dom = await renderFixture("DATA lv TYPE string.");
    const { window } = dom;
    try {
      const { els, state, constants } = window.AbapViewerRuntime;
      els.rightTabDescBtn.click();
      await waitForViewerUi(window);
      const row = findDataDeclRow(findDataDeclGroup(els, "GLOBAL"), "lv");
      const key = row.dataset.declKey;
      row.querySelector('[data-action="edit-description"]').click();
      els.editDesc.value = "Quota retry marker";

      const storageKey = constants.DESC_STORAGE_KEY_V2;
      const storageProto = window.Storage.prototype;
      const setItem = storageProto.setItem;
      storageProto.setItem = function (keyName, value) {
        if (keyName === storageKey) {
          throw new window.DOMException("Storage full", "QuotaExceededError");
        }
        return setItem.call(this, keyName, value);
      };
      try {
        els.editSaveBtn.click();
        assert.strictEqual(els.editModal.hidden, false, "Quota failure must keep the edit modal open.");
        assert.strictEqual(state.descOverrides[key], undefined, "Quota failure must not update runtime state.");
        assert.strictEqual(els.editDesc.value, "Quota retry marker", "The failed draft must remain editable.");
        assert.match(els.editError.textContent, /browser storage is unavailable or full/i);
      } finally {
        storageProto.setItem = setItem;
      }

      els.editSaveBtn.click();
      assert.strictEqual(els.editModal.hidden, true, "A retry after storage recovery must close the modal.");
      assert.strictEqual(state.descOverrides[key], "Quota retry marker");
      assert.strictEqual(JSON.parse(window.localStorage.getItem(storageKey))[key], "Quota retry marker");

      row.querySelector('[data-action="edit-description"]').click();
      els.editClearBtn.click();
      assert.strictEqual(state.descOverrides[key], undefined, "Clear must delete the override from runtime state.");
      assert.strictEqual(Object.prototype.hasOwnProperty.call(JSON.parse(window.localStorage.getItem(storageKey)), key), false);
    } finally {
      dom.window.close();
    }
  });

  await t.test("nested method and function calls share the source field in Data and Template", async () => {
    const source = [
      "TYPES: BEGIN OF ty_mail,",
      "        zip TYPE i, \"Postal code",
      "      END OF ty_mail.",
      "DATA gs_mail TYPE ty_mail.",
      "CLASS lcl DEFINITION.",
      "  PUBLIC SECTION.",
      "    CLASS-METHODS relay IMPORTING payload TYPE ty_mail.",
      "    CLASS-METHODS send IMPORTING code TYPE i.",
      "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.",
      "  METHOD relay.",
      "    CALL METHOD lcl=>send EXPORTING code = payload-zip.",
      "  ENDMETHOD.",
      "  METHOD send.",
      "    CALL FUNCTION 'Z_DISPATCH' EXPORTING iv_code = code.",
      "  ENDMETHOD.",
      "ENDCLASS.",
      "CALL METHOD lcl=>relay EXPORTING payload = gs_mail.",
      "FUNCTION z_dispatch.",
      "*\"----------------------------------------------------------------------",
      "*\"*\"Local Interface:",
      "*\"  IMPORTING",
      "*\"     VALUE(IV_CODE) TYPE I",
      "*\"----------------------------------------------------------------------",
      "  CALL FUNCTION 'Z_END' EXPORTING id = iv_code.",
      "ENDFUNCTION."
    ].join("\n");
    const dom = await renderFixture(source);
    try {
      const { els } = dom.window.AbapViewerRuntime;
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 10000 });
      dom.window.AbapViewerRuntime.api.renderTemplatePreview();
      await waitForViewerUi(dom.window);
      const calls = Array.from(els.templatePreviewOutput.querySelectorAll('table[data-object-type="CALL_METHOD"], table[data-object-type="CALL_FUNCTION"]'));
      for (const param of ["code", "iv_code", "id"]) {
        assert(calls.some(table => table.textContent.toLowerCase().includes(param + " = gs_mail-postal code")), param);
      }
      els.rightTabDescBtn.click();
      await waitForViewerUi(dom.window);
      for (const param of ["payload-zip", "code", "iv_code"]) {
        const row = els.declDescTable.querySelector(`tr[data-decl-name="${param}" i][data-line-start="2"]`);
        assert(row, param);
        assert(row.querySelector('[data-column="trace"]').textContent.toLowerCase().includes("gs_mail-zip"));
        assert(row.querySelector('[data-column="effective-description"]').textContent.includes("Postal code"));
      }
    } finally {
      dom.window.close();
    }
  });
  await t.test("reload and config import keep one description for aliases sharing the same root", async () => {
    const source = [
      "DATA: BEGIN OF mail,", 'zip TYPE i, "Postal code', "END OF mail.",
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS relay IMPORTING code TYPE i.", "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.", "METHOD relay.", "CALL FUNCTION 'Z_HUB' EXPORTING id = code.", "ENDMETHOD.", "ENDCLASS.",
      "lcl=>relay( mail-zip ).", "CALL FUNCTION 'Z_HUB' EXPORTING id = mail-zip.",
      "FUNCTION z_hub.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
      "CALL FUNCTION 'Z_END' EXPORTING item = id.", "ENDFUNCTION."
    ].join("\n");
    const labels = ["Via relay", "Direct call"];
    const select = async (window, index) => {
      const { state, els, api } = window.AbapViewerRuntime;
      els.rightTabDescBtn.click();
      const key = "FUNCTION:Z_HUB";
      const site = state.performSourceRegistry.getActiveCandidates(key).find(c => c.lineStart === [10, 14][index]);
      assert(site);
      api.selectPerformSourceCandidate(key, site.key);
      await waitForViewerUi(window);
      return findDataDeclRow(findDataDeclGroup(els, "FUNCTION:Z_HUB"), "id");
    };
    const check = async (window, expectedDescription) => {
      const { els } = window.AbapViewerRuntime;
      assert.strictEqual(els.inputText.value, source);
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 12000 });
      for (const i of [1, 0, 1]) {
        const row = await select(window, i);
        assert.strictEqual(row.dataset.lineStart, "2");
        assert.match(row.querySelector('[data-column="trace"]').textContent, /mail-zip/i);
        assert(row.querySelector('[data-column="effective-description"]').textContent.includes(expectedDescription));
        els.rightTabTemplateBtn.click();
        await waitForViewerUi(window);
        const call = Array.from(els.templatePreviewOutput.querySelectorAll('table[data-object-type="CALL_FUNCTION"]'))
          .find(table => table.textContent.includes("Z_END"));
        assert(call.textContent.includes(expectedDescription));
      }
    };
    const original = await renderFixture(source);
    let bundle, stored, tabInput, expectedDescription;
    try {
      const { window } = original;
      const { els, api } = window.AbapViewerRuntime;
      const firstRow = await select(window, 0);
      firstRow.querySelector('[data-action="edit-description"]').click();
      els.editDesc.value = labels[0];
      els.editSaveBtn.click();
      await waitForViewerUi(window);

      const secondRow = await select(window, 1);
      assert.strictEqual(secondRow.dataset.declKey, firstRow.dataset.declKey);
      assert(secondRow.querySelector('[data-column="effective-description"]').textContent.includes(labels[0]));
      secondRow.querySelector('[data-action="edit-description"]').click();
      els.editDesc.value = labels[1];
      els.editSaveBtn.click();
      await waitForViewerUi(window);
      expectedDescription = labels[1];

      const aliases = JSON.parse(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides));
      assert.strictEqual(Object.keys(aliases).length, 1, "Expected one stored override for aliases sharing a root.");
      bundle = JSON.parse(JSON.stringify(api.buildViewerConfigBundle(["descriptionOverrides"])));
      stored = window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides);
      tabInput = window.sessionStorage.getItem("abap-viewer.renderedInput");
    } finally { original.window.close(); }

    const reload = await loadViewerDom(window => {
      window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides, stored);
      window.sessionStorage.setItem("abap-viewer.renderedInput", tabInput);
    });
    try { await check(reload.window, expectedDescription); } finally { reload.window.close(); }

    const fresh = await renderFixture(source);
    try {
      assert(fresh.window.AbapViewerRuntime.api.importViewerConfigObject(bundle));
      await check(fresh.window, expectedDescription);
    } finally { fresh.window.close(); }
  });
  await t.test("data catalog groups every source declaration", async () => {
    await assertDataCatalogGroupsEverySourceDeclaration();
  });
  await t.test("FORM to METHOD to FUNCTION keeps identical field names at distinct columns", async () => {
    const declaration = "DATA: BEGIN OF alpha, zip TYPE i, END OF alpha, BEGIN OF beta, zip TYPE i, END OF beta.";
    const source = [
      declaration,
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS relay IMPORTING code TYPE i.", "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.", "METHOD relay.", "CALL FUNCTION 'Z_HUB' EXPORTING id = code.",
      "ENDMETHOD.", "ENDCLASS.",
      "PERFORM forward USING: alpha-zip, beta-zip.",
      "FORM forward USING item TYPE i.", "CALL METHOD lcl=>relay EXPORTING code = item.", "ENDFORM.",
      "FUNCTION z_hub.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
      "WRITE id.", "ENDFUNCTION."
    ].join("\n");
    const dom = await renderFixture(source);
    try {
      const { window } = dom;
      const { els, state, api } = window.AbapViewerRuntime;
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 20000 });
      for (const index of [1, 0, 1]) {
        els.rightTabDescBtn.click();
        await waitForViewerUi(window);
        const picker = els.declDescPanel.querySelector('select[data-perform-form="FORWARD"]');
        picker.value = state.performSourceRegistry.getActiveCandidates("FORWARD")[index].key;
        picker.dispatchEvent(new window.Event("change", { bubbles: true }));
        await waitForViewerUi(window);
        const root = index ? "beta" : "alpha";
        const expectedStart = declaration.indexOf("zip TYPE i", declaration.indexOf("BEGIN OF " + root));
        const row = findDataDeclRow(findDataDeclGroup(els, "FUNCTION:Z_HUB"), "ID");
        assert(row.querySelector('[data-column="trace"]').textContent.toLowerCase().endsWith(root + "-zip"));
        row.querySelector("td:nth-child(2) > div > div").click();
        assert.equal(els.inputText.selectionStart, expectedStart);
        assert.equal(els.inputText.selectionEnd, expectedStart + "zip TYPE i".length);
        row.querySelector('button[data-action="edit-description"]').click();
        els.editDesc.value = "Postal " + root;
        els.editSaveBtn.click();
        els.rightTabTemplateBtn.click();
        api.renderTemplatePreview();
        await waitForViewerUi(window);
        const table = els.templatePreviewOutput.querySelector('table[data-object-type="WRITE"]');
        assert(table.textContent.includes("Postal " + root));
        assert(!table.textContent.includes("Postal " + (index ? "alpha" : "beta")));
      }
    } finally {
      dom.window.close();
    }
  });
  await t.test("Data method picker and Template function picker switch nested component sources", async () => {
    const source = [
      "DATA: BEGIN OF alpha,", 'zip TYPE i, "Postal A', "END OF alpha.",
      "DATA: BEGIN OF beta,", 'zip TYPE i, "Postal B', "END OF beta.",
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS relay IMPORTING payload LIKE alpha.", "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.", "METHOD relay.", "CALL FUNCTION 'Z_HUB' EXPORTING id = payload-zip.",
      "ENDMETHOD.", "ENDCLASS.", "lcl=>relay( alpha ).", "lcl=>relay( beta ).",
      "FUNCTION z_hub.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
      "CALL FUNCTION 'Z_EXTERNAL' EXPORTING value = id.", "ENDFUNCTION.",
      "CALL FUNCTION 'Z_HUB' EXPORTING id = alpha-zip."
    ].join("\n");
    const dom = await renderFixture(source);
    try {
      const { window } = dom;
      const { state, els, api } = window.AbapViewerRuntime;
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 20000 });
      const selectSource = async (panel, key, line) => {
        const picker = panel.querySelector(`select[data-perform-form="${key}"]`);
        const candidate = state.performSourceRegistry.getActiveCandidates(key).find(item => item.lineStart === line);
        assert(picker && candidate, `Expected selectable source ${key} at line ${line}`);
        picker.value = candidate.key;
        picker.dispatchEvent(new window.Event("change", { bubbles: true }));
        await waitForViewerUi(window);
      };
      const data = async () => { els.rightTabDescBtn.click(); await waitForViewerUi(window); };
      const template = async () => {
        els.rightTabTemplateBtn.click();
        api.renderTemplatePreview();
        await waitForViewerUi(window);
        return Array.from(els.templatePreviewOutput.querySelectorAll('table[data-object-type="CALL_FUNCTION"]'))
          .find(table => table.textContent.includes("Z_EXTERNAL"));
      };
      const assertRoot = (scope, param, line, root) => {
        const row = findDataDeclRow(findDataDeclGroup(els, scope), param);
        assert.strictEqual(row.dataset.lineStart, String(line));
        assert(row.querySelector('[data-column="trace"]').textContent.toLowerCase().endsWith(root + "-zip"));
      };
      await data();
      await selectSource(els.declDescPanel, "METHOD:LCL=>RELAY", 17);
      await selectSource(els.declDescPanel, "FUNCTION:Z_HUB", 13);
      assertRoot("METHODSIG:LCL=>RELAY", "payload-zip", 5, "beta");
      assertRoot("FUNCTION:Z_HUB", "id", 5, "beta");
      assert((await template()).textContent.includes("Postal B"));
      await selectSource(els.templatePreviewOutput, "FUNCTION:Z_HUB", 25);
      assert((await template()).textContent.includes("Postal A"));
      await data();
      assertRoot("FUNCTION:Z_HUB", "id", 2, "alpha");
      assertRoot("METHODSIG:LCL=>RELAY", "payload-zip", 5, "beta");
    } finally {
      dom.window.close();
    }
  });
  await t.test("nested CALL METHOD/FUNCTION description edits stay scoped across Data and Template", async () => {
    const source = [
      "DATA: BEGIN OF alpha,", 'zip TYPE i, "Postal A', "END OF alpha.",
      "DATA: BEGIN OF beta,", 'zip TYPE i, "Postal B', "END OF beta.",
      'DATA scalar TYPE i. "Scalar root',
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.",
      "CLASS-METHODS relay IMPORTING payload LIKE alpha.",
      "CLASS-METHODS relay_scalar IMPORTING code TYPE i OPTIONAL.",
      "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.",
      "METHOD relay.", "CALL FUNCTION 'Z_HUB' EXPORTING id = payload-zip.", "ENDMETHOD.",
      "METHOD relay_scalar.", "CALL FUNCTION 'Z_SCALAR' EXPORTING id = code.", "ENDMETHOD.",
      "ENDCLASS.",
      "CALL METHOD lcl=>relay EXPORTING payload = alpha.",
      "CALL METHOD lcl=>relay EXPORTING payload = beta.",
      "CALL METHOD lcl=>relay_scalar EXPORTING code = scalar.",
      "CALL METHOD lcl=>relay_scalar EXPORTING code = 1.",
      "CALL METHOD lcl=>relay_scalar.",
      "FUNCTION z_hub.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
      "CALL FUNCTION 'Z_EXTERNAL' EXPORTING value = id.", "ENDFUNCTION.",
      "FUNCTION z_scalar.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
      "CALL FUNCTION 'Z_END' EXPORTING id = id.", "ENDFUNCTION."
    ].join("\n");
    const dom = await renderFixture(source);
    try {
      const { window } = dom;
      const { state, els, api } = window.AbapViewerRuntime;
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 20000 });

      const selectSource = async (panel, key, line) => {
        const picker = panel.querySelector(`select[data-perform-form="${key}"]`);
        const candidate = state.performSourceRegistry.getActiveCandidates(key).find(item => item.lineStart === line);
        assert(picker && candidate, `Expected selectable source ${key} at line ${line}`);
        picker.value = candidate.key;
        picker.dispatchEvent(new window.Event("change", { bubbles: true }));
        await waitForViewerUi(window);
      };
      const selectNestedSource = async (panel, methodKey, methodLine, functionKey, functionLine) => {
        await selectSource(panel, methodKey, methodLine);
        await selectSource(panel, functionKey, functionLine);
      };
      const dataTab = async () => {
        els.rightTabDescBtn.click();
        await waitForViewerUi(window);
      };
      const templateTab = async () => {
        els.rightTabTemplateBtn.click();
        api.renderTemplatePreview();
        await waitForViewerUi(window);
      };
      const dataRow = (scope, name) => findDataDeclRow(findDataDeclGroup(els, scope), name);
      const editData = async (row, text, expectedInitial) => {
        assert(row, "Expected a Data declaration row to edit.");
        row.querySelector('button[data-action="edit-description"]').click();
        await waitForViewerUi(window);
        assert.strictEqual(els.editModal.hidden, false, "Expected the Data description editor to open.");
        if (expectedInitial !== undefined) {
          assert.strictEqual(els.editDesc.value, expectedInitial, "Expected a field edit to start with the item description only.");
        }
        els.editDesc.value = text;
        els.editSaveBtn.click();
        await waitForViewerUi(window);
      };
      const clearData = async (row) => {
        assert(row, "Expected a Data declaration row to clear.");
        row.querySelector('button[data-action="edit-description"]').click();
        await waitForViewerUi(window);
        els.editClearBtn.click();
        await waitForViewerUi(window);
      };
      const functionTemplateTable = (name) => Array.from(
        els.templatePreviewOutput.querySelectorAll('table[data-object-type="CALL_FUNCTION"]')
      ).find(table => table.textContent.includes(name));
      const findTemplateCellIncluding = (table, expectedText) => Array.from(table ? table.querySelectorAll("td") : [])
        .find(cell => String(cell.textContent || "").includes(expectedText));

      await dataTab();
      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY", 22, "FUNCTION:Z_HUB", 15);
      let betaRow = dataRow("FUNCTION:Z_HUB", "id");
      assert(betaRow.querySelector('[data-column="trace"]').textContent.toLowerCase().endsWith("beta-zip"));
      const betaKey = betaRow.dataset.declKey;
      await editData(betaRow, "Beta via Data", "Postal B");
      betaRow = dataRow("FUNCTION:Z_HUB", "id");
      assert(betaRow.querySelector('[data-column="effective-description"]').textContent.includes("Beta via Data"));

      await templateTab();
      let externalTable = functionTemplateTable("Z_EXTERNAL");
      assert(externalTable, "Expected the nested Z_EXTERNAL function Template.");
      assert(findTemplateCellIncluding(externalTable, "Beta via Data"), "Expected Data save to reach Template.");
      let betaCell = findTemplateCellIncluding(externalTable, "Beta via Data");
      let modal = await openTemplateCellDescriptionTab(window, betaCell);
      await saveTemplateCellDescription(window, modal, "");
      assert(!Object.prototype.hasOwnProperty.call(state.descOverrides, betaKey), "Expected Template clear to remove the beta override.");
      externalTable = functionTemplateTable("Z_EXTERNAL");
      assert(findTemplateCellIncluding(externalTable, "Postal B"), "Expected Template clear to restore beta's field description.");

      await selectNestedSource(els.templatePreviewOutput, "METHOD:LCL=>RELAY", 21, "FUNCTION:Z_HUB", 15);
      externalTable = functionTemplateTable("Z_EXTERNAL");
      const alphaCell = findTemplateCellIncluding(externalTable, "Postal A");
      assert(alphaCell, "Expected the alpha field root in Template.");
      modal = await openTemplateCellDescriptionTab(window, alphaCell);
      await saveTemplateCellDescription(window, modal, "Alpha via Template");
      externalTable = functionTemplateTable("Z_EXTERNAL");
      assert(findTemplateCellIncluding(externalTable, "Alpha via Template"), "Expected Template save to refresh the alpha call chain.");

      await dataTab();
      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY", 21, "FUNCTION:Z_HUB", 15);
      let alphaRow = dataRow("FUNCTION:Z_HUB", "id");
      assert(alphaRow.querySelector('[data-column="effective-description"]').textContent.includes("Alpha via Template"));
      const alphaKey = alphaRow.dataset.declKey;
      assert.notStrictEqual(alphaKey, betaKey, "Expected independent field roots to use independent override keys.");
      await clearData(alphaRow);
      alphaRow = dataRow("FUNCTION:Z_HUB", "id");
      assert(!alphaRow.querySelector('[data-column="effective-description"]').textContent.includes("Alpha via Template"));

      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY", 22, "FUNCTION:Z_HUB", 15);
      betaRow = dataRow("FUNCTION:Z_HUB", "id");
      assert(betaRow.querySelector('[data-column="effective-description"]').textContent.includes("Postal B"));

      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY_SCALAR", 24, "FUNCTION:Z_SCALAR", 18);
      let literalRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert.strictEqual(literalRow.querySelector('[data-column="trace"]').textContent, "No root binding");
      const literalKey = literalRow.dataset.declKey;
      await editData(literalRow, "Literal via Data");

      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY_SCALAR", 25, "FUNCTION:Z_SCALAR", 18);
      let omittedRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert.strictEqual(omittedRow.querySelector('[data-column="trace"]').textContent, "No root binding");
      const omittedKey = omittedRow.dataset.declKey;
      assert.notStrictEqual(omittedKey, literalKey, "Expected literal and omitted call sites to be isolated.");
      assert(!omittedRow.querySelector('[data-column="effective-description"]').textContent.includes("Literal via Data"));

      await templateTab();
      await selectNestedSource(els.templatePreviewOutput, "METHOD:LCL=>RELAY_SCALAR", 25, "FUNCTION:Z_SCALAR", 18);
      let scalarTable = functionTemplateTable("Z_SCALAR");
      const omittedCell = findTemplateCellIncluding(scalarTable, "code");
      assert(omittedCell, "Expected the omitted scalar formal in Template.");
      modal = await openTemplateCellDescriptionTab(window, omittedCell);
      await saveTemplateCellDescription(window, modal, "Omitted via Template");

      await dataTab();
      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY_SCALAR", 24, "FUNCTION:Z_SCALAR", 18);
      literalRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert(literalRow.querySelector('[data-column="effective-description"]').textContent.includes("Literal via Data"));
      assert(!literalRow.querySelector('[data-column="effective-description"]').textContent.includes("Omitted via Template"));

      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY_SCALAR", 25, "FUNCTION:Z_SCALAR", 18);
      omittedRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert(omittedRow.querySelector('[data-column="effective-description"]').textContent.includes("Omitted via Template"));
      await templateTab();
      await selectNestedSource(els.templatePreviewOutput, "METHOD:LCL=>RELAY_SCALAR", 25, "FUNCTION:Z_SCALAR", 18);
      scalarTable = functionTemplateTable("Z_SCALAR");
      modal = await openTemplateCellDescriptionTab(window, findTemplateCellIncluding(scalarTable, "Omitted via Template"));
      await saveTemplateCellDescription(window, modal, "");

      await dataTab();
      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY_SCALAR", 25, "FUNCTION:Z_SCALAR", 18);
      omittedRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert(!omittedRow.querySelector('[data-column="effective-description"]').textContent.includes("Omitted via Template"));
      await clearData(omittedRow);
      assert(!Object.prototype.hasOwnProperty.call(state.descOverrides, omittedKey), "Expected Data clear to remove the omitted-call override.");

      await selectNestedSource(els.declDescPanel, "METHOD:LCL=>RELAY_SCALAR", 24, "FUNCTION:Z_SCALAR", 18);
      literalRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert(literalRow.querySelector('[data-column="effective-description"]').textContent.includes("Literal via Data"));
      await clearData(literalRow);
      assert(!Object.prototype.hasOwnProperty.call(state.descOverrides, literalKey), "Expected Data clear to remove the literal-call override.");
      literalRow = dataRow("METHODSIG:LCL=>RELAY_SCALAR", "code");
      assert.strictEqual(literalRow.querySelector('[data-column="effective-description"]').textContent, "code");
    } finally {
      dom.window.close();
    }
  });
  await t.test("whole structs keep A/B leaf roots through FORM to METHOD to FUNCTION", async () => {
    await assertWholeStructTraceKeepsLeafRootsIndependent();
  });
  await t.test("selected method/function sources isolate the second formal while sharing the first", async () => {
    const source = [
      'DATA shared TYPE i. "Shared input',
      'DATA first TYPE i. "First input',
      'DATA second TYPE i. "Second input',
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.",
      "CLASS-METHODS relay IMPORTING common TYPE i second TYPE i.",
      "ENDCLASS.", "CLASS lcl IMPLEMENTATION.",
      "METHOD relay.",
      "CALL FUNCTION 'Z_HUB' EXPORTING id = common extra = second.",
      "ENDMETHOD.", "ENDCLASS.",
      "CALL METHOD lcl=>relay EXPORTING common = shared second = first.",
      "CALL METHOD lcl=>relay EXPORTING common = shared second = second.",
      "FUNCTION z_hub.", '*"*"Local Interface:', '*"  IMPORTING', '*"     VALUE(ID) TYPE I', '*"     VALUE(EXTRA) TYPE I', '*"------',
      "IF id = extra.",
      "CALL FUNCTION 'Z_EXTERNAL' EXPORTING left = id right = extra.",
      "ENDIF.", "ENDFUNCTION."
    ].join("\n");
    const dom = await renderFixture(source);
    try {
      const { window } = dom;
      const { state, els, api } = window.AbapViewerRuntime;
      Object.defineProperty(els.templatePreviewOutput, "clientHeight", { configurable: true, value: 20000 });

      const selectSource = async (panel, key, line) => {
        const picker = panel.querySelector(`select[data-perform-form="${key}"]`);
        const candidate = state.performSourceRegistry.getActiveCandidates(key).find(item => item.lineStart === line);
        assert(picker && candidate, `Expected selectable source ${key} at line ${line}`);
        picker.value = candidate.key;
        picker.dispatchEvent(new window.Event("change", { bubbles: true }));
        await waitForViewerUi(window);
      };
      const selectNestedSource = async (panel, methodLine) => {
        await selectSource(panel, "METHOD:LCL=>RELAY", methodLine);
        await selectSource(panel, "FUNCTION:Z_HUB", 10);
      };
      const dataTab = async (methodLine) => {
        els.rightTabDescBtn.click();
        await waitForViewerUi(window);
        await selectNestedSource(els.declDescPanel, methodLine);
      };
      const templateTab = async (methodLine) => {
        els.rightTabTemplateBtn.click();
        api.renderTemplatePreview();
        await waitForViewerUi(window);
        await selectNestedSource(els.templatePreviewOutput, methodLine);
        api.renderTemplatePreview();
        await waitForViewerUi(window);
        return Array.from(els.templatePreviewOutput.querySelectorAll('table[data-object-type="CALL_FUNCTION"]'))
          .find(table => table.textContent.includes("Z_EXTERNAL"));
      };
      const dataRow = (name) => findDataDeclRow(findDataDeclGroup(els, "FUNCTION:Z_HUB"), name);
      const findTemplateCellIncluding = (table, expectedText) => Array.from(table ? table.querySelectorAll("td") : [])
        .find(cell => String(cell.textContent || "").includes(expectedText));
      const conditionText = () => {
        const condition = els.templatePreviewOutput.querySelector('table[data-object-type="IF"]');
        assert(condition, "Expected the selected function body condition in Template.");
        return String(condition.textContent || "");
      };
      const editData = async (name, text) => {
        const row = dataRow(name);
        assert(row, `Expected Data row ${name}.`);
        row.querySelector('button[data-action="edit-description"]').click();
        await waitForViewerUi(window);
        els.editDesc.value = text;
        els.editSaveBtn.click();
        await waitForViewerUi(window);
      };
      const clearData = async (name) => {
        const row = dataRow(name);
        assert(row, `Expected Data row ${name} to clear.`);
        row.querySelector('button[data-action="edit-description"]').click();
        await waitForViewerUi(window);
        els.editClearBtn.click();
        await waitForViewerUi(window);
      };
      const editTemplate = async (table, expectedText, nextDescription) => {
        const cell = findTemplateCellIncluding(table, expectedText);
        assert(cell, `Expected Template cell containing ${expectedText}.`);
        const modal = await openTemplateCellDescriptionTab(window, cell);
        await saveTemplateCellDescription(window, modal, nextDescription);
      };

      await dataTab(13);
      assert(dataRow("id").querySelector('[data-column="trace"]').textContent.toLowerCase().endsWith("shared"));
      assert(dataRow("extra").querySelector('[data-column="trace"]').textContent.toLowerCase().endsWith("first"));
      await editData("id", "Shared via Data");
      await editData("extra", "First via Data");
      let table = await templateTab(13);
      assert(findTemplateCellIncluding(table, "Shared via Data"), "Expected shared formal in the combined body expression/condition.");
      assert(findTemplateCellIncluding(table, "First via Data"), "Expected first formal in the combined body expression/condition.");
      assert(conditionText().includes("Shared via Data"), "Expected the first formal in the selected IF condition.");
      assert(conditionText().includes("First via Data"), "Expected the second formal in the selected IF condition.");

      table = await templateTab(14);
      assert(findTemplateCellIncluding(table, "Shared via Data"), "Expected the shared field override to follow its root into the second source.");
      assert(!findTemplateCellIncluding(table, "First via Data"), "Expected the first source description not to bleed into the second source.");
      assert(conditionText().includes("Shared via Data"), "Expected the shared formal override in the second selected IF condition.");
      assert(conditionText().includes("Second input"), "Expected the second formal in the second selected IF condition.");
      await editTemplate(table, "Shared via Data", "Shared via Template");
      await editTemplate(table, "Second input", "Second via Template");
      table = await templateTab(14);
      assert(findTemplateCellIncluding(table, "Shared via Template"), "Expected Template edit for the shared formal in the second source.");
      assert(findTemplateCellIncluding(table, "Second via Template"), "Expected Template edit for the second formal.");

      table = await templateTab(13);
      assert(findTemplateCellIncluding(table, "First via Data"), "Expected first source description to remain isolated.");
      assert(findTemplateCellIncluding(table, "Shared via Template"), "Expected the second source shared edit to follow its root into the first source.");
      assert(!findTemplateCellIncluding(table, "Second via Template"), "Expected second source Template edit not to bleed into the first source.");

      table = await templateTab(14);
      await editTemplate(table, "Second via Template", "");
      await editTemplate(table, "Shared via Template", "");
      table = await templateTab(14);
      assert(findTemplateCellIncluding(table, "Second input"), "Expected Template clear to restore the second formal description.");
      assert(findTemplateCellIncluding(table, "Shared input"), "Expected Template clear to restore the shared formal description.");
      await dataTab(14);
      await editData("id", "Shared via Data Again");
      await dataTab(13);
      assert.strictEqual(dataRow("id").querySelector('[data-column="effective-description"]').textContent.trim(), "Shared via Data Again");
      assert(dataRow("extra").querySelector('[data-column="effective-description"]').textContent.includes("First via Data"));
      await clearData("id");
      assert.strictEqual(dataRow("id").querySelector('[data-column="effective-description"]').textContent.trim(), "Shared input");
      await dataTab(14);
      assert.strictEqual(dataRow("id").querySelector('[data-column="effective-description"]').textContent.trim(), "Shared input");
      await dataTab(13);
      await clearData("extra");
      assert.strictEqual(dataRow("extra").querySelector('[data-column="effective-description"]').textContent.trim(), "First input");
    } finally {
      dom.window.close();
    }
  });
  await t.test("literal, expression and omitted method arguments leave the formal local in both tabs", async () => {
    const dom = await renderFixture([
      'DATA postal TYPE i. "Postal code',
      "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS relay IMPORTING code TYPE i OPTIONAL other TYPE i OPTIONAL.", "ENDCLASS.",
      "CLASS lcl IMPLEMENTATION.", "METHOD relay.",
      "CALL FUNCTION 'Z_EXTERNAL' EXPORTING id = code.", "ENDMETHOD.", "ENDCLASS.",
      "FORM entry.", "lcl=>relay( code = postal ).", "lcl=>relay( code = 1 ).",
      "lcl=>relay( code = postal + 1 ).", "lcl=>relay( other = postal ).", "ENDFORM."
    ].join("\n"));
    try {
      const { els } = dom.window.AbapViewerRuntime;
      els.rightTabDescBtn.click();
      await waitForViewerUi(dom.window);
      for (const index of [1, 2, 3]) {
        els.rightTabDescBtn.click();
        await waitForViewerUi(dom.window);
        const source = findDataDeclGroup(els, "METHODSIG:LCL=>RELAY").querySelector("select");
        assert.strictEqual(source.options.length, 4);
        source.selectedIndex = index;
        source.dispatchEvent(new dom.window.Event("change", { bubbles: true }));
        await waitForViewerUi(dom.window);
        const row = els.declDescTable.querySelector('tr[data-decl-name="code"]');
        assert.strictEqual(row.dataset.lineStart, "4", "source " + index);
        assert.strictEqual(row.querySelector('[data-column="trace"]').textContent, "No root binding");
        els.rightTabTemplateBtn.click();
        await waitForViewerUi(dom.window);
        const table = els.templatePreviewOutput.querySelector('table[data-object-type="CALL_FUNCTION"]');
        assert(table.textContent.includes("id = code"), table.textContent);
      }
    } finally {
      dom.window.close();
    }
  });
  await t.test("a projected FORM field and its forwarded parameter jump to the selected component", async () => {
    const dom = await renderFixture([
      "DATA: BEGIN OF alpha,", 'zip TYPE i, "Postal A', "END OF alpha.",
      "DATA: BEGIN OF beta,", 'zip TYPE i, "Postal B', "END OF beta.",
      "PERFORM outer USING alpha.", "PERFORM outer USING beta.",
      "FORM outer USING p.", "PERFORM middle USING p.", "ENDFORM.",
      "FORM middle USING m.", "PERFORM leaf USING m-zip.", "ENDFORM.",
      "FORM leaf USING q.", "CLEAR q.", "ENDFORM."
    ].join("\n"));
    try {
      const { window } = dom;
      const { els } = window.AbapViewerRuntime;
      els.rightTabDescBtn.click();
      await waitForViewerUi(window);
      for (const [index, name, line, comment] of [[0, "alpha", 2, "Postal A"], [1, "beta", 5, "Postal B"]]) {
        const select = findDataDeclGroup(els, "FORM:OUTER").querySelector(".data-perform-source-select");
        select.selectedIndex = index;
        select.dispatchEvent(new window.Event("change", { bubbles: true }));
        await waitForViewerUi(window);
        for (const [scope, param] of [["FORM:MIDDLE", "m-zip"], ["FORM:LEAF", "q"]]) {
          const row = findDataDeclRow(findDataDeclGroup(els, scope), param);
          assert(row.querySelector('[data-column="trace"]').textContent.endsWith(name + "-zip"));
          assert(row.querySelector('[data-column="effective-description"]').textContent.includes(comment));
          assert.strictEqual(row.dataset.lineStart, String(line));
        }
      }
    } finally {
      dom.window.close();
    }
  });
  await t.test("synthetic struct fields keep scope and unknown-source fallback", async () => {
    await assertSyntheticStructFieldScopeAndUnknownFallback();
  });
  await t.test("a leaf FORM component extends the substructure path passed by its caller", async () => {
    const dom = await renderFixture([
      "TYPES: BEGIN OF ty_inner,", 'zip TYPE i, "Nested postcode', "END OF ty_inner.",
      "DATA: BEGIN OF addr, inner TYPE ty_inner, END OF addr.",
      "PERFORM outer USING addr-inner.",
      "FORM outer USING p TYPE ty_inner.", "PERFORM leaf CHANGING p.", "ENDFORM.",
      "FORM leaf CHANGING q TYPE ty_inner.", "DATA n TYPE i.", "n = q-zip.", "ENDFORM."
    ].join("\n"));
    try {
      const { els } = dom.window.AbapViewerRuntime;
      assert(els.templatePreviewOutput.querySelector('table[data-object-type="ASSIGNMENT"]').textContent.includes("Nested postcode"));
      els.rightTabDescBtn.click();
      await waitForViewerUi(dom.window);
      const row = findDataDeclRow(findDataDeclGroup(els, "FORM:LEAF"), "q-zip");
      assert.strictEqual(row.querySelector('[data-column="trace"]').textContent, "q-zip ← p-zip ← addr-inner-zip");
      assert.strictEqual(row.dataset.lineStart, "2");
    } finally {
      dom.window.close();
    }
  });
  await t.test("forwarding a literal never borrows the other caller's declaration", async () => {
    const dom = await renderFixture([
      'DATA: BEGIN OF s, label TYPE string, END OF s.',
      "PERFORM relay USING s-label.", "PERFORM relay USING 'literal'.",
      "FORM relay USING p.", "PERFORM leaf USING p.", "ENDFORM.",
      "FORM leaf USING q.", "CLEAR q.", "ENDFORM."
    ].join("\n"));
    try {
      const { window } = dom;
      const { els } = window.AbapViewerRuntime;
      els.rightTabDescBtn.click();
      await waitForViewerUi(window);
      const picker = findDataDeclGroup(els, "FORM:RELAY").querySelector(".data-perform-source-select");
      picker.selectedIndex = 1;
      picker.dispatchEvent(new window.Event("change", { bubbles: true }));
      await waitForViewerUi(window);
      const row = findDataDeclRow(findDataDeclGroup(els, "FORM:LEAF"), "q");
      assert.strictEqual(row.querySelector('[data-column="trace"]').textContent, "No root binding");
      assert.strictEqual(row.dataset.lineStart, "7");
    } finally {
      dom.window.close();
    }
  });
});

defineFocusedTest(test, "viewer output removal contract", ["output-removal"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("output feature removed", async () => {
    await assertOutputFeatureRemoved();
  });
});
