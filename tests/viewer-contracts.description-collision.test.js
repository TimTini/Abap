"use strict";

const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  assert,
  findDataDeclGroup,
  findDataDeclRow,
  getDeclOverrideStorageKeyFromRuntime,
  openTemplateCellDescriptionTab,
  renderFixture,
  saveTemplateCellDescription,
  waitForViewerUi
} = require("./helpers/viewer-contract-test-helpers");

const SOURCE = [
  "PERFORM caller_active.",
  "PERFORM caller_inactive.",
  "FORM caller_active.",
  '  DATA lv_a TYPE string. "Root A',
  '  DATA lv_b TYPE string. "Root B',
  "  PERFORM frm USING lv_a lv_b.",
  "  PERFORM frm USING lv_a lv_b.",
  "ENDFORM.",
  "FORM caller_inactive.",
  '  DATA lv_a TYPE string. "Inactive root A',
  '  DATA lv_c TYPE string. "Inactive root C',
  "  PERFORM frm USING lv_a lv_c.",
  "ENDFORM.",
  "FORM frm USING iv_a TYPE string iv_b TYPE string.",
  "  WRITE iv_a.",
  "  WRITE iv_b.",
  "ENDFORM."
].join("\n");

async function selectFormSource(window, scopeLabel, index) {
  const { els, state } = window.AbapViewerRuntime;
  const group = findDataDeclGroup(els, scopeLabel);
  assert(group, `Expected declaration group ${scopeLabel}.`);
  const picker = group.querySelector("select.data-perform-source-select");
  assert(picker, `Expected a source picker for ${scopeLabel}.`);
  const candidates = state.performSourceRegistry.getActiveCandidates("FRM");
  assert(candidates[index], `Expected source ${index + 1} for FRM.`);
  picker.value = candidates[index].key;
  picker.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  return group;
}

function visibleCollisionWarning(window) {
  const warning = window.document.getElementById("declCollisionWarning");
  assert(warning, "Expected the declaration collision warning element.");
  assert.strictEqual(warning.hidden, false, "Expected the declaration collision warning to be visible.");
  return warning;
}

function collisionButton(warning, id) {
  const button = warning.querySelector(`#${id}`);
  assert(button, `Expected collision warning button #${id}.`);
  return button;
}

function collisionNames(warning) {
  return Array.from(warning.querySelectorAll("#declCollisionList li"))
    .map((item) => String(item.textContent || "").trim());
}

async function prepareCollisionState() {
  const dom = await renderFixture(SOURCE);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;
  const rootB = (state.data.decls || []).find((decl) => (
    String(decl.name || "").toLowerCase() === "lv_b"
    && String(decl.scopeLabel || "").toUpperCase() === "FORM:CALLER_ACTIVE"
  ));
  const rootC = (state.data.decls || []).find((decl) => (
    String(decl.name || "").toLowerCase() === "lv_c"
    && String(decl.scopeLabel || "").toUpperCase() === "FORM:CALLER_INACTIVE"
  ));
  assert(rootB && rootC, "Expected both active and inactive branch roots.");
  const keyB = getDeclOverrideStorageKeyFromRuntime(window, rootB);
  const keyC = getDeclOverrideStorageKeyFromRuntime(window, rootC);
  assert(keyB && keyC, "Expected scoped keys for branch roots.");
  state.descOverrides[keyB] = "Duplicate branch description";
  state.descOverrides[keyC] = "Duplicate branch description";
  els.rightTabDescBtn.click();
  await waitForViewerUi(window);
  await selectFormSource(window, "FORM:FRM", 0);
  return { dom, window, state, keyB, keyC };
}

defineFocusedTest(test, "branch-scoped declaration collision warning from Data", ["description-collision"], async () => {
  const { dom, window, state, keyB, keyC } = await prepareCollisionState();
  try {
    const { els } = window.AbapViewerRuntime;
    const group = findDataDeclGroup(els, "FORM:FRM");
    const row = findDataDeclRow(group, "iv_a");
    assert(row, "Expected the first FORM parameter in Data.");
    assert.strictEqual(row.dataset.declKey, "FORM:CALLER_ACTIVE:LV_A", "Expected the selected branch to edit caller_active-lv_a.");

    row.querySelector('button[data-action="edit-description"]').click();
    await waitForViewerUi(window);
    els.editDesc.value = "Duplicate branch description";
    els.editSaveBtn.click();
    await waitForViewerUi(window);

    const warning = visibleCollisionWarning(window);
    const warningText = String(warning.textContent || "");
    assert(warningText.includes("lv_b"), "Expected the active sibling root to be listed as a conflict.");
    assert(!warningText.includes("lv_c"), "Expected the inactive source root to be excluded from conflicts.");
    assert(!collisionNames(warning).some((name) => name.startsWith("lv_a ·")), "Expected the same root to be excluded from conflicts.");
    assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, "FORM:CALLER_ACTIVE:LV_A"), false);

    collisionButton(warning, "declCollisionBack").click();
    await waitForViewerUi(window);
    assert.strictEqual(warning.hidden, true, "Expected Back to close the collision warning.");
    assert.strictEqual(els.editModal.hidden, false, "Expected Back to return to the editor.");
    assert.strictEqual(els.editDesc.value, "Duplicate branch description");
    assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, "FORM:CALLER_ACTIVE:LV_A"), false);

    els.editSaveBtn.click();
    await waitForViewerUi(window);
    const confirmedWarning = visibleCollisionWarning(window);
    collisionButton(confirmedWarning, "declCollisionConfirm").click();
    await waitForViewerUi(window);
    assert.strictEqual(confirmedWarning.hidden, true, "Expected Continue to close the warning.");
    assert.strictEqual(els.editModal.hidden, true, "Expected Continue to close the editor.");

    const storedA = state.descOverrides["FORM:CALLER_ACTIVE:LV_A"];
    assert.strictEqual(typeof storedA === "object" ? storedA.text : storedA, "Duplicate branch description");

    const rowAgain = findDataDeclRow(findDataDeclGroup(els, "FORM:FRM"), "iv_a");
    rowAgain.querySelector('button[data-action="edit-description"]').click();
    await waitForViewerUi(window);
    els.editClearBtn.click();
    await waitForViewerUi(window);
    assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, "FORM:CALLER_ACTIVE:LV_A"), false, "Expected empty Clear to bypass collision warning and remove the override.");
    assert.strictEqual(window.document.getElementById("declCollisionWarning").hidden, true);
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "branch-scoped declaration collision warning from Template", ["description-collision"], async () => {
  const { dom, window, state } = await prepareCollisionState();
  try {
    const { els } = window.AbapViewerRuntime;
    els.rightTabTemplateBtn.click();
    await waitForViewerUi(window);

    const cell = Array.from(els.templatePreviewOutput.querySelectorAll("td"))
      .find((candidate) => {
        const meta = candidate.__templateCellMeta || {};
        const decls = Array.isArray(meta.declCandidates) ? meta.declCandidates : [];
        return decls.some((decl) => getDeclOverrideStorageKeyFromRuntime(window, decl) === "FORM:CALLER_ACTIVE:LV_A")
          && meta.editable !== false;
      });
    assert(cell, "Expected an editable Template cell for the selected lv_a branch.");

    const modal = await openTemplateCellDescriptionTab(window, cell);
    await saveTemplateCellDescription(window, modal, "Duplicate branch description");
    const warning = visibleCollisionWarning(window);
    const warningText = String(warning.textContent || "");
    assert(warningText.includes("lv_b"), "Expected Template save to list the active branch conflict.");
    assert(!warningText.includes("lv_c"), "Expected Template save to exclude the inactive source conflict.");
    assert(!collisionNames(warning).some((name) => name.startsWith("lv_a ·")), "Expected Template save to exclude the same root.");
    assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, "FORM:CALLER_ACTIVE:LV_A"), false);

    collisionButton(warning, "declCollisionBack").click();
    await waitForViewerUi(window);
    const returnedModal = Array.from(window.document.querySelectorAll(".modal"))
      .find((candidate) => !candidate.hidden && String(candidate.textContent || "").includes("Edit Template Cell"));
    assert(returnedModal, "Expected collision Back to return to the Template editor.");
    const area = returnedModal.querySelector("input.description-input[type=text]");
    assert(area && area.value === "Duplicate branch description", "Expected the pending Template edit to remain intact.");
    const confirmSave = Array.from(returnedModal.querySelectorAll("button"))
      .find((button) => String(button.textContent || "").trim() === "Save");
    assert(confirmSave, "Expected the returned Template editor Save button.");
    confirmSave.click();
    await waitForViewerUi(window);
    collisionButton(visibleCollisionWarning(window), "declCollisionConfirm").click();
    await waitForViewerUi(window);
    const storedA = state.descOverrides["FORM:CALLER_ACTIVE:LV_A"];
    assert.strictEqual(typeof storedA === "object" ? storedA.text : storedA, "Duplicate branch description");
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "cross-type named call branches keep collision scope", ["description-collision"], async () => {
  const dom = await renderFixture([
    "DATA: BEGIN OF alpha, zip TYPE i, END OF alpha.",
    "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS relay IMPORTING code TYPE i.", "ENDCLASS.",
    "CLASS lcl IMPLEMENTATION.", "METHOD relay.", 'DATA meth_other TYPE i. "duplicate',
    "CALL FUNCTION 'Z_HUB' EXPORTING id = code.", "ENDMETHOD.", "ENDCLASS.",
    "PERFORM forward USING alpha-zip.", "FORM forward USING item TYPE i.", 'DATA form_other TYPE i. "duplicate',
    "CALL METHOD lcl=>relay EXPORTING code = item.", "ENDFORM.",
    "FUNCTION z_hub.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
    'DATA func_other TYPE i. "duplicate', "WRITE id.", "ENDFUNCTION."
  ].join("\n"));
  try {
    const { state, services } = dom.window.AbapViewerRuntime;
    const descriptions = services.descriptions;
    for (const name of ["code", "item", "id", "alpha-zip"]) {
      const decl = (state.data.decls || []).find((entry) => String(entry.name || "").toLowerCase() === name);
      assert(decl, `Expected named-call declaration ${name}.`);
      const root = descriptions.buildDataCatalogTraceModel(decl).editDecl;
      const conflicts = descriptions.getBranchDescriptionConflicts(decl, [{ decl: root, text: " DuPliCate " }]);
      assert.deepStrictEqual(
        Array.from(conflicts, (entry) => entry.name).sort(),
        ["form_other", "func_other", "meth_other"],
        `Expected all cross-type named-call siblings for ${name}.`
      );
      assert.deepEqual(
        descriptions.getBranchDescriptionConflicts(decl, [{ decl: root, text: "alpha-zip" }]),
        [],
        `Expected the same root to be excluded for ${name}.`
      );
    }
  } finally {
    dom.window.close();
  }
});

defineFocusedTest(test, "selected A/D to B to C branch excludes A to X sibling", ["description-collision"], async () => {
  const dom = await renderFixture([
    "PERFORM a.", "PERFORM d.",
    "FORM a.", ' DATA a_other TYPE i. "duplicate', " PERFORM b.", " PERFORM x.", "ENDFORM.",
    "FORM d.", ' DATA d_other TYPE i. "duplicate', " PERFORM b.", "ENDFORM.",
    "FORM b.", " DATA edited TYPE i.", ' DATA b_other TYPE i. "duplicate', " PERFORM c.", "ENDFORM.",
    "FORM c.", ' DATA c_other TYPE i. "duplicate', "ENDFORM.",
    "FORM x.", ' DATA x_other TYPE i. "duplicate', "ENDFORM."
  ].join("\n"));
  try {
    const { state, services } = dom.window.AbapViewerRuntime;
    const registry = state.performSourceRegistry;
    const edited = (state.data.decls || []).find((decl) => decl.name === "edited");
    assert(edited, "Expected the B-branch declaration being edited.");
    const candidates = registry.getActiveCandidates("B");
    assert.strictEqual(candidates.length, 2, "Expected B to have A and D caller candidates.");
    let seed = 119;
    for (let index = 0; index < 16; index += 1) {
      seed = (Math.imul(1664525, seed) + 1013904223) >>> 0;
      const candidateIndex = seed >>> 31;
      registry.selectCandidate("B", candidates[candidateIndex].key);
      assert.strictEqual(registry.getSelectedCandidate("B").key, candidates[candidateIndex].key);
      const conflicts = services.descriptions.getBranchDescriptionConflicts(edited, [{ decl: edited, text: "duplicate" }]);
      assert.deepStrictEqual(
        Array.from(conflicts, (entry) => entry.name).sort(),
        [candidateIndex ? "d_other" : "a_other", "b_other", "c_other"].sort(),
        `Unexpected collision branch at seeded step ${index}.`
      );
      assert(!conflicts.some((entry) => entry.name === "x_other"), "Expected sibling A→X to stay excluded.");
    }
  } finally {
    dom.window.close();
  }
});
