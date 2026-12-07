"use strict";

const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  assert,
  assertViewerFixtureDirectoriesStayInSync,
  cloneTestJson,
  findVisibleConfigExportModal,
  getDeclOverrideStorageKeyFromRuntime,
  getTemplateTableRows,
  renderFixture,
  STATEMENT_TEMPLATE_KEYS,
  VIEWER_CONFIG_SECTION_KEYS,
  VIEWER_CONFIG_STORAGE_KEYS,
  waitForViewerUi
} = require("./helpers/viewer-contract-test-helpers");

async function assertGroupedConfigExportIsDeterministic() {
  const dom = await renderFixture("DATA lv_export TYPE string.\nlv_export = 'A'.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { api, els, state } = runtime;

  assert(!Object.prototype.hasOwnProperty.call(els, "themeToggle"), "Expected dark-only runtime to omit the theme toggle binding.");
  assert.strictEqual(window.document.getElementById("themeToggle"), null, "Expected the dark-only fixture to omit the theme toggle.");
  assert.strictEqual(state.theme, "dark");
  assert.strictEqual(window.document.documentElement.getAttribute("data-theme"), "dark");

  assert.strictEqual(
    typeof api.buildViewerConfigBundle,
    "function",
    "Expected Viewer config export to expose its deterministic bundle builder."
  );
  assert.strictEqual(
    typeof api.getViewerConfigExportFileName,
    "function",
    "Expected Viewer config export to expose deterministic filenames."
  );

  state.templateConfig.templates.DEFAULT["Z98"] = { text: "EXPORT_TEMPLATE_MARKER" };
  state.settings = {
    normalizeDeclDesc: false,
    declFilterTypes: ["DATA", "TYPES"],
    structDescTemplate: "{{struct}} :: {{item}}",
    nameTemplatesByCode: cloneTestJson(state.settings.nameTemplatesByCode)
  };
  state.descOverrides = {
    "input.abap|PROGRAM|Z_EXPORT|DATA|LV_EXPORT|1": "Manual override",
    "input.abap|PROGRAM|Z_EXPORT|DATA|LV_SKIP|2": { text: "Raw override", noNormalize: true }
  };
  state.descOverridesLegacy = { "legacy-secret": "LEGACY_OVERRIDE_MARKER" };
  state.theme = "light";
  state.layoutLeftPane = 63;
  state.templateGuiHiddenTypes = new window.Set(["IF", "DATA"]);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct, "64");
  state.data = { source: "RUNTIME_SOURCE_MARKER" };
  state.renderObjects = [{ source: "RUNTIME_TREE_MARKER" }];

  const selectedBundle = api.buildViewerConfigBundle(
    ["templateUi", "templates"],
    "2026-07-15T03:04:05.000Z"
  );
  assert.deepStrictEqual(Array.from(Object.keys(selectedBundle.sections)), ["templates", "templateUi"]);
  assert.strictEqual(selectedBundle.kind, "abap-viewer-config");
  assert.strictEqual(selectedBundle.version, 1);
  assert.strictEqual(selectedBundle.exportedAt, "2026-07-15T03:04:05.000Z");
  assert.strictEqual(selectedBundle.sections.templates.templates.DEFAULT.Z98.text, "EXPORT_TEMPLATE_MARKER");
  assert.deepStrictEqual(Array.from(selectedBundle.sections.templateUi.hiddenObjectTypes), ["DATA", "IF"]);
  assert.strictEqual(selectedBundle.sections.templateUi.formEditorPct, 64);
  assert.strictEqual(
    api.getViewerConfigExportFileName(["templateUi", "templates"]),
    "abap-viewer-config-templates-template-ui.json"
  );
  assert.strictEqual(
    api.getViewerConfigExportFileName(VIEWER_CONFIG_SECTION_KEYS.slice().reverse()),
    "abap-viewer-config.json"
  );

  const allBundle = api.buildViewerConfigBundle(
    VIEWER_CONFIG_SECTION_KEYS.slice().reverse(),
    "2026-07-15T03:04:05.000Z"
  );
  assert.deepStrictEqual(Array.from(Object.keys(allBundle.sections)), VIEWER_CONFIG_SECTION_KEYS);
  assert.strictEqual(allBundle.sections.appearance.theme, "dark");
  assert.deepStrictEqual(cloneTestJson(allBundle.sections.descriptionOverrides), state.descOverrides);
  const allJson = JSON.stringify(allBundle);
  assert(!allJson.includes("LEGACY_OVERRIDE_MARKER"), "Expected export to exclude legacy overrides.");
  assert(!allJson.includes("RUNTIME_SOURCE_MARKER"), "Expected export to exclude parsed source state.");
  assert(!allJson.includes("RUNTIME_TREE_MARKER"), "Expected export to exclude runtime render state.");
  assert(!allJson.includes("abap-parser-viewer."), "Expected export not to expose localStorage key names.");

  let downloadedName = "";
  let downloadedText = "";
  const OriginalBlob = window.Blob;
  const originalAnchorClick = window.HTMLAnchorElement.prototype.click;
  window.Blob = class CapturedBlob {
    constructor(parts) {
      downloadedText = parts.map((part) => String(part)).join("");
    }
  };
  window.HTMLAnchorElement.prototype.click = function captureDownload() {
    downloadedName = String(this.download || "");
  };

  try {
    els.templateExportBtn.click();
    await waitForViewerUi(window);
    const modal = findVisibleConfigExportModal(window);
    assert(modal, "Expected Export config to open a section-selection modal.");
    for (const label of ["Templates", "Description settings", "Description overrides", "Appearance", "Template UI"] ) {
      assert(String(modal.textContent || "").includes(label), `Expected export modal section ${label}.`);
    }
    const selectAll = modal.querySelector('input[data-config-select-all="true"]');
    assert(selectAll && selectAll.checked, "Expected Select all to default to checked.");
    const exportButton = Array.from(modal.querySelectorAll("button"))
      .find((button) => String(button.textContent || "").trim() === "Export selected");
    assert(exportButton, "Expected export modal to expose Export selected.");
    exportButton.click();
    await waitForViewerUi(window);
  } finally {
    window.Blob = OriginalBlob;
    window.HTMLAnchorElement.prototype.click = originalAnchorClick;
  }

  assert.strictEqual(downloadedName, "abap-viewer-config.json");
  const downloadedBundle = JSON.parse(downloadedText);
  assert.deepStrictEqual(Array.from(Object.keys(downloadedBundle.sections)), VIEWER_CONFIG_SECTION_KEYS);
  assert(/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}\.\d{3}Z$/.test(downloadedBundle.exportedAt));

  dom.window.close();
}

async function assertGroupedConfigRoundTripsStateStorageAndDom() {
  const dom = await renderFixture("DATA lv_roundtrip TYPE string.\nlv_roundtrip = 'A'.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { api, els, state } = runtime;

  state.templateConfig.templates.DEFAULT["Z97"] = { text: "ROUNDTRIP_TEMPLATE" };
  state.settings = {
    normalizeDeclDesc: false,
    declFilterTypes: ["DATA"],
    structDescTemplate: "{{struct}} / {{item}}",
    nameTemplatesByCode: cloneTestJson(state.settings.nameTemplatesByCode)
  };
  state.settings.nameTemplatesByCode.DS = "ROUNDTRIP[{{desc}}]";
  state.descOverrides = { "roundtrip-key": { text: "Round trip override", noNormalize: true } };
  state.theme = "light";
  state.layoutLeftPane = 61;
  state.templateGuiHiddenTypes = new window.Set(["DATA"]);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct, "64");

  const exported = api.buildViewerConfigBundle(VIEWER_CONFIG_SECTION_KEYS, "2026-07-15T04:05:06.000Z");

  state.templateConfig = cloneTestJson(state.templateConfig);
  delete state.templateConfig.templates.DEFAULT.Z97;
  state.settings = {
    normalizeDeclDesc: true,
    declFilterTypes: ["TYPES"],
    structDescTemplate: "changed",
    nameTemplatesByCode: cloneTestJson(state.settings.nameTemplatesByCode)
  };
  state.descOverrides = { changed: "changed" };
  state.descOverridesLegacy = { "roundtrip-key": "Stale legacy override" };
  state.templateGuiHiddenTypes = new window.Set();
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.templates, JSON.stringify(state.templateConfig));
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings, JSON.stringify(state.settings));
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides, JSON.stringify(state.descOverrides));
  window.localStorage.setItem(
    VIEWER_CONFIG_STORAGE_KEYS.legacyDescriptionOverrides,
    JSON.stringify(state.descOverridesLegacy)
  );
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.hiddenObjectTypes, "[]");
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct, "35");
  window.AbapViewerRuntime.services.runtimeState.applyTheme("dark");
  window.AbapViewerRuntime.services.runtimeState.applyLayoutSplit(35);

  const groupedConfigFile = {
    name: "abap-viewer-config.json",
    async text() {
      return JSON.stringify(exported);
    }
  };
  Object.defineProperty(els.templateImportInput, "files", {
    configurable: true,
    value: [groupedConfigFile]
  });
  els.templateImportInput.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  await waitForViewerUi(window);
  const importModal = Array.from(window.document.querySelectorAll(".modal"))
    .find((modal) => !modal.hidden && String(modal.textContent || "").includes("Import Viewer Config"));
  assert(importModal, "Expected Import config to open a section-selection modal.");
  for (const label of ["Templates", "Description settings", "Description overrides", "Appearance", "Template UI"]) {
    assert(String(importModal.textContent || "").includes(label), `Expected import modal section ${label}.`);
  }
  const selectAll = importModal.querySelector('input[data-config-select-all="true"]');
  assert(selectAll && selectAll.checked, "Expected Select all to default to checked for import.");
  const importButton = Array.from(importModal.querySelectorAll("button"))
    .find((button) => String(button.textContent || "").trim() === "Import selected");
  assert(importButton, "Expected import modal to expose Import selected.");
  importButton.click();
  await waitForViewerUi(window);

  assert.strictEqual(state.templateConfig.templates.DEFAULT.Z97.text, "ROUNDTRIP_TEMPLATE");
  assert.strictEqual(state.settings.normalizeDeclDesc, false);
  assert.deepStrictEqual(Array.from(state.settings.declFilterTypes), ["DATA"]);
  assert.strictEqual(state.settings.nameTemplatesByCode.DS, "ROUNDTRIP[{{desc}}]");
  assert.deepStrictEqual(cloneTestJson(state.descOverrides), cloneTestJson(exported.sections.descriptionOverrides));
  assert.deepStrictEqual(cloneTestJson(state.descOverridesLegacy), {});
  assert.strictEqual(state.theme, "dark");
  assert.strictEqual(state.layoutLeftPane, 61);
  assert.deepStrictEqual(Array.from(state.templateGuiHiddenTypes.values()), ["DATA"]);
  assert.strictEqual(window.document.documentElement.getAttribute("data-theme"), "dark");
  assert.strictEqual(window.document.documentElement.style.getPropertyValue("--layout-left-pane"), "61%");
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.theme), "dark");
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.layout), "61");
  assert.deepStrictEqual(
    JSON.parse(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides)),
    cloneTestJson(exported.sections.descriptionOverrides)
  );
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.legacyDescriptionOverrides), null);
  assert.deepStrictEqual(
    JSON.parse(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.hiddenObjectTypes)),
    ["DATA"]
  );
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct), "64");

  els.settingsBtn.click();
  await waitForViewerUi(window);
  assert.strictEqual(els.settingsNormalizeDesc.checked, false);
  assert.strictEqual(els.settingsStructTemplate.value, "{{struct}} / {{item}}");
  els.settingsCloseBtn.click();

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);
  assert.strictEqual(
    els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="DATA"]'),
    null,
    "Expected imported Template UI filters to rerender immediately."
  );

  els.templateApplyBtn.click();
  await waitForViewerUi(window);
  const editorPane = window.document.querySelector(".template-config-editor-pane");
  assert(editorPane, "Expected Template Editor to open after import.");
  assert.strictEqual(editorPane.style.flex, "0 0 64%");
  const backButton = Array.from(window.document.querySelectorAll(".template-dynamic-page button"))
    .find((button) => String(button.textContent || "").trim() === "Back");
  if (backButton) {
    backButton.click();
  }

  const preservedTemplate = cloneTestJson(state.templateConfig);
  const preservedSettings = cloneTestJson(state.settings);
  const preservedOverrides = cloneTestJson(state.descOverrides);
  window.AbapViewerRuntime.services.runtimeState.applyTheme("dark");
  window.AbapViewerRuntime.services.runtimeState.applyLayoutSplit(42);
  const appearanceOnly = {
    kind: "abap-viewer-config",
    version: 1,
    exportedAt: "2026-07-15T05:06:07.000Z",
    sections: {
      appearance: { theme: "light", layoutLeftPane: 58 }
    }
  };
  assert.strictEqual(api.importViewerConfigObject(appearanceOnly), true);
  assert.deepStrictEqual(cloneTestJson(state.templateConfig), preservedTemplate);
  assert.deepStrictEqual(cloneTestJson(state.settings), preservedSettings);
  assert.deepStrictEqual(cloneTestJson(state.descOverrides), preservedOverrides);
  assert.strictEqual(state.theme, "dark");
  assert.strictEqual(state.layoutLeftPane, 58);

  dom.window.close();
}

async function assertGroupedConfigImportAppliesOnlySelectedSections() {
  const dom = await renderFixture("DATA lv_selective_import TYPE string.\nlv_selective_import = 'A'.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { api, els, state } = runtime;
  const runtimeState = window.AbapViewerRuntime.services.runtimeState;

  state.templateConfig.templates.DEFAULT["Z96"] = { text: "IMPORTED_TEMPLATE" };
  state.settings = {
    normalizeDeclDesc: false,
    declFilterTypes: ["DATA"],
    structDescTemplate: "IMPORTED_SETTINGS",
    nameTemplatesByCode: cloneTestJson(state.settings.nameTemplatesByCode)
  };
  state.descOverrides = { "imported-key": { text: "Imported override", noNormalize: true } };
  runtimeState.applyTheme("light");
  runtimeState.applyLayoutSplit(58);
  state.templateGuiHiddenTypes = new window.Set(["IF"]);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct, "66");
  const imported = api.buildViewerConfigBundle(VIEWER_CONFIG_SECTION_KEYS, "2026-07-15T07:08:09.000Z");

  state.templateConfig.templates.DEFAULT["Z96"] = { text: "PRESERVED_TEMPLATE" };
  state.settings = {
    normalizeDeclDesc: true,
    declFilterTypes: ["TYPES"],
    structDescTemplate: "PRESERVED_SETTINGS",
    nameTemplatesByCode: cloneTestJson(state.settings.nameTemplatesByCode)
  };
  state.descOverrides = { "preserved-key": { text: "Preserved override", noNormalize: true } };
  runtimeState.applyTheme("dark");
  runtimeState.applyLayoutSplit(42);
  state.templateGuiHiddenTypes = new window.Set(["DATA"]);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct, "35");
  const preservedStorage = {
    templates: JSON.stringify(state.templateConfig),
    descriptionSettings: JSON.stringify(state.settings),
    descriptionOverrides: JSON.stringify(state.descOverrides),
    hiddenObjectTypes: JSON.stringify(["DATA"])
  };
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.templates, preservedStorage.templates);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings, preservedStorage.descriptionSettings);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides, preservedStorage.descriptionOverrides);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.hiddenObjectTypes, preservedStorage.hiddenObjectTypes);

  const groupedConfigFile = {
    name: "abap-viewer-config.json",
    async text() {
      return JSON.stringify(imported);
    }
  };
  Object.defineProperty(els.templateImportInput, "files", {
    configurable: true,
    value: [groupedConfigFile]
  });
  els.templateImportInput.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  await waitForViewerUi(window);

  const importModal = Array.from(window.document.querySelectorAll(".modal"))
    .find((modal) => !modal.hidden && String(modal.textContent || "").includes("Import Viewer Config"));
  assert(importModal, "Expected grouped import to open a section-selection modal.");
  for (const label of ["Templates", "Description settings", "Description overrides", "Appearance", "Template UI"]) {
    assert(String(importModal.textContent || "").includes(label), `Expected import modal section ${label}.`);
  }

  const sectionInputs = Array.from(importModal.querySelectorAll('input[data-config-section]'));
  assert.strictEqual(sectionInputs.length, VIEWER_CONFIG_SECTION_KEYS.length);
  const selectAll = importModal.querySelector('input[data-config-select-all="true"]');
  assert(selectAll && selectAll.checked, "Expected grouped import to default to all sections selected.");
  for (const input of sectionInputs) {
    input.checked = input.value === "appearance";
    input.dispatchEvent(new window.Event("change", { bubbles: true }));
  }
  assert.strictEqual(selectAll.checked, false, "Expected selecting one section to clear Select all.");

  const importButton = Array.from(importModal.querySelectorAll("button"))
    .find((button) => String(button.textContent || "").trim() === "Import selected");
  assert(importButton, "Expected grouped import modal to expose Import selected.");
  importButton.click();
  await waitForViewerUi(window);

  assert.strictEqual(state.templateConfig.templates.DEFAULT.Z96.text, "PRESERVED_TEMPLATE");
  assert.strictEqual(state.settings.normalizeDeclDesc, true);
  assert.deepStrictEqual(Array.from(state.settings.declFilterTypes), ["TYPES"]);
  assert.strictEqual(state.settings.structDescTemplate, "PRESERVED_SETTINGS");
  assert.deepStrictEqual(cloneTestJson(state.descOverrides), {
    "preserved-key": { text: "Preserved override", noNormalize: true }
  });
  assert.deepStrictEqual(Array.from(state.templateGuiHiddenTypes.values()), ["DATA"]);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.formEditorPct), "35");
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.templates), preservedStorage.templates);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings), preservedStorage.descriptionSettings);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides), preservedStorage.descriptionOverrides);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.hiddenObjectTypes), preservedStorage.hiddenObjectTypes);

  assert.strictEqual(state.theme, "dark");
  assert.strictEqual(state.layoutLeftPane, 58);
  assert.strictEqual(window.document.documentElement.getAttribute("data-theme"), "dark");
  assert.strictEqual(window.document.documentElement.style.getPropertyValue("--layout-left-pane"), "58%");
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.theme), "dark");
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.layout), "58");

  dom.window.close();
}

async function assertGroupedConfigImportValidatesAndRollsBack() {
  const dom = await renderFixture("DATA lv_atomic TYPE string.\nlv_atomic = 'A'.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { api, els, state } = runtime;
  const originalTemplate = cloneTestJson(state.templateConfig);
  const originalSettings = cloneTestJson(state.settings);
  const originalTemplateStorage = JSON.stringify(originalTemplate);
  const originalSettingsStorage = JSON.stringify(originalSettings);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.templates, originalTemplateStorage);
  window.localStorage.setItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings, originalSettingsStorage);

  let confirmCalls = 0;
  window.confirm = () => {
    confirmCalls += 1;
    return true;
  };
  const invalidBundle = {
    kind: "abap-viewer-config",
    version: 1,
    exportedAt: "2026-07-15T06:07:08.000Z",
    sections: {
      templates: cloneTestJson(originalTemplate),
      descriptionSettings: { normalizeDeclDesc: "not-a-boolean" }
    }
  };
  invalidBundle.sections.templates.templates.DEFAULT.Z96 = { text: "MUST_NOT_APPLY" };
  assert.strictEqual(api.importViewerConfigObject(invalidBundle), false);
  assert.strictEqual(confirmCalls, 0, "Expected validation to finish before confirmation or mutation.");
  assert.deepStrictEqual(cloneTestJson(state.templateConfig), originalTemplate);
  assert.deepStrictEqual(cloneTestJson(state.settings), originalSettings);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.templates), originalTemplateStorage);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings), originalSettingsStorage);

  const unknownWithAppearance = {
    kind: "abap-viewer-config",
    version: 1,
    exportedAt: "2026-07-15T06:07:08.000Z",
    sections: {
      futureSection: { enabled: true },
      appearance: { theme: "light", layoutLeftPane: 57 }
    }
  };
  assert.strictEqual(api.importViewerConfigObject(unknownWithAppearance), true);
  assert(
    String(els.templateConfigError.textContent || "").includes("futureSection"),
    "Expected unknown imported sections to remain visible as a warning."
  );

  const unknownOnly = {
    kind: "abap-viewer-config",
    version: 1,
    exportedAt: "2026-07-15T06:07:08.000Z",
    sections: { futureSection: {} }
  };
  assert.strictEqual(api.importViewerConfigObject(unknownOnly), false);
  assert(
    String(els.templateConfigError.textContent || "").includes("no known"),
    "Expected files without a known section to be rejected visibly."
  );

  const rollbackBundle = {
    kind: "abap-viewer-config",
    version: 1,
    exportedAt: "2026-07-15T06:07:08.000Z",
    sections: {
      templates: cloneTestJson(originalTemplate),
      descriptionSettings: cloneTestJson(originalSettings)
    }
  };
  rollbackBundle.sections.templates.templates.DEFAULT.Z95 = { text: "ROLLBACK_MARKER" };
  rollbackBundle.sections.descriptionSettings.structDescTemplate = "ROLLBACK_SETTINGS_MARKER";

  const storagePrototype = window.Storage.prototype;
  const originalSetItem = storagePrototype.setItem;
  let injectedFailure = false;
  storagePrototype.setItem = function failSettingsWriteOnce(key, value) {
    if (!injectedFailure && key === VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings) {
      injectedFailure = true;
      throw new Error("injected storage failure");
    }
    return originalSetItem.call(this, key, value);
  };
  try {
    assert.strictEqual(api.importViewerConfigObject(rollbackBundle), false);
  } finally {
    storagePrototype.setItem = originalSetItem;
  }

  assert.strictEqual(injectedFailure, true, "Expected the rollback test to reach the injected write failure.");
  assert.deepStrictEqual(cloneTestJson(state.templateConfig), originalTemplate);
  assert.deepStrictEqual(cloneTestJson(state.settings), originalSettings);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.templates), originalTemplateStorage);
  assert.strictEqual(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionSettings), originalSettingsStorage);
  assert(
    String(els.templateConfigError.textContent || "").includes("rolled back"),
    "Expected failed imports to report their rollback."
  );

  const originalOverrides = { "rollback-v2": "Original v2" };
  const originalLegacyOverrides = { "rollback-v1": "Original legacy" };
  state.descOverrides = cloneTestJson(originalOverrides);
  state.descOverridesLegacy = cloneTestJson(originalLegacyOverrides);
  window.localStorage.setItem(
    VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides,
    JSON.stringify(originalOverrides)
  );
  window.localStorage.setItem(
    VIEWER_CONFIG_STORAGE_KEYS.legacyDescriptionOverrides,
    JSON.stringify(originalLegacyOverrides)
  );
  const uiNavigation = window.AbapViewerRuntime && window.AbapViewerRuntime.services
    ? window.AbapViewerRuntime.services.uiNavigation
    : null;
  const originalRenderActiveRightPanel = uiNavigation && typeof uiNavigation.renderActiveRightPanel === "function"
    ? uiNavigation.renderActiveRightPanel
    : null;
  let renderFailureInjected = false;
  uiNavigation.renderActiveRightPanel = function failFirstImportedOverrideRender() {
    if (!renderFailureInjected) {
      renderFailureInjected = true;
      throw new Error("injected render failure");
    }
    return originalRenderActiveRightPanel.apply(this, arguments);
  };
  try {
    assert.strictEqual(api.importViewerConfigObject({
      kind: "abap-viewer-config",
      version: 1,
      exportedAt: "2026-07-15T06:07:09.000Z",
      sections: { descriptionOverrides: { replacement: "Replacement" } }
    }), false);
  } finally {
    uiNavigation.renderActiveRightPanel = originalRenderActiveRightPanel;
  }
  assert.strictEqual(renderFailureInjected, true);
  assert.deepStrictEqual(cloneTestJson(state.descOverrides), originalOverrides);
  assert.deepStrictEqual(cloneTestJson(state.descOverridesLegacy), originalLegacyOverrides);
  assert.deepStrictEqual(
    JSON.parse(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.descriptionOverrides)),
    originalOverrides
  );
  assert.deepStrictEqual(
    JSON.parse(window.localStorage.getItem(VIEWER_CONFIG_STORAGE_KEYS.legacyDescriptionOverrides)),
    originalLegacyOverrides
  );

  dom.window.close();
}

async function assertTemplateResetCanBeCancelled() {
  const dom = await renderFixture("REPORT z_template_reset.\nDATA gv_value TYPE i.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  let confirmCalls = 0;

  state.templateConfig.templates.DEFAULT["Z99"] = { text: "Keep my custom template" };
  window.confirm = () => {
    confirmCalls += 1;
    return false;
  };

  els.templateResetBtn.click();
  await waitForViewerUi(window);

  assert.strictEqual(confirmCalls, 1, "Expected Reset default to ask for confirmation.");
  assert(
    state.templateConfig.templates.DEFAULT["Z99"],
    "Expected cancelling Reset default to preserve the current template config."
  );

  dom.window.close();
}

async function assertConfigActionsLiveInSettingsWithoutStackedModals() {
  const dom = await renderFixture("DATA lv_settings_actions TYPE string.");
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;
  const originalAnchorClick = window.HTMLAnchorElement.prototype.click;
  try {
    window.HTMLAnchorElement.prototype.click = () => {};
    assert(els.settingsModal.contains(els.templateResetBtn), "Expected Reset default inside Settings.");
    assert(els.settingsModal.contains(els.templateExportBtn), "Expected Export config inside Settings.");
    assert(els.settingsModal.contains(els.templateImportBtn), "Expected Import config inside Settings.");
    assert(!els.templatePreviewPanel.contains(els.templateExportBtn), "Expected Export config out of Template controls.");

    els.settingsBtn.click();
    window.AbapViewerRuntime.state.templateConfig.templates.DEFAULT.Z99 = { text: "custom" };
    window.confirm = () => true;
    const originalSetItem = window.localStorage.setItem;
    Object.defineProperty(window.localStorage, "setItem", {
      configurable: true,
      value() {
        throw new Error("quota");
      }
    });
    els.templateResetBtn.click();
    assert.match(
      String(els.settingsTemplateConfigError.textContent || ""),
      /Could not save template configuration/,
      "Expected Reset storage errors to be visible in Settings."
    );
    Object.defineProperty(window.localStorage, "setItem", { configurable: true, value: originalSetItem });

    els.templateExportBtn.click();
    await waitForViewerUi(window);
    assert.strictEqual(els.settingsModal.hidden, true, "Expected Settings to close before Export opens.");
    const exportModal = findVisibleConfigExportModal(window);
    assert(exportModal, "Expected Export config modal to open.");
    assert.strictEqual(
      Array.from(window.document.querySelectorAll(".modal")).filter((modal) => !modal.hidden).length,
      1,
      "Expected Export not to stack over Settings."
    );
    exportModal.querySelector(".modal-header button").click();

    els.settingsBtn.click();
    const input = els.templateImportInput;
    Object.defineProperty(input, "files", { configurable: true, value: [] });
    input.dispatchEvent(new window.Event("change", { bubbles: true }));
    await waitForViewerUi(window);
    assert.strictEqual(els.settingsModal.hidden, false, "Expected cancelled picker to leave Settings open.");
    assert.strictEqual(
      Array.from(window.document.querySelectorAll(".modal")).filter((modal) => !modal.hidden).length,
      1,
      "Expected picker cancellation not to open a second modal."
    );

    const invalidFile = { async text() { return "{bad"; } };
    Object.defineProperty(input, "files", { configurable: true, value: [invalidFile] });
    input.dispatchEvent(new window.Event("change", { bubbles: true }));
    await waitForViewerUi(window);
    await waitForViewerUi(window);
    assert.strictEqual(els.settingsModal.hidden, false, "Expected Settings to remain open for import errors.");
    assert.match(
      String(els.settingsTemplateConfigError.textContent || ""),
      /Import JSON parse error/,
      "Expected import decode errors to be visible in Settings."
    );
    assert.strictEqual(
      Array.from(window.document.querySelectorAll(".modal")).filter((modal) => !modal.hidden).length,
      1,
      "Expected invalid import not to leave a stacked modal open."
    );
  } finally {
    window.HTMLAnchorElement.prototype.click = originalAnchorClick;
    dom.window.close();
  }
}

async function assertStatementSpecificTwentyCellTemplates() {
  const source = [
    "TYPES ty_text TYPE string.",
    "DATA lv_a TYPE string.",
    "DATA lv_b TYPE string.",
    "DATA lt_rows TYPE TABLE OF string.",
    "DATA ls_row TYPE string.",
    "CONSTANTS gc_flag TYPE abap_bool VALUE abap_true.",
    "PARAMETERS p_user TYPE syuname.",
    "SELECT-OPTIONS s_user FOR sy-uname.",
    "FIELD-SYMBOLS <ls_any> TYPE any.",
    "lv_a = lv_b.",
    "CLEAR lv_a.",
    "APPEND ls_row TO lt_rows.",
    "READ TABLE lt_rows WITH KEY table_line = lv_a INTO ls_row.",
    "MODIFY lt_rows FROM ls_row WHERE table_line = lv_a.",
    "DELETE lt_rows WHERE table_line = lv_a.",
    "SORT lt_rows BY table_line.",
    "MOVE-CORRESPONDING ls_row TO lv_b.",
    "CALL FUNCTION 'Z_DEMO' EXPORTING iv_user = p_user IMPORTING ev_text = lv_b.",
    "PERFORM missing_form USING lv_a.",
    "MESSAGE lv_a TYPE 'I'.",
    "WRITE lv_a.",
    "SELECT * FROM usr02 INTO TABLE lt_rows WHERE bname = p_user.",
    "DO 1 TIMES.",
    "ENDDO.",
    "LOOP AT lt_rows INTO ls_row.",
    "ENDLOOP.",
    "CASE lv_a.",
    "WHEN 'A'.",
    "ENDCASE.",
    "IF lv_a IS INITIAL.",
    "ELSEIF lv_b IS NOT INITIAL.",
    "ELSE.",
    "ENDIF."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;

  for (const templateKey of STATEMENT_TEMPLATE_KEYS) {
    assert(
      Object.prototype.hasOwnProperty.call(state.templateConfig.templates, templateKey),
      `Expected a dedicated template config for ${templateKey}.`
    );
  }

  const genericKeys = STATEMENT_TEMPLATE_KEYS.filter((key) => !["ASSIGNMENT", "IF", "ELSEIF"].includes(key));
  for (const templateKey of genericKeys) {
    const template = state.templateConfig.templates[templateKey];
    assert(template["A1:T1"], `Expected ${templateKey} keyword frame to span A:T.`);
    assert(template["U1:AN1"], `Expected ${templateKey} description frame to span U:AN.`);
    assert.strictEqual(template.A1.text, "{operands.*.keyword}");
    assert.strictEqual(template.U1.text, "{operands.*.finalDesc}");
  }

  const appendLinesOf = state.templateConfig.templates.APPEND_LINES_OF;
  assert(appendLinesOf, "Expected a dedicated APPEND_LINES_OF template config.");
  assert.strictEqual(appendLinesOf.A1.text, "APPEND LINES OF");
  assert.strictEqual(appendLinesOf.U1.text, "{extras.append.source.decl.finalDesc}");
  assert.strictEqual(appendLinesOf.A6.text, "TO");
  assert.strictEqual(appendLinesOf.U6.text, "{extras.append.target.decl.finalDesc}");

  const assignment = state.templateConfig.templates.ASSIGNMENT;
  assert.strictEqual(assignment.A1.text, "Đích");
  assert.strictEqual(assignment.U1.text, "Nguồn");
  assert.strictEqual(assignment.A2.text, "{values.target.decl.finalDesc}");
  assert.strictEqual(assignment.U2.text, "{values.expr.finalDesc}");
  for (const rangeKey of ["A1:T1", "U1:AN1", "A2:T2", "U2:AN2"]) {
    assert(assignment[rangeKey], `Expected ASSIGNMENT range ${rangeKey}.`);
  }

  const CONDITION_WIDTH_TEMPLATE_KEYS = [
    "IF",
    "ELSEIF",
    "SELECT",
    "READ_TABLE",
    "LOOP_AT_ITAB",
    "MODIFY_ITAB",
    "DELETE_ITAB"
  ];

  for (const templateKey of ["IF", "ELSEIF"]) {
    const conditionTemplate = state.templateConfig.templates[templateKey];
    for (const rangeKey of [
      "A1:T1", "U1:AN1", "AO1:BH1", "BI1:CB1",
      "A2:T2", "U2:AN2", "AO2:BH2", "BI2:CB2"
    ]) {
      assert(conditionTemplate[rangeKey], `Expected ${templateKey} range ${rangeKey}.`);
    }
  }

  for (const templateKey of ["SELECT", "READ_TABLE", "LOOP_AT_ITAB", "MODIFY_ITAB", "DELETE_ITAB"]) {
    const hybrid = state.templateConfig.templates[templateKey];
    assert.strictEqual(hybrid.A1.text, "{operands.*.keyword}");
    assert.strictEqual(hybrid.U1.text, "{operands.*.finalDesc}");
    assert(hybrid.A2 || hybrid.A3, `Expected ${templateKey} condition block rows.`);
  }

  Object.defineProperty(els.templatePreviewOutput, "clientHeight", {
    configurable: true,
    get() {
      return 100000;
    }
  });
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  for (const templateKey of STATEMENT_TEMPLATE_KEYS) {
    const table = els.templatePreviewOutput.querySelector(`.template-preview-table[data-object-type="${templateKey}"]`);
    assert(table, `Expected a rendered template table for ${templateKey}.`);
    assert.strictEqual(
      table.getAttribute("data-template-key"),
      templateKey,
      `Expected ${templateKey} to render with its dedicated config instead of DEFAULT.`
    );
    const expectedCellCount = CONDITION_WIDTH_TEMPLATE_KEYS.includes(templateKey) ? 80 : 40;
    for (const row of Array.from(table.querySelectorAll("tr"))) {
      assert.strictEqual(row.querySelectorAll("td").length, expectedCellCount, `${templateKey} row width mismatch.`);
    }
  }

  const readTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="READ_TABLE"]');
  assert.deepStrictEqual(getTemplateTableRows(readTable), [
    ["READ TABLE", "lt_rows"],
    ["INTO", "ls_row"],
    ["WITH KEY", "="],
    ["Điều kiện trái", "Toán tử", "Điều kiện phải", "="],
    ["table_line", "=", "lv_a"]
  ]);

  const appendTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="APPEND"]');
  assert.deepStrictEqual(getTemplateTableRows(appendTable), [
    ["APPEND", "ls_row"],
    ["TO", "lt_rows"]
  ]);

  const moveTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="MOVE-CORRESPONDING"]');
  assert.deepStrictEqual(getTemplateTableRows(moveTable), [
    ["MOVE-CORRESPONDING", "ls_row"],
    ["TO", "lv_b"]
  ]);

  const callFunctionTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="CALL_FUNCTION"]');
  assert.deepStrictEqual(getTemplateTableRows(callFunctionTable), [
    ["CALL FUNCTION", "'Z_DEMO'"],
    ["EXPORTING", "iv_user = p_user"],
    ["IMPORTING", "ev_text = lv_b"]
  ]);

  const loopTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="LOOP_AT_ITAB"]');
  assert.deepStrictEqual(getTemplateTableRows(loopTable), [
    ["LOOP AT", "lt_rows"],
    ["INTO", "ls_row"]
  ]);

  const selectTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="SELECT"]');
  assert.deepStrictEqual(getTemplateTableRows(selectTable), [
    ["SELECT", "*"],
    ["FROM", "usr02"],
    ["INTO TABLE", "lt_rows"],
    ["WHERE", "="],
    ["Điều kiện trái", "Toán tử", "Điều kiện phải", "="],
    ["bname", "=", "p_user"]
  ]);

  const elseTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="ELSE"]');
  const elseRow = elseTable.querySelector("tr");
  assert.strictEqual(elseRow.querySelectorAll("td").length, 40);
  assert.strictEqual(elseRow.querySelectorAll("td")[0].textContent.trim(), "ELSE");
  assert.strictEqual(elseRow.querySelectorAll("td")[20].textContent.trim(), "");

  dom.window.close();
}

async function assertLegacyTemplateImportAddsMissingSpecificConfigs() {
  const dom = await renderFixture("DATA lv_a TYPE string.\nlv_a = 'A'.");
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const legacyConfig = {
    version: 1,
    templates: {
      DEFAULT: {
        _options: { hideEmptyRows: true },
        "A1:T1": { text: "Custom default" }
      },
      ASSIGNMENT: {
        _options: { hideEmptyRows: true },
        "A1:T1": { text: "Custom assignment" }
      },
      APPEND: {
        _options: { hideEmptyRows: true },
        "A1:T1": { text: "Custom append" },
        "U1:AN1": { text: "{operands.*.finalDesc}" }
      }
    }
  };
  const legacyFile = {
    name: "legacy-template.json",
    async text() {
      return JSON.stringify(legacyConfig);
    }
  };
  Object.defineProperty(els.templateImportInput, "files", {
    configurable: true,
    value: [legacyFile]
  });
  els.templateImportInput.dispatchEvent(new window.Event("change", { bubbles: true }));
  await waitForViewerUi(window);
  await waitForViewerUi(window);

  assert.strictEqual(state.templateConfig.version, 1);
  assert.strictEqual(state.templateConfig.templates.DEFAULT["A1:T1"].text, "Custom default");
  assert.strictEqual(state.templateConfig.templates.ASSIGNMENT["A1:T1"].text, "Custom assignment");
  assert.deepStrictEqual(
    state.templateConfig.templates.APPEND_LINES_OF,
    state.templateConfig.templates.APPEND,
    "Expected a legacy custom APPEND template to clone into APPEND_LINES_OF."
  );
  for (const templateKey of STATEMENT_TEMPLATE_KEYS) {
    assert(
      Object.prototype.hasOwnProperty.call(state.templateConfig.templates, templateKey),
      `Expected legacy import migration to add ${templateKey}.`
    );
  }

  dom.window.close();
}

async function assertSavedPerformChainOverridesMigrateSafely() {
  const sharedSource = [
    "DATA gv_a TYPE string.",
    "DATA gv_b TYPE string.",
    "PERFORM p USING gv_a.",
    "PERFORM p USING gv_a.",
    "PERFORM p USING gv_b.",
    "PERFORM p USING 'literal'.",
    "FORM p USING iv_value TYPE string.",
    "  WRITE iv_value.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(sharedSource);
  try {
    const { state, services } = dom.window.AbapViewerRuntime;
    const descriptions = services.descriptions;
    const formal = state.data.decls.find((decl) => decl.objectType === "FORM_PARAM");
    const formalKey = descriptions.getPerformFormalParamKey(formal);
    const candidates = state.performSourceRegistry.getActiveCandidates("P");
    const concrete = candidates.filter((candidate) => (
      candidate.bindingContext?.byParamUpper?.get("IV_VALUE")?.some((decl) => decl.objectType === "DATA")
    ));
    const literal = candidates.find((candidate) => !candidate.bindingContext?.byParamUpper?.get("IV_VALUE")?.length);
    assert.strictEqual(concrete.length, 3, "Expected three source candidates with concrete roots.");
    assert(literal, "Expected a literal source candidate without a concrete root.");

    const rootKeys = concrete.map((candidate) => descriptions.getDeclOverrideStorageKey(
      candidate.bindingContext.byParamUpper.get("IV_VALUE").find((decl) => decl.objectType === "DATA")
    ));
    const oldKeys = concrete.map((candidate) => `PERFORM_CHAIN:${candidate.sourceScope}:${formalKey}`);
    const literalKey = `PERFORM_CHAIN:${literal.sourceScope}:${formalKey}`;
    const unboundKey = "PERFORM_CHAIN:unbound-source:literal-formal";
    state.descOverrides = {
      [oldKeys[0]]: "Shared description",
      [oldKeys[1]]: "Shared description",
      [oldKeys[2]]: "Other root",
      [literalKey]: "Literal description",
      [unboundKey]: "Unbound description"
    };
    assert.strictEqual(descriptions.migrateSampleCallOverrides(state.descOverrides, state.performSourceRegistry), true);
    assert.strictEqual(rootKeys[0], rootKeys[1]);
    assert.notStrictEqual(rootKeys[0], rootKeys[2]);
    assert.strictEqual(state.descOverrides[rootKeys[0]], "Shared description");
    assert.strictEqual(state.descOverrides[rootKeys[2]], "Other root");
    for (const oldKey of oldKeys) {
      assert.strictEqual(Object.prototype.hasOwnProperty.call(state.descOverrides, oldKey), false);
    }
    assert.strictEqual(state.descOverrides[literalKey], "Literal description");
    assert.strictEqual(state.descOverrides[unboundKey], "Unbound description");
  } finally {
    dom.window.close();
  }

  const conflictDom = await renderFixture([
    "DATA gv_root TYPE string.",
    "PERFORM p USING gv_root.",
    "PERFORM p USING gv_root.",
    "FORM p USING iv_value TYPE string.",
    "  WRITE iv_value.",
    "ENDFORM."
  ].join("\n"));
  try {
    const { state, services } = conflictDom.window.AbapViewerRuntime;
    const descriptions = services.descriptions;
    const formal = state.data.decls.find((decl) => decl.objectType === "FORM_PARAM");
    const formalKey = descriptions.getPerformFormalParamKey(formal);
    const candidates = state.performSourceRegistry.getActiveCandidates("P");
    assert.strictEqual(candidates.length, 2, "Expected two conflicting source candidates.");
    const oldKeys = candidates.map((candidate) => `PERFORM_CHAIN:${candidate.sourceScope}:${formalKey}`);
    const root = state.data.decls.find((decl) => decl.objectType === "DATA" && decl.name === "gv_root");
    const rootKey = descriptions.getDeclOverrideStorageKey(root);
    state.descOverrides = {
      [oldKeys[0]]: "First description",
      [oldKeys[1]]: "Second description",
      [rootKey]: "Root description"
    };
    assert.strictEqual(descriptions.migrateSampleCallOverrides(state.descOverrides, state.performSourceRegistry), true);
    const inactiveKeys = oldKeys.map((key) => `LEGACY_PERFORM_CHAIN:${key.slice("PERFORM_CHAIN:".length)}`);
    assert.strictEqual(state.descOverrides[rootKey], "Root description");
    assert.strictEqual(state.descOverrides[inactiveKeys[0]], "First description");
    assert.strictEqual(state.descOverrides[inactiveKeys[1]], "Second description");
    assert.strictEqual(descriptions.getDeclOverrideEntry(root).text, "Root description");
    delete state.descOverrides[rootKey];
    assert.strictEqual(
      descriptions.getDeclOverrideEntry(root).text,
      "",
      "Inactive conflicting legacy entries must not resurrect after the canonical root is cleared."
    );
  } finally {
    conflictDom.window.close();
  }
}

async function assertLoopStatementCommentStaysAtObjectLevel() {
  const source = [
    'TABLES sflight. "Flight work area description',
    'DATA lt_rows TYPE TABLE OF string. "Table declaration description',
    'DATA ls_row TYPE string. "Work area description',
    'LOOP AT lt_rows INTO ls_row. "Loop statement description',
    "ENDLOOP."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;
  const runtimeState = window.AbapViewerRuntime.services.runtimeState;
  const objects = [];
  const pending = Array.isArray(state.data && state.data.objects) ? state.data.objects.slice() : [];
  while (pending.length) {
    const object = pending.pop();
    if (!object) continue;
    objects.push(object);
    if (Array.isArray(object.children)) pending.push(...object.children);
  }

  const tables = objects.find((object) => object.objectType === "TABLES");
  assert(tables, "Expected the Viewer parser result to contain the TABLES declaration.");
  assert.strictEqual(tables.comment, "Flight work area description");
  assert.strictEqual(tables.values.name.codeDesc, "Flight work area description");

  assert(window.AbapViewerRuntime.constants.DECL_TYPE_OPTIONS.includes("TABLES"));
  assert(window.AbapViewerRuntime.constants.DEFAULT_SETTINGS.declFilterTypes.includes("TABLES"));
  assert.deepStrictEqual(
    Array.from(runtimeState.normalizeSettings({ declFilterTypes: ["TABLES"] }).declFilterTypes),
    ["TABLES"]
  );
  els.settingsBtn.click();
  assert(els.settingsNameTemplates, "Expected Settings to expose editable name templates.");
  els.settingsCloseBtn.click();
  els.rightTabDescBtn.click();
  els.declDescFilterBtn.click();
  const dataFilterModal = Array.from(window.document.querySelectorAll(".modal"))
    .find((modal) => String(modal.textContent || "").includes("Data Filter"));
  assert(dataFilterModal, "Expected Data Filter to open its modal.");
  const tablesFilter = dataFilterModal.querySelector('input[type="checkbox"][value="TABLES"]');
  assert(tablesFilter, "Expected Data Filter to expose a TABLES declaration filter.");
  assert(tablesFilter.checked, "Expected TABLES to be enabled in the default declaration filters.");
  dataFilterModal.querySelector(".modal-header button").click();

  const legacyDefaultSettings = cloneTestJson(window.AbapViewerRuntime.constants.DEFAULT_SETTINGS);
  legacyDefaultSettings.declFilterTypes = legacyDefaultSettings.declFilterTypes.filter((type) => type !== "TABLES");
  window.localStorage.setItem(
    window.AbapViewerRuntime.constants.SETTINGS_STORAGE_KEY_V1,
    JSON.stringify(legacyDefaultSettings)
  );
  window.localStorage.removeItem(window.AbapViewerRuntime.constants.TABLES_FILTER_MIGRATION_STORAGE_KEY);
  const migratedSettings = runtimeState.loadSettings();
  assert(
    migratedSettings.declFilterTypes.includes("TABLES"),
    "Expected existing default Viewer settings to migrate and show TABLES in Data."
  );
  runtimeState.saveSettings({
    ...migratedSettings,
    declFilterTypes: migratedSettings.declFilterTypes.filter((type) => type !== "TABLES")
  });
  assert(
    !runtimeState.loadSettings().declFilterTypes.includes("TABLES"),
    "Expected a saved opt-out of TABLES to remain disabled after reloading settings."
  );
  assert.deepStrictEqual(
    Array.from(runtimeState.normalizeSettings({ declFilterTypes: ["DATA"] }).declFilterTypes),
    ["DATA"],
    "Expected custom declaration filters to retain their prior selection."
  );
  window.localStorage.removeItem(window.AbapViewerRuntime.constants.TABLES_FILTER_MIGRATION_STORAGE_KEY);
  runtimeState.saveSettings({ ...migratedSettings, declFilterTypes: ["DATA"] });
  assert.deepStrictEqual(
    Array.from(runtimeState.loadSettings().declFilterTypes),
    ["DATA"],
    "Expected a stored custom declaration filter to remain unchanged on the first migration check."
  );

  const loop = objects.find((object) => object.objectType === "LOOP_AT_ITAB");
  assert(loop, "Expected the Viewer parser result to contain LOOP_AT_ITAB.");
  assert.strictEqual(loop.comment, "Loop statement description");
  assert.strictEqual(loop.values.itab.codeDesc || "", "");
  assert.strictEqual(loop.values.into.codeDesc || "", "");

  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);
  const loopTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="LOOP_AT_ITAB"]');
  const tablesTable = els.templatePreviewOutput.querySelector('.template-preview-table[data-object-type="TABLES"]');
  assert(tablesTable, "Expected the Viewer Template to render TABLES.");
  assert(tablesTable.textContent.includes("Flight work area description"));
  assert.deepStrictEqual(getTemplateTableRows(loopTable), [
    ["LOOP AT", "Table declaration description"],
    ["INTO", "Work area description"]
  ]);
  assert(!loopTable.textContent.includes("Loop statement description"));
  dom.window.close();
}

async function assertDataOperandDefaultsUseDeclarationDescriptions() {
  const source = [
    "DATA lv_target TYPE string.",
    "DATA gt_source TYPE STANDARD TABLE OF string.",
    "DATA gt_target TYPE STANDARD TABLE OF string.",
    "lv_target = 'literal source'.",
    "lv_missing = 'unresolved source'.",
    "APPEND LINES OF gt_source FROM 1 TO 2 TO gt_target."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const runtime = window.AbapViewerRuntime;
  const { els, state } = runtime;
  const declarations = Array.isArray(state.data && state.data.decls) ? state.data.decls : [];
  const setDescription = (name, description) => {
    const decl = declarations.find((item) => String(item && item.name || "").toLowerCase() === name.toLowerCase());
    assert(decl, `Expected declaration ${name}.`);
    const key = getDeclOverrideStorageKeyFromRuntime(window, decl);
    assert(key, `Expected a description key for ${name}.`);
    state.descOverrides[key] = description;
  };
  setDescription("lv_target", "Target description");
  setDescription("gt_source", "Source table description");
  setDescription("gt_target", "Target table description");

  const appendLinesOf = state.templateConfig.templates.APPEND_LINES_OF;
  const assignment = state.templateConfig.templates.ASSIGNMENT;
  assert.strictEqual(assignment.A2.text, "{values.target.decl.finalDesc}");
  assert.strictEqual(assignment.U2.text, "{values.expr.finalDesc}");
  assert.strictEqual(appendLinesOf.U1.text, "{extras.append.source.decl.finalDesc}");
  assert.strictEqual(appendLinesOf.U2.text, "{extras.append.range.from.finalDesc}");
  assert.strictEqual(appendLinesOf.U3.text, "{extras.append.range.to.finalDesc}");
  assert.strictEqual(appendLinesOf.U4.text, "{extras.append.range.step.finalDesc}");
  assert.strictEqual(appendLinesOf.U5.text, "{extras.append.range.usingKey.value}");
  assert.strictEqual(appendLinesOf.U6.text, "{extras.append.target.decl.finalDesc}");

  runtime.api.renderTemplatePreview();
  els.rightTabTemplateBtn.click();
  await waitForViewerUi(window);

  const assignmentTables = Array.from(els.templatePreviewOutput.querySelectorAll(
    '.template-preview-table[data-object-type="ASSIGNMENT"]'
  ));
  assert.strictEqual(assignmentTables.length, 2, "Expected bound and unresolved assignment blocks.");
  assert.deepStrictEqual(getTemplateTableRows(assignmentTables[0]), [
    ["Đích", "Nguồn"],
    ["Target description", "'literal source'"]
  ]);
  assert(
    getTemplateTableRows(assignmentTables[1]).flat().join(" ").toLowerCase().includes("lv_missing"),
    "Expected an unresolved assignment target to retain its technical identifier."
  );

  const appendTable = els.templatePreviewOutput.querySelector(
    '.template-preview-table[data-object-type="APPEND"][data-template-key="APPEND_LINES_OF"]'
  );
  assert.deepStrictEqual(getTemplateTableRows(appendTable), [
    ["APPEND LINES OF", "Source table description"],
    ["FROM", "1"],
    ["TO", "2"],
    ["TO", "Target table description"]
  ]);

  dom.window.close();
}

async function assertInlineFieldSymbolPathDoesNotInventKeywordDecl() {
  const malformedDom = await renderFixture([
    "DATA gt_items TYPE STANDARD TABLE OF i.",
    "LOOP AT gt_items ASSIGNING FIELD-SYMBOL(ls_item).",
    "ENDLOOP."
  ].join("\n"));
  const malformedWindow = malformedDom.window;
  const malformedBlock = Array.from(malformedWindow.AbapViewerRuntime.els.templatePreviewOutput.querySelectorAll(".template-block"))
    .find((block) => block.textContent.includes("LOOP_AT_ITAB"));
  assert(malformedBlock, "Expected the malformed LOOP statement to render.");
  malformedBlock.querySelector('[data-template-action="paths"]').click();
  const malformedModal = Array.from(malformedWindow.document.querySelectorAll(".modal"))
    .find((modal) => modal.textContent.includes("Template Paths"));
  const malformedDump = malformedModal && malformedModal.querySelector("pre")
    ? malformedModal.querySelector("pre").textContent
    : "";
  assert(
    !malformedDump.includes("values.assigning.decl.name = FIELD-SYMBOL"),
    "Expected invalid FIELD-SYMBOL(ls_item) syntax not to create a synthetic FIELD-SYMBOL declaration."
  );
  assert(
    !malformedDump.includes("values.assigning.decl.desc = FIELD-SYMBOL"),
    "Expected invalid FIELD-SYMBOL(ls_item) syntax not to expose FIELD-SYMBOL as a description."
  );
  assert(malformedDump.includes("values.assigning.finalDesc = FIELD-SYMBOL(ls_item)"));
  malformedDom.window.close();

  const validDom = await renderFixture([
    "DATA gt_items TYPE STANDARD TABLE OF i.",
    "LOOP AT gt_items ASSIGNING FIELD-SYMBOL(<ls_item>).",
    "ENDLOOP."
  ].join("\n"));
  const validWindow = validDom.window;
  const validBlock = Array.from(validWindow.AbapViewerRuntime.els.templatePreviewOutput.querySelectorAll(".template-block"))
    .find((block) => block.textContent.includes("LOOP_AT_ITAB"));
  assert(validBlock, "Expected the valid LOOP statement to render.");
  validBlock.querySelector('[data-template-action="paths"]').click();
  const validModal = Array.from(validWindow.document.querySelectorAll(".modal"))
    .find((modal) => modal.textContent.includes("Template Paths"));
  const validDump = validModal && validModal.querySelector("pre")
    ? validModal.querySelector("pre").textContent
    : "";
  assert(validDump.includes("values.assigning.decl.name = <ls_item>"));
  assert(validDump.includes("values.assigning.decl.desc = <ls_item>"));
  assert(validDump.includes("values.assigning.decl.finalDesc = <ls_item>"));
  assert(validDump.includes("values.assigning.decl.objectType = INLINE"));
  validDom.window.close();
}

defineFocusedTest(test, "inline field-symbol template paths", ["inline-field-symbol-paths"], async () => {
  await assertInlineFieldSymbolPathDoesNotInventKeywordDecl();
});

defineFocusedTest(test, "viewer config export contracts", ["config-export"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("grouped config export is deterministic", async () => {
    await assertGroupedConfigExportIsDeterministic();
  });

  await t.test("default sample call overrides from older configs survive Render and re-export", async () => {
    const { loadViewerDom } = require("./helpers/viewer-harness");
    const dom = await loadViewerDom();
    try {
      const { state, els, api, services } = dom.window.AbapViewerRuntime;
      const procedure = "METHOD:LCL_FLIGHT_PROCESSOR=>PROCESS";
      const selected = state.performSourceRegistry.getSelectedCandidate(procedure);
      const formal = state.data.decls.find(decl => decl.objectType === "METHOD_PARAM"
        && decl.scopeLabel === "METHODSIG:LCL_FLIGHT_PROCESSOR=>PROCESS"
        && selected.bindingContext.byParamUpper.has(decl.name.toUpperCase()));
      assert(formal);
      const target = () => services.descriptions.getNamedCallTrace(formal).editDecl;
      const key = getDeclOverrideStorageKeyFromRuntime(dom.window, target());
      const legacyScope = api.buildPerformCallPathRegistry(state.data.objects).getSelectedCandidate(procedure).sourceScope;
      const legacyKey = `PERFORM_CHAIN:${legacyScope}:${services.descriptions.getPerformFormalParamKey(formal)}`;
      assert.notStrictEqual(key, legacyKey);
      const bundle = api.buildViewerConfigBundle(["descriptionOverrides"]);
      const override = { text: "Saved sample call", noNormalize: true };
      bundle.sections.descriptionOverrides = { [legacyKey]: override };
      assert(api.importViewerConfigObject(bundle));
      els.parseBtn.click();
      assert.strictEqual(getDeclOverrideStorageKeyFromRuntime(dom.window, target()), key);
      assert.strictEqual(services.descriptions.getDeclOverrideEntry(target()).text, override.text);
      assert.deepStrictEqual(cloneTestJson(api.buildViewerConfigBundle(["descriptionOverrides"]).sections.descriptionOverrides),
        { [key]: override });
      bundle.sections.descriptionOverrides[key] = "Already saved under the current key";
      assert(api.importViewerConfigObject(bundle));
      const archivedLegacyKey = `LEGACY_PERFORM_CHAIN:${legacyScope}:${services.descriptions.getPerformFormalParamKey(formal)}`;
      assert.deepStrictEqual(cloneTestJson(state.descOverrides), {
        [archivedLegacyKey]: override,
        [key]: bundle.sections.descriptionOverrides[key]
      });
      assert.strictEqual(services.descriptions.getDeclOverrideEntry(target()).text, "Already saved under the current key");
    } finally {
      dom.window.close();
    }
  });

  await t.test("saved PERFORM chain overrides migrate only when roots agree", async () => {
    await assertSavedPerformChainOverridesMigrateSafely();
  });

  await t.test("grouped config round trips state storage and dom", async () => {
    await assertGroupedConfigRoundTripsStateStorageAndDom();
  });

  await t.test("editable Object JSON and config import use the active program only", async () => {
    const dom = await renderFixture("REPORT za.\nDATA gv_same TYPE i.");
    try {
      const { api, els, state, constants } = dom.window.AbapViewerRuntime;
      const { localStorage } = dom.window;
      const key = "GLOBAL:GV_SAME";
      localStorage.setItem(constants.DESC_STORAGE_KEY_V2, '{"old":"Unassigned"}');
      localStorage.setItem(constants.DESC_STORAGE_KEY_LEGACY_V1, '{"old":"Legacy v1"}');
      els.rightTabDescBtn.click();
      els.declDescJsonBtn.click();
      assert.strictEqual(els.jsonProgramSelect.value, "ZA");
      els.jsonText.value = `{"${key}":"Alpha"}`;
      els.jsonSaveBtn.click();
      assert.strictEqual(state.descOverrides[key], "Alpha");
      els.jsonText.value = '{"__proto__":{"text":"Invalid"}}';
      els.jsonSaveBtn.click();
      assert.match(els.jsonError.textContent, /reserved/);
      assert.strictEqual(state.descOverrides[key], "Alpha");
      els.jsonCloseBtn.click();

      const bundle = api.buildViewerConfigBundle(["descriptionOverrides"]);
      bundle.sections.descriptionOverrides[key] = "Beta";
      els.inputText.value = "PROGRAM /test/zb.\nDATA gv_same TYPE i.";
      els.parseBtn.click();
      assert.strictEqual(state.activeProgramName, "/TEST/ZB");
      assert.strictEqual(state.descOverrides[key], undefined);
      assert(api.importViewerConfigObject(bundle));
      assert.strictEqual(state.descOverrides[key], "Beta");
      assert.strictEqual(localStorage.getItem(constants.DESC_STORAGE_KEY_LEGACY_V1), '{"old":"Legacy v1"}');
      assert.strictEqual(localStorage.getItem(constants.DESC_STORAGE_KEY_V2), '{"old":"Unassigned"}');
      els.inputText.value = "REPORT Za.\nDATA gv_same TYPE i.";
      els.parseBtn.click();
      assert.strictEqual(state.descOverrides[key], "Alpha");
    } finally {
      dom.window.close();
    }
  });

  await t.test("header-like REPORT options do not become program buckets", async () => {
    const dom = await renderFixture("REPORT LINE-SIZE 80.\nDATA gv_same TYPE i.");
    try {
      const { els, state } = dom.window.AbapViewerRuntime;
      for (const header of [
        "REPORT LINE-SIZE 80.",
        "REPORT MESSAGE-ID zmsg.",
        "REPORT USING DATABASE dbtab.",
        "PROGRAM USING DATABASE dbtab."
      ]) {
        els.inputText.value = `${header}\nDATA gv_same TYPE i.`;
        els.parseBtn.click();
        assert.strictEqual(state.activeProgramName, "", header);
      }

      els.inputText.value = JSON.stringify({
        file: "input.abap",
        objects: [{ objectType: "REPORT", raw: "REPORT zjson." }]
      });
      els.parseBtn.click();
      assert.strictEqual(state.activeProgramName, "ZJSON");
    } finally {
      dom.window.close();
    }
  });

  await t.test("name template text preserves comments, hashes and removed rules", async () => {
    const dom = await renderFixture("DATA gzq_amount TYPE i.");
    try {
      const { api, els, state } = dom.window.AbapViewerRuntime;
      const text = "# Note\nZQ\t#{{desc}}\t# Label\nDF\t{{desc}}#";
      els.settingsBtn.click();
      els.settingsNameTemplates.value = `${text}\nzq\tDuplicate`;
      els.settingsSaveBtn.click();
      assert.match(els.settingsNameTemplatesError.textContent, /Line 4: duplicate code ZQ/);
      assert.strictEqual(els.settingsModal.hidden, false);

      els.settingsNameTemplates.value = text;
      els.settingsSaveBtn.click();
      assert.strictEqual(els.settingsModal.hidden, true);
      assert.deepStrictEqual(cloneTestJson(state.settings.nameTemplatesByCode), { ZQ: "#{{desc}}", DF: "{{desc}}#" });

      const bundle = api.buildViewerConfigBundle(["descriptionSettings"]);
      assert.strictEqual(bundle.sections.descriptionSettings.nameTemplatesText, text);
      const windowsText = text.replaceAll("\n", "\r\n");
      bundle.sections.descriptionSettings.nameTemplatesText = windowsText;
      assert(api.importViewerConfigObject(bundle));
      assert.strictEqual(api.buildViewerConfigBundle(["descriptionSettings"]).sections.descriptionSettings.nameTemplatesText, windowsText);
      els.settingsBtn.click();
      assert.strictEqual(els.settingsNameTemplates.value, text);
    } finally {
      dom.window.close();
    }
  });

  await t.test("settings quota failures keep Data and Settings state aligned", async () => {
    const dom = await renderFixture("DATA gv_amount TYPE i.");
    const { window } = dom;
    try {
      const { els, state, constants } = window.AbapViewerRuntime;
      const { localStorage } = window;
      const beforeSettings = cloneTestJson(state.settings);
      const beforeStored = localStorage.getItem(constants.SETTINGS_STORAGE_KEY_V1);
      const originalSetItem = localStorage.setItem;
      const failStorage = () => Object.defineProperty(localStorage, "setItem", {
        configurable: true,
        value() {
          throw new Error("quota");
        }
      });
      const restoreStorage = () => Object.defineProperty(localStorage, "setItem", {
        configurable: true,
        value: originalSetItem
      });
      failStorage();

      try {
        els.rightTabDescBtn.click();
        els.declDescFilterBtn.click();
        const dataFilterModal = Array.from(window.document.querySelectorAll(".modal"))
          .find((modal) => String(modal.textContent || "").includes("Data Filter"));
        const dataInput = dataFilterModal.querySelector('input[type="checkbox"][value="DATA"]');
        assert(dataInput.checked, "Expected DATA to be enabled before the failed filter save.");
        dataInput.click();
        assert.deepStrictEqual(cloneTestJson(state.settings), beforeSettings);
        assert.strictEqual(localStorage.getItem(constants.SETTINGS_STORAGE_KEY_V1), beforeStored);
        const filterError = dataFilterModal.querySelector('[role="alert"]');
        assert.match(filterError.textContent, /Could not save Data filter settings/);
        restoreStorage();
        dataInput.click();
        assert(!filterError.textContent, "Expected a successful Data filter retry to clear its error.");
        dataFilterModal.querySelector(".modal-header button").click();

        const afterFilterSettings = cloneTestJson(state.settings);
        const afterFilterStored = localStorage.getItem(constants.SETTINGS_STORAGE_KEY_V1);
        failStorage();
        els.settingsBtn.click();
        els.settingsNormalizeDesc.checked = !afterFilterSettings.normalizeDeclDesc;
        els.settingsSaveBtn.click();
        assert.strictEqual(els.settingsModal.hidden, false);
        assert.deepStrictEqual(cloneTestJson(state.settings), afterFilterSettings);
        assert.strictEqual(localStorage.getItem(constants.SETTINGS_STORAGE_KEY_V1), afterFilterStored);
        assert.match(els.settingsNameTemplatesError.textContent, /Could not save description settings/);
        restoreStorage();
        els.settingsSaveBtn.click();
        assert.strictEqual(els.settingsModal.hidden, true);
        assert(!els.settingsNameTemplatesError.textContent, "Expected a successful Settings retry to clear its error.");
      } finally {
        restoreStorage();
      }
    } finally {
      window.close();
    }
  });

  await t.test("grouped config import applies only selected sections", async () => {
    await assertGroupedConfigImportAppliesOnlySelectedSections();
  });

  await t.test("grouped config import validates and rolls back", async () => {
    await assertGroupedConfigImportValidatesAndRollsBack();
  });
});

defineFocusedTest(test, "viewer template reset contract", ["template-reset"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("template reset can be cancelled", async () => {
    await assertTemplateResetCanBeCancelled();
  });

  await t.test("config actions live in Settings without stacked modals", async () => {
    await assertConfigActionsLiveInSettingsWithoutStackedModals();
  });
});

defineFocusedTest(test, "viewer template config contracts", ["template-configs"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("statement specific twenty cell templates", async () => {
    await assertStatementSpecificTwentyCellTemplates();
  });

  await t.test("data operand defaults use declaration descriptions", async () => {
    await assertDataOperandDefaultsUseDeclarationDescriptions();
  });

  await t.test("legacy template import adds missing specific configs", async () => {
    await assertLegacyTemplateImportAddsMissingSpecificConfigs();
  });

  await t.test("LOOP comment describes its object, not the INTO work area", async () => {
    await assertLoopStatementCommentStaysAtObjectLevel();
  });
});
