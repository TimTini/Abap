"use strict";

const { test } = require("node:test");
const { defineFocusedTest, getRequestedFocus } = require("./helpers/test-focus");
const {
  assert,
  assertViewerFixtureDirectoriesStayInSync,
  findDataDeclGroup,
  findDataDeclRow,
  findDataDeclTechnicalIdLine,
  findTemplateCellByText,
  installVirtualLayoutMock,
  openTemplateCellDescriptionTab,
  renderFixture,
  saveTemplateCellDescription,
  settleViewerUi
} = require("./helpers/viewer-contract-test-helpers");

async function assertInputPitchAndCodeNavigationUseNativeTextareaMetrics() {
  const dom = await renderFixture("CLEAR seed.");
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;
  const lineCount = 8001;
  const targetLine = 7000;
  let nativeScrollHeight = 144101;
  const paddingY = 20;
  const expectedPitch = (nativeScrollHeight - paddingY) / lineCount;
  const lines = Array.from({ length: lineCount }, (_, index) => (
    `CLEAR gv_${String(index + 1).padStart(5, "0")}. \"日本語の説明 ${index + 1}`
  ));

  Object.defineProperty(els.inputText, "clientHeight", {
    configurable: true,
    get() {
      return 540;
    }
  });
  Object.defineProperty(els.inputText, "scrollHeight", {
    configurable: true,
    get() {
      return nativeScrollHeight;
    }
  });
  els.inputText.value = lines.join("\n");
  els.inputText.dispatchEvent(new window.Event("input", { bubbles: true }));
  await settleViewerUi(window);

  assert(
    Math.abs(Number(state.inputGutterVirtual.lineHeightPx) - expectedPitch) <= 0.001,
    "Expected the gutter to use the native textarea pitch instead of nominal 18px."
  );

  els.inputText.scrollTop = (targetLine - 1) * expectedPitch;
  els.inputText.dispatchEvent(new window.Event("scroll"));
  await settleViewerUi(window);
  const targetButton = els.inputGutterContent.querySelector(`button[data-line="${targetLine}"]`);
  const targetRow = targetButton && targetButton.closest(".gutter-line");
  assert(targetRow, "Expected the target gutter row to be virtualized.");
  assert(
    Math.abs(Number.parseFloat(targetRow.style.height || "0") - expectedPitch) <= 0.001,
    "Expected each gutter row to use the same fractional pitch as the textarea."
  );

  assert.strictEqual(typeof window.AbapViewerRuntime.api.jumpInputToCodeRange, "function", "Expected shared source navigation to remain available.");
  window.AbapViewerRuntime.api.jumpInputToCodeRange(targetLine, targetLine, null);
  await settleViewerUi(window);
  const expectedTop = ((targetLine - 1) * expectedPitch) - (540 * 0.28);
  assert(
    Math.abs(Number(els.inputText.scrollTop) - expectedTop) <= 1,
    "Expected Template/Output Code navigation to use the measured textarea pitch."
  );
  assert.strictEqual(
    String(els.inputText.value || "").slice(els.inputText.selectionStart, els.inputText.selectionEnd).trim(),
    lines[targetLine - 1],
    "Expected Japanese source selection to remain exact."
  );

  nativeScrollHeight = 145701;
  const resizedPitch = (nativeScrollHeight - paddingY) / lineCount;
  window.dispatchEvent(new window.Event("resize"));
  await settleViewerUi(window);
  assert(
    Math.abs(Number(state.inputGutterVirtual.lineHeightPx) - resizedPitch) <= 0.001,
    "Expected resize/zoom metric changes to update gutter pitch without editing the source."
  );

  dom.window.close();
}

async function assertVirtualGutterJumpSettlesInOneClick() {
  const itemCount = 700;
  const targetLine = 600;
  const source = Array.from({ length: itemCount }, (_, index) => `CLEAR gv_${index + 1}.`).join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  const runJumpAssertion = async ({ kind, container, tabButton, getItemHeight, selectedSelector }) => {
    tabButton.click();
    await settleViewerUi(window);
    const restoreLayout = installVirtualLayoutMock(
      window,
      container,
      kind,
      itemCount,
      getItemHeight,
      {
        scrollEventViaRaf: true,
        scrollConvergenceFactor: 1,
        visualScale: 1.25
      }
    );
    try {
      els.inputText.scrollTop = (targetLine - 1) * 18;
      els.inputText.dispatchEvent(new window.Event("scroll"));
      await settleViewerUi(window);
      const gutterButton = els.inputGutterContent.querySelector(`button[data-line="${targetLine}"]`);
      assert(gutterButton && !gutterButton.hidden, `Expected ${kind} gutter target for line ${targetLine}.`);

      gutterButton.click();
      await settleViewerUi(window, 10);
      const selected = container.querySelector(selectedSelector);
      assert(selected, `Expected ${kind} target to stay selected after virtual settling.`);
      const firstOffset = selected.getBoundingClientRect().top - container.getBoundingClientRect().top;
      assert(
        Math.abs(firstOffset - 10) <= 1,
        `Expected one ${kind} gutter click to settle at 10px, got ${firstOffset}.`
      );

      const firstScrollTop = Number(container.scrollTop) || 0;
      gutterButton.click();
      await settleViewerUi(window, 10);
      const secondOffset = selected.getBoundingClientRect().top - container.getBoundingClientRect().top;
      assert(Math.abs(secondOffset - 10) <= 1, `Expected repeated ${kind} click to remain aligned.`);
      assert(
        Math.abs((Number(container.scrollTop) || 0) - firstScrollTop) <= 1,
        `Expected repeated ${kind} click to be idempotent.`
      );
    } finally {
      restoreLayout();
    }
  };

  await runJumpAssertion({
    kind: "template",
    container: els.templatePreviewOutput,
    tabButton: els.rightTabTemplateBtn,
    getItemHeight: (index) => 70 + ((index % 3) * 65),
    selectedSelector: ".template-block.selected"
  });

  dom.window.close();
}

async function assertManualScrollCancelsPendingVirtualAlignment() {
  const itemCount = 700;
  const targetLine = 600;
  const source = Array.from({ length: itemCount }, (_, index) => `CLEAR gv_${index + 1}.`).join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  const runTakeoverAssertion = async ({ kind, container, tabButton, getItemHeight }) => {
    tabButton.click();
    await settleViewerUi(window);
    const restoreLayout = installVirtualLayoutMock(
      window,
      container,
      kind,
      itemCount,
      getItemHeight,
      { scrollEventViaRaf: true, visualScale: 1.25 }
    );
    try {
      els.inputText.scrollTop = (targetLine - 1) * 18;
      els.inputText.dispatchEvent(new window.Event("scroll"));
      await settleViewerUi(window);
      const gutterButton = els.inputGutterContent.querySelector(`button[data-line="${targetLine}"]`);
      assert(gutterButton && !gutterButton.hidden, `Expected ${kind} gutter target for manual takeover.`);

      const userIntentCases = [
        {
          name: "wheel",
          delta: 420,
          createEvent: () => new window.WheelEvent("wheel", { bubbles: true, cancelable: true, deltaY: 420 })
        },
        {
          name: "pointerdown",
          delta: -240,
          createEvent: () => new window.Event("pointerdown", { bubbles: true, cancelable: true })
        },
        {
          name: "touchstart",
          delta: 300,
          createEvent: () => new window.Event("touchstart", { bubbles: true, cancelable: true })
        },
        {
          name: "PageDown",
          delta: -180,
          createEvent: () => new window.KeyboardEvent("keydown", { bubbles: true, cancelable: true, key: "PageDown" })
        }
      ];

      for (const userIntent of userIntentCases) {
        gutterButton.click();
        const alignedTop = Number(container.scrollTop) || 0;
        const userTop = Math.max(0, alignedTop + userIntent.delta);
        container.dispatchEvent(userIntent.createEvent());
        container.scrollTop = userTop;
        container.dispatchEvent(new window.Event("scroll"));
        await settleViewerUi(window, 12);

        assert(
          Math.abs((Number(container.scrollTop) || 0) - userTop) <= 1,
          `Expected ${kind} ${userIntent.name} input to cancel stale gutter alignment; `
            + `requested ${userTop}, got ${container.scrollTop}.`
        );
      }
    } finally {
      restoreLayout();
    }
  };

  await runTakeoverAssertion({
    kind: "template",
    container: els.templatePreviewOutput,
    tabButton: els.rightTabTemplateBtn,
    getItemHeight: (index) => 90 + ((index % 3) * 22)
  });

  dom.window.close();
}

async function assertHeterogeneousVirtualRangesKeepViewportCovered() {
  const itemCount = 700;
  const targetLine = 600;
  const source = Array.from({ length: itemCount }, (_, index) => `CLEAR gv_${index + 1}.`).join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  const runCoverageAssertion = async ({ kind, container, tabButton, rootSelector, virtualState }) => {
    tabButton.click();
    await settleViewerUi(window);
    const getItemHeight = (index) => {
      if (index >= 330 && index <= 380) {
        return 1200 + ((index % 3) * 80);
      }
      if (index >= 585 && index <= 615) {
        return 130;
      }
      return 55 + ((index % 5) * 8);
    };
    const restoreLayout = installVirtualLayoutMock(
      window,
      container,
      kind,
      itemCount,
      getItemHeight,
      { scrollHeightMode: "virtual-dom", visualScale: 1.25 }
    );
    try {
      els.inputText.scrollTop = (targetLine - 1) * 18;
      els.inputText.dispatchEvent(new window.Event("scroll"));
      await settleViewerUi(window);
      const gutterButton = els.inputGutterContent.querySelector(`button[data-line="${targetLine}"]`);
      assert(gutterButton && !gutterButton.hidden, `Expected ${kind} gutter target before range coverage test.`);
      gutterButton.click();
      await settleViewerUi(window, 10);

      const estimateBeforeRangeChange = Number(virtualState.avgItemHeight) || 140;
      const requestedTop = 350 * estimateBeforeRangeChange;
      container.dispatchEvent(new window.WheelEvent("wheel", {
        bubbles: true,
        cancelable: true,
        deltaY: requestedTop - (Number(container.scrollTop) || 0)
      }));
      container.scrollTop = requestedTop;
      container.dispatchEvent(new window.Event("scroll"));
      await settleViewerUi(window, 8);

      const containerRect = container.getBoundingClientRect();
      const renderedRoots = Array.from(container.querySelectorAll(rootSelector));
      const coveringRoots = renderedRoots.filter((node) => {
        const rect = node.getBoundingClientRect();
        return rect.bottom > containerRect.top && rect.top < containerRect.bottom;
      });
      assert(
        coveringRoots.length > 0,
        `Expected ${kind} virtual range to cover the viewport after heterogeneous measurement; `
          + `scrollTop=${container.scrollTop}, start=${virtualState.start}, end=${virtualState.end}.`
      );

      const firstVisibleIndex = Number(coveringRoots[0].getAttribute("data-template-index"));
      container.dispatchEvent(new window.Event("scroll"));
      await settleViewerUi(window, 6);
      const nextVisible = Array.from(container.querySelectorAll(rootSelector)).find((node) => {
        const rect = node.getBoundingClientRect();
        return rect.bottom > containerRect.top && rect.top < containerRect.bottom;
      });
      assert(nextVisible, `Expected repeated ${kind} scroll processing not to leave a blank viewport.`);
      assert.strictEqual(
        Number(nextVisible.getAttribute("data-template-index")),
        firstVisibleIndex,
        `Expected repeated ${kind} scroll processing at the same offset not to oscillate ranges; `
          + `scrollTop=${container.scrollTop}, start=${virtualState.start}, end=${virtualState.end}, `
          + `first=${firstVisibleIndex}, next=${nextVisible.getAttribute("data-template-index")}.`
      );
    } finally {
      restoreLayout();
    }
  };

  await runCoverageAssertion({
    kind: "template",
    container: els.templatePreviewOutput,
    tabButton: els.rightTabTemplateBtn,
    rootSelector: ".template-block[data-template-index]",
    virtualState: state.templateVirtual
  });

  dom.window.close();
}

async function assertSplitterRefreshesActiveVirtualGeometry() {
  const source = Array.from({ length: 700 }, (_, index) => `CLEAR gv_${index + 1}.`).join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  const runAssertion = async ({ kind, tabButton, virtualState }) => {
    tabButton.click();
    await settleViewerUi(window);
    const epochBefore = Number(virtualState.geometryEpoch) || 0;
    window.AbapViewerRuntime.services.runtimeState.applyLayoutSplit((Number(state.layoutLeftPane) || 48) + 2, { save: false });
    await settleViewerUi(window, 6);
    assert(
      (Number(virtualState.geometryEpoch) || 0) > epochBefore,
      `Expected splitter width change to invalidate active ${kind} virtual geometry.`
    );
  };

  await runAssertion({
    kind: "template",
    tabButton: els.rightTabTemplateBtn,
    virtualState: state.templateVirtual
  });

  dom.window.close();
}

async function assertBlankViewportFallbackUsesLogicalAnchor() {
  const itemCount = 700;
  const source = Array.from({ length: itemCount }, (_, index) => `CLEAR gv_${index + 1}.`).join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;

  const runAssertion = async ({ kind, container, tabButton, rootSelector, captureAnchor }) => {
    tabButton.click();
    await settleViewerUi(window);
    const restoreLayout = installVirtualLayoutMock(
      window,
      container,
      kind,
      itemCount,
      (index) => 80 + ((index % 4) * 20)
    );
    try {
      container.scrollTop = 24000;
      const containerRect = container.getBoundingClientRect();
      const hasVisibleRoot = Array.from(container.querySelectorAll(rootSelector)).some((node) => {
        const rect = node.getBoundingClientRect();
        return rect.bottom > containerRect.top && rect.top < containerRect.bottom;
      });
      assert.strictEqual(hasVisibleRoot, false, `Expected ${kind} fallback precondition to start from a blank viewport.`);

      const anchor = captureAnchor();
      assert(anchor && anchor.kind === "logical", `Expected blank ${kind} viewport to capture a logical item anchor.`);
      assert(Number.isFinite(Number(anchor.itemIndex)), `Expected blank ${kind} logical anchor to retain an item index.`);
    } finally {
      restoreLayout();
    }
  };

  await runAssertion({
    kind: "template",
    container: els.templatePreviewOutput,
    tabButton: els.rightTabTemplateBtn,
    rootSelector: ".template-block[data-template-index]",
    captureAnchor: () => window.AbapViewerRuntime.services.template.captureTemplateViewportAnchor()
  });

  dom.window.close();
}

async function assertDescriptionSaveAndClearPreserveTemplateCellAnchor() {
  const clearCount = 700;
  const targetLine = 600;
  const source = [
    'DATA gv_shared TYPE string. "Shared value',
    ...Array.from({ length: clearCount }, () => "CLEAR gv_shared.")
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state } = window.AbapViewerRuntime;

  els.rightTabTemplateBtn.click();
  await settleViewerUi(window);
  const restoreLayout = installVirtualLayoutMock(
    window,
    els.templatePreviewOutput,
    "template",
    clearCount + 1,
    (index) => (index < 500 ? 72 : 126) + (Object.keys(state.descOverrides || {}).length ? 54 : 0),
    { visualScale: 1.25 }
  );

  try {
    // Calibrate near the top, where blocks are shorter than at the edit target.
    window.AbapViewerRuntime.api.renderTemplatePreview();
    await settleViewerUi(window);
    els.inputText.scrollTop = (targetLine - 1) * 18;
    els.inputText.dispatchEvent(new window.Event("scroll"));
    await settleViewerUi(window);
    const gutterButton = els.inputGutterContent.querySelector(`button[data-line="${targetLine}"]`);
    assert(gutterButton && !gutterButton.hidden, "Expected a deep Template gutter target for the anchor test.");
    gutterButton.click();
    await settleViewerUi(window, 10);

    const getSelectedCell = () => {
      const block = els.templatePreviewOutput.querySelector(".template-block.selected");
      return block && findTemplateCellByText(block, Object.keys(state.descOverrides || {}).length ? "Shared override" : "Shared value");
    };
    let cell = getSelectedCell();
    assert(cell, "Expected the selected deep Template block to expose the shared Description cell.");

    const container = els.templatePreviewOutput;
    const containerTop = container.getBoundingClientRect().top;
    const beforeSaveTop = container.scrollTop;
    const beforeSaveOffset = cell.getBoundingClientRect().top - containerTop;
    els.inputText.setSelectionRange(3, 11);
    els.inputText.scrollTop = 123;
    const sourceSelection = [els.inputText.selectionStart, els.inputText.selectionEnd];
    const sourceScrollTop = Number(els.inputText.scrollTop) || 0;

    let modal = await openTemplateCellDescriptionTab(window, cell);
    await saveTemplateCellDescription(window, modal, "Shared override");
    await settleViewerUi(window, 10);

    cell = getSelectedCell();
    assert(cell, "Expected the edited Template cell to be restored after Save.");
    const afterSaveOffset = cell.getBoundingClientRect().top - containerTop;
    const saveScrollChange = container.scrollTop - beforeSaveTop;
    assert(Math.abs(saveScrollChange) < container.clientHeight, `Description Save rebased the viewport by ${saveScrollChange}px.`);
    assert(
      Math.abs(afterSaveOffset - beforeSaveOffset) <= 1,
      `Expected Description Save to preserve the edited cell anchor, moved ${afterSaveOffset - beforeSaveOffset}px.`
    );
    assert.deepStrictEqual(
      [els.inputText.selectionStart, els.inputText.selectionEnd],
      sourceSelection,
      "Expected Description Save not to change the source selection."
    );
    assert.strictEqual(Number(els.inputText.scrollTop) || 0, sourceScrollTop, "Expected Description Save not to scroll source code.");
    assert(String(els.templatePreviewOutput.textContent || "").includes("Shared override"), "Expected Template to update after Description Save.");

    const beforeClearOffset = cell.getBoundingClientRect().top - containerTop;
    const beforeClearTop = container.scrollTop;
    modal = await openTemplateCellDescriptionTab(window, cell);
    await saveTemplateCellDescription(window, modal, "");
    await settleViewerUi(window, 10);

    cell = getSelectedCell();
    assert(cell, "Expected the cleared Template cell to be restored.");
    const afterClearOffset = cell.getBoundingClientRect().top - containerTop;
    const clearScrollChange = container.scrollTop - beforeClearTop;
    assert(Math.abs(clearScrollChange) < container.clientHeight, `Description Clear rebased the viewport by ${clearScrollChange}px.`);
    assert(
      Math.abs(afterClearOffset - beforeClearOffset) <= 1,
      `Expected Description Clear to preserve the edited cell anchor, moved ${afterClearOffset - beforeClearOffset}px.`
    );
    assert.deepStrictEqual(
      [els.inputText.selectionStart, els.inputText.selectionEnd],
      sourceSelection,
      "Expected Description Clear not to change the source selection."
    );
    assert.strictEqual(Number(els.inputText.scrollTop) || 0, sourceScrollTop, "Expected Description Clear not to scroll source code.");
    assert(String(els.templatePreviewOutput.textContent || "").includes("Shared value"), "Expected Template to restore code Description after Clear.");
  } finally {
    restoreLayout();
    dom.window.close();
  }
}

async function assertDeclarationPreviewUsesSharedPopupAcrossSourceAndData() {
  const source = [
    'DATA first TYPE string. DATA pd_zip TYPE string. "Postal code',
    "WRITE pd_zip."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els, state, services } = window.AbapViewerRuntime;
  const popup = window.document.getElementById("declarationPreview");
  assert(popup, "Expected the shared declaration preview element.");
  assert.strictEqual(popup.getAttribute("role"), "group");
  assert(popup.hidden, "Expected the declaration preview to start hidden.");

  const decl = state.data && state.data.decls
    ? state.data.decls.find((item) => String(item && item.name || "").toUpperCase() === "PD_ZIP")
    : null;
  assert(decl, "Expected the PD_ZIP declaration in the parsed Data model.");
  assert(services && services.uiNavigation, "Expected the shared UI navigation service.");
  assert.strictEqual(typeof services.uiNavigation.showDeclarationPreview, "function", "Expected the shared preview API.");

  els.inputText.focus();
  services.uiNavigation.showDeclarationPreview(
    { top: 12, right: 180, bottom: 32, left: 80, width: 100, height: 20 },
    decl,
    "PD_ZIP"
  );
  assert.strictEqual(popup.hidden, false, "Expected showDeclarationPreview to reveal the shared popup.");
  assert(String(popup.textContent || "").toUpperCase().includes("PD_ZIP"), "Expected the preview to include the technical ID.");
  assert(popup.contains(els.editDesc));
  assert.strictEqual(popup.querySelector(".preview-status").textContent, "Unedited");
  await settleViewerUi(window);
  assert.strictEqual(window.document.activeElement, els.inputText);
  assert.strictEqual(els.editDesc.type, "text");
  assert.strictEqual(els.editModal.hidden, false);
  assert(els.editDesc.value.includes("Postal code"));
  const beforeSave = JSON.stringify(state.descOverrides);
  let copied;
  Object.defineProperty(window.navigator, "clipboard", { value: { writeText: async text => { copied = text; } } });
  els.editDesc.focus();
  els.editDesc.value = "Unsaved draft";
  els.editDesc.dispatchEvent(new window.Event("input", { bubbles: true }));
  assert(!popup.hidden);
  popup.querySelector('[aria-label="Copy description"]').click();
  await Promise.resolve();
  assert.strictEqual(copied, "Unsaved draft");
  assert.strictEqual(JSON.stringify(state.descOverrides), beforeSave);
  els.editDesc.value = state.activeEdit.initialValue;
  els.editDesc.dispatchEvent(new window.KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
  assert.strictEqual(JSON.stringify(state.descOverrides), beforeSave, "Saving unchanged must not pin the comment.");
  assert(popup.hidden);
  services.descriptions.editDeclDesc(decl);
  assert(!popup.contains(els.editDesc), "The standalone editor must remain available.");
  els.editDesc.value = "Delivery zip";
  els.editDesc.dispatchEvent(new window.KeyboardEvent("keydown", { key: "Enter", isComposing: true, bubbles: true }));
  assert.strictEqual(els.editModal.hidden, false, "Enter during composition keeps the editor open.");
  els.editDesc.dispatchEvent(new window.KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
  assert.strictEqual(els.editModal.hidden, true);
  assert(els.templatePreviewOutput.textContent.includes("Delivery zip"));

  els.rightTabDescBtn.click();
  await settleViewerUi(window);
  const rowGroup = findDataDeclGroup(els, "GLOBAL");
  const row = findDataDeclRow(rowGroup, "PD_ZIP");
  assert(row, "Expected PD_ZIP in the Data technical-ID table.");
  const idLine = findDataDeclTechnicalIdLine(row);
  assert(idLine, "Expected a focusable/hoverable Data technical-ID line.");

  idLine.dispatchEvent(new window.MouseEvent("mouseenter", { bubbles: true, clientX: 100, clientY: 20 }));
  assert.strictEqual(popup.hidden, false, "Expected hovering the Data technical ID to open the same popup.");
  assert(String(popup.textContent || "").toUpperCase().includes("PD_ZIP"), "Expected Data hover to show PD_ZIP, not stale text.");
  assert.strictEqual(els.editDesc.value, "Delivery zip");
  assert(idLine.classList.contains("is-edited"));
  assert.strictEqual(popup.querySelector(".preview-status").textContent, "Edited");

  const overrideKey = services.descriptions.getDeclOverrideStorageKey(decl);
  state.descOverrides[overrideKey] = { text: "Legacy\r\n description", noNormalize: true };
  idLine.dispatchEvent(new window.MouseEvent("mouseenter"));
  assert.strictEqual(els.editDesc.value, "Legacy description");
  els.editSaveBtn.click();
  assert.strictEqual(state.descOverrides[overrideKey].text, "Legacy\r\n description");

  const currentRow = findDataDeclRow(findDataDeclGroup(els, "GLOBAL"), "PD_ZIP");
  const currentIdLine = findDataDeclTechnicalIdLine(currentRow);
  currentIdLine.dispatchEvent(new window.MouseEvent("mouseenter"));
  const currentSnippet = popup.querySelector(".preview-snippet");
  currentSnippet.dispatchEvent(new window.Event("pointerdown", { bubbles: true }));
  currentSnippet.dispatchEvent(new window.Event("scroll"));
  assert.strictEqual(popup.hidden, false, "Scrolling or dragging inside the snippet keeps the preview open.");
  currentIdLine.dispatchEvent(new window.FocusEvent("blur", { bubbles: true }));
  assert(popup.hidden, "Expected leaving the Data technical ID to hide the preview.");

  services.uiNavigation.showDeclarationPreview(
    { top: 40, right: 220, bottom: 60, left: 90, width: 130, height: 20 },
    decl,
    "stale label"
  );
  assert.strictEqual(popup.hidden, false, "Expected the preview to reopen for stale-text reset coverage.");
  window.document.dispatchEvent(new window.KeyboardEvent("keydown", { key: "Escape", bubbles: true }));
  assert(popup.hidden, "Expected Escape to hide the declaration preview.");

  els.inputText.value = [
    "DATA first TYPE string. DATA second TYPE string.",
    "WRITE second."
  ].join("\n");
  els.parseBtn.click();
  await settleViewerUi(window, 8);
  assert(popup.hidden, "Expected switching source and rendering to clear stale preview text.");

  const switchedGroup = findDataDeclGroup(els, "GLOBAL");
  const firstRow = findDataDeclRow(switchedGroup, "FIRST");
  const secondRow = findDataDeclRow(switchedGroup, "SECOND");
  assert(firstRow && secondRow, "Expected both same-line declarations after switching source.");
  const firstIdLine = findDataDeclTechnicalIdLine(firstRow);
  const secondIdLine = findDataDeclTechnicalIdLine(secondRow);
  firstIdLine.dispatchEvent(new window.MouseEvent("mouseenter", { bubbles: true }));
  assert(String(popup.textContent || "").toUpperCase().includes("FIRST"), "Expected same-line FIRST hover to identify FIRST.");
  secondIdLine.dispatchEvent(new window.MouseEvent("mouseenter", { bubbles: true }));
  assert(String(popup.textContent || "").toUpperCase().includes("SECOND"), "Expected same-line SECOND hover to replace FIRST, not append stale text.");

  dom.window.close();
}

async function assertSourceHoverFollowsSelectedPerformSource() {
  const source = [
    "DATA: BEGIN OF ls_order, zip TYPE string, END OF ls_order.",
    "DATA: BEGIN OF ls_customer, city TYPE string, zip TYPE string, END OF ls_customer.",
    "PERFORM: show USING ls_order-zip, show USING ls_customer-zip.",
    "FORM show USING pd_zip TYPE string.",
    "  WRITE pd_zip.",
    "ENDFORM.",
    "DATA zip TYPE string.",
    "IF ls_order-zip = zip.", "ENDIF."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;
  const popup = window.document.getElementById("declarationPreview");
  const input = els.inputText;

  Object.defineProperty(window.HTMLCanvasElement.prototype, "getContext", {
    configurable: true,
    value: () => ({ measureText: () => ({ width: 7.8 }) })
  });
  Object.defineProperty(input, "getBoundingClientRect", {
    configurable: true,
    value: () => ({ left: 0, top: 0, right: 1000, bottom: 500, width: 1000, height: 500 })
  });
  Object.defineProperty(input, "scrollWidth", { configurable: true, value: 2000 });
  Object.defineProperty(input, "scrollHeight", { configurable: true, value: 1000 });

  els.rightTabDescBtn.click();
  await settleViewerUi(window);
  const sourceSelect = els.declDescTable.querySelector("select.data-perform-source-select");
  assert(sourceSelect && sourceSelect.options.length === 2, "Expected both caller sources in the FORM source selector.");

  const hoverToken = (line, column) => {
    input.dispatchEvent(new window.MouseEvent("pointermove", {
      bubbles: true,
      clientX: 10 + ((column - 1) * 7.8) + 1,
      clientY: 10 + ((line - 1) * 18) + 1
    }));
  };

  sourceSelect.value = sourceSelect.options[0].value;
  sourceSelect.dispatchEvent(new window.Event("change", { bubbles: true }));
  await settleViewerUi(window);
  hoverToken(5, 9);
  await settleViewerUi(window);
  assert.strictEqual(popup.hidden, false, "Expected physical source hover to show the declaration preview.");
  assert.strictEqual(
    popup.querySelector("strong")?.textContent,
    "pd_zip ← ls_order-zip",
    "Expected the first caller trace in the preview heading."
  );
  assert(
    popup.querySelector("mark")?.textContent.trim() === "zip TYPE string",
    "Expected the first same-line field range, not the neighboring ls_customer field."
  );

  sourceSelect.value = sourceSelect.options[1].value;
  sourceSelect.dispatchEvent(new window.Event("change", { bubbles: true }));
  await settleViewerUi(window);
  hoverToken(5, 9);
  await settleViewerUi(window);
  assert.strictEqual(
    popup.querySelector("strong")?.textContent,
    "pd_zip ← ls_customer-zip",
    "Expected repeating the same physical hover after source switch to update the caller trace."
  );
  assert(
    popup.querySelector("mark")?.textContent.trim() === "zip TYPE string",
    "Expected the second same-line field range after source switch."
  );

  const highlightedCode = popup.querySelector("mark").closest("code");
  assert.strictEqual(highlightedCode.previousElementSibling.textContent, "2");
  assert.strictEqual(highlightedCode.textContent, source.split("\n")[1]);
  assert(popup.contains(els.editDesc));
  assert.strictEqual(els.editModal.hidden, false);
  assert.match(els.editLabel.textContent, /ls_customer-zip/i);
  const { state } = window.AbapViewerRuntime;
  const selectedKey = state.activeEdit.key;
  input.dispatchEvent(new window.Event("pointerleave"));
  popup.dispatchEvent(new window.Event("pointerenter"));
  els.editDesc.focus();
  els.editDesc.value = "Customer postal code";
  hoverToken(5, 1);
  assert(!popup.hidden, "Moving over blank code must not dismiss a focused draft.");
  input.dispatchEvent(new window.Event("scroll"));
  window.dispatchEvent(new window.Event("resize"));
  assert.strictEqual(els.editDesc.value, "Customer postal code", "Scrolling and resizing must preserve the draft.");
  popup.focus();
  assert.strictEqual(window.document.activeElement, popup, "The preview can retain focus outside the editor controls.");
  els.editSaveBtn.focus();
  els.editSaveBtn.click();
  assert.strictEqual(state.descOverrides[selectedKey], "Customer postal code");
  hoverToken(5, 9);
  assert.strictEqual(els.editDesc.value, "Customer postal code");
  assert.strictEqual(popup.querySelector(".preview-status").textContent, "Edited");
  const switchedSelect = els.declDescTable.querySelector("select.data-perform-source-select");
  switchedSelect.value = switchedSelect.options[0].value;
  switchedSelect.dispatchEvent(new window.Event("change", { bubbles: true }));
  hoverToken(5, 9);
  assert(!els.editDesc.value.includes("Customer postal code"));
  assert.strictEqual(popup.querySelector(".preview-status").textContent, "Unedited");
  window.document.dispatchEvent(new window.KeyboardEvent("keydown", { key: "Escape" }));
  hoverToken(5, 10);
  assert(popup.hidden, "Escape dismisses the preview until the pointer leaves the token.");
  hoverToken(8, 19);
  hoverToken(5, 9);
  assert.strictEqual(popup.querySelector("strong").textContent, "zip", "Keep the current target while crossing another token.");
  popup.dispatchEvent(new window.Event("pointerenter"));
  await new Promise(resolve => window.setTimeout(resolve, 210));
  assert.strictEqual(popup.querySelector("strong").textContent, "zip");
  input.dispatchEvent(new window.Event("pointerleave"));
  hoverToken(5, 9);
  await new Promise(resolve => window.setTimeout(resolve, 210));
  assert.match(popup.querySelector("strong").textContent, /ls_order-zip/i);
  input.dispatchEvent(new window.Event("scroll"));
  hoverToken(8, 19);
  assert.strictEqual(popup.querySelector("strong").textContent, "zip");
  input.value = source.replace("WRITE pd_zip.", "WRITE stale.");
  input.dispatchEvent(new window.Event("input", { bubbles: true }));
  assert(popup.hidden, "Expected editing the textarea before Render to clear stale source preview text.");

  dom.window.close();
}

async function assertPreviewUnderlinesTrackFreeSourceSwitchAndScroll() {
  const source = [
    "DATA first TYPE string. DATA second TYPE string.",
    "PERFORM: show USING first, show USING second.",
    "FORM show USING pd_value TYPE string.",
    "  FREE:",
    "    pd_value,",
    "    first,",
    "    second.",
    "  WRITE pd_value.",
    "ENDFORM."
  ].join("\n");
  const dom = await renderFixture(source);
  const { window } = dom;
  const { els } = window.AbapViewerRuntime;
  const input = els.inputText;
  const popup = window.document.getElementById("declarationPreview");

  Object.defineProperty(window.HTMLCanvasElement.prototype, "getContext", {
    configurable: true,
    value: () => ({ measureText: () => ({ width: 7.8 }) })
  });
  Object.defineProperty(input, "getBoundingClientRect", {
    configurable: true,
    value: () => ({ left: 0, top: 0, right: 1000, bottom: 180, width: 1000, height: 180 })
  });
  Object.defineProperty(input, "scrollWidth", { configurable: true, value: 2000 });
  Object.defineProperty(input, "scrollHeight", { configurable: true, value: 1000 });
  Object.defineProperty(input, "clientHeight", { configurable: true, value: 180 });
  Object.defineProperty(input, "clientWidth", { configurable: true, value: 1000 });
  window.AbapViewerRuntime.services.sourceUnderlines.refresh();

  await settleViewerUi(window, 4);
  const overlay = window.document.querySelector(".source-token-underlines");
  assert(overlay, "Expected the source underline overlay beside the ABAP textarea.");
  const initialUnderlines = [...overlay.querySelectorAll(".source-token-underline")];
  assert(initialUnderlines.length > 0, "Expected every previewable source token to receive a dashed underline.");
  assert(!overlay.querySelector(".is-edited"));
  const { services } = window.AbapViewerRuntime;
  const first = window.AbapViewerRuntime.state.data.decls.find(d => d.name.toLowerCase() === "first");
  services.uiNavigation.showDeclarationPreview({ top: 0, left: 0, bottom: 18 }, first);
  els.editDesc.value = "First saved";
  els.editSaveBtn.click();
  await settleViewerUi(window, 4);
  assert(overlay.querySelectorAll(".is-edited").length >= 2, "Mark the declaration and references.");
  services.uiNavigation.showDeclarationPreview({ top: 0, left: 0, bottom: 18 }, first);
  els.editClearBtn.click();
  await settleViewerUi(window, 4);
  assert(!overlay.querySelector(".is-edited"));
  const targetInitial = initialUnderlines.find((element) => Number.parseFloat(element.style.top || "NaN") > 40);
  const targetTop = Number.parseFloat(targetInitial?.style.top || "NaN");
  assert(Number.isFinite(targetTop), "Expected a multiline FREE token to have a numeric top offset.");

  input.scrollTop = 36;
  input.dispatchEvent(new window.Event("scroll"));
  await settleViewerUi(window, 4);
  const scrolledUnderlines = [...overlay.querySelectorAll(".source-token-underline")];
  assert(scrolledUnderlines.length > 0, "Expected visible source underlines to remain after scrolling.");
  const scrolledTargetTop = Number.parseFloat(scrolledUnderlines
    .map((element) => element.style.top)
    .find((top) => Math.abs(Number.parseFloat(top) - (targetTop - 36)) <= 1) || "NaN");
  assert(Number.isFinite(scrolledTargetTop), "Expected the same multiline FREE token underline to move with the textarea scroll offset.");

  // A zoom change can alter native line spacing while CSS still reports 18px.
  Object.defineProperty(input, "clientHeight", { configurable: true, value: 120 });
  Object.defineProperty(input, "scrollHeight", { configurable: true, value: 179 });
  window.AbapViewerRuntime.services.sourceUnderlines.refresh();
  await settleViewerUi(window, 4);
  const lastTop = Number.parseFloat(overlay.lastElementChild.style.top);
  const lineEightBottom = 10 + 8 * ((179 - 20) / 9) - input.scrollTop;
  assert(Math.abs(lastTop - (lineEightBottom - 2)) < 0.01,
    "The WRITE underline must follow native textarea spacing after zoom.");

  els.rightTabDescBtn.click();
  await settleViewerUi(window, 4);
  const group = findDataDeclGroup(els, "GLOBAL");
  const firstRow = findDataDeclRow(group, "FIRST");
  assert(firstRow, "Expected FIRST in the Data declaration table.");
  const firstIdLine = findDataDeclTechnicalIdLine(firstRow);
  assert(firstIdLine.classList.contains("decl-preview-term"), "Expected previewable Data IDs to use the shared cue selector.");
  firstIdLine.dispatchEvent(new window.MouseEvent("mouseenter", { bubbles: true }));
  assert.strictEqual(popup.hidden, false, "Expected a Data underline candidate to open the declaration popup.");

  const sourceSelect = els.declDescTable.querySelector("select.data-perform-source-select");
  assert(sourceSelect && sourceSelect.options.length === 2, "Expected both FORM callers in the Data source selector.");
  sourceSelect.value = sourceSelect.options[1].value;
  sourceSelect.dispatchEvent(new window.Event("change", { bubbles: true }));
  await settleViewerUi(window, 6);
  assert.strictEqual(popup.hidden, true, "Expected source switching to clear the stale popup.");

  input.value = source.replace("WRITE pd_value.", "WRITE stale.");
  input.dispatchEvent(new window.Event("input", { bubbles: true }));
  await settleViewerUi(window, 4);
  assert.strictEqual(window.document.body.classList.contains("has-parsed-abap"), false, "Expected stale input to disable parsed-source cues.");
  assert.strictEqual(overlay.querySelectorAll(".source-token-underline").length, 0, "Expected stale input to clear source underlines.");
  assert.strictEqual(popup.hidden, true, "Expected stale input to keep the declaration popup hidden.");

  dom.window.close();
}

defineFocusedTest(test, "viewer scroll navigation contracts", ["scroll-navigation"], async (t) => {
assertViewerFixtureDirectoriesStayInSync();

  await t.test("input pitch and code navigation use native textarea metrics", async () => {
    await assertInputPitchAndCodeNavigationUseNativeTextareaMetrics();
  });

  await t.test("virtual gutter jump settles in one click", async () => {
    await assertVirtualGutterJumpSettlesInOneClick();
  });

  await t.test("manual scroll cancels pending virtual alignment", async () => {
    await assertManualScrollCancelsPendingVirtualAlignment();
  });

  await t.test("heterogeneous virtual ranges keep viewport covered", async () => {
    await assertHeterogeneousVirtualRangesKeepViewportCovered();
  });

  await t.test("splitter refreshes active virtual geometry", async () => {
    await assertSplitterRefreshesActiveVirtualGeometry();
  });

  await t.test("blank viewport fallback uses logical anchor", async () => {
    await assertBlankViewportFallbackUsesLogicalAnchor();
  });

  await t.test("description save and clear preserve template cell anchor", async () => {
    await assertDescriptionSaveAndClearPreserveTemplateCellAnchor();
  });

  await t.test("declaration preview shares display and editing across source and Data", async () => {
    await assertDeclarationPreviewUsesSharedPopupAcrossSourceAndData();
  });
  await t.test("source hover follows the selected caller and same-line range", async () => {
    await assertSourceHoverFollowsSelectedPerformSource();
  });
  await t.test("preview underlines track FREE, source switching, stale input, and scroll", async () => {
    await assertPreviewUnderlinesTrackFreeSourceSwitchAndScroll();
  });
});

if (getRequestedFocus() === "scroll-manual-takeover") {
  defineFocusedTest(test, "viewer scroll manual takeover contract", ["scroll-manual-takeover"], async (t) => {
    assertViewerFixtureDirectoriesStayInSync();

    await t.test("manual scroll cancels pending virtual alignment", async () => {
      await assertManualScrollCancelsPendingVirtualAlignment();
    });
  });
}

if (getRequestedFocus() === "scroll-range-coverage") {
  defineFocusedTest(test, "viewer scroll range coverage contract", ["scroll-range-coverage"], async (t) => {
    assertViewerFixtureDirectoriesStayInSync();

    await t.test("heterogeneous virtual ranges keep viewport covered", async () => {
      await assertHeterogeneousVirtualRangesKeepViewportCovered();
    });
  });
}

if (getRequestedFocus() === "scroll-geometry") {
  defineFocusedTest(test, "viewer scroll geometry contracts", ["scroll-geometry"], async (t) => {
    assertViewerFixtureDirectoriesStayInSync();

    await t.test("splitter refreshes active virtual geometry", async () => {
      await assertSplitterRefreshesActiveVirtualGeometry();
    });

    await t.test("blank viewport fallback uses logical anchor", async () => {
      await assertBlankViewportFallbackUsesLogicalAnchor();
    });
  });
}

if (getRequestedFocus() === "declaration-preview-hover") {
  defineFocusedTest(test, "declaration preview hover contract", ["declaration-preview-hover"], async (t) => {
    assertViewerFixtureDirectoriesStayInSync();

    await t.test("declaration preview shares display and editing across source and Data", async () => {
      await assertDeclarationPreviewUsesSharedPopupAcrossSourceAndData();
    });
    await t.test("source hover follows the selected caller and same-line range", async () => {
      await assertSourceHoverFollowsSelectedPerformSource();
    });
    await t.test("preview underlines track FREE, source switching, stale input, and scroll", async () => {
      await assertPreviewUnderlinesTrackFreeSourceSwitchAndScroll();
    });
  });
}
