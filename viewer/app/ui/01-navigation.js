"use strict";
(function registerUiNavigationService(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before uiNavigation loads.");
  }
  const state = runtime.state;
  const els = runtime.els;
  const constants = runtime.constants || {};
  const { DEFAULT_SETTINGS } = constants;
  const setError = runtime.requireServiceMethod("runtimeState", "setError");
  const normalizeSettings = runtime.requireServiceMethod("runtimeState", "normalizeSettings");
  const saveSettings = runtime.requireServiceMethod("runtimeState", "saveSettings");
  const parseNameTemplatesText = runtime.requireServiceMethod("runtimeState", "parseNameTemplatesText");
  const renderSettingsModalUi = runtime.requireServiceMethod("runtimeState", "renderSettingsModalUi");
  const computeLineOffsets = runtime.requireServiceMethod("output", "computeLineOffsets");
  const countInputLines = runtime.requireServiceMethod("output", "countInputLines");
  const refreshInputGutterTargets = runtime.requireServiceMethod("output", "refreshInputGutterTargets");
  const measureInputLineMetrics = runtime.requireServiceMethod("output", "measureInputLineMetrics");
  const syncInputGutterScroll = runtime.requireServiceMethod("output", "syncInputGutterScroll");
  const renderDeclDescPanelUi = runtime.requireServiceMethod("descriptions", "renderDeclDescPanelUi");
  const renderTemplatePreview = runtime.requireServiceMethod("template", "renderTemplatePreview");
  const start = runtime.requireServiceMethod("bootstrap", "start");

  const preview = document.getElementById("declarationPreview");
  const collisionWarning = document.getElementById("declCollisionWarning");
  let previewTimer = null;
  function cancelPreviewChange() {
    if (previewTimer !== null) {
      global.clearTimeout(previewTimer);
      previewTimer = null;
    }
  }

  function hideDeclarationPreview() {
    cancelPreviewChange();
    if (preview.contains(els.editModal)) runtime.services.descriptions.closeEditModal();
    preview.hidden = true;
  }

  function isPreviewEngaged() {
    return !collisionWarning.hidden || (!preview.hidden && preview.contains(document.activeElement));
  }

  function schedulePreviewChange(change) {
    cancelPreviewChange();
    previewTimer = global.setTimeout(() => {
      previewTimer = null;
      if (!isPreviewEngaged()) change();
    }, 180);
  }

  function scheduleHideDeclarationPreview() {
    schedulePreviewChange(hideDeclarationPreview);
  }

  function refreshDeclarationCues() {
    document.body.classList.toggle("has-parsed-abap", Boolean(state.parsedAbapSource)
      && state.parsedAbapSource === els.inputText.value);
    runtime.services.sourceUnderlines.refresh();
  }

  function showDeclarationPreview(anchor, decl, label, context = decl) {
    cancelPreviewChange();
    if (isPreviewEngaged()) return;
    if (!els.editModal.hidden && !preview.contains(els.editModal)) return;
    hideDeclarationPreview();
    const source = state.parsedAbapSource;
    const line = runtime.services.descriptions.getDataCatalogJumpLine(decl);
    const offsets = state.inputLineOffsets;
    if (!source || source !== els.inputText.value || !line || line > offsets.length) {
      return;
    }
    const heading = document.createElement("strong");
    heading.textContent = label || decl.name;
    const snippet = document.createElement("div");
    snippet.className = "preview-snippet";
    const listing = document.createElement("div");
    listing.className = "preview-listing";
    snippet.append(listing);
    snippet.style.setProperty("--gutter-width", (String(Math.min(offsets.length, line + 2)).length + 2) + "ch");
    const range = decl.synthetic ? decl.structSourceRange : decl.sourceRange;
    for (let n = Math.max(1, line - 2); n <= Math.min(offsets.length, line + 2); n++) {
      const text = source.slice(offsets[n - 1], n < offsets.length ? offsets[n] - 1 : source.length);
      const row = document.createElement("div");
      const number = document.createElement("span");
      number.className = "preview-line-number";
      number.textContent = n;
      const code = document.createElement("code");
      row.append(number, code);
      if (n === line) {
        const segment = !range && Number.isInteger(decl.segmentIndex)
          ? getSegmentRangeForLine(text, decl.segmentIndex) : null;
        const start = range?.lineStart === n ? range.columnStart - 1 : (segment?.start ?? 0);
        const end = range?.lineEnd === n ? range.columnEnd - 1 : (segment?.end ?? text.length);
        const mark = document.createElement("mark");
        mark.textContent = text.slice(start, end);
        code.append(text.slice(0, start), mark, text.slice(end));
      } else {
        code.textContent = text;
      }
      listing.append(row);
    }
    const descriptions = runtime.services.descriptions;
    preview.replaceChildren(heading);
    if (descriptions.getDeclOverrideStorageKey(decl)) {
      const status = document.createElement("span");
      const edited = descriptions.hasDeclDescriptionOverride(decl);
      status.className = "preview-status";
      status.classList.toggle("is-edited", edited);
      status.textContent = edited ? "Edited" : "Unedited";
      preview.append(status, els.editModal);
      descriptions.editDeclDesc(decl, context);
    } else {
      const description = document.createElement("p");
      description.className = "preview-description";
      description.textContent = descriptions.getEffectiveDeclDesc(decl) || "No description";
      preview.append(description);
    }
    preview.append(snippet);
    preview.hidden = false;
    const highlighted = snippet.querySelector("mark");
    if (highlighted && highlighted.getBoundingClientRect().right > snippet.getBoundingClientRect().right) {
      snippet.scrollLeft = highlighted.getBoundingClientRect().left - snippet.querySelector("code").getBoundingClientRect().left;
    }
    const { width, height } = preview.getBoundingClientRect();
    preview.style.left = Math.max(4, Math.min(anchor.left, global.innerWidth - width - 4)) + "px";
    const below = anchor.bottom;
    preview.style.top = Math.max(4, below + height <= global.innerHeight ? below : anchor.top - height) + "px";
  }

  document.addEventListener("keydown", event => {
    if (event.key === "Escape") hideDeclarationPreview();
  });
  for (const type of ["pointerdown", "input", "scroll"]) {
    document.addEventListener(type, event => {
      if (type === "scroll" && isPreviewEngaged()) return;
      if (collisionWarning.hidden && !preview.contains(event.target)) hideDeclarationPreview();
    }, true);
  }
  preview.addEventListener("pointerenter", cancelPreviewChange);
  preview.addEventListener("mouseenter", cancelPreviewChange);
  preview.addEventListener("pointerleave", scheduleHideDeclarationPreview);
  preview.addEventListener("mouseleave", scheduleHideDeclarationPreview);
  preview.addEventListener("focusin", cancelPreviewChange);
  preview.addEventListener("focusout", (event) => {
    if (!preview.contains(event.relatedTarget)) scheduleHideDeclarationPreview();
  });
  els.inputText.addEventListener("input", refreshDeclarationCues);
  global.addEventListener("resize", () => {
    if (preview.hidden) return;
    if (!isPreviewEngaged()) return hideDeclarationPreview();
    const rect = preview.getBoundingClientRect();
    preview.style.left = Math.max(4, Math.min(rect.left, global.innerWidth - rect.width - 4)) + "px";
    preview.style.top = Math.max(4, Math.min(rect.top, global.innerHeight - rect.height - 4)) + "px";
  });

  function renderActiveRightPanel(options) {
    hideDeclarationPreview();
    refreshDeclarationCues();
    if (state.rightTab === "descriptions") {
      renderDeclDescPanelUi();
      return;
    }
    if (typeof renderTemplatePreview === "function") {
      renderTemplatePreview(options);
    }
  }

  function refreshRightPanelAfterStateChange(options) {
    state.templatePreviewCache = null;
    renderActiveRightPanel(options);
  }



  function setRightTab(nextTab) {
    hideDeclarationPreview();
    const tab = nextTab === "descriptions" ? "descriptions" : "template";
    state.rightTab = tab;

    const showDescriptions = tab === "descriptions";
    const showTemplate = tab === "template";
    if (els.templatePreviewPanel) {
      els.templatePreviewPanel.hidden = !showTemplate;
    }
    if (els.declDescPanel) {
      els.declDescPanel.hidden = !showDescriptions;
    }

    if (els.rightPanelTitle) {
      els.rightPanelTitle.textContent = showDescriptions
        ? "Data"
        : "Template Preview";
    }
    if (els.rightTabTemplateBtn) {
      els.rightTabTemplateBtn.classList.toggle("active", showTemplate);
      els.rightTabTemplateBtn.setAttribute("aria-selected", String(showTemplate));
    }
    if (els.rightTabDescBtn) {
      els.rightTabDescBtn.classList.toggle("active", showDescriptions);
      els.rightTabDescBtn.setAttribute("aria-selected", String(showDescriptions));
    }
    if (els.declDescJsonBtn) {
      els.declDescJsonBtn.hidden = !showDescriptions;
    }

    if (showDescriptions) {
      renderDeclDescPanelUi();
      setTimeout(() => {
        if (els.declDescSearch) {
          els.declDescSearch.focus();
        }
      }, 0);
    } else if (showTemplate) {
      renderTemplatePreview();
    }

    refreshInputGutterTargets();
  }



  function applySettingsFromModal() {
    if (!els.settingsModal) {
      return;
    }

    const next = {
      ...state.settings,
      normalizeDeclDesc: Boolean(els.settingsNormalizeDesc && els.settingsNormalizeDesc.checked),
      structDescTemplate: (els.settingsStructTemplate && els.settingsStructTemplate.value)
        ? String(els.settingsStructTemplate.value || "")
        : DEFAULT_SETTINGS.structDescTemplate
    };

    const editor = els.settingsNameTemplates;
    if (editor && editor.value !== editor.defaultValue) {
      const { error } = parseNameTemplatesText(editor.value);
      if (error) {
        els.settingsNameTemplatesError.textContent = error;
        editor.setAttribute("aria-invalid", "true");
        editor.focus();
        return false;
      }
      next.nameTemplatesText = editor.value;
    }

    const normalized = normalizeSettings(next);
    if (!saveSettings(normalized)) {
      if (els.settingsNameTemplatesError) {
        els.settingsNameTemplatesError.textContent = "Could not save description settings in browser storage.";
      }
      return false;
    }
    if (els.settingsNameTemplatesError) {
      els.settingsNameTemplatesError.textContent = "";
    }
    if (els.settingsNameTemplates) {
      els.settingsNameTemplates.removeAttribute("aria-invalid");
    }
    state.settings = normalized;
    refreshRightPanelAfterStateChange();
    return true;
  }



  function resetSettingsToDefault() {
    const next = normalizeSettings({
      ...DEFAULT_SETTINGS,
      declFilterTypes: state.settings?.declFilterTypes
    });
    if (!saveSettings(next)) {
      if (els.settingsNameTemplatesError) {
        els.settingsNameTemplatesError.textContent = "Could not save description settings in browser storage.";
      }
      return false;
    }
    state.settings = next;
    renderSettingsModalUi();
    refreshRightPanelAfterStateChange();
    return true;
  }



  function focusInputWithoutPageScroll() {
    if (!els.inputText) {
      return;
    }
    try {
      els.inputText.focus({ preventScroll: true });
    } catch {
      els.inputText.focus();
    }
  }



  function navigateInputRange(options) {
    if (!els.inputText) {
      return { line: 1, total: 1 };
    }
    const opts = options && typeof options === "object" ? options : {};
    const totalLines = getCurrentInputLineCount();
    const start = Math.max(1, Math.min(totalLines, Math.floor(Number(opts.lineStart) || 1)));
    const end = Math.max(start, Math.min(totalLines, Math.floor(Number(opts.lineEnd) || start)));
    const hasSegmentIndex = opts.segmentIndex !== null
      && opts.segmentIndex !== undefined
      && String(opts.segmentIndex).trim() !== "";
    const segmentIndex = hasSegmentIndex && Number.isFinite(Number(opts.segmentIndex))
      ? Math.max(0, Math.floor(Number(opts.segmentIndex)))
      : null;
    const anchorRatio = Math.max(0, Math.min(0.9, Number(opts.anchorRatio) || 0));
    const text = String(els.inputText.value || "");
    const offsets = typeof computeLineOffsets === "function" ? computeLineOffsets(text) : [0];
    state.inputLineOffsets = offsets;

    let selectionStart = Number(offsets[start - 1]) || 0;
    let selectionEnd = Number(offsets[end]) || text.length;
    const range = opts.sourceRange;
    if (range && range.lineStart === start && Number.isInteger(range.columnStart)
      && Number.isInteger(range.columnEnd) && range.lineEnd >= start && range.lineEnd <= totalLines) {
      selectionStart += range.columnStart - 1;
      selectionEnd = offsets[range.lineEnd - 1] + range.columnEnd - 1;
    } else if (segmentIndex !== null) {
      const lineEndOffset = Number(offsets[start]) || text.length;
      const lineText = text.slice(selectionStart, lineEndOffset);
      const segmentRange = getSegmentRangeForLine(lineText, segmentIndex);
      if (segmentRange) {
        selectionStart += segmentRange.start;
        selectionEnd = (Number(offsets[start - 1]) || 0) + segmentRange.end;
      } else {
        selectionEnd = Math.max(selectionStart, lineEndOffset > selectionStart ? lineEndOffset - 1 : selectionStart);
      }
    }

    focusInputWithoutPageScroll();
    els.inputText.setSelectionRange(selectionStart, Math.max(selectionStart, selectionEnd));

    const applyScroll = () => {
      const metrics = typeof measureInputLineMetrics === "function"
        ? measureInputLineMetrics()
        : { effectivePitch: 18 };
      const pitch = Math.max(12, Number(metrics && metrics.effectivePitch) || 18);
      const viewportHeight = Math.max(0, Number(els.inputText.clientHeight) || 0);
      const maxTop = Math.max(0, (Number(els.inputText.scrollHeight) || 0) - viewportHeight);
      const targetTop = ((start - 1) * pitch) - (viewportHeight * anchorRatio);
      els.inputText.scrollTop = Math.max(0, Math.min(maxTop, targetTop));
      if (typeof syncInputGutterScroll === "function") {
        syncInputGutterScroll();
      }
    };

    applyScroll();
    requestAnimationFrame(applyScroll);
    return { line: start, total: totalLines };
  }



  function jumpInputToCodeRange(lineStart, lineEnd, segmentIndex, sourceRange) {
    return navigateInputRange({
      lineStart,
      lineEnd,
      segmentIndex,
      sourceRange,
      anchorRatio: 0.28
    });
  }



  function getInputGotoControls() {
    return {
      input: document.getElementById("inputGotoLine"),
      button: document.getElementById("inputGotoLineBtn")
    };
  }



  function getCurrentInputLineCount() {
    if (Number.isFinite(state.inputLineCount) && state.inputLineCount > 0) {
      return Math.max(1, Number(state.inputLineCount));
    }
    if (typeof countInputLines === "function") {
      return Math.max(1, Number(countInputLines((els.inputText && els.inputText.value) || "")) || 1);
    }
    const text = String((els.inputText && els.inputText.value) || "");
    return Math.max(1, text.split(/\r\n|\r|\n/).length);
  }



  function getInputLineText(lineNumber) {
    if (!els.inputText) {
      return "";
    }

    const lines = String(els.inputText.value || "").split(/\r\n|\r|\n/);
    const lineIndex = Math.max(0, Math.min(lines.length - 1, Math.floor(Math.max(1, Number(lineNumber) || 1)) - 1));
    return String(lines[lineIndex] || "");
  }



  function getSegmentRangesForLineText(lineText) {
    const source = String(lineText || "");
    const parser = window.AbapParser;
    return parser.splitStatements(parser.lexAbapSource(source).tokens, source)
      .map(span => ({ start: span.offsetStart, end: span.offsetEnd, text: span.raw }));
  }



  function getSegmentRangeForLine(lineText, segmentIndex) {
    const targetIndex = Math.max(0, Number(segmentIndex) || 0);
    return getSegmentRangesForLineText(lineText)[targetIndex] || null;
  }



  function findDeclSegmentIndex(decl) {
    if (!decl || typeof decl !== "object") {
      return null;
    }

    const declaredSegmentIndex = Number.isFinite(Number(decl.segmentIndex))
      ? Math.max(0, Math.floor(Number(decl.segmentIndex)))
      : null;
    if (declaredSegmentIndex !== null) {
      return declaredSegmentIndex;
    }

    const lineStart = Number(decl.lineStart || 0) || 0;
    if (lineStart <= 0) {
      return null;
    }

    const lineText = getInputLineText(lineStart);
    if (!lineText) {
      return null;
    }

    const segments = getSegmentRangesForLineText(lineText);
    if (!segments.length) {
      return null;
    }

    const rawText = String(decl.raw || "").trim().toLowerCase();
    if (rawText) {
      const exactIndex = segments.findIndex((segment) => String(segment.text || "").trim().toLowerCase() === rawText);
      if (exactIndex >= 0) {
        return exactIndex;
      }
    }

    const nameText = String(decl.name || "").trim().toLowerCase();
    if (nameText) {
      const nameIndex = segments.findIndex((segment) => String(segment.text || "").toLowerCase().includes(nameText));
      if (nameIndex >= 0) {
        return nameIndex;
      }
    }

    return null;
  }



  function goToInputLine(lineNumber) {
    if (!els.inputText) {
      return { line: 1, total: 1 };
    }

    const inputLine = lineNumber && typeof lineNumber === "object"
      ? lineNumber
      : { line: lineNumber, segmentIndex: null };
    const totalLines = getCurrentInputLineCount();
    const next = Number.isFinite(Number(inputLine.line)) ? Number(inputLine.line) : 1;
    const targetLine = Math.max(1, Math.min(totalLines, Math.floor(next)));
    const targetSegmentIndex = Number.isFinite(Number(inputLine.segmentIndex))
      ? Math.max(0, Math.floor(Number(inputLine.segmentIndex)))
      : null;

    return navigateInputRange({
      lineStart: targetLine,
      lineEnd: targetLine,
      segmentIndex: targetSegmentIndex,
      anchorRatio: 0.35
    });
  }



  function submitInputGotoLine() {
    const controls = getInputGotoControls();
    if (!controls.input) {
      return;
    }

    const raw = String(controls.input.value || "").trim();
    if (!raw) {
      setError("Enter a line number.");
      controls.input.focus();
      return;
    }

    const parsed = Number(raw);
    if (!Number.isFinite(parsed)) {
      setError("Invalid line number.");
      controls.input.focus();
      controls.input.select();
      return;
    }

    const result = goToInputLine(parsed);
    controls.input.value = String(result.line);
    setError("");
  }



  function initInputGotoLineControls() {
    const controls = getInputGotoControls();
    if (controls.button) {
      controls.button.addEventListener("click", submitInputGotoLine);
    }
    if (controls.input) {
      controls.input.addEventListener("keydown", (ev) => {
        if (ev.key === "Enter") {
          ev.preventDefault();
          submitInputGotoLine();
        }
      });
    }
  }
  runtime.registerService("uiNavigation", {
    refreshDeclarationCues,
    showDeclarationPreview,
    hideDeclarationPreview,
    isPreviewEngaged,
    scheduleHideDeclarationPreview,
    cancelPreviewChange,
    schedulePreviewChange,
    renderActiveRightPanel,
    refreshRightPanelAfterStateChange,
    setRightTab,
    applySettingsFromModal,
    resetSettingsToDefault,
    navigateInputRange,
    jumpInputToCodeRange,
    getSegmentRangesForLineText,
    findDeclSegmentIndex,
    goToInputLine,
    initInputGotoLineControls
  });
})(window);
