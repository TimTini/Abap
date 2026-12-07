"use strict";
(function registerOutputService(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before output loads.");
  }
  const state = runtime.state;
  const els = runtime.els;
  const constants = runtime.constants || {};
  const { DEFAULT_SETTINGS } = constants;
  const getFirstValueFromValues = runtime.requireServiceMethod("runtimeState", "getFirstValueFromValues");
  const listDescriptionPrograms = runtime.requireServiceMethod("runtimeState", "listDescriptionPrograms");
  const loadDescriptionOverridesForProgram = runtime.requireServiceMethod("runtimeState", "loadDescriptionOverridesForProgram");
  const saveDescriptionOverridesForProgram = runtime.requireServiceMethod("runtimeState", "saveDescriptionOverridesForProgram");
  const deleteDescriptionOverridesForProgram = runtime.requireServiceMethod("runtimeState", "deleteDescriptionOverridesForProgram");
  const canonicalizeDescriptionOverrides = runtime.requireServiceMethod("template", "canonicalizeDescriptionOverridesForViewerConfig");
  const refreshRightPanelAfterStateChange = runtime.requireServiceMethod("uiNavigation", "refreshRightPanelAfterStateChange");
  const stripDeclTemplateAffixes = runtime.requireServiceMethod("descriptions", "stripDeclTemplateAffixes");
  const getEffectiveDeclDesc = runtime.requireServiceMethod("descriptions", "getEffectiveDeclDesc");
  const closeEditModal = runtime.requireServiceMethod("descriptions", "closeEditModal");
  const escapeSelectorValue = runtime.requireServiceMethod("descriptions", "escapeSelectorValue");
  const safeJson = runtime.requireServiceMethod("descriptions", "safeJson");
  const isPlainObjectRecord = runtime.requireServiceMethod("descriptions", "isPlainObjectRecord");
  const isAbapStatementObject = runtime.requireServiceMethod("descriptions", "isAbapStatementObject");
  const buildPathKeyFromParts = runtime.requireServiceMethod("descriptions", "buildPathKeyFromParts");
  const getDeclSourceContextFromObject = runtime.requireServiceMethod("descriptions", "getDeclSourceContextFromObject");
  const ensureEntryDeclWithSynthetic = runtime.requireServiceMethod("descriptions", "ensureEntryDeclWithSynthetic");
  const ensureValueDeclWithSynthetic = runtime.requireServiceMethod("descriptions", "ensureValueDeclWithSynthetic");
  const ensureConditionClauseDeclsWithSynthetic = runtime.requireServiceMethod("descriptions", "ensureConditionClauseDeclsWithSynthetic");
  const isDeclLikeObject = runtime.requireServiceMethod("descriptions", "isDeclLikeObject");
  const hasValueLevelDescFields = runtime.requireServiceMethod("descriptions", "hasValueLevelDescFields");
  const attachTemplateSyntheticDeclAliases = runtime.requireServiceMethod("template", "attachTemplateSyntheticDeclAliases");
  const ensureTemplateWindowContainsIndex = runtime.requireServiceMethod("template", "ensureTemplateWindowContainsIndex");
  const scheduleTemplateVirtualScroll = runtime.requireServiceMethod("template", "scheduleTemplateVirtualScroll");
  const navigateInputRange = runtime.requireServiceMethod("uiNavigation", "navigateInputRange");
  const start = runtime.requireServiceMethod("bootstrap", "start");
  const descriptionJsonDrafts = new Map();
  let descriptionJsonSelectedName = "";
function isValueLikeEntryObject(value) {
    if (!isPlainObjectRecord(value)) {
      return false;
    }
    if (isDeclLikeObject(value) || isAbapStatementObject(value)) {
      return false;
    }
    return (
      hasValueLevelDescFields(value)
      || Object.prototype.hasOwnProperty.call(value, "declRef")
      || Object.prototype.hasOwnProperty.call(value, "value")
      || Object.prototype.hasOwnProperty.call(value, "name")
      || Object.prototype.hasOwnProperty.call(value, "label")
    );
  }

  function isAssignmentLikeEntryObject(value) {
    if (!isPlainObjectRecord(value)) {
      return false;
    }
    if (isDeclLikeObject(value) || isAbapStatementObject(value)) {
      return false;
    }
    const hasValueSignals = (
      Object.prototype.hasOwnProperty.call(value, "value")
      || Object.prototype.hasOwnProperty.call(value, "valueRef")
      || Object.prototype.hasOwnProperty.call(value, "valueDecl")
      || Object.prototype.hasOwnProperty.call(value, "originDecls")
    );
    if (!hasValueSignals) {
      return false;
    }
    return (
      Object.prototype.hasOwnProperty.call(value, "name")
      || Object.prototype.hasOwnProperty.call(value, "value")
      || Object.prototype.hasOwnProperty.call(value, "valueRef")
    );
  }

  function isConditionClauseLikeObject(value) {
    if (!isPlainObjectRecord(value)) {
      return false;
    }
    return (
      Object.prototype.hasOwnProperty.call(value, "leftOperand")
      || Object.prototype.hasOwnProperty.call(value, "rightOperand")
      || Object.prototype.hasOwnProperty.call(value, "comparisonOperator")
    );
  }

  function attachPathSyntheticDeclAliases(value, ownerContext) {
    if (!value || typeof value !== "object") {
      return value;
    }
    const objectIndex = Number(ownerContext && ownerContext.__abapTemplateObjectIndex) || 0;
    if (objectIndex <= 0 || typeof attachTemplateSyntheticDeclAliases !== "function") {
      return value;
    }
    for (const key of ["decl", "valueDecl", "leftOperandDecl", "rightOperandDecl"]) {
      if (value[key] && typeof value[key] === "object") {
        attachTemplateSyntheticDeclAliases(value[key], objectIndex);
      }
    }
    return value;
  }

  function normalizeEntryObjectForPath(value, keyHint, pathParts, ownerContext) {
    if (!isPlainObjectRecord(value)) {
      return value;
    }
    if (isDeclLikeObject(value) || isAbapStatementObject(value)) {
      return value;
    }

    const pathKey = buildPathKeyFromParts(pathParts);
    const pathLower = pathKey.toLowerCase();
    const inValuesPath = pathLower.includes("/values/");
    const inExtrasPath = pathLower.includes("/extras/");
    const keyHintLower = String(keyHint || "").trim().toLowerCase();
    const extrasItemLike = keyHintLower === "item";
    const source = getDeclSourceContextFromObject(ownerContext);

    let next = value;

    if (inValuesPath && isValueLikeEntryObject(next)) {
      next = ensureEntryDeclWithSynthetic(next, {
        pathKey,
        file: source.file,
        lineStart: source.lineStart,
        raw: source.raw,
        role: "path:value"
      });
    }

    if (inExtrasPath && extrasItemLike) {
      if (isConditionClauseLikeObject(next)) {
        next = ensureConditionClauseDeclsWithSynthetic(next, {
          pathKey,
          file: source.file,
          lineStart: source.lineStart,
          raw: source.raw
        });
      }

      if (isAssignmentLikeEntryObject(next)) {
        next = ensureValueDeclWithSynthetic(next, {
          pathKey,
          file: source.file,
          lineStart: source.lineStart,
          raw: source.raw,
          role: "path:extras:value",
          nameHint: String(keyHint || "value")
        });
      }

      if (isValueLikeEntryObject(next)) {
        next = ensureEntryDeclWithSynthetic(next, {
          pathKey,
          file: source.file,
          lineStart: source.lineStart,
          raw: source.raw,
          role: "path:extras"
        });
      }
    }

    return attachPathSyntheticDeclAliases(next, ownerContext);
  }

  function walkObjects(roots, visit) {
    const stack = Array.isArray(roots) ? roots.slice().reverse() : [];
    while (stack.length) {
      const node = stack.pop();
      if (!node) {
        continue;
      }
      visit(node);
      const children = Array.isArray(node.children) ? node.children : [];
      for (let i = children.length - 1; i >= 0; i -= 1) {
        stack.push(children[i]);
      }
    }
  }

  function computeLineOffsets(text) {
    const value = String(text || "");
    const offsets = [0];
    for (let i = 0; i < value.length; i += 1) {
      if (value[i] === "\n") {
        offsets.push(i + 1);
      }
    }
    return offsets;
  }

  function getSelectionRangeForLines(text, lineStart, lineEnd) {
    const value = String(text || "");
    const offsets = state.inputLineOffsets.length ? state.inputLineOffsets : computeLineOffsets(value);
    const start = Math.max(1, Number(lineStart) || 1);
    const end = Math.max(start, Number(lineEnd) || start);
    const startLineIndex = start - 1;
    const endLineIndex = end - 1;
    const startOffset = offsets[startLineIndex] ?? 0;
    const endOffset = offsets[endLineIndex + 1] ?? value.length;
    return { start: startOffset, end: Math.max(startOffset, endOffset) };
  }

  function selectCodeLines(lineStart, lineEnd) {
    if (typeof navigateInputRange === "function") {
      return navigateInputRange({
        lineStart,
        lineEnd,
        segmentIndex: null,
        anchorRatio: 0.28
      });
    }
    const text = els.inputText.value || "";
    state.inputLineOffsets = computeLineOffsets(text);
    const range = getSelectionRangeForLines(text, lineStart, lineEnd);
    els.inputText.focus();
    els.inputText.setSelectionRange(range.start, range.end);
    syncInputGutterScroll();
  }

  function getContainerScrollScale(container) {
    if (!container || typeof container.getBoundingClientRect !== "function") {
      return 1;
    }
    const rect = container.getBoundingClientRect();
    const layoutHeight = Math.max(0, Number(container.offsetHeight) || Number(container.clientHeight) || 0);
    const scale = layoutHeight > 0 ? (Number(rect && rect.height) || 0) / layoutHeight : 1;
    return Number.isFinite(scale) && scale >= 0.5 && scale <= 2 ? scale : 1;
  }

  function scrollElementInContainer(container, element, options) {
    if (!container || !element || typeof container.scrollTop !== "number") {
      return;
    }

    const opts = options && typeof options === "object" ? options : {};
    const mode = String(opts.mode || "nearest").toLowerCase();
    const padTop = Math.max(0, Number(opts.padTop) || 0);
    const padBottom = Math.max(0, Number(opts.padBottom) || 0);
    const behavior = opts.behavior === "smooth" ? "smooth" : "auto";

    const containerRect = container.getBoundingClientRect();
    const elementRect = element.getBoundingClientRect();
    if (!containerRect || !elementRect || !Number.isFinite(containerRect.top) || !Number.isFinite(elementRect.top)) {
      return;
    }

    const currentTop = Number(container.scrollTop || 0) || 0;
    const scrollScale = getContainerScrollScale(container);
    let nextTop = currentTop;

    if (mode === "start") {
      nextTop = currentTop + ((elementRect.top - containerRect.top - padTop) / scrollScale);
    } else if (mode === "center") {
      nextTop = currentTop
        + ((elementRect.top + (elementRect.height / 2)
          - (containerRect.top + (containerRect.height / 2))) / scrollScale);
    } else {
      const topLimit = containerRect.top + padTop;
      const bottomLimit = containerRect.bottom - padBottom;
      if (elementRect.top < topLimit) {
        nextTop = currentTop + ((elementRect.top - topLimit) / scrollScale);
      } else if (elementRect.bottom > bottomLimit) {
        nextTop = currentTop + ((elementRect.bottom - bottomLimit) / scrollScale);
      } else {
        return;
      }
    }

    const maxTop = Math.max(0, Number(container.scrollHeight || 0) - Number(container.clientHeight || 0));
    const clampedTop = Math.max(0, Math.min(maxTop, Math.round(nextTop)));
    if (Math.abs(clampedTop - currentTop) < 1) {
      return;
    }

    if (typeof container.scrollTo === "function") {
      container.scrollTo({ top: clampedTop, behavior });
    } else {
      container.scrollTop = clampedTop;
    }
  }

  function getSelectedTemplateIndexSet() {
    if (!(state.selectedTemplateIndexes instanceof Set)) {
      state.selectedTemplateIndexes = new Set(Array.isArray(state.selectedTemplateIndexes)
        ? state.selectedTemplateIndexes.map(String)
        : []);
    }
    return state.selectedTemplateIndexes;
  }

  function getSortedSelectedTemplateIndexes() {
    return Array.from(getSelectedTemplateIndexSet())
      .map((value) => String(value || "").trim())
      .filter((value) => /^\d+$/.test(value))
      .sort((left, right) => Number(left) - Number(right));
  }

  function updateTemplateCopySelectedButton() {
    if (!els.templateCopySelectedBtn) {
      return;
    }
    const count = getSelectedTemplateIndexSet().size;
    els.templateCopySelectedBtn.textContent = `Copy Selected (${count})`;
    els.templateCopySelectedBtn.disabled = count === 0;
  }

  function syncRenderedTemplateSelection() {
    if (!els.templatePreviewOutput) {
      updateTemplateCopySelectedButton();
      return;
    }
    const selectedIndexes = getSelectedTemplateIndexSet();
    for (const block of Array.from(els.templatePreviewOutput.querySelectorAll(".template-block[data-template-index]"))) {
      const indexText = String(block.getAttribute("data-template-index") || "");
      const selected = selectedIndexes.has(indexText);
      block.classList.toggle("selected", selected);
      block.setAttribute("aria-selected", selected ? "true" : "false");
    }
    updateTemplateCopySelectedButton();
  }

  function clearTemplateBlockSelection() {
    getSelectedTemplateIndexSet().clear();
    state.selectedTemplateIndex = "";
    state.templateSelectionAnchorIndex = "";
    syncRenderedTemplateSelection();
  }

  function pruneTemplateBlockSelection(itemCount) {
    const total = Math.max(0, Number(itemCount) || 0);
    const selectedIndexes = getSelectedTemplateIndexSet();
    const primary = String(state.selectedTemplateIndex || "").trim();
    if (!selectedIndexes.size && /^\d+$/.test(primary) && Number(primary) < total) {
      selectedIndexes.add(primary);
    }
    for (const indexText of Array.from(selectedIndexes)) {
      if (!/^\d+$/.test(indexText) || Number(indexText) < 0 || Number(indexText) >= total) {
        selectedIndexes.delete(indexText);
      }
    }
    if (!selectedIndexes.has(primary)) {
      state.selectedTemplateIndex = getSortedSelectedTemplateIndexes()[0] || "";
    }
    const anchor = String(state.templateSelectionAnchorIndex || "").trim();
    if (!/^\d+$/.test(anchor) || Number(anchor) < 0 || Number(anchor) >= total) {
      state.templateSelectionAnchorIndex = "";
    }
    syncRenderedTemplateSelection();
  }

  function chooseNearestSelectedTemplateIndex(targetIndex) {
    const target = Number(targetIndex);
    const indexes = getSortedSelectedTemplateIndexes();
    indexes.sort((left, right) => {
      const leftDistance = Math.abs(Number(left) - target);
      const rightDistance = Math.abs(Number(right) - target);
      return leftDistance === rightDistance ? Number(left) - Number(right) : leftDistance - rightDistance;
    });
    return indexes[0] || "";
  }

  function updateTemplateBlockSelection(index, options) {
    if (!els.templatePreviewOutput) {
      return false;
    }
    const opts = options && typeof options === "object" ? options : {};
    const normalized = String(index === undefined || index === null ? "" : index).trim();
    if (!/^\d+$/.test(normalized)) {
      return false;
    }
    const targetIndex = Number(normalized);
    const selectedIndexes = getSelectedTemplateIndexSet();
    const event = opts.event && typeof opts.event === "object" ? opts.event : null;
    const useInteractionModifiers = opts.interactionMode === "event";
    const additive = useInteractionModifiers && Boolean(event && (event.ctrlKey || event.metaKey));
    const ranged = useInteractionModifiers && Boolean(event && event.shiftKey);

    if (ranged) {
      const primary = String(state.selectedTemplateIndex || "").trim();
      const anchorText = /^\d+$/.test(String(state.templateSelectionAnchorIndex || ""))
        ? String(state.templateSelectionAnchorIndex)
        : (/^\d+$/.test(primary) ? primary : normalized);
      const anchorIndex = Number(anchorText);
      if (!additive) {
        selectedIndexes.clear();
      }
      const start = Math.min(anchorIndex, targetIndex);
      const end = Math.max(anchorIndex, targetIndex);
      for (let current = start; current <= end; current += 1) {
        selectedIndexes.add(String(current));
      }
      state.selectedTemplateIndex = normalized;
      state.templateSelectionAnchorIndex = anchorText;
    } else if (additive) {
      if (selectedIndexes.has(normalized)) {
        selectedIndexes.delete(normalized);
        if (state.selectedTemplateIndex === normalized) {
          state.selectedTemplateIndex = chooseNearestSelectedTemplateIndex(targetIndex);
        }
      } else {
        selectedIndexes.add(normalized);
        state.selectedTemplateIndex = normalized;
      }
      state.templateSelectionAnchorIndex = normalized;
    } else {
      selectedIndexes.clear();
      selectedIndexes.add(normalized);
      state.selectedTemplateIndex = normalized;
      state.templateSelectionAnchorIndex = normalized;
    }

    const shouldEnsure = opts.ensure !== false;
    let next = els.templatePreviewOutput.querySelector(
      `.template-block[data-template-index="${escapeSelectorValue(normalized)}"]`
    );
    if (!next && shouldEnsure && typeof ensureTemplateWindowContainsIndex === "function") {
      ensureTemplateWindowContainsIndex(targetIndex);
      next = els.templatePreviewOutput.querySelector(
        `.template-block[data-template-index="${escapeSelectorValue(normalized)}"]`
      );
    }
    syncRenderedTemplateSelection();

    if (next && opts.scroll !== false) {
      const scrollMode = String(opts.scrollMode || "start").toLowerCase();
      const virtual = typeof getTemplateVirtualStateForGutter === "function"
        ? getTemplateVirtualStateForGutter()
        : null;
      if (scrollMode === "start" && virtual && virtual.isInitialized && typeof alignVirtualTargetAfterRender === "function") {
        alignVirtualTargetAfterRender(
          els.templatePreviewOutput,
          virtual,
          `.template-block[data-template-index="${escapeSelectorValue(normalized)}"]`,
          next
        );
      } else {
        scrollElementInContainer(els.templatePreviewOutput, next, { mode: scrollMode, padTop: 10, padBottom: 10 });
      }
    }
    return true;
  }

  function selectTemplateBlockFromInteraction(index, event) {
    return updateTemplateBlockSelection(index, {
      interactionMode: "event",
      event,
      scroll: false,
      ensure: false
    });
  }

  function setSelectedDeclRow(declKey) {
    const key = String(declKey || "").trim();
    if (!key || !els.declDescTable) {
      return;
    }

    if (state.selectedDeclKey) {
      const prev = els.declDescTable.querySelector(`tr[data-decl-key="${escapeSelectorValue(state.selectedDeclKey)}"]`);
      if (prev) {
        prev.classList.remove("desc-selected");
      }
    }

    state.selectedDeclKey = key;
    const next = els.declDescTable.querySelector(`tr[data-decl-key="${escapeSelectorValue(key)}"]`);
    if (next) {
      next.classList.add("desc-selected");
      scrollElementInContainer(els.declDescPanel, next, { mode: "nearest", padTop: 8, padBottom: 8 });
    }
  }

  function countInputLines(value) {
    const text = String(value || "");
    if (!text) {
      return 1;
    }
    return text.split("\n").length;
  }

  function computeInputGutterTargetsForDescriptions() {
    const targets = new Map();
    if (!els.declDescTable) {
      return targets;
    }


    const rows = els.declDescTable.querySelectorAll("tr[data-decl-key][data-line-start]");
    for (const row of Array.from(rows)) {
      const line = Number(row.getAttribute("data-line-start")) || 0;
      const declKey = String(row.getAttribute("data-decl-key") || "");
      if (!line || !declKey || targets.has(line)) {
        continue;
      }
      targets.set(line, { kind: "descriptions", declKey });
    }

    return targets;
  }

  function refreshInputGutterTargets() {
    if (!els.inputGutterContent || !state.inputGutterButtonsByLine.size) {
      return;
    }

    if (state.inputMode !== "abap") {
      state.inputGutterTargetsByLine = new Map();
      for (const btn of state.inputGutterButtonsByLine.values()) {
        btn.hidden = true;
      }
      return;
    }

    let targets = new Map();
    if (state.rightTab === "descriptions") {
      targets = computeInputGutterTargetsForDescriptions();
    } else if (state.rightTab === "template") {
      targets = computeInputGutterTargetsForTemplate();
    }

    state.inputGutterTargetsByLine = targets;
    const title = state.rightTab === "descriptions"
      ? "Jump to Data"
      : (state.rightTab === "template" ? "Jump to Template" : "");
    for (const [line, btn] of state.inputGutterButtonsByLine.entries()) {
      const target = targets.get(line);
      btn.hidden = !target;
      if (target) {
        btn.title = title;
        btn.setAttribute("aria-label", title);
      }
    }
  }

  function onInputGutterClick(ev) {
    const target = ev && ev.target && typeof ev.target.closest === "function"
      ? ev.target.closest("button.gutter-jump")
      : null;
    if (!target) {
      return;
    }

    const line = Number(target.getAttribute("data-line")) || 0;
    if (!line) {
      return;
    }

    const jumpTarget = state.inputGutterTargetsByLine.get(line);
    if (!jumpTarget) {
      return;
    }

    if (state.rightTab === "template" && jumpTarget.kind === "template") {
      setSelectedTemplateBlock(jumpTarget.index, { scroll: true, scrollMode: "start" });
      return;
    }

    if (state.rightTab === "descriptions" && jumpTarget.kind === "descriptions") {
      setSelectedDeclRow(jumpTarget.declKey);
    }
  }

  function openJsonModal(value) {
    openTextModal("Object JSON", safeJson(value, true));
  }

  function setJsonModalMode(editable) {
    els.jsonPre.hidden = editable;
    els.jsonText.hidden = !editable;
    els.jsonProgramControls.hidden = !editable;
    els.jsonSaveBtn.hidden = !editable;
    els.jsonDeleteBtn.hidden = true;
    els.jsonError.textContent = "";
    if (!editable) {
      descriptionJsonDrafts.clear();
      els.jsonText.value = "";
    }
  }

  function openTextModal(title, text) {
    if (!els.editModal.hidden) {
      closeEditModal();
    }

    setJsonModalMode(false);

    if (els.jsonTitle) {
      els.jsonTitle.textContent = title ? String(title) : "";
    }

    els.jsonPre.textContent = text ? String(text) : "";
    els.jsonModal.hidden = false;
  }

  function refreshDescriptionJsonBucketOptions() {
    const options = listDescriptionPrograms().map(name => {
      const option = document.createElement("option");
      option.value = name;
      option.textContent = name || "Unnamed / legacy";
      return option;
    });
    els.jsonProgramSelect.replaceChildren(...options);
  }

  function displayDescriptionJsonBucket(name) {
    descriptionJsonSelectedName = name;
    els.jsonProgramSelect.value = name;
    els.jsonDeleteBtn.hidden = !name || name === state.activeProgramName;
    els.jsonText.value = descriptionJsonDrafts.get(name)
      ?? safeJson(name === state.activeProgramName ? state.descOverrides : loadDescriptionOverridesForProgram(name), true);
    els.jsonError.textContent = "";
  }

  function switchDescriptionJsonBucket(name) {
    descriptionJsonDrafts.set(descriptionJsonSelectedName, els.jsonText.value);
    displayDescriptionJsonBucket(name);
  }

  function setDescriptionJsonMessage(message, failed = false) {
    els.jsonError.className = failed ? "error" : "muted";
    els.jsonError.textContent = message;
  }

  function saveDescriptionJsonBucket() {
    const program = descriptionJsonSelectedName;
    let parsed;
    try {
      parsed = canonicalizeDescriptionOverrides(JSON.parse(els.jsonText.value), { strict: true });
    } catch (err) {
      setDescriptionJsonMessage(`Save failed: ${err.message}`, true);
      return;
    }

    if (!saveDescriptionOverridesForProgram(program, parsed)) {
      setDescriptionJsonMessage("Save failed: browser storage is unavailable or full. Draft kept.", true);
      return;
    }
    if (program === state.activeProgramName) {
      state.descOverrides = parsed;
      refreshRightPanelAfterStateChange();
    }
    descriptionJsonDrafts.delete(program);
    setDescriptionJsonMessage("Saved.");
  }

  function deleteSelectedDescriptionJsonBucket() {
    const program = descriptionJsonSelectedName;
    if (!program || program === state.activeProgramName || !window.confirm(`Delete saved overrides for ${program}?`)) {
      return;
    }
    if (!deleteDescriptionOverridesForProgram(program)) {
      setDescriptionJsonMessage("Delete failed: browser storage is unavailable.", true);
      return;
    }
    descriptionJsonDrafts.delete(program);
    refreshDescriptionJsonBucketOptions();
    displayDescriptionJsonBucket(state.activeProgramName);
    setDescriptionJsonMessage(`Deleted saved overrides for ${program}.`);
  }

  function openDescriptionOverridesJsonModal() {
    if (!els.editModal.hidden) {
      closeEditModal();
    }
    setJsonModalMode(true);
    descriptionJsonDrafts.clear();
    refreshDescriptionJsonBucketOptions();
    displayDescriptionJsonBucket(state.activeProgramName);
    els.jsonTitle.textContent = "Object JSON";
    els.jsonModal.hidden = false;
    els.jsonText.focus();
  }

  function closeJsonModal() {
    const wasEditing = !els.jsonText.hidden;
    els.jsonModal.hidden = true;
    setJsonModalMode(false);
    if (els.jsonTitle) {
      els.jsonTitle.textContent = "Object JSON";
    }
    els.jsonPre.textContent = "";
    if (wasEditing) {
      els.declDescJsonBtn.focus({ preventScroll: true });
    }
  }

  async function copyJsonToClipboard() {
    const text = els.jsonText && !els.jsonText.hidden ? els.jsonText.value : (els.jsonPre.textContent || "");
    if (!text) {
      return;
    }

    if (navigator.clipboard && typeof navigator.clipboard.writeText === "function") {
      await navigator.clipboard.writeText(text);
      return;
    }

    const selection = window.getSelection();
    if (els.jsonText && !els.jsonText.hidden) {
      els.jsonText.focus();
      els.jsonText.select();
      document.execCommand("copy");
      return;
    }
    if (!selection) {
      return;
    }
    selection.removeAllRanges();
    const range = document.createRange();
    range.selectNodeContents(els.jsonPre);
    selection.addRange(range);
    document.execCommand("copy");
    selection.removeAllRanges();
  }

  function stringifyDecl(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const techName = getDeclTechName(decl);
    const displayName = getDeclDisplayName(decl);

    const parts = [];
    if (decl.objectType) {
      parts.push(String(decl.objectType));
    }
    if (decl.scopeLabel) {
      parts.push(`[${String(decl.scopeLabel)}]`);
    }
    if (displayName) {
      parts.push(displayName);
    }
    if (techName && displayName && techName !== displayName) {
      parts.push(`(${techName})`);
    }
    if (decl.file) {
      parts.push(String(decl.file));
    }
    if (decl.lineStart) {
      parts.push(`#${decl.lineStart}`);
    }
    return parts.join(" ");
  }

  function getDeclTechName(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }
    return decl.name ? String(decl.name) : "";
  }

  function stripAngleBrackets(text) {
    const trimmed = String(text || "").trim();
    if (trimmed.startsWith("<") && trimmed.endsWith(">") && trimmed.length > 2) {
      return trimmed.slice(1, -1);
    }
    return trimmed;
  }

  function stripDeclCategoryPrefix(text) {
    const raw = String(text || "").trim();
    if (!raw) {
      return "";
    }

    const match = raw.match(
      /^\s*(HẰNG|HANG|STRUCT|TABLE|RANGETABLE|BIẾN|BIEN|CỜ|CO|FIELDSYMBOL)\b\s*[:\-\[\]]*\s*/i
    );
    if (!match) {
      return raw;
    }

    let rest = raw.slice(match[0].length).trim();
    // If the prefix included an opening "[" (e.g. "BIẾN:[") then strip ONE trailing "]" (e.g. "...]")
    // so "BIẾN:[desc]" -> "desc" instead of "desc]".
    if (match[0].includes("[") && rest.endsWith("]")) {
      rest = rest.slice(0, -1).trim();
    }
    return rest;
  }

  function isStructFieldDecl(decl) {
    if (!decl || typeof decl !== "object") {
      return false;
    }
    if (decl.objectType === "STRUCT_FIELD") {
      return true;
    }
    return Boolean(decl.structName && decl.fieldPath);
  }

  function getDeclDisplayName(decl) {
    const techName = getDeclTechName(decl);
    if (!techName) {
      return "";
    }

    if (isStructFieldDecl(decl)) {
      return techName;
    }

    const desc = getEffectiveDeclDesc(decl);
    const descTrimmed = String(desc || "").trim();
    if (!descTrimmed) {
      return techName;
    }

    const settings = state.settings || DEFAULT_SETTINGS;
    if (settings.normalizeDeclDesc) {
      return descTrimmed;
    }

    const bare = stripAngleBrackets(techName);
    if (bare.length < 3) {
      return techName;
    }

    const code = bare.slice(1, 3).toUpperCase();
    const templates = settings.nameTemplatesByCode || DEFAULT_SETTINGS.nameTemplatesByCode;
    const template = templates && Object.prototype.hasOwnProperty.call(templates, code) ? String(templates[code] || "") : "";
    if (!template.trim()) {
      return techName;
    }

    const strippedKnownPrefix = stripDeclCategoryPrefix(descTrimmed);
    const normalizedDesc = stripDeclTemplateAffixes(strippedKnownPrefix, template);
    const displayName = template.replace(/\{\{desc\}\}/g, normalizedDesc).trim();
    return displayName || techName;
  }

  function buildDeclTitle(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const lines = [];
    lines.push(stringifyDecl(decl));

    const desc = getEffectiveDeclDesc(decl);
    if (desc) {
      lines.push(`Desc: ${desc}`);
    }

    if (decl.raw) {
      lines.push(String(decl.raw));
    }

    return lines.filter(Boolean).join("\n");
  }

  function el(tag, options) {
    const node = document.createElement(tag);
    if (options && options.className) {
      node.className = options.className;
    }
    if (options && options.text !== undefined) {
      node.textContent = options.text;
    }
    if (options && options.attrs) {
      for (const [key, value] of Object.entries(options.attrs)) {
        node.setAttribute(key, String(value));
      }
    }
    return node;
  }

  function renderMeta(obj) {
    const parts = [];
    if (obj.file) {
      parts.push(String(obj.file));
    }
    if (obj.lineStart) {
      parts.push(`line ${obj.lineStart}`);
    }
    if (obj.block && obj.block.lineEnd) {
      parts.push(`end ${obj.block.lineEnd}`);
    }
    if (obj.id !== undefined && obj.id !== null) {
      parts.push(`#${obj.id}`);
    }
    return parts.join(" • ");
  }

  function getObjectLabel(obj) {
    for (const key of ["name", "target", "form"]) {
      const value = getFirstValueFromValues(obj.values, key);
      if (value) {
        return value;
      }
    }

    if (obj.extras && obj.extras.callFunction && obj.extras.callFunction.name) {
      return String(obj.extras.callFunction.name);
    }
    if (obj.extras && obj.extras.callMethod && obj.extras.callMethod.target) {
      return String(obj.extras.callMethod.target);
    }
    if (obj.extras && obj.extras.performCall && obj.extras.performCall.form) {
      return String(obj.extras.performCall.form);
    }
    if (obj.extras && obj.extras.form && obj.extras.form.name) {
      return String(obj.extras.form.name);
    }
    if (obj.extras && obj.extras.methodSignature && obj.extras.methodSignature.name) {
      return String(obj.extras.methodSignature.name);
    }

    return "";
  }

  function normalizeParsedJson(json) {
    const objects = Array.isArray(json) ? json : json?.objects;
    if (!Array.isArray(objects)) return null;
    // Older JSON serialized each string operand twice. Restore its label by name and occurrence.
    const pending = objects.slice();
    while (pending.length) {
      const obj = pending.pop();
      if (!obj || typeof obj !== "object") continue;
      if (Array.isArray(obj.children)) for (const child of obj.children) pending.push(child);
      const processing = obj.extras?.stringProcessing;
      if (!Array.isArray(processing?.rows)) continue;
      const occurrences = new Map();
      for (const row of processing.rows) {
        const name = row?.entry?.name;
        if (!name) continue;
        const index = occurrences.get(name) || 0;
        occurrences.set(name, index + 1);
        const field = obj.values?.[name];
        const entry = Array.isArray(field) ? field[index] : field;
        if (entry && !entry.keywordText) entry.keywordText = row.keywordText || row.keywordLabel;
      }
      delete processing.rows;
    }
    return { file: String(json.file || ""), objects, decls: Array.isArray(json.decls) ? json.decls : [] };
  }

  function getTemplateVirtualStateForGutter() {
    if (!state.templateVirtual || typeof state.templateVirtual !== "object") {
      state.templateVirtual = {
        items: [],
        itemCount: 0,
        start: 0,
        end: 0,
        lastScrollTop: 0,
        scrollDir: "down",
        pendingRaf: 0,
        isAdjustingScroll: false,
        avgItemHeight: 140,
        unknownItemHeight: 140,
        estimateCalibrated: false,
        adjustmentRaf: 0,
        adjustmentGeneration: 0,
        needsScrollSync: false,
        isRenderTransaction: false,
        geometryEpoch: 0,
        lineTargetMap: new Map(),
        isInitialized: false
      };
    }
    if (!(state.templateVirtual.lineTargetMap instanceof Map)) {
      state.templateVirtual.lineTargetMap = new Map();
    }
    ensureVirtualControlState(state.templateVirtual, 140);
    return state.templateVirtual;
  }

  function ensureVirtualControlState(virtual, defaultEstimate) {
    const fallback = Math.max(1, Number(defaultEstimate) || 1);
    if (!Number.isFinite(Number(virtual.unknownItemHeight)) || Number(virtual.unknownItemHeight) <= 0) {
      virtual.unknownItemHeight = fallback;
    }
    if (typeof virtual.estimateCalibrated !== "boolean") {
      virtual.estimateCalibrated = false;
    }
    if (!Number.isFinite(Number(virtual.adjustmentRaf))) {
      virtual.adjustmentRaf = 0;
    }
    if (!Number.isFinite(Number(virtual.adjustmentGeneration))) {
      virtual.adjustmentGeneration = 0;
    }
    if (typeof virtual.needsScrollSync !== "boolean") {
      virtual.needsScrollSync = false;
    }
    if (typeof virtual.isRenderTransaction !== "boolean") {
      virtual.isRenderTransaction = false;
    }
    if (!Number.isFinite(Number(virtual.geometryEpoch))) {
      virtual.geometryEpoch = 0;
    }
  }

  function getInputGutterVirtualState() {
    if (!state.inputGutterVirtual || typeof state.inputGutterVirtual !== "object") {
      state.inputGutterVirtual = {
        lineCount: 0,
        startLine: 1,
        endLine: 1,
        lineHeightPx: 18,
        topPadPx: 0,
        bottomPadPx: 0,
        pendingRaf: 0,
        lastScrollTop: 0,
        overscanLines: 6,
        isInitialized: false
      };
    }
    return state.inputGutterVirtual;
  }

  function cancelVirtualScrollAdjustment(virtual) {
    if (!virtual || typeof virtual !== "object") {
      return;
    }
    ensureVirtualControlState(virtual, 140);
    virtual.adjustmentGeneration = (Number(virtual.adjustmentGeneration) || 0) + 1;
    if (virtual.adjustmentRaf) {
      cancelAnimationFrame(virtual.adjustmentRaf);
      virtual.adjustmentRaf = 0;
    }
    virtual.isAdjustingScroll = false;
  }

  function beginVirtualScrollAdjustment(virtual) {
    if (!virtual || typeof virtual !== "object") {
      return 0;
    }
    cancelVirtualScrollAdjustment(virtual);
    if (virtual.pendingRaf) {
      cancelAnimationFrame(virtual.pendingRaf);
      virtual.pendingRaf = 0;
    }
    virtual.needsScrollSync = false;
    virtual.isAdjustingScroll = true;
    return Number(virtual.adjustmentGeneration) || 0;
  }

  function queueVirtualScrollSync(container, virtual) {
    if (!virtual || typeof virtual !== "object") {
      return;
    }
    virtual.needsScrollSync = true;
    if (virtual.isAdjustingScroll || virtual.isRenderTransaction) {
      return;
    }
    if (container === els.templatePreviewOutput && typeof scheduleTemplateVirtualScroll === "function") {
      scheduleTemplateVirtualScroll();
    }
  }

  function finishVirtualScrollAdjustment(container, virtual, generation) {
    if (!virtual || Number(virtual.adjustmentGeneration) !== Number(generation)) {
      return;
    }
    virtual.adjustmentRaf = 0;
    virtual.lastScrollTop = Number(container && container.scrollTop) || 0;
    virtual.isAdjustingScroll = false;
    if (virtual.needsScrollSync) {
      queueVirtualScrollSync(container, virtual);
    }
  }

  function alignVirtualTargetAfterRender(container, virtual, selector, initialNode) {
    if (!container || !virtual) {
      return;
    }
    const generation = beginVirtualScrollAdjustment(virtual);

    const align = () => {
      if (Number(virtual.adjustmentGeneration) !== generation || !virtual.isAdjustingScroll) {
        return true;
      }
      const node = selector ? container.querySelector(selector) : initialNode;
      if (!node) {
        return true;
      }
      const offsetError = node.getBoundingClientRect().top - container.getBoundingClientRect().top - 10;
      if (Math.abs(offsetError) <= 1) {
        return true;
      }
      scrollElementInContainer(container, node, { mode: "start", padTop: 10, padBottom: 10 });
      return false;
    };

    const scheduleAdjustmentFrame = (callback) => {
      virtual.adjustmentRaf = requestAnimationFrame(() => {
        virtual.adjustmentRaf = 0;
        if (Number(virtual.adjustmentGeneration) !== generation || !virtual.isAdjustingScroll) {
          return;
        }
        callback();
      });
    };

    align();
    const settle = (remainingFrames) => {
      const isSettled = align();
      if (!isSettled && remainingFrames > 0) {
        scheduleAdjustmentFrame(() => settle(remainingFrames - 1));
        return;
      }
      scheduleAdjustmentFrame(() => finishVirtualScrollAdjustment(container, virtual, generation));
    };
    scheduleAdjustmentFrame(() => settle(4));
  }

  function setSelectedTemplateBlock(index, options) {
    return updateTemplateBlockSelection(index, {
      ...(options && typeof options === "object" ? options : {}),
      interactionMode: "replace"
    });
  }

  function measureInputLineMetrics() {
    const fallback = {
      lineCount: Math.max(1, Number(state.inputLineCount) || 1),
      nominalPitch: 18,
      effectivePitch: 18,
      paddingTop: 0,
      paddingBottom: 0
    };
    if (!els.inputText) {
      return fallback;
    }

    const lineCount = Math.max(1, Number(state.inputLineCount) || countInputLines(els.inputText.value || ""));
    let nominalPitch = 18;
    let paddingTop = 0;
    let paddingBottom = 0;
    try {
      const style = window.getComputedStyle(els.inputText);
      nominalPitch = Number.parseFloat(style && style.lineHeight ? style.lineHeight : "18") || 18;
      paddingTop = Number.parseFloat(style && style.paddingTop ? style.paddingTop : "0") || 0;
      paddingBottom = Number.parseFloat(style && style.paddingBottom ? style.paddingBottom : "0") || 0;
    } catch {
      // ignore
    }
    nominalPitch = Math.max(12, nominalPitch);

    let effectivePitch = nominalPitch;
    const scrollHeight = Math.max(0, Number(els.inputText.scrollHeight) || 0);
    const clientHeight = Math.max(0, Number(els.inputText.clientHeight) || 0);
    const contentHeight = scrollHeight - paddingTop - paddingBottom;
    const measuredPitch = lineCount > 0 ? (contentHeight / lineCount) : 0;
    const minPitch = nominalPitch * 0.9;
    const maxPitch = nominalPitch * 1.1;
    if (
      lineCount > 1
      && scrollHeight > (clientHeight + 1)
      && Number.isFinite(measuredPitch)
      && measuredPitch >= minPitch
      && measuredPitch <= maxPitch
    ) {
      effectivePitch = measuredPitch;
    }

    return {
      lineCount,
      nominalPitch,
      effectivePitch,
      paddingTop,
      paddingBottom
    };
  }

  function scheduleInputGutterVirtualRender() {
    const virtual = getInputGutterVirtualState();
    if (virtual.pendingRaf) {
      return;
    }
    virtual.pendingRaf = requestAnimationFrame(() => {
      virtual.pendingRaf = 0;
      renderInputGutterWindow({ force: false });
    });
  }

  function renderInputGutterWindow(options) {
    if (!els.inputText || !els.inputGutterContent) {
      return;
    }
    const opts = options && typeof options === "object" ? options : {};
    let force = opts.force === true;
    const virtual = getInputGutterVirtualState();
    const lineCount = Math.max(1, Number(state.inputLineCount) || 1);
    const scrollTop = Number(els.inputText.scrollTop || 0) || 0;
    const lineMetrics = measureInputLineMetrics();
    const lineHeight = Math.max(12, Number(lineMetrics.effectivePitch) || 18);
    if (Math.abs((Number(virtual.lineHeightPx) || 0) - lineHeight) > 0.0001) {
      force = true;
    }
    if (els.inputGutter && els.inputGutter.style) {
      els.inputGutter.style.setProperty("--input-line-pitch", `${lineHeight}px`);
    }
    const visibleLines = Math.max(1, Math.ceil((Number(els.inputText.clientHeight) || 0) / lineHeight));
    const overscanLines = Math.max(6, Math.ceil(visibleLines * 0.75));
    const firstVisibleLine = Math.max(1, Math.floor(scrollTop / lineHeight) + 1);
    const startLine = Math.max(1, firstVisibleLine - overscanLines);
    const endLine = Math.min(lineCount, startLine + visibleLines + (overscanLines * 2) - 1);

    const hasRangeChange = force
      || !virtual.isInitialized
      || startLine !== virtual.startLine
      || endLine !== virtual.endLine
      || lineCount !== virtual.lineCount;

    virtual.lineCount = lineCount;
    virtual.startLine = startLine;
    virtual.endLine = endLine;
    virtual.lineHeightPx = lineHeight;
    virtual.overscanLines = overscanLines;
    virtual.topPadPx = Math.max(0, (startLine - 1) * lineHeight);
    virtual.bottomPadPx = Math.max(0, (lineCount - endLine) * lineHeight);
    virtual.lastScrollTop = scrollTop;
    virtual.isInitialized = true;

    if (!hasRangeChange) {
      els.inputGutterContent.style.transform = `translateY(${-scrollTop}px)`;
      return;
    }

    state.inputGutterButtonsByLine = new Map();
    const frag = document.createDocumentFragment();

    const topSpacer = document.createElement("div");
    topSpacer.className = "gutter-spacer";
    topSpacer.style.height = `${virtual.topPadPx}px`;
    topSpacer.setAttribute("aria-hidden", "true");
    frag.appendChild(topSpacer);

    for (let line = startLine; line <= endLine; line += 1) {
      const row = document.createElement("div");
      row.className = "gutter-line";
      row.style.height = `${lineHeight}px`;

      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "gutter-jump";
      btn.textContent = "↪";
      btn.hidden = true;
      btn.setAttribute("data-line", String(line));
      row.appendChild(btn);

      const num = document.createElement("span");
      num.className = "gutter-num";
      num.textContent = String(line);
      row.appendChild(num);

      state.inputGutterButtonsByLine.set(line, btn);
      frag.appendChild(row);
    }

    const bottomSpacer = document.createElement("div");
    bottomSpacer.className = "gutter-spacer";
    bottomSpacer.style.height = `${virtual.bottomPadPx}px`;
    bottomSpacer.setAttribute("aria-hidden", "true");
    frag.appendChild(bottomSpacer);

    els.inputGutterContent.replaceChildren(frag);
    els.inputGutterContent.style.transform = `translateY(${-scrollTop}px)`;
    refreshInputGutterTargets();
  }

  function syncInputGutterScroll() {
    scheduleInputGutterVirtualRender();
  }

  function rebuildInputGutter() {
    if (!els.inputText || !els.inputGutterContent) {
      return;
    }

    const trimmed = String(els.inputText.value || "").trim();
    const isJsonLike = (trimmed.startsWith("{") || trimmed.startsWith("[")) && trimmed.length > 1;
    state.inputMode = isJsonLike ? "json" : "abap";
    state.inputLineCount = Math.max(1, countInputLines(els.inputText.value || ""));

    const virtual = getInputGutterVirtualState();
    virtual.lineHeightPx = measureInputLineMetrics().effectivePitch;
    renderInputGutterWindow({ force: true });
  }

  function computeInputGutterTargetsForTemplate() {
    const targets = new Map();
    const virtual = getTemplateVirtualStateForGutter();
    if (virtual.lineTargetMap instanceof Map && virtual.lineTargetMap.size) {
      for (const [line, target] of virtual.lineTargetMap.entries()) {
        targets.set(line, target);
      }
      return targets;
    }

    if (!els.templatePreviewOutput) {
      return targets;
    }

    const blocks = els.templatePreviewOutput.querySelectorAll(".template-block[data-template-index][data-line-start]");
    for (const block of Array.from(blocks)) {
      const line = Number(block.getAttribute("data-line-start")) || 0;
      const index = String(block.getAttribute("data-template-index") || "");
      if (!line || !index || targets.has(line)) {
        continue;
      }
      targets.set(line, { kind: "template", index });
    }
    return targets;
  }
  runtime.registerService("output", {
    normalizeEntryObjectForPath,
    walkObjects,
    computeLineOffsets,
    selectCodeLines,
    getSelectedTemplateIndexSet,
    getSortedSelectedTemplateIndexes,
    syncRenderedTemplateSelection,
    clearTemplateBlockSelection,
    pruneTemplateBlockSelection,
    selectTemplateBlockFromInteraction,
    countInputLines,
    refreshInputGutterTargets,
    onInputGutterClick,
    openJsonModal,
    openDescriptionOverridesJsonModal,
    switchDescriptionJsonBucket,
    saveDescriptionJsonBucket,
    deleteSelectedDescriptionJsonBucket,
    openTextModal,
    closeJsonModal,
    copyJsonToClipboard,
    stringifyDecl,
    getDeclTechName,
    stripAngleBrackets,
    stripDeclCategoryPrefix,
    isStructFieldDecl,
    getDeclDisplayName,
    buildDeclTitle,
    el,
    renderMeta,
    getObjectLabel,
    normalizeParsedJson,
    setSelectedTemplateBlock,
    measureInputLineMetrics,
    syncInputGutterScroll,
    rebuildInputGutter,
  });
})(window);
