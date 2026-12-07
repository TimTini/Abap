"use strict";

(function registerTemplateFormEditor(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before template form editor loads.");
  }

  const state = runtime.state;
  const els = runtime.els;
  const { TEMPLATE_FORM_EDITOR_PCT_STORAGE_KEY_V1 } = runtime.constants;
  let activeTemplateFormSplitController = null;

  const setTemplateConfigError = runtime.requireServiceMethod("runtimeState", "setTemplateConfigError");
  const setError = runtime.requireServiceMethod("runtimeState", "setError");
  const getDefaultTemplateConfig = runtime.requireServiceMethod("runtimeState", "getDefaultTemplateConfig");
  const cloneJsonValue = runtime.requireServiceMethod("runtimeState", "cloneJsonValue");
  const isTemplateOptionConfigKey = runtime.requireServiceMethod("runtimeState", "isTemplateOptionConfigKey");
  const parseRangeKey = runtime.requireServiceMethod("runtimeState", "parseRangeKey");
  const validateTemplateConfig = runtime.requireServiceMethod("runtimeState", "validateTemplateConfig");
  const isDeclLikeObject = runtime.requireServiceMethod("descriptions", "isDeclLikeObject");
  const openTemplateDynamicPage = runtime.requireServiceMethod("template", "openTemplateDynamicPage");
  const closeTemplateDynamicModal = runtime.requireServiceMethod("template", "closeTemplateDynamicModal");
  const applyTemplateConfigObject = runtime.requireServiceMethod("template", "applyTemplateConfigObject");
  const resolveTemplateMapForObject = runtime.requireServiceMethod("template", "resolveTemplateMapForObject");
  const buildTemplateBlockElement = runtime.requireServiceMethod("template", "buildTemplateBlockElement");
  const getRenderableObjectListForTemplate = runtime.requireServiceMethod("template", "getRenderableObjectListForTemplate");
  const isTemplateValueEntryLikeObject = runtime.requireServiceMethod("template", "isTemplateValueEntryLikeObject");
  const buildTemplateContextObject = runtime.requireServiceMethod("template", "buildTemplateContextObject");
  const collectTemplateDumpPaths = runtime.requireServiceMethod("template", "collectTemplateDumpPaths");

  function normalizeTemplateFormEditorPct(value) {
    const numeric = Number(value);
    if (!Number.isFinite(numeric) || numeric < 22 || numeric > 78) {
      return 58;
    }
    return Math.round(numeric);
  }

  function loadTemplateFormEditorPct() {
    const current = Number(state.templateFormEditorPct);
    if (Number.isFinite(current) && current >= 22 && current <= 78) {
      return Math.round(current);
    }

    let saved = null;
    try {
      saved = localStorage.getItem(TEMPLATE_FORM_EDITOR_PCT_STORAGE_KEY_V1);
    } catch {
      saved = null;
    }
    const normalized = normalizeTemplateFormEditorPct(saved);
    state.templateFormEditorPct = normalized;
    return normalized;
  }

  function applyTemplateFormEditorPct(value, options) {
    const opts = options && typeof options === "object" ? options : {};
    const normalized = normalizeTemplateFormEditorPct(value);
    state.templateFormEditorPct = normalized;

    if (activeTemplateFormSplitController && typeof activeTemplateFormSplitController.apply === "function") {
      activeTemplateFormSplitController.apply(normalized);
    }

    if (opts.save === false) {
      return normalized;
    }
    localStorage.setItem(TEMPLATE_FORM_EDITOR_PCT_STORAGE_KEY_V1, String(normalized));
    return normalized;
  }

  function openTemplateConfigModal() {
    const modal = openTemplateDynamicPage("Template Editor", { contentClass: "template-runtime-modal-content template-runtime-modal-wide" });
    modal.body.classList.add("template-config-modal-body");
    const prevJsonEl = els.templateConfigJson;
    const prevErrEl = els.templateConfigError;
    const PREVIEW_LIMIT = 4;
    let previewTimer = 0;
    const applyBtn = document.createElement("button");
    applyBtn.type = "button";
    applyBtn.className = "secondary";
    applyBtn.textContent = "Apply";
    modal.actions.prepend(applyBtn);

    const workspace = document.createElement("div");
    workspace.className = "template-config-workspace";
    modal.body.appendChild(workspace);
    const editorPane = document.createElement("div");
    editorPane.className = "template-config-editor-pane";
    const workspaceSplit = document.createElement("div");
    workspaceSplit.className = "template-config-workspace-split";
    workspaceSplit.setAttribute("role", "separator");
    workspaceSplit.setAttribute("tabindex", "0");
    workspaceSplit.setAttribute("aria-label", "Resize editor and live preview");

    const host = document.createElement("div");
    host.className = "template-config-editor-host";
    const excelStatusEl = document.createElement("div");
    excelStatusEl.className = "template-excel-status";
    excelStatusEl.hidden = true;
    const errEl = document.createElement("div");
    errEl.className = "template-error";
    editorPane.appendChild(host);
    editorPane.appendChild(excelStatusEl);
    editorPane.appendChild(errEl);

    const previewPane = document.createElement("section");
    previewPane.className = "template-config-live-preview";
    const previewHead = document.createElement("div");
    previewHead.className = "template-config-live-preview-head";
    const previewTitle = document.createElement("div");
    previewTitle.className = "template-config-live-preview-title";
    previewTitle.textContent = "Live preview";
    const previewMeta = document.createElement("div");
    previewMeta.className = "template-config-live-preview-meta";
    const previewNote = document.createElement("div");
    previewNote.className = "template-config-live-preview-note";
    previewNote.textContent = `Auto-update while editing • showing up to ${PREVIEW_LIMIT} matching objects`;
    previewHead.appendChild(previewTitle);
    previewHead.appendChild(previewMeta);
    previewHead.appendChild(previewNote);
    previewPane.appendChild(previewHead);
    const previewBody = document.createElement("div");
    previewBody.className = "template-config-live-preview-body muted";
    previewBody.textContent = "Preview unavailable.";
    previewPane.appendChild(previewBody);
    workspace.appendChild(editorPane);
    workspace.appendChild(workspaceSplit);
    workspace.appendChild(previewPane);

    let editorPct = loadTemplateFormEditorPct();
    const templateFormMaxWidthMq = window.matchMedia("(max-width: 1180px)");
    const applyTemplateWorkspaceSplit = () => {
      const stacked = templateFormMaxWidthMq.matches;
      workspaceSplit.setAttribute("aria-orientation", stacked ? "horizontal" : "vertical");
      editorPane.style.flex = `0 0 ${editorPct}%`;
      previewPane.style.flex = "1 1 0";
      editorPane.style.minWidth = stacked ? "0" : "220px";
      previewPane.style.minWidth = stacked ? "0" : "220px";
      editorPane.style.minHeight = stacked ? "120px" : "0";
      previewPane.style.minHeight = stacked ? "160px" : "0";
    };
    activeTemplateFormSplitController = {
      apply(nextPercent) {
        editorPct = normalizeTemplateFormEditorPct(nextPercent);
        applyTemplateWorkspaceSplit();
      }
    };
    applyTemplateWorkspaceSplit();
    const onTemplateFormSplitChanged = () => {
      applyTemplateWorkspaceSplit();
    };
    if (typeof templateFormMaxWidthMq.addEventListener === "function") {
      templateFormMaxWidthMq.addEventListener("change", onTemplateFormSplitChanged);
    } else if (typeof templateFormMaxWidthMq.addListener === "function") {
      templateFormMaxWidthMq.addListener(onTemplateFormSplitChanged);
    }
    let templateSplitDrag = null;
    const endTemplateSplitDrag = (ev) => {
      if (!templateSplitDrag) {
        return;
      }
      if (ev && templateSplitDrag.pointerId != null && ev.pointerId !== templateSplitDrag.pointerId) {
        return;
      }
      const pid = templateSplitDrag.pointerId;
      templateSplitDrag = null;
      workspace.classList.remove("is-resizing");
      try {
        applyTemplateFormEditorPct(editorPct);
      } catch {
        // ignore
      }
      if (typeof workspaceSplit.releasePointerCapture === "function" && pid != null) {
        try {
          workspaceSplit.releasePointerCapture(pid);
        } catch {
          // ignore
        }
      }
    };
    workspaceSplit.addEventListener("pointerdown", (ev) => {
      ev.preventDefault();
      templateSplitDrag = { pointerId: ev.pointerId };
      workspace.classList.add("is-resizing");
      if (typeof workspaceSplit.setPointerCapture === "function") {
        try {
          workspaceSplit.setPointerCapture(ev.pointerId);
        } catch {
          // ignore
        }
      }
    });
    workspaceSplit.addEventListener("pointermove", (ev) => {
      if (!templateSplitDrag || ev.pointerId !== templateSplitDrag.pointerId) {
        return;
      }
      const rect = workspace.getBoundingClientRect();
      const w = Math.max(1, rect.width);
      const h = Math.max(1, rect.height);
      const stacked = templateFormMaxWidthMq.matches;
      const ratio = stacked
        ? (ev.clientY - rect.top) / h
        : (ev.clientX - rect.left) / w;
      editorPct = Math.round(Math.min(78, Math.max(22, ratio * 100)));
      state.templateFormEditorPct = editorPct;
      applyTemplateWorkspaceSplit();
    });
    workspaceSplit.addEventListener("pointerup", endTemplateSplitDrag);
    workspaceSplit.addEventListener("pointercancel", endTemplateSplitDrag);
    workspaceSplit.addEventListener("keydown", (ev) => {
      const step = ev.shiftKey ? 5 : 2;
      const stacked = templateFormMaxWidthMq.matches;
      if (!stacked && (ev.key === "ArrowLeft" || ev.key === "ArrowRight")) {
        ev.preventDefault();
        editorPct = ev.key === "ArrowLeft"
          ? Math.max(22, editorPct - step)
          : Math.min(78, editorPct + step);
        state.templateFormEditorPct = editorPct;
        applyTemplateWorkspaceSplit();
        return;
      }
      if (stacked && (ev.key === "ArrowUp" || ev.key === "ArrowDown")) {
        ev.preventDefault();
        editorPct = ev.key === "ArrowUp"
          ? Math.max(22, editorPct - step)
          : Math.min(78, editorPct + step);
        state.templateFormEditorPct = editorPct;
        applyTemplateWorkspaceSplit();
      }
    });

    const OPTION_KEYS = new Set(["_options", "options", "ranges", "compact", "hideemptyrows", "hiderowswithoutvalues", "expandmultilinerows", "removeemptyrows", "removeemptyrowsadvanced", "removeemptyrowsadv", "expandarrayrows", "arraytorows"]);
    const FIELD_DEFS = [
      { key: "text", label: "Text", kind: "text" },
      { key: "background", label: "Background", kind: "color", fallback: "#ffffff" },
      { key: "border", label: "Border", kind: "suggest", opts: ["outside-thin"] },
      { key: "font", label: "Font", kind: "text" },
      { key: "font size", label: "Font Size", kind: "number" },
      { key: "font color", label: "Font Color", kind: "color", fallback: "#111111" },
      { key: "align", label: "Align", kind: "select", opts: ["", "left", "center", "right"] },
      { key: "valign", label: "VAlign", kind: "select", opts: ["", "top", "middle", "bottom"] },
      { key: "wrap", label: "Wrap", kind: "bool" },
      { key: "merge", label: "Merge", kind: "bool" },
      { key: "bold", label: "Bold", kind: "bool" },
      { key: "italic", label: "Italic", kind: "bool" },
      { key: "underline", label: "Underline", kind: "bool" }
    ];
    const isHexColorValue = (value) => /^#(?:[0-9a-f]{3}|[0-9a-f]{6})$/i.test(String(value || "").trim());
    const expandHexColorValue = (value) => {
      const raw = String(value || "").trim().toLowerCase();
      if (!/^#(?:[0-9a-f]{3}|[0-9a-f]{6})$/i.test(raw)) {
        return "";
      }
      if (raw.length === 4) {
        return "#" + raw.slice(1).split("").map((ch) => ch + ch).join("");
      }
      return raw;
    };
    const getColorPickerValue = (value, fallback) => {
      const expanded = expandHexColorValue(value);
      if (expanded) {
        return expanded;
      }
      return expandHexColorValue(fallback) || "#000000";
    };
    const buildTemplateConfigDomId = (...parts) => parts
      .map((part) => String(part || "").trim().replace(/[^a-z0-9_-]+/gi, "-").replace(/^-+|-+$/g, "").toLowerCase())
      .filter(Boolean)
      .join("-");
    const showErr = (m) => {
      const t = String(m || "").trim();
      errEl.textContent = t;
      if (typeof setTemplateConfigError === "function") {
        setTemplateConfigError(t);
      }
    };
    const showExcelStatus = (message, tone) => {
      const text = String(message || "").trim();
      excelStatusEl.textContent = text;
      excelStatusEl.hidden = !text;
      excelStatusEl.classList.toggle("is-success", tone === "success");
      excelStatusEl.classList.toggle("is-warning", tone === "warning");
    };
    const isOptionKey = (k) => (typeof isTemplateOptionConfigKey === "function")
      ? Boolean(isTemplateOptionConfigKey(k))
      : OPTION_KEYS.has(String(k || "").trim().toLowerCase());
    const base = state.templateConfig && typeof state.templateConfig === "object" ? state.templateConfig : getDefaultTemplateConfig();
    let draft = cloneJsonValue(base);
    if (!draft || typeof draft !== "object" || Array.isArray(draft)) {
      draft = getDefaultTemplateConfig();
    }
    draft.version = 1;
    if (!draft.templates || typeof draft.templates !== "object" || Array.isArray(draft.templates)) {
      draft.templates = {};
    }
    if (!Object.keys(draft.templates).length) {
      draft.templates.DEFAULT = {};
    }
    let selKey = Object.keys(draft.templates)[0] || "DEFAULT";
    let selRange = "";
    let pendingExcelImport = null;
    let excelPasteOpen = false;
    els.templateConfigError = errEl;
    els.templateConfigJson = null;
    showErr("");

    const clearPreviewTimer = () => {
      if (!previewTimer) {
        return;
      }
      clearTimeout(previewTimer);
      previewTimer = 0;
    };
    const setPreviewState = (metaText, noteText, message, warning) => {
      previewTitle.textContent = "Live preview";
      previewMeta.textContent = String(metaText || "").trim();
      previewNote.textContent = String(noteText || "").trim();
      previewNote.classList.toggle("is-warning", warning === true);
      previewBody.classList.add("muted");
      previewBody.replaceChildren();
      previewBody.textContent = String(message || "").trim() || "Preview unavailable.";
    };
    const buildPreviewConfig = () => {
      const preCheck = validateDraft();
      if (!preCheck.ok) {
        return { config: null, message: preCheck.messages[0] || "Template draft is invalid." };
      }
      const nextConfig = serializeDraft();
      const chk = validateTemplateConfig(nextConfig);
      if (!chk.valid) {
        return { config: null, message: chk.errors[0] || "Template config is invalid." };
      }
      return { config: nextConfig, message: "" };
    };
    const renderLivePreview = () => {
      const activeKey = String(selKey || "").trim();
      if (!state.data || !Array.isArray(state.renderObjects) || !state.renderObjects.length) {
        setPreviewState(
          activeKey ? `Key: ${activeKey}` : "",
          "Render ABAP first to unlock live preview.",
          "No parsed data loaded.",
          false
        );
        return;
      }
      if (typeof getRenderableObjectListForTemplate !== "function" || typeof resolveTemplateMapForObject !== "function" || typeof buildTemplateBlockElement !== "function") {
        setPreviewState(
          activeKey ? `Key: ${activeKey}` : "",
          "Preview helpers are unavailable in this runtime.",
          "Live preview is unavailable.",
          true
        );
        return;
      }
      const previewConfig = buildPreviewConfig();
      if (!previewConfig.config) {
        setPreviewState(
          activeKey ? `Key: ${activeKey}` : "",
          "Fix validation issues to resume preview.",
          previewConfig.message || "Template config is invalid.",
          true
        );
        return;
      }
      const items = getRenderableObjectListForTemplate({ includeHidden: true });
      if (!Array.isArray(items) || !items.length) {
        setPreviewState(
          activeKey ? `Key: ${activeKey}` : "",
          "There are no renderable objects right now.",
          "Nothing to preview.",
          false
        );
        return;
      }
      const matches = [];
      for (let index = 0; index < items.length; index += 1) {
        const item = items[index];
        const obj = item && typeof item === "object" ? item.obj : null;
        if (!obj) {
          continue;
        }
        const resolved = resolveTemplateMapForObject(obj, previewConfig.config);
        if (String((resolved && resolved.key) || "") === activeKey) {
          matches.push({ item, index });
        }
      }
      if (!matches.length) {
        setPreviewState(
          activeKey ? `Key: ${activeKey}` : "No template key selected",
          "Preview shows the objects that currently resolve to the selected key.",
          activeKey
            ? `No objects currently resolve to template key "${activeKey}".`
            : "Select a template key to preview.",
          false
        );
        return;
      }
      const fragment = document.createDocumentFragment();
      let renderedCount = 0;
      for (const match of matches.slice(0, PREVIEW_LIMIT)) {
        const block = buildTemplateBlockElement(match.item, match.index, previewConfig.config, false);
        if (!block) {
          continue;
        }
        fragment.appendChild(block);
        renderedCount += 1;
      }
      if (!renderedCount) {
        setPreviewState(
          activeKey ? `Key: ${activeKey}` : "",
          "The selected template key has matches, but preview blocks failed to render.",
          "Preview rendering failed.",
          true
        );
        return;
      }
      previewTitle.textContent = "Live preview";
      previewMeta.textContent = activeKey
        ? `Key: ${activeKey} • showing ${renderedCount}/${matches.length} matching objects`
        : `Showing ${renderedCount}/${matches.length} objects`;
      previewNote.textContent = "Preview refreshes while you edit.";
      previewNote.classList.remove("is-warning");
      previewBody.classList.remove("muted");
      previewBody.replaceChildren(fragment);
    };
    const scheduleLivePreview = (delayMs) => {
      clearPreviewTimer();
      previewTimer = setTimeout(() => {
        previewTimer = 0;
        renderLivePreview();
      }, Math.max(0, Number(delayMs) || 0));
    };
    const TEMPLATE_TOKEN_SUGGESTION_LIMIT = 12;
    const TEMPLATE_TOKEN_SUGGESTION_OBJECT_SAMPLE = 16;
    const TEMPLATE_TOKEN_CHAR_RE = /[A-Za-z0-9_.*\[\]-]/;
    const templateTokenSuggestionCache = new Map();
    const templateTokenSuggestionPriorityPaths = new Map();
    let activeTokenSuggest = null;

    const clearTemplateTokenSuggestionCache = () => {
      templateTokenSuggestionCache.clear();
      templateTokenSuggestionPriorityPaths.clear();
    };
    const hideTemplateTokenSuggest = (stateObj) => {
      const nextState = stateObj || activeTokenSuggest;
      if (!nextState || !nextState.popup) {
        if (!stateObj) {
          activeTokenSuggest = null;
        }
        return;
      }
      nextState.popup.hidden = true;
      nextState.popup.replaceChildren();
      nextState.items = [];
      nextState.activeIndex = -1;
      nextState.meta = null;
      if (!stateObj || activeTokenSuggest === nextState) {
        activeTokenSuggest = null;
      }
    };
    const getTemplateAutocompleteConfig = () => {
      const out = cloneJsonValue(draft);
      if (!out || typeof out !== "object" || Array.isArray(out)) {
        return { version: 1, templates: {} };
      }
      out.version = 1;
      if (!out.templates || typeof out.templates !== "object" || Array.isArray(out.templates)) {
        out.templates = {};
      }
      return out;
    };
    const isTemplateSourceDataDecl = (decl) => {
      const objectType = String(decl && decl.objectType || "").trim().toUpperCase();
      return Boolean(
        isDeclLikeObject(decl)
        && !decl.synthetic
        && !["PATH_DECL", "CONDITION_VALUE", "SYSTEM"].includes(objectType)
      );
    };
    const collectTemplateDataDeclFinalDescPaths = (contextObj) => {
      const out = new Set();
      const visit = (value, path) => {
        if (Array.isArray(value)) {
          value.forEach((item, index) => visit(item, `${path}[${index}]`));
          return;
        }
        if (!value || typeof value !== "object") {
          return;
        }
        if (
          isTemplateValueEntryLikeObject(value)
          && isTemplateSourceDataDecl(value.decl)
        ) {
          out.add(`${path}.decl.finalDesc`);
        }
        for (const key of Object.keys(value)) {
          if (key === "decl" || key === "children") {
            continue;
          }
          visit(value[key], `${path}.${key}`);
        }
      };
      for (const section of ["values", "extras"]) {
        if (contextObj && contextObj[section] && typeof contextObj[section] === "object") {
          visit(contextObj[section], section);
        }
      }
      return out;
    };
    const getTemplatePathSuggestionsForSelectedKey = () => {
      const activeKey = String(selKey || "").trim();
      if (!activeKey) {
        return [];
      }
      if (templateTokenSuggestionCache.has(activeKey)) {
        return templateTokenSuggestionCache.get(activeKey) || [];
      }
      if (
        !state.data
        || !Array.isArray(state.renderObjects)
        || !state.renderObjects.length
        || typeof collectTemplateDumpPaths !== "function"
        || typeof buildTemplateContextObject !== "function"
        || typeof resolveTemplateMapForObject !== "function"
      ) {
        templateTokenSuggestionCache.set(activeKey, []);
        templateTokenSuggestionPriorityPaths.set(activeKey, new Set());
        return [];
      }

      const items = getRenderableObjectListForTemplate({ includeHidden: true });
      const config = getTemplateAutocompleteConfig();
      const out = new Set();
      const preferredDeclFinalDescPaths = new Set();
      let sampledCount = 0;

      for (let index = 0; index < items.length; index += 1) {
        const item = items[index];
        const obj = item && typeof item === "object" ? item.obj : null;
        if (!obj) {
          continue;
        }
        const resolved = resolveTemplateMapForObject(obj, config);
        if (String((resolved && resolved.key) || "") !== activeKey) {
          continue;
        }

        const contextObj = buildTemplateContextObject(obj, index + 1);
        collectTemplateDataDeclFinalDescPaths(contextObj).forEach((path) => preferredDeclFinalDescPaths.add(path));
        const paths = collectTemplateDumpPaths(contextObj);
        for (const path of Array.isArray(paths) ? paths : []) {
          const normalized = String(path || "").trim();
          if (normalized) {
            out.add(normalized);
            if (normalized.startsWith("keywords.")) {
              out.add(`keyword.${normalized.slice("keywords.".length)}`);
            }
          }
        }

        sampledCount += 1;
        if (sampledCount >= TEMPLATE_TOKEN_SUGGESTION_OBJECT_SAMPLE) {
          break;
        }
      }

      const suggestions = Array.from(out).sort((left, right) => {
        const leftIsPreferredDeclFinalDesc = preferredDeclFinalDescPaths.has(left);
        const rightIsPreferredDeclFinalDesc = preferredDeclFinalDescPaths.has(right);
        if (leftIsPreferredDeclFinalDesc !== rightIsPreferredDeclFinalDesc) {
          return leftIsPreferredDeclFinalDesc ? -1 : 1;
        }
        const leftLower = String(left || "").toLowerCase();
        const rightLower = String(right || "").toLowerCase();
        const leftRank = leftLower.startsWith("values.") ? 0 : (leftLower.startsWith("extras.") ? 1 : 2);
        const rightRank = rightLower.startsWith("values.") ? 0 : (rightLower.startsWith("extras.") ? 1 : 2);
        if (leftRank !== rightRank) {
          return leftRank - rightRank;
        }
        const leftDepth = String(left || "").split(".").length;
        const rightDepth = String(right || "").split(".").length;
        if (leftDepth !== rightDepth) {
          return leftDepth - rightDepth;
        }
        if (String(left || "").length !== String(right || "").length) {
          return String(left || "").length - String(right || "").length;
        }
        return String(left || "").localeCompare(String(right || ""));
      });
      templateTokenSuggestionPriorityPaths.set(activeKey, preferredDeclFinalDescPaths);
      templateTokenSuggestionCache.set(activeKey, suggestions);
      return suggestions;
    };
    const getTemplateTokenQueryMeta = (input) => {
      if (!input || typeof input.value !== "string") {
        return null;
      }
      const value = String(input.value || "");
      const selectionStart = Number.isFinite(Number(input.selectionStart))
        ? Number(input.selectionStart)
        : value.length;
      const caret = Math.max(0, Math.min(value.length, selectionStart));
      const beforeCaret = value.slice(0, caret);
      const openIndex = beforeCaret.lastIndexOf("{");
      const closeIndex = beforeCaret.lastIndexOf("}");
      if (openIndex < 0 || closeIndex > openIndex) {
        return null;
      }
      const query = beforeCaret.slice(openIndex + 1);
      if (/[{}\r\n]/.test(query) || /\s/.test(query)) {
        return null;
      }

      let tokenTailEnd = caret;
      while (tokenTailEnd < value.length && TEMPLATE_TOKEN_CHAR_RE.test(value[tokenTailEnd])) {
        tokenTailEnd += 1;
      }
      const hasClosingBrace = value[tokenTailEnd] === "}";
      const replaceEnd = hasClosingBrace ? tokenTailEnd + 1 : tokenTailEnd;

      return {
        query,
        openIndex,
        replaceEnd,
        hasClosingBrace
      };
    };
    const filterTemplateTokenSuggestions = (query, allSuggestions) => {
      const rawQuery = String(query || "").trim().toLowerCase();
      const activeKey = String(selKey || "").trim();
      const preferredDeclFinalDescPaths = templateTokenSuggestionPriorityPaths.get(activeKey) || new Set();
      const ranked = [];
      for (const suggestion of Array.isArray(allSuggestions) ? allSuggestions : []) {
        const value = String(suggestion || "").trim();
        if (!value) {
          continue;
        }
        const lowered = value.toLowerCase();
        let rank = 99;
        if (!rawQuery) {
          rank = lowered.startsWith("values.") ? 0 : (lowered.startsWith("extras.") ? 1 : 2);
        } else if (lowered.startsWith(rawQuery)) {
          rank = 0;
        } else if (lowered.includes(`.${rawQuery}`)) {
          rank = 1;
        } else if (lowered.includes(rawQuery)) {
          rank = 2;
        }
        if (rank === 99) {
          continue;
        }
        ranked.push({ value, rank });
      }
      ranked.sort((left, right) => {
        if (left.rank !== right.rank) {
          return left.rank - right.rank;
        }
        const leftIsPreferredDeclFinalDesc = preferredDeclFinalDescPaths.has(left.value);
        const rightIsPreferredDeclFinalDesc = preferredDeclFinalDescPaths.has(right.value);
        if (leftIsPreferredDeclFinalDesc !== rightIsPreferredDeclFinalDesc) {
          return leftIsPreferredDeclFinalDesc ? -1 : 1;
        }
        const leftDepth = left.value.split(".").length;
        const rightDepth = right.value.split(".").length;
        if (leftDepth !== rightDepth) {
          return leftDepth - rightDepth;
        }
        if (left.value.length !== right.value.length) {
          return left.value.length - right.value.length;
        }
        return left.value.localeCompare(right.value);
      });
      return ranked.slice(0, TEMPLATE_TOKEN_SUGGESTION_LIMIT).map((item) => item.value);
    };
    const renderTemplateTokenSuggestions = (stateObj) => {
      if (!stateObj || !stateObj.popup) {
        return;
      }
      const items = Array.isArray(stateObj.items) ? stateObj.items : [];
      if (!items.length) {
        hideTemplateTokenSuggest(stateObj);
        return;
      }
      const activeIndex = Math.max(0, Math.min(items.length - 1, Number(stateObj.activeIndex) || 0));
      stateObj.activeIndex = activeIndex;
      const fragment = document.createDocumentFragment();
      items.forEach((item, index) => {
        const btn = document.createElement("button");
        btn.type = "button";
        btn.className = `template-config-token-option${index === activeIndex ? " is-active" : ""}`;
        btn.textContent = item;
        btn.addEventListener("mousedown", (ev) => {
          ev.preventDefault();
        });
        btn.addEventListener("click", () => {
          if (!stateObj.input || !stateObj.meta) {
            return;
          }
          const input = stateObj.input;
          const currentValue = String(input.value || "");
          const before = currentValue.slice(0, stateObj.meta.openIndex + 1);
          const after = currentValue.slice(stateObj.meta.replaceEnd);
          const nextValue = `${before}${item}${stateObj.meta.hasClosingBrace ? "" : "}"}${after}`;
          const nextCaret = before.length + item.length + (stateObj.meta.hasClosingBrace ? 0 : 1);
          input.value = nextValue;
          try {
            input.setSelectionRange(nextCaret, nextCaret);
          } catch {
            // ignore
          }
          hideTemplateTokenSuggest(stateObj);
          input.dispatchEvent(new Event("input", { bubbles: true }));
          input.focus();
          setTimeout(() => {
            refreshTemplateTokenSuggest(input, stateObj.popup);
          }, 0);
        });
        fragment.appendChild(btn);
      });
      stateObj.popup.hidden = false;
      stateObj.popup.replaceChildren(fragment);
    };
    const refreshTemplateTokenSuggest = (input, popup) => {
      if (!input || !popup) {
        hideTemplateTokenSuggest();
        return;
      }
      const meta = getTemplateTokenQueryMeta(input);
      if (!meta) {
        popup.hidden = true;
        popup.replaceChildren();
        if (activeTokenSuggest && activeTokenSuggest.input === input) {
          hideTemplateTokenSuggest(activeTokenSuggest);
        }
        return;
      }
      const suggestions = filterTemplateTokenSuggestions(meta.query, getTemplatePathSuggestionsForSelectedKey());
      if (!suggestions.length) {
        popup.hidden = true;
        popup.replaceChildren();
        if (activeTokenSuggest && activeTokenSuggest.input === input) {
          hideTemplateTokenSuggest(activeTokenSuggest);
        }
        return;
      }
      if (activeTokenSuggest && activeTokenSuggest.input !== input) {
        hideTemplateTokenSuggest(activeTokenSuggest);
      }
      activeTokenSuggest = {
        input,
        popup,
        meta,
        items: suggestions,
        activeIndex: 0
      };
      renderTemplateTokenSuggestions(activeTokenSuggest);
    };
    const bindTemplateTokenSuggestInput = (input, popup) => {
      if (!input || !popup) {
        return;
      }
      input.addEventListener("focus", () => {
        refreshTemplateTokenSuggest(input, popup);
      });
      input.addEventListener("input", () => {
        refreshTemplateTokenSuggest(input, popup);
      });
      input.addEventListener("click", () => {
        refreshTemplateTokenSuggest(input, popup);
      });
      input.addEventListener("keyup", (ev) => {
        if (ev.key === "ArrowDown" || ev.key === "ArrowUp") {
          return;
        }
        refreshTemplateTokenSuggest(input, popup);
      });
      input.addEventListener("keydown", (ev) => {
        if (!activeTokenSuggest || activeTokenSuggest.input !== input || activeTokenSuggest.popup !== popup || popup.hidden) {
          return;
        }
        const itemCount = Array.isArray(activeTokenSuggest.items) ? activeTokenSuggest.items.length : 0;
        if (!itemCount) {
          return;
        }
        if (ev.key === "ArrowDown") {
          ev.preventDefault();
          activeTokenSuggest.activeIndex = (activeTokenSuggest.activeIndex + 1) % itemCount;
          renderTemplateTokenSuggestions(activeTokenSuggest);
          return;
        }
        if (ev.key === "ArrowUp") {
          ev.preventDefault();
          activeTokenSuggest.activeIndex = (activeTokenSuggest.activeIndex - 1 + itemCount) % itemCount;
          renderTemplateTokenSuggestions(activeTokenSuggest);
          return;
        }
        if (ev.key === "Enter" || ev.key === "Tab") {
          const current = activeTokenSuggest.items[activeTokenSuggest.activeIndex];
          if (!current) {
            return;
          }
          ev.preventDefault();
          const button = popup.querySelector(".template-config-token-option.is-active");
          if (button instanceof HTMLElement) {
            button.click();
          }
          return;
        }
        if (ev.key === "Escape") {
          ev.preventDefault();
          hideTemplateTokenSuggest(activeTokenSuggest);
        }
      });
      input.addEventListener("blur", () => {
        setTimeout(() => {
          if (activeTokenSuggest && activeTokenSuggest.input === input) {
            hideTemplateTokenSuggest(activeTokenSuggest);
          }
        }, 0);
      });
    };

    const tdef = (k, create) => {
      const key = String(k || "").trim();
      if (!key) return null;
      let def = draft.templates[key];
      if ((!def || typeof def !== "object" || Array.isArray(def)) && create) {
        def = {};
        draft.templates[key] = def;
      }
      if (!def || typeof def !== "object" || Array.isArray(def)) return null;
      const hasRanges = Object.prototype.hasOwnProperty.call(def, "ranges") && def.ranges && typeof def.ranges === "object" && !Array.isArray(def.ranges);
      return { def, ranges: hasRanges ? def.ranges : def, hasRanges };
    };
    const listRanges = (k) => {
      const info = tdef(k, true);
      if (!info) return [];
      const out = [];
      for (const rk of Object.keys(info.ranges)) {
        if (isOptionKey(rk)) continue;
        const v = info.ranges[rk];
        out.push({ rangeKey: rk, cell: (v && typeof v === "object" && !Array.isArray(v)) ? v : { text: String(v === undefined || v === null ? "" : v) } });
      }
      return out;
    };
    const readOpts = (k) => {
      const info = tdef(k, true);
      const out = { hideEmptyRows: true, hideRowsWithoutValues: true, expandMultilineRows: false, squareCells: true, squareCellSize: 18 };
      if (!info) return out;
      const setB = (x, v) => { if (!(v === undefined || v === null || v === "")) out[x] = Boolean(v); };
      const setN = (x, v, min, max) => {
        if (v === undefined || v === null || v === "") return;
        const num = Number(v);
        if (!Number.isFinite(num)) return;
        out[x] = Math.min(max, Math.max(min, Math.round(num)));
      };
      for (const src of [info.def.options, info.def._options]) {
        if (!src || typeof src !== "object" || Array.isArray(src)) continue;
        setB("hideEmptyRows", src.hideEmptyRows);
        setB("hideRowsWithoutValues", src.hideRowsWithoutValues);
        setB("expandMultilineRows", src.expandMultilineRows);
        setB("squareCells", src.squareCells ?? src.squareCellsEnabled ?? src.fixedSquareCells);
        setN("squareCellSize", src.squareCellSize ?? src.squareCellSizePx ?? src.cellSize ?? src.cellSizePx, 16, 240);
      }
      setB("hideEmptyRows", info.def.compact);
      setB("hideEmptyRows", info.def.hideEmptyRows);
      setB("hideRowsWithoutValues", info.def.hideRowsWithoutValues);
      setB("hideRowsWithoutValues", info.def.removeEmptyRows || info.def.removeEmptyRowsAdvanced || info.def.removeEmptyRowsAdv);
      setB("expandMultilineRows", info.def.expandMultilineRows || info.def.expandArrayRows || info.def.arrayToRows);
      setB("squareCells", info.def.squareCells ?? info.def.squareCellsEnabled ?? info.def.fixedSquareCells);
      setN("squareCellSize", info.def.squareCellSize ?? info.def.squareCellSizePx ?? info.def.cellSize ?? info.def.cellSizePx, 16, 240);
      setB("squareCells", info.ranges.squareCells ?? info.ranges.squareCellsEnabled ?? info.ranges.fixedSquareCells);
      setN("squareCellSize", info.ranges.squareCellSize ?? info.ranges.squareCellSizePx ?? info.ranges.cellSize ?? info.ranges.cellSizePx, 16, 240);
      return out;
    };
    const setOpt = (k, name, v) => {
      const info = tdef(k, true);
      if (!info) return;
      const next = info.def._options && typeof info.def._options === "object" && !Array.isArray(info.def._options) ? info.def._options : {};
      next[name] = Boolean(v);
      info.def._options = next;
      scheduleLivePreview(80);
    };
    const nextRangeKey = (k) => {
      const info = tdef(k, true);
      if (!info) return "A1";
      const used = new Set(Object.keys(info.ranges).map((x) => String(x || "").trim().toUpperCase()));
      for (let i = 1; i <= 9999; i += 1) {
        const key = `A${i}`;
        if (!used.has(key)) return key;
      }
      return `A${Date.now()}`;
    };
    const setCell = (k, r, f, v) => {
      const info = tdef(k, true);
      if (!info) return;
      const cur = info.ranges[r];
      const cell = cur && typeof cur === "object" && !Array.isArray(cur) ? cur : {};
      if (f === "text") cell.text = String(v === undefined || v === null ? "" : v);
      else if (f === "font size") {
        const raw = String(v === undefined || v === null ? "" : v).trim();
        if (!raw) delete cell["font size"];
        else cell["font size"] = raw;
      } else if (f === "background" || f === "font color") {
        const raw = String(v === undefined || v === null ? "" : v).trim();
        if (!raw) delete cell[f];
        else cell[f] = isHexColorValue(raw) ? expandHexColorValue(raw) : raw;
      } else if (f === "wrap" || f === "merge" || f === "bold" || f === "italic" || f === "underline") cell[f] = Boolean(v);
      else {
        const txt = String(v === undefined || v === null ? "" : v).trim();
        if (!txt) delete cell[f];
        else cell[f] = txt;
      }
      info.ranges[r] = cell;
      scheduleLivePreview(80);
    };
    const validateDraft = () => {
      const msg = [];
      for (const key of Object.keys(draft.templates)) {
        for (const e of listRanges(key)) {
          try { parseRangeKey(e.rangeKey); } catch (er) { msg.push(`[${key}] ${e.rangeKey}: ${er && er.message ? er.message : "Invalid range."}`); }
          if (Object.prototype.hasOwnProperty.call(e.cell, "font size")) {
            const raw = String(e.cell["font size"] === undefined || e.cell["font size"] === null ? "" : e.cell["font size"]).trim();
            if (raw && !Number.isFinite(Number(raw))) msg.push(`[${key}] ${e.rangeKey}: Font size must be numeric.`);
          }
          for (const colorKey of ["background", "font color"]) {
            if (!Object.prototype.hasOwnProperty.call(e.cell, colorKey)) {
              continue;
            }
            const raw = String(e.cell[colorKey] === undefined || e.cell[colorKey] === null ? "" : e.cell[colorKey]).trim();
            if (raw && !isHexColorValue(raw)) {
              const label = colorKey === "font color" ? "Font color" : "Background";
              msg.push(`[${key}] ${e.rangeKey}: ${label} must be a hex color like #aabbcc.`);
            }
          }
        }
      }
      return { ok: msg.length === 0, messages: msg };
    };
    const serializeDraft = () => {
      const out = cloneJsonValue(draft) || getDefaultTemplateConfig();
      out.version = 1;
      if (!out.templates || typeof out.templates !== "object" || Array.isArray(out.templates)) out.templates = {};
      for (const key of Object.keys(out.templates)) {
        const def = out.templates[key];
        if (!def || typeof def !== "object" || Array.isArray(def)) continue;
        const hasRanges = Object.prototype.hasOwnProperty.call(def, "ranges") && def.ranges && typeof def.ranges === "object" && !Array.isArray(def.ranges);
        const ranges = hasRanges ? def.ranges : def;
        const opts = readOpts(key);
        def._options = {
          hideEmptyRows: Boolean(opts.hideEmptyRows),
          hideRowsWithoutValues: Boolean(opts.hideRowsWithoutValues),
          expandMultilineRows: Boolean(opts.expandMultilineRows),
          squareCells: opts.squareCells !== false,
          squareCellSize: Math.min(240, Math.max(16, Math.round(Number(opts.squareCellSize) || 18)))
        };
        delete def.options; delete def.compact; delete def.hideEmptyRows; delete def.hideRowsWithoutValues; delete def.expandMultilineRows;
        delete def.removeEmptyRows; delete def.removeEmptyRowsAdvanced; delete def.removeEmptyRowsAdv; delete def.expandArrayRows; delete def.arrayToRows;
        for (const rk of Object.keys(ranges)) {
          if (isOptionKey(rk)) continue;
          const cell = ranges[rk];
          if (!cell || typeof cell !== "object" || Array.isArray(cell)) continue;
          if (Object.prototype.hasOwnProperty.call(cell, "font size")) {
            const raw = String(cell["font size"] === undefined || cell["font size"] === null ? "" : cell["font size"]).trim();
            if (!raw) delete cell["font size"];
            else cell["font size"] = Number(raw);
          }
        }
      }
      return out;
    };
    const columnNumberToLabel = (col) => {
      let n = Math.max(1, Math.floor(Number(col) || 1));
      let label = "";
      while (n > 0) {
        const rem = (n - 1) % 26;
        label = String.fromCharCode(65 + rem) + label;
        n = Math.floor((n - 1) / 26);
      }
      return label;
    };
    const makeCellKey = (row, col) => `${columnNumberToLabel(col)}${Math.max(1, Math.floor(Number(row) || 1))}`;
    const normalizeRangeKeyForBuilder = (rangeKey) => {
      try {
        const parsed = parseRangeKey(rangeKey);
        if (!parsed) {
          return "A1";
        }
        const startKey = makeCellKey(parsed.r1, parsed.c1);
        const endKey = makeCellKey(parsed.r2, parsed.c2);
        return startKey === endKey ? startKey : `${startKey}:${endKey}`;
      } catch {
        return "A1";
      }
    };
    const makeRangeKeyFromBounds = (r1, c1, r2, c2) => {
      const top = Math.min(Number(r1) || 1, Number(r2) || 1);
      const left = Math.min(Number(c1) || 1, Number(c2) || 1);
      const bottom = Math.max(Number(r1) || 1, Number(r2) || 1);
      const right = Math.max(Number(c1) || 1, Number(c2) || 1);
      const startKey = makeCellKey(top, left);
      const endKey = makeCellKey(bottom, right);
      return startKey === endKey ? startKey : `${startKey}:${endKey}`;
    };
    const getBuilderSelection = () => {
      const rangeKey = normalizeRangeKeyForBuilder(selRange || "A1");
      try {
        const parsed = parseRangeKey(rangeKey);
        if (parsed) {
          return parsed;
        }
      } catch {
        // fallback below
      }
      return { r1: 1, c1: 1, r2: 1, c2: 1, key: "A1" };
    };
    const isSingleBuilderSelection = () => {
      const selection = getBuilderSelection();
      return selection.r1 === selection.r2 && selection.c1 === selection.c2;
    };
    const rangesOverlapForBuilder = (left, right) => Boolean(left && right)
      && !(left.r2 < right.r1 || left.r1 > right.r2 || left.c2 < right.c1 || left.c1 > right.c2);
    const rangeContainsCellForBuilder = (range, row, col) => Boolean(range)
      && row >= range.r1 && row <= range.r2 && col >= range.c1 && col <= range.c2;
    const rangeAreaForBuilder = (range) => {
      if (!range) return Number.POSITIVE_INFINITY;
      return Math.max(1, range.r2 - range.r1 + 1) * Math.max(1, range.c2 - range.c1 + 1);
    };
    const getCurrentCell = () => {
      const info = tdef(selKey, true);
      if (!info) return {};
      const normalized = normalizeRangeKeyForBuilder(selRange || "A1");
      const current = info.ranges[normalized];
      if (current && typeof current === "object" && !Array.isArray(current)) {
        return current;
      }
      return {};
    };
    const ensureSelectedCell = () => {
      const info = tdef(selKey, true);
      if (!info) return null;
      const normalized = normalizeRangeKeyForBuilder(selRange || "A1");
      selRange = normalized;
      const current = info.ranges[normalized];
      if (current && typeof current === "object" && !Array.isArray(current)) {
        return current;
      }
      info.ranges[normalized] = {};
      return info.ranges[normalized];
    };
    const setSelectedCellField = (field, value) => {
      const normalized = normalizeRangeKeyForBuilder(selRange || "A1");
      selRange = normalized;
      setCell(selKey, normalized, field, value);
    };
    const setSelectedRangeKey = (nextRangeKey) => {
      const normalized = normalizeRangeKeyForBuilder(nextRangeKey || "A1");
      const info = tdef(selKey, true);
      if (!info) {
        selRange = normalized;
        return true;
      }
      const oldKey = normalizeRangeKeyForBuilder(selRange || normalized);
      if (oldKey === normalized) {
        selRange = normalized;
        return true;
      }
      if (Object.prototype.hasOwnProperty.call(info.ranges, normalized)) {
        showErr(`Range ${normalized} already exists.`);
        return false;
      }
      const current = info.ranges[oldKey];
      if (current && typeof current === "object" && !Array.isArray(current)) {
        delete info.ranges[oldKey];
        info.ranges[normalized] = current;
      } else {
        info.ranges[normalized] = {};
      }
      selRange = normalized;
      showErr("");
      scheduleLivePreview(80);
      return true;
    };
    const getTemplateGridEntries = () => listRanges(selKey)
      .map((entry) => {
        try {
          const parsed = parseRangeKey(entry.rangeKey);
          return parsed ? { ...entry, parsed, area: rangeAreaForBuilder(parsed) } : null;
        } catch {
          return null;
        }
      })
      .filter(Boolean)
      .sort((left, right) => {
        if (left.area !== right.area) return right.area - left.area;
        return String(left.rangeKey || "").localeCompare(String(right.rangeKey || ""));
      });
    const getBuilderGridSize = () => {
      let rows = 8;
      let cols = 8;
      for (const entry of getTemplateGridEntries()) {
        rows = Math.max(rows, Number(entry.parsed.r2) || 1);
        cols = Math.max(cols, Number(entry.parsed.c2) || 1);
      }
      const selection = getBuilderSelection();
      rows = Math.max(rows, selection.r2);
      cols = Math.max(cols, selection.c2);
      return { rows: Math.min(Math.max(rows + 1, 8), 40), cols: Math.min(Math.max(cols + 1, 8), 26) };
    };
    const getEntriesForGridCell = (row, col) => getTemplateGridEntries()
      .filter((entry) => rangeContainsCellForBuilder(entry.parsed, row, col))
      .sort((left, right) => right.area - left.area);
    const applyStyleToGridCell = (td, cell, matches, row, col) => {
      const cfg = cell && typeof cell === "object" ? cell : {};
      if (cfg.background) td.style.backgroundColor = String(cfg.background);
      if (cfg["font color"]) td.style.color = String(cfg["font color"]);
      if (cfg["font size"]) td.style.fontSize = `${Number(cfg["font size"]) || 10}pt`;
      if (cfg["font family"] || cfg.font) td.style.fontFamily = String(cfg["font family"] || cfg.font);
      if (cfg.align) td.style.textAlign = String(cfg.align);
      if (cfg.valign) td.style.verticalAlign = String(cfg.valign);
      if (cfg.bold) td.style.fontWeight = "700";
      if (cfg.italic) td.style.fontStyle = "italic";
      if (cfg.underline) td.style.textDecoration = "underline";
      const borderLine = "2px solid #111111";
      for (const entry of Array.isArray(matches) ? matches : []) {
        if (!entry.cell || entry.cell.border !== "outside-thin") continue;
        if (row === entry.parsed.r1) td.style.borderTop = borderLine;
        if (col === entry.parsed.c2) td.style.borderRight = borderLine;
        if (row === entry.parsed.r2) td.style.borderBottom = borderLine;
        if (col === entry.parsed.c1) td.style.borderLeft = borderLine;
      }
    };
    const insertPlaceholderIntoText = (text, placeholder) => {
      const raw = String(placeholder || "").trim();
      if (!raw) return String(text || "");
      const token = raw.startsWith("{") && raw.endsWith("}") ? raw : `{${raw}}`;
      const current = String(text || "");
      return current ? `${current}${token}` : token;
    };
    const applyDetailedFormatToCell = (cell, backgroundColor) => {
      cell.background = backgroundColor;
      cell.border = "outside-thin";
      cell.font = "MS PGothic";
      cell["font color"] = "#111111";
      cell["font size"] = 10;
      cell["font family"] = "default";
      cell.bold = false;
      cell.italic = false;
      cell.underline = false;
      cell.merge = false;
      cell.align = "left";
      cell.valign = "top";
      cell.wrap = false;
    };
    const applyPaletteToolToSelection = (tool, options) => {
      const type = String(tool || "").trim().toLowerCase();
      const opts = options && typeof options === "object" ? options : {};
      const targetRange = normalizeRangeKeyForBuilder(opts.rangeKey || selRange || "A1");
      selRange = targetRange;
      const cell = ensureSelectedCell() || {};
      if (type === "text") {
        if (!Object.prototype.hasOwnProperty.call(cell, "text") || String(cell.text || "") === "") {
          setSelectedCellField("text", "Text");
        }
      } else if (type === "placeholder") {
        const selectedPath = String(opts.placeholder || "").trim() || String(getTemplatePathSuggestionsForSelectedKey()[0] || "values.name.finalDesc");
        setSelectedCellField("text", insertPlaceholderIntoText(cell.text, selectedPath));
      } else if (type === "format-blue") {
        applyDetailedFormatToCell(cell, "#dbeef4");
      } else if (type === "format-white") {
        applyDetailedFormatToCell(cell, "#ffffff");
      }
      showErr("");
      renderActive();
    };
    const makeBuilderButton = (label, onClick, extraClass) => {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = `secondary${extraClass ? ` ${extraClass}` : ""}`;
      btn.textContent = label;
      btn.addEventListener("click", onClick);
      return btn;
    };
    const renderOptionToggle = (parent, name) => {
      const opts = readOpts(selKey);
      const label = document.createElement("label");
      label.className = "toggle";
      const input = document.createElement("input");
      input.type = "checkbox";
      input.checked = Boolean(opts[name]);
      input.addEventListener("change", () => {
        setOpt(selKey, name, input.checked);
        showErr("");
        renderActive();
      });
      label.appendChild(input);
      label.appendChild(document.createTextNode(name));
      parent.appendChild(label);
    };
    const renderBuilderCellContent = (td, text) => {
      td.replaceChildren();
      const raw = String(text || "");
      if (!raw) {
        const empty = document.createElement("span");
        empty.className = "template-builder-empty-cell";
        empty.textContent = "＋";
        td.appendChild(empty);
        return;
      }
      const parts = raw.split(/(\{[^{}]+\})/g);
      for (const part of parts) {
        if (!part) {
          continue;
        }
        const span = document.createElement("span");
        if (/^\{[^{}]+\}$/.test(part)) {
          span.className = "template-builder-placeholder-token";
        }
        span.textContent = part;
        td.appendChild(span);
      }
    };
    let builderDragging = false;
    let builderDragAnchor = null;
    const stopBuilderDrag = () => {
      if (!builderDragging) {
        return;
      }
      builderDragging = false;
      builderDragAnchor = null;
      renderActive();
    };
    document.addEventListener("pointerup", stopBuilderDrag);
    document.addEventListener("pointercancel", stopBuilderDrag);



    function renderForm() {
      els.templateConfigJson = null;
      const root = document.createElement("div");
      root.className = "template-config-builder";
      const keys = Object.keys(draft.templates);
      if (!keys.includes(selKey)) selKey = keys[0] || "DEFAULT";
      if (!selRange) selRange = listRanges(selKey)[0]?.rangeKey || "A1";
      selRange = normalizeRangeKeyForBuilder(selRange);

      const topbar = document.createElement("div");
      topbar.className = "template-builder-topbar";
      root.appendChild(topbar);

      const keyField = document.createElement("label");
      keyField.className = "template-builder-field template-builder-key-field";
      const keyLabel = document.createElement("span");
      keyLabel.textContent = "Template Key";
      const keySelect = document.createElement("select");
      keySelect.className = "template-config-select";
      for (const key of keys) {
        const option = document.createElement("option");
        option.value = key;
        option.textContent = key;
        keySelect.appendChild(option);
      }
      keySelect.value = selKey;
      keySelect.addEventListener("change", () => {
        selKey = keySelect.value;
        selRange = listRanges(selKey)[0]?.rangeKey || "A1";
        pendingExcelImport = null;
        excelPasteOpen = false;
        showExcelStatus("");
        showErr("");
        renderActive();
      });
      keyField.appendChild(keyLabel);
      keyField.appendChild(keySelect);
      topbar.appendChild(keyField);

      const keyActions = document.createElement("div");
      keyActions.className = "template-builder-key-actions";
      keyActions.appendChild(makeBuilderButton("Copy to Excel", async () => {
        const excel = runtime.services.templateExcel;
        const info = tdef(selKey, false);
        if (!excel || !info) {
          showErr("Excel template service is unavailable.");
          return;
        }
        try {
          const payload = excel.buildClipboardPayload(selKey, info.def);
          const richCopy = await excel.writeClipboard(payload);
          showErr("");
          showExcelStatus(
            richCopy
              ? `Copied raw template "${selKey}" to Excel.`
              : `Copied "${selKey}" as TSV because rich clipboard is unavailable.`,
            richCopy ? "success" : "warning"
          );
        } catch (error) {
          showExcelStatus("");
          showErr(error && error.message ? error.message : "Copy to Excel failed.");
        }
      }));
      keyActions.appendChild(makeBuilderButton("Paste from Excel", () => {
        pendingExcelImport = null;
        excelPasteOpen = true;
        showExcelStatus("");
        showErr("");
        renderActive();
        host.querySelector(".template-excel-paste-zone")?.focus();
      }));
      keyActions.appendChild(makeBuilderButton("Add Key", () => {
        let i = 1;
        let key = "NEW_TEMPLATE";
        while (Object.prototype.hasOwnProperty.call(draft.templates, key)) {
          i += 1;
          key = `NEW_TEMPLATE_${i}`;
        }
        draft.templates[key] = {};
        selKey = key;
        selRange = "A1";
        showErr("");
        renderActive();
      }));
      keyActions.appendChild(makeBuilderButton("Clone Key", () => {
        const src = draft.templates[selKey];
        if (!src || typeof src !== "object") {
          showErr("Current template key is invalid.");
          return;
        }
        let i = 1;
        let key = `${selKey}_COPY`;
        while (Object.prototype.hasOwnProperty.call(draft.templates, key)) {
          i += 1;
          key = `${selKey}_COPY_${i}`;
        }
        draft.templates[key] = cloneJsonValue(src) || {};
        selKey = key;
        selRange = listRanges(selKey)[0]?.rangeKey || "A1";
        showErr("");
        renderActive();
      }));
      keyActions.appendChild(makeBuilderButton("Delete Key", () => {
        if (Object.keys(draft.templates).length <= 1) {
          showErr("At least one template key is required.");
          return;
        }
        if (!confirm(`Delete template key "${selKey}"?`)) return;
        delete draft.templates[selKey];
        selKey = Object.keys(draft.templates)[0] || "DEFAULT";
        selRange = listRanges(selKey)[0]?.rangeKey || "A1";
        showErr("");
        renderActive();
      }, "danger-lite"));
      topbar.appendChild(keyActions);

      if (excelPasteOpen) {
        const excelPanel = document.createElement("section");
        excelPanel.className = "template-excel-import-panel";
        const excelHead = document.createElement("div");
        excelHead.className = "template-excel-import-head";
        const excelTitle = document.createElement("strong");
        excelTitle.textContent = `Paste Excel into ${selKey}`;
        const excelCancel = makeBuilderButton("Cancel", () => {
          pendingExcelImport = null;
          excelPasteOpen = false;
          showExcelStatus("");
          showErr("");
          renderActive();
        });
        excelHead.appendChild(excelTitle);
        excelHead.appendChild(excelCancel);
        excelPanel.appendChild(excelHead);

        const pasteZone = document.createElement("div");
        pasteZone.className = "template-excel-paste-zone";
        pasteZone.tabIndex = 0;
        pasteZone.textContent = "Click here, then press Ctrl+V";
        pasteZone.addEventListener("paste", (event) => {
          event.preventDefault();
          const excel = runtime.services.templateExcel;
          const info = tdef(selKey, false);
          try {
            pendingExcelImport = excel.parseClipboardPayload({
              html: event.clipboardData ? event.clipboardData.getData("text/html") : "",
              text: event.clipboardData ? event.clipboardData.getData("text/plain") : "",
              currentOptions: info && info.def ? (info.def._options || info.def.options || {}) : {}
            });
            pendingExcelImport.targetKey = selKey;
            showExcelStatus(
              pendingExcelImport.warnings.length
                ? "Excel preview created with warnings."
                : "Excel preview created successfully.",
              pendingExcelImport.warnings.length ? "warning" : "success"
            );
            showErr("");
            renderActive();
          } catch (error) {
            pendingExcelImport = null;
            showExcelStatus("");
            showErr(error && error.message ? error.message : "Paste from Excel failed.");
          }
        });
        excelPanel.appendChild(pasteZone);

        if (pendingExcelImport && pendingExcelImport.targetKey === selKey) {
          const summary = document.createElement("div");
          summary.className = "template-excel-import-summary";
          summary.textContent = `${pendingExcelImport.source.toUpperCase()} • ${pendingExcelImport.stats.rows} × ${pendingExcelImport.stats.cols} • ${pendingExcelImport.stats.ranges} ranges • ${pendingExcelImport.stats.merged} merges`;
          excelPanel.appendChild(summary);
          if (pendingExcelImport.warnings.length) {
            const warnings = document.createElement("ul");
            warnings.className = "template-excel-import-warnings";
            pendingExcelImport.warnings.forEach((message) => {
              const item = document.createElement("li");
              item.textContent = message;
              warnings.appendChild(item);
            });
            excelPanel.appendChild(warnings);
          }
          const preview = document.createElement("div");
          preview.className = "template-excel-import-preview";
          const previewPayload = runtime.services.templateExcel.buildClipboardPayload(selKey, {
            ranges: pendingExcelImport.ranges
          });
          preview.innerHTML = previewPayload.html;
          excelPanel.appendChild(preview);
          const replaceButton = makeBuilderButton("Replace selected key", () => {
            const info = tdef(selKey, true);
            if (!info || !pendingExcelImport || pendingExcelImport.targetKey !== selKey) return;
            const nextRanges = cloneJsonValue(pendingExcelImport.ranges) || {};
            if (info.hasRanges) {
              info.def.ranges = nextRanges;
            } else {
              const keptOptions = {};
              Object.keys(info.def).forEach((key) => {
                if (isOptionKey(key)) keptOptions[key] = info.def[key];
              });
              Object.keys(info.def).forEach((key) => delete info.def[key]);
              Object.assign(info.def, keptOptions, nextRanges);
            }
            selRange = Object.keys(nextRanges)[0] || "A1";
            pendingExcelImport = null;
            excelPasteOpen = false;
            showExcelStatus(`Replaced draft template "${selKey}". Click Apply to save.`, "success");
            showErr("");
            renderActive();
          });
          replaceButton.classList.add("primary");
          excelPanel.appendChild(replaceButton);
        }
        root.appendChild(excelPanel);
      }

      const optionRow = document.createElement("div");
      optionRow.className = "template-builder-options-row";
      renderOptionToggle(optionRow, "hideEmptyRows");
      renderOptionToggle(optionRow, "hideRowsWithoutValues");
      renderOptionToggle(optionRow, "expandMultilineRows");
      root.appendChild(optionRow);

      const builderShell = document.createElement("div");
      builderShell.className = "template-builder-shell";
      root.appendChild(builderShell);

      const palette = document.createElement("aside");
      palette.className = "template-builder-palette";
      const paletteTitle = document.createElement("div");
      paletteTitle.className = "template-builder-section-title";
      paletteTitle.textContent = "Palette";
      palette.appendChild(paletteTitle);
      const paletteHint = document.createElement("div");
      paletteHint.className = "template-config-editor-hint";
      paletteHint.textContent = "Drag object vào grid, hoặc click để áp dụng vào vùng đang chọn.";
      palette.appendChild(paletteHint);
      const paletteItems = [
        { type: "text", title: "Text", desc: "Tạo text cell hoặc giữ text hiện có." },
        { type: "placeholder", title: "Placeholder", desc: "Chèn {path} vào text." },
        { type: "format-blue", title: "Border vùng, nền xanh", desc: "Nền #dbeef4, border outside-thin, font MS PGothic 10." },
        { type: "format-white", title: "Border vùng, nền trắng", desc: "Nền #ffffff, border outside-thin, font MS PGothic 10." }
      ];
      for (const item of paletteItems) {
        const btn = document.createElement("button");
        btn.type = "button";
        btn.className = `template-builder-palette-item is-${item.type}`;
        btn.draggable = true;
        btn.setAttribute("data-template-builder-tool", item.type);
        btn.innerHTML = `<strong>${item.title}</strong><span>${item.desc}</span>`;
        btn.addEventListener("dragstart", (ev) => {
          ev.dataTransfer.setData("text/plain", item.type);
          ev.dataTransfer.effectAllowed = "copy";
        });
        btn.addEventListener("click", () => applyPaletteToolToSelection(item.type));
        palette.appendChild(btn);
      }
      builderShell.appendChild(palette);

      const gridPanel = document.createElement("section");
      gridPanel.className = "template-builder-grid-panel";
      const gridHead = document.createElement("div");
      gridHead.className = "template-builder-panel-head";
      const gridTitle = document.createElement("div");
      gridTitle.className = "template-builder-section-title";
      gridTitle.textContent = "Editable Grid";
      const selectionPill = document.createElement("span");
      selectionPill.className = "selection-pill template-builder-selection-pill";
      selectionPill.textContent = selRange ? `Selected ${selRange}` : "Selected (none)";
      gridHead.appendChild(gridTitle);
      gridHead.appendChild(selectionPill);
      gridPanel.appendChild(gridHead);

      const gridWrap = document.createElement("div");
      gridWrap.className = "template-builder-grid-wrap";
      const grid = document.createElement("table");
      grid.className = "template-builder-grid";
      const builderOpts = readOpts(selKey);
      const builderCellSize = Math.min(240, Math.max(16, Math.round(Number(builderOpts.squareCellSize) || 18)));
      grid.style.setProperty("--template-builder-cell-size", `${builderCellSize}px`);
      const refreshGridSelectionClasses = () => {
        const nextSelection = getBuilderSelection();
        for (const cell of grid.querySelectorAll("td[data-r1]")) {
          const cellRange = {
            r1: Number(cell.getAttribute("data-r1")) || 1,
            c1: Number(cell.getAttribute("data-c1")) || 1,
            r2: Number(cell.getAttribute("data-r2")) || 1,
            c2: Number(cell.getAttribute("data-c2")) || 1
          };
          cell.classList.toggle("in-selection", rangesOverlapForBuilder(nextSelection, cellRange));
          cell.classList.toggle("anchor", nextSelection.r1 === cellRange.r1 && nextSelection.c1 === cellRange.c1);
        }
        selectionPill.textContent = selRange ? `Selected ${selRange}` : "Selected (none)";
      };
      const size = getBuilderGridSize();
      const selection = getBuilderSelection();
      const headRow = document.createElement("tr");
      headRow.appendChild(document.createElement("th"));
      for (let col = 1; col <= size.cols; col += 1) {
        const th = document.createElement("th");
        th.textContent = columnNumberToLabel(col);
        headRow.appendChild(th);
      }
      grid.appendChild(headRow);
      const skipCells = new Set();
      for (let row = 1; row <= size.rows; row += 1) {
        const tr = document.createElement("tr");
        const rowHeader = document.createElement("th");
        rowHeader.textContent = String(row);
        tr.appendChild(rowHeader);
        for (let col = 1; col <= size.cols; col += 1) {
          const cellKey = makeCellKey(row, col);
          if (skipCells.has(cellKey)) {
            continue;
          }
          const matches = getEntriesForGridCell(row, col);
          const matched = matches.length ? matches[matches.length - 1] : null;
          const td = document.createElement("td");
          td.tabIndex = 0;
          td.setAttribute("data-row", String(row));
          td.setAttribute("data-col", String(col));
          let displayRange = { r1: row, c1: col, r2: row, c2: col };
          let cellConfig = null;
          if (matched) {
            const mergeMatch = matches.find((entry) => entry.cell && entry.cell.merge === true);
            const structuralMatch = mergeMatch || matched;
            displayRange = structuralMatch.parsed;
            cellConfig = Object.assign({}, ...matches.map((entry) => entry.cell || {}));
            td.setAttribute("data-range-key", normalizeRangeKeyForBuilder(matched.rangeKey));
            if (mergeMatch && cellConfig && cellConfig.merge === true) {
              td.rowSpan = Math.max(1, displayRange.r2 - displayRange.r1 + 1);
              td.colSpan = Math.max(1, displayRange.c2 - displayRange.c1 + 1);
              for (let rr = displayRange.r1; rr <= displayRange.r2; rr += 1) {
                for (let cc = displayRange.c1; cc <= displayRange.c2; cc += 1) {
                  if (rr !== row || cc !== col) skipCells.add(makeCellKey(rr, cc));
                }
              }
            }
          }
          td.setAttribute("data-r1", String(displayRange.r1));
          td.setAttribute("data-c1", String(displayRange.c1));
          td.setAttribute("data-r2", String(displayRange.r2));
          td.setAttribute("data-c2", String(displayRange.c2));
          if (rangesOverlapForBuilder(selection, displayRange)) {
            td.classList.add("in-selection");
          }
          if (selection.r1 === row && selection.c1 === col) {
            td.classList.add("anchor");
          }
          applyStyleToGridCell(td, cellConfig, matches, row, col);
          const text = cellConfig && Object.prototype.hasOwnProperty.call(cellConfig, "text") ? String(cellConfig.text || "") : "";
          renderBuilderCellContent(td, text);
          td.addEventListener("pointerdown", (ev) => {
            if (ev.button !== 0) return;
            const currentSelection = getBuilderSelection();
            const useShiftAnchor = Boolean(ev.shiftKey && currentSelection);
            const anchorRow = useShiftAnchor ? currentSelection.r1 : row;
            const anchorCol = useShiftAnchor ? currentSelection.c1 : col;
            builderDragging = true;
            builderDragAnchor = { row: anchorRow, col: anchorCol };
            selRange = makeRangeKeyFromBounds(anchorRow, anchorCol, row, col);
            showErr("");
            refreshGridSelectionClasses();
          });
          td.addEventListener("pointerenter", () => {
            if (!builderDragging || !builderDragAnchor) return;
            selRange = makeRangeKeyFromBounds(builderDragAnchor.row, builderDragAnchor.col, row, col);
            showErr("");
            refreshGridSelectionClasses();
          });
          td.addEventListener("keydown", (ev) => {
            if (ev.key !== "Enter" && ev.key !== " ") return;
            ev.preventDefault();
            const currentSelection = getBuilderSelection();
            const useShiftAnchor = Boolean(ev.shiftKey && currentSelection);
            const anchorRow = useShiftAnchor ? currentSelection.r1 : row;
            const anchorCol = useShiftAnchor ? currentSelection.c1 : col;
            selRange = makeRangeKeyFromBounds(anchorRow, anchorCol, row, col);
            renderActive();
          });
          td.addEventListener("dragover", (ev) => {
            ev.preventDefault();
            td.classList.add("is-drop-target");
            ev.dataTransfer.dropEffect = "copy";
          });
          td.addEventListener("dragleave", () => {
            td.classList.remove("is-drop-target");
          });
          td.addEventListener("drop", (ev) => {
            ev.preventDefault();
            td.classList.remove("is-drop-target");
            const tool = ev.dataTransfer.getData("text/plain") || ev.dataTransfer.getData("application/x-template-tool");
            const targetRange = rangesOverlapForBuilder(getBuilderSelection(), displayRange)
              ? selRange
              : makeRangeKeyFromBounds(row, col, row, col);
            applyPaletteToolToSelection(tool, { rangeKey: targetRange });
          });
          tr.appendChild(td);
        }
        grid.appendChild(tr);
      }
      gridWrap.appendChild(grid);
      gridPanel.appendChild(gridWrap);
      builderShell.appendChild(gridPanel);

      const inspector = document.createElement("aside");
      inspector.className = "template-builder-inspector";
      const inspectorTitle = document.createElement("div");
      inspectorTitle.className = "template-builder-section-title";
      inspectorTitle.textContent = "Inspector";
      inspector.appendChild(inspectorTitle);
      const selectedCell = getCurrentCell();
      const rangeField = document.createElement("label");
      rangeField.className = "template-builder-field";
      rangeField.innerHTML = "<span>Range</span>";
      const rangeInput = document.createElement("input");
      rangeInput.type = "text";
      rangeInput.className = "template-config-cell-input";
      rangeInput.value = selRange;
      rangeInput.addEventListener("blur", () => {
        if (setSelectedRangeKey(rangeInput.value)) {
          renderActive();
        } else {
          rangeInput.value = selRange;
        }
      });
      rangeInput.addEventListener("keydown", (ev) => {
        if (ev.key === "Enter") {
          ev.preventDefault();
          rangeInput.blur();
        }
      });
      rangeField.appendChild(rangeInput);
      inspector.appendChild(rangeField);

      const textField = document.createElement("label");
      textField.className = "template-builder-field";
      const textLabel = document.createElement("span");
      textLabel.textContent = "Text / Placeholder";
      const textWrap = document.createElement("div");
      textWrap.className = "template-config-text-field template-builder-text-field";
      const textArea = document.createElement("textarea");
      textArea.className = "template-config-json template-builder-textarea";
      textArea.placeholder = "Text or {values.name.finalDesc}";
      textArea.value = String(selectedCell.text === undefined || selectedCell.text === null ? "" : selectedCell.text);
      const popup = document.createElement("div");
      popup.className = "template-config-token-suggest";
      popup.hidden = true;
      textArea.addEventListener("input", () => {
        setSelectedCellField("text", textArea.value);
        showErr("");
      });
      bindTemplateTokenSuggestInput(textArea, popup);
      textWrap.appendChild(textArea);
      textWrap.appendChild(popup);
      textField.appendChild(textLabel);
      textField.appendChild(textWrap);
      inspector.appendChild(textField);

      const pathRow = document.createElement("div");
      pathRow.className = "template-builder-path-row";
      const pathSelect = document.createElement("select");
      pathSelect.className = "template-config-select";
      const pathSuggestions = getTemplatePathSuggestionsForSelectedKey();
      const fallbackPaths = pathSuggestions.length ? pathSuggestions : ["values.name.finalDesc", "values.target.decl.finalDesc", "keywords.stmt.text"];
      for (const path of fallbackPaths.slice(0, 80)) {
        const option = document.createElement("option");
        option.value = path;
        option.textContent = path;
        pathSelect.appendChild(option);
      }
      pathRow.appendChild(pathSelect);
      pathRow.appendChild(makeBuilderButton("Insert", () => {
        const token = pathSelect.value ? `{${pathSelect.value}}` : "";
        if (!token) return;
        textArea.value = insertPlaceholderIntoText(textArea.value, token);
        textArea.dispatchEvent(new Event("input", { bubbles: true }));
        textArea.focus();
      }));
      inspector.appendChild(pathRow);

      const styleGrid = document.createElement("div");
      styleGrid.className = "template-builder-style-grid";
      const addInputField = (labelText, input) => {
        const label = document.createElement("label");
        label.className = "template-builder-field";
        const span = document.createElement("span");
        span.textContent = labelText;
        label.appendChild(span);
        label.appendChild(input);
        styleGrid.appendChild(label);
      };
      const bgInput = document.createElement("input");
      bgInput.type = "text";
      bgInput.className = "template-config-cell-input";
      bgInput.placeholder = "#ffffff";
      bgInput.value = String(selectedCell.background || "");
      bgInput.addEventListener("input", () => {
        setSelectedCellField("background", bgInput.value);
        const raw = String(bgInput.value || "").trim();
        showErr(raw && !isHexColorValue(raw) ? `[${selKey}] ${selRange}: Background must be a hex color like #aabbcc.` : "");
      });
      addInputField("Background", bgInput);

      const fontColorInput = document.createElement("input");
      fontColorInput.type = "text";
      fontColorInput.className = "template-config-cell-input";
      fontColorInput.placeholder = "#111111";
      fontColorInput.value = String(selectedCell["font color"] || "");
      fontColorInput.addEventListener("input", () => {
        setSelectedCellField("font color", fontColorInput.value);
        const raw = String(fontColorInput.value || "").trim();
        showErr(raw && !isHexColorValue(raw) ? `[${selKey}] ${selRange}: Font color must be a hex color like #aabbcc.` : "");
      });
      addInputField("Font Color", fontColorInput);

      const borderInput = document.createElement("input");
      borderInput.type = "text";
      borderInput.className = "template-config-cell-input";
      borderInput.placeholder = "outside-thin";
      borderInput.value = String(selectedCell.border || "");
      borderInput.addEventListener("input", () => { setSelectedCellField("border", borderInput.value); showErr(""); });
      addInputField("Border", borderInput);

      const fontSizeInput = document.createElement("input");
      fontSizeInput.type = "text";
      fontSizeInput.inputMode = "decimal";
      fontSizeInput.className = "template-config-cell-input";
      fontSizeInput.value = String(selectedCell["font size"] || "");
      fontSizeInput.addEventListener("input", () => {
        setSelectedCellField("font size", fontSizeInput.value);
        showErr(fontSizeInput.value.trim() && !Number.isFinite(Number(fontSizeInput.value)) ? `[${selKey}] ${selRange}: Font size must be numeric.` : "");
      });
      addInputField("Font Size", fontSizeInput);

      const alignSelect = document.createElement("select");
      alignSelect.className = "template-config-select";
      for (const value of ["", "left", "center", "right"]) {
        const option = document.createElement("option");
        option.value = value;
        option.textContent = value || "(default)";
        alignSelect.appendChild(option);
      }
      alignSelect.value = String(selectedCell.align || "");
      alignSelect.addEventListener("change", () => { setSelectedCellField("align", alignSelect.value); showErr(""); renderActive(); });
      addInputField("Align", alignSelect);

      const valignSelect = document.createElement("select");
      valignSelect.className = "template-config-select";
      for (const value of ["", "top", "middle", "bottom"]) {
        const option = document.createElement("option");
        option.value = value;
        option.textContent = value || "(default)";
        valignSelect.appendChild(option);
      }
      valignSelect.value = String(selectedCell.valign || "");
      valignSelect.addEventListener("change", () => { setSelectedCellField("valign", valignSelect.value); showErr(""); renderActive(); });
      addInputField("VAlign", valignSelect);
      inspector.appendChild(styleGrid);

      const toggleGrid = document.createElement("div");
      toggleGrid.className = "template-builder-toggle-grid";
      const addToggle = (field, labelText, disabled) => {
        const label = document.createElement("label");
        label.className = "toggle";
        const input = document.createElement("input");
        input.type = "checkbox";
        input.checked = Boolean(selectedCell[field]);
        input.disabled = Boolean(disabled);
        input.addEventListener("change", () => {
          setSelectedCellField(field, input.checked);
          showErr("");
          renderActive();
        });
        label.appendChild(input);
        label.appendChild(document.createTextNode(labelText));
        toggleGrid.appendChild(label);
      };
      addToggle("wrap", "Wrap");
      addToggle("merge", "Merge", isSingleBuilderSelection());
      addToggle("bold", "Bold");
      addToggle("italic", "Italic");
      addToggle("underline", "Underline");
      inspector.appendChild(toggleGrid);

      const actions = document.createElement("div");
      actions.className = "template-builder-inspector-actions";
      actions.appendChild(makeBuilderButton("Duplicate", () => {
        const info = tdef(selKey, true);
        if (!info || !selRange) return;
        const sourceCell = info.ranges[selRange];
        const nextKey = nextRangeKey(selKey);
        info.ranges[nextKey] = cloneJsonValue(sourceCell && typeof sourceCell === "object" ? sourceCell : {}) || {};
        selRange = nextKey;
        showErr("");
        renderActive();
      }));
      actions.appendChild(makeBuilderButton("Delete", () => {
        const info = tdef(selKey, true);
        if (!info || !selRange || !Object.prototype.hasOwnProperty.call(info.ranges, selRange)) {
          showErr("Selected range not found.");
          return;
        }
        delete info.ranges[selRange];
        selRange = listRanges(selKey)[0]?.rangeKey || "A1";
        showErr("");
        renderActive();
      }, "danger-lite"));
      actions.appendChild(makeBuilderButton("Sort", () => {
        const info = tdef(selKey, true);
        if (!info) return;
        const entries = listRanges(selKey);
        const ok = [];
        const bad = [];
        for (const entry of entries) {
          try {
            const p = parseRangeKey(entry.rangeKey);
            ok.push({ ...entry, p });
          } catch {
            bad.push(entry);
          }
        }
        ok.sort((a, b) => (a.p.r1 - b.p.r1) || (a.p.c1 - b.p.c1) || (a.p.r2 - b.p.r2) || (a.p.c2 - b.p.c2));
        const next = {};
        for (const entry of ok) next[entry.rangeKey] = info.ranges[entry.rangeKey];
        for (const entry of bad) next[entry.rangeKey] = info.ranges[entry.rangeKey];
        if (info.hasRanges) info.def.ranges = next;
        else {
          const keep = {};
          for (const key of Object.keys(info.def)) if (isOptionKey(key)) keep[key] = info.def[key];
          for (const [key, value] of Object.entries(next)) keep[key] = value;
          for (const key of Object.keys(info.def)) delete info.def[key];
          for (const [key, value] of Object.entries(keep)) info.def[key] = value;
        }
        renderActive();
      }));
      inspector.appendChild(actions);

      const check = validateDraft();
      if (!check.ok) {
        const sum = document.createElement("div");
        sum.className = "template-error";
        sum.textContent = check.messages.join("\n");
        inspector.appendChild(sum);
      }
      builderShell.appendChild(inspector);
      host.replaceChildren(root);
    }



    function renderActive() {
      hideTemplateTokenSuggest();
      clearTemplateTokenSuggestionCache();
      renderForm();
      renderLivePreview();
    }



    function applyFromModal() {
      const preCheck = validateDraft();
      if (!preCheck.ok) { showErr(preCheck.messages.join("\n")); return; }
      const nextConfig = serializeDraft();
      const chk = validateTemplateConfig(nextConfig);
      if (!chk.valid) { showErr(chk.errors.join("\n")); return; }
      const ok = applyTemplateConfigObject(nextConfig, { save: true });
      if (!ok) { const fallback = String((els.templateConfigError && els.templateConfigError.textContent) || "").trim(); if (fallback) showErr(fallback); return; }
      showErr("");
      setError("");
      closeTemplateDynamicModal();
    }

    applyBtn.addEventListener("click", applyFromModal);
    modal.root.addEventListener("keydown", (ev) => { if ((ev.ctrlKey || ev.metaKey) && ev.key === "Enter") { ev.preventDefault(); applyFromModal(); } });
    renderActive();
    modal.setCleanup(() => {
      activeTemplateFormSplitController = null;
      clearPreviewTimer();
      hideTemplateTokenSuggest();
      clearTemplateTokenSuggestionCache();
      document.removeEventListener("pointerup", stopBuilderDrag);
      document.removeEventListener("pointercancel", stopBuilderDrag);
      if (typeof templateFormMaxWidthMq.removeEventListener === "function") {
        templateFormMaxWidthMq.removeEventListener("change", onTemplateFormSplitChanged);
      } else if (typeof templateFormMaxWidthMq.removeListener === "function") {
        templateFormMaxWidthMq.removeListener(onTemplateFormSplitChanged);
      }
      els.templateConfigJson = prevJsonEl || null;
      els.templateConfigError = prevErrEl || null;
    });
  }




  runtime.registerService("templateFormEditor", {
    applyTemplateFormEditorPct,
    loadTemplateFormEditorPct,
    normalizeTemplateFormEditorPct,
    openTemplateConfigModal
  });
})(window);
