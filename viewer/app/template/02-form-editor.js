"use strict";

(function registerTemplateFormEditor(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before template form editor loads.");
  }

  const state = runtime.state;
  const els = runtime.els;
  const storageKey = runtime.constants.TEMPLATE_FORM_EDITOR_PCT_STORAGE_KEY_V1;
  let activeSplitController = null;
  const requireMethod = runtime.requireServiceMethod;
  const setConfigError = requireMethod("runtimeState", "setTemplateConfigError");
  const setError = requireMethod("runtimeState", "setError");
  const getDefaultConfig = requireMethod("runtimeState", "getDefaultTemplateConfig");
  const clone = requireMethod("runtimeState", "cloneJsonValue");
  const isOptionConfigKey = requireMethod("runtimeState", "isTemplateOptionConfigKey");
  const validateConfig = requireMethod("runtimeState", "validateTemplateConfig");
  const isDeclLikeObject = requireMethod("descriptions", "isDeclLikeObject");
  const openPage = requireMethod("template", "openTemplateDynamicPage");
  const closeModal = requireMethod("template", "closeTemplateDynamicModal");
  const applyConfig = requireMethod("template", "applyTemplateConfigObject");
  const resolveTemplateMap = requireMethod("template", "resolveTemplateMapForObject");
  const normalizeColor = requireMethod("template", "normalizeTemplateColorValue");
  const buildTemplateBlock = requireMethod("template", "buildTemplateBlockElement");
  const getObjects = requireMethod("template", "getRenderableObjectListForTemplate");
  const isValueEntry = requireMethod("template", "isTemplateValueEntryLikeObject");
  const buildContext = requireMethod("template", "buildTemplateContextObject");
  const collectPaths = requireMethod("template", "collectTemplateDumpPaths");
  const resolveText = requireMethod("template", "resolveTemplateText");
  const parseRange = requireMethod("runtimeState", "parseRangeKey");

  function jsonTokens(source, start = 0) {
    const tokens = /"(?:\\[\s\S]|[^"\\])*"|[{}\[\]:,]|[^\s{}\[\]:,"]+/g;
    tokens.lastIndex = start;
    return source.matchAll(tokens);
  }

  function findJsonProperty(source, path) {
    let start = 0;
    let property = null;
    for (const key of path) {
      if (start && source[start] !== "{") return null;
      let depth = 0;
      let previous = null;
      property = null;
      for (const token of jsonTokens(source, start)) {
        const text = token[0];
        if (text === "{" || text === "[") depth += 1;
        if (text === "}" || text === "]") depth -= 1;
        if (depth === 0 && (text === "}" || text === "]")) break;
        if (depth === 1 && text === ":" && previous?.[0].startsWith('"') && JSON.parse(previous[0]) === key) {
          const valueStart = token.index + 1 + source.slice(token.index + 1).search(/\S/);
          property = { keyStart: previous.index, keyEnd: previous.index + previous[0].length, valueStart };
        }
        previous = token;
      }
      if (!property) return null;
      start = property.valueStart;
    }
    return property;
  }

  function isTemplateTextSelection(input) {
    const start = input.selectionStart;
    const end = input.selectionEnd;
    let previous = "";
    let property = "";
    for (const token of jsonTokens(input.value)) {
      if (token.index > start) break;
      if (property === "text" && token[0].startsWith('"')
        && start > token.index && end < token.index + token[0].length) return true;
      property = token[0] === ":" && previous.startsWith('"') ? JSON.parse(previous) : "";
      previous = token[0];
    }
    return false;
  }

  function jsonParseOffset(message, source) {
    const match = /\bposition (\d+)/i.exec(message);
    if (match) return Math.min(source.length, Number(match[1]));
    if (/unexpected end/i.test(message)) return source.length;
    const unexpected = /^Unexpected token '(.)'/s.exec(message)?.[1];
    if (!unexpected) return null;
    let previous = "";
    for (const token of jsonTokens(source)) {
      const text = token[0];
      if (previous === ":" && text.startsWith(unexpected)
        && !/^(?:["{\[]|-?\d|true$|false$|null$)/.test(text)) return token.index;
      previous = text;
    }
    return null;
  }

  function normalizePct(value) {
    const n = Number(value);
    return Number.isFinite(n) && n >= 22 && n <= 78 ? Math.round(n) : 58;
  }
  function loadPct() {
    const current = Number(state.templateFormEditorPct);
    if (Number.isFinite(current) && current >= 22 && current <= 78) return Math.round(current);
    let saved = null;
    try { saved = localStorage.getItem(storageKey); } catch { saved = null; }
    state.templateFormEditorPct = normalizePct(saved);
    return state.templateFormEditorPct;
  }
  function applyPct(value, options) {
    const normalized = normalizePct(value);
    state.templateFormEditorPct = normalized;
    if (activeSplitController && typeof activeSplitController.apply === "function") activeSplitController.apply(normalized);
    if (!options || options.save !== false) {
      try { localStorage.setItem(storageKey, String(normalized)); } catch { /* ignore unavailable preference storage */ }
    }
    return normalized;
  }

  function openTemplateConfigModal() {
    let applied = false;
    const modal = openPage("Template Editor", {
      contentClass: "template-runtime-modal-content template-runtime-modal-wide",
      beforeClose: () => applied || !isDirty() || confirm("Discard unsaved template changes?")
    });
    if (!modal) return;
    modal.body.classList.add("template-config-modal-body");
    const previousJson = els.templateConfigJson;
    const previousError = els.templateConfigError;
    const applyButton = document.createElement("button");
    applyButton.type = "button";
    applyButton.className = "secondary";
    applyButton.textContent = "Apply";
    modal.actions.prepend(applyButton);

    const workspace = document.createElement("div");
    workspace.className = "template-config-workspace";
    const editorPane = document.createElement("div");
    editorPane.className = "template-config-editor-pane";
    const split = document.createElement("div");
    split.className = "template-config-workspace-split";
    split.setAttribute("role", "separator");
    split.setAttribute("tabindex", "0");
    split.setAttribute("aria-label", "Resize editor and live preview");
    const host = document.createElement("div");
    host.className = "template-config-editor-host";
    const excelStatus = document.createElement("div");
    excelStatus.className = "template-excel-status";
    excelStatus.hidden = true;
    const error = document.createElement("div");
    error.className = "template-error template-json-errors";
    error.setAttribute("role", "alert");
    error.setAttribute("aria-live", "polite");
    editorPane.append(error, host, excelStatus);

    const preview = document.createElement("section");
    preview.className = "template-config-live-preview";
    const previewHead = document.createElement("div");
    previewHead.className = "template-config-live-preview-head";
    const previewTitle = document.createElement("div");
    previewTitle.className = "template-config-live-preview-title";
    previewTitle.textContent = "Live preview";
    const previewMeta = document.createElement("div");
    previewMeta.className = "template-config-live-preview-meta";
    const previewNote = document.createElement("div");
    previewNote.className = "template-config-live-preview-note";
    previewNote.textContent = "Auto-update while editing";
    previewHead.append(previewTitle, previewMeta, previewNote);
    preview.appendChild(previewHead);
    const previewBody = document.createElement("div");
    previewBody.className = "template-config-live-preview-body muted";
    previewBody.textContent = "Preview unavailable.";
    preview.appendChild(previewBody);
    workspace.append(editorPane, split, preview);
    modal.body.appendChild(workspace);

    let editorPct = loadPct();
    const media = window.matchMedia("(max-width: 1180px)");
    const applySplit = () => {
      const stacked = media.matches;
      split.setAttribute("aria-orientation", stacked ? "horizontal" : "vertical");
      editorPane.style.flex = "0 0 " + editorPct + "%";
      preview.style.flex = "1 1 0";
      editorPane.style.minWidth = stacked ? "0" : "220px";
      preview.style.minWidth = stacked ? "0" : "220px";
      editorPane.style.minHeight = stacked ? "120px" : "0";
      preview.style.minHeight = stacked ? "160px" : "0";
    };
    activeSplitController = { apply(value) { editorPct = normalizePct(value); applySplit(); } };
    applySplit();
    const onMediaChange = () => applySplit();
    if (typeof media.addEventListener === "function") media.addEventListener("change", onMediaChange);
    else if (typeof media.addListener === "function") media.addListener(onMediaChange);
    let dragging = null;
    const endDrag = (event) => {
      if (!dragging || (event && event.pointerId !== dragging.pointerId)) return;
      const pointerId = dragging.pointerId;
      dragging = null;
      workspace.classList.remove("is-resizing");
      applyPct(editorPct);
      if (typeof split.releasePointerCapture === "function") {
        try { split.releasePointerCapture(pointerId); } catch { /* ignore */ }
      }
    };
    split.addEventListener("pointerdown", (event) => {
      event.preventDefault();
      dragging = { pointerId: event.pointerId };
      workspace.classList.add("is-resizing");
      if (typeof split.setPointerCapture === "function") {
        try { split.setPointerCapture(event.pointerId); } catch { /* ignore */ }
      }
    });
    split.addEventListener("pointermove", (event) => {
      if (!dragging || event.pointerId !== dragging.pointerId) return;
      const rect = workspace.getBoundingClientRect();
      const ratio = media.matches
        ? (event.clientY - rect.top) / Math.max(1, rect.height)
        : (event.clientX - rect.left) / Math.max(1, rect.width);
      editorPct = Math.round(Math.min(78, Math.max(22, ratio * 100)));
      state.templateFormEditorPct = editorPct;
      applySplit();
    });
    split.addEventListener("pointerup", endDrag);
    split.addEventListener("pointercancel", endDrag);
    split.addEventListener("keydown", (event) => {
      const stacked = media.matches;
      const decrease = event.key === "ArrowLeft" || event.key === "ArrowUp";
      const increase = event.key === "ArrowRight" || event.key === "ArrowDown";
      if ((!stacked && (decrease || increase) && (event.key === "ArrowLeft" || event.key === "ArrowRight"))
        || (stacked && (decrease || increase) && (event.key === "ArrowUp" || event.key === "ArrowDown"))) {
        event.preventDefault();
        const step = event.shiftKey ? 5 : 2;
        editorPct = decrease ? Math.max(22, editorPct - step) : Math.min(78, editorPct + step);
        state.templateFormEditorPct = editorPct;
        applySplit();
      }
    });

    const draft = clone(state.templateConfig && typeof state.templateConfig === "object"
      ? state.templateConfig
      : getDefaultConfig()) || getDefaultConfig();
    draft.version = 1;
    if (!draft.templates || typeof draft.templates !== "object" || Array.isArray(draft.templates)) draft.templates = {};
    if (!Object.keys(draft.templates).length) draft.templates.DEFAULT = {};
    let selectedKey = Object.keys(draft.templates)[0] || "DEFAULT";
    const defaultTemplateKeys = new Set(Object.keys(getDefaultConfig()?.templates || {}));
    const buffers = new Map();
    const invalid = new Map();
    const colorProbe = document.createElement("span").style;
    const guide = document.getElementById("templateTextGuide")?.content.firstElementChild?.cloneNode(true);
    let pasteOpen = false;
    let pendingPaste = null;
    let pasteMode = "all";
    let previewTimer = 0;
    els.templateConfigError = error;
    els.templateConfigJson = null;

    const report = (message) => {
      const text = String(message || "").trim();
      error.textContent = text;
      setConfigError(text);
    };
    const reportExcel = (message, tone) => {
      excelStatus.textContent = String(message || "").trim();
      excelStatus.hidden = !excelStatus.textContent;
      excelStatus.classList.toggle("is-success", tone === "success");
      excelStatus.classList.toggle("is-warning", tone === "warning");
    };
    const cloneDefinition = (definition) => {
      const value = clone(definition);
      return value && typeof value === "object" && !Array.isArray(value) ? value : {};
    };
    const snapshot = () => ({ key: selectedKey, templates: { ...draft.templates }, buffers: new Map(buffers), invalid: new Map(invalid) });
    const initial = JSON.stringify(draft.templates);
    const isDirty = () => invalid.size > 0 || JSON.stringify(draft.templates) !== initial;
    const undo = [];
    const redo = [];
    let lastTyping = 0;
    const remember = (typing = false) => {
      const now = Date.now();
      if (!typing || now - lastTyping > 600) {
        undo.push(snapshot());
        if (undo.length > 60) undo.shift();
      }
      lastTyping = typing ? now : 0;
      redo.length = 0;
    };
    const restore = (from, to) => {
      if (!from.length) return;
      to.push(snapshot());
      const saved = from.pop();
      draft.templates = saved.templates;
      buffers.clear();
      invalid.clear();
      saved.buffers.forEach((value, key) => buffers.set(key, value));
      saved.invalid.forEach((value, key) => invalid.set(key, value));
      selectDraftKey(saved.key);
      jsonInput().focus();
    };
    const setDefinition = (key, definition) => {
      remember();
      draft.templates[key] = cloneDefinition(definition);
      invalid.delete(key);
      buffers.delete(key);
    };
    const updateDraft = (key, raw) => {
      buffers.set(key, raw);
      try {
        const value = JSON.parse(raw);
        if (!value || typeof value !== "object" || Array.isArray(value)) throw new Error("Template definition must be a JSON object.");
        draft.templates[key] = value;
        invalid.delete(key);
      } catch (reason) {
        invalid.set(key, {
          message: `templates.${key}: JSON parse error: ${reason.message}`,
          offset: jsonParseOffset(reason.message, raw)
        });
      }
    };
    const isValidCssColor = (value) => {
      const color = normalizeColor(value);
      colorProbe.color = "";
      colorProbe.color = color;
      return !color || Boolean(colorProbe.color);
    };
    const styleErrors = (key, definition) => {
      const errors = [];
      if (!definition || typeof definition !== "object" || Array.isArray(definition)) return errors;
      const ranges = Object.prototype.hasOwnProperty.call(definition, "ranges") ? definition.ranges : definition;
      if (!ranges || typeof ranges !== "object" || Array.isArray(ranges)) return errors;
      Object.keys(ranges).forEach((rangeKey) => {
        if (isOptionConfigKey(rangeKey)) return;
        const cell = ranges[rangeKey];
        if (!cell || typeof cell !== "object" || Array.isArray(cell)) return;
        if (Object.prototype.hasOwnProperty.call(cell, "font size")) {
          const raw = String(cell["font size"] === undefined || cell["font size"] === null ? "" : cell["font size"]).trim();
          const numeric = Number(raw);
          if (raw && (!Number.isFinite(numeric) || numeric <= 0)) errors.push("[" + key + "] " + rangeKey + ": Font size must be a positive number.");
        }
        ["background", "font color"].forEach((colorKey) => {
          if (!Object.prototype.hasOwnProperty.call(cell, colorKey)) return;
          const raw = String(cell[colorKey] === undefined || cell[colorKey] === null ? "" : cell[colorKey]).trim();
          if (raw && !isValidCssColor(raw)) {
            errors.push(`[${key}] ${rangeKey}: ${colorKey} must be a valid CSS color, for example #aabbcc.`);
          }
        });
      });
      return errors;
    };
    const errorsForKey = (key) => {
      if (invalid.has(key)) return [invalid.get(key).message];
      const definition = draft.templates[key];
      const { errors } = validateConfig({ version: 1, templates: { [key]: definition } });
      errors.push(...styleErrors(key, definition));
      return errors;
    };
    const showSelectedErrors = () => {
      const errors = errorsForKey(selectedKey);
      report(errors.join("\n"));
      return errors;
    };
    const schedulePreview = (delay) => {
      if (previewTimer) clearTimeout(previewTimer);
      previewTimer = setTimeout(() => {
        previewTimer = 0;
        renderPreview();
      }, Math.max(0, Number(delay) || 0));
    };

    const suggestionLimit = 12;
    const suggestionCache = new Map();
    const priorityCache = new Map();
    let pathContexts = new Map();
    let activeSuggestion = null;
    const hideSuggestions = () => {
      if (!activeSuggestion) return;
      activeSuggestion.popup.hidden = true;
      activeSuggestion.popup.replaceChildren();
      activeSuggestion = null;
    };
    const isInsideJsonString = (value, index) => {
      let inside = false;
      let escaped = false;
      for (let i = 0; i < index; i += 1) {
        const ch = value[i];
        if (escaped) { escaped = false; continue; }
        if (ch === "\\") { escaped = true; continue; }
        if (ch === "\"") inside = !inside;
      }
      return inside;
    };
    const collectPreferredPaths = (context, path, output) => {
      if (Array.isArray(context)) {
        context.forEach((value, index) => collectPreferredPaths(value, path + "[" + index + "]", output));
        return;
      }
      if (!context || typeof context !== "object") return;
      if (isValueEntry(context) && isDeclLikeObject(context.decl) && !context.decl.synthetic
        && !["PATH_DECL", "CONDITION_VALUE", "SYSTEM"].includes(String(context.decl.objectType || "").toUpperCase())) {
        output.add(path + ".decl.finalDesc");
      }
      Object.keys(context).forEach((key) => {
        if (key !== "decl" && key !== "children") collectPreferredPaths(context[key], path + "." + key, output);
      });
    };
    const getSuggestions = () => {
      if (suggestionCache.has(selectedKey)) return suggestionCache.get(selectedKey);
      if (!state.data || !Array.isArray(state.renderObjects) || !state.renderObjects.length) {
        suggestionCache.set(selectedKey, []);
        priorityCache.set(selectedKey, new Set());
        return [];
      }
      pathContexts = new Map();
      const preferred = new Set();
      const items = getObjects({ includeHidden: true });
      let sampled = 0;
      (Array.isArray(items) ? items : []).some((item, index) => {
        const object = item && item.obj;
        if (!object) return false;
        const resolved = resolveTemplateMap(object, draft);
        if (String((resolved && resolved.key) || "") !== selectedKey) return false;
        const context = buildContext(object, index + 1);
        collectPreferredPaths(context.values, "values", preferred);
        collectPreferredPaths(context.extras, "extras", preferred);
        (collectPaths(context) || []).forEach((path) => {
          const value = String(path || "").trim();
          if (!value) return;
          if (!pathContexts.has(value)) pathContexts.set(value, context);
          if (value.indexOf("keywords.") === 0) {
            const alias = "keyword." + value.slice(9);
            if (!pathContexts.has(alias)) pathContexts.set(alias, context);
          }
        });
        sampled += 1;
        return sampled >= 16;
      });
      const list = Array.from(pathContexts.keys()).sort((a, b) => {
        const ap = preferred.has(a);
        const bp = preferred.has(b);
        if (ap !== bp) return ap ? -1 : 1;
        const ar = a.indexOf("values.") === 0 ? 0 : a.indexOf("extras.") === 0 ? 1 : 2;
        const br = b.indexOf("values.") === 0 ? 0 : b.indexOf("extras.") === 0 ? 1 : 2;
        return ar - br || a.split(".").length - b.split(".").length || a.length - b.length || a.localeCompare(b);
      });
      suggestionCache.set(selectedKey, list);
      priorityCache.set(selectedKey, preferred);
      return list;
    };
    const suggestionMeta = (input) => {
      const value = String(input.value || "");
      const caret = Math.max(0, Math.min(value.length, Number(input.selectionStart) || value.length));
      const before = value.slice(0, caret);
      const open = before.lastIndexOf("{");
      if (open < 0 || before.lastIndexOf("}") > open || !isInsideJsonString(value, open)) return null;
      const query = before.slice(open + 1);
      if (/[{}\r\n]/.test(query) || /\s/.test(query)) return null;
      let end = caret;
      while (end < value.length && /[A-Za-z0-9_.*\[\]-]/.test(value[end])) end += 1;
      const closed = value[end] === "}";
      return { query, open, end: closed ? end + 1 : end, closed };
    };
    const refreshSuggestions = (input, popup) => {
      const meta = suggestionMeta(input);
      if (!meta) { hideSuggestions(); return; }
      const query = meta.query.toLowerCase();
      const suggestions = getSuggestions();
      const preferred = priorityCache.get(selectedKey) || new Set();
      const list = suggestions.map((value) => {
        const lower = value.toLowerCase();
        const rank = !query ? (lower.indexOf("values.") === 0 ? 0 : lower.indexOf("extras.") === 0 ? 1 : 2)
          : lower.indexOf(query) === 0 ? 0 : lower.indexOf("." + query) >= 0 ? 1 : lower.indexOf(query) >= 0 ? 2 : 99;
        return { value, rank, preferred: preferred.has(value) };
      }).filter((item) => item.rank < 99).sort((a, b) => a.rank - b.rank
        || (a.preferred === b.preferred ? 0 : a.preferred ? -1 : 1)
        || a.value.split(".").length - b.value.split(".").length
        || a.value.length - b.value.length || a.value.localeCompare(b.value)).slice(0, suggestionLimit);
      if (!list.length) { hideSuggestions(); return; }
      activeSuggestion = { input, popup, meta, list, index: 0 };
      const fragment = document.createDocumentFragment();
      list.forEach((item, index) => {
        const button = document.createElement("button");
        button.type = "button";
        button.className = "template-config-token-option" + (index === 0 ? " is-active" : "");
        button.textContent = item.value;
        button.addEventListener("mousedown", (event) => event.preventDefault());
        button.addEventListener("click", () => {
          const current = String(input.value || "");
          const beforeText = current.slice(0, meta.open + 1);
          const afterText = current.slice(meta.end);
          input.value = beforeText + item.value + "}" + afterText;
          const nextCaret = beforeText.length + item.value.length + 1;
          input.setSelectionRange(nextCaret, nextCaret);
          hideSuggestions();
          input.dispatchEvent(new Event("input", { bubbles: true }));
          input.focus();
        });
        fragment.appendChild(button);
      });
      popup.replaceChildren(fragment);
      popup.hidden = false;
    };
    const bindSuggestions = (input, popup) => {
      ["focus", "input", "click"].forEach((name) => input.addEventListener(name, () => refreshSuggestions(input, popup)));
      input.addEventListener("keyup", (event) => {
        if (!["ArrowDown", "ArrowUp", "Escape"].includes(event.key)) refreshSuggestions(input, popup);
      });
      input.addEventListener("keydown", (event) => {
        if (!activeSuggestion || activeSuggestion.input !== input || popup.hidden) return;
        if (event.ctrlKey || event.metaKey || (event.shiftKey && event.key === "Tab")) return;
        const count = activeSuggestion.list.length;
        if (event.key === "ArrowDown" || event.key === "ArrowUp") {
          event.preventDefault();
          activeSuggestion.index = (activeSuggestion.index + (event.key === "ArrowDown" ? 1 : count - 1)) % count;
          popup.querySelectorAll("button").forEach((node, index) => node.classList.toggle("is-active", index === activeSuggestion.index));
          popup.querySelector(".is-active")?.scrollIntoView?.({ block: "nearest" });
        } else if (event.key === "Enter" || event.key === "Tab") {
          const button = popup.querySelectorAll("button")[activeSuggestion.index];
          if (button) { event.preventDefault(); button.click(); }
        } else if (event.key === "Escape") {
          event.preventDefault();
          event.stopPropagation();
          hideSuggestions();
        }
      });
      input.addEventListener("blur", () => {
        if (activeSuggestion?.input === input) hideSuggestions();
      });
    };

    const setPreviewState = (meta, note, message, warning) => {
      previewTitle.textContent = "Live preview";
      previewMeta.textContent = String(meta || "");
      previewNote.textContent = String(note || "");
      previewNote.classList.toggle("is-warning", warning === true);
      previewBody.classList.add("muted");
      previewBody.replaceChildren();
      previewBody.textContent = String(message || "") || "Preview unavailable.";
    };
    function renderPreview() {
      if (!state.data || !Array.isArray(state.renderObjects) || !state.renderObjects.length) {
        setPreviewState("Key: " + selectedKey, "Render ABAP first to unlock live preview.", "No parsed data loaded.", false);
        return;
      }
      const errors = errorsForKey(selectedKey);
      if (errors.length) {
        setPreviewState("Key: " + selectedKey, "Fix validation issues to resume preview.", errors[0], true);
        return;
      }
      const config = draft;
      const items = getObjects({ includeHidden: true });
      const matches = [];
      (Array.isArray(items) ? items : []).forEach((item, index) => {
        const object = item && item.obj;
        if (!object) return;
        const resolved = resolveTemplateMap(object, config);
        if (String((resolved && resolved.key) || "") === selectedKey) matches.push({ item, index });
      });
      if (!matches.length) {
        setPreviewState("Key: " + selectedKey, "Preview shows objects resolving to the selected key.", "No objects currently resolve to template key \"" + selectedKey + "\".", false);
        return;
      }
      const fragment = document.createDocumentFragment();
      let count = 0;
      matches.slice(0, 4).forEach((match) => {
        const block = buildTemplateBlock(match.item, match.index, config, false, locateCellInJson);
        if (block) { fragment.appendChild(block); count += 1; }
      });
      if (!count) {
        setPreviewState("Key: " + selectedKey, "The selected template key has matches, but preview blocks failed to render.", "Preview rendering failed.", true);
        return;
      }
      previewTitle.textContent = "Live preview";
      previewMeta.textContent = "Key: " + selectedKey + " • showing " + count + "/" + matches.length + " matching objects";
      previewNote.textContent = fragment.querySelector("[data-template-range-key]")
        ? "Click to locate JSON. Double-click or press F2 to edit."
        : "Double-click or press F2 to edit a cell.";
      previewNote.classList.remove("is-warning");
      previewBody.classList.remove("muted");
      previewBody.replaceChildren(fragment);
      highlightSelection();
    }

    const button = (label, handler, extraClass) => {
      const node = document.createElement("button");
      node.type = "button";
      node.className = "secondary" + (extraClass ? " " + extraClass : "");
      node.textContent = label;
      node.addEventListener("click", handler);
      return node;
    };
    const jsonInput = () => host.querySelector("#template-builder-json");
    const rangePath = (key, rangeKey) => Object.hasOwn(draft.templates[key] || {}, "ranges")
      ? ["ranges", rangeKey]
      : [rangeKey];
    const focusJson = (input, start, end = start) => {
      input.focus({ preventScroll: true });
      input.scrollIntoView?.({ block: "nearest" });
      if (start == null) return;
      input.setSelectionRange(start, end);
      const before = input.value.slice(0, start);
      const lines = before.split("\n");
      const style = window.getComputedStyle(input);
      input.scrollTop = Math.max(0, (lines.length - 2) * (parseFloat(style.lineHeight) || 20));
      input.scrollLeft = Math.max(0, (lines.at(-1).length - 10) * (parseFloat(style.fontSize) || 13) * 0.6);
    };
    function highlightSelection() {
      const input = jsonInput();
      if (!input || invalid.has(selectedKey)) return;
      const depthWanted = Object.hasOwn(draft.templates[selectedKey], "ranges") ? 2 : 1;
      let depth = 0;
      let key = "";
      for (const token of jsonTokens(input.value)) {
        if (token.index > input.selectionStart) break;
        const part = token[0];
        if (depth === depthWanted && part.startsWith('"')) key = JSON.parse(part);
        if (part === "{") depth++;
        if (part === "}") {
          depth--;
          if (depth < depthWanted) key = "";
        }
      }
      const definition = draft.templates[selectedKey];
      const ranges = definition.ranges || definition;
      const selection = key && !isOptionConfigKey(key) && ranges && Object.hasOwn(ranges, key) && !errorsForKey(selectedKey).length
        ? parseRange(key) : null;
      for (const td of previewBody.querySelectorAll("[data-source-cell]")) {
        const { r1, c1 } = parseRange(td.dataset.sourceCell);
        td.classList.toggle("template-range-selected", Boolean(selection && r1 >= selection.r1 && r1 <= selection.r2 &&
          c1 >= selection.c1 && c1 <= selection.c2));
      }
    }

    function editCell(td) {
      const definition = currentDefinition();
      if (!definition || !td) return;
      const address = td.dataset.sourceCell;
      const ranges = definition.ranges || definition;
      const source = td.dataset.templateRangeKey;
      const merge = Object.keys(ranges).find((key) => {
        if (isOptionConfigKey(key) || !ranges[key].merge) return false;
        const range = parseRange(key);
        const cell = parseRange(address);
        return range.r1 === cell.r1 && range.c1 === cell.c1;
      });
      const key = source || merge || address;
      const original = String(ranges[key]?.text ?? "");
      const dialog = document.createElement("dialog");
      dialog.className = "template-cell-draft";
      dialog.setAttribute("aria-label", "Edit " + key);
      const title = document.createElement("strong");
      title.textContent = "Edit " + selectedKey + " · " + key;
      const input = document.createElement("textarea");
      input.setAttribute("aria-label", "Cell text");
      input.value = original;
      input.rows = 4;
      const picker = document.createElement("select");
      picker.className = "template-config-select";
      picker.setAttribute("aria-label", "Cell placeholder");
      picker.add(new Option("Insert placeholder…", ""));
      for (const path of getSuggestions()) picker.add(new Option("{" + path + "}", "{" + path + "}"));
      picker.disabled = picker.length === 1;
      picker.addEventListener("change", () => {
        if (picker.value) input.setRangeText(picker.value, input.selectionStart, input.selectionEnd, "end");
        picker.value = "";
        input.focus();
      });
      const cancel = () => { dialog.remove(); td.focus(); };
      const save = () => {
        if (input.value === original) { cancel(); return; }
        const updated = { ...ranges, [key]: { ...ranges[key], text: input.value } };
        dialog.remove();
        setDefinition(selectedKey, replaceRanges(definition, updated));
        selectDraftKey(selectedKey);
        locateCellInJson({ rangeKey: key });
      };
      dialog.append(title, input, picker, button("Save cell", save), button("Cancel", cancel));
      dialog.addEventListener("keydown", (event) => {
        event.stopPropagation();
        if (event.key === "Escape") { event.preventDefault(); cancel(); }
        if ((event.ctrlKey || event.metaKey) && event.key === "Enter") { event.preventDefault(); save(); }
      });
      dialog.addEventListener("cancel", cancel);
      modal.root.appendChild(dialog);
      if (dialog.showModal) dialog.showModal();
      else dialog.open = true;
      input.focus();
    }
    previewBody.addEventListener("dblclick", (event) => editCell(event.target.closest("[data-source-cell]")));
    previewBody.addEventListener("keydown", (event) => {
      if (event.key === "F2") { event.preventDefault(); editCell(event.target.closest("[data-source-cell]")); }
    });
    function locateCellInJson(cell, td) {
      if (!cell.rangeKey && td) {
        const address = parseRange(td.dataset.sourceCell);
        const def = draft.templates[selectedKey];
        const key = Object.keys(def.ranges || def).find((name) => {
          if (isOptionConfigKey(name)) return false;
          const range = parseRange(name);
          return address.r1 >= range.r1 && address.r1 <= range.r2 && address.c1 >= range.c1 && address.c1 <= range.c2;
        });
        if (!key) return;
        cell = { rangeKey: key };
      }
      const input = jsonInput();
      if (!input || invalid.has(selectedKey)) return;
      const path = rangePath(selectedKey, cell.rangeKey);
      const text = findJsonProperty(input.value, [...path, "text"]);
      if (text && input.value[text.valueStart] === '"') {
        const literal = jsonTokens(input.value, text.valueStart).next().value[0];
        focusJson(input, text.valueStart + 1, text.valueStart + literal.length - 1);
        highlightSelection();
        return;
      }
      const range = findJsonProperty(input.value, path);
      if (range) focusJson(input, range.keyStart, range.keyEnd);
      highlightSelection();
    }
    const draftErrors = () => Object.keys(draft.templates).flatMap((key) => {
      const raw = buffers.get(key) ?? JSON.stringify(draft.templates[key], null, 2);
      return errorsForKey(key).map((message) => {
        const prefix = [`templates.${key}.`, `[${key}] `].find((candidate) => message.startsWith(candidate));
        const field = prefix && message.slice(prefix.length).split(/: | must be /, 1)[0];
        const path = field && (["ranges", "_options", "options"].includes(field) ? [field] : rangePath(key, field));
        const property = path && findJsonProperty(raw, path);
        const start = invalid.get(key)?.offset ?? property?.keyStart;
        const line = start == null ? null : raw.slice(0, start).split("\n").length;
        return { key, message, start, end: property?.keyEnd ?? start, line };
      });
    });
    const showApplyErrors = (errors) => {
      report(errors.map(({ message }) => message).join("\n"));
      error.replaceChildren(...errors.map((issue) => button(
        issue.line ? `Line ${issue.line} · ${issue.message}` : issue.message,
        () => {
          if (selectedKey !== issue.key) selectDraftKey(issue.key);
          showApplyErrors(errors);
          focusJson(jsonInput(), issue.start, issue.end);
        },
        "template-json-error-link"
      )));
      error.scrollIntoView?.({ block: "nearest" });
    };
    const currentDefinition = () => {
      return showSelectedErrors().length ? null : draft.templates[selectedKey];
    };
    const askForKey = (fallback) => {
      if (typeof window.prompt !== "function") {
        report("Template key prompt is unavailable.");
        return "";
      }
      try {
        const value = window.prompt("Template key", fallback);
        if (value === null) return "";
        const key = String(value).trim().toUpperCase();
        if (!/^[A-Z][A-Z0-9_-]*$/.test(key)) {
          report("Template key must start with a letter and contain only letters, numbers, underscores, or hyphens.");
          return "";
        }
        return key;
      } catch {
        report("Template key prompt is unavailable.");
        return "";
      }
    };
    const selectDraftKey = (key) => {
      lastTyping = 0;
      selectedKey = key;
      pendingPaste = null;
      pasteOpen = false;
      reportExcel("");
      renderActive();
    };
    const addTemplateKey = (suggestedKey, definition) => {
      const key = askForKey(suggestedKey);
      if (!key) return;
      if (Object.prototype.hasOwnProperty.call(draft.templates, key)) {
        report(`Template key "${key}" already exists.`);
        return;
      }
      setDefinition(key, definition);
      selectDraftKey(key);
    };
    const replaceRanges = (definition, ranges) => {
      const next = cloneDefinition(definition);
      const nextRanges = clone(ranges) || {};
      const wrapped = Object.prototype.hasOwnProperty.call(next, "ranges") && next.ranges && typeof next.ranges === "object" && !Array.isArray(next.ranges);
      if (wrapped) {
        const options = Object.entries(next.ranges).filter(([key]) => isOptionConfigKey(key));
        next.ranges = { ...Object.fromEntries(options), ...nextRanges };
      }
      else {
        const options = {};
        Object.keys(next).forEach((key) => { if (isOptionConfigKey(key)) options[key] = next[key]; });
        Object.keys(next).forEach((key) => delete next[key]);
        Object.assign(next, options, nextRanges);
      }
      return next;
    };

    function describeRanges(ranges) {
      const entries = Object.entries(ranges).filter(([key]) => !isOptionConfigKey(key));
      const tokens = [];
      let merges = 0;
      let borders = 0;
      for (const [key, cell] of entries) {
        if (cell.merge) merges++;
        if (cell.border) borders++;
        for (const match of String(cell.text ?? "").matchAll(/\{([^{}]+)\}/g)) {
          tokens.push({ key, path: match[1].trim(), raw: match[0] });
        }
      }
      return { tokens, label: `${entries.length} ranges · ${tokens.length} placeholders · ${merges} merges · ${borders} borders` };
    }

    function showCandidate(panel) {
      const excel = runtime.services.templateExcel;
      const definition = draft.templates[selectedKey];
      const candidate = document.createElement("div");
      candidate.className = "template-excel-candidate";
      panel.appendChild(candidate);
      let ranges;
      let tables;
      try {
        ranges = excel.pasteRanges(definition, pendingPaste, pasteMode);
        tables = excel.compareTables(selectedKey, definition, { ranges });
      } catch (reason) {
        candidate.setAttribute("role", "alert");
        candidate.textContent = reason.message;
        return;
      }
      const before = describeRanges(definition.ranges || definition);
      const after = describeRanges(ranges);
      const summary = document.createElement("div");
      summary.className = "template-excel-import-summary";
      const { source, stats } = pendingPaste;
      summary.textContent = `${source.toUpperCase()} · ${stats.rows} × ${stats.cols} · Outlined cells changed`;
      const warnings = document.createElement("ul");
      warnings.className = "template-excel-import-warnings";
      const warn = (message, action) => {
        const item = document.createElement("li");
        item.textContent = message;
        if (action) item.append(" ", action);
        warnings.appendChild(item);
      };
      for (const message of pendingPaste.warnings) warn(message);
      const counts = new Map();
      for (const { path } of after.tokens) counts.set(path, (counts.get(path) || 0) + 1);
      for (const { key, path } of before.tokens) {
        if (counts.get(path)) counts.set(path, counts.get(path) - 1);
        else warn(`${key} · Removed {${path}}`);
      }
      const paths = getSuggestions();
      const known = new Set([...paths, "__DUMP__", "__DUMP_VALUES__", "__DUMP_WITH_VALUES__"]);
      const contexts = Array.from(new Set(pathContexts.values()));
      const anchor = (key) => {
        const { r1, c1 } = parseRange(key);
        return r1 + ":" + c1;
      };
      const pastedText = new Map();
      if (pasteMode === "text") {
        for (const [key, cell] of Object.entries(pendingPaste.ranges)) {
          if (cell.text) pastedText.set(anchor(key), cell);
        }
      }
      for (const { key, path, raw } of after.tokens) {
        if (warnings.children.length >= 100) {
          warn("Additional paths not checked. Review the pasted content.");
          break;
        }
        if (known.has(path)) continue;
        const invalidPath = !path || /(^\.|\.$|\.\.)/.test(path) || !runtime.services.template.parseTemplatePathSegments(path);
        if (!invalidPath && contexts.some((context) => runtime.services.template.resolveTemplatePathValue(context, path) !== undefined)) {
          known.add(path);
          continue;
        }
        const suggestion = paths.find((option) => {
          if (Math.abs(path.length - option.length) > 1) return false;
          let i = 0;
          while (i < path.length && path[i] === option[i]) i++;
          return path.slice(i + 1) === option.slice(i + 1) || path.slice(i + 1) === option.slice(i) || path.slice(i) === option.slice(i + 1);
        });
        const note = invalidPath ? "Invalid path" : suggestion ? "Possible typo" : "Not found in sample";
        const cell = pasteMode === "text" ? pastedText.get(anchor(key)) : pendingPaste.ranges[key];
        const fix = suggestion && pasteMode !== "format" && cell?.text?.includes(raw)
          ? button("Use {" + suggestion + "}", () => {
            cell.text = cell.text.replace(raw, "{" + suggestion + "}");
            renderForm();
          }) : null;
        warn(`${key} · ${note} ${raw}`, fix);
      }
      reportExcel(warnings.children.length ? "Excel preview created with warnings." : "Excel preview created successfully.", warnings.children.length ? "warning" : "success");
      candidate.appendChild(summary);
      if (warnings.children.length) candidate.appendChild(warnings);
      const comparison = document.createElement("div");
      comparison.className = "template-excel-compare";
      tables.forEach((table, index) => {
        const label = document.createElement("strong");
        label.textContent = index ? "After · " + after.label : "Before · " + before.label;
        const preview = document.createElement("div");
        preview.className = index ? "template-excel-import-preview" : "template-excel-import-preview template-excel-before";
        preview.appendChild(table);
        const section = document.createElement("div");
        section.append(label, preview);
        comparison.appendChild(section);
      });
      const replace = button("Replace selected key", () => {
        if (!candidate.isConnected || !currentDefinition() || pendingPaste?.targetKey !== selectedKey) return;
        setDefinition(selectedKey, replaceRanges(definition, ranges));
        selectDraftKey(selectedKey);
        reportExcel(`Replaced draft template "${selectedKey}". Click Apply to save.`, "success");
      }, "primary");
      candidate.append(comparison, replace);
    }


    function renderForm() {
      const root = document.createElement("div");
      root.className = "template-config-builder";
      const topbar = document.createElement("div");
      topbar.className = "template-builder-topbar";
      const keyField = document.createElement("label");
      keyField.className = "template-builder-field template-builder-key-field";
      const keyLabel = document.createElement("span");
      keyLabel.textContent = "Template Key";
      const select = document.createElement("select");
      select.className = "template-config-select";
      select.setAttribute("aria-label", "Template Key");
      Object.keys(draft.templates).forEach((key) => {
        const option = document.createElement("option");
        option.value = key;
        option.textContent = key;
        select.appendChild(option);
      });
      select.value = selectedKey;
      select.addEventListener("change", () => {
        if (!Object.prototype.hasOwnProperty.call(draft.templates, select.value)) {
          select.value = selectedKey;
          return;
        }
        selectDraftKey(select.value);
      });
      keyField.append(keyLabel, select);
      topbar.appendChild(keyField);
      const excelActions = document.createElement("div");
      excelActions.className = "template-builder-key-actions";
      const actions = document.createElement("div");
      actions.className = "template-builder-key-actions";
      excelActions.appendChild(button("Copy to Excel", async () => {
        const definition = currentDefinition();
        const excel = runtime.services.templateExcel;
        if (!definition) return;
        if (!excel) { report("Excel template service is unavailable."); return; }
        try {
          const payload = excel.buildClipboardPayload(selectedKey, definition);
          const rich = await excel.writeClipboard(payload);
          report("");
          reportExcel(rich ? "Copied raw template \"" + selectedKey + "\" to Excel." : "Copied \"" + selectedKey + "\" as TSV because rich clipboard is unavailable.", rich ? "success" : "warning");
        } catch (reason) {
          reportExcel("");
          report(reason && reason.message ? reason.message : "Copy to Excel failed.");
        }
      }));
      excelActions.appendChild(button("Paste from Excel", () => {
        if (!currentDefinition()) return;
        pasteMode = "all";
        pendingPaste = null;
        pasteOpen = true;
        reportExcel("");
        report("");
        renderActive();
        host.querySelector(".template-excel-paste-zone")?.focus();
      }));
      actions.appendChild(button("Add Key", () => {
        let key = "NEW_TEMPLATE";
        let index = 1;
        while (Object.prototype.hasOwnProperty.call(draft.templates, key)) { index += 1; key = "NEW_TEMPLATE_" + index; }
        addTemplateKey(key, {});
      }));
      actions.appendChild(button("Clone Key", () => {
        const definition = currentDefinition();
        if (!definition) return;
        let key = selectedKey + "_COPY";
        let index = 1;
        while (Object.prototype.hasOwnProperty.call(draft.templates, key)) { index += 1; key = selectedKey + "_COPY_" + index; }
        addTemplateKey(key, definition);
      }));
      const deleteKeyButton = button("Delete Key", () => {
        const keys = Object.keys(draft.templates);
        if (keys.length <= 1) { report("At least one template key is required."); return; }
        if (!confirm("Delete template key \"" + selectedKey + "\"?")) return;
        remember();
        delete draft.templates[selectedKey];
        buffers.delete(selectedKey);
        invalid.delete(selectedKey);
        selectDraftKey(Object.keys(draft.templates)[0] || "DEFAULT");
      }, "danger-lite");
      if (defaultTemplateKeys.has(selectedKey)) {
        deleteKeyButton.disabled = true;
        deleteKeyButton.title = "Built-in template keys are restored on Apply; edit or clone this key instead.";
        deleteKeyButton.setAttribute("aria-label", "Delete Key unavailable for built-in template");
      }
      actions.appendChild(deleteKeyButton);
      topbar.appendChild(actions);
      const undoButton = button("Undo", () => restore(undo, redo));
      const redoButton = button("Redo", () => restore(redo, undo));
      const refreshHistory = () => {
        undoButton.disabled = !undo.length;
        redoButton.disabled = !redo.length;
      };
      undoButton.title = "Undo (Ctrl+Z)";
      redoButton.title = "Redo (Ctrl+Y)";
      refreshHistory();
      excelActions.append(undoButton, redoButton);
      root.append(topbar, excelActions);

      const field = document.createElement("label");
      field.className = "template-builder-field template-builder-json-field";
      field.setAttribute("for", "template-builder-json");
      const fieldLabel = document.createElement("span");
      fieldLabel.textContent = "Template JSON";
      const wrap = document.createElement("div");
      wrap.className = "template-config-text-field";
      const textArea = document.createElement("textarea");
      textArea.id = "template-builder-json";
      textArea.className = "template-config-json template-builder-textarea";
      textArea.setAttribute("aria-label", "Template JSON");
      textArea.setAttribute("spellcheck", "false");
      textArea.setAttribute("wrap", "off");
      textArea.value = buffers.get(selectedKey) ?? JSON.stringify(draft.templates[selectedKey], null, 2);
      const popup = document.createElement("div");
      popup.className = "template-config-token-suggest";
      popup.hidden = true;
      textArea.addEventListener("input", (event) => {
        if (textArea.value === (buffers.get(selectedKey) ?? JSON.stringify(draft.templates[selectedKey], null, 2))) return;
        remember(["insertText", "deleteContentBackward", "deleteContentForward"].includes(event.inputType));
        refreshHistory();
        if (pendingPaste) {
          pendingPaste = null;
          root.querySelector(".template-excel-candidate")?.remove();
          reportExcel("Draft changed. Paste again to compare.", "warning");
        }
        updateDraft(selectedKey, textArea.value);
        showSelectedErrors();
        schedulePreview(80);
      });
      bindSuggestions(textArea, popup);
      for (const event of ["click", "keyup", "select"]) textArea.addEventListener(event, highlightSelection);
      wrap.append(textArea, popup);
      field.append(fieldLabel, wrap);

      const tools = document.createElement("div");
      tools.className = "template-json-tools";
      const picker = document.createElement("div");
      picker.className = "template-placeholder-picker";
      picker.hidden = true;
      const search = document.createElement("input");
      search.type = "search";
      search.placeholder = "Search placeholder paths";
      search.setAttribute("aria-label", search.placeholder);
      const results = document.createElement("div");
      results.className = "template-placeholder-results";
      picker.append(search, results);
      const closePicker = () => {
        picker.hidden = true;
        insertButton.setAttribute("aria-expanded", "false");
      };
      const renderPaths = () => {
        const query = search.value.trim().toLowerCase();
        const paths = getSuggestions().filter((path) => path.toLowerCase().includes(query)).slice(0, suggestionLimit);
        results.replaceChildren(...paths.map((path) => {
          const placeholder = `{${path}}`;
          const sample = resolveText(placeholder, pathContexts.get(path)).text.replace(/\s+/g, " ").trim();
          return button(sample ? `${placeholder} = ${sample.slice(0, 100)}` : placeholder, () => {
            const start = textArea.selectionStart;
            const end = textArea.selectionEnd;
            if (invalid.has(selectedKey) || !isTemplateTextSelection(textArea)) {
              report('Place the cursor inside a "text" value in valid JSON.');
              closePicker();
              focusJson(textArea, start, end);
              return;
            }
            const insertion = JSON.stringify(placeholder).slice(1, -1);
            try {
              JSON.parse(textArea.value.slice(0, start) + insertion + textArea.value.slice(end));
            } catch {
              report("Select complete characters before inserting a placeholder.");
              closePicker();
              focusJson(textArea, start, end);
              return;
            }
            textArea.setRangeText(insertion, start, end, "end");
            textArea.dispatchEvent(new Event("input", { bubbles: true }));
            closePicker();
            focusJson(textArea, textArea.selectionStart);
          });
        }));
        if (!paths.length) {
          results.textContent = getSuggestions().length
            ? "No matching placeholder paths."
            : "Render ABAP that uses this key to see available paths.";
        }
      };
      const insertButton = button("Insert placeholder", () => {
        if (!picker.hidden) { closePicker(); return; }
        if (invalid.has(selectedKey) || !isTemplateTextSelection(textArea)) {
          report('Place the cursor inside a "text" value in valid JSON.');
          textArea.focus();
          return;
        }
        hideSuggestions();
        picker.hidden = false;
        insertButton.setAttribute("aria-expanded", "true");
        search.value = "";
        renderPaths();
        search.focus();
      });
      insertButton.setAttribute("aria-expanded", "false");
      search.addEventListener("input", renderPaths);
      picker.addEventListener("keydown", (event) => {
        if (event.key !== "Escape") return;
        event.stopPropagation();
        closePicker();
        insertButton.focus();
      });
      tools.append(insertButton, button("Format JSON", () => {
        if (invalid.has(selectedKey)) {
          showApplyErrors(draftErrors());
          return;
        }
        textArea.value = JSON.stringify(draft.templates[selectedKey], null, 2);
        textArea.dispatchEvent(new Event("input", { bubbles: true }));
      }));
      tools.appendChild(button("Optimize JSON", () => {
        const definition = currentDefinition();
        if (!definition) return;
        const ranges = runtime.services.templateExcel.optimizeRanges(definition.ranges || definition);
        textArea.value = JSON.stringify(replaceRanges(definition, ranges), null, 2);
        textArea.dispatchEvent(new Event("input", { bubbles: true }));
      }));
      root.append(tools, picker);
      root.appendChild(field);
      if (guide) root.appendChild(guide);

      if (pasteOpen) {
        const panel = document.createElement("section");
        panel.className = "template-excel-import-panel";
        const head = document.createElement("div");
        head.className = "template-excel-import-head";
        const title = document.createElement("strong");
        title.textContent = "Paste Excel into " + selectedKey;
        head.append(title, button("Cancel", () => {
          pendingPaste = null;
          pasteOpen = false;
          reportExcel("");
          report("");
          renderActive();
        }));
        panel.appendChild(head);
        const zone = document.createElement("div");
        zone.className = "template-excel-paste-zone";
        zone.tabIndex = 0;
        zone.textContent = "Click here, then press Ctrl+V";
        zone.addEventListener("paste", (event) => {
          event.preventDefault();
          const definition = currentDefinition();
          const excel = runtime.services.templateExcel;
          if (!definition || !excel) return;
          try {
            pendingPaste = excel.parseClipboardPayload({
              html: event.clipboardData ? event.clipboardData.getData("text/html") : "",
              text: event.clipboardData ? event.clipboardData.getData("text/plain") : "",
              currentOptions: definition._options || definition.options || {}
            });
            pendingPaste.targetKey = selectedKey;
            report("");
            renderActive();
          } catch (reason) {
            pendingPaste = null;
            reportExcel("");
            renderActive();
            report(reason && reason.message ? reason.message : "Paste from Excel failed.");
          }
        });
        const mode = document.createElement("select");
        mode.className = "template-config-select";
        mode.setAttribute("aria-label", "Paste mode");
        mode.add(new Option("Paste All", "all"));
        mode.add(new Option("Paste Format Only", "format"));
        mode.add(new Option("Paste Text Only", "text"));
        mode.value = pasteMode;
        mode.addEventListener("change", () => {
          pasteMode = mode.value;
          panel.querySelector(".template-excel-candidate")?.remove();
          if (pendingPaste) showCandidate(panel);
          else zone.focus();
        });
        panel.append(mode, zone);
        if (pendingPaste?.targetKey === selectedKey) showCandidate(panel);
        excelActions.after(panel);
      }
      host.replaceChildren(root);
    }

    function renderActive() {
      hideSuggestions();
      suggestionCache.clear();
      priorityCache.clear();
      showSelectedErrors();
      renderForm();
      renderPreview();
    }
    function applyDraft() {
      const errors = draftErrors();
      if (errors.length) { showApplyErrors(errors); return; }
      if (!applyConfig(draft, { save: true })) {
        const message = String(els.templateConfigError && els.templateConfigError.textContent || "").trim();
        if (message) report(message);
        return;
      }
      report("");
      setError("");
      applied = true;
      closeModal();
    }
    applyButton.addEventListener("click", applyDraft);
    modal.root.addEventListener("keydown", (event) => {
      if ((event.ctrlKey || event.metaKey) && !event.altKey && !event.isComposing &&
          !event.target.matches('input, [contenteditable="true"]') && /^[zy]$/i.test(event.key)) {
        event.preventDefault();
        if (event.key.toLowerCase() === "y" || event.shiftKey) restore(redo, undo);
        else restore(undo, redo);
        return;
      }
      if ((event.ctrlKey || event.metaKey) && event.key === "Enter") {
        event.preventDefault();
        applyDraft();
      }
    });
    const beforeUnload = (event) => {
      if (isDirty()) { event.preventDefault(); event.returnValue = ""; }
    };
    window.addEventListener("beforeunload", beforeUnload);
    renderActive();
    modal.setCleanup(() => {
      window.removeEventListener("beforeunload", beforeUnload);
      activeSplitController = null;
      if (previewTimer) clearTimeout(previewTimer);
      hideSuggestions();
      if (typeof media.removeEventListener === "function") media.removeEventListener("change", onMediaChange);
      else if (typeof media.removeListener === "function") media.removeListener(onMediaChange);
      els.templateConfigJson = previousJson || null;
      els.templateConfigError = previousError || null;
    });
  }

  runtime.registerService("templateFormEditor", {
    applyTemplateFormEditorPct: applyPct,
    loadTemplateFormEditorPct: loadPct,
    normalizeTemplateFormEditorPct: normalizePct,
    openTemplateConfigModal
  });
})(window);
