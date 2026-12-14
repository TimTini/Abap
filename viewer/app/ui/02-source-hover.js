"use strict";
(function registerSourceHoverService(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before source hover loads.");
  }

  const state = runtime.state;
  const els = runtime.els;
  const buildTraceModel = runtime.requireServiceMethod("descriptions", "buildDataCatalogTraceModel");
  const getDataCatalogJumpLine = runtime.requireServiceMethod("descriptions", "getDataCatalogJumpLine");
  const showDeclarationPreview = runtime.requireServiceMethod("uiNavigation", "showDeclarationPreview");
  const hideDeclarationPreview = runtime.requireServiceMethod("uiNavigation", "hideDeclarationPreview");
  const isPreviewEngaged = runtime.requireServiceMethod("uiNavigation", "isPreviewEngaged");
  const scheduleHideDeclarationPreview = runtime.requireServiceMethod("uiNavigation", "scheduleHideDeclarationPreview");
  const walkObjects = runtime.requireServiceMethod("output", "walkObjects");
  const computeLineOffsets = runtime.requireServiceMethod("output", "computeLineOffsets");
  const measureInputLineMetrics = runtime.requireServiceMethod("output", "measureInputLineMetrics");
  const preview = document.getElementById("declarationPreview");

  let tokenCacheSource = null;
  let tokenCache = [];
  let tokensByLine = new Map();
  let statementCacheSource = null;
  let statementCache = [];
  let statementsByLine = new Map();
  let lastHoverKey = "";
  let dismissedKey = "";
  let lastRenderObjects = null;
  const textMetricCache = new Map();
  let declRangeCacheData = null;
  let declRangeCacheSource = null;
  let declRangesByLine = new Map();
  let objectIndexRoots = null;
  let objectIndexData = null;
  let objectsByLine = new Map();
  let previewResolutionByOffset = new Map();

  function clearHover() {
    dismissedKey = "";
    lastHoverKey = "";
    hideDeclarationPreview();
  }

  function scheduleClearHover() {
    dismissedKey = "";
    lastHoverKey = "";
    scheduleHideDeclarationPreview();
  }

  function invalidateTextMetrics() {
    textMetricCache.clear();
  }

  function isDeclLike(value) {
    return Boolean(value)
      && typeof value === "object"
      && typeof value.name === "string"
      && typeof value.objectType === "string";
  }

  function addIndexedDecl(output, decl, signals) {
    if (!isDeclLike(decl)) return;
    const aliases = new Set([String(decl.name).trim().toUpperCase()]);
    for (const signal of signals || []) {
      const values = Array.isArray(signal) ? signal : [signal];
      for (const value of values) {
        if (value && typeof value === "object") continue;
        const text = String(value ?? "").trim().toUpperCase();
        if (text) aliases.add(text);
      }
    }
    output.push({ decl, aliases });
  }

  function collectIndexedDecls(value, output, seen) {
    if (!value || typeof value !== "object" || seen.has(value)) return;
    seen.add(value);
    if (isDeclLike(value)) {
      addIndexedDecl(output, value, []);
      return;
    }
    const pairs = [
      [value.decl, [value.value, value.valueRef, value.declRef]],
      [value.valueDecl, [value.value, value.valueRef]],
      [value.outputDecl, [value.output, value.outputRef]],
      [value.leftOperandDecl, [value.leftOperand]],
      [value.rightOperandDecl, [value.rightOperand]],
      [value.lowerOperandDecl, [value.lowerOperand]],
      [value.upperOperandDecl, [value.upperOperand]]
    ];
    for (const [decl, signals] of pairs) addIndexedDecl(output, decl, signals);
    for (const [key, child] of Object.entries(value)) {
      if (key === "parent" || key === "originDecls") continue;
      collectIndexedDecls(child, output, seen);
    }
  }

  function isFreshSource() {
    const source = String(state.parsedAbapSource || "");
    return Boolean(source)
      && state.inputMode !== "json"
      && (!els.inputText || source === String(els.inputText.value || ""));
  }

  function rebuildObjectIndexIfNeeded() {
    const roots = isFreshSource() && Array.isArray(state.renderObjects) ? state.renderObjects : [];
    if (roots === objectIndexRoots && objectIndexData === state.data) return;
    objectIndexRoots = roots;
    objectIndexData = state.data;
    objectsByLine = new Map();
    previewResolutionByOffset = new Map();
    const source = String(state.parsedAbapSource || "");
    const offsets = source ? computeLineOffsets(source) : [];
    walkObjects(roots, (object) => {
      if (!object || typeof object !== "object") return;
      const line = Number(object.lineStart);
      if (!Number.isFinite(line) || line < 1) return;
      const refs = [];
      collectIndexedDecls(object.values, refs, new Set());
      collectIndexedDecls(object.extras, refs, new Set());
      if (!refs.length) return;
      const range = object.extras && object.extras.statementChain
        && object.extras.statementChain.sourceRange;
      const sourceStart = range
        ? getOffsetForLineColumn(source, offsets, range.lineStart, range.columnStart)
        : null;
      const sourceEnd = range
        ? getOffsetForLineColumn(source, offsets, range.lineEnd, range.columnEnd)
        : null;
      const row = {
        segmentIndex: Number.isFinite(Number(object.segmentIndex)) ? Number(object.segmentIndex) : null,
        sourceStart,
        sourceEnd,
        refs
      };
      const firstIndexedLine = range ? Math.max(1, Number(range.lineStart) || line) : line;
      const lastIndexedLine = range
        ? Math.max(firstIndexedLine, Number(range.lineEnd) || firstIndexedLine)
        : line;
      for (let indexedLine = firstIndexedLine; indexedLine <= lastIndexedLine; indexedLine += 1) {
        const rows = objectsByLine.get(indexedLine) || [];
        rows.push(row);
        objectsByLine.set(indexedLine, rows);
      }
    });
  }

  function getTokens(source) {
    if (source === tokenCacheSource) {
      return tokenCache;
    }
    tokenCacheSource = source;
    statementCacheSource = source;
    tokenCache = [];
    tokensByLine = new Map();
    statementCache = [];
    statementsByLine = new Map();
    previewResolutionByOffset = new Map();
    const parser = global.AbapParser;
    if (!parser || typeof parser.lexAbapSource !== "function") {
      return tokenCache;
    }
    const lexed = parser.lexAbapSource(source);
    tokenCache = Array.isArray(lexed && lexed.tokens) ? lexed.tokens : [];
    for (const token of tokenCache) {
      const line = Number(token.lineStart);
      if (!Number.isFinite(line)) continue;
      const rows = tokensByLine.get(line) || [];
      rows.push(token);
      tokensByLine.set(line, rows);
    }
    if (typeof parser.splitStatements === "function") {
      statementCache = parser.splitStatements(tokenCache, source) || [];
      for (const statement of statementCache) {
        const firstLine = Math.max(1, Number(statement.lineStart) || 1);
        const lastLine = Math.max(firstLine, Number(statement.lineEnd) || firstLine);
        for (let line = firstLine; line <= lastLine; line += 1) {
          const rows = statementsByLine.get(line) || [];
          rows.push(statement);
          statementsByLine.set(line, rows);
        }
      }
    }
    return tokenCache;
  }

  function getStatementAt(offset, line) {
    if (statementCacheSource !== String(state.parsedAbapSource || "")) {
      return null;
    }
    const onLine = statementsByLine.get(Number(line)) || [];
    const index = onLine.findIndex((statement) => (
      Number(statement.offsetStart) <= offset && offset < Number(statement.offsetEnd)
    ));
    return index >= 0 ? { statement: onLine[index], index } : null;
  }

  function getTextMetrics(input) {
    return { ...getFontMetrics(input), lineHeight: measureInputLineMetrics().effectivePitch };
  }

  function getFontMetrics(input) {
    const style = global.getComputedStyle(input);
    const cacheKey = [
      style.font,
      style.fontSize,
      style.fontFamily,
      style.lineHeight,
      style.letterSpacing,
      style.paddingLeft,
      style.paddingTop,
      style.tabSize
    ].join("|");
    if (textMetricCache.has(cacheKey)) {
      return textMetricCache.get(cacheKey);
    }
    let charWidth = 0;
    let measureChar = null;
    try {
      const canvas = document.createElement("canvas");
      const context = canvas.getContext("2d");
      if (context) {
        context.font = style.font;
        charWidth = context.measureText("M").width;
        measureChar = (char) => context.measureText(char).width;
      }
    } catch {
      // The fixed-width editor has a safe fallback when canvas is unavailable.
    }
    const metrics = {
      charWidth: Math.max(1, charWidth || (Number.parseFloat(style.fontSize) || 13) * 0.6),
      paddingLeft: Number.parseFloat(style.paddingLeft) || 0,
      paddingTop: Number.parseFloat(style.paddingTop) || 0,
      tabSize: Math.max(1, Number.parseInt(style.tabSize, 10) || 8),
      measureChar
    };
    textMetricCache.set(cacheKey, metrics);
    return metrics;
  }

  function visualWidthForChar(char, visualX, metrics) {
    if (char !== "\t") {
      if (char.codePointAt(0) < 128) {
        return metrics.charWidth;
      }
      if (typeof metrics.measureChar === "function") {
        const measured = Number(metrics.measureChar(char));
        if (Number.isFinite(measured) && measured > 0) {
          return measured;
        }
      }
      // ponytail: use a two-cell fallback for wide CJK when canvas metrics are unavailable.
      return /[\u1100-\u115f\u2329\u232a\u2e80-\u303e\u3040-\ua4cf\uac00-\ud7a3\uf900-\ufaff\ufe10-\ufe19\ufe30-\ufe6f\uff00-\uff60\uffe0-\uffe6]/u.test(char)
        ? metrics.charWidth * 2
        : metrics.charWidth;
    }
    const tabStop = metrics.charWidth * metrics.tabSize;
    return tabStop - (visualX % tabStop || 0);
  }

  function columnForVisualX(lineText, x, metrics) {
    let visualX = 0;
    for (let index = 0; index < lineText.length; index += 1) {
      const width = visualWidthForChar(lineText[index], visualX, metrics);
      if (x < visualX + width) {
        return index + 1;
      }
      visualX += width;
    }
    return lineText.length + 1;
  }

  function visualXForColumn(lineText, column, metrics) {
    let visualX = 0;
    const target = Math.max(1, Number(column) || 1) - 1;
    for (let index = 0; index < target && index < lineText.length; index += 1) {
      visualX += visualWidthForChar(lineText[index], visualX, metrics);
    }
    return visualX;
  }

  function getTokenAtPointer(event) {
    const input = els.inputText;
    const source = String(state.parsedAbapSource || "");
    if (!input || state.inputMode === "json" || !source || source !== String(input.value || "")) {
      return null;
    }

    const rect = input.getBoundingClientRect();
    const metrics = getTextMetrics(input);
    const x = event.clientX - rect.left + input.scrollLeft - metrics.paddingLeft;
    const y = event.clientY - rect.top + input.scrollTop - metrics.paddingTop;
    if (x < 0 || y < 0 || x >= input.scrollWidth || y >= input.scrollHeight) {
      return null;
    }

    const line = Math.floor(y / metrics.lineHeight) + 1;
    const offsets = Array.isArray(state.inputLineOffsets) && state.inputLineOffsets.length
      ? state.inputLineOffsets
      : computeLineOffsets(source);
    const lineStart = offsets[line - 1];
    if (lineStart === undefined) {
      return null;
    }
    const lineEnd = line < offsets.length ? offsets[line] - 1 : source.length;
    const lineText = source.slice(lineStart, Math.max(lineStart, lineEnd));
    const column = columnForVisualX(lineText, x, metrics);
    const offset = lineStart + column - 1;
    const tokens = getTokens(source);
    let low = 0;
    let high = tokens.length - 1;
    let token = null;
    while (low <= high) {
      const middle = Math.floor((low + high) / 2);
      const candidate = tokens[middle];
      if (offset < Number(candidate.offsetStart)) {
        high = middle - 1;
      } else if (offset >= Number(candidate.offsetEnd)) {
        low = middle + 1;
      } else {
        token = candidate;
        break;
      }
    }
    if (!token || token.kind !== "identifier") {
      return null;
    }
    return { token, line, lineText, offset, rect, metrics };
  }

  function getObjectCandidates(statementLine, statementIndex, tokenUpper, actualLine, actualOffset) {
    rebuildObjectIndexIfNeeded();
    const candidates = [];
    const seenDecls = new Set();
    const lines = [Number(statementLine)];
    if (Number.isFinite(Number(actualLine))) {
      lines.unshift(Number(actualLine));
    }
    const tokenKey = String(tokenUpper || "").trim().toUpperCase();
    for (const line of lines) {
      for (const object of objectsByLine.get(line) || []) {
        const hasSourceRange = Number.isFinite(object.sourceStart) && Number.isFinite(object.sourceEnd);
        if (hasSourceRange && Number.isFinite(Number(actualOffset))
          && (Number(actualOffset) < object.sourceStart || Number(actualOffset) >= object.sourceEnd)) {
          continue;
        }
        if (!hasSourceRange && statementIndex !== null && object.segmentIndex !== null
          && object.segmentIndex !== statementIndex) continue;
        for (const entry of object.refs) {
          if (!entry.aliases.has(tokenKey) || seenDecls.has(entry.decl)) continue;
          seenDecls.add(entry.decl);
          candidates.push(entry.decl);
        }
      }
      if (candidates.length) break;
    }
    return candidates;
  }

  function getOffsetForLineColumn(source, offsets, line, column) {
    const lineStart = offsets[Math.max(0, Number(line) - 1)];
    return lineStart === undefined ? null : lineStart + Math.max(0, Number(column) - 1);
  }

  function getDeclarationRanges(source, offsets) {
    if (declRangeCacheData === state.data && declRangeCacheSource === source) {
      return declRangesByLine;
    }
    declRangeCacheData = state.data;
    declRangeCacheSource = source;
    declRangesByLine = new Map();
    const decls = state.data && Array.isArray(state.data.decls) ? state.data.decls : [];
    for (const decl of decls) {
      const range = decl && (decl.sourceRange || (decl.synthetic && decl.structSourceRange));
      if (!range) {
        continue;
      }
      const start = getOffsetForLineColumn(source, offsets, range.lineStart, range.columnStart);
      const end = getOffsetForLineColumn(source, offsets, range.lineEnd, range.columnEnd);
      if (start === null || end === null) {
        continue;
      }
      const firstLine = Math.max(1, Number(range.lineStart) || 1);
      const lastLine = Math.max(firstLine, Number(range.lineEnd) || firstLine);
      const fieldLeaf = String(decl.fieldPath || decl.name || "")
        .trim().toUpperCase().split("-").pop();
      const entry = { decl, start, end, width: Math.max(0, end - start), fieldLeaf };
      for (let line = firstLine; line <= lastLine; line += 1) {
        const rows = declRangesByLine.get(line) || [];
        rows.push(entry);
        declRangesByLine.set(line, rows);
      }
    }
    return declRangesByLine;
  }

  function findDeclarationBySourceRange(hit) {
    const source = String(state.parsedAbapSource || "");
    const offsets = Array.isArray(state.inputLineOffsets) && state.inputLineOffsets.length
      ? state.inputLineOffsets
      : computeLineOffsets(source);
    const tokenUpper = String(hit.token.upper || hit.token.raw || "").trim().toUpperCase();
    const matches = [];
    const entries = getDeclarationRanges(source, offsets).get(hit.line) || [];
    for (const entry of entries) {
      if (hit.offset < entry.start || hit.offset >= entry.end) {
        continue;
      }
      const declName = String(entry.decl.name || "").trim().toUpperCase();
      if (entry.fieldLeaf !== tokenUpper && declName !== tokenUpper) {
        continue;
      }
      matches.push(entry);
    }
    matches.sort((left, right) => left.width - right.width);
    if (!matches.length) {
      return null;
    }
    const bestWidth = matches[0].width;
    const best = matches.filter((entry) => entry.width === bestWidth);
    const bestNames = new Set(best.map((entry) => String(entry.decl.name || "").trim().toUpperCase()));
    if (bestNames.size > 1) {
      return null;
    }
    const match = best[0];
    const trace = buildTraceModel(match.decl);
    if (trace && trace.editDecl && typeof trace.editDecl === "object") {
      return { decl: trace.editDecl, trace, context: match.decl };
    }
    return { decl: match.decl, trace: null, context: match.decl };
  }

  function resolveDeclaration(hit) {
    const tokenUpper = String(hit.token.upper || hit.token.raw || "").trim().toUpperCase();
    if (!tokenUpper || hit.token.kind !== "identifier") {
      return null;
    }
    rebuildObjectIndexIfNeeded();
    const cacheKey = Number(hit.token.offsetStart);
    if (Number.isFinite(cacheKey) && previewResolutionByOffset.has(cacheKey)) {
      const candidate = previewResolutionByOffset.get(cacheKey);
      if (!candidate) return null;
      const trace = buildTraceModel(candidate);
      const decl = trace && trace.editDecl && typeof trace.editDecl === "object"
        ? trace.editDecl
        : candidate;
      return { decl, trace, context: candidate };
    }
    const sourceRangeMatch = findDeclarationBySourceRange(hit);
    if (sourceRangeMatch) {
      if (Number.isFinite(cacheKey)) previewResolutionByOffset.set(cacheKey, sourceRangeMatch.context);
      return sourceRangeMatch;
    }
    const statementMatch = getStatementAt(hit.offset, hit.line);
    const statementLine = statementMatch ? Number(statementMatch.statement.lineStart) : hit.line;
    const statementIndex = statementMatch ? statementMatch.index : null;
    const candidates = getObjectCandidates(statementLine, statementIndex, tokenUpper, hit.line, hit.offset);
    for (const candidate of candidates) {
      if (Number.isFinite(cacheKey)) previewResolutionByOffset.set(cacheKey, candidate);
      const trace = buildTraceModel(candidate);
      const decl = trace && trace.editDecl && typeof trace.editDecl === "object"
        ? trace.editDecl
        : candidate;
      if (decl && typeof decl.name === "string") {
        return { decl, trace, context: candidate };
      }
    }
    if (Number.isFinite(cacheKey)) previewResolutionByOffset.set(cacheKey, null);
    return null;
  }

  function getPreviewableTokens(firstLine, lastLine) {
    if (!isFreshSource()) return [];
    const source = String(state.parsedAbapSource || "");
    getTokens(source);
    rebuildObjectIndexIfNeeded();
    const start = Math.max(1, Number(firstLine) || 1);
    const end = Math.max(start, Number(lastLine) || start);
    const offsets = Array.isArray(state.inputLineOffsets) && state.inputLineOffsets.length
      ? state.inputLineOffsets
      : computeLineOffsets(source);
    const result = [];
    for (let line = start; line <= end; line += 1) {
      for (const token of tokensByLine.get(line) || []) {
        if (token.kind !== "identifier") continue;
        const resolved = resolveDeclaration({ token, line, offset: Number(token.offsetStart) });
        if (!resolved || !resolved.decl) continue;
        const jumpLine = getDataCatalogJumpLine(resolved.decl);
        if (jumpLine > 0 && jumpLine <= offsets.length) {
          result.push({ token, edited: runtime.services.descriptions.hasDeclDescriptionOverride(resolved.decl) });
        }
      }
    }
    return result;
  }

  function getAnchorRect(hit) {
    const input = els.inputText;
    const x = hit.rect.left + hit.metrics.paddingLeft
      + visualXForColumn(hit.lineText, hit.token.columnStart, hit.metrics) - input.scrollLeft;
    const y = hit.rect.top + hit.metrics.paddingTop
      + ((hit.line - 1) * hit.metrics.lineHeight) - input.scrollTop;
    const width = Math.max(1, (Number(hit.token.offsetEnd) - Number(hit.token.offsetStart)) * hit.metrics.charWidth);
    return {
      left: x,
      right: x + width,
      top: y,
      bottom: y + hit.metrics.lineHeight,
      width,
      height: hit.metrics.lineHeight
    };
  }

  function handlePointerMove(event) {
    if (isPreviewEngaged()) return;
    const hit = getTokenAtPointer(event);
    const key = hit ? `${hit.line}:${hit.token.offsetStart}` : "";
    if (dismissedKey && key === dismissedKey && state.renderObjects === lastRenderObjects) return;
    dismissedKey = "";
    if (!preview.hidden && lastHoverKey && state.renderObjects === lastRenderObjects) {
      // Keep the edit target stable while crossing text on the way to the popup.
      if (key === lastHoverKey) runtime.services.uiNavigation.cancelPreviewChange();
      else runtime.services.uiNavigation.schedulePreviewChange(() => showHover(hit, key));
      return;
    }
    showHover(hit, key);
  }

  function showHover(hit, key) {
    if (!hit) {
      clearHover();
      return;
    }
    lastHoverKey = key;
    lastRenderObjects = state.renderObjects;
    const resolved = resolveDeclaration(hit);
    const decl = resolved && resolved.decl;
    if (!decl) {
      hideDeclarationPreview();
      return;
    }
    const traceText = resolved.trace && String(resolved.trace.traceText || "").trim();
    const label = traceText && traceText !== "No root binding"
      ? traceText
      : String(decl.name || hit.token.raw || "");
    showDeclarationPreview(getAnchorRect(hit), decl, label, resolved.context);
  }

  function init() {
    if (!els.inputText) {
      return;
    }
    document.addEventListener("keydown", (event) => {
      if (event.key === "Escape" && !preview.hidden) dismissedKey = lastHoverKey;
    }, true);
    els.inputText.addEventListener("pointermove", handlePointerMove, { passive: true });
    els.inputText.addEventListener("pointerleave", scheduleClearHover, { passive: true });
    els.inputText.addEventListener("input", clearHover);
    els.inputText.addEventListener("blur", (event) => {
      if (!preview.contains(event.relatedTarget)) clearHover();
    });
    els.inputText.addEventListener("scroll", () => {
      if (!isPreviewEngaged()) clearHover();
    }, { passive: true });
  }

  init();
  runtime.registerService("sourceHover", {
    clearHover,
    handlePointerMove,
    getPreviewableTokens,
    getTextMetrics,
    visualXForColumn,
    invalidateTextMetrics
  });
})(window);
