"use strict";

(function registerSourceUnderlines(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before source underlines loads.");
  }

  const state = runtime.state;
  const els = runtime.els;
  const sourceHover = runtime.requireServiceMethod("sourceHover", "getPreviewableTokens");
  const getTextMetrics = runtime.requireServiceMethod("sourceHover", "getTextMetrics");
  const visualXForColumn = runtime.requireServiceMethod("sourceHover", "visualXForColumn");
  const computeLineOffsets = runtime.requireServiceMethod("output", "computeLineOffsets");

  let overlay = null;
  let refreshRaf = 0;

  function ensureOverlay() {
    if (overlay || !els.inputText || !els.inputText.parentElement) {
      return overlay;
    }
    overlay = document.createElement("div");
    overlay.className = "source-token-underlines";
    overlay.setAttribute("aria-hidden", "true");
    els.inputText.parentElement.appendChild(overlay);
    return overlay;
  }

  function clearOverlay() {
    if (overlay) {
      overlay.replaceChildren();
    }
  }

  function getLineText(source, offsets, line) {
    const start = offsets[line - 1];
    if (start === undefined) {
      return "";
    }
    const end = offsets[line] === undefined ? source.length : Math.max(start, offsets[line] - 1);
    return source.slice(start, end);
  }

  function positionOverlay(input) {
    const host = input.parentElement;
    if (!host || !overlay) {
      return;
    }
    overlay.style.left = `${input.offsetLeft}px`;
    overlay.style.top = `${input.offsetTop}px`;
    overlay.style.width = `${input.clientWidth}px`;
    overlay.style.height = `${input.clientHeight}px`;
  }

  function render() {
    refreshRaf = 0;
    const input = els.inputText;
    const target = ensureOverlay();
    if (!input || !target) {
      return;
    }
    if (input.clientHeight === 0) {
      clearOverlay();
      return;
    }
    const source = String(state.parsedAbapSource || "");
    if (state.inputMode === "json" || !source || source !== String(input.value || "")) {
      clearOverlay();
      return;
    }

    const currentMetrics = getTextMetrics(input);
    const offsets = Array.isArray(state.inputLineOffsets) && state.inputLineOffsets.length
      ? state.inputLineOffsets
      : computeLineOffsets(source);
    const firstLine = Math.max(
      1,
      Math.floor(Math.max(0, input.scrollTop - currentMetrics.paddingTop) / currentMetrics.lineHeight) + 1
    );
    const visibleLineCount = Math.ceil(input.clientHeight / currentMetrics.lineHeight) + 1;
    const lastLine = Math.min(offsets.length, firstLine + visibleLineCount);
    const tokens = sourceHover(firstLine, lastLine);
    positionOverlay(input);
    const fragment = document.createDocumentFragment();
    for (const { token, edited } of tokens) {
      const line = Number(token && token.lineStart);
      const column = Number(token && token.columnStart);
      const raw = String(token && token.raw || "");
      if (!Number.isFinite(line) || line < firstLine || line > lastLine || !raw) {
        continue;
      }
      const lineText = getLineText(source, offsets, line);
      const left = currentMetrics.paddingLeft
        + visualXForColumn(lineText, column, currentMetrics)
        - input.scrollLeft;
      const width = visualXForColumn(raw, raw.length + 1, currentMetrics);
      const underline = document.createElement("span");
      underline.className = "source-token-underline";
      underline.classList.toggle("is-edited", edited);
      underline.style.left = `${left}px`;
      underline.style.top = `${currentMetrics.paddingTop
        + ((line - 1) * currentMetrics.lineHeight)
        - input.scrollTop
        + currentMetrics.lineHeight - 2}px`;
      underline.style.width = `${Math.max(2, width)}px`;
      fragment.appendChild(underline);
    }
    target.replaceChildren(fragment);
  }

  function refresh() {
    if (!refreshRaf) {
      refreshRaf = global.requestAnimationFrame(render);
    }
  }

  function init() {
    if (!els.inputText) {
      return;
    }
    ensureOverlay();
    els.inputText.addEventListener("scroll", refresh, { passive: true });
    if (typeof global.ResizeObserver === "function") {
      const observer = new global.ResizeObserver(refresh);
      observer.observe(els.inputText);
      if (els.inputText.parentElement) {
        observer.observe(els.inputText.parentElement);
      }
    }
    global.addEventListener("resize", refresh, { passive: true });
    if (document.fonts && typeof document.fonts.addEventListener === "function") {
      const refreshFontMetrics = () => {
        runtime.services.sourceHover.invalidateTextMetrics();
        refresh();
      };
      document.fonts.addEventListener("loadingdone", refreshFontMetrics);
      document.fonts.addEventListener("loadingerror", refreshFontMetrics);
    }
    refresh();
  }

  init();
  runtime.registerService("sourceUnderlines", { refresh });
})(window);
