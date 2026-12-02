(function () {
  "use strict";

  const SAMPLE = `* Validate incoming quantity before forwarding.
DATA gv_total TYPE i.
DATA gv_status TYPE string.
FORM calculate USING iv_base TYPE i CHANGING cv_total TYPE i.
  cv_total = iv_base + 1.
  IF cv_total > 10.
    gv_status = 'HIGH'. " alert route
  ELSE.
    gv_status = 'NORMAL'.
  ENDIF.
ENDFORM.
START-OF-SELECTION.
PERFORM calculate USING 9 CHANGING gv_total.
WRITE: / gv_status, gv_total.`;

  const refs = {
    source: document.getElementById("source-code"),
    gutter: document.getElementById("line-gutter"),
    render: document.getElementById("render-source"),
    reset: document.getElementById("reset-source"),
    file: document.getElementById("file-name"),
    sourceStatus: document.getElementById("source-status"),
    state: document.getElementById("parse-state"),
    resultList: document.getElementById("result-list"),
    resultEmpty: document.getElementById("result-empty"),
    declList: document.getElementById("decl-list"),
    declEmpty: document.getElementById("decl-empty"),
    diagnostics: document.getElementById("diagnostics"),
    resultCount: document.getElementById("result-count"),
    dataCount: document.getElementById("data-count"),
    announce: document.getElementById("announce"),
    cursor: document.getElementById("cursor-position"),
    lines: document.getElementById("metric-lines"),
    statements: document.getElementById("metric-statements"),
    decls: document.getElementById("metric-decls")
  };

  function make(tag, className, text) {
    const node = document.createElement(tag);
    if (className) node.className = className;
    if (text !== undefined) node.textContent = text;
    return node;
  }

  function flattenObjects(objects, depth, rows) {
    (objects || []).forEach((object) => {
      rows.push({ object, depth });
      flattenObjects(object.children, depth + 1, rows);
    });
    return rows;
  }

  function displayValue(value) {
    if (value === null || value === undefined) return "";
    if (typeof value === "string" || typeof value === "number" || typeof value === "boolean") return String(value);
    if (Array.isArray(value)) return value.map(displayValue).filter(Boolean).join(" · ");
    return "";
  }

  function statementDetails(object) {
    const details = [];
    Object.entries(object.values || {}).forEach(([key, value]) => {
      if (!value || typeof value !== "object") return;
      const text = displayValue(value.value);
      if (text) details.push({ label: value.label || key, value: text, kind: "value" });
    });
    const condition = object.extras && object.extras.ifCondition && object.extras.ifCondition.conditions;
    if (condition && condition[0]) {
      const item = condition[0];
      details.push({ label: "condition", value: `${item.leftOperand} ${item.comparisonOperator} ${item.rightOperand}`, kind: "condition" });
    }
    const perform = object.extras && object.extras.performCall;
    if (perform) {
      const using = (perform.using || []).map((item) => item.value).join(", ");
      const changing = (perform.changing || []).map((item) => item.value).join(", ");
      if (using) details.push({ label: "using", value: using, kind: "trace" });
      if (changing) details.push({ label: "changing", value: changing, kind: "trace" });
    }
    if (object.comment) details.push({ label: "comment", value: object.comment, kind: "comment" });
    return details;
  }

  function addCard(row) {
    const object = row.object;
    const card = make("article", "result-card");
    card.dataset.depth = String(row.depth);
    card.dataset.sourceLine = String(object.lineStart || 1);
    card.tabIndex = 0;
    card.setAttribute("aria-label", `${object.objectType || "Statement"}, line ${object.lineStart || "?"}`);

    const header = make("div", "result-card-header");
    const title = make("div", "result-card-title");
    title.append(make("span", "result-card-kind", object.objectType || "STATEMENT"));
    if (row.depth) title.append(make("span", "result-card-depth", `depth ${row.depth}`));
    header.append(title);
    const meta = make("span", "result-card-meta", `L${object.lineStart || "–"}`);
    header.append(meta);
    card.append(header);

    const raw = make("code", "result-card-raw", object.raw || "");
    card.append(raw);
    const details = statementDetails(object);
    if (details.length) {
      const body = make("div", "result-card-body");
      details.forEach((detail) => {
        const rowNode = make("div", `detail-row detail-row-${detail.kind}`);
        rowNode.dataset.depth = String(row.depth);
        rowNode.append(make("span", "detail-label", detail.label));
        rowNode.append(make("span", "detail-value", detail.value));
        body.append(rowNode);
      });
      card.append(body);
    }
    const focus = () => focusSourceLine(Number(object.lineStart || 1));
    card.addEventListener("click", focus);
    card.addEventListener("keydown", (event) => {
      if (event.key === "Enter" || event.key === " ") {
        event.preventDefault();
        focus();
      }
    });
    return card;
  }

  function renderResults(objects) {
    const rows = flattenObjects(objects, 0, []);
    refs.resultList.replaceChildren(...rows.map(addCard));
    refs.resultEmpty.hidden = rows.length > 0;
    refs.resultCount.textContent = `${rows.length} object${rows.length === 1 ? "" : "s"}`;
  }

  function renderDeclarations(decls) {
    const rows = (decls || []).map((decl) => {
      const tr = make("tr");
      tr.tabIndex = 0;
      tr.dataset.sourceLine = String(decl.lineStart || 1);
      const description = decl.comment || "—";
      [decl.name || "—", decl.scopeLabel || "—", `L${decl.lineStart || "–"}`, description].forEach((value, index) => {
        const cell = make("td", index === 0 ? "decl-name" : "", value);
        tr.append(cell);
      });
      const focus = () => focusSourceLine(Number(decl.lineStart || 1));
      tr.addEventListener("click", focus);
      tr.addEventListener("keydown", (event) => {
        if (event.key === "Enter" || event.key === " ") {
          event.preventDefault();
          focus();
        }
      });
      return tr;
    });
    refs.declList.replaceChildren(...rows);
    refs.declEmpty.hidden = rows.length > 0;
    refs.dataCount.textContent = String(rows.length);
  }

  function renderDiagnostics(diagnostics) {
    refs.diagnostics.replaceChildren();
    if (!diagnostics.length) {
      refs.diagnostics.hidden = true;
      return;
    }
    diagnostics.forEach((diagnostic) => {
      const item = make("div", `diagnostic diagnostic-${diagnostic.severity || "warning"}`);
      item.append(make("strong", "diagnostic-code", diagnostic.code || "NOTICE"));
      item.append(make("span", "diagnostic-message", `${diagnostic.message} · line ${diagnostic.lineStart || "?"}`));
      refs.diagnostics.append(item);
    });
    refs.diagnostics.hidden = false;
  }

  function renderGutter() {
    const count = Math.max(1, refs.source.value.split(/\r?\n/).length);
    refs.gutter.replaceChildren(...Array.from({ length: count }, (_, index) => make("span", "gutter-line", String(index + 1))));
    refs.lines.textContent = String(count);
  }

  function updateCursor() {
    const before = refs.source.value.slice(0, refs.source.selectionStart || 0).split(/\r?\n/);
    refs.cursor.textContent = `Ln ${before.length} · Col ${(before.at(-1) || "").length + 1}`;
  }

  function focusSourceLine(line) {
    const lines = refs.source.value.split(/\r?\n/);
    const safeLine = Math.max(1, Math.min(line, lines.length));
    const start = lines.slice(0, safeLine - 1).reduce((total, item) => total + item.length + 1, 0);
    refs.source.focus();
    refs.source.setSelectionRange(start, start + lines[safeLine - 1].length);
    const lineHeight = parseFloat(getComputedStyle(refs.source).lineHeight) || 22;
    refs.source.scrollTop = Math.max(0, (safeLine - 2) * lineHeight);
    document.querySelectorAll("[data-source-line]").forEach((node) => node.classList.toggle("is-focused", Number(node.dataset.sourceLine) === safeLine));
    updateCursor();
  }

  function render() {
    if (!window.AbapParser || typeof window.AbapParser.parseAbapTextDetailed !== "function") {
      refs.state.textContent = "parser unavailable";
      refs.sourceStatus.textContent = "Bundled parser could not be loaded.";
      return;
    }
    const fileName = refs.file.value.trim() || "field-console.abap";
    const configs = typeof window.AbapParser.getConfigs === "function" ? window.AbapParser.getConfigs() : undefined;
    try {
      const result = window.AbapParser.parseAbapTextDetailed(refs.source.value, configs, fileName);
      const flat = flattenObjects(result.objects, 0, []);
      refs.statements.textContent = String(flat.length);
      refs.decls.textContent = String(result.decls.length);
      refs.state.textContent = result.diagnostics.length ? `${result.diagnostics.length} notice${result.diagnostics.length === 1 ? "" : "s"}` : "parsed locally";
      refs.sourceStatus.textContent = `${fileName} · ${flat.length} parsed objects · ${result.diagnostics.length ? "review notices" : "no diagnostics"}`;
      renderGutter();
      renderResults(result.objects);
      renderDeclarations(result.decls);
      renderDiagnostics(result.diagnostics);
      refs.announce.textContent = `Rendered ${flat.length} objects and ${result.decls.length} declarations.`;
    } catch (error) {
      refs.state.textContent = "parse error";
      refs.sourceStatus.textContent = error && error.message ? error.message : "Unable to parse source.";
      refs.announce.textContent = "Parser error.";
    }
  }

  function setPanel(panelId, focusButton) {
    document.querySelectorAll(".workspace-tab").forEach((button) => {
      const selected = button.dataset.panel === panelId;
      button.classList.toggle("is-active", selected);
      button.setAttribute("aria-selected", String(selected));
      button.tabIndex = selected ? 0 : -1;
      if (selected && focusButton) button.focus();
    });
    document.querySelectorAll("[role=tabpanel]").forEach((panel) => { panel.hidden = panel.id !== panelId; });
  }

  function bindTabs() {
    const tabs = Array.from(document.querySelectorAll(".workspace-tab"));
    tabs.forEach((tab, index) => {
      tab.addEventListener("click", () => setPanel(tab.dataset.panel, false));
      tab.addEventListener("keydown", (event) => {
        if (!["ArrowLeft", "ArrowRight", "Home", "End"].includes(event.key)) return;
        event.preventDefault();
        const target = event.key === "Home" ? 0 : event.key === "End" ? tabs.length - 1 : (index + (event.key === "ArrowRight" ? 1 : -1) + tabs.length) % tabs.length;
        setPanel(tabs[target].dataset.panel, true);
      });
    });
  }

  refs.source.value = SAMPLE;
  refs.source.addEventListener("input", () => { renderGutter(); updateCursor(); refs.sourceStatus.textContent = "Unsaved source · render to refresh parsed result"; });
  refs.source.addEventListener("scroll", () => { refs.gutter.scrollTop = refs.source.scrollTop; });
  refs.source.addEventListener("keyup", updateCursor);
  refs.source.addEventListener("click", updateCursor);
  refs.render.addEventListener("click", render);
  refs.reset.addEventListener("click", () => { refs.source.value = SAMPLE; render(); focusSourceLine(1); });
  refs.file.addEventListener("change", render);
  refs.source.addEventListener("keydown", (event) => {
    if ((event.ctrlKey || event.metaKey) && event.key === "Enter") {
      event.preventDefault();
      render();
    }
  });
  bindTabs();
  setPanel("template-panel", false);
  renderGutter();
  render();
  updateCursor();
})();
