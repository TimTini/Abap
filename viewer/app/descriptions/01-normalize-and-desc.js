"use strict";
(function registerDescriptionsService(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before descriptions loads.");
  }
  const state = runtime.state;
  const els = runtime.els;
  const constants = runtime.constants || {};
  const { DECL_TYPE_OPTIONS, DEFAULT_SETTINGS } = constants;
  const normalizeId = runtime.requireServiceMethod("runtimeState", "normalizeId");
  const getValueEntries = runtime.requireServiceMethod("runtimeState", "getValueEntries");
  const saveDescOverrides = runtime.requireServiceMethod("runtimeState", "saveDescOverrides");
  const loadSettings = runtime.requireServiceMethod("runtimeState", "loadSettings");
  const saveSettings = runtime.requireServiceMethod("runtimeState", "saveSettings");
  const walkObjects = runtime.requireServiceMethod("output", "walkObjects");
  const selectCodeLines = runtime.requireServiceMethod("output", "selectCodeLines");
  const refreshInputGutterTargets = runtime.requireServiceMethod("output", "refreshInputGutterTargets");
  const closeJsonModal = runtime.requireServiceMethod("output", "closeJsonModal");
  const stringifyDecl = runtime.requireServiceMethod("output", "stringifyDecl");
  const getDeclTechName = runtime.requireServiceMethod("output", "getDeclTechName");
  const stripAngleBrackets = runtime.requireServiceMethod("output", "stripAngleBrackets");
  const stripDeclCategoryPrefix = runtime.requireServiceMethod("output", "stripDeclCategoryPrefix");
  const isStructFieldDecl = runtime.requireServiceMethod("output", "isStructFieldDecl");
  const buildDeclTitle = runtime.requireServiceMethod("output", "buildDeclTitle");
  const el = runtime.requireServiceMethod("output", "el");
  const createPerformSourcePicker = runtime.requireServiceMethod("performSources", "createPerformSourcePicker");
  const projectPerformTraceField = runtime.requireServiceMethod("performSources", "projectPerformTraceField");
  const refreshRightPanelAfterStateChange = runtime.requireServiceMethod("uiNavigation", "refreshRightPanelAfterStateChange");
  const jumpInputToCodeRange = runtime.requireServiceMethod("uiNavigation", "jumpInputToCodeRange");
  const findDeclSegmentIndex = runtime.requireServiceMethod("uiNavigation", "findDeclSegmentIndex");
  const start = runtime.requireServiceMethod("bootstrap", "start");
function collectConditionDeclsFromClauses(clauses, addDecl) {
    const list = Array.isArray(clauses) ? clauses : [];
    for (const clause of list) {
      if (!clause || typeof clause !== "object") {
        continue;
      }
      addDecl(clause.leftOperandDecl);
      addDecl(clause.rightOperandDecl);
      addDecl(clause.lowerOperandDecl);
      addDecl(clause.upperOperandDecl);
    }
  }

  function getDeclCodeDesc(decl) {
    const source = getSourceDeclDesc(decl);
    if (source) {
      return source;
    }
    return getBaseDeclDesc(decl);
  }

  function renderDeclDescCellLines({ structText, itemText }) {
    const wrap = document.createElement("div");
    const structLine = document.createElement("div");
    const structLabel = document.createElement("span");
    structLabel.className = "muted";
    structLabel.textContent = "Struct: ";
    structLine.appendChild(structLabel);
    structLine.appendChild(document.createTextNode(structText || ""));
    wrap.appendChild(structLine);

    const itemLine = document.createElement("div");
    const itemLabel = document.createElement("span");
    itemLabel.className = "muted";
    itemLabel.textContent = "Item: ";
    itemLine.appendChild(itemLabel);
    itemLine.appendChild(document.createTextNode(itemText || ""));
    wrap.appendChild(itemLine);

    return wrap;
  }

  const DATA_CATALOG_EXCLUDED_OBJECT_TYPES = new Set(["SYSTEM", "CONDITION", "PATH_DECL"]);
  const DATA_CATALOG_EXCLUDED_SCOPE_TYPES = new Set(["SYSTEM", "PATH"]);

  function isDataCatalogSourceDecl(decl) {
    if (!decl || typeof decl !== "object" || !decl.name || !decl.scopeLabel) {
      return false;
    }
    const objectType = String(decl.objectType || "").trim().toUpperCase();
    const scopeType = String(decl.scopeType || "").trim().toUpperCase();
    return !DATA_CATALOG_EXCLUDED_OBJECT_TYPES.has(objectType)
      && !DATA_CATALOG_EXCLUDED_SCOPE_TYPES.has(scopeType);
  }

  function getDataCatalogSourceDecls() {
    const sourceDecls = state.data && Array.isArray(state.data.decls) ? state.data.decls : [];
    const rows = [];
    const seen = new Set();
    for (const decl of sourceDecls) {
      if (!isDataCatalogSourceDecl(decl)) {
        continue;
      }
      const key = getDeclOverrideStorageKey(decl) || stringifyDecl(decl);
      if (!key || seen.has(key)) {
        continue;
      }
      seen.add(key);
      rows.push(decl);
    }
    return rows;
  }

  function getDataCatalogFilterType(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }
    const objectType = String(decl.objectType || "").trim().toUpperCase();
    if (objectType === "STRUCT_FIELD") {
      return String(decl.structObjectType || objectType).trim().toUpperCase();
    }
    return objectType;
  }

  function getDataCatalogPerformParamUpper(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }
    const objectType = String(decl.objectType || "").trim().toUpperCase();
    const isField = objectType === "STRUCT_FIELD";
    if (!["FORM_PARAM", "METHOD_PARAM", "FUNCTION_PARAM"].includes(isField ? decl.structObjectType : objectType)) return "";
    if (!isField) {
      return String(decl.name || "").trim().toUpperCase();
    }
    return String(decl.structName || "").trim().toUpperCase();
  }

  function dedupeDataCatalogDecls(decls) {
    const output = [];
    const seen = new Set();
    for (const decl of Array.isArray(decls) ? decls : []) {
      if (!decl || typeof decl !== "object") {
        continue;
      }
      const key = [
        String(decl.scopeLabel || "").trim().toUpperCase(),
        String(decl.objectType || "").trim().toUpperCase(),
        String(decl.name || "").trim().toUpperCase(),
        String(decl.fieldPath || "").trim().toUpperCase()
      ].join("|");
      if (!key || seen.has(key)) {
        continue;
      }
      seen.add(key);
      output.push(decl);
    }
    return output;
  }

  function selectDataCatalogRootDecl(traceDecls) {
    const list = Array.isArray(traceDecls) ? traceDecls : [];
    for (let index = list.length - 1; index >= 0; index -= 1) {
      const candidate = list[index];
      if (candidate && !getDataCatalogPerformParamUpper(candidate)) {
        return candidate;
      }
    }
    return null;
  }

  function buildDataCatalogTraceModel(decl) {
    const named = getNamedCallTrace(decl);
    if (named) {
      if (named.selected) {
        return {
          editDecl: named.editDecl,
          traceText: named.root ? [decl, ...named.roots].map(item => item.name).join(" ← ") : "No root binding"
        };
      }
      const labels = named.roots.map(root => root.name);
      if (decl.originIncomplete && labels.length) labels.push("unresolved");
      return {
        editDecl: named.editDecl,
        traceText: labels.length ? `${decl.name} ← ${labels.join(" / ")}` : "No root binding"
      };
    }
    const localParamUpper = getDataCatalogPerformParamUpper(decl);
    const scopeType = String(decl && decl.scopeType || "").trim().toUpperCase();
    const scopeName = String(decl && decl.scopeName || "").trim();
    if (!localParamUpper || scopeType !== "FORM" || !scopeName) {
      return {
        editDecl: decl,
        traceText: ""
      };
    }

    const registry = state.performSourceRegistry;
    const formNameUpper = scopeName.toUpperCase();
    const selectedCandidate = registry && typeof registry.getSelectedCandidate === "function"
      ? registry.getSelectedCandidate(formNameUpper)
      : null;
    const bindingContext = selectedCandidate && selectedCandidate.bindingContext
      && typeof selectedCandidate.bindingContext === "object"
      ? selectedCandidate.bindingContext
      : null;
    const byParamUpper = bindingContext && bindingContext.byParamUpper
      && typeof bindingContext.byParamUpper.get === "function"
      ? bindingContext.byParamUpper
      : null;
    const bindings = byParamUpper && byParamUpper.get(localParamUpper) || [];
    const traceDecls = dedupeDataCatalogDecls(isStructFieldDecl(decl)
      ? bindings.map((base) => projectPerformTraceField(base, decl))
      : bindings);
    const rootDecl = selectDataCatalogRootDecl(traceDecls);
    if (!rootDecl) {
      return {
        editDecl: cloneDeclWithPerformChainOverride(decl, bindingContext, decl),
        traceText: "No root binding"
      };
    }

    const editDecl = typeof cloneDeclWithPerformChainOverride === "function"
      ? cloneDeclWithPerformChainOverride(rootDecl, bindingContext, decl)
      : rootDecl;
    const displayDecls = dedupeDataCatalogDecls([decl, ...traceDecls]);
    const traceText = displayDecls
      .map((traceDecl) => String(getDeclTechName(traceDecl) || traceDecl.name || "").trim())
      .filter(Boolean)
      .join(" ← ");
    return {
      editDecl,
      traceText
    };
  }

  function getNamedCallTrace(decl) {
    const kind = decl?.objectType === "STRUCT_FIELD" ? decl.structObjectType : decl?.objectType;
    if (kind !== "METHOD_PARAM" && kind !== "FUNCTION_PARAM") return null;
    const key = (decl.scopeLabel || "").toUpperCase().replace(/^METHODSIG:/, "METHOD:");
    const registry = state.performSourceRegistry;
    if (registry?.procedureDefinitionsByKey?.has(key)) {
      const binding = registry.getSelectedCandidate(key)?.bindingContext;
      const chain = binding?.byParamUpper.get(getDataCatalogPerformParamUpper(decl)) || [];
      const projected = dedupeDataCatalogDecls(isStructFieldDecl(decl)
        ? chain.map(base => projectPerformTraceField(base, decl))
        : chain);
      const roots = projected.map(base => cloneDeclWithPerformChainOverride(base, binding, decl));
      const root = selectDataCatalogRootDecl(roots);
      return { selected: true, roots, root, editDecl: root || cloneDeclWithPerformChainOverride(decl, binding, decl) };
    }
    const roots = Array.isArray(decl.originDecls) ? decl.originDecls : [];
    const root = roots.length === 1 && !decl.originIncomplete ? roots[0] : null;
    return { roots, root, editDecl: root || decl };
  }

  function buildDataCatalogDescriptionModel(decl, settings) {
    const isStructField = isStructFieldDecl(decl);
    if (!isStructField) {
      const codeDescRaw = String(getDeclCodeDesc(decl) || "");
      const userEntry = getDeclOverrideEntry(decl);
      const userDescRaw = userEntry.text ? String(userEntry.text) : "";
      const codeDesc = settings.normalizeDeclDesc ? normalizeDeclDescText(decl, codeDescRaw) : codeDescRaw;
      const userDesc = (!settings.normalizeDeclDesc || userEntry.noNormalize)
        ? userDescRaw
        : normalizeDeclDescText(decl, userDescRaw);
      return {
        isStructField: false,
        codeDesc,
        userDesc,
        effectiveDesc: String(getEffectiveDeclDesc(decl) || ""),
        missing: !codeDescRaw.trim() && !userDescRaw.trim(),
        searchParts: [codeDescRaw, userDescRaw, codeDesc, userDesc]
      };
    }

    const structDecl = buildStructDeclFromFieldDecl(decl);
    const structCodeRaw = structDecl ? String(getDeclCodeDesc(structDecl) || "") : "";
    const structUserRaw = structDecl ? String(getDeclOverrideDesc(structDecl) || "") : "";
    const itemCodeRaw = String(getDeclCodeDesc(decl) || "");
    const itemEntry = getDeclOverrideEntry(decl);
    const itemUserRaw = itemEntry.text ? String(itemEntry.text) : "";
    const structCode = structDecl && settings.normalizeDeclDesc
      ? normalizeDeclDescText(structDecl, structCodeRaw)
      : structCodeRaw;
    const structUser = structDecl && settings.normalizeDeclDesc
      ? normalizeDeclDescText(structDecl, structUserRaw)
      : structUserRaw;
    const itemCode = settings.normalizeDeclDesc ? normalizeDeclDescText(decl, itemCodeRaw) : itemCodeRaw;
    const itemUser = (!settings.normalizeDeclDesc || itemEntry.noNormalize)
      ? itemUserRaw
      : normalizeDeclDescText(decl, itemUserRaw);
    return {
      isStructField: true,
      codeDesc: { structText: structCode, itemText: itemCode },
      userDesc: { structText: structUser, itemText: itemUser },
      effectiveDesc: String(getEffectiveDeclDesc(decl) || ""),
      missing: (!structCodeRaw.trim() && !structUserRaw.trim()) || (!itemCodeRaw.trim() && !itemUserRaw.trim()),
      searchParts: [
        structCodeRaw,
        structUserRaw,
        itemCodeRaw,
        itemUserRaw,
        structCode,
        structUser,
        itemCode,
        itemUser
      ]
    };
  }

  function getDataCatalogJumpLine(decl) {
    if (!decl || typeof decl !== "object") {
      return 0;
    }
    const objectType = String(decl.objectType || "").trim().toUpperCase();
    if (objectType === "STRUCT_FIELD") {
      if (decl.sourceUnknown === true || (decl.syntheticUse === true && !Number(decl.structLineStart))) {
        return 0;
      }
      if (decl.synthetic === true && Number(decl.structLineStart) > 0) {
        return Number(decl.structLineStart);
      }
    }
    return Number(decl.lineStart) > 0 ? Number(decl.lineStart) : 0;
  }

  function getDataCatalogJumpEndLine(decl, jumpLine) {
    if (!decl || typeof decl !== "object" || !jumpLine) {
      return jumpLine;
    }
    if (String(decl.objectType || "").trim().toUpperCase() === "STRUCT_FIELD"
      && decl.synthetic === true
      && Number(decl.structLineStart) > 0) {
      return Number(decl.structLineStart);
    }
    return decl.block && Number(decl.block.lineEnd) > 0 ? Number(decl.block.lineEnd) : jumpLine;
  }

  function buildDataCatalogRowModel(decl, settings) {
    const traceModel = buildDataCatalogTraceModel(decl);
    const descriptionModel = buildDataCatalogDescriptionModel(traceModel.editDecl, settings);
    const techName = String(getDeclTechName(decl) || decl.name || "").trim();
    const objectType = String(decl.objectType || "").trim().toUpperCase();
    const scopeLabel = String(decl.scopeLabel || "").trim();
    const traceText = traceModel.traceText || (getDataCatalogPerformParamUpper(decl) ? "No root binding" : "");
    const jumpLine = getDataCatalogJumpLine(traceModel.editDecl);
    return {
      decl,
      editDecl: traceModel.editDecl,
      selectedCandidate: traceModel.selectedCandidate,
      objectType,
      filterType: getDataCatalogFilterType(decl),
      scopeLabel,
      scopeType: String(decl.scopeType || "").trim().toUpperCase(),
      scopeName: String(decl.scopeName || "").trim(),
      techName,
      traceText,
      jumpLine,
      jumpEndLine: getDataCatalogJumpEndLine(traceModel.editDecl, jumpLine),
      descriptionModel,
      searchText: [
        objectType,
        scopeLabel,
        techName,
        traceText,
        descriptionModel.effectiveDesc,
        ...descriptionModel.searchParts
      ].filter(Boolean).join("\n").toLowerCase()
    };
  }

  function getDataCatalogGroupLabel(group) {
    const scopeType = String(group && group.scopeType || "").trim().toUpperCase();
    const scopeName = String(group && group.scopeName || "").trim();
    const scopeLabel = String(group && group.scopeLabel || "").trim();
    if (scopeType === "GLOBAL" || scopeLabel.toUpperCase() === "GLOBAL") {
      return "Global";
    }
    if (scopeType === "FORM") {
      return `Subroutine / FORM: ${scopeName || scopeLabel.replace(/^FORM:/i, "")}`;
    }
    if (scopeType === "METHOD" || scopeType === "METHODSIG") {
      return `Method: ${scopeName || scopeLabel}`;
    }
    if (scopeType === "CLASS") {
      return `Class: ${scopeName || scopeLabel}`;
    }
    return scopeLabel || "Other scope";
  }

  function createDataCatalogPerformSourceControl(group) {
    if (!group || !["FORM", "METHODSIG", "METHOD", "FUNCTION"].includes(group.scopeType) || !group.scopeName) {
      return null;
    }
    const formNameUpper = group.scopeType === "FORM" ? group.scopeName.toUpperCase()
      : group.scopeLabel.toUpperCase().replace(/^METHODSIG:/, "METHOD:");
    const picker = createPerformSourcePicker(formNameUpper, {
      formName: group.scopeName,
      nativeSelectClassName: "data-perform-source-select",
      selectionOptions: { originTab: "descriptions" }
    });
    if (!picker) {
      return null;
    }
    const control = el("div", { className: "data-decl-group-controls" });
    const callType = group.scopeType === "FORM" ? "PERFORM" : group.scopeType === "FUNCTION" ? "CALL FUNCTION" : "CALL METHOD";
    control.appendChild(el("span", { className: "muted", text: callType + " source" }));
    control.appendChild(picker);
    return control;
  }

  function renderDeclDescPanelUi() {
    if (!els.declDescPanel) {
      return;
    }

    const settings = state.settings || loadSettings();
    state.settings = settings;

    const decls = getDataCatalogSourceDecls();
    const types = new Set((state.settings && Array.isArray(state.settings.declFilterTypes))
      ? state.settings.declFilterTypes
      : DEFAULT_SETTINGS.declFilterTypes);

    const query = els.declDescSearch ? String(els.declDescSearch.value || "").trim().toLowerCase() : "";
    const missingOnly = Boolean(els.declDescMissingOnly && els.declDescMissingOnly.checked);

    const rows = [];
    const allRows = [];
    let missingRows = 0;

    for (const decl of decls) {
      const row = buildDataCatalogRowModel(decl, settings);
      allRows.push(row);
      if (row.descriptionModel.missing) {
        missingRows += 1;
      }
      if (DECL_TYPE_OPTIONS.includes(row.filterType) && !types.has(row.filterType)) {
        continue;
      }
      if (missingOnly && !row.descriptionModel.missing) {
        continue;
      }
      if (query && !row.searchText.includes(query)) {
        continue;
      }
      rows.push(row);
    }

    rows.sort((a, b) => {
      const leftLine = Number(a.decl && a.decl.lineStart) > 0 ? Number(a.decl.lineStart) : Number.MAX_SAFE_INTEGER;
      const rightLine = Number(b.decl && b.decl.lineStart) > 0 ? Number(b.decl.lineStart) : Number.MAX_SAFE_INTEGER;
      const leftSegment = Number.isFinite(Number(a.decl && a.decl.segmentIndex)) ? Number(a.decl.segmentIndex) : 0;
      const rightSegment = Number.isFinite(Number(b.decl && b.decl.segmentIndex)) ? Number(b.decl.segmentIndex) : 0;
      return (leftLine - rightLine)
        || (leftSegment - rightSegment)
        || String(a.techName || "").localeCompare(String(b.techName || ""));
    });

    if (els.declDescSummary) {
      const shown = rows.length;
      els.declDescSummary.textContent = `Showing ${shown} of ${allRows.length} declarations • Missing: ${missingRows}`;
    }

    if (!els.declDescTable) {
      refreshInputGutterTargets();
      return;
    }

    if (!state.data || !Array.isArray(state.data.objects)) {
      els.declDescTable.replaceChildren(el("div", { className: "muted", text: "No data loaded. Click Render first." }));
      refreshInputGutterTargets();
      return;
    }

    const groupsByScope = new Map();
    for (const row of rows) {
      if (!groupsByScope.has(row.scopeLabel)) {
        groupsByScope.set(row.scopeLabel, {
          scopeLabel: row.scopeLabel,
          scopeType: row.scopeType,
          scopeName: row.scopeName,
          rows: [],
          firstLine: Number(row.decl && row.decl.lineStart) || Number.MAX_SAFE_INTEGER
        });
      }
      groupsByScope.get(row.scopeLabel).rows.push(row);
    }
    const groups = Array.from(groupsByScope.values()).sort((left, right) => {
      const leftGlobal = left.scopeType === "GLOBAL" || left.scopeLabel.toUpperCase() === "GLOBAL";
      const rightGlobal = right.scopeType === "GLOBAL" || right.scopeLabel.toUpperCase() === "GLOBAL";
      if (leftGlobal !== rightGlobal) {
        return leftGlobal ? -1 : 1;
      }
      return (left.firstLine - right.firstLine) || left.scopeLabel.localeCompare(right.scopeLabel);
    });

    const groupContainer = el("div", { className: "data-decl-groups" });
    for (const group of groups) {
      const details = document.createElement("details");
      details.className = "data-decl-group";
      details.open = true;
      details.setAttribute("data-scope-label", group.scopeLabel);
      const summary = document.createElement("summary");
      summary.appendChild(el("span", { className: "data-decl-group-title", text: getDataCatalogGroupLabel(group) }));
      summary.appendChild(el("span", { className: "data-decl-group-meta", text: `${group.rows.length} declarations` }));
      details.appendChild(summary);
      const sourceControl = createDataCatalogPerformSourceControl(group);
      if (sourceControl) {
        details.appendChild(sourceControl);
      }

      const tableWrap = el("div", { className: "data-decl-table-wrap" });
      const table = document.createElement("table");
      const thead = document.createElement("thead");
      const headRow = document.createElement("tr");
      for (const title of [
        "Type",
        "Technical ID",
        "Trace → Root",
        "Code description",
        "User description",
        "Effective description",
        "Edit"
      ]) {
        headRow.appendChild(el("th", { text: title }));
      }
      thead.appendChild(headRow);
      table.appendChild(thead);
      const tbody = document.createElement("tbody");

      for (const row of group.rows) {
        const tr = document.createElement("tr");
        const declKey = getDeclOverrideStorageKey(row.editDecl);
        const sourceDeclKey = getDeclOverrideStorageKey(row.decl);
        if (declKey) {
          tr.setAttribute("data-decl-key", declKey);
          if (declKey === state.selectedDeclKey) {
            tr.classList.add("desc-selected");
          }
        }
        if (sourceDeclKey) {
          tr.setAttribute("data-source-decl-key", sourceDeclKey);
        }
        tr.setAttribute("data-decl-name", row.techName);
        if (row.jumpLine > 0) {
          tr.setAttribute("data-line-start", String(row.jumpLine));
        }

        const typeCell = document.createElement("td");
        typeCell.textContent = row.objectType || "";
        tr.appendChild(typeCell);

        const idCell = document.createElement("td");
        const idWrap = document.createElement("div");
        const idLine = document.createElement("div");
        idLine.textContent = row.techName || "";
        const title = buildDeclTitle(row.editDecl);
        if (title && (!row.jumpLine || !state.parsedAbapSource)) {
          idLine.title = title;
        }
        if (row.jumpLine > 0) {
          if (state.parsedAbapSource) {
            idLine.classList.add("decl-preview-term");
            idLine.classList.toggle("is-edited", hasDeclDescriptionOverride(row.editDecl));
          }
          idLine.style.cursor = "pointer";
          idLine.tabIndex = 0;
          const showPreview = () => {
            runtime.services.uiNavigation.showDeclarationPreview(
              idLine.getBoundingClientRect(), row.editDecl, row.traceText.includes("←") ? row.traceText : row.techName, row.decl
            );
          };
          const scheduleHidePreview = () => runtime.services.uiNavigation.scheduleHideDeclarationPreview();
          idLine.addEventListener("mouseenter", showPreview);
          idLine.addEventListener("focus", showPreview);
          idLine.addEventListener("mouseleave", scheduleHidePreview);
          idLine.addEventListener("blur", (event) => {
            if (!document.getElementById("declarationPreview").contains(event.relatedTarget)) {
              runtime.services.uiNavigation.hideDeclarationPreview();
            }
          });
          idLine.setAttribute("aria-describedby", "declarationPreview");
          idLine.addEventListener("keydown", ev => {
            if (ev.key === "Enter") idLine.click();
          });
          idLine.addEventListener("click", (ev) => {
            ev.stopPropagation();
            const segmentIndex = Number.isFinite(Number(row.editDecl.segmentIndex))
              ? Math.max(0, Math.floor(Number(row.editDecl.segmentIndex)))
              : (typeof findDeclSegmentIndex === "function"
                ? findDeclSegmentIndex(row.editDecl)
                : null);
            if (typeof jumpInputToCodeRange === "function") {
              jumpInputToCodeRange(
                row.jumpLine,
                row.jumpEndLine,
                segmentIndex,
                row.editDecl.synthetic ? row.editDecl.structSourceRange : row.editDecl.sourceRange
              );
            } else {
              selectCodeLines(row.jumpLine, row.jumpEndLine);
            }
          });
        }
        idWrap.appendChild(idLine);
        if (row.descriptionModel.missing) {
          idWrap.appendChild(el("span", { className: "pill", text: "missing" }));
        }
        idCell.appendChild(idWrap);
        tr.appendChild(idCell);

        const traceCell = document.createElement("td");
        traceCell.setAttribute("data-column", "trace");
        traceCell.appendChild(el("span", {
          className: "data-trace-chain",
          text: row.traceText || "—"
        }));
        tr.appendChild(traceCell);

        const codeCell = document.createElement("td");
        codeCell.setAttribute("data-column", "code-description");
        if (row.descriptionModel.isStructField) {
          codeCell.appendChild(renderDeclDescCellLines(row.descriptionModel.codeDesc));
        } else {
          codeCell.textContent = row.descriptionModel.codeDesc || "";
        }
        tr.appendChild(codeCell);

        const userCell = document.createElement("td");
        userCell.setAttribute("data-column", "user-description");
        if (row.descriptionModel.isStructField) {
          userCell.appendChild(renderDeclDescCellLines(row.descriptionModel.userDesc));
        } else {
          userCell.textContent = row.descriptionModel.userDesc || "";
        }
        tr.appendChild(userCell);

        const effectiveCell = document.createElement("td");
        effectiveCell.setAttribute("data-column", "effective-description");
        effectiveCell.textContent = row.descriptionModel.effectiveDesc || "";
        tr.appendChild(effectiveCell);

        const actionCell = document.createElement("td");
        const btn = el("button", {
          className: "icon-btn",
          text: "✎",
          attrs: {
            type: "button",
            title: "Edit description",
            "aria-label": "Edit description",
            "data-action": "edit-description"
          }
        });
        btn.addEventListener("click", (ev) => {
          ev.stopPropagation();
          editDeclDesc(row.editDecl, row.decl);
        });
        actionCell.appendChild(btn);
        tr.appendChild(actionCell);

        tbody.appendChild(tr);
        }
      table.appendChild(tbody);
      tableWrap.appendChild(table);
      details.appendChild(tableWrap);
      groupContainer.appendChild(details);
    }

    if (!groups.length) {
      groupContainer.appendChild(el("div", { className: "muted", text: "No declarations match the current filters." }));
    }
    els.declDescTable.replaceChildren(groupContainer);
    refreshInputGutterTargets();
  }

  function buildDataFilterPanelElement() {
    const panel = document.createElement("div");
    panel.className = "template-type-filter";
    const head = document.createElement("div");
    head.className = "template-type-filter-head";
    const title = document.createElement("span");
    title.className = "template-type-filter-title";
    title.textContent = "Declaration types";
    head.appendChild(title);
    const actions = document.createElement("div");
    actions.className = "template-type-filter-actions";
    const allBtn = document.createElement("button");
    allBtn.type = "button";
    allBtn.className = "secondary";
    allBtn.textContent = "All";
    actions.appendChild(allBtn);
    head.appendChild(actions);
    panel.appendChild(head);
    const options = document.createElement("div");
    options.className = "template-type-filter-options";
    panel.appendChild(options);
    const error = document.createElement("div");
    error.className = "template-error";
    error.setAttribute("role", "alert");
    error.setAttribute("aria-live", "polite");
    panel.appendChild(error);

    const settings = state.settings || loadSettings();
    const inputs = DECL_TYPE_OPTIONS.map((type) => {
      const label = document.createElement("label");
      label.className = "toggle";
      const input = document.createElement("input");
      input.type = "checkbox";
      input.value = type;
      input.checked = settings.declFilterTypes.includes(type);
      label.append(input, document.createTextNode(type));
      options.appendChild(label);
      return input;
    });
    const applyTypes = (types) => {
      const selected = types.length ? types : DEFAULT_SETTINGS.declFilterTypes.slice();
      const next = { ...(state.settings || settings), declFilterTypes: selected };
      if (!saveSettings(next)) {
        const persistedTypes = (state.settings || settings).declFilterTypes;
        for (const input of inputs) {
          input.checked = persistedTypes.includes(input.value);
        }
        error.textContent = "Could not save Data filter settings in browser storage.";
        return;
      }
      error.textContent = "";
      for (const input of inputs) {
        input.checked = selected.includes(input.value);
      }
      state.settings = next;
      renderDeclDescPanelUi();
    };
    options.addEventListener("change", () => {
      applyTypes(inputs.filter((input) => input.checked).map((input) => input.value));
    });
    allBtn.addEventListener("click", () => applyTypes(DECL_TYPE_OPTIONS.slice()));
    return panel;
  }

  function normalizeKeyToken(value) {
    return String(value || "").trim().toUpperCase();
  }

  function getDeclFallbackKey(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const name = normalizeKeyToken(decl.name);
    if (!name) {
      return "";
    }

    const objectType = normalizeKeyToken(decl.objectType);
    const file = String(decl.file || "").trim();
    const line = decl.lineStart ? String(decl.lineStart) : "";
    return `FALLBACK:${objectType}|${name}|${file}|${line}`;
  }

  function getDeclKey(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const scope = normalizeKeyToken(decl.scopeLabel);
    const name = normalizeKeyToken(decl.name);

    if (!scope || !name) {
      return "";
    }

    return `${scope}:${name}`;
  }

  function getLegacyDeclKey(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const type = normalizeKeyToken(decl.objectType);
    const name = normalizeKeyToken(decl.name);

    if (!type || !name) {
      return "";
    }

    return `${type}:NAME:${name}`;
  }

  function isPathDeclForOverrideKey(decl) {
    if (!decl || typeof decl !== "object") {
      return false;
    }
    return (
      normalizeKeyToken(decl.objectType) === "PATH_DECL"
      || normalizeKeyToken(decl.scopeType) === "PATH"
    );
  }

  function buildPathDeclOverrideKey(pathKey, declName) {
    const name = normalizeKeyToken(declName);
    if (!name) {
      return "";
    }
    const rawPath = String(pathKey || "").trim().replace(/^PATH:/i, "");
    if (!rawPath) {
      return "";
    }
    return `PATH:${normalizeSyntheticPathKey(rawPath)}:${name}`;
  }

  function getPathDeclOverrideLookupKeys(decl) {
    if (!isPathDeclForOverrideKey(decl)) {
      return [];
    }

    const canonicalKeys = [];
    const aliasKeys = [];
    const pushUnique = (list, value) => {
      const key = String(value || "").trim();
      if (!key || canonicalKeys.includes(key) || aliasKeys.includes(key)) {
        return;
      }
      list.push(key);
    };
    const pushClassified = (value) => {
      const key = String(value || "").trim();
      if (!key) {
        return;
      }
      if (/^PATH:OBJECTS\/OBJECT\[/i.test(key)) {
        pushUnique(aliasKeys, key);
      } else {
        pushUnique(canonicalKeys, key);
      }
    };

    pushClassified(decl.canonicalOverrideKey);
    if (decl.canonicalPathKey) {
      pushClassified(buildPathDeclOverrideKey(decl.canonicalPathKey, decl.name));
    }

    pushClassified(getDeclKey(decl));

    const explicitLookupKeys = Array.isArray(decl.overrideLookupKeys)
      ? decl.overrideLookupKeys
      : [];
    for (const key of explicitLookupKeys) {
      pushClassified(key);
    }

    const pathAliases = [];
    const canonicalScope = String(decl.scopeLabel || "").trim();
    const numericObjectPath = canonicalScope.match(/^PATH:OBJECT:(\d+)\/(.+)$/i);
    if (numericObjectPath) {
      pathAliases.push(`PATH:OBJECTS/OBJECT[${numericObjectPath[1]}]/${numericObjectPath[2]}`);
    }
    if (decl.legacyPathKey) {
      pathAliases.push(decl.legacyPathKey);
    }
    if (Array.isArray(decl.pathAliases)) {
      pathAliases.push(...decl.pathAliases);
    }
    for (const pathAlias of pathAliases) {
      pushClassified(buildPathDeclOverrideKey(pathAlias, decl.name));
    }

    return canonicalKeys.concat(aliasKeys);
  }

  function parseLegacyNameOverrideKey(key) {
    const match = String(key || "").trim().toUpperCase().match(/^([A-Z0-9_-]+):NAME:([A-Z0-9_<>-]+)$/);
    return match ? { objectType: match[1], name: match[2] } : null;
  }

  function isScopedDeclForOverride(decl) {
    if (!decl || typeof decl !== "object") {
      return false;
    }
    if (isPathDeclForOverrideKey(decl)) {
      return true;
    }
    const scopeType = normalizeKeyToken(decl.scopeType);
    const scopeLabel = normalizeKeyToken(decl.scopeLabel);
    return Boolean(scopeLabel)
      && scopeType !== "GLOBAL"
      && scopeLabel !== "GLOBAL"
      && scopeType !== "SYSTEM"
      && scopeLabel !== "SYSTEM";
  }

  function shouldUseLegacyDeclOverrideLookup(decl) {
    return !isScopedDeclForOverride(decl);
  }

  function findScopedDeclsForLegacyKey(decls, objectType, name) {
    const typeUpper = normalizeKeyToken(objectType);
    const nameUpper = normalizeKeyToken(name);
    const matches = (Array.isArray(decls) ? decls : []).filter((decl) => (
      decl
      && normalizeKeyToken(decl.objectType) === typeUpper
      && normalizeKeyToken(decl.name) === nameUpper
    ));
    return matches.length === 1 && isScopedDeclForOverride(matches[0]) && getDeclKey(matches[0])
      ? matches
      : [];
  }

  function applyMigratedOverrideEntry(overrides, key, entry) {
    if (!overrides || typeof overrides !== "object" || !key) {
      return false;
    }
    const normalized = normalizeDescOverrideEntry(entry);
    if (!normalized.text) {
      return false;
    }
    const existing = normalizeDescOverrideEntry(overrides[key]);
    if (existing.text.trim()) {
      return false;
    }
    overrides[key] = normalized.noNormalize
      ? { text: normalized.text, noNormalize: true }
      : normalized.text;
    return true;
  }

  function migrateLegacyNameOverrideBucket(decls, source, destination) {
    if (!source || typeof source !== "object") {
      return false;
    }
    let changed = false;
    for (const [key, entry] of Object.entries({ ...source })) {
      const parsed = parseLegacyNameOverrideKey(key);
      if (!parsed) {
        continue;
      }
      const matches = findScopedDeclsForLegacyKey(decls, parsed.objectType, parsed.name);
      if (matches.length !== 1) {
        // Preserve shared keys when the declaration set cannot identify one safe scoped target.
        continue;
      }
      applyMigratedOverrideEntry(destination, getDeclKey(matches[0]), entry);
      delete source[key];
      changed = true;
    }
    return changed;
  }

  function migrateScopedDescriptionOverrides(decls) {
    const destination = state.descOverrides && typeof state.descOverrides === "object"
      ? state.descOverrides
      : null;
    if (!destination) {
      return false;
    }
    const currentChanged = migrateLegacyNameOverrideBucket(decls, destination, destination);
    const legacyChanged = migrateLegacyNameOverrideBucket(decls, state.descOverridesLegacy, destination);
    return currentChanged || legacyChanged;
  }

  function resolvedCallRootKey(binding, formal) {
    const chain = binding?.byParamUpper?.get(getDataCatalogPerformParamUpper(formal));
    const base = selectDataCatalogRootDecl(chain);
    const root = base && isStructFieldDecl(formal) ? projectPerformTraceField(base, formal) : base;
    return getDeclKey(root);
  }

  function migrateSampleCallOverrides(overrides, registry) {
    const prefix = "PERFORM_CHAIN:";
    const keys = Object.keys(overrides || {}).filter(key => key.startsWith(prefix));
    if (!keys.length || !registry?.candidateByKey?.size) return false;

    const candidates = new Map();
    for (const candidate of registry.candidateByKey.values()) {
      const scope = candidate.sourceScope;
      candidates.set(scope, candidates.has(scope) ? null : candidate);
    }
    const formals = new Map();
    for (const decl of state.data?.decls || []) {
      const key = getPerformFormalParamKey(decl);
      if (key) formals.set(key, decl);
    }
    const groups = new Map();
    for (const oldKey of keys) {
      const separator = oldKey.lastIndexOf(":");
      const scope = oldKey.slice(prefix.length, separator);
      const current = registry.legacySampleScopes?.get(scope) || scope;
      const candidate = candidates.get(current);
      const formal = formals.get(oldKey.slice(separator + 1));
      if (!candidate || !formal) continue;
      const procedure = candidate.procedureKind === "FORM"
        ? "FORM:" + candidate.procedureKey : candidate.procedureKey;
      if (normalizeKeyToken(formal.scopeLabel).replace(/^METHODSIG:/, "METHOD:") !== procedure) continue;
      const target = resolvedCallRootKey(candidate.bindingContext, formal)
        || prefix + current + oldKey.slice(separator);
      if (target === oldKey) continue;
      if (!groups.has(target)) groups.set(target, []);
      groups.get(target).push(oldKey);
    }
    for (const [target, oldKeys] of groups) {
      const signature = key => JSON.stringify(normalizeDescOverrideEntry(overrides[key]));
      const first = signature(oldKeys[0]);
      if (!Object.hasOwn(overrides, target) && oldKeys.every(key => signature(key) === first)) {
        overrides[target] = overrides[oldKeys[0]];
      }
      for (const key of oldKeys) {
        if (!Object.hasOwn(overrides, target) || signature(key) !== signature(target)) {
          // Keep disagreements exportable without reapplying them after Clear.
          let archived = "LEGACY_" + key;
          while (Object.hasOwn(overrides, archived) && signature(archived) !== signature(key)) {
            archived += "_";
          }
          overrides[archived] = overrides[key];
        }
        delete overrides[key];
      }
    }
    return groups.size > 0;
  }

  function getDeclOverrideLookupKeys(decl) {
    const keys = [];
    const pushKey = (value) => {
      const key = String(value || "").trim();
      if (!key || keys.includes(key)) {
        return;
      }
      keys.push(key);
    };

    const traceKey = decl?.__abapPerformChainOverrideKey;
    if (traceKey && !traceKey.startsWith("PERFORM_CHAIN:") && traceKey !== getDeclKey(decl)) {
      return [traceKey];
    }
    pushKey(traceKey);

    if (isPathDeclForOverrideKey(decl)) {
      for (const key of getPathDeclOverrideLookupKeys(decl)) {
        pushKey(key);
      }
    } else {
      pushKey(getDeclKey(decl));
    }
    if (shouldUseLegacyDeclOverrideLookup(decl)) {
      pushKey(getLegacyDeclKey(decl));
    }
    pushKey(getDeclFallbackKey(decl));
    return keys;
  }

  function getPerformChainSourceScope(ownerContext) {
    if (!ownerContext || typeof ownerContext !== "object") {
      return "";
    }
    const directScope = String(ownerContext.__abapPerformChainScope || "").trim();
    if (directScope) {
      return directScope;
    }
    const bindingScope = String(ownerContext.sourceScope || "").trim();
    if (bindingScope) {
      return bindingScope;
    }
    const bindingContext = ownerContext.__abapPerformTraceBinding;
    return bindingContext && typeof bindingContext === "object"
      ? String(bindingContext.sourceScope || "").trim()
      : "";
  }

  function getPerformFormalParamKey(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }
    const objectType = String(decl.objectType || "").trim().toUpperCase();
    const paramName = getDataCatalogPerformParamUpper(decl);
    const fieldPath = objectType === "STRUCT_FIELD" ? String(decl.fieldPath || "").trim().toUpperCase() : "";
    if (!paramName) {
      return "";
    }
    return encodeURIComponent([
      String(decl.scopeLabel || "").trim().toUpperCase(),
      paramName,
      fieldPath
    ].join("|"));
  }

  function buildPerformChainOverrideKey(ownerContext, formalDecl) {
    const sourceScope = getPerformChainSourceScope(ownerContext);
    const formalParamKey = getPerformFormalParamKey(formalDecl);
    if (!sourceScope || !formalParamKey) {
      return "";
    }
    return `PERFORM_CHAIN:${sourceScope}:${formalParamKey}`;
  }

  function cloneDeclWithPerformChainOverride(decl, ownerContext, formalDecl) {
    if (!decl || typeof decl !== "object") {
      return decl;
    }
    const binding = ownerContext?.__abapPerformTraceBinding || ownerContext;
    const chainKey = resolvedCallRootKey(binding, formalDecl) || buildPerformChainOverrideKey(ownerContext, formalDecl);
    if (!chainKey) {
      return decl;
    }
    const clone = { ...decl };
    try {
      Object.defineProperty(clone, "__abapPerformFormalName", { value: formalDecl.name });
      Object.defineProperty(clone, "__abapPerformChainOverrideKey", {
        value: chainKey,
        enumerable: false,
        configurable: true
      });
      Object.defineProperty(clone, "__abapPerformChainScope", {
        value: getPerformChainSourceScope(ownerContext),
        enumerable: false,
        configurable: true
      });
    } catch {
      return decl;
    }
    return clone;
  }

  function getDeclOverrideStorageKey(decl) {
    const keys = getDeclOverrideLookupKeys(decl);
    return keys.length ? keys[0] : "";
  }

  function normalizeDescOverrideEntry(value) {
    if (typeof value === "string") {
      return { text: String(value || ""), noNormalize: false };
    }
    if (!value || typeof value !== "object" || Array.isArray(value)) {
      return { text: "", noNormalize: false };
    }

    const text = typeof value.text === "string"
      ? value.text
      : typeof value.desc === "string"
        ? value.desc
        : typeof value.value === "string"
          ? value.value
          : "";

    const noNormalize = Boolean(value.noNormalize || value.skipNormalize || value.disableNormalize || value.no_normalize);
    return { text: String(text || ""), noNormalize };
  }

  function getDeclOverrideEntry(decl) {
    const keys = getDeclOverrideLookupKeys(decl);
    for (const key of keys) {
      if (key && Object.prototype.hasOwnProperty.call(state.descOverrides || {}, key)) {
        return normalizeDescOverrideEntry(state.descOverrides[key]);
      }
    }

    const legacyKey = getLegacyDeclKey(decl);
    if (
      legacyKey
      && shouldUseLegacyDeclOverrideLookup(decl)
      && Object.prototype.hasOwnProperty.call(state.descOverridesLegacy || {}, legacyKey)
    ) {
      return { text: String(state.descOverridesLegacy[legacyKey] || ""), noNormalize: false };
    }

    return { text: "", noNormalize: false };
  }

  function getDeclOverrideDesc(decl) {
    return getDeclOverrideEntry(decl).text;
  }

  function hasDeclDescriptionOverride(decl) {
    return Boolean(getDeclOverrideDesc(decl).trim());
  }

  function getDeclOverrideNoNormalize(decl) {
    return Boolean(getDeclOverrideEntry(decl).noNormalize);
  }

  function getBaseDeclDesc(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const objectType = normalizeKeyToken(decl.objectType);
    const scopeType = normalizeKeyToken(decl.scopeType);
    if (objectType === "PATH_DECL" || scopeType === "PATH") {
      return "";
    }

    const registry = constants.VARIABLE_DESCRIPTIONS && typeof constants.VARIABLE_DESCRIPTIONS === "object"
      ? constants.VARIABLE_DESCRIPTIONS
      : null;
    if (!registry) {
      return "";
    }

    const nameUpper = normalizeKeyToken(decl.name);
    if (!nameUpper) {
      return "";
    }

    const scopeLabel = normalizeKeyToken(decl.scopeLabel);

    if (objectType === "SYSTEM" || scopeLabel === "SYSTEM") {
      const systemMap = registry.system && typeof registry.system === "object" ? registry.system : null;
      if (systemMap && Object.prototype.hasOwnProperty.call(systemMap, nameUpper)) {
        return String(systemMap[nameUpper] || "");
      }
    }

    const byScope = registry.customByScope && typeof registry.customByScope === "object" ? registry.customByScope : null;
    if (byScope && scopeLabel && Object.prototype.hasOwnProperty.call(byScope, scopeLabel)) {
      const scopeMap = byScope[scopeLabel];
      if (scopeMap && typeof scopeMap === "object" && Object.prototype.hasOwnProperty.call(scopeMap, nameUpper)) {
        return String(scopeMap[nameUpper] || "");
      }
    }

    const globalMap = registry.customGlobal && typeof registry.customGlobal === "object" ? registry.customGlobal : null;
    if (globalMap && Object.prototype.hasOwnProperty.call(globalMap, nameUpper)) {
      return String(globalMap[nameUpper] || "");
    }

    return "";
  }

  function getSourceDeclDesc(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }
    return decl.comment ? String(decl.comment) : "";
  }

  function normalizeDeclDescText(decl, text) {
    const settings = state.settings || DEFAULT_SETTINGS;
    if (!settings.normalizeDeclDesc) {
      return String(text || "").trim();
    }
    return normalizeDeclDescByTemplate(decl, text);
  }

  function stripDeclTemplateAffixes(text, template) {
    const raw = String(text || "").trim();
    if (!raw) {
      return "";
    }

    const tpl = String(template || "");
    const marker = "{{desc}}";
    const markerIndex = tpl.indexOf(marker);
    if (markerIndex === -1) {
      return raw;
    }

    const prefix = tpl.slice(0, markerIndex).trim();
    const suffix = tpl.slice(markerIndex + marker.length).trim();

    let next = raw;
    if (prefix && next.toLowerCase().startsWith(prefix.toLowerCase())) {
      next = next.slice(prefix.length).trim();
    }
    if (
      suffix &&
      next.length >= suffix.length &&
      next.toLowerCase().endsWith(suffix.toLowerCase())
    ) {
      next = next.slice(0, next.length - suffix.length).trim();
    }

    return next || raw;
  }

  function normalizeDeclDescByTemplate(decl, text) {
    const descTrimmed = String(text || "").trim();
    if (!descTrimmed) {
      return "";
    }

    const techName = getDeclTechName(decl);
    const bare = stripAngleBrackets(techName);
    if (bare.length < 3) {
      return descTrimmed;
    }

    const code = bare.slice(1, 3).toUpperCase();
    const settings = state.settings || DEFAULT_SETTINGS;
    const templates = settings.nameTemplatesByCode || DEFAULT_SETTINGS.nameTemplatesByCode;
    const template = templates && Object.prototype.hasOwnProperty.call(templates, code) ? String(templates[code] || "") : "";
    if (!template.trim()) {
      return descTrimmed;
    }

    const strippedKnownPrefix = stripDeclCategoryPrefix(descTrimmed);
    const normalizedDesc = stripDeclTemplateAffixes(strippedKnownPrefix, template);
    const normalized = template.replace(/\{\{desc\}\}/g, normalizedDesc).trim();
    return normalized || descTrimmed;
  }

  function getEffectiveDeclAtomicDesc(decl) {
    const override = getDeclOverrideDesc(decl);
    if (override) {
      return override;
    }

    const source = getSourceDeclDesc(decl);
    if (source) {
      return source;
    }

    return getBaseDeclDesc(decl);
  }

  function getEffectiveDeclAtomicDescNormalized(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const settings = state.settings || DEFAULT_SETTINGS;
    const normalizeEnabled = Boolean(settings.normalizeDeclDesc);

    const overrideEntry = getDeclOverrideEntry(decl);
    const overrideText = overrideEntry.text ? String(overrideEntry.text) : "";
    if (overrideText) {
      if (!normalizeEnabled || overrideEntry.noNormalize) {
        return overrideText;
      }
      return normalizeDeclDescText(decl, overrideText);
    }

    const source = getSourceDeclDesc(decl);
    if (source) {
      return normalizeEnabled ? normalizeDeclDescText(decl, source) : source;
    }

    const base = getBaseDeclDesc(decl);
    if (base) {
      return normalizeEnabled ? normalizeDeclDescText(decl, base) : base;
    }

    return String(getDeclTechName(decl) || "").trim();
  }

  function rebuildConstantInitializerIndex(data) {
    const index = new Map();
    const roots = data && Array.isArray(data.objects) ? data.objects : [];

    walkObjects(roots, (obj) => {
      if (!obj || String(obj.objectType || "").toUpperCase() !== "CONSTANTS") {
        return;
      }

      const entries = getValueEntries(obj);
      const nameEntry = entries.find((entry) => String(entry && entry.name || "") === "name");
      const valueEntry = entries.find((entry) => String(entry && entry.name || "") === "value");
      const initializer = String(valueEntry && valueEntry.value || "").trim();
      const decl = nameEntry && nameEntry.decl;
      const key = decl && getDeclOverrideStorageKey(decl);
      if (key && initializer) {
        index.set(key, initializer);
      }
    });

    state.constantInitializers = index;
    return index;
  }

  function getConstantInitializer(decl) {
    if (!decl || String(decl.objectType || "").toUpperCase() !== "CONSTANTS") {
      return "";
    }
    const index = state.constantInitializers instanceof Map
      ? state.constantInitializers
      : new Map();
    const key = getDeclOverrideStorageKey(decl);
    return key && index.has(key) ? String(index.get(key) || "").trim() : "";
  }

  function getFinalDeclAtomicDesc(decl) {
    if (!decl || typeof decl !== "object") {
      return "";
    }

    const overrideEntry = getDeclOverrideEntry(decl);
    const overrideText = overrideEntry.text ? String(overrideEntry.text) : "";
    if (overrideText) {
      return overrideText;
    }

    const constantInitializer = getConstantInitializer(decl);
    if (constantInitializer) {
      return constantInitializer;
    }

    const codeDesc = getDeclCodeDesc(decl);
    if (codeDesc) {
      return codeDesc;
    }

    return String(getDeclTechName(decl) || "").trim();
  }

  function getFinalDeclAtomicDescNormalized(decl) {
    const atomicDesc = getFinalDeclAtomicDesc(decl);
    if (!atomicDesc) {
      return "";
    }

    const overrideEntry = getDeclOverrideEntry(decl);
    if (!overrideEntry.text && getConstantInitializer(decl)) {
      return atomicDesc;
    }

    return normalizeDeclDescByTemplate(decl, atomicDesc);
  }

  function buildStructDeclFromFieldDecl(decl) {
    if (!decl || typeof decl !== "object") {
      return null;
    }

    if (!decl.scopeLabel || !decl.structName) {
      return null;
    }

    return {
      id: decl.structId || null,
      objectType: decl.structObjectType || decl.objectType || "STRUCT",
      name: String(decl.structName || ""),
      file: decl.file || "",
      lineStart: decl.structLineStart || null,
      sourceRange: decl.structSourceRange,
      raw: decl.structRaw || "",
      comment: decl.structComment || decl.structTypeComment || "",
      scopeId: decl.scopeId || 0,
      scopeLabel: decl.scopeLabel || "",
      scopeType: decl.scopeType || "",
      scopeName: decl.scopeName || ""
    };
  }

  function stripStructNamePrefixFromItemText(itemText, structName) {
    const raw = String(itemText || "").trim();
    if (!raw) {
      return "";
    }

    const struct = String(structName || "").trim();
    if (!struct) {
      return raw;
    }

    const prefix = `${struct.toUpperCase()}-`;
    if (raw.toUpperCase().startsWith(prefix)) {
      return raw.slice(struct.length + 1).trim();
    }

    return raw;
  }

  function hasStructCompositeMeta(decl) {
    if (!decl || typeof decl !== "object") {
      return false;
    }
    const structName = String(decl.structName || "").trim();
    const fieldPath = String(decl.fieldPath || "").trim();
    return Boolean(structName && fieldPath);
  }

  function stripDeclCategoryPrefixDeep(text) {
    let current = String(text || "").trim();
    while (current) {
      const next = stripDeclCategoryPrefix(current);
      if (!next || next === current) {
        break;
      }
      current = next;
    }
    return current;
  }

  function sanitizeStructCompositeText(text, decl) {
    const raw = String(text || "").replace(/\u00A0/g, " ").trim();
    if (!raw) {
      return "";
    }

    const parts = raw.split("-");
    if (parts.length < 2) {
      return stripDeclCategoryPrefixDeep(raw);
    }

    const structPart = stripDeclCategoryPrefixDeep(parts.shift());
    let itemPart = stripDeclCategoryPrefixDeep(parts.join("-"));
    itemPart = stripStructNamePrefixFromItemText(itemPart, String(decl && decl.structName ? decl.structName : "").trim());

    if (!structPart) {
      return itemPart;
    }
    if (!itemPart) {
      return structPart;
    }
    return `${structPart}-${itemPart}`;
  }

  function formatStructFieldDesc(decl, resolveAtomic = getEffectiveDeclAtomicDescNormalized) {
    if (!isStructFieldDecl(decl)) {
      return getEffectiveDeclAtomicDesc(decl);
    }

    const settings = state.settings || DEFAULT_SETTINGS;
    const template = settings.structDescTemplate || DEFAULT_SETTINGS.structDescTemplate;

    const structTech = String(decl.structName || "").trim() || getDeclTechName(decl);
    const itemTech = String(decl.fieldPath || "").trim() || (() => {
      const tech = getDeclTechName(decl);
      const structPrefix = String(decl.structName || "").trim();
      if (structPrefix && tech.toUpperCase().startsWith(`${structPrefix.toUpperCase()}-`)) {
        return tech.slice(structPrefix.length + 1);
      }
      return tech;
    })();

    const structDecl = buildStructDeclFromFieldDecl(decl);
    const structDescRaw = structDecl ? resolveAtomic(structDecl) : "";
    const itemDescRaw = resolveAtomic(decl);

    const structText = stripDeclCategoryPrefix(String(structDescRaw || "").trim()) || structTech;
    const itemTextRaw = stripDeclCategoryPrefix(String(itemDescRaw || "").trim()) || itemTech;
    const itemText = stripStructNamePrefixFromItemText(itemTextRaw, String(decl.structName || "").trim() || structTech);

    return String(template || DEFAULT_SETTINGS.structDescTemplate)
      .replace(/\{\{struct\}\}/g, structText)
      .replace(/\{\{item\}\}/g, itemText);
  }

  function getEffectiveDeclDesc(decl, resolveAtomic = getEffectiveDeclAtomicDescNormalized) {
    if (!isStructFieldDecl(decl)) {
      return resolveAtomic(decl);
    }

    const composed = sanitizeStructCompositeText(formatStructFieldDesc(decl, resolveAtomic), decl);
    if (!hasStructCompositeMeta(decl)) {
      const normalized = normalizeDeclDescByTemplate(decl, composed);
      return normalized || composed;
    }
    return composed;
  }

  function formatStructFieldFinalDesc(decl) {
    if (!isStructFieldDecl(decl)) {
      return getFinalDeclAtomicDescNormalized(decl);
    }

    const structDecl = buildStructDeclFromFieldDecl(decl);
    const structTextRaw = structDecl ? String(getFinalDeclAtomicDescNormalized(structDecl) || "").trim() : "";
    const itemTextRaw = String(getFinalDeclAtomicDesc(decl) || "").trim();
    const structText = structTextRaw;
    const itemTextNormalized = stripDeclCategoryPrefix(itemTextRaw);
    const itemText = stripStructNamePrefixFromItemText(itemTextNormalized, String(decl.structName || "").trim());

    if (!structText && !itemText) {
      return "";
    }
    if (!structText) {
      return itemText;
    }
    if (!itemText) {
      return structText;
    }

    const settings = state.settings || DEFAULT_SETTINGS;
    const template = settings.structDescTemplate || DEFAULT_SETTINGS.structDescTemplate;
    return String(template || DEFAULT_SETTINGS.structDescTemplate)
      .replace(/\{\{struct\}\}/g, structText)
      .replace(/\{\{item\}\}/g, itemText);
  }

  function getFinalDeclDesc(decl) {
    if (!isStructFieldDecl(decl)) {
      return getFinalDeclAtomicDescNormalized(decl);
    }

    return String(formatStructFieldFinalDesc(decl) || "").trim();
  }

  function getCollisionScopeKey(decl) {
    return normalizeKeyToken(decl?.__abapPerformSourceFormUpper || decl?.scopeLabel)
      .replace(/^FORM:/, "").replace(/^METHODSIG:/, "METHOD:");
  }

  function getCollisionScopes(context, changes) {
    const owner = getCollisionScopeKey(context) || "GLOBAL";
    const scopes = new Set(["GLOBAL", owner]);
    const registry = state.performSourceRegistry;
    if (!registry) return scopes;
    const selected = registry.formOrder.map(key => registry.getSelectedCandidate(key)).filter(Boolean);
    const changedKeys = new Set(changes.map(change => getDeclOverrideStorageKey(change.decl)));
    const enclosingStructs = new Set(changes.filter(change => isStructFieldDecl(change.decl))
      .map(change => getDeclOverrideStorageKey(buildStructDeclFromFieldDecl(change.decl))));
    const usesEditedGlobal = candidate => {
      for (const chain of candidate.bindingContext?.byParamUpper?.values() || []) {
        const root = selectDataCatalogRootDecl(chain);
        if (!root) continue;
        const key = getDeclOverrideStorageKey(root);
        if (changedKeys.has(key) || enclosingStructs.has(key)) return true;
        if (isStructFieldDecl(root) && changedKeys.has(getDeclOverrideStorageKey(buildStructDeclFromFieldDecl(root)))) return true;
      }
      return false;
    };
    // The first call in a pasted procedure may have no incoming candidate of its own.
    const entryProcedures = [...registry.formsByNameUpper, ...registry.procedureDefinitionsByKey];
    const callerOf = candidate => entryProcedures.find(([, node]) =>
      node.lineStart <= candidate.lineStart && candidate.lineStart <= node.block?.lineEnd)?.[0];
    const anchors = selected.filter(candidate => candidate.formNameUpper === owner
      || (owner === "GLOBAL" ? usesEditedGlobal(candidate)
        : !candidate.ancestry.length && callerOf(candidate) === owner));
    for (const anchor of anchors) {
      for (const candidate of selected) {
        if (anchor.callChain.includes(candidate.key) || candidate.ancestry.includes(anchor.key)) {
          scopes.add(candidate.formNameUpper);
          if (!candidate.ancestry.length) scopes.add(callerOf(candidate));
        }
      }
    }
    return scopes;
  }

  function getBranchDescriptionConflicts(context, changes) {
    const scopes = getCollisionScopes(context, changes);
    const roots = new Map();
    for (const decl of getDataCatalogSourceDecls()) {
      if (decl.objectType === "TYPES" || decl.structObjectType === "TYPES" || !scopes.has(getCollisionScopeKey(decl))) continue;
      const root = buildDataCatalogTraceModel(decl).editDecl;
      roots.set(getDeclOverrideStorageKey(root), root);
    }
    const drafts = new Map();
    for (const change of changes) {
      const key = getDeclOverrideStorageKey(change.decl);
      if (!key) continue;
      roots.set(key, change.decl);
      drafts.set(key, change);
    }
    const resolveAtomic = decl => {
      const draft = drafts.get(getDeclOverrideStorageKey(decl));
      if (!draft) return getEffectiveDeclAtomicDescNormalized(decl);
      const text = draft.text.trim();
      if (draft.skipNormalize && text) return text;
      const stored = stripDeclCategoryPrefix(text) || getSourceDeclDesc(decl) || getBaseDeclDesc(decl);
      return stored ? normalizeDeclDescText(decl, stored) : getDeclTechName(decl);
    };
    const byDescription = new Map();
    for (const [key, decl] of roots) {
      const names = [resolveAtomic(decl)];
      if (isStructFieldDecl(decl)) names.push(getEffectiveDeclDesc(decl, resolveAtomic));
      for (const text of new Set(names.map(name => String(name || "").trim().normalize("NFC").toUpperCase()).filter(Boolean))) {
        if (!byDescription.has(text)) byDescription.set(text, []);
        byDescription.get(text).push(key);
      }
    }
    const conflicts = new Set();
    for (const keys of byDescription.values()) {
      if (keys.length < 2) continue;
      for (const changed of keys.filter(key => drafts.get(key)?.text.trim())) {
        for (const other of keys) if (other !== changed) conflicts.add(roots.get(other));
      }
    }
    return [...conflicts];
  }

  function formatDescriptionInput(text) {
    return String(text ?? "").replace(/[ \t]*(?:[\r\n]+[ \t]*)+/g, " ");
  }

  function readDescriptionInput(input, original) {
    return !input || input.value === formatDescriptionInput(original) ? original : input.value;
  }

  const copyStatus = document.getElementById("editCopyStatus");
  const editModalSibling = els.editModal.nextElementSibling;
  for (const button of els.editModal.querySelectorAll(".description-row button")) {
    const input = button.previousElementSibling;
    input.addEventListener("input", () => { copyStatus.textContent = ""; });
    button.addEventListener("mousedown", event => event.preventDefault());
    button.addEventListener("click", async () => {
      const edit = state.activeEdit;
      const text = input.value;
      if (!text) {
        copyStatus.textContent = "Nothing to copy";
        return;
      }
      let copied = false;
      try {
        if (navigator.clipboard?.writeText) {
          await navigator.clipboard.writeText(text);
          copied = true;
        } else {
          input.select();
          copied = document.execCommand("copy");
        }
      } catch {
        copied = false;
      }
      if (state.activeEdit === edit && input.value === text) {
        copyStatus.textContent = copied ? "Copied" : "Copy failed";
      }
    });
  }

  function openEditModal({ decl, context, structDecl, mode, key, structKey, itemKey, label, hint, initialValue, structValue, itemValue, skipNormalize }) {
    const editMode = mode === "structField" ? "structField" : "single";

    if (editMode === "single" && !key) {
      return;
    }

    if (editMode === "structField" && (!structKey || !itemKey)) {
      return;
    }

    if (!els.jsonModal.hidden) {
      closeJsonModal();
    }

    state.activeEdit = editMode === "structField"
      ? { mode: "structField", context, decl, structDecl, structKey, itemKey, structValue, itemValue, skipNormalize }
      : { mode: "single", context, decl, key, initialValue, skipNormalize };
    els.editLabel.textContent = label ? String(label) : "";
    copyStatus.textContent = "";
    if (els.editError) {
      els.editError.textContent = "";
    }

    const hintText = hint ? String(hint) : "";
    els.editHint.textContent = hintText;
    els.editHint.hidden = !hintText;

    if (els.editSingleWrap) {
      els.editSingleWrap.hidden = editMode !== "single";
    }
    if (els.editStructWrap) {
      els.editStructWrap.hidden = editMode !== "structField";
    }

    els.editDesc.value = "";
    if (els.editStructDesc) {
      els.editStructDesc.value = "";
    }
    if (els.editItemDesc) {
      els.editItemDesc.value = "";
    }
    if (els.editSkipNormalize) {
      els.editSkipNormalize.checked = Boolean(skipNormalize);
    }

    if (editMode === "single") {
      els.editDesc.value = formatDescriptionInput(initialValue);
    } else {
      if (els.editStructDesc) {
        els.editStructDesc.value = formatDescriptionInput(structValue);
      }
      if (els.editItemDesc) {
        els.editItemDesc.value = formatDescriptionInput(itemValue);
      }
    }

    els.editModal.hidden = false;
    if (els.editModal.closest("#declarationPreview")) return;
    setTimeout(() => {
      if (els.editModal.hidden || els.editModal.closest("#declarationPreview")) return;
      const target = editMode === "structField" && els.editStructDesc ? els.editStructDesc : els.editDesc;
      target.focus();
    }, 0);
  }

  function closeEditModal() {
    els.editModal.hidden = true;
    const preview = els.editModal.closest("#declarationPreview");
    if (preview) {
      editModalSibling.before(els.editModal);
      preview.hidden = true;
    }
    els.editDesc.value = "";
    if (els.editStructDesc) {
      els.editStructDesc.value = "";
    }
    if (els.editItemDesc) {
      els.editItemDesc.value = "";
    }
    if (els.editSkipNormalize) {
      els.editSkipNormalize.checked = false;
    }
    if (els.editError) {
      els.editError.textContent = "";
    }
    state.activeEdit = null;
  }

  function warnAboutDescriptionConflicts(context, changes, onConfirm) {
    if (!changes.some(change => String(change.text || "").trim())) return false;
    const conflicts = getBranchDescriptionConflicts(context, changes);
    if (!conflicts.length) return false;

    const dialog = document.getElementById("declCollisionWarning");
    const previousFocus = document.activeElement;
    document.getElementById("declCollisionList").replaceChildren(...conflicts.map(decl => {
      const line = getDataCatalogJumpLine(decl);
      return el("li", { text: [decl.name, decl.scopeLabel, line && "line " + line].filter(Boolean).join(" · ") });
    }));
    const back = document.getElementById("declCollisionBack");
    const confirm = document.getElementById("declCollisionConfirm");
    const finish = (save) => {
      back.onclick = confirm.onclick = dialog.onkeydown = dialog.oncancel = null;
      if (dialog.open && typeof dialog.close === "function") dialog.close();
      dialog.hidden = true;
      previousFocus?.focus();
      if (save) onConfirm();
    };
    back.onclick = () => finish(false);
    confirm.onclick = () => finish(true);
    dialog.oncancel = event => { event.preventDefault(); finish(false); };
    dialog.onkeydown = event => {
      if (event.key === "Escape") {
        event.preventDefault();
        event.stopPropagation();
        finish(false);
      }
    };
    dialog.hidden = false;
    if (typeof dialog.showModal === "function") dialog.showModal();
    back.focus();
    return true;
  }

  function submitEditModal(action) {
    const edit = state.activeEdit;
    if (!edit) return;
    const save = () => {
      if (applyEditModal(action)) {
        closeEditModal();
      }
    };
    if (action === "save") {
      const changes = [];
      const skipNormalize = els.editSkipNormalize.checked;
      const add = (decl, input, initial, skip, initialSkip) => {
        const text = readDescriptionInput(input, initial);
        if (text !== initial || skip !== Boolean(initialSkip)) {
          changes.push({ decl, text, skipNormalize: skip });
        }
      };
      if (edit.mode === "structField") {
        add(edit.structDecl, els.editStructDesc, edit.structValue, false, false);
        add(edit.decl, els.editItemDesc, edit.itemValue, skipNormalize, edit.skipNormalize);
      } else {
        add(edit.decl, els.editDesc, edit.initialValue, skipNormalize, edit.skipNormalize);
      }
      if (!changes.length) return closeEditModal();
      if (warnAboutDescriptionConflicts(edit.context, changes, save)) return;
    }
    save();
  }

  function applyEditModal(action) {
    if (!state.activeEdit) {
      return false;
    }

    const mode = state.activeEdit.mode === "structField" ? "structField" : "single";
    const skipNormalize = Boolean(els.editSkipNormalize && els.editSkipNormalize.checked);
    const overrides = { ...state.descOverrides };
    if (mode === "single") {
      const key = state.activeEdit.key;
      if (!key) {
        return false;
      }

      const value = action === "clear" ? "" : readDescriptionInput(els.editDesc, state.activeEdit.initialValue);
      const trimmed = value.trim();
      const stored = skipNormalize ? trimmed : stripDeclCategoryPrefix(trimmed);

      if (!stored) {
        delete overrides[key];

      } else {
        overrides[key] = skipNormalize ? { text: stored, noNormalize: true } : stored;
      }
    } else {
      const structKey = state.activeEdit.structKey;
      const itemKey = state.activeEdit.itemKey;
      if (!structKey || !itemKey) {
        return false;
      }

      const structValue = action === "clear" ? "" : readDescriptionInput(els.editStructDesc, state.activeEdit.structValue);
      const itemValue = action === "clear" ? "" : readDescriptionInput(els.editItemDesc, state.activeEdit.itemValue);
      const structTrimmed = structValue.trim();
      const itemTrimmed = itemValue.trim();
      const structStored = stripDeclCategoryPrefix(structTrimmed);
      const itemStored = skipNormalize ? itemTrimmed : stripDeclCategoryPrefix(itemTrimmed);

      if (action !== "clear" && structValue !== state.activeEdit.structValue) {
        if (structStored) overrides[structKey] = structStored;
        else delete overrides[structKey];
      }

      if (action === "clear" || itemValue !== state.activeEdit.itemValue || skipNormalize !== state.activeEdit.skipNormalize) {
        if (itemStored) overrides[itemKey] = skipNormalize ? { text: itemStored, noNormalize: true } : itemStored;
        else delete overrides[itemKey];
      }
    }

    if (!saveDescOverrides(overrides)) {
      if (els.editError) {
        els.editError.textContent = "Description save failed: browser storage is unavailable or full. Draft kept.";
      }
      return false;
    }
    state.descOverrides = overrides;
    if (els.editError) {
      els.editError.textContent = "";
    }
    refreshRightPanelAfterStateChange({ descriptionChanged: true });
    return true;
  }

  function editDeclDesc(decl, context = decl) {
    if (!decl || !decl.name) {
      return;
    }

    const key = getDeclOverrideStorageKey(decl);
    if (!key) {
      return;
    }
    const isScopedPerformChain = Boolean(decl.__abapPerformChainOverrideKey);
    const isStructField = isStructFieldDecl(decl) && !isScopedPerformChain;

    const settings = state.settings || DEFAULT_SETTINGS;
    const normalizeEnabled = Boolean(settings.normalizeDeclDesc);

    const currentEntry = getDeclOverrideEntry(decl);
    const current = currentEntry.text ? String(currentEntry.text) : "";
    const effective = isScopedPerformChain && isStructFieldDecl(decl)
      ? getEffectiveDeclAtomicDescNormalized(decl)
      : getEffectiveDeclDesc(decl);
    const currentDisplay = current
      ? (normalizeEnabled && !currentEntry.noNormalize ? normalizeDeclDescText(decl, current) : current)
      : "";
    const hintParts = [];
    hintParts.push(`Key: ${key}`);
    if (decl.scopeLabel) {
      hintParts.push(`Scope: ${decl.scopeLabel}`);
    }
    if (decl.objectType) {
      hintParts.push(`Type: ${decl.objectType}`);
    }
    if (decl.lineStart) {
      hintParts.push(`Line: ${decl.lineStart}`);
    }
    const base = getBaseDeclDesc(decl);
    const source = getSourceDeclDesc(decl);
    if (base) {
      hintParts.push(`Registry: ${base}`);
    }
    if (source) {
      hintParts.push(`Comment: ${source}`);
    }
    if (decl.raw) {
      hintParts.push(decl.raw);
    }

    if (!isStructField) {
      openEditModal({
        decl, context,
        mode: "single",
        key,
        label: `${decl.objectType || "DECL"} ${getDeclTechName(decl)}`,
        hint: hintParts.join(" • "),
        initialValue: currentDisplay || effective,
        skipNormalize: Boolean(currentEntry.noNormalize)
      });
      return;
    }

    const structDecl = buildStructDeclFromFieldDecl(decl);
    const structKey = structDecl ? getDeclOverrideStorageKey(structDecl) : "";
    if (!structKey) {
      return;
    }

    const structCurrentEntry = structDecl ? getDeclOverrideEntry(structDecl) : { text: "", noNormalize: false };
    const structCurrent = structCurrentEntry.text ? String(structCurrentEntry.text) : "";
    const structEffective = structDecl ? getEffectiveDeclDesc(structDecl) : "";
    const structCurrentDisplay = structDecl && structCurrent && normalizeEnabled
      ? normalizeDeclDescText(structDecl, structCurrent)
      : structCurrent;

    hintParts.push(`StructKey: ${structKey}`);
    hintParts.push(`ItemKey: ${key}`);

    openEditModal({
      decl, context, structDecl,
      mode: "structField",
      structKey,
      itemKey: key,
      label: `${decl.objectType || "DECL"} ${getDeclTechName(decl)}`,
      hint: hintParts.join(" • "),
      structValue: structCurrentDisplay || structEffective,
      itemValue: stripStructNamePrefixFromItemText(currentDisplay || getEffectiveDeclAtomicDescNormalized(decl), String(decl.structName || '').trim()),
      skipNormalize: Boolean(currentEntry.noNormalize)
    });
  }

  function escapeSelectorValue(value) {
    const text = String(value || "");
    if (window.CSS && typeof window.CSS.escape === "function") {
      return window.CSS.escape(text);
    }
    return text.replace(/"/g, '\\"');
  }

  function safeJson(value, pretty) {
    try {
      return JSON.stringify(value, null, pretty ? 2 : 0);
    } catch {
      return "";
    }
  }

  function getArrayItemTagName(keyHint) {
    const key = String(keyHint || "").trim().toLowerCase();
    if (key === "objects" || key === "children") {
      return "object";
    }
    return "item";
  }

  function isPlainObjectRecord(value) {
    return Boolean(value) && typeof value === "object" && !Array.isArray(value);
  }

  function isAbapStatementObject(value) {
    if (!isPlainObjectRecord(value)) {
      return false;
    }
    const hasNodeShape = Object.prototype.hasOwnProperty.call(value, "values")
      || Object.prototype.hasOwnProperty.call(value, "extras")
      || Object.prototype.hasOwnProperty.call(value, "children");
    if (!hasNodeShape) {
      return false;
    }
    return (
      Object.prototype.hasOwnProperty.call(value, "objectType")
      && Object.prototype.hasOwnProperty.call(value, "raw")
      && Object.prototype.hasOwnProperty.call(value, "lineStart")
    );
  }

  function extractInlineFieldSymbolName(text) {
    const match = String(text || "").trim().match(/^FIELD-SYMBOL\s*\(\s*([^()]*)\s*\)\s*$/i);
    if (!match) {
      return null;
    }

    const candidate = String(match[1] || "").trim();
    return /^<[^<>]+>$/.test(candidate) ? candidate : "";
  }

  function extractIdentifierCandidate(text) {
    let raw = String(text || "").trim();
    if (!raw) {
      return "";
    }
    if (raw.startsWith("'") || raw.startsWith("|")) {
      return "";
    }
    if (/^[+-]?\d/.test(raw)) {
      return "";
    }

    // Host escape must be stripped before field-path so @itab-field stays one path.
    if (raw.startsWith("@")) {
      raw = raw.slice(1).trim();
      if (!raw) {
        return "";
      }
    }

    const sysMatch = raw.match(/^SY-[A-Za-z_][A-Za-z0-9_]*/i);
    if (sysMatch) {
      return sysMatch[0].toUpperCase();
    }

    // An inline field symbol name must include ABAP's angle brackets. Do not
    // mistake the FIELD-SYMBOL keyword for a hyphenated field path otherwise.
    const inlineFieldSymbolName = extractInlineFieldSymbolName(raw);
    if (inlineFieldSymbolName !== null) {
      return inlineFieldSymbolName;
    }

    // Inline decls before field-path: FIELD-SYMBOL(<fs>) looks like path FIELD-SYMBOL.
    const inlinePatterns = [
      /@?DATA\s*\(\s*([^)]+)\s*\)/i,
      /@?FINAL\s*\(\s*([^)]+)\s*\)/i
    ];
    for (const regex of inlinePatterns) {
      const match = regex.exec(raw);
      if (!match || !match[1]) {
        continue;
      }
      const candidate = String(match[1] || "").trim();
      if (candidate) {
        return candidate;
      }
    }

    const fieldPathMatch = raw.match(
      /^(<[^>]+>|[A-Za-z_][A-Za-z0-9_]*)(?:(?:->|=>|~|-)[A-Za-z_][A-Za-z0-9_]*)+/
    );
    if (fieldPathMatch) {
      return String(fieldPathMatch[0] || "").trim();
    }

    const genericMatch = raw.match(
      /<[^>]+>|[A-Za-z_][A-Za-z0-9_]*(?:(?:->|=>|~|-)[A-Za-z_][A-Za-z0-9_]*)*/
    );
    return genericMatch ? String(genericMatch[0] || "").trim() : "";
  }

  function resolveFallbackFieldId(entry) {
    if (!isPlainObjectRecord(entry)) {
      return "";
    }

    const valueText = String(entry.value || "").trim();
    const inlineFieldSymbolName = extractInlineFieldSymbolName(valueText);
    if (inlineFieldSymbolName !== null) {
      return inlineFieldSymbolName;
    }

    const fromDeclRef = String(entry.declRef || "").trim();
    if (fromDeclRef) {
      return fromDeclRef;
    }

    const identifier = extractIdentifierCandidate(valueText);
    if (identifier) {
      return identifier;
    }

    if (valueText) {
      return valueText;
    }

    const fromName = String(entry.name || "").trim();
    if (fromName) {
      return fromName;
    }

    return "";
  }

  function buildPathKeyFromParts(parts) {
    const tokens = Array.isArray(parts) ? parts : [];
    const cleaned = [];
    for (const part of tokens) {
      const token = String(part || "").trim();
      if (token) {
        cleaned.push(token);
      }
    }
    return cleaned.join("/");
  }

  function normalizeSyntheticPathKey(pathKey) {
    const text = String(pathKey || "").trim();
    if (!text) {
      return "ROOT";
    }
    const normalized = text
      .replace(/\s+/g, "_")
      .replace(/[^A-Za-z0-9_:\-./[\]#]/g, "_")
      .toUpperCase();
    return normalized || "ROOT";
  }

  function buildSyntheticDeclForPath({
    pathKey,
    fieldId,
    file,
    lineStart,
    raw,
    role,
    canonicalPathKey,
    legacyPathKey,
    pathAliases,
    overrideLookupKeys
  }) {
    const name = String(fieldId || "").trim();
    if (!name) {
      return null;
    }

    const numericLine = lineStart === null || lineStart === undefined || lineStart === ""
      ? null
      : (Number(lineStart) || null);

    const normalizedPath = normalizeSyntheticPathKey(canonicalPathKey || pathKey);
    const decl = {
      id: null,
      objectType: "PATH_DECL",
      name,
      file: String(file || ""),
      lineStart: numericLine,
      raw: String(raw || ""),
      comment: "",
      scopeId: 0,
      scopeLabel: `PATH:${normalizedPath}`,
      scopeType: "PATH",
      scopeName: String(role || "")
    };

    const aliasPaths = [];
    const pushAliasPath = (value) => {
      const alias = String(value || "").trim();
      if (!alias || aliasPaths.includes(alias)) {
        return;
      }
      aliasPaths.push(alias);
    };
    if (canonicalPathKey && String(pathKey || "").trim() !== String(canonicalPathKey || "").trim()) {
      pushAliasPath(pathKey);
    }
    pushAliasPath(legacyPathKey);
    if (Array.isArray(pathAliases)) {
      for (const alias of pathAliases) {
        pushAliasPath(alias);
      }
    }

    if (canonicalPathKey) {
      decl.canonicalPathKey = String(canonicalPathKey);
    }
    if (aliasPaths.length) {
      decl.pathAliases = aliasPaths;
    }
    if (Array.isArray(overrideLookupKeys) && overrideLookupKeys.length) {
      decl.overrideLookupKeys = overrideLookupKeys
        .map((value) => String(value || "").trim())
        .filter(Boolean);
    }
    return decl;
  }

  function getDeclSourceContextFromObject(obj) {
    if (!isPlainObjectRecord(obj)) {
      return { file: "", lineStart: null, raw: "" };
    }
    return {
      file: String(obj.file || ""),
      lineStart: obj.lineStart === null || obj.lineStart === undefined
        ? null
        : (Number(obj.lineStart) || null),
      raw: String(obj.raw || "")
    };
  }

  function buildObjectPathBase(obj) {
    const id = normalizeId(obj && obj.id);
    if (id) {
      return `OBJECT:${id}`;
    }
    const type = String(obj && obj.objectType ? obj.objectType : "OBJECT").trim() || "OBJECT";
    const file = String(obj && obj.file ? obj.file : "").trim() || "NO_FILE";
    const line = obj && obj.lineStart ? String(obj.lineStart) : "0";
    return `OBJECT:${type}:${file}:${line}`;
  }

  function hasAnyDecls(list) {
    if (!Array.isArray(list)) {
      return false;
    }
    return list.some((item) => item && typeof item === "object");
  }

  function ensureEntryDeclWithSynthetic(entry, options) {
    if (!isPlainObjectRecord(entry)) {
      return entry;
    }
    if (isDeclLikeObject(entry.decl)) {
      return entry;
    }

    const fieldId = resolveFallbackFieldId(entry);
    const pathKey = buildPathKeyFromParts([options && options.pathKey ? options.pathKey : "", "decl"]);
    const syntheticDecl = buildSyntheticDeclForPath({
      pathKey,
      fieldId,
      file: options && options.file ? options.file : "",
      lineStart: options ? options.lineStart : null,
      raw: options && options.raw ? options.raw : "",
      role: options && options.role ? options.role : "value",
      canonicalPathKey: options && options.canonicalPathKey
        ? buildPathKeyFromParts([options.canonicalPathKey, "decl"])
        : "",
      legacyPathKey: options && options.legacyPathKey
        ? buildPathKeyFromParts([options.legacyPathKey, "decl"])
        : "",
      pathAliases: options && Array.isArray(options.pathAliases)
        ? options.pathAliases.map((alias) => buildPathKeyFromParts([alias, "decl"]))
        : [],
      overrideLookupKeys: options && Array.isArray(options.overrideLookupKeys) ? options.overrideLookupKeys : []
    });
    if (!syntheticDecl) {
      return entry;
    }

    const next = { ...entry, decl: syntheticDecl };
    if (!String(next.declRef || "").trim()) {
      next.declRef = fieldId;
    }
    return next;
  }

  function ensureValueDeclWithSynthetic(entry, options) {
    if (!isPlainObjectRecord(entry)) {
      return entry;
    }
    if (isDeclLikeObject(entry.valueDecl) || hasAnyDecls(entry.originDecls)) {
      return entry;
    }

    const sourceForId = {
      declRef: String(entry.valueRef || entry.declRef || "").trim(),
      value: entry.value,
      name: entry.name || (options && options.nameHint ? options.nameHint : "")
    };
    const fieldId = resolveFallbackFieldId(sourceForId);
    const pathKey = buildPathKeyFromParts([options && options.pathKey ? options.pathKey : "", "valueDecl"]);
    const syntheticDecl = buildSyntheticDeclForPath({
      pathKey,
      fieldId,
      file: options && options.file ? options.file : "",
      lineStart: options ? options.lineStart : null,
      raw: options && options.raw ? options.raw : "",
      role: options && options.role ? options.role : "value",
      canonicalPathKey: options && options.canonicalPathKey
        ? buildPathKeyFromParts([options.canonicalPathKey, "valueDecl"])
        : "",
      legacyPathKey: options && options.legacyPathKey
        ? buildPathKeyFromParts([options.legacyPathKey, "valueDecl"])
        : "",
      pathAliases: options && Array.isArray(options.pathAliases)
        ? options.pathAliases.map((alias) => buildPathKeyFromParts([alias, "valueDecl"]))
        : [],
      overrideLookupKeys: options && Array.isArray(options.overrideLookupKeys) ? options.overrideLookupKeys : []
    });
    if (!syntheticDecl) {
      return entry;
    }

    return {
      ...entry,
      valueDecl: syntheticDecl
    };
  }

  function ensureConditionClauseDeclsWithSynthetic(clause, options) {
    if (!isPlainObjectRecord(clause)) {
      return clause;
    }

    let next = clause;
    const file = options && options.file ? options.file : "";
    const lineStart = options ? options.lineStart : null;
    const raw = options && options.raw ? options.raw : "";
    const basePath = options && options.pathKey ? options.pathKey : "";
    const canonicalBasePath = options && options.canonicalPathKey ? options.canonicalPathKey : "";
    const legacyBasePath = options && options.legacyPathKey ? options.legacyPathKey : "";
    const basePathAliases = options && Array.isArray(options.pathAliases) ? options.pathAliases : [];
    const buildOperandPathAliases = (fieldName) => basePathAliases.map((alias) => (
      buildPathKeyFromParts([alias, fieldName])
    ));

    if (!isDeclLikeObject(clause.leftOperandDecl)) {
      const leftFieldId = resolveFallbackFieldId({
        declRef: clause.leftOperandRef,
        value: clause.leftOperand,
        name: "leftOperand"
      });
      const leftDecl = buildSyntheticDeclForPath({
        pathKey: buildPathKeyFromParts([basePath, "leftOperandDecl"]),
        fieldId: leftFieldId,
        file,
        lineStart,
        raw,
        role: "leftOperand",
        canonicalPathKey: canonicalBasePath
          ? buildPathKeyFromParts([canonicalBasePath, "leftOperandDecl"])
          : "",
        legacyPathKey: legacyBasePath
          ? buildPathKeyFromParts([legacyBasePath, "leftOperandDecl"])
          : "",
        pathAliases: buildOperandPathAliases("leftOperandDecl")
      });
      if (leftDecl) {
        if (next === clause) {
          next = { ...clause };
        }
        next.leftOperandDecl = leftDecl;
        if (!String(next.leftOperandRef || "").trim()) {
          next.leftOperandRef = leftFieldId;
        }
      }
    }

    if (!isDeclLikeObject(clause.rightOperandDecl)) {
      const rightFieldId = resolveFallbackFieldId({
        declRef: clause.rightOperandRef,
        value: clause.rightOperand,
        name: "rightOperand"
      });
      const rightDecl = buildSyntheticDeclForPath({
        pathKey: buildPathKeyFromParts([basePath, "rightOperandDecl"]),
        fieldId: rightFieldId,
        file,
        lineStart,
        raw,
        role: "rightOperand",
        canonicalPathKey: canonicalBasePath
          ? buildPathKeyFromParts([canonicalBasePath, "rightOperandDecl"])
          : "",
        legacyPathKey: legacyBasePath
          ? buildPathKeyFromParts([legacyBasePath, "rightOperandDecl"])
          : "",
        pathAliases: buildOperandPathAliases("rightOperandDecl")
      });
      if (rightDecl) {
        if (next === clause) {
          next = { ...clause };
        }
        next.rightOperandDecl = rightDecl;
        if (!String(next.rightOperandRef || "").trim()) {
          next.rightOperandRef = rightFieldId;
        }
      }
    }

    for (const operandKey of ["lowerOperand", "upperOperand"]) {
      const declKey = `${operandKey}Decl`;
      if (isDeclLikeObject(next[declKey]) || !String(next[operandKey] || "").trim()) {
        continue;
      }
      const refKey = `${operandKey}Ref`;
      const fieldId = resolveFallbackFieldId({
        declRef: next[refKey],
        value: next[operandKey],
        name: operandKey
      });
      const decl = buildSyntheticDeclForPath({
        pathKey: buildPathKeyFromParts([basePath, declKey]),
        fieldId,
        file,
        lineStart,
        raw,
        role: operandKey,
        canonicalPathKey: canonicalBasePath
          ? buildPathKeyFromParts([canonicalBasePath, declKey])
          : "",
        legacyPathKey: legacyBasePath
          ? buildPathKeyFromParts([legacyBasePath, declKey])
          : "",
        pathAliases: buildOperandPathAliases(declKey)
      });
      if (decl) {
        if (next === clause) {
          next = { ...clause };
        }
        next[declKey] = decl;
        if (!String(next[refKey] || "").trim()) {
          next[refKey] = fieldId;
        }
      }
    }

    return next;
  }

  function isDeclLikeObject(value) {
    if (!value || typeof value !== "object") {
      return false;
    }
    return (
      typeof value.objectType === "string" &&
      typeof value.name === "string" &&
      typeof value.scopeLabel === "string"
    );
  }

  function hasValueLevelDescFields(value) {
    if (!value || typeof value !== "object" || Array.isArray(value)) {
      return false;
    }
    return (
      Object.prototype.hasOwnProperty.call(value, "userDesc") ||
      Object.prototype.hasOwnProperty.call(value, "codeDesc")
    );
  }

  function resolveValueLevelTechId(value) {
    if (!value || typeof value !== "object") {
      return "";
    }

    if (isDeclLikeObject(value.decl)) {
      const declTech = String(getDeclTechName(value.decl) || "").trim();
      if (declTech) {
        return declTech;
      }
    }

    const rawValue = String(value.value || "").trim();
    if (rawValue) return rawValue;

    const declRef = String(value.declRef || "").trim();
    if (declRef) {
      return declRef;
    }

    const fallbackName = String(value.name || "").trim();
    return fallbackName;
  }

  const VALUE_LEVEL_IDENTIFIER_REGEX =
    /(?:<[A-Za-z_][A-Za-z0-9_]*>(?:(?:->|=>|~|-)[A-Za-z_][A-Za-z0-9_]*)*|SY-[A-Za-z_][A-Za-z0-9_]*|[A-Za-z_][A-Za-z0-9_]*(?:(?:->|=>|~|-)[A-Za-z_][A-Za-z0-9_]*)*)(?:\[\])?/g;

  function normalizeValueIdentifierKey(text) {
    return String(text || "").trim().toUpperCase();
  }

  function buildValueLevelDeclReplacementMap(value, rawValueText) {
    if (!value || typeof value !== "object") {
      return null;
    }

    const map = Object.create(null);
    const register = (token, replacement) => {
      const key = normalizeValueIdentifierKey(token);
      if (key && replacement) map[key] = replacement;
    };
    const bind = (ref, decl) => {
      if (isDeclLikeObject(decl)) {
        register(ref || decl.name, String(getFinalDeclDesc(decl) || getDeclTechName(decl) || "").trim());
      }
    };

    bind(value.declRef, value.decl);
    for (const [index, decl] of (Array.isArray(value.decls) ? value.decls : []).entries()) {
      bind(value.declRefs?.[index], decl);
    }
    const rawIdentifier = extractIdentifierCandidate(rawValueText);
    if (value.decl && (!value.declRef || normalizeValueIdentifierKey(rawIdentifier) === normalizeValueIdentifierKey(value.declRef))) {
      const primaryReplacement = String(getFinalDeclDesc(value.decl) || getDeclTechName(value.decl) || "").trim();
      register(rawIdentifier, primaryReplacement);
    }

    const decl = value.decl;
    const structName = decl && decl.synthetic && String(decl.objectType || "").toUpperCase() === "STRUCT_FIELD"
      ? String(decl.structName || "")
      : "";
    if (structName) {
      const prefix = `${structName.toUpperCase()}-`;
      for (const match of rawValueText.matchAll(VALUE_LEVEL_IDENTIFIER_REGEX)) {
        const identifier = match[0];
        if (!identifier.toUpperCase().startsWith(prefix)) {
          continue;
        }
        const fieldPath = identifier.slice(structName.length + 1);
        if (!/^[A-Za-z_][A-Za-z0-9_]*(?:-[A-Za-z_][A-Za-z0-9_]*)*$/.test(fieldPath)) {
          continue;
        }
        const fieldDecl = { ...decl, name: identifier, fieldPath, comment: "" };
        map[normalizeValueIdentifierKey(identifier)] ??= String(getFinalDeclDesc(fieldDecl) || identifier).trim();
      }
    }

    return Object.keys(map).length ? map : null;
  }

  function replaceIdentifiersOutsideLiterals(rawText, replacementMap, inTemplateExpression = false) {
    const text = String(rawText || "");
    if (!text || !replacementMap || typeof replacementMap !== "object") {
      return "";
    }

    let out = "";
    let i = 0;
    const length = text.length;

    const labels = new Set();
    if (text.includes("=")) {
      const tokens = global.AbapParser.lexAbapSource(text).tokens;
      const calls = [];
      for (const [index, token] of tokens.entries()) {
        const previous = tokens[index - 1];
        if (token.raw === "(") {
          calls.push(previous?.kind === "identifier" && previous.offsetEnd === token.offsetStart
            && !["XSDBOOL", "BOOLC", "BOOLX"].includes(previous.upper));
        } else if (token.raw === ")") calls.pop();
        else if (token.kind === "identifier" && tokens[index + 1]?.raw === "="
          && (calls.at(-1) || (inTemplateExpression && !calls.length && index > 0))) {
          labels.add(token.offsetStart);
        }
      }
    }
    const replaceSegment = (segment, start) => segment.replace(VALUE_LEVEL_IDENTIFIER_REGEX, (token, offset) => {
      if (labels.has(start + offset)) return token;
      const identifier = token.endsWith("[]") ? token.slice(0, -2) : token;
      const key = normalizeValueIdentifierKey(identifier);
      if (key && Object.prototype.hasOwnProperty.call(replacementMap, key)) {
        return replacementMap[key];
      }
      return token;
    });

    while (i < length) {
      const ch = text[i];

      if (ch === "|") {
        const template = global.AbapParser.scanAbapStringTemplate(text, i);
        for (const range of template.expressions) {
          out += text.slice(i, range.start);
          out += replaceIdentifiersOutsideLiterals(text.slice(range.start, range.end), replacementMap, true);
          i = range.end;
        }
        out += text.slice(i, template.end);
        i = template.end;
        continue;
      }
      if (ch === "'" || ch === "`") {
        const quote = ch;
        const start = i;
        i += 1;
        while (i < length) {
          if (text[i] !== quote) {
            i += 1;
            continue;
          }
          if ((quote === "'" || quote === "`") && i + 1 < length && text[i + 1] === quote) {
            i += 2;
            continue;
          }
          i += 1;
          break;
        }
        const literal = text.slice(start, i);
        out += literal;
        continue;
      }

      const start = i;
      while (i < length && text[i] !== "'" && text[i] !== "`" && text[i] !== "|") {
        i += 1;
      }
      out += replaceSegment(text.slice(start, i), start);
    }

    return out;
  }

  function resolveValueLevelFinalDesc(value) {
    if (!value || typeof value !== "object") {
      return "";
    }

    const userDesc = String(value.userDesc || "").trim();
    if (userDesc) {
      const decl = value.decl;
      if (decl && typeof decl === "object" && typeof normalizeDeclDescByTemplate === "function") {
        const normalizedUserDesc = String(normalizeDeclDescByTemplate(decl, userDesc) || "").trim();
        return normalizedUserDesc || userDesc;
      }
      return userDesc;
    }

    const rawValueText = String(value.value || "");
    if (rawValueText.trim()) {
      const replacementMap = buildValueLevelDeclReplacementMap(value, rawValueText);
      if (replacementMap) {
        const replaced = replaceIdentifiersOutsideLiterals(rawValueText, replacementMap).trim();
        if (replaced) {
          return replaced;
        }
      }
    }

    const codeDesc = String(value.codeDesc || "").trim();
    if (codeDesc) {
      return codeDesc;
    }

    return resolveValueLevelTechId(value);
  }
  runtime.registerService("descriptions", {
    buildDataCatalogTraceModel,
    getDataCatalogJumpLine,
    getNamedCallTrace,
    renderDeclDescPanelUi,
    buildDataFilterPanelElement,
    getDeclKey,
    getDeclOverrideLookupKeys,
    migrateScopedDescriptionOverrides,
    getPerformFormalParamKey,
    cloneDeclWithPerformChainOverride,
    getDeclOverrideStorageKey,
    normalizeDescOverrideEntry,
    getDeclOverrideEntry,
    hasDeclDescriptionOverride,
    migrateSampleCallOverrides,
    normalizeDeclDescText,
    stripDeclTemplateAffixes,
    getEffectiveDeclAtomicDescNormalized,
    rebuildConstantInitializerIndex,
    buildStructDeclFromFieldDecl,
    getEffectiveDeclDesc,
    editDeclDesc,
    formatDescriptionInput,
    readDescriptionInput,
    getFinalDeclDesc,
    getBranchDescriptionConflicts,
    closeEditModal,
    applyEditModal,
    submitEditModal,
    warnAboutDescriptionConflicts,
    escapeSelectorValue,
    safeJson,
    getArrayItemTagName,
    isPlainObjectRecord,
    isAbapStatementObject,
    buildPathKeyFromParts,
    getDeclSourceContextFromObject,
    buildObjectPathBase,
    ensureEntryDeclWithSynthetic,
    ensureValueDeclWithSynthetic,
    ensureConditionClauseDeclsWithSynthetic,
    isDeclLikeObject,
    hasValueLevelDescFields,
    replaceIdentifiersOutsideLiterals,
    resolveValueLevelFinalDesc
  });
})(window);
