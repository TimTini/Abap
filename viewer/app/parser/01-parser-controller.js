"use strict";
(function registerParserControllerService(global) {
  const runtime = global.AbapViewerRuntime;
  if (!runtime || typeof runtime.registerService !== "function") {
    throw new Error("ABAP Viewer service registry missing before parserController loads.");
  }
  const state = runtime.state;
  const els = runtime.els;
  const constants = runtime.constants || {};
  const { RENDER_TREE_OPTIONS } = constants;
  const setError = runtime.requireServiceMethod("runtimeState", "setError");
  const setTemplatePreviewMessage = runtime.requireServiceMethod("runtimeState", "setTemplatePreviewMessage");
  const walkObjects = runtime.requireServiceMethod("output", "walkObjects");
  const computeLineOffsets = runtime.requireServiceMethod("output", "computeLineOffsets");
  const refreshInputGutterTargets = runtime.requireServiceMethod("output", "refreshInputGutterTargets");
  const normalizeParsedJson = runtime.requireServiceMethod("output", "normalizeParsedJson");
  const rebuildInputGutter = runtime.requireServiceMethod("output", "rebuildInputGutter");
  const renderDeclDescPanelUi = runtime.requireServiceMethod("descriptions", "renderDeclDescPanelUi");
  const replaceIdentifiersOutsideLiterals = runtime.requireServiceMethod("descriptions", "replaceIdentifiersOutsideLiterals");
  const migrateScopedDescriptionOverrides = runtime.requireServiceMethod("descriptions", "migrateScopedDescriptionOverrides");
  const rebuildConstantInitializerIndex = runtime.requireServiceMethod("descriptions", "rebuildConstantInitializerIndex");
  const saveDescOverrides = runtime.requireServiceMethod("runtimeState", "saveDescOverrides");
  const saveLegacyDescOverrides = runtime.requireServiceMethod("runtimeState", "saveLegacyDescOverrides");
  const activateDescriptionOverridesForData = runtime.requireServiceMethod("runtimeState", "activateDescriptionOverridesForData");
  const buildPerformCallPathRegistry = runtime.requireServiceMethod("performSources", "buildPerformCallPathRegistry");
  const buildRenderableObjects = runtime.requireServiceMethod("performSources", "buildRenderableObjects");
  const resetTemplateVirtualState = runtime.requireServiceMethod("template", "resetTemplateVirtualState");
  const refreshTemplateGuiFilterTypes = runtime.requireServiceMethod("template", "refreshTemplateGuiFilterTypes");
  const resetTemplateSelectionStateMain = runtime.requireServiceMethod("template", "resetTemplateSelectionStateMain");
  const renderActiveRightPanel = runtime.requireServiceMethod("uiNavigation", "renderActiveRightPanel");


  function isDeclLikeRecordForSynthetic(decl) {
    return Boolean(decl)
      && typeof decl === "object"
      && typeof decl.objectType === "string"
      && typeof decl.name === "string";
  }



  function normalizeDeclKeyTokenForSynthetic(value) {
    return String(value || "").trim().toUpperCase();
  }



  function makeDeclScopeNameKeyForSynthetic(scopeLabel, name) {
    const scope = normalizeDeclKeyTokenForSynthetic(scopeLabel);
    const declName = normalizeDeclKeyTokenForSynthetic(name);
    if (!scope || !declName) {
      return "";
    }
    return `${scope}:${declName}`;
  }



  function extractStructFieldRefForSynthetic(rawValue) {
    const text = String(rawValue || "").trim();
    if (!text) {
      return null;
    }

    const matches = text.matchAll(/(^|[^A-Za-z0-9_<>])((?:<[^<>]+>|[A-Za-z_][A-Za-z0-9_]*)-[A-Za-z_][A-Za-z0-9_]*(?:-[A-Za-z_][A-Za-z0-9_]*)*)/g);
    let fullRef = "";
    for (const match of matches) {
      const candidate = String(match[2] || "").trim();
      if (candidate && replaceIdentifiersOutsideLiterals(text, { [candidate.toUpperCase()]: "" }) !== text) {
        fullRef = candidate;
        break;
      }
    }
    if (!fullRef) {
      return null;
    }
    const dash = fullRef.indexOf("-");
    if (dash <= 0 || dash >= fullRef.length - 1) {
      return null;
    }

    const structName = fullRef.slice(0, dash).trim();
    const fieldPath = fullRef.slice(dash + 1).trim();
    if (!structName || !fieldPath) {
      return null;
    }

    // `FIELD-SYMBOL(...)` is an inline declaration spelling, not a
    // `FIELD-SYMBOL` structure reference. Treat malformed non-angle syntax
    // as an ordinary unresolved value so it does not become a fake field.
    if (normalizeDeclKeyTokenForSynthetic(structName) === "FIELD"
      && normalizeDeclKeyTokenForSynthetic(fieldPath) === "SYMBOL"
      && /\bFIELD-SYMBOL\s*\(/i.test(text)) {
      return null;
    }

    const structUpper = normalizeDeclKeyTokenForSynthetic(structName);
    // System fields are not structure declarations in the Viewer catalog.
    if (structUpper === "SY") {
      return null;
    }

    return { fullRef, structName, fieldPath, structUpper };
  }



  function collectScopeHintsFromObjectForSynthetic(obj) {
    const hints = new Set();
    if (!obj || typeof obj !== "object") {
      return hints;
    }

    const addScope = (decl) => {
      if (!isDeclLikeRecordForSynthetic(decl)) {
        return;
      }
      const scope = String(decl.scopeLabel || "").trim();
      if (scope) {
        hints.add(scope);
      }
    };

    const values = obj.values && typeof obj.values === "object" ? obj.values : null;
    if (values) {
      for (const entryOrList of Object.values(values)) {
        const list = Array.isArray(entryOrList) ? entryOrList : [entryOrList];
        for (const entry of list) {
          if (!entry || typeof entry !== "object") {
            continue;
          }
          addScope(entry.decl);
        }
      }
    }

    const extras = obj.extras && typeof obj.extras === "object" ? obj.extras : null;
    if (!extras) {
      return hints;
    }

    const addFromAssignSections = (container, sections) => {
      for (const sectionName of sections) {
        const list = container && Array.isArray(container[sectionName]) ? container[sectionName] : [];
        for (const entry of list) {
          if (!entry || typeof entry !== "object") {
            continue;
          }
          addScope(entry.valueDecl);
          const origins = Array.isArray(entry.originDecls) ? entry.originDecls : [];
          for (const origin of origins) {
            addScope(origin);
          }
        }
      }
    };

    if (extras.callFunction) {
      addFromAssignSections(extras.callFunction, ["exporting", "importing", "changing", "tables", "exceptions"]);
    }
    if (extras.callMethod) {
      addFromAssignSections(extras.callMethod, ["exporting", "importing", "changing", "receiving", "exceptions"]);
    }
    if (extras.performCall) {
      addFromAssignSections(extras.performCall, ["using", "changing", "tables"]);
    }

    if (extras.form && Array.isArray(extras.form.params)) {
      for (const param of extras.form.params) {
        const origins = param && Array.isArray(param.originDecls) ? param.originDecls : [];
        for (const origin of origins) {
          addScope(origin);
        }
      }
    }

    const conditionContainers = [];
    if (extras.ifCondition && Array.isArray(extras.ifCondition.conditions)) {
      conditionContainers.push(extras.ifCondition.conditions);
    }
    if (extras.select) {
      if (Array.isArray(extras.select.whereConditions)) {
        conditionContainers.push(extras.select.whereConditions);
      }
      if (Array.isArray(extras.select.havingConditions)) {
        conditionContainers.push(extras.select.havingConditions);
      }
    }
    for (const key of ["readTable", "loopAtItab", "modifyItab", "deleteItab"]) {
      if (extras[key] && Array.isArray(extras[key].conditions)) {
        conditionContainers.push(extras[key].conditions);
      }
    }

    for (const conditions of conditionContainers) {
      for (const clause of conditions) {
        if (!clause || typeof clause !== "object") {
          continue;
        }
        addScope(clause.leftOperandDecl);
        addScope(clause.rightOperandDecl);
        addScope(clause.lowerOperandDecl);
        addScope(clause.upperOperandDecl);
      }
    }

    return hints;
  }



  function sanitizeDeclSyntheticIdToken(value) {
    return String(value || "")
      .trim()
      .replace(/\s+/g, "_")
      .replace(/[^A-Za-z0-9_:\-./[\]#]/g, "_")
      .toUpperCase();
  }



  function pickStructBaseDeclForSynthetic(candidate, context, index) {
    if (!candidate || !candidate.structUpper || !index || !(index.byNameUpper instanceof Map)) {
      return null;
    }

    const candidates = index.byNameUpper.get(candidate.structUpper) || [];
    const usableCandidates = candidates.filter((decl) => {
      const objectType = normalizeDeclKeyTokenForSynthetic(decl && decl.objectType);
      const scopeId = Number(decl && decl.scopeId) || 0;
      return objectType !== "STRUCT_FIELD"
        && objectType !== "PATH_DECL"
        && objectType !== "SYSTEM"
        && (!scopeId || (context && context.scopeIds instanceof Set && context.scopeIds.has(scopeId)));
    });
    if (!usableCandidates.length) {
      return null;
    }

    const activeScopeIds = context && context.scopeIds instanceof Set
      ? context.scopeIds
      : new Set();
    const contextScopeLabel = normalizeDeclKeyTokenForSynthetic(context && context.scopeLabel);
    const preferredScopes = contextScopeLabel && contextScopeLabel !== "UNKNOWN"
      ? [
        String(context.scopeLabel || "").trim(),
        String(context.signatureScopeLabel || "").trim(),
        String(context.classScopeLabel || "").trim()
      ].filter(Boolean)
      : context && context.scopeHints instanceof Set
        ? Array.from(context.scopeHints.values()).map((value) => String(value || "").trim()).filter(Boolean)
        : [];
    const hasKnownScope = Array.from(activeScopeIds).some((scopeId) => Number(scopeId) > 0)
      || preferredScopes.length > 0
      || (contextScopeLabel && contextScopeLabel !== "UNKNOWN");
    const hasNonGlobalCandidate = usableCandidates.some((decl) => {
      const scopeId = Number(decl && decl.scopeId) || 0;
      const scopeLabel = normalizeDeclKeyTokenForSynthetic(decl && decl.scopeLabel);
      return scopeId > 0 || (scopeLabel && scopeLabel !== "GLOBAL");
    });
    // A legacy JSON object can omit parent/scope metadata. If the same root
    // name exists in a local scope and globally, do not silently bind the use
    // to the global declaration; retain it as an unknown-source use instead.
    if (!hasKnownScope && hasNonGlobalCandidate) {
      return null;
    }

    const preferredScopeSet = new Set(preferredScopes.map((value) => normalizeDeclKeyTokenForSynthetic(value)));
    const usageFile = context ? String(context.file || "").trim() : "";
    const usageLine = context ? (Number(context.lineStart) || 0) : 0;

    const scoreCandidate = (decl) => {
      const declScope = normalizeDeclKeyTokenForSynthetic(decl.scopeLabel);
      const declFile = String(decl.file || "").trim();
      const declLine = Number(decl.lineStart || 0) || 0;

      let score = 0;
      if (preferredScopeSet.size && preferredScopeSet.has(declScope)) {
        score += 1000000;
      }
      if (usageFile && declFile && usageFile === declFile) {
        score += 100000;
      }
      if (usageLine > 0 && declLine > 0) {
        if (declLine <= usageLine) {
          score += 10000;
          score += Math.max(0, 5000 - Math.abs(usageLine - declLine));
        } else {
          score += Math.max(0, 1000 - Math.abs(usageLine - declLine));
        }
      }
      return score;
    };

    let best = null;
    let bestScore = Number.NEGATIVE_INFINITY;
    for (const decl of usableCandidates) {
      const score = scoreCandidate(decl);
      if (score > bestScore) {
        best = decl;
        bestScore = score;
      }
    }
    return best;
  }



  function createSyntheticStructFieldDecl(baseDecl, candidate, context) {
    if (!isDeclLikeRecordForSynthetic(baseDecl) || !candidate) {
      return null;
    }

    const scopeLabel = String(baseDecl.scopeLabel || "").trim();
    if (!scopeLabel) {
      return null;
    }

    const fullRef = String(candidate.fullRef || "").trim();
    const fieldPath = String(candidate.fieldPath || "").trim();
    if (!fullRef || !fieldPath) {
      return null;
    }

    const idScope = sanitizeDeclSyntheticIdToken(scopeLabel) || "NO_SCOPE";
    const idStruct = sanitizeDeclSyntheticIdToken(baseDecl.name || candidate.structName || "") || "STRUCT";
    const idField = sanitizeDeclSyntheticIdToken(fieldPath) || "FIELD";
    const usageFile = context ? String(context.file || "").trim() : "";
    const usageLine = context ? (Number(context.lineStart) || 0) : 0;

    return {
      id: `SYNTH:STRUCT_FIELD:${idScope}:${idStruct}:${idField}`,
      objectType: "STRUCT_FIELD",
      name: fullRef,
      file: String(usageFile || baseDecl.file || ""),
      lineStart: Number(usageLine || baseDecl.lineStart) || null,
      raw: String(baseDecl.raw || ""),
      comment: "",
      scopeId: Number(baseDecl.scopeId || 0) || 0,
      scopeLabel,
      scopeType: String(baseDecl.scopeType || ""),
      scopeName: String(baseDecl.scopeName || ""),
      structId: baseDecl.id || null,
      structName: String(baseDecl.name || candidate.structName || ""),
      structObjectType: String(baseDecl.objectType || "STRUCT"),
      structSourceRange: baseDecl.sourceRange,
      structLineStart: Number(baseDecl.lineStart || 0) || null,
      structRaw: String(baseDecl.raw || ""),
      structComment: String(baseDecl.comment || ""),
      traceFile: usageFile || "",
      traceLineStart: usageLine || null,
      fieldPath,
      syntheticUse: true,
      sourceUnknown: false,
      synthetic: true
    };
  }



  function getSyntheticContextScope(context) {
    const scopeLabel = String(context && context.scopeLabel || "").trim();
    if (scopeLabel) {
      return {
        scopeLabel,
        scopeType: String(context && context.scopeType || "").trim() || (scopeLabel.toUpperCase() === "GLOBAL" ? "GLOBAL" : "UNKNOWN"),
        scopeName: String(context && context.scopeName || "").trim()
      };
    }
    return { scopeLabel: "GLOBAL", scopeType: "GLOBAL", scopeName: "" };
  }



  function createSyntheticStructFieldUseDecl(candidate, context) {
    if (!candidate || !candidate.fullRef || !candidate.fieldPath) {
      return null;
    }
    const scope = getSyntheticContextScope(context);
    const idScope = sanitizeDeclSyntheticIdToken(scope.scopeLabel) || "UNKNOWN";
    const idStruct = sanitizeDeclSyntheticIdToken(candidate.structName) || "STRUCT";
    const idField = sanitizeDeclSyntheticIdToken(candidate.fieldPath) || "FIELD";
    const usageFile = String(context && context.file || "").trim();
    const usageLine = Number(context && context.lineStart || 0) || null;
    return {
      id: `SYNTH:STRUCT_FIELD:USE:${idScope}:${idStruct}:${idField}`,
      objectType: "STRUCT_FIELD",
      name: String(candidate.fullRef),
      file: usageFile,
      lineStart: usageLine,
      raw: String(context && context.raw || ""),
      comment: "",
      scopeId: 0,
      scopeLabel: scope.scopeLabel,
      scopeType: scope.scopeType,
      scopeName: scope.scopeName,
      structId: null,
      structName: String(candidate.structName),
      structObjectType: "UNKNOWN",
      structLineStart: null,
      structRaw: "",
      structComment: "",
      traceFile: usageFile,
      traceLineStart: usageLine,
      fieldPath: String(candidate.fieldPath),
      syntheticUse: true,
      sourceUnknown: true,
      synthetic: true
    };
  }



  function buildSyntheticDeclIndex(data) {
    const byNameUpper = new Map();
    const byScopeName = new Map();
    const sourceDecls = [];

    const pushDecl = (decl) => {
      if (!isDeclLikeRecordForSynthetic(decl)) {
        return;
      }
      sourceDecls.push(decl);
    };

    if (data && Array.isArray(data.decls)) {
      for (const decl of data.decls) {
        pushDecl(decl);
      }
    }

    if (data && Array.isArray(data.objects) && typeof walkObjects === "function") {
      walkObjects(data.objects, (obj) => {
        if (!obj || typeof obj !== "object") {
          return;
        }
        const values = obj.values && typeof obj.values === "object" ? obj.values : null;
        if (values) {
          for (const entryOrList of Object.values(values)) {
            const list = Array.isArray(entryOrList) ? entryOrList : [entryOrList];
            for (const entry of list) {
              if (!entry || typeof entry !== "object") {
                continue;
              }
              pushDecl(entry.decl);
            }
          }
        }
      });
    }

    const addToMaps = (decl) => {
      const nameUpper = normalizeDeclKeyTokenForSynthetic(decl.name);
      if (nameUpper) {
        if (!byNameUpper.has(nameUpper)) {
          byNameUpper.set(nameUpper, []);
        }
        const list = byNameUpper.get(nameUpper);
        if (!list.includes(decl)) {
          list.push(decl);
        }
      }

      const key = makeDeclScopeNameKeyForSynthetic(decl.scopeLabel, decl.name);
      if (key && !byScopeName.has(key)) {
        byScopeName.set(key, decl);
      }
    };

    for (const decl of sourceDecls) {
      addToMaps(decl);
    }

    return { byNameUpper, byScopeName };
  }



  function ensureSyntheticStructFieldDeclForEntry(entry, options, index, createdDecls) {
    if (!entry || typeof entry !== "object" || !options || !index) {
      return false;
    }

    const targetProp = String(options.targetProp || "decl");
    const currentDecl = entry[targetProp];
    const currentDeclType = String(currentDecl && currentDecl.objectType || "").trim().toUpperCase();
    if (currentDeclType === "STRUCT_FIELD" && ["METHOD_PARAM", "FUNCTION_PARAM"].includes(currentDecl.structObjectType)
      && index.byScopeName.has(makeDeclScopeNameKeyForSynthetic(currentDecl.scopeLabel, currentDecl.name))) {
      return false;
    }
    const replaceableConditionPlaceholder = (
      (targetProp === "leftOperandDecl" || targetProp === "rightOperandDecl")
      && currentDeclType === "CONDITION_VALUE"
    );
    if (isDeclLikeRecordForSynthetic(currentDecl) && !replaceableConditionPlaceholder && currentDeclType !== "STRUCT_FIELD") {
      return false;
    }

    const sourceKeys = Array.isArray(options.sourceKeys) && options.sourceKeys.length
      ? options.sourceKeys
      : ["declRef", "value", "name"];
    let candidate = null;
    for (const key of sourceKeys) {
      candidate = extractStructFieldRefForSynthetic(entry[key]);
      if (candidate) {
        break;
      }
    }
    if (!candidate) {
      return false;
    }

    const baseDecl = pickStructBaseDeclForSynthetic(candidate, options.context, index);
    const unknownScope = getSyntheticContextScope(options.context);
    const scopeNameKey = makeDeclScopeNameKeyForSynthetic(
      baseDecl ? baseDecl.scopeLabel : unknownScope.scopeLabel,
      candidate.fullRef
    );
    if (!scopeNameKey) {
      return false;
    }

    let fieldDecl = index.byScopeName.get(scopeNameKey) || null;
    // A pre-existing STRUCT_FIELD can be the parser's global guess for a
    // scoped use. Only reuse it when the resolved scope agrees; otherwise
    // create a scope-specific synthetic use below.
    if (fieldDecl && baseDecl && normalizeDeclKeyTokenForSynthetic(fieldDecl.scopeLabel)
      !== normalizeDeclKeyTokenForSynthetic(baseDecl.scopeLabel)) {
      fieldDecl = null;
    }
    if (!fieldDecl) {
      fieldDecl = baseDecl
        ? createSyntheticStructFieldDecl(baseDecl, candidate, options.context)
        : createSyntheticStructFieldUseDecl(candidate, options.context);
      if (!fieldDecl) {
        return false;
      }
      index.byScopeName.set(scopeNameKey, fieldDecl);

      const nameUpper = normalizeDeclKeyTokenForSynthetic(fieldDecl.name);
      if (nameUpper) {
        if (!index.byNameUpper.has(nameUpper)) {
          index.byNameUpper.set(nameUpper, []);
        }
        index.byNameUpper.get(nameUpper).push(fieldDecl);
      }
      if (Array.isArray(createdDecls)) {
        createdDecls.push(fieldDecl);
      }
    }

    entry[targetProp] = fieldDecl;

    if (targetProp === "decl" && !String(entry.declRef || "").trim()) {
      entry.declRef = candidate.fullRef;
    }
    if (targetProp === "valueDecl" && !String(entry.valueRef || "").trim()) {
      entry.valueRef = candidate.fullRef;
    }
    if (targetProp === "leftOperandDecl" && !String(entry.leftOperandRef || "").trim()) {
      entry.leftOperandRef = candidate.fullRef;
    }
    if (targetProp === "rightOperandDecl" && !String(entry.rightOperandRef || "").trim()) {
      entry.rightOperandRef = candidate.fullRef;
    }

    return true;
  }



  function augmentSyntheticStructFieldDecls(data) {
    if (!data || typeof data !== "object" || !Array.isArray(data.objects)) {
      return 0;
    }

    const index = buildSyntheticDeclIndex(data);
    const createdDecls = [];
    const objectsById = new Map();
    const classIdsByName = new Map();
    const methodSignatureIds = new Map();
    for (const decl of data.decls || []) {
      if (decl.objectType === "METHOD_PARAM") methodSignatureIds.set(decl.scopeLabel.toUpperCase(), decl.scopeId);
    }
    walkObjects(data.objects, (obj) => {
      if (obj && obj.id) {
        objectsById.set(String(obj.id), obj);
      }
      if (obj && String(obj.objectType || "").trim().toUpperCase() === "CLASS") {
        const className = String(
          obj.values && obj.values.name && obj.values.name.value
            || obj.name
            || ""
        ).trim().toUpperCase();
        if (className) {
          if (!classIdsByName.has(className)) {
            classIdsByName.set(className, new Set());
          }
          classIdsByName.get(className).add(Number(obj.id) || 0);
        }
      }
    });
    const collectScopeIds = (obj) => {
      const scopeIds = new Set([0]);
      let current = obj;
      while (current) {
        if (["FORM", "METHOD", "FUNCTION", "CLASS"].includes(String(current.objectType || "").toUpperCase()) && current.id) {
          scopeIds.add(Number(current.id));
          if (String(current.objectType || "").trim().toUpperCase() === "CLASS") {
            const className = String(
              current.values && current.values.name && current.values.name.value
                || current.name
                || ""
            ).trim().toUpperCase();
            for (const classId of classIdsByName.get(className) || []) {
              if (classId) {
                scopeIds.add(classId);
              }
            }
          }
        }
        current = current.parent !== null && current.parent !== undefined
          ? objectsById.get(String(current.parent))
          : null;
      }
      return scopeIds;
    };
    const collectScopeMeta = (obj) => {
      let current = obj;
      let classScopeLabel = "";
      while (current) {
        const objectType = String(current.objectType || "").trim().toUpperCase();
        if (["FORM", "METHOD", "FUNCTION", "CLASS"].includes(objectType)) {
          const scopeName = String(
            current.scopeName
              || (current.extras && current.extras.form && current.extras.form.name)
              || (current.extras && current.extras.methodSignature && current.extras.methodSignature.name)
              || current.values?.name?.value
              || ""
          ).trim();
          const scopeLabel = String(current.scopeLabel || (
            objectType === "FORM" && scopeName ? `FORM:${scopeName}` : `${objectType}:${scopeName}`
          ) || "").trim();
          if (objectType === "CLASS") {
            classScopeLabel = scopeLabel;
            return { scopeLabel, scopeType: objectType, scopeName, classScopeLabel };
          }
          if (!classScopeLabel && objectType === "METHOD") {
            let ancestor = current.parent !== null && current.parent !== undefined
              ? objectsById.get(String(current.parent))
              : null;
            while (ancestor) {
              if (String(ancestor.objectType || "").trim().toUpperCase() === "CLASS") {
                const ancestorName = String(
                  ancestor.values && ancestor.values.name && ancestor.values.name.value
                    || ancestor.name
                    || ""
                ).trim();
                classScopeLabel = `CLASS:${ancestorName}`;
                break;
              }
              ancestor = ancestor.parent !== null && ancestor.parent !== undefined
                ? objectsById.get(String(ancestor.parent))
                : null;
            }
          }
          return { scopeLabel, scopeType: objectType, scopeName, classScopeLabel };
        }
        current = current.parent !== null && current.parent !== undefined
          ? objectsById.get(String(current.parent))
          : null;
      }
      return { scopeLabel: "GLOBAL", scopeType: "GLOBAL", scopeName: "", classScopeLabel: "" };
    };

    const processAssignSections = (container, sections, context) => {
      for (const sectionName of sections) {
        const list = container && Array.isArray(container[sectionName]) ? container[sectionName] : [];
        for (const entry of list) {
          if (!entry || typeof entry !== "object") {
            continue;
          }
          ensureSyntheticStructFieldDeclForEntry(entry, {
            targetProp: "valueDecl",
            sourceKeys: ["valueRef", "declRef", "value", "name"],
            context
          }, index, createdDecls);
        }
      }
    };

    const processConditionList = (conditions, context) => {
      const list = Array.isArray(conditions) ? conditions : [];
      for (const clause of list) {
        if (!clause || typeof clause !== "object") {
          continue;
        }
        ensureSyntheticStructFieldDeclForEntry(clause, {
          targetProp: "leftOperandDecl",
          sourceKeys: ["leftOperandRef", "leftOperand"],
          context
        }, index, createdDecls);
        ensureSyntheticStructFieldDeclForEntry(clause, {
          targetProp: "rightOperandDecl",
          sourceKeys: ["rightOperandRef", "rightOperand"],
          context
        }, index, createdDecls);
        for (const operandKey of ["lowerOperand", "upperOperand"]) {
          ensureSyntheticStructFieldDeclForEntry(clause, {
            targetProp: `${operandKey}Decl`,
            sourceKeys: [`${operandKey}Ref`, operandKey],
            context
          }, index, createdDecls);
        }
      }
    };

    if (typeof walkObjects === "function") {
      walkObjects(data.objects, (obj) => {
        if (!obj || typeof obj !== "object") {
          return;
        }

        const scopeMeta = collectScopeMeta(obj);
        const scopeIds = collectScopeIds(obj);
        const signatureScopeLabel = scopeMeta.scopeType === "METHOD"
          ? `METHODSIG:${scopeMeta.classScopeLabel.slice("CLASS:".length)}=>${scopeMeta.scopeName}`.toUpperCase() : "";
        if (methodSignatureIds.has(signatureScopeLabel)) scopeIds.add(methodSignatureIds.get(signatureScopeLabel));
        const context = {
          file: String(obj.file || ""),
          lineStart: Number(obj.lineStart || 0) || 0,
          scopeHints: collectScopeHintsFromObjectForSynthetic(obj),
          scopeIds,
          signatureScopeLabel,
          scopeLabel: scopeMeta.scopeLabel,
          scopeType: scopeMeta.scopeType,
          scopeName: scopeMeta.scopeName,
          classScopeLabel: scopeMeta.classScopeLabel
        };

        const values = obj.values && typeof obj.values === "object" ? obj.values : null;
        if (values) {
          for (const entryOrList of Object.values(values)) {
            const list = Array.isArray(entryOrList) ? entryOrList : [entryOrList];
            for (const entry of list) {
              if (!entry || typeof entry !== "object") {
                continue;
              }
              ensureSyntheticStructFieldDeclForEntry(entry, {
                targetProp: "decl",
                sourceKeys: ["declRef", "value", "name"],
                context
              }, index, createdDecls);
            }
          }
        }

        const extras = obj.extras && typeof obj.extras === "object" ? obj.extras : null;
        if (!extras) {
          return;
        }

        if (extras.callFunction) {
          processAssignSections(extras.callFunction, ["exporting", "importing", "changing", "tables", "exceptions"], context);
        }
        if (extras.callMethod) {
          processAssignSections(extras.callMethod, ["exporting", "importing", "changing", "receiving", "exceptions"], context);
        }
        if (extras.performCall) {
          processAssignSections(extras.performCall, ["using", "changing", "tables"], context);
        }

        if (extras.ifCondition) {
          processConditionList(extras.ifCondition.conditions, context);
        }

        if (extras.select) {
          processConditionList(extras.select.whereConditions, context);
          processConditionList(extras.select.havingConditions, context);
        }

        for (const key of ["readTable", "loopAtItab", "modifyItab", "deleteItab"]) {
          if (extras[key]) {
            processConditionList(extras[key].conditions, context);
          }
        }
      });
    }

    if (!Array.isArray(data.decls)) {
      data.decls = [];
    }
    for (const decl of createdDecls) {
      data.decls.push(decl);
    }

    return createdDecls.length;
  }



  function clearParsedResultAfterFailure(message) {
    state.data = null;
    state.renderObjects = [];
    state.performSourceRegistry = null;
    state.templatePreviewCache = null;
    resetTemplateSelectionStateMain();
    state.selectedDeclKey = "";
    runtime.services.uiNavigation.refreshDeclarationCues();

    if (typeof resetTemplateVirtualState === "function") {
      resetTemplateVirtualState();
    }

    setTemplatePreviewMessage("No data loaded.");
    if (typeof renderDeclDescPanelUi === "function") {
      renderDeclDescPanelUi();
    }
    refreshTemplateGuiFilterTypes();
    refreshInputGutterTargets();
    setError(message);
  }



  function parseFromTextarea(fileName) {
    state.parsedAbapSource = null;
    runtime.services.uiNavigation.hideDeclarationPreview();
    const content = els.inputText.value || "";
    const trimmed = content.trim();
    const isJsonInput = (trimmed.startsWith("{") || trimmed.startsWith("[")) && trimmed.length > 1;
    state.inputMode = isJsonInput ? "json" : "abap";
    rebuildInputGutter();
    state.inputLineOffsets = computeLineOffsets(content);
    if (!trimmed) {
      clearParsedResultAfterFailure("Input is empty.");
      return;
    }

    if (isJsonInput) {
      try {
        const json = JSON.parse(trimmed);
        const parsed = normalizeParsedJson(json);
        if (!parsed) {
          throw new Error("JSON parsed, but shape is not { file, objects[] } or objects[].");
        }
        state.data = parsed;
      } catch (err) {
        clearParsedResultAfterFailure(`JSON parse error: ${err && err.message ? err.message : err}`);
        return;
      }
    } else {
      if (!window.AbapParser || typeof window.AbapParser.parseAbapText !== "function") {
        clearParsedResultAfterFailure("AbapParser not loaded.");
        return;
      }

      try {
        const configs = typeof window.AbapParser.getConfigs === "function" ? window.AbapParser.getConfigs() : [];
        state.data = window.AbapParser.parseAbapText(content, configs, fileName || "");
      } catch (err) {
        clearParsedResultAfterFailure(`Parse error: ${err && err.message ? err.message : err}`);
        return;
      }
    }

    if (!isJsonInput) state.parsedAbapSource = content;
    activateDescriptionOverridesForData(state.data);
    augmentSyntheticStructFieldDecls(state.data);
    rebuildConstantInitializerIndex(state.data);
    if (migrateScopedDescriptionOverrides(state.data && state.data.decls) && saveDescOverrides()) {
      saveLegacyDescOverrides();
    }

    resetTemplateSelectionStateMain();
    state.performSourceRegistry = buildPerformCallPathRegistry(state.data && state.data.objects,
      content === constants.SAMPLE_ABAP && fileName === "sample.abap");
    if (runtime.services.descriptions.migrateSampleCallOverrides(state.descOverrides, state.performSourceRegistry)) {
      saveDescOverrides();
    }
    state.renderObjects = buildRenderableObjects(state.data && state.data.objects, {
      ...RENDER_TREE_OPTIONS,
      performSourceRegistry: state.performSourceRegistry
    });
    refreshTemplateGuiFilterTypes();
    setError("");
    renderActiveRightPanel();
  }

  runtime.registerService("parserController", {
    createSyntheticStructFieldDecl,
    parseFromTextarea
  });
})(window);
