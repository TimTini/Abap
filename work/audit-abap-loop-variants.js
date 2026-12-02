"use strict";

const fs = require("fs");
const path = require("path");
const { parseAbapText, parseAbapTextDetailed } = require("../shared/abap-parser.js");
const { loadConfigs } = require("../tests/helpers/config-loader.js");

const repoRoot = path.resolve(__dirname, "..");
const configs = loadConfigs(path.join(repoRoot, "configs"));
const outputPath = path.join(__dirname, "abap-loop-variants.json");

const officialSources = [
  {
    topic: "LOOP AT itab variants",
    url: "https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/abaploop_at_itab_variants.html",
    claims: ["line loop and group loop are the two syntax forms", "result/condition, GROUP BY, ordering, WITHOUT MEMBERS and group_result are distinct parts"]
  },
  {
    topic: "LOOP AT itab group key",
    url: "https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-itab-group-key",
    claims: ["group key may be a data object or a structured key", "GROUP SIZE and GROUP INDEX are optional key components"]
  },
  {
    topic: "LOOP AT GROUP and grouping",
    url: "https://help.sap.com/docs/abap-cloud/abap-keyword/itab-grouping-internal-tables-step-by-step",
    claims: ["LOOP AT GROUP is the member-loop form", "GROUP BY can use representative binding and a nested member loop"]
  },
  {
    topic: "obsolete short forms",
    url: "https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/read-loop-insert-collect-append-modify-delete-short-forms",
    claims: ["LOOP AT itab without an explicit result is an obsolete header-line short form", "the short form is forbidden in classes and relies on a standard table header line"]
  },
  {
    topic: "dynpro LOOP WITH CONTROL",
    url: "https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/dynploop",
    claims: ["LOOP WITH CONTROL is dynpro flow logic", "LOOP without WITH CONTROL is obsolete standalone step-loop syntax"]
  },
  {
    topic: "LOOP AT SCREEN",
    url: "https://help.sap.com/docs/ABAP_PLATFORM_NEW/f68e489816e043f1add91d69a6842931/4a3a2ef94275044ee10000000a421937.html?locale=en-US&version=LATEST",
    claims: ["LOOP AT SCREEN is its own statement", "the current SAP examples also use LOOP AT SCREEN INTO DATA(wa); do not treat SCREEN as an always-no-additions form"]
  },
  {
    topic: "LOOP AT step size",
    url: "https://help.sap.com/docs/abap-cloud/abap-keyword/itab-loop-with-step-size",
    claims: ["LOOP AT supports STEP additions", "STEP is a distinct operand in addition to range and WHERE processing"]
  },
  {
    topic: "LOOP AT mesh_path",
    url: "https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-mesh-path?locale=en-US&state=PRODUCTION&version=latest",
    claims: ["LOOP AT mesh_path result is a valid ABAP form", "mesh-association brackets may carry USING KEY and WHERE conditions"]
  },
  {
    topic: "dynamic WHERE",
    url: "https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/abaploop_at_itab_variants.html",
    claims: ["the LOOP condition grammar allows log_exp or cond_syntax", "a parenthesized data object is distinct from a statically parsed condition"]
  }
];

const variants = [
  { id: "line-into", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa.", expected: ["itab", "into"] },
  { id: "line-assigning", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab ASSIGNING <fs>.", expected: ["itab", "assigning"] },
  { id: "line-reference-into", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab REFERENCE INTO dref.", expected: ["itab", "refInto"] },
  { id: "line-transporting-no-fields", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab TRANSPORTING NO FIELDS WHERE table_line > 0.", expected: ["itab", "where", "transportingNoFields"] },
  { id: "line-where", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa WHERE table_line > 0.", expected: ["itab", "into", "where", "conditions"] },
  { id: "line-dynamic-where", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa WHERE (cond).", expected: ["itab", "into", "where", "dynamicWhere"] },
  { id: "line-from-to", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa FROM 1 TO 2.", expected: ["itab", "into", "from", "to"] },
  { id: "line-step-negative", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa FROM 1 TO 5 STEP -1 WHERE table_line > 0.", expected: ["itab", "into", "from", "to", "step", "where", "conditions"] },
  { id: "line-step-positive", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa FROM 1 TO 5 STEP 2.", expected: ["itab", "into", "from", "to", "step"] },
  { id: "line-using-key", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa USING KEY key1.", expected: ["itab", "into", "usingKey"] },
  { id: "line-all-options", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO wa FROM 1 TO 2 USING KEY key1 WHERE table_line > 0.", expected: ["itab", "into", "from", "to", "usingKey", "where", "conditions"] },
  { id: "line-inline-into", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab INTO DATA(member).", expected: ["itab", "into"] },
  { id: "line-inline-assigning", classification: "valid-abap", family: "line", status: "current", source: "LOOP AT itab ASSIGNING FIELD-SYMBOL(<member>).", expected: ["itab", "assigning"] },
  { id: "group-representative", classification: "valid-abap", family: "group", status: "current", source: "LOOP AT itab INTO wa GROUP BY wa.", expected: ["itab", "into", "groupByRaw"] },
  { id: "group-assigned-key", classification: "valid-abap", family: "group", status: "current", source: "LOOP AT itab INTO wa GROUP BY wa ASSIGNING FIELD-SYMBOL(<group>).", expected: ["itab", "into", "groupByRaw", "groupResult"] },
  { id: "group-reference-key", classification: "valid-abap", family: "group", status: "current", source: "LOOP AT itab INTO wa GROUP BY wa REFERENCE INTO dref.", expected: ["itab", "into", "groupByRaw", "groupResult"] },
  { id: "group-structured-key", classification: "valid-abap", family: "group", status: "current", source: "LOOP AT itab INTO wa GROUP BY ( key1 = wa key2 = wa ) INTO DATA(group_key).", expected: ["itab", "into", "groupByRaw", "groupResult"] },
  { id: "group-order-without-members", classification: "valid-abap", family: "group", status: "current", source: "LOOP AT itab INTO wa GROUP BY wa DESCENDING AS TEXT WITHOUT MEMBERS.", expected: ["itab", "into", "groupByRaw", "groupOrder", "asText", "withoutMembers"] },
  { id: "group-index-size", classification: "valid-abap", family: "group", status: "current", source: "LOOP AT itab INTO wa GROUP BY ( key1 = wa group_index = GROUP INDEX group_size = GROUP SIZE ) WITHOUT MEMBERS INTO DATA(group_key).", expected: ["itab", "into", "groupByRaw", "groupResult", "groupIndex", "groupSize", "withoutMembers"] },
  { id: "member-loop-into", classification: "valid-abap-fragment", family: "member", status: "current", source: "LOOP AT GROUP wa INTO DATA(member).", expected: ["group", "into"], groupLoop: true, context: "Requires an enclosing LOOP AT ... GROUP BY that binds wa." },
  { id: "member-loop-assigning", classification: "valid-abap-fragment", family: "member", status: "current", source: "LOOP AT GROUP wa ASSIGNING FIELD-SYMBOL(<member>).", expected: ["group", "assigning"], groupLoop: true, context: "Requires an enclosing LOOP AT ... GROUP BY that binds wa." },
  { id: "member-loop-reference", classification: "valid-abap-fragment", family: "member", status: "current", source: "LOOP AT GROUP wa REFERENCE INTO dref.", expected: ["group", "refInto"], groupLoop: true, context: "Requires an enclosing LOOP AT ... GROUP BY that binds wa." },
  { id: "member-loop-where", classification: "valid-abap-fragment", family: "member", status: "current", source: "LOOP AT GROUP wa INTO DATA(member) WHERE table_line > 0.", expected: ["group", "into", "where", "conditions"], groupLoop: true, context: "Requires an enclosing LOOP AT ... GROUP BY that binds wa." },
  { id: "mesh-path-into", classification: "valid-abap-fragment", family: "mesh", status: "current", source: "LOOP AT mesh_path INTO wa.", expected: ["meshPath", "into"], context: "Requires a TYPES BEGIN OF MESH definition; this is an isolated syntax fragment." },
  { id: "mesh-path-association-where", classification: "valid-abap-fragment", family: "mesh", status: "current", source: "LOOP AT ls_mesh-head\\_item[ ls_head WHERE status = 'O' ] ASSIGNING <fs>.", expected: ["meshPath", "assigning"], context: "Requires a mesh declaration and association; this is the SAP mesh-path bracket syntax fragment." },
  { id: "screen", classification: "valid-abap-fragment", family: "screen", status: "special", source: "LOOP AT SCREEN.", expected: ["itab", "screenLoop"], context: "Requires dynpro/selection-screen processing context." },
  { id: "screen-into", classification: "valid-abap-fragment", family: "screen", status: "special", source: "LOOP AT SCREEN INTO DATA(screen_wa).", expected: ["itab", "into", "screenLoop"], context: "Official SAP examples use this form in selection-screen processing." },
  { id: "obsolete-header-line-short-form", classification: "obsolete-abap", family: "obsolete", status: "obsolete", source: "LOOP AT itab.", expected: ["itab", "obsoleteShortForm"] },
  { id: "obsolete-extract-loop", classification: "obsolete-abap", family: "obsolete", status: "obsolete", source: "LOOP.", expected: ["extractLoop"] },
  { id: "dynpro-with-control", classification: "dynpro-flow-logic", family: "dynpro", status: "special", source: "LOOP WITH CONTROL ctrl.", expected: ["controlName"], context: "Dynpro flow logic, not an ABAP source statement." },
  { id: "dynpro-at-cursor", classification: "dynpro-flow-logic", family: "dynpro", status: "special", source: "LOOP AT itab CURSOR top_line INTO wa FROM 1 TO 2 WITH CONTROL ctrl.", expected: ["itab", "cursor", "into", "from", "to", "controlName"], context: "Dynpro flow logic, not an ABAP source statement." },
  { id: "not-a-loop-at-group-statement", classification: "negative", family: "negative", status: "not-a-syntax-form", source: "AT GROUP wa.", expected: [], context: "Negative control: official member-loop spelling is LOOP AT GROUP." }
];

const officialExampleChecks = [
  { variantId: "line-step-negative", sourceUrl: "https://help.sap.com/docs/abap-cloud/abap-keyword/itab-loop-with-step-size", claim: "SAP STEP example shape" },
  { variantId: "line-dynamic-where", sourceUrl: "https://help.sap.com/docs/abap-cloud/abap-keywords/news-for-abap-release-9-13", claim: "LOOP WHERE log_exp|(cond_syntax) shape" },
  { variantId: "mesh-path-association-where", sourceUrl: "https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-mesh-path?locale=en-US&state=PRODUCTION&version=latest", claim: "LOOP AT mesh_path bracket association shape" },
  { variantId: "screen-into", sourceUrl: "https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/selection-screen-comment", claim: "LOOP AT SCREEN INTO DATA(screen_wa) example shape" },
  { variantId: "group-index-size", sourceUrl: "https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-itab-group-key", claim: "GROUP INDEX/GROUP SIZE with WITHOUT MEMBERS and group result" }
];

function buildSource(variant) {
  return [
    "DATA itab TYPE TABLE OF i.",
    "DATA wa TYPE i.",
    "DATA dref TYPE REF TO i.",
    "FIELD-SYMBOLS <fs> TYPE any.",
    variant.source,
    variant.source.startsWith("AT GROUP") || variant.source === "LOOP." || variant.source.startsWith("LOOP WITH CONTROL") ? "" : "ENDLOOP."
  ].filter(Boolean).join("\n");
}

function bool(value) {
  return Boolean(value);
}

function getLoopObject(parsed, source) {
  return parsed.objects.find((object) => object && object.raw === source)
    || parsed.objects.find((object) => object && object.raw && object.raw.startsWith(source.replace(/\.$/, "")));
}

function actualCapture(object, variant) {
  const extras = object && object.extras && object.extras.loopAtItab ? object.extras.loopAtItab : null;
  const values = object && object.values && typeof object.values === "object" ? object.values : {};
  const keywords = object && object.keywords && typeof object.keywords === "object" ? object.keywords : {};
  const raw = String(object && object.raw || variant.source);
  const flags = {
    isGroupLoop: bool(extras && extras.isGroupLoop),
    hasWhereRaw: bool(extras && extras.whereRaw),
    hasConditions: Array.isArray(extras && extras.conditions) && extras.conditions.length > 0,
    hasGroupByRaw: bool(extras && extras.groupByRaw),
    hasTransportingNoFields: /\bTRANSPORTING\s+NO\s+FIELDS\b/i.test(raw),
    hasCursor: /\bCURSOR\b/i.test(raw),
    hasAscending: /\bASCENDING\b/i.test(raw),
    hasDescending: /\bDESCENDING\b/i.test(raw),
    hasAsText: /\bAS\s+TEXT\b/i.test(raw),
    hasWithoutMembers: /\bWITHOUT\s+MEMBERS\b/i.test(raw),
    hasGroupIndex: /\bGROUP\s+INDEX\b/i.test(raw),
    hasGroupSize: /\bGROUP\s+SIZE\b/i.test(raw),
    isScreenLoop: String(extras && extras.itab || "").toUpperCase() === "SCREEN",
    isObsoleteShortForm: /^LOOP\s+AT\s+[^\s.]+\.?$/i.test(raw)
  };
  const paths = {
    "values.itab": bool(values.itab),
    "values.into": bool(values.into),
    "values.assigning": bool(values.assigning),
    "values.refInto": bool(values.refInto),
    "values.from": bool(values.from),
    "values.to": bool(values.to),
    "values.usingKey": bool(values.usingKey),
    "values.where": bool(values.where),
    "values.group": bool(values.group),
    "values.groupBy": bool(values.groupBy),
    "extras.loopAtItab.itab": bool(extras && extras.itab),
    "extras.loopAtItab.into": bool(extras && extras.into),
    "extras.loopAtItab.assigning": bool(extras && extras.assigning),
    "extras.loopAtItab.refInto": bool(extras && extras.refInto),
    "extras.loopAtItab.from": bool(extras && extras.from),
    "extras.loopAtItab.to": bool(extras && extras.to),
    "extras.loopAtItab.usingKey": bool(extras && extras.usingKey),
    "extras.loopAtItab.whereRaw": bool(extras && extras.whereRaw),
    "extras.loopAtItab.group": bool(extras && extras.group),
    "extras.loopAtItab.groupByRaw": bool(extras && extras.groupByRaw),
    "extras.loopAtItab.isGroupLoop": bool(extras && extras.isGroupLoop),
    "extras.loopAtItab.step": false,
    "keywords.transporting": bool(keywords.transporting),
    "keywords.cursor": bool(keywords.cursor),
    "keywords.ascending": bool(keywords.ascending),
    "keywords.descending": bool(keywords.descending),
    "keywords.as-text": bool(keywords["as-text"]),
    "keywords.without": bool(keywords.without),
    "keywords.members": bool(keywords.members)
  };
  return { raw, objectType: object && object.objectType || null, values, extras, keywords, flags, paths };
}

function assessExpected(actual, expected, variant) {
  const pathFor = {
    itab: "extras.loopAtItab.itab",
    into: "extras.loopAtItab.into",
    assigning: "extras.loopAtItab.assigning",
    refInto: "extras.loopAtItab.refInto",
    from: "extras.loopAtItab.from",
    to: "extras.loopAtItab.to",
    usingKey: "extras.loopAtItab.usingKey",
    where: "extras.loopAtItab.whereRaw",
    conditions: "extras.loopAtItab.conditions",
    group: "extras.loopAtItab.group",
    groupByRaw: "extras.loopAtItab.groupByRaw",
    groupResult: "no dedicated group-result path (generic INTO/ASSIGNING/REFERENCE capture is ambiguous)",
    meshPath: "no dedicated mesh-path path (captured as itab text)",
    dynamicWhere: "no dedicated dynamic-WHERE flag (captured as where text)",
    step: "no structured path",
    groupOrder: "keywords.ascending|keywords.descending",
    asText: "keywords.as-text",
    withoutMembers: "keywords.without+keywords.members",
    groupIndex: "groupByRaw only (no structured path)",
    groupSize: "groupByRaw only (no structured path)",
    transportingNoFields: "no structured path",
    screenLoop: "derived from extras.loopAtItab.itab",
    obsoleteShortForm: "no structured path",
    extractLoop: "no object",
    controlName: "no object",
    cursor: "no structured path"
  };
  return expected.map((name) => {
    let present = false;
    let evidence = pathFor[name] || "unknown";
    if (name === "conditions") present = bool(actual && actual.extras && actual.extras.conditions && actual.extras.conditions.length);
    else if (name === "groupOrder") present = bool(actual && (actual.keywords.ascending || actual.keywords.descending));
    else if (name === "asText") present = bool(actual && actual.keywords["as-text"]);
    else if (name === "withoutMembers") present = bool(actual && actual.keywords.without && actual.keywords.members);
    else if (name === "screenLoop") present = bool(actual && actual.flags.isScreenLoop);
    else if (name === "obsoleteShortForm") present = bool(actual && actual.flags.isObsoleteShortForm);
    else if (name === "extractLoop" || name === "controlName" || name === "groupResult" || name === "meshPath" || name === "dynamicWhere" || name === "step") present = false;
    else if (name === "cursor") present = bool(actual && actual.keywords.cursor);
    else if (actual && actual.paths) present = bool(actual.paths[evidence]);
    return { name, present, evidence };
  });
}

function compactObject(object) {
  if (!object) return null;
  const summarizeValue = (value) => {
    if (Array.isArray(value)) return value.map(summarizeValue);
    if (!value || typeof value !== "object") return value;
    return {
      name: value.name || "",
      value: value.value,
      label: value.label || "",
      declRef: value.declRef || null
    };
  };
  return {
    objectType: object.objectType,
    raw: object.raw,
    values: Object.fromEntries(Object.entries(object.values || {}).map(([key, value]) => [key, summarizeValue(value)])),
    extras: object.extras && object.extras.loopAtItab ? object.extras.loopAtItab : null,
    keywords: Object.keys(object.keywords || {})
  };
}

function auditVariant(variant) {
  const source = buildSource(variant);
  const detailed = parseAbapTextDetailed(source, configs, `loop-variant/${variant.id}.abap`);
  const object = getLoopObject(detailed, variant.source);
  const actual = actualCapture(object, variant);
  const checks = assessExpected(actual, variant.expected, variant);
  const missing = checks.filter((check) => !check.present);
  const parsed = Boolean(object);
  const structured = parsed && missing.length === 0;
  return {
    id: variant.id,
    classification: variant.classification,
    family: variant.family,
    status: variant.status,
    source: variant.source,
    context: variant.context || "Standalone ABAP parser fixture with minimal declarations.",
    parserStatus: parsed ? (structured ? "parsed-structured" : "parsed-partial") : "not-parsed",
    object: compactObject(object),
    actual: parsed ? actual : null,
    expected: variant.expected,
    checks,
    missing,
    diagnostics: (detailed.diagnostics || []).map((item) => ({ code: item.code, severity: item.severity, message: item.message }))
  };
}

function collectRepoLoops() {
  const roots = [path.join(repoRoot, "examples"), path.join(repoRoot, "tests", "fixtures")];
  const files = [];
  const walk = (root) => {
    if (!fs.existsSync(root)) return;
    for (const entry of fs.readdirSync(root, { withFileTypes: true })) {
      const full = path.join(root, entry.name);
      if (entry.isDirectory()) walk(full);
      else if (entry.isFile() && entry.name.endsWith(".abap")) files.push(full);
    }
  };
  roots.forEach(walk);
  files.sort();
  const rows = [];
  for (const file of files) {
    const parsed = parseAbapText(fs.readFileSync(file, "utf8"), configs, path.relative(repoRoot, file));
    const objects = [];
    const visit = (object) => {
      if (!object || typeof object !== "object") return;
      objects.push(object);
      for (const child of Array.isArray(object.children) ? object.children : []) visit(child);
    };
    for (const object of parsed.objects) visit(object);
    for (const object of objects.filter((item) => item.objectType === "LOOP_AT_ITAB")) {
      const loop = object.extras && object.extras.loopAtItab ? object.extras.loopAtItab : {};
      rows.push({
        file: path.relative(repoRoot, file).replace(/\\/g, "/"),
        lineStart: object.lineStart,
        raw: object.raw,
        isGroupLoop: Boolean(loop.isGroupLoop),
        isScreenLoop: String(loop.itab || "").toUpperCase() === "SCREEN",
        captures: {
          itab: loop.itab || "",
          into: loop.into || "",
          assigning: loop.assigning || "",
          refInto: loop.refInto || "",
          from: loop.from || "",
          to: loop.to || "",
          usingKey: loop.usingKey || "",
          group: loop.group || "",
          groupByRaw: loop.groupByRaw || "",
          whereRaw: loop.whereRaw || "",
          conditions: Array.isArray(loop.conditions) ? loop.conditions.length : 0
        }
      });
    }
  }
  return rows;
}

function countBy(rows, key) {
  return rows.reduce((result, row) => {
    const value = String(row[key] || "");
    result[value] = (result[value] || 0) + 1;
    return result;
  }, {});
}

const variantResults = variants.map(auditVariant);
const repositoryLoops = collectRepoLoops();
const variantById = new Map(variantResults.map((row) => [row.id, row]));
const result = {
  audit: {
    title: "ABAP LOOP variant/options audit",
    generatedAt: new Date().toISOString(),
    repository: ".",
    reproduction: {
      command: "node work/audit-abap-loop-variants.js",
      output: "work/abap-loop-variants.json",
      parser: "shared/abap-parser.js",
      configDir: "configs",
      fixtureRoots: ["examples", "tests/fixtures"]
    }
  },
  officialSources,
  officialExampleChecks: officialExampleChecks.map((check) => ({
    ...check,
    parserStatus: variantById.get(check.variantId)?.parserStatus || "missing-variant",
    exactSource: variantById.get(check.variantId)?.source || "",
    actual: variantById.get(check.variantId)?.object || null,
    missing: variantById.get(check.variantId)?.missing || []
  })),
  parserSurface: {
    configFiles: ["configs/loop-at-itab.json", "configs/loop-at-group.json"],
    primaryConfig: "configs/loop-at-itab.json",
    groupConfig: "configs/loop-at-group.json",
    statedFields: ["itab", "into", "assigning", "refInto", "usingKey", "from", "to", "where", "groupBy", "group"],
    statedExtras: ["itab", "into", "assigning", "refInto", "from", "to", "usingKey", "group", "isGroupLoop", "groupByRaw", "whereRaw", "conditions"],
    missingExplicitFieldsObserved: ["transportingNoFields", "cursor", "screenLoop", "obsoleteShortForm", "extractLoop", "controlName", "groupResult", "meshPath", "dynamicWhere", "step", "groupOrder", "asText", "withoutMembers", "groupIndex", "groupSize"]
  },
  counts: {
    catalogVariants: variants.length,
    validAbapVariants: variants.filter((variant) => variant.classification === "valid-abap").length,
    validAbapFragmentVariants: variants.filter((variant) => variant.classification === "valid-abap-fragment").length,
    validAbapSyntaxVariants: variants.filter((variant) => ["valid-abap", "valid-abap-fragment"].includes(variant.classification)).length,
    obsoleteAbapVariants: variants.filter((variant) => variant.classification === "obsolete-abap").length,
    dynproFlowLogicVariants: variants.filter((variant) => variant.classification === "dynpro-flow-logic").length,
    negativeControlVariants: variants.filter((variant) => variant.classification === "negative").length,
    parsedVariants: variantResults.filter((row) => row.parserStatus !== "not-parsed").length,
    parsedStructuredVariants: variantResults.filter((row) => row.parserStatus === "parsed-structured").length,
    parsedPartialVariants: variantResults.filter((row) => row.parserStatus === "parsed-partial").length,
    notParsedVariants: variantResults.filter((row) => row.parserStatus === "not-parsed").length,
    validAbapSyntaxParsedVariants: variantResults.filter((row) => ["valid-abap", "valid-abap-fragment"].includes(row.classification) && row.parserStatus !== "not-parsed").length,
    validAbapSyntaxPartialVariants: variantResults.filter((row) => ["valid-abap", "valid-abap-fragment"].includes(row.classification) && row.parserStatus === "parsed-partial").length,
    missingExpectedCaptures: variantResults.reduce((sum, row) => sum + row.missing.length, 0),
    repositoryLoopObjects: repositoryLoops.length,
    repositoryGroupLoops: repositoryLoops.filter((row) => row.isGroupLoop).length,
    repositoryScreenLoops: repositoryLoops.filter((row) => row.isScreenLoop).length,
    repositoryLoopsWithWhere: repositoryLoops.filter((row) => Boolean(row.captures.whereRaw)).length,
    repositoryLoopsWithRange: repositoryLoops.filter((row) => Boolean(row.captures.from || row.captures.to)).length,
    repositoryLoopsWithGroupBy: repositoryLoops.filter((row) => Boolean(row.captures.groupByRaw)).length,
    repositoryLoopsWithExplicitResult: repositoryLoops.filter((row) => Boolean(row.captures.into || row.captures.assigning || row.captures.refInto)).length,
    repositoryLoopsWithNoExplicitResult: repositoryLoops.filter((row) => !row.captures.into && !row.captures.assigning && !row.captures.refInto).length
  },
  variantResults,
  repositoryLoops,
  summaries: {
    parserStatus: countBy(variantResults, "parserStatus"),
    classification: countBy(variantResults, "classification"),
    family: countBy(variantResults, "family"),
    repositoryFile: countBy(repositoryLoops, "file"),
    repositoryResultKind: {
      into: repositoryLoops.filter((row) => Boolean(row.captures.into)).length,
      assigning: repositoryLoops.filter((row) => Boolean(row.captures.assigning)).length,
      referenceInto: repositoryLoops.filter((row) => Boolean(row.captures.refInto)).length,
      none: repositoryLoops.filter((row) => !row.captures.into && !row.captures.assigning && !row.captures.refInto).length
    }
  },
  findings: [
    "The current parser has two configs for LOOP_AT_ITAB; LOOP AT GROUP is represented by the same objectType with extras.loopAtItab.isGroupLoop=true.",
    "Basic INTO, ASSIGNING, REFERENCE INTO, FROM, TO, USING KEY, static WHERE, GROUP BY raw text, group and condition captures are structured.",
    "STEP is a valid SAP LOOP option but is currently dropped from values, extras and keywords; the exact operand remains only in raw source.",
    "TRANSPORTING NO FIELDS and CURSOR are visible only in raw source; the parser emits no dedicated capture or flag.",
    "Dynamic WHERE (cond) is retained as where text and binds cond as a value declaration, but no dynamic-WHERE marker or condition AST is emitted.",
    "GROUP BY ordering, AS TEXT, WITHOUT MEMBERS, GROUP INDEX and GROUP SIZE are not modeled as dedicated structured fields; some tokens remain in keywords and/or groupByRaw.",
    "GROUP BY group_result is not modeled separately from the line result: generic INTO/ASSIGNING/REFERENCE captures cannot identify whether they bind the representative line or the current group.",
    "LOOP AT mesh_path and mesh association paths are parsed as normal LOOP_AT_ITAB with the complete operand in itab; no mesh-path marker or association-bracket structure is emitted.",
    "LOOP AT SCREEN and LOOP AT SCREEN INTO DATA(screen_wa) are parsed as normal LOOP_AT_ITAB with itab=SCREEN; screenLoop is derived, not explicit, while the modern INTO operand is preserved.",
    "LOOP AT itab without an explicit result is parsed as a normal object with no obsoleteShortForm flag.",
    "LOOP. (extract loop), LOOP WITH CONTROL ctrl. (dynpro flow logic), and standalone AT GROUP wa. are kept outside valid ABAP counts; AT GROUP is not the official member-loop spelling, which is LOOP AT GROUP."
  ]
};

fs.writeFileSync(outputPath, `${JSON.stringify(result, null, 2)}\n`, "utf8");
console.log(JSON.stringify({ output: "work/abap-loop-variants.json", counts: result.counts }, null, 2));
