"use strict";

const fs = require("node:fs");
const path = require("node:path");
const { loadConfigs } = require("../tests/helpers/config-loader");
const { parseAbapTextDetailed } = require("../shared/abap-parser");

const repoRoot = path.resolve(__dirname, "..");
const outputPath = path.join(__dirname, "abap-variant-probes.json");
const configs = loadConfigs(path.join(repoRoot, "configs"));
const sourceCacheRoot = path.join(repoRoot, "work", "abap-audit.tmp");
const sourceIndexPath = path.join(sourceCacheRoot, "sap-abapdocu-758-index.html");
const sourceOverviewPath = path.join(sourceCacheRoot, "sap-abapdocu-758-statements-overview.html");
const sourceIndex = `${fs.readFileSync(sourceIndexPath, "utf8")}\n${fs.readFileSync(sourceOverviewPath, "utf8")}`;
const sap758 = (page) => `https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/${page.toLowerCase()}.htm`;
const sourcePageVerified = (page) => new RegExp(`call_link\\('${page.toLowerCase()}\\.htm'\\)`, "i").test(sourceIndex);

// Syntax forms are kept as small, independently parseable probes. Each form is
// tied to the SAP 7.58 page that owns the option, not only to a statement type.
const probes = [
  { id: "read-index-assigning", family: "READ TABLE", sapPages: ["ABAPREAD_TABLE"], source: "READ TABLE lt_rows INDEX lv_index ASSIGNING <line>.", assertions: [["objectType", "READ_TABLE"], ["values.itab.value", "lt_rows"], ["values.index.value", "lv_index"], ["values.assigning.value", "<line>"], ["extras.readTable.index", "lv_index"], ["extras.readTable.assigning", "<line>"]] },
  { id: "read-table-key-into", family: "READ TABLE", sapPages: ["ABAPREAD_TABLE", "ABAPREAD_TABLE_KEY"], source: "READ TABLE lt_rows WITH TABLE KEY carrid = lv_carrid connid = lv_connid INTO ls_row.", assertions: [["objectType", "READ_TABLE"], ["values.withTableKey.value", "carrid = lv_carrid connid = lv_connid"], ["values.into.value", "ls_row"], ["extras.readTable.withTableKeyRaw", "carrid = lv_carrid connid = lv_connid"], ["extras.readTable.conditions.length", 2], ["extras.readTable.conditions.0.rightOperand", "lv_carrid"]] },
  { id: "read-key-reference", family: "READ TABLE", sapPages: ["ABAPREAD_TABLE", "ABAPREAD_TABLE_FREE"], source: "READ TABLE lt_rows WITH KEY id = lv_id REFERENCE INTO lr_row.", assertions: [["objectType", "READ_TABLE"], ["values.withKey.value", "id = lv_id"], ["values.refInto.value", "lr_row"], ["extras.readTable.conditions.0.leftOperand", "id"], ["extras.readTable.conditions.0.rightOperand", "lv_id"]] },
  { id: "read-where-connectors", family: "READ TABLE", scope: "project-only", scopeReason: "READ TABLE WHERE is retained as a project dialect probe; exclude from the 7.58 denominator.", sapPages: ["ABAPREAD_TABLE", "ABAPREAD_TABLE_FREE"], source: "READ TABLE lt_rows ASSIGNING <line> WHERE amount >= lv_min AND status <> `X`.", assertions: [["objectType", "READ_TABLE"], ["values.where.value", "amount >= lv_min AND status <> `X`"], ["extras.readTable.whereRaw", "amount >= lv_min AND status <> `X`"], ["extras.readTable.whereConditions.length", 2], ["extras.readTable.whereConditions.1.comparisonOperator", "<>"]] },

  { id: "select-single-where", family: "SELECT", sapPages: ["ABAPSELECT"], source: "SELECT SINGLE carrid FROM sflight INTO @lv_carrid WHERE carrid = @lv_filter.", assertions: [["objectType", "SELECT"], ["values.fields.value", "carrid"], ["values.from.value", "sflight"], ["values.into.value", "@lv_carrid"], ["values.where.value", "carrid = @lv_filter"], ["extras.select.whereConditions.0.rightOperand", "@lv_filter"]] },
  { id: "select-for-all-entries", family: "SELECT", sapPages: ["ABAPSELECT"], source: "SELECT * FROM sflight INTO TABLE @lt_rows FOR ALL ENTRIES IN @lt_keys WHERE carrid = @lt_keys-carrid.", assertions: [["objectType", "SELECT"], ["values.intoTable.value", "@lt_rows"], ["values.forAllEntries.value", "@lt_keys"], ["values.where.value", "carrid = @lt_keys-carrid"], ["extras.select.whereConditions.0.rightOperand", "@lt_keys-carrid"]] },
  { id: "select-group-having", family: "SELECT", sapPages: ["ABAPSELECT", "ABAPGROUPBY_CLAUSE"], source: "SELECT carrid, COUNT( * ) AS count FROM sflight GROUP BY carrid HAVING COUNT( * ) > 1 INTO TABLE @lt_rows.", assertions: [["objectType", "SELECT"], ["values.fields.value", "carrid COUNT( * ) AS count"], ["values.from.value", "sflight"], ["values.groupBy.value", "carrid"], ["values.having.value", "COUNT( * ) > 1"], ["extras.select.havingConditions.length", 1]] },
  { id: "select-up-to-offset", family: "SELECT", sapPages: ["ABAPSELECT_UP_TO_OFFSET"], source: "SELECT FROM sflight FIELDS carrid ORDER BY carrid INTO TABLE @lt_rows UP TO @lv_limit ROWS OFFSET @lv_offset.", assertions: [["objectType", "SELECT"], ["values.fields.value", "carrid"], ["values.intoTable.value", "@lt_rows"], ["values.upTo.value", "@lv_limit"], ["values.offset.value", "@lv_offset"], ["extras.select.upTo", "@lv_limit"], ["extras.select.offset", "@lv_offset"]] },
  { id: "select-package-size", family: "SELECT", sapPages: ["ABAPSELECT"], source: "SELECT * INTO TABLE lt_rows PACKAGE SIZE lv_package FROM sflight.", assertions: [["objectType", "SELECT"], ["values.intoTable.value", "lt_rows"], ["values.packageSize.value", "lv_package"], ["extras.select.packageSize", "lv_package"], ["values.from.value", "sflight"]] },

  { id: "if-between", family: "IF", sapPages: ["ABAPIF", "ABENLOGEXP_BETWEEN"], source: "IF lv_value BETWEEN lv_low AND lv_high.", assertions: [["objectType", "IF"], ["values.condition.value", "lv_value BETWEEN lv_low AND lv_high"], ["extras.ifCondition.conditionRaw", "lv_value BETWEEN lv_low AND lv_high"], ["ast.children.0.condition.kind", "RangePredicate"], ["ast.children.0.condition.operand.name", "lv_value"], ["ast.children.0.condition.lower.name", "lv_low"], ["ast.children.0.condition.upper.name", "lv_high"]] },
  { id: "if-is-not-initial", family: "IF", sapPages: ["ABAPIF"], source: "IF lv_value IS NOT INITIAL.", assertions: [["objectType", "IF"], ["values.condition.value", "lv_value IS NOT INITIAL"], ["extras.ifCondition.conditions.0.leftOperand", "lv_value"], ["extras.ifCondition.conditions.0.rightOperand", "INITIAL"], ["extras.ifCondition.conditions.0.comparisonOperator", "IS NOT"]] },
  { id: "if-explicit-connectors", family: "IF", sapPages: ["ABAPIF"], source: "IF lv_a = 1 AND lv_b = 2 OR lv_c = 3.", assertions: [["objectType", "IF"], ["extras.ifCondition.conditions.length", 3], ["extras.ifCondition.conditions.0.leftOperand", "lv_a"], ["extras.ifCondition.conditions.1.leftOperand", "lv_b"], ["extras.ifCondition.conditions.2.rightOperand", "3"], ["extras.ifCondition.conditions.1.logicalConnector", "OR"]] },

  { id: "modify-index-transporting", family: "MODIFY", sapPages: ["ABAPMODIFY_ITAB", "ABAPMODIFY_ITAB_INDEX"], source: "MODIFY lt_rows FROM ls_row INDEX lv_index TRANSPORTING carrid connid.", assertions: [["objectType", "MODIFY_ITAB"], ["values.itabOrDbtab.value", "lt_rows"], ["values.from.value", "ls_row"], ["values.index.value", "lv_index"], ["values.transporting.value", "carrid connid"], ["extras.modifyItab.transporting", "carrid connid"]] },
  { id: "modify-value-where", family: "MODIFY", scope: "project-only", scopeReason: "MODIFY ... WHERE without TRANSPORTING is retained as a project dialect probe; exclude from the 7.58 denominator.", sapPages: ["ABAPMODIFY_ITAB", "ABAPMODIFY_ITAB_MULTIPLE"], source: "MODIFY lt_rows FROM VALUE #( carrid = lv_carrid ) WHERE id = lv_id.", assertions: [["objectType", "MODIFY_ITAB"], ["values.itabOrDbtab.value", "lt_rows"], ["values.from.value", "VALUE #( carrid = lv_carrid )"], ["values.where.value", "id = lv_id"], ["extras.modifyItab.conditions.0.rightOperand", "lv_id"]] },
  { id: "modify-sql-work-area", family: "MODIFY", sapPages: ["ABAPMODIFY_SOURCE"], source: "MODIFY zrows FROM @ls_row.", assertions: [["objectType", "MODIFY_SQL"], ["values.target.value", "zrows"], ["values.source.value", "@ls_row"]] },
  { id: "modify-sql-table", family: "MODIFY", sapPages: ["ABAPMODIFY_SOURCE"], source: "MODIFY zrows FROM TABLE @lt_source.", assertions: [["objectType", "MODIFY_SQL"], ["values.target.value", "zrows"], ["values.source.value", "TABLE @lt_source"]] },
  { id: "modify-sql-subquery", family: "MODIFY", sapPages: ["ABAPMODIFY_SOURCE"], source: "MODIFY zrows FROM ( SELECT * FROM sflight ).", assertions: [["objectType", "MODIFY_SQL"], ["values.target.value", "zrows"], ["values.source.value", "( SELECT * FROM sflight )"]] },
  { id: "modify-table-source-neutral", family: "MODIFY", sapPages: ["ABAPMODIFY_ITAB", "ABAPMODIFY_SOURCE"], source: "MODIFY lt_rows FROM TABLE lt_source.", assertions: [["objectType", "MODIFY_AMBIGUOUS"], ["values.raw.value", "lt_rows FROM TABLE lt_source"]] },

  { id: "append-single", family: "APPEND", sapPages: ["ABAPAPPEND"], source: "APPEND ls_row TO lt_rows.", assertions: [["objectType", "APPEND"], ["values.what.value", "ls_row"], ["values.to.value", "lt_rows"], ["extras.append.variant", "single"], ["extras.append.target.value", "lt_rows"]] },
  { id: "append-lines-range", family: "APPEND", sapPages: ["ABAPAPPEND"], source: "APPEND LINES OF lt_source FROM 1 TO 3 STEP 1 TO lt_rows.", assertions: [["objectType", "APPEND"], ["values.source.value", "lt_source"], ["values.from.value", "1"], ["values.step.value", "1"], ["extras.append.variant", "linesOf"], ["extras.append.range.to.value", "3"], ["extras.append.target.value", "lt_rows"]] },
  { id: "append-initial-reference", family: "APPEND", sapPages: ["ABAPAPPEND", "ABAPAPPEND_RESULT"], source: "APPEND INITIAL LINE TO lt_rows REFERENCE INTO lr_row.", assertions: [["objectType", "APPEND"], ["values.to.value", "lt_rows"], ["values.refInto.value", "lr_row"], ["extras.append.variant", "initialLine"], ["extras.append.result.refInto.value", "lr_row"]] },
  { id: "append-sorted-by", family: "APPEND", sapPages: ["ABAPAPPEND"], source: "APPEND ls_row TO lt_rows SORTED BY carrid.", assertions: [["objectType", "APPEND"], ["values.what.value", "ls_row"], ["values.to.value", "lt_rows"], ["values.sortedBy.value", "carrid"]] },

  { id: "call-function-sections", family: "CALL FUNCTION", sapPages: ["ABAPCALL_FUNCTION"], source: "CALL FUNCTION 'Z_FM' DESTINATION 'NONE' EXPORTING iv_a = lv_a IMPORTING ev_b = lv_b CHANGING cv_c = lv_c TABLES it_tab = lt_tab EXCEPTIONS failed = 1.", assertions: [["objectType", "CALL_FUNCTION"], ["values.name.value", "'Z_FM'"], ["values.destination.value", "'NONE'"], ["values.exportingRaw.value", "iv_a = lv_a"], ["values.importingRaw.value", "ev_b = lv_b"], ["values.changingRaw.value", "cv_c = lv_c"], ["values.tablesRaw.value", "it_tab = lt_tab"], ["extras.callFunction.tables.0.value", "lt_tab"]] },
  { id: "call-method-receiving", family: "CALL METHOD", sapPages: ["ABAPCALL_METHOD_PARAMETERS"], source: "CALL METHOD lo_demo->run RECEIVING rv_text = lv_text EXCEPTIONS failed = 1.", assertions: [["objectType", "CALL_METHOD"], ["values.target.value", "lo_demo->run"], ["values.receivingRaw.value", "rv_text = lv_text"], ["values.exceptionsRaw.value", "failed = 1"], ["extras.callMethod.receiving.0.value", "lv_text"], ["extras.callMethod.exceptions.0.name", "failed"]] },
  { id: "call-method-dynamic-tables", family: "CALL METHOD", sapPages: ["ABAPCALL_METHOD_PARAMETER_TABLES"], source: "CALL METHOD lo_handler->(lv_method) PARAMETER-TABLE lt_parameters EXCEPTION-TABLE lt_exceptions.", assertions: [["objectType", "CALL_METHOD"], ["values.target.value", "lo_handler->(lv_method)"], ["values.parameterTable.value", "lt_parameters"], ["values.exceptionTable.value", "lt_exceptions"], ["extras.callMethod.parameterTable", "lt_parameters"], ["extras.callMethod.exceptionTable", "lt_exceptions"]] },
  { id: "call-method-expression", family: "CALL METHOD", sapPages: ["ABENMETHOD_CALLS_STATIC"], source: "lv_result = lcl_demo=>get_default( EXPORTING iv_a = lv_a IMPORTING ev_b = lv_b ).", assertions: [["objectType", "CALL_METHOD"], ["values.target.value", "lcl_demo=>get_default"], ["values.receivingRaw.value", "result = lv_result"], ["values.exportingRaw.value", "iv_a = lv_a"], ["values.importingRaw.value", "ev_b = lv_b"], ["extras.callMethod.receiving.0.value", "lv_result"]] },
  { id: "call-transaction-options", family: "CALL TRANSACTION", sapPages: ["ABAPCALL_TRANSACTION"], source: "CALL TRANSACTION 'SE38' USING gt_bdc MODE 'N' UPDATE 'S' MESSAGES INTO gt_msg.", assertions: [["objectType", "CALL_TRANSACTION"], ["values.tcode.value", "'SE38'"], ["values.using.value", "gt_bdc"], ["values.mode.value", "'N'"], ["values.update.value", "'S'"], ["values.messagesInto.value", "gt_msg"]] },
  { id: "perform-if-found", family: "PERFORM", sapPages: ["ABAPPERFORM"], source: "PERFORM optional_hook IN PROGRAM zoptional_extension IF FOUND.", assertions: [["objectType", "PERFORM"], ["values.form.value", "optional_hook"], ["values.program.value", "zoptional_extension"], ["extras.performCall.ifFound", true], ["extras.performCall.form", "optional_hook"]] }
];

function flatten(objects) {
  return (objects || []).flatMap((object) => [object, ...flatten(object.children)]);
}

function getPath(value, dottedPath) {
  return dottedPath.split(".").reduce((current, key) => current == null ? undefined : current[key], value);
}

function safeJson(value) {
  return value === undefined ? "<undefined>" : value;
}

function runProbe(probe) {
  const detailed = parseAbapTextDetailed(probe.source, configs, `official-758/${probe.id}.abap`);
  const objects = flatten(detailed.objects);
  const object = objects[0] || null;
  const evaluationRoot = object ? { ...object, ast: detailed.ast } : { ast: detailed.ast };
  const assertions = probe.assertions.map(([propertyPath, expected]) => {
    const actual = getPath(evaluationRoot, propertyPath);
    const pass = JSON.stringify(actual) === JSON.stringify(expected);
    return { path: propertyPath, expected, actual: safeJson(actual), pass };
  });
  const failed = assertions.filter((assertion) => !assertion.pass);
  const sapPages = probe.sapPages.map((page) => page.toLowerCase());
  const astNode = detailed.ast && detailed.ast.children && detailed.ast.children[0];
  return {
    id: probe.id,
    family: probe.family,
    scope: probe.scope || "official-758",
    scopeReason: probe.scopeReason || "",
    sapPages,
    sapUrls: sapPages.map(sap758),
    sapPagesVerifiedInCache: sapPages.every(sourcePageVerified),
    source: probe.source,
    actualType: object && object.objectType || null,
    recognizedKeywords: Object.values(object && object.keywords || {}).map((entry) => entry.text).filter(Boolean),
    astCondition: astNode && astNode.condition ? {
      kind: astNode.condition.kind,
      operand: astNode.condition.operand && astNode.condition.operand.name || "",
      lower: astNode.condition.lower && astNode.condition.lower.name || "",
      upper: astNode.condition.upper && astNode.condition.upper.name || ""
    } : null,
    legacyConditionCount: object && object.extras && object.extras.ifCondition && Array.isArray(object.extras.ifCondition.conditions)
      ? object.extras.ifCondition.conditions.length
      : null,
    observed: Object.fromEntries(assertions.map((assertion) => [assertion.path, assertion.actual])),
    assertions,
    diagnostics: (detailed.diagnostics || []).map((diagnostic) => ({ code: diagnostic.code, severity: diagnostic.severity, message: diagnostic.message })),
    primaryDiscrepancies: failed.map((assertion) => `${assertion.path}: expected ${JSON.stringify(assertion.expected)}, actual ${JSON.stringify(assertion.actual)}`)
  };
}

const results = probes.map(runProbe);
const officialResults = results.filter((probe) => probe.scope === "official-758");
const projectResults = results.filter((probe) => probe.scope !== "official-758");
const result = {
  generatedAt: new Date().toISOString(),
  parser: "shared/abap-parser.js",
  sourceStandard: "SAP ABAP Keyword Documentation 7.58",
  sourceUrlPattern: "https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/<lower-case-page>.htm",
  sourceEvidence: {
    index: "work/abap-audit.tmp/sap-abapdocu-758-index.html",
    statementsOverview: "work/abap-audit.tmp/sap-abapdocu-758-statements-overview.html",
    allProbePagesVerifiedInCache: results.every((probe) => probe.sapPagesVerifiedInCache)
  },
  probeCount: results.length,
  familyCount: new Set(results.map((probe) => probe.family)).size,
  officialPageCount: new Set(results.flatMap((probe) => probe.sapUrls)).size,
  passCount: results.filter((probe) => probe.primaryDiscrepancies.length === 0).length,
  findingCount: results.filter((probe) => probe.primaryDiscrepancies.length > 0).length,
  officialProbeCount: officialResults.length,
  officialPassCount: officialResults.filter((probe) => probe.primaryDiscrepancies.length === 0).length,
  officialFindingCount: officialResults.filter((probe) => probe.primaryDiscrepancies.length > 0).length,
  projectOnlyProbeCount: projectResults.length,
  probes: results,
  highValueFindings: officialResults.filter((probe) => probe.primaryDiscrepancies.length > 0).map((probe) => ({
    id: probe.id,
    family: probe.family,
    source: probe.source,
    sapUrls: probe.sapUrls,
    discrepancies: probe.primaryDiscrepancies
  }))
};

if (!result.sourceEvidence.allProbePagesVerifiedInCache) {
  throw new Error("One or more SAP 7.58 source basenames are not present in the cached index/overview.");
}
fs.writeFileSync(outputPath, `${JSON.stringify(result, null, 2)}\n`, "utf8");
console.log(JSON.stringify({ output: path.relative(repoRoot, outputPath), probes: result.probeCount, families: result.familyCount, officialPages: result.officialPageCount, passed: result.passCount, findings: result.findingCount, officialProbes: result.officialProbeCount, officialPassed: result.officialPassCount, officialFindings: result.officialFindingCount, projectOnly: result.projectOnlyProbeCount }, null, 2));
