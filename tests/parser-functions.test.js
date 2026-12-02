"use strict";

const assert = require("node:assert/strict");
const path = require("node:path");
const { test } = require("node:test");
const { loadConfigs } = require("./helpers/config-loader");
const { parseAbapTextDetailed } = require("../shared/abap-parser");

const configs = loadConfigs(path.resolve(__dirname, "../configs"));

function parse(source) {
  return parseAbapTextDetailed(source, configs, "functions.abap");
}

test("a FORM forwards a component into a function and a local method", () => {
  const result = parse([
    "DATA: BEGIN OF row,", "  zip TYPE i,", "END OF row.",
    "CLASS lcl DEFINITION.", "PUBLIC SECTION.", "CLASS-METHODS send IMPORTING code TYPE i.", "ENDCLASS.",
    "PERFORM relay USING row.", "FORM relay USING p.",
    "CALL FUNCTION 'Z_RELAY' EXPORTING id = p-zip.", "ENDFORM.",
    "FUNCTION z_relay.", '*"*"Local Interface:', '*" IMPORTING', '*" VALUE(ID) TYPE I', '*"------',
    "CALL METHOD lcl=>send EXPORTING code = id.", "ENDFUNCTION."
  ].join("\n"));
  const code = result.decls.find(decl => decl.objectType === "METHOD_PARAM" && decl.name === "code");
  assert.deepEqual(code.originDecls.map(root => [root.name, root.lineStart]), [["row-zip", 2]]);
});

test("local FUNCTION parses SAP Local Interface and resolves body formal params", () => {
  const result = parse([
    "DATA gv_in TYPE string.",
    "DATA gv_out TYPE string.",
    "CALL FUNCTION 'Z_LOCAL' EXPORTING iv_in = gv_in IMPORTING ev_out = gv_out.",
    "FUNCTION Z_LOCAL.",
    "*\"*\"Local Interface:",
    "*\"  IMPORTING",
    "*\"     VALUE(IV_IN) TYPE string",
    "*\"  EXPORTING",
    "*\"     VALUE(EV_OUT) TYPE string",
    "*\"----------------------------------------------------------------------",
    "  DATA lv_local TYPE string.",
    "  lv_local = iv_in.",
    "  ev_out = iv_in.",
    "ENDFUNCTION."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  const functionObject = result.objects.find((object) => object.objectType === "FUNCTION");
  assert(functionObject);
  assert.equal(functionObject.extras.function.hasLocalInterface, true);
  assert.deepEqual(functionObject.extras.function.params.map((param) => [param.section, param.name, param.typing]), [
    ["IMPORTING", "IV_IN", { kind: "TYPE", value: "string" }],
    ["EXPORTING", "EV_OUT", { kind: "TYPE", value: "string" }]
  ]);
  assert.equal(functionObject.children.find((object) => object.objectType === "ASSIGNMENT").values.expr.decl.objectType, "FUNCTION_PARAM");

  const inputParam = result.decls.find((decl) => decl.objectType === "FUNCTION_PARAM" && decl.name === "IV_IN");
  const outputParam = result.decls.find((decl) => decl.objectType === "FUNCTION_PARAM" && decl.name === "EV_OUT");
  assert(inputParam);
  assert(outputParam);
  assert.equal(inputParam.lineStart, 7);
  assert.equal(inputParam.raw, '*"     VALUE(IV_IN) TYPE string');
  assert.deepEqual(inputParam.originDecls.map((decl) => decl.name), ["gv_in"]);
  assert.deepEqual(outputParam.originDecls.map((decl) => decl.name), ["gv_out"]);
});

test("multiple local FUNCTION calls union formal origins through the fixed point", () => {
  const result = parse([
    "DATA gv_a TYPE string.",
    "DATA gv_b TYPE string.",
    "DATA gv_out TYPE string.",
    "CALL FUNCTION 'Z_LOCAL' EXPORTING iv_in = gv_a IMPORTING ev_out = gv_out.",
    "CALL FUNCTION 'Z_LOCAL' EXPORTING iv_in = gv_b IMPORTING ev_out = gv_out.",
    "FUNCTION Z_LOCAL.",
    "*\"*\"Local Interface:",
    "*\"  IMPORTING",
    "*\"     VALUE(IV_IN) TYPE string",
    "*\"  EXPORTING",
    "*\"     VALUE(EV_OUT) TYPE string",
    "  ev_out = iv_in.",
    "ENDFUNCTION."
  ].join("\n"));

  const functionObject = result.objects.find((object) => object.objectType === "FUNCTION");
  const inputParam = result.decls.find((decl) => decl.objectType === "FUNCTION_PARAM" && decl.name === "IV_IN");
  const names = inputParam.originDecls.map((decl) => decl.name).sort();
  assert.deepEqual(names, ["gv_a", "gv_b"]);
  const calls = result.objects.filter((object) => object.objectType === "CALL_FUNCTION");
  assert.deepEqual(calls.map((call) => call.extras.callFunction.exporting[0].originDecls.map((decl) => decl.name)), [["gv_a"], ["gv_b"]]);
  assert(functionObject);
});

test("external CALL FUNCTION keeps caller actual origins without inventing internals", () => {
  const result = parse([
    "DATA gv_in TYPE string.",
    "CALL FUNCTION 'Z_EXTERNAL' EXPORTING iv_in = gv_in.",
    ""
  ].join("\n"));
  const call = result.objects.find((object) => object.objectType === "CALL_FUNCTION");
  assert(call);
  assert.deepEqual(call.extras.callFunction.exporting[0].originDecls.map((decl) => decl.name), ["gv_in"]);
  assert.equal(result.objects.some((object) => object.objectType === "FUNCTION"), false);
});

test("local FUNCTION sources expose call sections and omit remote or dynamic calls", () => {
  const result = parse([
    "DATA gv_in TYPE string.",
    "DATA gv_out TYPE string.",
    "CALL FUNCTION 'Z_LOCAL' EXPORTING iv_in = gv_in IMPORTING ev_out = gv_out.",
    "CALL FUNCTION 'Z_LOCAL' DESTINATION 'NONE' EXPORTING iv_in = gv_in.",
    "CALL FUNCTION lv_dynamic EXPORTING iv_in = gv_in.",
    "FUNCTION Z_LOCAL.",
    "*\"*\"Local Interface:",
    "*\"  IMPORTING",
    "*\"     VALUE(IV_IN) TYPE string",
    "*\"  EXPORTING",
    "*\"     VALUE(EV_OUT) TYPE string",
    "*\"----------------------------------------------------------------------",
    "  ev_out = iv_in.",
    "ENDFUNCTION."
  ].join("\n"));

  const functionObject = result.objects.find((object) => object.objectType === "FUNCTION");
  assert.equal(functionObject.extras.sourceProcedureKey, "FUNCTION:Z_LOCAL");
  const calls = result.objects.filter((object) => object.objectType === "CALL_FUNCTION");
  assert.equal(calls[0].extras.callFunction.sourceProcedureKey, "FUNCTION:Z_LOCAL");
  assert.deepEqual(calls[0].extras.callFunction.sourceBindings, [
    { paramName: "IV_IN", section: "exporting", index: 0 },
    { paramName: "EV_OUT", section: "importing", index: 0 }
  ]);
  assert.equal(calls[1].extras.callFunction.sourceProcedureKey, undefined);
  assert.equal(calls[2].extras.callFunction.sourceProcedureKey, undefined);
});

test("local FUNCTION bindings use formal names and skip dynamic or remote calls", () => {
  const result = parse([
    "DATA gv_first TYPE string.",
    "DATA gv_second TYPE string.",
    "DATA gv_out TYPE string.",
    "CALL FUNCTION 'Z_LOCAL' EXPORTING iv_second = gv_second iv_first = gv_first IMPORTING ev_out = gv_out.",
    "CALL FUNCTION 'Z_LOCAL' DESTINATION 'NONE' EXPORTING iv_first = gv_first iv_second = gv_second.",
    "CALL FUNCTION lv_dynamic EXPORTING iv_first = gv_first iv_second = gv_second.",
    "FUNCTION Z_LOCAL.",
    "*\"*\"Local Interface:",
    "*\"  IMPORTING",
    "*\"     VALUE(IV_FIRST) TYPE string",
    "*\"     VALUE(IV_SECOND) TYPE string",
    "*\"  EXPORTING",
    "*\"     VALUE(EV_OUT) TYPE string",
    "  ev_out = iv_first.",
    "ENDFUNCTION."
  ].join("\n"));

  const params = result.decls.filter((decl) => decl.objectType === "FUNCTION_PARAM");
  assert.deepEqual(params.find((decl) => decl.name === "IV_FIRST").originDecls.map((decl) => decl.name), ["gv_first"]);
  assert.deepEqual(params.find((decl) => decl.name === "IV_SECOND").originDecls.map((decl) => decl.name), ["gv_second"]);
});

test("FUNCTION Local Interface parsing is bounded by marker and divider", () => {
  const result = parse([
    "FUNCTION Z_BOUNDED.",
    "*\" unrelated comment before marker",
    "*\"*\"Local Interface:",
    "*\"  IMPORTING",
    "*\"     VALUE(IV_REAL) TYPE string",
    "*\"----------------------------------------------------------------------",
    "*\"  EXPORTING",
    "*\"     VALUE(EV_FAKE) TYPE string",
    "  ev_fake = iv_real.",
    "ENDFUNCTION."
  ].join("\n"));
  const functionObject = result.objects.find((object) => object.objectType === "FUNCTION");
  assert.deepEqual(functionObject.extras.function.params.map((param) => param.name), ["IV_REAL"]);
});
