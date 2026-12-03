"use strict";

const assert = require("node:assert/strict");
const path = require("node:path");
const { test } = require("node:test");
const { loadConfigs } = require("./helpers/config-loader");
const { parseAbapTextDetailed } = require("../shared/abap-parser");

const configs = loadConfigs(path.resolve(__dirname, "../configs"));

function parse(source) {
  return parseAbapTextDetailed(source, configs, "calls.abap");
}

test("SAP CALL and procedure additions retain operands", () => {
  const result = parse([
    "DATA lv_task TYPE string.",
    "CALL FUNCTION lv_func STARTING NEW TASK lv_task DESTINATION IN GROUP DEFAULT CALLING lo_cb->on_end ON END OF TASK EXPORTING iv_a = lv_a.",
    "CALL FUNCTION lv_bg IN BACKGROUND TASK AS SEPARATE UNIT EXPORTING iv_a = lv_a.",
    "CALL METHOD lo->run EXPORTING iv_a = lv_a RECEIVING result = lv_result.",
    "CALL METHOD OF ole_obj 'RUN' = lv_result NO FLUSH.",
    "CALL TRANSACTION lv_tcode WITH AUTHORITY-CHECK USING lt_bdc OPTIONS FROM ls_opt MESSAGES INTO lt_msg.",
    "PERFORM frm ON COMMIT LEVEL 3.",
    "SUBMIT (lv_report) VIA SELECTION-SCREEN USING SELECTION-SET lv_variant WITH p_a = lv_a WITH FREE SELECTIONS lt_free WITH SELECTION-TABLE lt_sel LINE-SIZE 120 AND RETURN."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  const [, func, background, method, oleMethod, transaction, perform, submit] = result.objects;
  assert.equal(func.objectType, "CALL_FUNCTION");
  assert.equal(func.values.destination.value, "IN GROUP DEFAULT");
  assert.equal(func.values.task.value, "lv_task");
  assert.equal(func.extras.callFunction.callbackMethod, "lo_cb->on_end");
  assert.equal(func.extras.callFunction.exporting[0].value, "lv_a");
  assert.equal(background.extras.callFunction.asSeparateUnit, true);

  assert.equal(method.values.target.value, "lo->run");
  assert.equal(method.extras.callMethod.receiving[0].value, "lv_result");
  assert.equal(method.extras.callMethod.receiving[0].value, "lv_result");
  assert.equal(oleMethod.extras.callMethod.noFlush, true);

  assert.equal(transaction.values.options.value, "ls_opt");
  assert.equal(transaction.values.messagesInto.value, "lt_msg");
  assert.equal(perform.extras.performCall.onCommit, true);
  assert.equal(perform.extras.performCall.level, "3");

  assert.equal(submit.objectType, "SUBMIT");
  assert.equal(submit.values.program.value, "(lv_report)");
  assert.equal(submit.values.selectionSet.value, "lv_variant");
  assert.equal(submit.values.withRaw.value, "p_a = lv_a");
  assert.equal(submit.values.freeSelections.value, "lt_free");
  assert.equal(submit.values.selectionTable.value, "lt_sel");
  assert.equal(submit.extras.submit.andReturn, true);
  assert.equal(submit.extras.submit.with[0].value, "p_a = lv_a");
});

test("CALL METHOD routes typed OO syntax separately from OLE and expression calls", () => {
  const result = parse([
    "CALL METHOD lcl_demo=>get_default( EXPORTING iv_user = p_user RECEIVING result = lv_result ).",
    "cl_demo_output=>display( ).",
    "lo_demo->display( lv_text )."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  const [classic, noArgs, positional] = result.objects;
  assert.equal(classic.extras.callMethod.target, "lcl_demo=>get_default");
  assert.equal(classic.extras.callMethod.exporting[0].value, "p_user");
  assert.equal(classic.extras.callMethod.receiving[0].value, "lv_result");
  assert.equal(noArgs.extras.callMethod.target, "cl_demo_output=>display");
  assert.deepEqual(noArgs.extras.callMethod.positional, []);
  assert.deepEqual(positional.extras.callMethod.positional, [{ value: "lv_text" }]);
});

test("local procedure sources expose stable keys and actual binding positions", () => {
  const result = parse([
    "CLASS lcl_demo DEFINITION.",
    "PUBLIC SECTION.",
    "CLASS-METHODS run IMPORTING iv_text TYPE string.",
    "ENDCLASS.",
    "CLASS lcl_demo IMPLEMENTATION.",
    "METHOD run.",
    "  WRITE iv_text.",
    "ENDMETHOD.",
    "ENDCLASS.",
    "DATA lv_text TYPE string.",
    "CALL METHOD lcl_demo=>run EXPORTING iv_text = lv_text.",
    "lcl_demo=>run( lv_text ).",
    "CALL METHOD lcl_demo=>missing EXPORTING iv_text = lv_text.",
    "CALL METHOD lo_dynamic->(lv_method) EXPORTING iv_text = lv_text."
  ].join("\n"));

  const signature = result.objects[0].children[1];
  const body = result.objects[1].children[0];
  assert.equal(signature.extras.sourceProcedureKey, "METHOD:LCL_DEMO=>RUN");
  assert.equal(body.extras.sourceProcedureKey, "METHOD:LCL_DEMO=>RUN");

  const calls = result.objects.filter((object) => object.objectType === "CALL_METHOD");
  assert.equal(calls[0].extras.callMethod.sourceProcedureKey, "METHOD:LCL_DEMO=>RUN");
  assert.deepEqual(calls[0].extras.callMethod.sourceBindings, [
    { paramName: "iv_text", section: "exporting", index: 0 }
  ]);
  assert.equal(calls[1].extras.callMethod.sourceProcedureKey, "METHOD:LCL_DEMO=>RUN");
  assert.deepEqual(calls[1].extras.callMethod.sourceBindings, [
    { paramName: "iv_text", section: "positional", index: 0 }
  ]);
  assert.equal(calls[2].extras.callMethod.sourceProcedureKey, undefined);
  assert.equal(calls[3].extras.callMethod.sourceProcedureKey, undefined);
});

test("a named argument does not bind the omitted importing parameter", () => {
  const result = parse([
    "CLASS lcl DEFINITION.", "PUBLIC SECTION.",
    "CLASS-METHODS run IMPORTING a TYPE i OPTIONAL b TYPE i OPTIONAL.", "ENDCLASS.",
    "CLASS lcl IMPLEMENTATION.", "METHOD run.", "ENDMETHOD.", "ENDCLASS.",
    "DATA x TYPE i.", "lcl=>run( b = x )."
  ].join("\n"));
  assert.deepEqual(result.objects.at(-1).extras.callMethod.sourceBindings, [
    { paramName: "a", section: "exporting", index: -1 },
    { paramName: "b", section: "exporting", index: 0 }
  ]);
});

test("named CALL METHOD/FUNCTION exporting args retain every declaration in compound expressions", () => {
  const result = parse([
    "FORM forward USING p_left TYPE i p_right TYPE i.",
    "  CALL METHOD lcl=>run EXPORTING iv_value = p_left-component + p_right-component.",
    "  CALL FUNCTION 'Z_FORWARD' EXPORTING iv_value = p_left-component + p_right-component.",
    "ENDFORM."
  ].join("\n"));

  const form = result.objects[0];
  const method = form.children[0].extras.callMethod;
  const func = form.children[1].extras.callFunction;
  const names = (entry) => entry.decls.map((decl) => decl.name);

  assert.deepEqual(names(method.exporting[0]), ["p_left-component", "p_right-component"]);
  assert.deepEqual(names(func.exporting[0]), ["p_left-component", "p_right-component"]);
});

test("computed named actuals do not trace the called formal to a FORM parameter", () => {
  const result = parse([
    "CLASS lcl DEFINITION.",
    "PUBLIC SECTION.",
    "CLASS-METHODS run IMPORTING iv_value TYPE i.",
    "ENDCLASS.",
    "CLASS lcl IMPLEMENTATION.",
    "METHOD run.",
    "ENDMETHOD.",
    "ENDCLASS.",
    "FORM forward USING p_left TYPE i p_right TYPE i.",
    "  CALL METHOD lcl=>run EXPORTING iv_value = p_left + p_right.",
    "ENDFORM."
  ].join("\n"));

  const formal = result.decls.find(decl => decl.objectType === "METHOD_PARAM" && decl.name === "iv_value");
  assert.ok(formal);
  assert.deepEqual(formal.originDecls || [], []);
});

test("ambiguous local method bodies do not invent a source key", () => {
  const result = parse([
    "CLASS lcl_demo DEFINITION.",
    "PUBLIC SECTION.",
    "CLASS-METHODS run IMPORTING iv_text TYPE string.",
    "ENDCLASS.",
    "CLASS lcl_demo IMPLEMENTATION.",
    "METHOD run.",
    "ENDMETHOD.",
    "ENDCLASS.",
    "CLASS lcl_demo IMPLEMENTATION.",
    "METHOD run.",
    "ENDMETHOD.",
    "ENDCLASS.",
    "DATA lv_text TYPE string.",
    "lcl_demo=>run( lv_text )."
  ].join("\n"));

  const allObjects = [];
  const visit = (object) => {
    allObjects.push(object);
    for (const child of object.children || []) visit(child);
  };
  result.objects.forEach(visit);
  assert.equal(allObjects.filter((object) => object.objectType === "METHOD")
    .some((object) => object.extras && object.extras.sourceProcedureKey), false);
  const call = allObjects.find((object) => object.objectType === "CALL_METHOD");
  assert.equal(call.extras.callMethod.sourceProcedureKey, undefined);
});

test("functional and constructor-chain method expressions retain their call targets", () => {
  const result = parse([
    "m1( ).",
    "lv_result = m1( ).",
    "NEW cl( )->meth( ).",
    "lv_result = NEW cl( )->meth( ).",
    "cl_demo_output=>display(\n  `Hello ` && |{ sy-uname }!|\n)."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  assert.deepEqual(result.objects.map((object) => object.objectType), [
    "CALL_METHOD", "CALL_METHOD", "CALL_METHOD", "CALL_METHOD", "CALL_METHOD"
  ]);

  const [bare, assignedBare, chained, assignedChained, multiline] = result.objects;
  assert.equal(bare.extras.callMethod.target, "m1");
  assert.deepEqual(bare.extras.callMethod.positional, []);
  assert.equal(assignedBare.extras.callMethod.target, "m1");
  assert.equal(assignedBare.extras.callMethod.receiving[0].value, "lv_result");
  assert.equal(chained.extras.callMethod.target, "NEW cl( )->meth");
  assert.equal(assignedChained.extras.callMethod.target, "NEW cl( )->meth");
  assert.equal(assignedChained.extras.callMethod.receiving[0].value, "lv_result");
  assert.equal(multiline.extras.callMethod.target, "cl_demo_output=>display");
  assert.deepEqual(multiline.extras.callMethod.positional.map(({ value }) => ({ value })), [
    { value: "`Hello ` && |{ sy-uname }!|" }
  ]);
  assert.equal(multiline.extras.callMethod.positional[0].valueRef, "SY-UNAME");
  assert.equal(multiline.extras.callMethod.positional[0].valueDecl.name, "SY-UNAME");
  assert.equal(multiline.extras.callMethod.positional[0].decls, undefined);
});

test("multiline output templates and standalone constructor expressions keep statement boundaries", () => {
  const result = parse([
    "cl_demo_output=>write( |{ lv_left } {",
    "  lv_right }| ).",
    "NEW c3( ).",
    "cl_demo_output=>display( )."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  assert.deepEqual(result.objects.map((object) => object.objectType), ["CALL_METHOD", "NEW", "CALL_METHOD"]);
  assert.equal(result.objects[0].extras.callMethod.target, "cl_demo_output=>write");
  assert.deepEqual(result.objects[0].extras.callMethod.positional, [{ value: "|{ lv_left } { lv_right }|" }]);
  assert.equal(result.objects[1].values.raw.value, "c3( )");
  assert.equal(result.objects[2].extras.callMethod.target, "cl_demo_output=>display");
});

test("legacy C CALL accepts dynamic and literal function names", () => {
  const result = parse([
    "CALL SYSTEM.",
    "CALL lv_func ID id FIELD lv_value.",
    "CALL 'SYSTEM' ID 'CMD' FIELD lv_cmd."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  assert.deepEqual(result.objects.map((object) => object.objectType), [
    "CALL_C_FUNCTION",
    "CALL_C_FUNCTION",
    "CALL_C_FUNCTION"
  ]);
  assert.equal(result.objects[0].values.cfunc.value, "SYSTEM");
  assert.equal(result.objects[1].values.cfunc.value, "lv_func");
  assert.equal(result.objects[1].values.id[0].value, "id");
  assert.equal(result.objects[1].values.field.value, "lv_value");
});

test("Native SQL and macro blocks reach the DOM without false unsupported diagnostics", () => {
  const result = parse([
    "EXEC SQL.",
    "  SELECT col INTO :lv_value FROM demo_tab;",
    "ENDEXEC. \" trailing ABAP comment",
    "DEFINE demo_macro.",
    "  WRITE / &1.",
    "END-OF-DEFINITION."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  assert.deepEqual(result.objects.map((object) => object.objectType), ["EXEC_SQL", "DEFINE"]);
  assert.match(result.objects[0].values.sql.value, /SELECT col INTO :lv_value FROM demo_tab;/);
  assert.equal(result.objects[1].values.name.value, "demo_macro");
  assert.equal(result.objects[1].children[0].objectType, "WRITE");
  assert.equal(result.ast.children[0].kind, "ExecSql");
  assert.equal(result.ast.children[1].kind, "Define");
  assert.equal(result.ast.children[1].terminator.kind, "END-OF-DEFINITION");
});

test("same-line Native SQL keeps the following statement and macro call", () => {
  const result = parse([
    "EXEC SQL. SELECT 'X' FROM db ENDEXEC. WRITE out.",
    "DEFINE foo. WRITE / &1. END-OF-DEFINITION. foo val."
  ].join("\n"));

  assert.deepEqual(result.diagnostics, []);
  assert.deepEqual(result.objects.map((object) => object.objectType), ["EXEC_SQL", "WRITE", "DEFINE", "MACRO_CALL"]);
  assert.equal(result.objects[0].values.sql.value, "SELECT 'X' FROM db");
  assert.equal(result.objects[1].values.output.value, "out");
  assert.equal(result.objects[3].values.name.value, "foo");
  assert.equal(result.objects[3].values.arguments.value, "val");
  assert.deepEqual(result.ast.children.map((node) => node.kind), ["ExecSql", "Write", "Define", "MacroCall"]);
});
