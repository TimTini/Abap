"use strict";

const assert = require("assert");
const { test } = require("node:test");
const { defineFocusedTest } = require("./helpers/test-focus");
const {
  findObject,
  flattenObjects,
  getValueEntry,
  parse
} = require("./helpers/parser-test-helpers");

function testReadTableWithKeyConditions() {
  const code = [
    "DATA p_user TYPE syuname.",
    "DATA lv_active TYPE abap_bool.",
    "READ TABLE lt_user WITH KEY uname = p_user active = lv_active INTO ls_user.",
    ""
  ].join("\n");
  const result = parse(code);
  const objects = flattenObjects(result.objects);
  const readTable = findObject(objects, "READ_TABLE");
  assert(readTable && readTable.extras && readTable.extras.readTable, "Expected READ_TABLE extras.");

  const conditions = Array.isArray(readTable.extras.readTable.conditions) ? readTable.extras.readTable.conditions : [];
  assert.strictEqual(conditions.length, 2);
  assert.strictEqual(conditions[0].leftOperand, "uname");
  assert.strictEqual(conditions[0].rightOperand, "p_user");
  assert.strictEqual(conditions[0].comparisonOperator, "=");
  assert.strictEqual(conditions[0].logicalConnector, "AND");
  assert.strictEqual(conditions[0].rightOperandRef, "p_user");
  assert(conditions[0].rightOperandDecl, "Expected decl for right operand p_user.");
  assert.strictEqual(conditions[0].rightOperandDecl.name, "p_user");

  assert.strictEqual(conditions[1].leftOperand, "active");
  assert.strictEqual(conditions[1].rightOperand, "lv_active");
  assert.strictEqual(conditions[1].comparisonOperator, "=");
  assert.strictEqual(conditions[1].logicalConnector, "");
  assert.strictEqual(conditions[1].rightOperandRef, "lv_active");
  assert(conditions[1].rightOperandDecl, "Expected decl for right operand lv_active.");
  assert.strictEqual(conditions[1].rightOperandDecl.name, "lv_active");
}

function testReadTableWithTableKeyConditions() {
  const code = [
    "DATA p_user TYPE syuname.",
    "READ TABLE lt_user WITH TABLE KEY primary_key COMPONENTS uname = p_user OR active = abap_true INTO ls_user.",
    ""
  ].join("\n");
  const result = parse(code);
  const objects = flattenObjects(result.objects);
  const readTable = findObject(objects, "READ_TABLE");
  assert(readTable && readTable.extras && readTable.extras.readTable, "Expected READ_TABLE extras.");

  const extras = readTable.extras.readTable;
  assert.strictEqual(extras.withTableKeyRaw, "primary_key COMPONENTS uname = p_user OR active = abap_true");

  const conditions = Array.isArray(extras.conditions) ? extras.conditions : [];
  assert.strictEqual(conditions.length, 2);
  assert.strictEqual(conditions[0].leftOperand, "uname");
  assert.strictEqual(conditions[0].rightOperand, "p_user");
  assert.strictEqual(conditions[0].comparisonOperator, "=");
  assert.strictEqual(conditions[0].logicalConnector, "OR");
  assert.strictEqual(conditions[0].rightOperandRef, "p_user");
  assert(conditions[0].rightOperandDecl, "Expected decl for right operand p_user.");
  assert.strictEqual(conditions[0].rightOperandDecl.name, "p_user");

  assert.strictEqual(conditions[1].leftOperand, "active");
  assert.strictEqual(conditions[1].rightOperand, "abap_true");
  assert.strictEqual(conditions[1].comparisonOperator, "=");
  assert.strictEqual(conditions[1].logicalConnector, "");
  assert.strictEqual(conditions[1].rightOperandRef, "abap_true");
  assert(conditions[1].rightOperandDecl, "Expected system decl for right operand abap_true.");
  assert.strictEqual(conditions[1].rightOperandDecl.objectType, "SYSTEM");
  assert.strictEqual(conditions[1].rightOperandDecl.name, "ABAP_TRUE");
}

function testWhereConditionExtrasForSimilarStatements() {
  const code = [
    "DATA p_user TYPE syuname.",
    "LOOP AT lt_user INTO ls_user WHERE uname = p_user AND active = abap_true.",
    "ENDLOOP.",
    "MODIFY lt_user FROM ls_user WHERE uname = p_user.",
    "DELETE lt_user WHERE active = abap_false.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);

  const loopAt = findObject(objects, "LOOP_AT_ITAB");
  assert(loopAt && loopAt.extras && loopAt.extras.loopAtItab, "Expected LOOP_AT_ITAB extras.");
  assert.deepStrictEqual(
    loopAt.extras.loopAtItab.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "uname",
        rightOperand: "p_user",
        comparisonOperator: "=",
        logicalConnector: "AND"
      },
      {
        leftOperand: "active",
        rightOperand: "abap_true",
        comparisonOperator: "=",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(loopAt.extras.loopAtItab.conditions[0].rightOperandRef, "p_user");
  assert(loopAt.extras.loopAtItab.conditions[0].rightOperandDecl, "Expected decl for LOOP condition right operand.");
  assert.strictEqual(loopAt.extras.loopAtItab.conditions[0].rightOperandDecl.name, "p_user");

  const modify = findObject(objects, "MODIFY_ITAB");
  assert(modify && modify.extras && modify.extras.modifyItab, "Expected MODIFY_ITAB extras.");
  assert.deepStrictEqual(
    modify.extras.modifyItab.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "uname",
        rightOperand: "p_user",
        comparisonOperator: "=",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(modify.extras.modifyItab.conditions[0].rightOperandRef, "p_user");
  assert(modify.extras.modifyItab.conditions[0].rightOperandDecl, "Expected decl for MODIFY condition right operand.");
  assert.strictEqual(modify.extras.modifyItab.conditions[0].rightOperandDecl.name, "p_user");

  const del = findObject(objects, "DELETE_ITAB");
  assert(del && del.extras && del.extras.deleteItab, "Expected DELETE_ITAB extras.");
  assert.deepStrictEqual(
    del.extras.deleteItab.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "active",
        rightOperand: "abap_false",
        comparisonOperator: "=",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(del.extras.deleteItab.conditions[0].rightOperandRef, "abap_false");
  assert(del.extras.deleteItab.conditions[0].rightOperandDecl, "Expected system decl for DELETE condition right operand.");
  assert.strictEqual(del.extras.deleteItab.conditions[0].rightOperandDecl.objectType, "SYSTEM");
}

function testConditionExtrasForIfElseifSelectAndPerform() {
  const code = [
    "DATA p_user TYPE syuname.",
    "DATA p_flag TYPE abap_bool.",
    "IF p_user = p_user AND p_flag = abap_true.",
    "ELSEIF p_user = p_user OR p_flag = abap_false.",
    "ENDIF.",
    "SELECT bname FROM usr02 WHERE bname = p_user GROUP BY bname HAVING bname = p_user ORDER BY bname.",
    "PERFORM main IN PROGRAM zprog IF FOUND.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);

  const ifObj = findObject(objects, "IF");
  assert(ifObj && ifObj.extras && ifObj.extras.ifCondition, "Expected IF condition extras.");
  assert.strictEqual(ifObj.extras.ifCondition.conditionRaw, "p_user = p_user AND p_flag = abap_true");
  assert.strictEqual(ifObj.extras.ifCondition.conditions.length, 2);
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].leftOperand, "p_user");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperand, "p_user");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].comparisonOperator, "=");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].logicalConnector, "AND");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandRef, "p_user");
  assert(ifObj.extras.ifCondition.conditions[0].rightOperandDecl, "Expected decl for IF right operand.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandDecl.name, "p_user");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].leftOperand, "p_flag");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperand, "abap_true");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].logicalConnector, "");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandRef, "abap_true");
  assert(ifObj.extras.ifCondition.conditions[1].rightOperandDecl, "Expected system decl for IF right operand.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandDecl.objectType, "SYSTEM");

  const ifValue = getValueEntry(ifObj.values, "condition");
  assert(ifValue, "Expected IF values.condition.");
  assert.strictEqual(ifValue.value, "p_user = p_user AND p_flag = abap_true");
  assert.strictEqual(ifValue.declRef, "p_user");

  const elseifObj = findObject(objects, "ELSEIF");
  assert(elseifObj && elseifObj.extras && elseifObj.extras.ifCondition, "Expected ELSEIF condition extras.");
  assert.strictEqual(elseifObj.extras.ifCondition.conditionRaw, "p_user = p_user OR p_flag = abap_false");
  assert.strictEqual(elseifObj.extras.ifCondition.conditions.length, 2);
  assert.strictEqual(elseifObj.extras.ifCondition.conditions[0].logicalConnector, "OR");
  assert.strictEqual(elseifObj.extras.ifCondition.conditions[1].rightOperandRef, "abap_false");
  assert(elseifObj.extras.ifCondition.conditions[1].rightOperandDecl, "Expected system decl for ELSEIF right operand.");
  assert.strictEqual(elseifObj.extras.ifCondition.conditions[1].rightOperandDecl.objectType, "SYSTEM");

  const selectObj = findObject(objects, "SELECT");
  assert(selectObj && selectObj.extras && selectObj.extras.select, "Expected SELECT condition extras.");
  assert.strictEqual(selectObj.extras.select.whereRaw, "bname = p_user");
  assert.strictEqual(selectObj.extras.select.whereConditions.length, 1);
  assert.strictEqual(selectObj.extras.select.whereConditions[0].leftOperand, "bname");
  assert.strictEqual(selectObj.extras.select.whereConditions[0].rightOperand, "p_user");
  assert.strictEqual(selectObj.extras.select.whereConditions[0].rightOperandRef, "p_user");
  assert(selectObj.extras.select.whereConditions[0].rightOperandDecl, "Expected decl for SELECT WHERE right operand.");
  assert.strictEqual(selectObj.extras.select.whereConditions[0].rightOperandDecl.name, "p_user");
  assert.strictEqual(selectObj.extras.select.havingRaw, "bname = p_user");
  assert.strictEqual(selectObj.extras.select.havingConditions.length, 1);
  assert.strictEqual(selectObj.extras.select.havingConditions[0].rightOperandRef, "p_user");
  assert(selectObj.extras.select.havingConditions[0].rightOperandDecl, "Expected decl for SELECT HAVING right operand.");
  assert.strictEqual(selectObj.extras.select.havingConditions[0].rightOperandDecl.name, "p_user");

  const performObj = findObject(objects, "PERFORM");
  assert(performObj && performObj.extras && performObj.extras.performCall, "Expected PERFORM extras.");
  assert.strictEqual(performObj.extras.performCall.form, "main");
  assert.strictEqual(performObj.extras.performCall.program, "zprog");
  assert.strictEqual(performObj.extras.performCall.ifFound, true);
  assert.strictEqual(Object.hasOwn(performObj.extras.performCall, "ifCondition"), false);
  assert.strictEqual(Object.hasOwn(performObj.extras.performCall, "ifConditions"), false);

  const programPerformObj = parse("PERFORM main IN PROGRAM zprog IF FOUND.").objects.find((obj) => obj.objectType === "PERFORM");
  assert(programPerformObj && programPerformObj.extras && programPerformObj.extras.performCall);
  assert.strictEqual(programPerformObj.extras.performCall.program, "zprog");
  assert.strictEqual(programPerformObj.extras.performCall.ifFound, true);

  const internalPerformWithParams = parse([
    "DATA p_user TYPE string.",
    "PERFORM main USING p_user."
  ].join("\n")).objects.find((obj) => obj.objectType === "PERFORM");
  assert(internalPerformWithParams && internalPerformWithParams.extras && internalPerformWithParams.extras.performCall);
  assert.strictEqual(internalPerformWithParams.extras.performCall.ifFound, false);
  assert.strictEqual(internalPerformWithParams.extras.performCall.using[0].value, "p_user");
  assert.strictEqual(internalPerformWithParams.extras.performCall.using[0].valueDecl.name, "p_user");

  const externalPerformWithParams = parse([
    "DATA p_user TYPE string.",
    "PERFORM main IN PROGRAM zprog IF FOUND USING p_user."
  ].join("\n")).objects.find((obj) => obj.objectType === "PERFORM");
  assert(externalPerformWithParams && externalPerformWithParams.extras && externalPerformWithParams.extras.performCall);
  assert.strictEqual(externalPerformWithParams.extras.performCall.ifFound, true);
  assert.strictEqual(externalPerformWithParams.extras.performCall.using[0].value, "p_user");
  assert.strictEqual(externalPerformWithParams.extras.performCall.using[0].valueDecl.name, "p_user");

  const legacyStaticExternalWithParams = parse([
    "DATA p_user TYPE string.",
    "PERFORM main(zprog) IF FOUND USING p_user."
  ].join("\n")).objects.find((obj) => obj.objectType === "PERFORM");
  assert(legacyStaticExternalWithParams && legacyStaticExternalWithParams.extras && legacyStaticExternalWithParams.extras.performCall);
  assert.strictEqual(legacyStaticExternalWithParams.extras.performCall.ifFound, true);
  assert.strictEqual(legacyStaticExternalWithParams.extras.performCall.form, "main");
  assert.strictEqual(legacyStaticExternalWithParams.extras.performCall.program, "zprog");
  assert.strictEqual(legacyStaticExternalWithParams.extras.performCall.using[0].value, "p_user");

  const externalPerformWithInvalidTrailingIfFound = parse([
    "DATA p_user TYPE string.",
    "PERFORM main(zprog) USING p_user IF FOUND."
  ].join("\n")).objects.find((obj) => obj.objectType === "PERFORM");
  assert(externalPerformWithInvalidTrailingIfFound && externalPerformWithInvalidTrailingIfFound.extras && externalPerformWithInvalidTrailingIfFound.extras.performCall);
  assert.strictEqual(externalPerformWithInvalidTrailingIfFound.extras.performCall.ifFound, false);
  assert.strictEqual(externalPerformWithInvalidTrailingIfFound.extras.performCall.using[0].value, "p_user");

  const dynamicPerformObj = parse("PERFORM (lv_subr) IN PROGRAM (lv_prog) IF FOUND.").objects.find((obj) => obj.objectType === "PERFORM");
  assert(dynamicPerformObj && dynamicPerformObj.extras && dynamicPerformObj.extras.performCall);
  assert.strictEqual(dynamicPerformObj.extras.performCall.form, "(lv_subr)");
  assert.strictEqual(dynamicPerformObj.extras.performCall.program, "(lv_prog)");
  assert.strictEqual(dynamicPerformObj.extras.performCall.ifFound, true);
}

function testConditionOperatorMatrix() {
  const code = [
    "DATA lv_a TYPE i.",
    "DATA lv_b TYPE i.",
    "DATA lv_low TYPE i.",
    "DATA lv_high TYPE i.",
    "DATA lv_text TYPE string.",
    "DATA lv_mask TYPE string.",
    "DATA lt_allowed TYPE RANGE OF i.",
    "IF lv_a NE lv_b AND lv_a BT lv_low AND lv_high AND lv_text CP lv_mask AND lv_a IN lt_allowed.",
    "ENDIF.",
    "READ TABLE lt_data WITH KEY col_a NE lv_b col_b BT lv_low AND lv_high col_c CP lv_mask col_d IN lt_allowed INTO ls_data.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);

  const ifObj = findObject(objects, "IF");
  assert(ifObj && ifObj.extras && ifObj.extras.ifCondition, "Expected IF condition extras for operator matrix.");
  assert.deepStrictEqual(
    ifObj.extras.ifCondition.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "lv_a",
        rightOperand: "lv_b",
        comparisonOperator: "NE",
        logicalConnector: "AND"
      },
      {
        leftOperand: "lv_a",
        rightOperand: "lv_low AND lv_high",
        comparisonOperator: "BT",
        logicalConnector: "AND"
      },
      {
        leftOperand: "lv_text",
        rightOperand: "lv_mask",
        comparisonOperator: "CP",
        logicalConnector: "AND"
      },
      {
        leftOperand: "lv_a",
        rightOperand: "lt_allowed",
        comparisonOperator: "IN",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandRef, "lv_b");
  assert(ifObj.extras.ifCondition.conditions[0].rightOperandDecl, "Expected decl for IF NE right operand.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandDecl.name, "lv_b");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandRef, "lv_low");
  assert(ifObj.extras.ifCondition.conditions[1].rightOperandDecl, "Expected decl for IF BT right operand.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandDecl.name, "lv_low");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[2].rightOperandRef, "lv_mask");
  assert(ifObj.extras.ifCondition.conditions[2].rightOperandDecl, "Expected decl for IF CP right operand.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[2].rightOperandDecl.name, "lv_mask");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[3].rightOperandRef, "lt_allowed");
  assert(ifObj.extras.ifCondition.conditions[3].rightOperandDecl, "Expected decl for IF IN right operand.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[3].rightOperandDecl.name, "lt_allowed");

  const readObj = findObject(objects, "READ_TABLE");
  assert(readObj && readObj.extras && readObj.extras.readTable, "Expected READ_TABLE condition extras for operator matrix.");
  assert.deepStrictEqual(
    readObj.extras.readTable.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "col_a",
        rightOperand: "lv_b",
        comparisonOperator: "NE",
        logicalConnector: "AND"
      },
      {
        leftOperand: "col_b",
        rightOperand: "lv_low AND lv_high",
        comparisonOperator: "BT",
        logicalConnector: "AND"
      },
      {
        leftOperand: "col_c",
        rightOperand: "lv_mask",
        comparisonOperator: "CP",
        logicalConnector: "AND"
      },
      {
        leftOperand: "col_d",
        rightOperand: "lt_allowed",
        comparisonOperator: "IN",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperandRef, "lv_b");
  assert(readObj.extras.readTable.conditions[0].rightOperandDecl, "Expected decl for READ NE right operand.");
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperandDecl.name, "lv_b");
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperandRef, "lv_low");
  assert(readObj.extras.readTable.conditions[1].rightOperandDecl, "Expected decl for READ BT right operand.");
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperandDecl.name, "lv_low");
  assert.strictEqual(readObj.extras.readTable.conditions[2].rightOperandRef, "lv_mask");
  assert(readObj.extras.readTable.conditions[2].rightOperandDecl, "Expected decl for READ CP right operand.");
  assert.strictEqual(readObj.extras.readTable.conditions[2].rightOperandDecl.name, "lv_mask");
  assert.strictEqual(readObj.extras.readTable.conditions[3].rightOperandRef, "lt_allowed");
  assert(readObj.extras.readTable.conditions[3].rightOperandDecl, "Expected decl for READ IN right operand.");
  assert.strictEqual(readObj.extras.readTable.conditions[3].rightOperandDecl.name, "lt_allowed");
}

function testBetweenConditionBoundsAndConnectors() {
  const code = [
    "DATA lv_value TYPE i.",
    "DATA lv_low TYPE i.",
    "DATA lv_high TYPE i.",
    "DATA lv_other TYPE i.",
    "DATA lv_expected TYPE i.",
    "IF lv_value BETWEEN lv_low AND lv_high AND lv_other = lv_expected OR lv_value NOT BETWEEN lv_low AND lv_high.",
    "ENDIF.",
    "READ TABLE lt_data WITH KEY col_value NOT BETWEEN lv_low AND lv_high col_other = lv_expected INTO ls_data.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);
  const ifObj = findObject(objects, "IF");
  assert(ifObj && ifObj.extras && ifObj.extras.ifCondition, "Expected IF condition extras for BETWEEN.");
  assert.deepStrictEqual(
    ifObj.extras.ifCondition.conditions.map((condition) => ({
      leftOperand: condition.leftOperand,
      rightOperand: condition.rightOperand,
      comparisonOperator: condition.comparisonOperator,
      logicalConnector: condition.logicalConnector,
      lowerOperand: condition.lowerOperand,
      upperOperand: condition.upperOperand,
      lowerOperandRef: condition.lowerOperandRef,
      upperOperandRef: condition.upperOperandRef
    })),
    [
      {
        leftOperand: "lv_value",
        rightOperand: "lv_low AND lv_high",
        comparisonOperator: "BETWEEN",
        logicalConnector: "AND",
        lowerOperand: "lv_low",
        upperOperand: "lv_high",
        lowerOperandRef: "lv_low",
        upperOperandRef: "lv_high"
      },
      {
        leftOperand: "lv_other",
        rightOperand: "lv_expected",
        comparisonOperator: "=",
        logicalConnector: "OR",
        lowerOperand: undefined,
        upperOperand: undefined,
        lowerOperandRef: undefined,
        upperOperandRef: undefined
      },
      {
        leftOperand: "lv_value",
        rightOperand: "lv_low AND lv_high",
        comparisonOperator: "NOT BETWEEN",
        logicalConnector: "",
        lowerOperand: "lv_low",
        upperOperand: "lv_high",
        lowerOperandRef: "lv_low",
        upperOperandRef: "lv_high"
      }
    ]
  );
  const first = ifObj.extras.ifCondition.conditions[0];
  assert.strictEqual(first.rightOperandRef, "lv_low");
  assert.strictEqual(first.rightOperandDecl.name, "lv_low");
  assert.strictEqual(first.lowerOperandDecl.name, "lv_low");
  assert.strictEqual(first.upperOperandDecl.name, "lv_high");

  const readObj = findObject(objects, "READ_TABLE");
  assert(readObj && readObj.extras && readObj.extras.readTable, "Expected READ_TABLE condition extras for NOT BETWEEN.");
  const readConditions = readObj.extras.readTable.conditions;
  assert.strictEqual(readConditions.length, 2);
  assert.strictEqual(readConditions[0].comparisonOperator, "NOT BETWEEN");
  assert.strictEqual(readConditions[0].lowerOperand, "lv_low");
  assert.strictEqual(readConditions[0].upperOperand, "lv_high");
  assert.strictEqual(readConditions[0].lowerOperandDecl.name, "lv_low");
  assert.strictEqual(readConditions[0].upperOperandDecl.name, "lv_high");
  assert.strictEqual(readConditions[0].logicalConnector, "AND");
  assert.strictEqual(readConditions[1].leftOperand, "col_other");
  assert.strictEqual(readConditions[1].logicalConnector, "");
}

function testMultilineBetweenAndNonRangeConditionMix() {
  const code = [
    "DATA lv_value TYPE i.",
    "DATA lv_low TYPE i.",
    "DATA lv_high TYPE i.",
    "DATA lv_other TYPE i.",
    "DATA lv_expected TYPE i.",
    "IF lv_value BETWEEN lv_low",
    "   AND lv_high",
    "   AND lv_other = lv_expected",
    "   OR lv_value NOT BETWEEN lv_low",
    "   AND lv_high.",
    "ENDIF.",
    ""
  ].join("\n");
  const ifObj = findObject(flattenObjects(parse(code).objects), "IF");
  const conditions = ifObj && ifObj.extras && ifObj.extras.ifCondition && ifObj.extras.ifCondition.conditions;
  assert(Array.isArray(conditions), "Expected multiline IF conditions.");
  assert.strictEqual(conditions.length, 3);
  assert.strictEqual(conditions[0].comparisonOperator, "BETWEEN");
  assert.strictEqual(conditions[0].lowerOperand, "lv_low");
  assert.strictEqual(conditions[0].upperOperand, "lv_high");
  assert.strictEqual(conditions[0].logicalConnector, "AND");
  assert.strictEqual(conditions[1].comparisonOperator, "=");
  assert.strictEqual(conditions[1].logicalConnector, "OR");
  assert.strictEqual(conditions[2].comparisonOperator, "NOT BETWEEN");
  assert.strictEqual(conditions[2].lowerOperandDecl.name, "lv_low");
  assert.strictEqual(conditions[2].upperOperandDecl.name, "lv_high");
}

function testIsInitialAndIsNotInitialConditions() {
  const code = [
    "DATA lv_a TYPE string.",
    "DATA lv_b TYPE string.",
    "IF lv_a IS INITIAL OR lv_b IS NOT INITIAL.",
    "ENDIF.",
    "READ TABLE lt_data WITH KEY col_a IS INITIAL col_b IS NOT INITIAL INTO ls_data.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);

  const ifObj = findObject(objects, "IF");
  assert(ifObj && ifObj.extras && ifObj.extras.ifCondition, "Expected IF extras for IS INITIAL patterns.");
  assert.deepStrictEqual(
    ifObj.extras.ifCondition.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "lv_a",
        rightOperand: "INITIAL",
        comparisonOperator: "IS",
        logicalConnector: "OR"
      },
      {
        leftOperand: "lv_b",
        rightOperand: "INITIAL",
        comparisonOperator: "IS NOT",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].leftOperandRef, "lv_a");
  assert(ifObj.extras.ifCondition.conditions[0].leftOperandDecl, "Expected decl for lv_a.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].leftOperandDecl.name, "lv_a");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandRef, undefined);
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandRef, undefined);
  assert(ifObj.extras.ifCondition.conditions[0].rightOperandDecl, "Expected synthetic decl for INITIAL.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandDecl.objectType, "SYSTEM");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandDecl.name, "INITIAL");
  assert(ifObj.extras.ifCondition.conditions[1].rightOperandDecl, "Expected synthetic decl for INITIAL after IS NOT.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandDecl.objectType, "SYSTEM");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperandDecl.name, "INITIAL");

  const readObj = findObject(objects, "READ_TABLE");
  assert(readObj && readObj.extras && readObj.extras.readTable, "Expected READ_TABLE extras for IS INITIAL patterns.");
  assert.deepStrictEqual(
    readObj.extras.readTable.conditions.map((cond) => ({
      leftOperand: cond.leftOperand,
      rightOperand: cond.rightOperand,
      comparisonOperator: cond.comparisonOperator,
      logicalConnector: cond.logicalConnector
    })),
    [
      {
        leftOperand: "col_a",
        rightOperand: "INITIAL",
        comparisonOperator: "IS",
        logicalConnector: "AND"
      },
      {
        leftOperand: "col_b",
        rightOperand: "INITIAL",
        comparisonOperator: "IS NOT",
        logicalConnector: ""
      }
    ]
  );
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperandRef, undefined);
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperandRef, undefined);
  assert(readObj.extras.readTable.conditions[0].rightOperandDecl, "Expected synthetic decl for READ INITIAL.");
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperandDecl.name, "INITIAL");
  assert(readObj.extras.readTable.conditions[1].rightOperandDecl, "Expected synthetic decl for READ INITIAL after IS NOT.");
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperandDecl.name, "INITIAL");
}

function testImplicitSplitOnlyForReadTable() {
  const code = [
    "DATA gv_cnt TYPE i.",
    "PARAMETERS p_flag TYPE abap_bool.",
    "DATA lv_other TYPE abap_bool.",
    "IF gv_cnt > 0 AND p_flag = abap_true lv_other = abap_false.",
    "ENDIF.",
    "READ TABLE lt_data WITH KEY col_a = gv_cnt col_b = p_flag col_c = lv_other INTO ls_data.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);

  const ifObj = findObject(objects, "IF");
  assert(ifObj && ifObj.extras && ifObj.extras.ifCondition, "Expected IF extras for implicit split test.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions.length, 2);
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].leftOperand, "gv_cnt");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperand, "0");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].leftOperand, "p_flag");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].comparisonOperator, "=");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[1].rightOperand, "abap_true lv_other = abap_false");

  const readObj = findObject(objects, "READ_TABLE");
  assert(readObj && readObj.extras && readObj.extras.readTable, "Expected READ_TABLE extras for implicit split test.");
  assert.strictEqual(readObj.extras.readTable.conditions.length, 3);
  assert.strictEqual(readObj.extras.readTable.conditions[0].leftOperand, "col_a");
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperand, "gv_cnt");
  assert.strictEqual(readObj.extras.readTable.conditions[1].leftOperand, "col_b");
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperand, "p_flag");
  assert.strictEqual(readObj.extras.readTable.conditions[2].leftOperand, "col_c");
  assert.strictEqual(readObj.extras.readTable.conditions[2].rightOperand, "lv_other");
}

function testConditionOperandsAlwaysHaveDecl() {
  const code = [
    "DATA gv_cnt TYPE i.",
    "IF gv_cnt > 0.",
    "ENDIF.",
    "READ TABLE lt_data WITH KEY col_a = 0 col_b = 'X' INTO ls_data.",
    ""
  ].join("\n");

  const result = parse(code);
  const objects = flattenObjects(result.objects);

  const ifObj = findObject(objects, "IF");
  assert(ifObj && ifObj.extras && ifObj.extras.ifCondition, "Expected IF extras for literal operand test.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions.length, 1);
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].leftOperandRef, "gv_cnt");
  assert(ifObj.extras.ifCondition.conditions[0].leftOperandDecl, "Expected left decl for IF gv_cnt.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].leftOperandDecl.name, "gv_cnt");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandRef, undefined);
  assert(ifObj.extras.ifCondition.conditions[0].rightOperandDecl, "Expected synthetic right decl for IF literal.");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandDecl.objectType, "CONDITION_VALUE");
  assert.strictEqual(ifObj.extras.ifCondition.conditions[0].rightOperandDecl.name, "0");

  const readObj = findObject(objects, "READ_TABLE");
  assert(readObj && readObj.extras && readObj.extras.readTable, "Expected READ_TABLE extras for literal operand test.");
  assert.strictEqual(readObj.extras.readTable.conditions.length, 2);
  assert.strictEqual(readObj.extras.readTable.conditions[0].leftOperandRef, "col_a");
  assert(readObj.extras.readTable.conditions[0].leftOperandDecl, "Expected synthetic left decl for READ field col_a.");
  assert.strictEqual(readObj.extras.readTable.conditions[0].leftOperandDecl.objectType, "CONDITION_VALUE");
  assert.strictEqual(readObj.extras.readTable.conditions[0].leftOperandDecl.name, "col_a");
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperandRef, undefined);
  assert(readObj.extras.readTable.conditions[0].rightOperandDecl, "Expected synthetic right decl for READ literal 0.");
  assert.strictEqual(readObj.extras.readTable.conditions[0].rightOperandDecl.name, "0");
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperandRef, undefined);
  assert(readObj.extras.readTable.conditions[1].rightOperandDecl, "Expected synthetic right decl for READ literal 'X'.");
  assert.strictEqual(readObj.extras.readTable.conditions[1].rightOperandDecl.name, "'X'");
}

defineFocusedTest(test, "parser condition regression", ["conditions"], async (t) => {
  await t.test("read table with key conditions", () => {
    testReadTableWithKeyConditions();
  });

  await t.test("read table with table key conditions", () => {
    testReadTableWithTableKeyConditions();
  });

  await t.test("where condition extras for similar statements", () => {
    testWhereConditionExtrasForSimilarStatements();
  });

  await t.test("condition extras for if elseif select and perform", () => {
    testConditionExtrasForIfElseifSelectAndPerform();
  });

  await t.test("condition operator matrix", () => {
    testConditionOperatorMatrix();
  });

  await t.test("between condition bounds and connectors", () => {
    testBetweenConditionBoundsAndConnectors();
  });

  await t.test("multiline between and non-range condition mix", () => {
    testMultilineBetweenAndNonRangeConditionMix();
  });

  await t.test("is initial and is not initial conditions", () => {
    testIsInitialAndIsNotInitialConditions();
  });

  await t.test("implicit split only for read table", () => {
    testImplicitSplitOnlyForReadTable();
  });

  await t.test("condition operands always have decl", () => {
    testConditionOperandsAlwaysHaveDecl();
  });
});

defineFocusedTest(test, "a local structure shadows the entire global field path", ["conditions"], () => {
  const result = parse([
    "DATA: BEGIN OF row, id TYPE i, END OF row.",
    "FORM f.",
    "  DATA: BEGIN OF row, code TYPE i, END OF row.",
    "  IF row-code = row-id. ENDIF.",
    "ENDFORM.",
    "IF row-id = 1. ENDIF."
  ].join("\n"));
  const conditions = flattenObjects(result.objects).filter(node => node.objectType === "IF")
    .map(node => node.extras.ifCondition.conditions[0]);
  assert.equal(conditions[0].leftOperandDecl.scopeLabel, "FORM:F");
  assert.equal(conditions[0].rightOperandDecl.objectType, "CONDITION_VALUE");
  assert.equal(conditions[1].leftOperandDecl.scopeLabel, "GLOBAL");
  assert.equal(conditions[1].leftOperandDecl.lineStart, 1);
});
