"use strict";

const assert = require("node:assert/strict");
const { test } = require("node:test");
const { loadConfigs } = require("./helpers/config-loader");
const { parseAbapText, parseAbapTextDetailed, lexAbapSource } = require("../shared/abap-parser");

const configs = loadConfigs(require("node:path").resolve(__dirname, "../configs"));

test("periods and commas inside literals do not split an ABAP statement", () => {
  const result = parseAbapTextDetailed("WRITE 'a.b,c'.\nWRITE |x.{ lv_value }.|.", configs, "lexer.abap");
  assert.equal(result.ast.children.length, 2);
  assert.equal(result.ast.children[0].raw, "WRITE 'a.b,c'.");
  assert.equal(result.ast.children[0].lineStart, 1);
  assert.equal(result.ast.children[1].lineStart, 2);
});

test("lexer exposes stable token locations for comments, pragmas, and escaped quotes", () => {
  const source = "WRITE 'it''s. fine' ##NO_TEXT. \" comment.\nWRITE `x.y`.";
  const result = lexAbapSource(source);
  const periods = result.tokens.filter((token) => token.kind === "period");
  const literals = result.tokens.filter((token) => token.kind === "literal");
  assert.equal(periods.length, 2);
  assert.deepEqual(literals.map((token) => token.raw), ["'it''s. fine'", "`x.y`"]);
  assert.equal(result.tokens.find((token) => token.kind === "pragma").raw, "##NO_TEXT");
  assert.ok(result.tokens.every((token) => token.offsetEnd > token.offsetStart));
  assert.ok(result.tokens.every((token) => token.lineStart > 0 && token.columnStart > 0));
});

test("detailed API keeps nested expression punctuation and legacy result contract", () => {
  const source = "DATA: lv_a TYPE i, lv_b TYPE i.\nlv_a = func( lv_b, 1 ).";
  const detailed = parseAbapTextDetailed(source, configs, "lexer.abap");
  const legacy = parseAbapText(source, configs, "lexer.abap");
  assert.equal(detailed.ast.kind, "Program");
  assert.equal(detailed.ast.children.length, 3);
  assert.deepEqual(Object.keys(legacy).sort(), ["decls", "file", "objects"]);
  assert.deepEqual(detailed.objects, legacy.objects);
  assert.deepEqual(detailed.decls, legacy.decls);
});

test("AST nodes use distinct source spans for chained and same-line statements", () => {
  const source = "DATA: a TYPE i, b TYPE i. WRITE a. WRITE b.";
  const { ast } = parseAbapTextDetailed(source, configs, "same-line.abap");
  assert.equal(ast.children.length, 4);
  const sourceSlices = ast.children.map((node) => source.slice(node.offsetStart, node.offsetEnd));
  assert.equal(new Set(sourceSlices).size, 4);
  assert.deepEqual(ast.children.map((node) => node.kind), ["Declaration", "Declaration", "Write", "Write"]);
  assert.deepEqual(ast.children.slice(2).map((node) => node.raw), ["WRITE a.", "WRITE b."]);
  assert.ok(ast.children[0].offsetStart < ast.children[1].offsetStart);
  assert.ok(ast.children[1].offsetStart < ast.children[2].offsetStart);
});

test("chained AST nodes retain physical source slices while legacy objects keep logical raws", () => {
  const source = "WRITE: 'A,B',\n  'C:D'.";
  const result = parseAbapTextDetailed(source, configs, "physical-chain.abap");
  assert.deepEqual(result.objects.map((object) => object.raw), ["WRITE 'A,B'.", "WRITE 'C:D'."]);
  assert.deepEqual(result.ast.children.map((node) => node.raw), ["WRITE: 'A,B',", "'C:D'."]);
  assert.deepEqual(result.ast.children.map((node) => [node.lineStart, node.offsetStart, node.offsetEnd]), [
    [1, 0, source.indexOf("\n")],
    [2, source.indexOf("'C:D'"), source.length]
  ]);
  assert.deepEqual(result.diagnostics, []);
});

test("unsupported chained items receive separate physical diagnostics", () => {
  const source = "UNSUPPORTED: first, second.";
  const result = parseAbapTextDetailed(source, configs, "unsupported-chain.abap");
  assert.deepEqual(result.ast.children.map((node) => node.raw), ["UNSUPPORTED: first,", "second."]);
  assert.deepEqual(result.diagnostics.filter((entry) => entry.code === "UNSUPPORTED_SYNTAX").map((entry) => [
    entry.offsetStart, entry.offsetEnd, entry.lineStart, entry.columnStart
  ]), [
    [0, source.indexOf(",") + 1, 1, 1],
    [source.indexOf("second."), source.length, 1, source.indexOf("second.") + 1]
  ]);
});

test("a continued statement and two chains on one line use their own source spans", () => {
  const source = "WRITE\n a. CALL: METHOD lcl=>one, FUNCTION 'Z_TWO'. CLEAR: x, y.";
  const result = parseAbapTextDetailed(source, configs);
  assert.deepEqual(result.ast.children.map(node => [node.kind, node.raw]), [
    ["Write", "WRITE\n a."], ["CallMethod", "CALL: METHOD lcl=>one,"], ["CallFunction", "FUNCTION 'Z_TWO'."],
    ["Clear", "CLEAR: x,"], ["Clear", "y."]
  ]);
});

test("same-line declarations preserve physical columns across nested struct types and data instances", () => {
  const lines = [
    "  WRITE 'x.y'. TYPES: BEGIN OF ty, zip TYPE i, zip_ext TYPE string, END OF ty.",
    "  DATA: left TYPE ty, right TYPE ty, plain TYPE",
    "          string. DATA: BEGIN OF item, zip TYPE i, END OF item."
  ];
  const { decls } = parseAbapText(lines.join("\r\n"), configs);
  const rangeOf = name => decls.find(decl => decl.name === name).sourceRange;
  for (const [name, line, text] of [
    ["left", 2, "left TYPE ty"], ["right", 2, "right TYPE ty"],
    ["left-zip", 1, "zip TYPE i"], ["right-zip", 1, "zip TYPE i"],
    ["right-zip_ext", 1, "zip_ext TYPE string"], ["item-zip", 3, "zip TYPE i"]
  ]) {
    const columnStart = lines[line - 1].indexOf(text) + 1;
    assert.deepEqual(rangeOf(name), { lineStart: line, columnStart, lineEnd: line, columnEnd: columnStart + text.length }, name);
  }
  assert.deepEqual(rangeOf("plain"), {
    lineStart: 2, columnStart: lines[1].indexOf("plain") + 1, lineEnd: 3, columnEnd: lines[2].indexOf(".") + 1
  });
});

test("same-line class attributes, static locals and constants bind their own struct field", () => {
  const lines = [
    "CLASS demo DEFINITION.", "PUBLIC SECTION.",
    "CLASS-DATA: BEGIN OF store, a TYPE i, b TYPE i, END OF store.",
    "CLASS-METHODS run.", "ENDCLASS.", "CLASS demo IMPLEMENTATION.", "METHOD run.",
    "STATICS: BEGIN OF saved, a TYPE i, b TYPE i, END OF saved.",
    "CONSTANTS: BEGIN OF fixed, a TYPE i VALUE 1, b TYPE i VALUE 2, END OF fixed.",
    "CALL FUNCTION 'Z' EXPORTING x = store-b y = saved-b z = fixed-b.",
    "ENDMETHOD.", "ENDCLASS."
  ];
  const parsed = parseAbapText(lines.join("\n"), configs);
  const method = parsed.objects[1].children.find(obj => obj.objectType === "METHOD");
  const call = method.children.find(obj => obj.objectType === "CALL_FUNCTION");
  const roots = call.extras.callFunction.exporting.map(entry => entry.valueDecl);
  assert.deepEqual(roots.map(root => root.name), ["store-b", "saved-b", "fixed-b"]);
  for (const [index, root] of roots.entries()) {
    const line = [3, 8, 9][index];
    assert.equal(root.sourceRange.lineStart, line);
    assert.equal(root.sourceRange.columnStart, lines[line - 1].indexOf("b TYPE") + 1);
  }
});
