"use strict";

const fs = require("node:fs");
const path = require("node:path");
const { loadConfigs } = require("../tests/helpers/config-loader");
const parser = require("../shared/abap-parser");

const repoRoot = path.resolve(__dirname, "..");
const configsDir = path.join(repoRoot, "configs");
const inventoryPath = path.join(repoRoot, "tests", "fixtures", "parser", "sap-latest-coverage.json");
const outputPath = path.join(__dirname, "abap-config-parse-results.json");

const configs = loadConfigs(configsDir);
const inventory = JSON.parse(fs.readFileSync(inventoryPath, "utf8"));
const configsByFile = new Map(configs.map((config) => [config._sourceFile, config]));

function flatten(objects) {
  return (objects || []).flatMap((object) => [object, ...flatten(object.children)]);
}

function compactValue(value) {
  if (Array.isArray(value)) return value.map(compactValue);
  if (!value || typeof value !== "object") return value;
  const output = {};
  for (const [key, entry] of Object.entries(value)) {
    if (key === "parent" || key === "children" || key === "valueDecl" || key === "leftOperandDecl" || key === "rightOperandDecl") continue;
    output[key] = compactValue(entry);
  }
  return output;
}

function actualType(objects) {
  return objects.length ? objects[0].objectType : null;
}

function getPath(value, dottedPath) {
  return dottedPath.split(".").reduce((current, key) => current == null ? undefined : current[key], value);
}

function sameJson(left, right) {
  return JSON.stringify(left) === JSON.stringify(right);
}

function findAbapFiles(directory) {
  return fs.readdirSync(directory, { withFileTypes: true }).flatMap((entry) => {
    const target = path.join(directory, entry.name);
    if (entry.isDirectory()) return findAbapFiles(target);
    return entry.isFile() && entry.name.toLowerCase().endsWith(".abap") ? [target] : [];
  });
}

function matcherTokens(config) {
  const match = config.match || {};
  if (match.type) return { type: String(match.type), startTokens: [] };
  if (match.startTokens && match.startTokens.length) return { type: "prefix", startTokens: match.startTokens };
  if (match.startKeyword) return { type: "prefix", startTokens: [match.startKeyword] };
  return { type: "none", startTokens: [] };
}

function inputMatchesMatcher(source, config, searchAnywhere = false) {
  const matcher = matcherTokens(config);
  if (matcher.type === "assignment") {
    return parser.parseAbapText(source, [config], "matcher.abap").objects.some((object) => object.objectType === config.object);
  }
  if (matcher.type === "methodCallExpr") {
    return parser.parseAbapText(source, [config], "matcher.abap").objects.some((object) => object.objectType === config.object);
  }
  const tokens = parser.lexAbapSource(source).tokens.filter((token) => token.kind !== "comment" && token.kind !== "literal");
  if (!matcher.startTokens.length) return false;
  const indexes = searchAnywhere ? tokens.map((_, index) => index) : [0];
  return indexes.some((index) => matcher.startTokens.every((token, offset) => tokens[index + offset] && tokens[index + offset].upper === token));
}

function formAudit(form, config) {
  const expectedType = form.expectedType || config.object;
  const sourceName = `${form.fixture || "tests/fixtures/parser/sap-latest-coverage.json"}#${form.id}`;
  const isolatedDetailed = parser.parseAbapTextDetailed(form.source, [config], sourceName);
  const fullDetailed = parser.parseAbapTextDetailed(form.source, configs, sourceName);
  const isolatedObjects = flatten(isolatedDetailed.objects);
  const fullObjects = flatten(fullDetailed.objects);
  const isolated = isolatedObjects.find((object) => object.objectType === expectedType) || isolatedObjects[0] || null;
  const full = fullObjects.find((object) => object.objectType === expectedType) || fullObjects[0] || null;
  const discrepancies = [];

  if (!inputMatchesMatcher(form.source, config, !form.fixture || form.fixture.endsWith(".json"))) discrepancies.push("fixture source does not match configured matcher prefix/form");
  if (!isolated) discrepancies.push("isolated parser produced no object");
  if (isolated && isolated.objectType !== expectedType) discrepancies.push(`isolated type ${isolated.objectType} != expected ${expectedType}`);
  if (!full) discrepancies.push("full-config parser produced no object");
  if (full && full.objectType !== expectedType) discrepancies.push(`full-config type ${full.objectType} != expected ${expectedType}`);

  for (const [assertionPath, expected] of Object.entries(form.assertions || {})) {
    const actual = getPath(isolated, assertionPath);
    if (!sameJson(actual, expected)) discrepancies.push(`fixture assertion ${assertionPath}: expected ${JSON.stringify(expected)}, actual ${JSON.stringify(actual)}`);
  }

  const diagnosticSummary = (detailed) => (detailed.diagnostics || []).map((diagnostic) => ({
    code: diagnostic.code,
    severity: diagnostic.severity,
    message: diagnostic.message,
    lineStart: diagnostic.lineStart,
    columnStart: diagnostic.columnStart
  }));

  return {
    id: form.id,
    expectedType,
    source: form.source,
    fixture: form.fixture || "tests/fixtures/parser/sap-latest-coverage.json",
    fixtureStatus: form.status || "",
    dialect: form.dialect || "",
    matcherMatched: inputMatchesMatcher(form.source, config),
    expectedAssertions: form.assertions || {},
    isolated: {
      actualType: actualType(isolatedObjects),
      objectType: isolated && isolated.objectType || null,
      raw: isolated && isolated.raw || "",
      captures: compactValue(isolated && isolated.values || {}),
      extras: compactValue(isolated && isolated.extras || null),
      diagnostics: diagnosticSummary(isolatedDetailed)
    },
    fullConfigSet: {
      actualType: actualType(fullObjects),
      objectType: full && full.objectType || null,
      raw: full && full.raw || "",
      captures: compactValue(full && full.values || {}),
      extras: compactValue(full && full.extras || null),
      diagnostics: diagnosticSummary(fullDetailed)
    },
    primaryDiscrepancies: discrepancies
  };
}

const formsByConfig = new Map(configs.map((config) => [config._sourceFile, []]));
for (const form of inventory.forms) {
  for (const file of form.configFiles || []) {
    if (formsByConfig.has(file)) formsByConfig.get(file).push(form);
  }
}

const corpusFiles = [
  ...findAbapFiles(path.join(repoRoot, "examples")),
  ...findAbapFiles(path.join(repoRoot, "tests", "fixtures"))
];
const corpusFormsByConfig = new Map(configs.map((config) => [config._sourceFile, []]));
for (const absolutePath of corpusFiles) {
  const source = fs.readFileSync(absolutePath, "utf8");
  const relativePath = path.relative(repoRoot, absolutePath).replaceAll(path.sep, "/");
  const statements = parser.splitStatements(parser.lexAbapSource(source).tokens, source);
  for (const statement of statements) {
    const raw = String(statement.raw || "").trim();
    if (!raw) continue;
    for (const config of configs) {
      if (!inputMatchesMatcher(raw, config)) continue;
      const entry = {
        id: `${relativePath}:${statement.lineStart}`,
        expectedType: config.object,
        source: raw,
        fixture: relativePath,
        fixtureStatus: "repository-corpus",
        dialect: "repository ABAP fixture",
        assertions: {}
      };
      corpusFormsByConfig.get(config._sourceFile).push(entry);
    }
  }
}

const configResults = configs.map((config) => {
  const matcher = config.match || {};
  const forms = (formsByConfig.get(config._sourceFile) || []).map((form) => formAudit(form, config));
  const corpusForms = (corpusFormsByConfig.get(config._sourceFile) || []).map((form) => formAudit(form, config));
  return {
    configFile: config._sourceFile,
    expectedType: config.object,
    matcher: {
      type: matcher.type || null,
      startKeyword: matcher.startKeyword || null,
      startPhrase: matcher.startPhrase || null,
      normalizedStartTokens: matcher.startTokens || []
    },
    block: config.block || null,
    extrasType: config.extras && config.extras.type || null,
    configuredCaptureRules: (config.captureRules || []).map((rule) => ({
      after: rule.after,
      name: rule.name,
      capture: rule.capture,
      stopTokens: rule.stopTokens || []
    })),
    formCount: forms.length,
    forms,
    corpusFormCount: corpusForms.length,
    corpusForms,
    primaryDiscrepancies: [...forms, ...corpusForms].flatMap((form) => form.primaryDiscrepancies.map((message) => ({ form: form.id, message })))
  };
});

const result = {
  generatedAt: new Date().toISOString(),
  parser: "shared/abap-parser.js",
  fixture: "tests/fixtures/parser/sap-latest-coverage.json",
  configCount: configs.length,
  uniqueObjectTypeCount: new Set(configs.map((config) => config.object)).size,
  formCount: inventory.forms.length,
  corpusFileCount: corpusFiles.length,
  corpusFormCount: corpusFiles.reduce((count, absolutePath) => count + parser.splitStatements(parser.lexAbapSource(fs.readFileSync(absolutePath, "utf8")).tokens, fs.readFileSync(absolutePath, "utf8")).length, 0),
  configs: configResults
};

fs.writeFileSync(outputPath, `${JSON.stringify(result, null, 2)}\n`, "utf8");
console.log(JSON.stringify({ output: path.relative(repoRoot, outputPath), configCount: configs.length, formCount: inventory.forms.length, corpusFileCount: corpusFiles.length, corpusFormCount: configResults.reduce((count, config) => count + config.corpusFormCount, 0), discrepancyCount: configResults.reduce((count, config) => count + config.primaryDiscrepancies.length, 0) }, null, 2));
