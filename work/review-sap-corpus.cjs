"use strict";

const fs = require("node:fs");
const path = require("node:path");
const { execFileSync } = require("node:child_process");
const { loadConfigs } = require("../tests/helpers/config-loader");
const { parseAbapTextDetailed } = require("../shared/abap-parser");

const checkout = process.argv[2];
const output = process.argv[3];
if (!checkout || !output || process.argv.includes("--help")) {
  console.log("Usage: node work/review-sap-corpus.cjs <SAP cheat-sheets checkout> <output.json>");
  process.exit(process.argv.includes("--help") ? 0 : 1);
}
const configs = loadConfigs(path.join(__dirname, "../configs"));
const git = (...args) => execFileSync("git", ["-C", checkout, ...args], { encoding: "utf8" }).trim();
const revision = git("rev-parse", "HEAD");
const entries = git("ls-files", "--", "src/*.abap").split("\n").filter(Boolean);
const files = [];
for (const file of entries) {
  const text = fs.readFileSync(path.join(checkout, file), "utf8");
  const parsed = parseAbapTextDetailed(text, configs, file);
  const kinds = {};
  const pending = [...parsed.objects];
  while (pending.length) {
    const object = pending.pop();
    kinds[object.objectType] = (kinds[object.objectType] || 0) + 1;
    pending.push(...(object.children || []));
  }
  const diagnostics = {};
  for (const diagnostic of parsed.diagnostics) {
    const label = diagnostic.code;
    const group = diagnostics[label] ||= { count: 0, firstLine: diagnostic.lineStart, firstMessage: diagnostic.message };
    group.count++;
  }
  files.push({ file, kinds, diagnostics });
}
fs.writeFileSync(output, JSON.stringify({ revision, files }, null, 2) + "\n");
console.log(revision, files.length);
