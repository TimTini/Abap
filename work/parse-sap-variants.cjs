"use strict";

const fs = require("node:fs");
const path = require("node:path");
const { parseAbapTextDetailed } = require("../shared/abap-parser");
const { loadConfigs } = require("../tests/helpers/config-loader");
const [input, output, selectedPage, exampleNumber] = process.argv.slice(2);
if (!input || !output || input === "--help") {
  console.log("Usage: node work/parse-sap-variants.cjs <inputs.json> <results.json> [page.htm example-number]");
  process.exit(input === "--help" ? 0 : 1);
}
const configs = loadConfigs(path.join(__dirname, "../configs"));
const results = [];
for (const page of JSON.parse(fs.readFileSync(input, "utf8"))) {
  if (selectedPage && page.page !== selectedPage) continue;
  const samples = [];
  for (const [i, sample] of page.samples.entries()) {
    if (exampleNumber && i + 1 !== Number(exampleNumber)) continue;
    const parsed = parseAbapTextDetailed(sample.code, configs, page.page);
    if (selectedPage && exampleNumber) {
      fs.writeFileSync(output, JSON.stringify({ input: sample.code, parsed }, null, 2));
      process.exit(0);
    }
    const kinds = {};
    const pending = [...parsed.objects];
    while (pending.length) {
      const obj = pending.pop();
      kinds[obj.objectType] = (kinds[obj.objectType] || 0) + 1;
      pending.push(...(obj.children || []));
    }
    samples.push({ id: i + 1, section: sample.section, kinds, diagnostics: parsed.diagnostics.map(d => [d.code, d.lineStart]) });
  }
  results.push({ page: page.page, title: page.title, error: page.error, options: page.options, examples: samples });
}
if (selectedPage && exampleNumber) throw Error("Example not found");
fs.writeFileSync(output, JSON.stringify(results, null, 2) + "\n");
