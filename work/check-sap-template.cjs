"use strict";

// Run against the source archive produced by work/read-sap-variants.py.
const fs = require("node:fs");
const { createHash } = require("node:crypto");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const [input, html, output] = process.argv.slice(2);
if (!output || input === "--help") {
  console.log("Usage: node work/check-sap-template.cjs <inputs.json> <viewer.html> <report.json> (optional CHROMIUM_PATH)");
  process.exit(input === "--help" ? 0 : 2);
}

async function run() {
  const { chromium } = require("playwright");
  const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
  const reports = [];
  try {
    const page = await browser.newPage({ offline: true });
    const errors = [];
    page.on("pageerror", err => errors.push(err.message));
    await page.goto(pathToFileURL(path.resolve(html)).href);
    for (const doc of JSON.parse(fs.readFileSync(input, "utf8"))) {
      const examples = [];
      for (const sample of doc.samples) {
        const result = await page.evaluate(source => {
          const { state, els, services } = window.AbapViewerRuntime;
          els.inputText.value = source;
          els.parseBtn.click();
          if (!state.data) throw Error("Viewer parse failed");
          const parser = window.AbapParser;
          const { diagnostics } = parser.parseAbapTextDetailed(source, parser.getConfigs());
          const types = {};
          const missingTables = [];
          const missingOperands = [];
          let operandsChecked = 0;
          const items = services.template.getRenderableObjectListForTemplate();
          for (const [index, item] of items.entries()) {
            const type = item.obj.objectType;
            const block = services.template.buildTemplateBlockElement(item, index, state.templateConfig, false);
            const table = block?.querySelector(".template-preview-table");
            const cells = Array.from(table?.querySelectorAll("td") || [], cell => cell.textContent.trim());
            if (!cells.some(Boolean)) missingTables.push([type, item.obj.lineStart]);
            else types[type] = (types[type] || 0) + 1;
            // Compare operands independently of the Template resolver. Decl-bound
            // cells can intentionally substitute the user's description.
            const rawEntry = item.obj.values?.raw;
            if (rawEntry?.value && !rawEntry.decl && !item.obj.extras && cells.some(Boolean)) {
              operandsChecked++;
              if (!cells.includes(rawEntry.value.trim())) missingOperands.push([type, item.obj.lineStart]);
            }
          }
          return { types, missingTables, operandsChecked, missingOperands, diagnostics: diagnostics.map(d => {
            if (d.code !== "UNSUPPORTED_SYNTAX") return [d.code, d.lineStart];
            const span = source.slice(d.offsetStart, d.offsetEnd).trim();
            return [d.code, d.lineStart, span.split(/\s+/)[0]];
          }) };
        }, sample.code);
        examples.push({ section: sample.section, sha256: createHash("sha256").update(sample.code).digest("hex"), ...result });
      }
      reports.push({ page: doc.page, error: doc.error, options: doc.options, examples });
    }
    const htmlHash = createHash("sha256").update(fs.readFileSync(html)).digest("hex");
    fs.writeFileSync(output, '{"htmlSha256":"' + htmlHash + '","errors":' + JSON.stringify(errors) + ',"pages":[\n' +
      reports.map(doc => JSON.stringify(doc)).join(",\n") + "\n]}\n");
    if (errors.length || reports.some(doc => doc.examples.some(e => e.missingTables.length || e.missingOperands.length))) {
      process.exitCode = 1;
    }
  } finally {
    await browser.close();
  }
}
run().catch(error => { console.error(error); process.exitCode = 1; });
