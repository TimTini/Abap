"use strict";

const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const childProcess = require("node:child_process");
const { JSDOM } = require("jsdom");
const { parseAbapTextDetailed } = require("../shared/abap-parser");
const { loadConfigs } = require("../tests/helpers/config-loader");

const repoRoot = path.resolve(__dirname, "..");
const mirrorRoot = path.join(repoRoot, "work", "abap-audit.tmp", "abap-docs");
const releaseRoot = path.join(mirrorRoot, "7.54");
const outputCsv = path.join(repoRoot, "work", "abap-754-variants.csv");
const outputJson = path.join(repoRoot, "work", "abap-754-variants.json");
const outputMd = path.join(repoRoot, "work", "abap-754-variants-provenance.md");

const csv = (value) => `"${String(value ?? "").replaceAll("\"", "\"\"")}"`;
const text = (node) => String(node?.textContent || "").replace(/\s+/g, " ").trim();
function codeText(node) {
  const visit = (current) => [...current.childNodes].map((child) => {
    if (child.nodeType === 3) return child.nodeValue || "";
    if (child.nodeType !== 1) return "";
    if (child.tagName === "BR") return "\n";
    return visit(child);
  }).join("");
  return visit(node).replace(/\r\n?/g, "\n").replace(/\u00a0/g, " ").trim();
}
const hash = (value) => crypto.createHash("sha256").update(value).digest("hex");
const shortSignature = (source) => source.split("\n").map((line) => line.trim()).filter(Boolean).slice(0, 3).join(" ⏎ ").slice(0, 240);
const sourceUrl = (relative) => `https://eduardocopat.github.io/abap-docs/7.54/${relative.replaceAll(path.sep, "/").replace(/\\index\.html$/, "")}`;

function sectionCodeSignatures(heading) {
  const signatures = [];
  for (let node = heading.nextElementSibling; node; node = node.nextElementSibling) {
    if (/^H[1-6]$/.test(node.tagName)) break;
    for (const code of node.querySelectorAll?.("code") || []) {
      const value = codeText(code);
      if (value) signatures.push(shortSignature(value));
    }
  }
  return [...new Set(signatures)].slice(0, 8);
}

function parsePage(relativePath, configs) {
  const absolute = path.join(releaseRoot, relativePath, "index.html");
  const dom = new JSDOM(fs.readFileSync(absolute, "utf8"));
  const doc = dom.window.document;
  const heading = doc.querySelector("h1");
  const syntaxHeading = doc.querySelector("h2#syntax");
  const syntaxBlocks = [...doc.querySelectorAll("code.abap-docs-syntax-block")]
    .map((node) => shortSignature(codeText(node))).filter(Boolean);
  const variantSections = [...doc.querySelectorAll("h2, h3, h4")]
    .filter((node) => /^(?:Additions?|Alternatives?|Variants?)\b/i.test(text(node)))
    .map((node) => ({ level: Number(node.tagName.slice(1)), id: node.id || "", label: text(node), signatures: sectionCodeSignatures(node) }));
  const exampleEntries = [];
  let currentSection = null;
  let currentVariant = null;
  for (const node of doc.querySelectorAll("h2, h3, h4, div.admonition.example pre code, div.admonition.example .highlight code")) {
    if (/^H[2-4]$/.test(node.tagName)) {
      currentSection = { level: Number(node.tagName.slice(1)), id: node.id || "", label: text(node) };
      if (/^(?:Additions?|Alternatives?|Variants?)\b/i.test(currentSection.label)) currentVariant = currentSection;
      continue;
    }
    const source = codeText(node);
    if (!source) continue;
    exampleEntries.push({ source, context: { section: currentSection, variant: currentVariant } });
  }
  const uniqueExamples = [];
  const seenExamples = new Set();
  for (const entry of exampleEntries) {
    const key = hash(entry.source);
    if (!seenExamples.has(key)) { seenExamples.add(key); uniqueExamples.push({ ...entry, hash: key }); }
  }
  const exampleRuns = uniqueExamples.map((entry, index) => {
    const source = entry.source;
    try {
      const result = parseAbapTextDetailed(source, configs, `${relativePath}#example-${index + 1}`);
      const objects = result.objects || [];
      const kinds = {};
      const walk = (list) => (list || []).forEach((object) => {
        const kind = String(object.objectType || "");
        kinds[kind] = (kinds[kind] || 0) + 1;
        walk(object.children);
      });
      walk(objects);
      return { index: index + 1, sourceHash: entry.hash, sourceLineCount: source.split("\n").length, sourceSignature: shortSignature(source), context: entry.context, objectCount: Object.values(kinds).reduce((sum, value) => sum + value, 0), kinds, diagnostics: result.diagnostics || [] };
    } catch (error) {
      return { index: index + 1, sourceHash: entry.hash, sourceLineCount: source.split("\n").length, sourceSignature: shortSignature(source), context: entry.context, error: String(error && error.message || error) };
    }
  });
  const additionCount = variantSections.filter((entry) => /^Additions?\b/i.test(entry.label)).length;
  return {
    release: "7.54",
    mirrorPath: relativePath.replaceAll(path.sep, "/"),
    sourceUrl: sourceUrl(relativePath),
    title: text(heading),
    hasSyntax: Boolean(syntaxHeading),
    syntaxBlockCount: syntaxBlocks.length,
    syntaxForms: syntaxBlocks,
    variantSectionCount: variantSections.length,
    additionCount,
    variantSections,
    exampleCount: uniqueExamples.length,
    exampleRuns,
  };
}

function listCandidatePages() {
  return fs.readdirSync(releaseRoot, { withFileTypes: true })
    .filter((entry) => entry.isDirectory() && entry.name.startsWith("abap"))
    .map((entry) => entry.name)
    .sort();
}

function main() {
  if (!fs.existsSync(releaseRoot)) throw new Error(`Missing 7.54 mirror: ${releaseRoot}`);
  const configs = loadConfigs(path.join(repoRoot, "configs"));
  const candidatePaths = listCandidatePages();
  const pages = candidatePaths.map((relativePath) => parsePage(relativePath, configs));
  const headers = ["release", "mirror_path", "source_url", "title", "page_status", "syntax_block_count", "syntax_forms", "variant_section_count", "addition_count", "variant_labels", "example_count", "example_parsed_objects", "example_diagnostics"];
  const lines = [headers.join(",")];
  for (const page of pages) {
    const parsedObjects = page.exampleRuns.reduce((sum, run) => sum + Number(run.objectCount || 0), 0);
    const diagnostics = page.exampleRuns.reduce((sum, run) => sum + Number((run.diagnostics || []).length || 0), 0);
    const pageStatus = page.syntaxBlockCount ? "syntax" : page.variantSectionCount ? "variants_only" : page.exampleCount ? "examples_only" : "no_signature";
    lines.push([
      page.release, page.mirrorPath, page.sourceUrl, page.title, pageStatus, page.syntaxBlockCount,
      page.syntaxForms.join(" || "), page.variantSectionCount, page.additionCount, page.variantSections.map((entry) => `${entry.label}#${entry.id}`).join(" | "),
      page.exampleCount, parsedObjects, diagnostics,
    ].map(csv).join(","));
  }
  fs.writeFileSync(outputCsv, `${lines.join("\n")}\n`);
  const provenance = {
    release: "7.54",
    sourceType: "secondary public mirror of ABAP Keyword Documentation",
    sourceRepository: "https://github.com/eduardocopat/abap-docs",
    sourceBranch: "gh-pages",
    sourceCommit: childProcess.execFileSync("git", ["-C", mirrorRoot, "rev-parse", "HEAD"], { encoding: "utf8" }).trim(),
    sourceSite: "https://eduardocopat.github.io/abap-docs/7.54/",
    scope: "All top-level 7.54 mirror directories named abap* are recorded; pages with syntax, variant sections, or examples are retained for coverage, including pages without h2#syntax.",
    extraction: "Syntax signatures, numbered Addition/Alternative/Variant section labels and code signatures, plus every example block, were extracted from the local mirror HTML. Each example was run through this repository's parseAbapTextDetailed with current configs; example bodies are not persisted.",
    officiality: "This is not an SAP-hosted 7.58 archive and must not be merged into the 7.58 SAP Help inventory. It is a separately labeled 7.54 secondary snapshot.",
    candidatePageCount: candidatePaths.length,
    statementPageCount: pages.length,
    pagesWithSyntax: pages.filter((page) => page.syntaxBlockCount).length,
    pagesWithVariantsOnly: pages.filter((page) => !page.syntaxBlockCount && page.variantSectionCount).length,
    pagesWithNoSignature: pages.filter((page) => !page.syntaxBlockCount && !page.variantSectionCount && !page.exampleCount).length,
    syntaxBlockCount: pages.reduce((sum, page) => sum + page.syntaxBlockCount, 0),
    additionCount: pages.reduce((sum, page) => sum + page.additionCount, 0),
    variantSectionCount: pages.reduce((sum, page) => sum + page.variantSectionCount, 0),
    exampleCount: pages.reduce((sum, page) => sum + page.exampleCount, 0),
    exampleDiagnostics: pages.reduce((sum, page) => sum + page.exampleRuns.reduce((n, run) => n + Number((run.diagnostics || []).length || 0), 0), 0),
    pages,
  };
  fs.writeFileSync(outputJson, `${JSON.stringify(provenance, null, 2)}\n`);
  fs.writeFileSync(outputMd, `# ABAP 7.54 secondary variants snapshot\n\n- Source: [eduardocopat/abap-docs gh-pages](https://github.com/eduardocopat/abap-docs/tree/${provenance.sourceCommit})\n- Release: 7.54 only; this output is not mixed with the SAP Help 7.58 inventory.\n- Mirror site: https://eduardocopat.github.io/abap-docs/7.54/\n- Scope: ${provenance.statementPageCount} local abap* pages recorded from ${provenance.candidatePageCount} candidates; ${provenance.pagesWithSyntax} have syntax blocks, ${provenance.pagesWithVariantsOnly} have variants without a syntax block, and ${provenance.pagesWithNoSignature} have no extracted signature.\n- Extracted: ${provenance.syntaxBlockCount} syntax blocks, ${provenance.variantSectionCount} Addition/Alternative/Variant sections, ${provenance.exampleCount} example blocks.\n- Parser run: each example was passed through parseAbapTextDetailed; only index, hash, line count, short signature, context, kinds and diagnostics are persisted.\n- Limitation: the mirror is a secondary enhanced rendering of ABAP Keyword Documentation, not an SAP-maintained archive.\n`);
  console.log(JSON.stringify({ candidatePageCount: provenance.candidatePageCount, statementPageCount: provenance.statementPageCount, syntaxBlockCount: provenance.syntaxBlockCount, additionCount: provenance.additionCount, exampleCount: provenance.exampleCount, exampleDiagnostics: provenance.exampleDiagnostics }));
}

main();
