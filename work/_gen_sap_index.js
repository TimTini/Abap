"use strict";
const fs = require("node:fs");
const { JSDOM } = require("jsdom");
const url = "https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/abenabap_statements_overview.htm";
const artifactDir = "work/abap-audit.tmp";

const supported = new Map([
  ["Program-Initiating Statements|REPORT", ["REPORT", "recognized by hard-coded project grammar"]],
  ["Procedures|METHOD ... ENDMETHOD", ["METHOD", "method block is recognized as a structural node"]],
  ["Dialog Modules|MODULE ... ENDMODULE", ["MODULE", "dialog-module block is recognized structurally"]],
  ["Event Blocks|AT SELECTION-SCREEN", ["AT_SELECTION_SCREEN", "event form is recognized"]],
  ["Event Blocks|END-OF-PAGE", ["END_OF_PAGE", "event form is recognized"]],
  ["Event Blocks|INITIALIZATION", ["INITIALIZATION", "event form is recognized"]],
  ["Event Blocks|LOAD-OF-PROGRAM", ["LOAD_OF_PROGRAM", "event form is recognized"]],
  ["Event Blocks|START-OF-SELECTION", ["START_OF_SELECTION", "event form is recognized"]],
  ["Event Blocks|TOP-OF-PAGE", ["TOP_OF_PAGE", "event form is recognized"]],
  ["Source Code Modules|INCLUDE", ["INCLUDE", "generic INCLUDE node is recognized; program/type variant is not separated"]],
  ["Data Types and Data Objects|CONSTANTS", ["CONSTANTS", "configured declaration matcher"]],
  ["Data Types and Data Objects|DATA", ["DATA", "configured declaration matcher"]],
  ["Data Types and Data Objects|FIELD-SYMBOLS", ["FIELD-SYMBOLS", "configured declaration matcher"]],
  ["Data Types and Data Objects|STATICS", ["STATICS", "configured declaration matcher"]],
  ["Data Types and Data Objects|TABLES", ["TABLES", "hard-coded project grammar"]],
  ["Data Types and Data Objects|TYPES", ["TYPES", "configured declaration matcher"]],
  ["Classes and Interfaces|CLASS ... ENDCLASS", ["CLASS", "configured class matcher; block is structural"]],
  ["Classes and Interfaces|CLASS-DATA", ["CLASS-DATA", "configured declaration matcher"]],
  ["Classes and Interfaces|CLASS-EVENTS", ["CLASS_EVENTS", "hard-coded project grammar"]],
  ["Classes and Interfaces|CLASS-METHODS", ["CLASS-METHODS", "configured declaration matcher"]],
  ["Classes and Interfaces|EVENTS", ["EVENTS", "hard-coded project grammar"]],
  ["Classes and Interfaces|METHODS", ["METHODS", "configured declaration matcher"]],
  ["Classes and Interfaces|PRIVATE SECTION", ["PRIVATE_SECTION", "hard-coded project grammar"]],
  ["Classes and Interfaces|PROTECTED SECTION", ["PROTECTED_SECTION", "hard-coded project grammar"]],
  ["Classes and Interfaces|PUBLIC SECTION", ["PUBLIC_SECTION", "hard-coded project grammar"]],
  ["Object Creation|CREATE DATA", ["CREATE_DATA", "hard-coded project grammar"]],
  ["Object Creation|CREATE OBJECT", ["CREATE_OBJECT", "hard-coded project grammar"]],
  ["Calling Programs|CALL TRANSACTION", ["CALL_TRANSACTION", "configured and hard-coded matcher"]],
  ["Calling Programs|SUBMIT", ["SUBMIT", "hard-coded project grammar"]],
  ["Calling Processing Blocks|CALL FUNCTION", ["CALL_FUNCTION", "configured matcher"]],
  ["Calling Processing Blocks|CALL METHOD", ["CALL_METHOD", "configured classic-call matcher"]],
  ["Calling Processing Blocks|PERFORM", ["PERFORM", "configured matcher"]],
  ["Calling Processing Blocks|RAISE EVENT", ["RAISE_EVENT", "hard-coded project grammar"]],
  ["Calling Processing Blocks|SET HANDLER", ["SET_HANDLER", "hard-coded project grammar"]],
  ["Exiting Program Units|CHECK", ["CHECK", "hard-coded project grammar"]],
  ["Exiting Program Units|CONTINUE", ["CONTINUE", "hard-coded project grammar"]],
  ["Exiting Program Units|EXIT", ["EXIT", "hard-coded project grammar"]],
  ["Exiting Program Units|RETURN", ["RETURN", "hard-coded project grammar"]],
  ["Control Structures|DO ... ENDDO", ["DO", "configured block matcher"]],
  ["Control Structures|CASE ... WHEN ... ENDCASE", ["CASE", "configured CASE matcher; TYPE OF branch is not modeled separately"]],
  ["Control Structures|IF ... ELSEIF ... ELSE ... ENDIF", ["IF", "configured IF matcher; branch nodes are supported"]],
  ["Control Structures|WHILE ... ENDWHILE", ["WHILE", "hard-coded project grammar"]],
  ["Exception Handling|RAISE EXCEPTION", ["RAISE_EXCEPTION", "hard-coded project grammar"]],
  ["Exception Handling|TRY ... CATCH ... CLEANUP ... ENDTRY", ["TRY", "configured TRY/CATCH/CLEANUP matchers"]],
  ["Special Assignments|MOVE-CORRESPONDING", ["MOVE-CORRESPONDING", "configured and hard-coded matcher"]],
  ["Setting References|ASSIGN", ["ASSIGN", "hard-coded project grammar"]],
  ["Setting References|UNASSIGN", ["UNASSIGN", "hard-coded project grammar"]],
  ["Setting References|GET REFERENCE", ["GET_REFERENCE", "hard-coded project grammar"]],
  ["Initializations|CLEAR", ["CLEAR", "configured matcher"]],
  ["Initializations|FREE", ["FREE", "hard-coded project grammar"]],
  ["Character String and Byte String Processing|CONCATENATE", ["CONCATENATE", "configured matcher"]],
  ["Character String and Byte String Processing|CONDENSE", ["CONDENSE", "hard-coded project grammar"]],
  ["Character String and Byte String Processing|FIND", ["FIND", "hard-coded project grammar"]],
  ["Character String and Byte String Processing|REPLACE", ["REPLACE", "hard-coded project grammar"]],
  ["Character String and Byte String Processing|SHIFT", ["SHIFT", "hard-coded project grammar"]],
  ["Character String and Byte String Processing|SPLIT", ["SPLIT", "hard-coded project grammar"]],
  ["Character String and Byte String Processing|TRANSLATE", ["TRANSLATE", "hard-coded project grammar"]],
  ["Internal Tables|APPEND", ["APPEND", "configured matcher"]],
  ["Internal Tables|COLLECT", ["COLLECT", "hard-coded project grammar"]],
  ["Internal Tables|DELETE", ["DELETE_ITAB", "DELETE classifier supports internal-table forms"]],
  ["Internal Tables|INSERT", ["INSERT_ITAB", "INSERT classifier supports internal-table forms"]],
  ["Internal Tables|LOOP AT itab ... ENDLOOP", ["LOOP_AT_ITAB", "configured LOOP AT matcher"]],
  ["Internal Tables|LOOP AT GROUP ... ENDLOOP", ["LOOP_AT_ITAB", "configured LOOP AT GROUP matcher; represented by LOOP_AT_ITAB"]],
  ["Internal Tables|MODIFY", ["MODIFY_ITAB", "MODIFY classifier supports internal-table forms"]],
  ["Internal Tables|READ TABLE", ["READ_TABLE", "configured READ TABLE matcher"]],
  ["Internal Tables|SORT", ["SORT_ITAB", "configured SORT matcher"]],
  ["ABAP SQL|CLOSE CURSOR", ["CLOSE_CURSOR", "hard-coded project grammar"]],
  ["ABAP SQL|DELETE", ["DELETE_SQL", "DELETE classifier supports Open SQL forms"]],
  ["ABAP SQL|FETCH NEXT CURSOR", ["FETCH", "hard-coded project grammar"]],
  ["ABAP SQL|INSERT", ["INSERT_SQL", "INSERT classifier supports Open SQL forms"]],
  ["ABAP SQL|MODIFY", ["MODIFY_SQL", "MODIFY classifier supports Open SQL forms"]],
  ["ABAP SQL|OPEN CURSOR", ["OPEN_CURSOR", "hard-coded project grammar"]],
  ["ABAP SQL|SELECT ... ENDSELECT", ["SELECT", "configured SELECT matcher; ENDSELECT is also emitted structurally"]],
  ["ABAP SQL|UPDATE", ["UPDATE_SQL", "hard-coded UPDATE classifier"]],
  ["File Interface|CLOSE DATASET", ["CLOSE_DATASET", "hard-coded project grammar"]],
  ["File Interface|OPEN DATASET", ["OPEN_DATASET", "hard-coded project grammar"]],
  ["File Interface|READ DATASET", ["READ_DATASET", "hard-coded project grammar"]],
  ["File Interface|TRANSFER", ["TRANSFER", "hard-coded project grammar"]],
  ["Data Consistency|AUTHORITY-CHECK", ["AUTHORITY_CHECK", "hard-coded project grammar"]],
  ["Data Consistency|COMMIT WORK", ["COMMIT_WORK", "hard-coded project grammar"]],
  ["Data Consistency|ROLLBACK WORK", ["ROLLBACK_WORK", "hard-coded project grammar"]],
  ["Testing and Checking Programs|ASSERT", ["ASSERT", "hard-coded project grammar"]],
  ["Dynpros|CALL SCREEN", ["CALL_SCREEN", "hard-coded project grammar"]],
  ["Dynpros|LEAVE [TO] SCREEN", ["LEAVE_SCREEN", "hard-coded project grammar"]],
  ["Dynpros|MODIFY SCREEN", ["MODIFY_SCREEN", "hard-coded project grammar"]],
  ["Dynpros|SET SCREEN", ["SET_SCREEN", "hard-coded project grammar"]],
  ["Selection Screens|PARAMETERS", ["PARAMETERS", "configured declaration matcher"]],
  ["Selection Screens|SELECTION-SCREEN", ["SELECTION_SCREEN", "hard-coded project grammar"]],
  ["Selection Screens|SELECT-OPTIONS", ["SELECT-OPTIONS", "configured declaration matcher"]],
  ["Lists|SKIP", ["SKIP", "hard-coded project grammar"]],
  ["Lists|ULINE", ["ULINE", "hard-coded project grammar"]],
  ["Lists|WRITE", ["WRITE", "configured matcher"]],
  ["Messages|MESSAGE", ["MESSAGE", "configured matcher"]],
  ["Obsolete Modularization|FORM ... ENDFORM", ["FORM", "configured structural matcher"]],
  ["Obsolete Modularization|END-OF-SELECTION", ["END_OF_SELECTION", "hard-coded event matcher"]],
  ["Obsolete Declarations|RANGES", ["RANGES", "hard-coded project grammar"]],
  ["Obsolete Assignments|MOVE", ["MOVE", "configured and hard-coded matcher"]],
  ["Obsolete Character String and Byte String Processing|REPLACE", ["REPLACE", "generic REPLACE matcher; obsolete syntax branch is not distinguished"]],
  ["Obsolete Internal Table Processing|REFRESH", ["REFRESH", "hard-coded project grammar"]]
]);

const partial = new Map([
  ["Data Types and Data Objects|INCLUDE", ["INCLUDE", "generic INCLUDE matcher; SAP's type-include form is not distinguished"]],
  ["Control Structures|CASE TYPE OF ... WHEN TYPE ... ENDCASE", ["CASE", "CASE is recognized, but TYPE OF/WHEN TYPE is not separately modeled"]],
  ["Exception Handling|RAISE", ["RAISE_EXCEPTION", "only RAISE EXCEPTION is recognized; plain RAISE is not separately supported"]],
  ["Character String and Byte String Processing|WRITE TO", ["WRITE", "WRITE matcher exists, but WRITE TO string-target semantics are not separately modeled"]],
  ["Properties of Data Objects|DESCRIBE", ["DESCRIBE_TABLE", "DESCRIBE TABLE is recognized; other DESCRIBE variants are not"]],
  ["Remote Function Call|CALL FUNCTION DESTINATION", ["CALL_FUNCTION", "CALL FUNCTION matcher exists, but destination-specific form is not separately modeled"]],
  ["OLE Interface|CALL METHOD", ["CALL_METHOD", "generic CALL METHOD matcher exists, not OLE2-specific semantics"]],
  ["Dynpros|LOOP AT SCREEN ... ENDLOOP", ["LOOP_AT_ITAB", "LOOP AT matcher exists, but SCREEN-specific semantics are not separately modeled"]],
  ["Obsolete Database Access|DELETE", ["DELETE_SQL", "DELETE is classified through current ITAB/Open SQL branches; obsolete DB-table form is not distinguished"]],
  ["Obsolete Database Access|LOOP AT", ["LOOP_AT_ITAB", "LOOP AT matcher exists, but obsolete DB-table form is not distinguished"]],
  ["Obsolete Database Access|MODIFY", ["MODIFY_AMBIGUOUS", "MODIFY classifier may recognize the text but cannot establish obsolete DB-table semantics"]],
  ["Obsolete Database Access|READ TABLE", ["READ_TABLE", "READ TABLE matcher exists, but obsolete DB-table form is not distinguished"]]
]);

async function main() {
  const sourcePath = `${artifactDir}/sap-abapdocu-758-statements-overview.html`;
  let html;
  if (fs.existsSync(sourcePath)) {
    html = fs.readFileSync(sourcePath, "utf8");
  } else {
    const response = await fetch(url);
    if (!response.ok) throw new Error(`SAP source fetch failed (${response.status}); place the downloaded page at ${sourcePath}`);
    html = await response.text();
  }
  const dom = new JSDOM(html);
  const doc = dom.window.document;
  const rows = [];
  let tableRows = 0;
  for (const table of doc.querySelectorAll("table")) {
    let section = "";
    let node = table.previousElementSibling;
    while (node) {
      const span = node.querySelector?.("span.h2, span.h3");
      if (span) { section = span.textContent.replace(/\s+/g, " ").trim(); break; }
      node = node.previousElementSibling;
    }
    for (const tr of table.querySelectorAll("tr")) {
      const cells = [...tr.querySelectorAll(":scope > td")];
      if (cells.length < 2) continue;
      const link = cells[0].querySelector("a");
      const statement = cells[0].textContent.replace(/\s+/g, " ").trim().replace(/\.$/, "");
      const desc = cells[1].textContent.replace(/\s+/g, " ").trim();
      if (!statement) continue;
      const href = link?.getAttribute("href") || "";
      const file = (href.match(/call_link\('([^']+)'\)/i) || [])[1] || "";
      tableRows += 1;
      rows.push({ release: "7.58", section, statement, description: desc, sap_file: file,
        sap_url: `https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/${file}` });
    }
  }
  const seen = new Set();
  const unique = rows.filter((row) => { const k = `${row.section}\u0000${row.statement}\u0000${row.sap_file}`; if (seen.has(k)) return false; seen.add(k); return true; });
  fs.mkdirSync(artifactDir, { recursive: true });
  fs.writeFileSync(`${artifactDir}/_sap_rows.json`, JSON.stringify(unique, null, 2));
  const configs = fs.readdirSync("configs").filter((name) => name.endsWith(".json"));
  const configByObject = new Map();
  for (const file of configs) {
    const config = JSON.parse(fs.readFileSync(`configs/${file}`, "utf8"));
    if (!configByObject.has(config.object)) configByObject.set(config.object, []);
    configByObject.get(config.object).push(`configs/${file}`);
  }
  const inventoryLines = new Map();
  const inventoryText = fs.readFileSync("docs/ABAP_SYNTAX_INVENTORY.md", "utf8").split(/\r?\n/);
  inventoryText.forEach((line, index) => {
    if (!/^\|/.test(line) || /^\| ---/.test(line)) return;
    const cells = line.split("|").slice(1, -1).map((cell) => cell.trim());
    const kind = cells[4];
    if (kind && !inventoryLines.has(kind)) inventoryLines.set(kind, index + 1);
  });
  const csvEscape = (value) => `"${String(value ?? "").replaceAll("\"", "\"\"")}"`;
  const headers = ["release", "section", "statement", "description", "sap_file", "sap_url", "parser_status", "parser_object_type", "parser_evidence", "coverage_note"];
  const out = [headers.join(",")];
  for (const row of unique) {
    const key = `${row.section}|${row.statement}`;
    const hit = supported.get(key) || partial.get(key);
    const kind = hit ? hit[0] : "";
    const concreteEvidence = hit && ((configByObject.get(kind) || []).length > 0 || inventoryLines.has(kind));
    const variantOnly = hit && /generic|not separately|not distinguished|only .* recognized/i.test(hit[1]);
    const status = !hit ? "no_evidence" : (concreteEvidence && !variantOnly && supported.has(key)) ? "supported" : "recognized_family";
    let evidence = "";
    if (hit) {
      const files = configByObject.get(kind) || [];
      if (files.length) evidence = `${files.join("; ")}; shared/abap-parser.js:1284-1392`;
      else if (["REPORT", "METHOD", "MODULE", "AT_SELECTION_SCREEN", "END_OF_PAGE", "INITIALIZATION", "LOAD_OF_PROGRAM", "START_OF_SELECTION", "TOP_OF_PAGE", "INCLUDE", "TABLES", "CLASS_EVENTS", "EVENTS", "PUBLIC_SECTION", "PRIVATE_SECTION", "PROTECTED_SECTION", "CREATE_DATA", "CREATE_OBJECT", "SUBMIT", "RAISE_EVENT", "SET_HANDLER", "CHECK", "CONTINUE", "EXIT", "RETURN", "WHILE", "RAISE_EXCEPTION", "ASSIGN", "UNASSIGN", "GET_REFERENCE", "FREE", "CONDENSE", "SPLIT", "SHIFT", "TRANSLATE", "FIND", "REPLACE", "ULINE", "SKIP", "COLLECT", "FETCH", "TRANSFER", "CLOSE_CURSOR", "OPEN_CURSOR", "CLOSE_DATASET", "OPEN_DATASET", "READ_DATASET", "AUTHORITY_CHECK", "COMMIT_WORK", "ROLLBACK_WORK", "ASSERT", "CALL_SCREEN", "LEAVE_SCREEN", "MODIFY_SCREEN", "SET_SCREEN", "SELECTION_SCREEN", "END_OF_SELECTION", "REFRESH"].includes(kind)) {
        evidence = "shared/abap-parser.js:1098-1121,1138-1183";
      } else if (inventoryLines.has(kind)) {
        evidence = `docs/ABAP_SYNTAX_INVENTORY.md:${inventoryLines.get(kind)}; shared/abap-parser.js:1284-1392`;
      } else evidence = "shared/abap-parser.js:1284-1392";
    } else {
      evidence = "No matching configured matcher or project grammar entry; dispatch boundary shared/abap-parser.js:1284-1392";
    }
    const note = hit ? hit[1] : "No matching configured matcher, project grammar, or committed inventory form for this SAP 7.58 row.";
    out.push([row.release, row.section, row.statement, row.description, row.sap_file, row.sap_url, status, kind, evidence, note].map(csvEscape).join(","));
  }
  fs.writeFileSync("work/abap-sap-statements.csv", `${out.join("\n")}\n`);
  const counts = unique.reduce((acc, row) => {
    const key = `${row.section}|${row.statement}`;
    const hit = supported.get(key) || partial.get(key);
    const kind = hit ? hit[0] : "";
    const concreteEvidence = hit && ((configByObject.get(kind) || []).length > 0 || inventoryLines.has(kind));
    const variantOnly = hit && /generic|not separately|not distinguished|only .* recognized/i.test(hit[1]);
    const status = !hit ? "no_evidence" : (concreteEvidence && !variantOnly && supported.has(key)) ? "supported" : "recognized_family";
    acc[status] = (acc[status] || 0) + 1;
    return acc;
  }, {});
  console.log(`tableRows=${tableRows} uniqueRows=${unique.length} counts=${JSON.stringify(counts)}`);
  console.log(unique.slice(0, 8));
  console.log(unique.slice(-8));
}
main().catch((err) => { console.error(err); process.exitCode = 1; });
